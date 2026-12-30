#include <algorithm>
#include <cassert>
#include <map>
#include <memory>
#include <optional>
#include <set>
#include <stdexcept>
#include <string>
#include <tuple>
#include <vector>

#include <clang/AST/Decl.h>
#include <clang/AST/Expr.h>
#include <clang/AST/RecursiveASTVisitor.h>
#include <clang/AST/Stmt.h>
#include <clang/AST/StmtCXX.h>
#include <llvm/ADT/StringRef.h>
#include <llvm/ADT/APInt.h>
#include <llvm/IR/Instructions.h>
#include <llvm/Support/Casting.h>

#include "notdec-backends/Structuring/StructurerRegistry.h"
#include "notdec-backends/Structuring/GotoStructurer.h"
#include "notdec-backends/Structuring/InteractiveStructuring.h"
#include "notdec-backends/Structuring/RegionIdentifier.h"
#include "notdec-backends/Structuring/SkeletonDSL.h"
#include "notdec-llvm2c/CFG.h"
#include "notdec-llvm2c/StructuralAnalysis.h"
#include "notdec-llvm2c/StructuringDriver.h"
#include "notdec-llvm2c/Utils.h"

namespace notdec::llvm2c {

namespace st = notdec::backend::structuring;
namespace sk = notdec::backend::structuring::skeleton;
namespace inter = notdec::backend::structuring::interactive;

namespace {
InteractiveCFGCapture *ActiveInteractiveCapture = nullptr;
}

void setActiveInteractiveCFGCapture(InteractiveCFGCapture *Capture) {
  ActiveInteractiveCapture = Capture;
}

void cleanupRenderedStatements(clang::ASTContext &Ctx,
                               std::vector<clang::Stmt *> &Stmts);

namespace {

clang::VarDecl *assignmentTargetVar(clang::Stmt *Stmt) {
  auto *Assign = llvm::dyn_cast_or_null<clang::BinaryOperator>(Stmt);
  if (Assign == nullptr || Assign->getOpcode() != clang::BO_Assign) {
    return nullptr;
  }
  auto *Target =
      llvm::dyn_cast_or_null<clang::DeclRefExpr>(getNoCast(Assign->getLHS()));
  return Target == nullptr ? nullptr
                           : llvm::dyn_cast<clang::VarDecl>(Target->getDecl());
}

struct SwitchBodyKey {
  st::StructuredNodeKind Kind = st::StructuredNodeKind::Sequence;
  st::BlockId Target = st::InvalidBlockId;
  st::NodeId Body = st::InvalidNodeId;

  friend bool operator<(const SwitchBodyKey &Lhs,
                        const SwitchBodyKey &Rhs) {
    return std::tie(Lhs.Kind, Lhs.Target, Lhs.Body) <
           std::tie(Rhs.Kind, Rhs.Target, Rhs.Body);
  }
};

struct SwitchBodyLabel {
  // A switch body may have several case/default labels. Keep only the last
  // label here; new labels are chained after it, and the body is attached last.
  clang::SwitchCase *LastLabel = nullptr;
  st::NodeId Body = st::InvalidNodeId;
  // Original CFG target for this label chain; used to inline a case-local
  // fallthrough body only when a structured continue points exactly there.
  st::BlockId Target = st::InvalidBlockId;
};

class DeclRefRewriter : public StmtTransform<DeclRefRewriter> {
  std::map<clang::ValueDecl *, clang::ValueDecl *> Replacements;

public:
  DeclRefRewriter(
      clang::ASTContext &Ctx,
      std::map<clang::ValueDecl *, clang::ValueDecl *> Replacements)
      : StmtTransform<DeclRefRewriter>(Ctx),
        Replacements(std::move(Replacements)) {}

  ExprResult TransformDeclRefExpr(clang::DeclRefExpr *E) {
    auto It = Replacements.find(E->getDecl());
    if (It == Replacements.end()) {
      return StmtTransform<DeclRefRewriter>::TransformDeclRefExpr(E);
    }
    clang::ValueDecl *NewDecl = It->second;
    return clang::DeclRefExpr::Create(
        this->Context, E->getQualifierLoc(), E->getTemplateKeywordLoc(),
        NewDecl, E->refersToEnclosingVariableOrCapture(), E->getLocation(),
        NewDecl->getType().getNonReferenceType(), E->getValueKind());
  }
};

class DeclRefCollector
    : public clang::RecursiveASTVisitor<DeclRefCollector> {
  std::set<clang::ValueDecl *> &Decls;

public:
  explicit DeclRefCollector(std::set<clang::ValueDecl *> &Decls)
      : Decls(Decls) {}

  bool VisitDeclRefExpr(clang::DeclRefExpr *Ref) {
    if (auto *Decl = Ref->getDecl()) {
      Decls.insert(Decl);
    }
    return true;
  }
};

class CallExprCounter : public clang::RecursiveASTVisitor<CallExprCounter> {
public:
  bool VisitCallExpr(clang::CallExpr *) {
    ++Count;
    return true;
  }

  std::size_t Count = 0;
};

std::size_t callExprCount(clang::Stmt *Stmt) {
  if (Stmt == nullptr) {
    return 0;
  }

  CallExprCounter Counter;
  Counter.TraverseStmt(Stmt);
  return Counter.Count;
}

clang::CallExpr *simpleCallExpr(clang::Stmt *Stmt) {
  if (auto *Call = llvm::dyn_cast_or_null<clang::CallExpr>(Stmt)) {
    return Call;
  }
  if (auto *Cleanups = llvm::dyn_cast_or_null<clang::ExprWithCleanups>(Stmt)) {
    return llvm::dyn_cast_or_null<clang::CallExpr>(Cleanups->getSubExpr());
  }
  return nullptr;
}

clang::FunctionDecl *directZeroArgCallee(clang::CallExpr *Call) {
  if (Call == nullptr || Call->getNumArgs() != 0) {
    return nullptr;
  }

  auto *DeclRef = llvm::dyn_cast_or_null<clang::DeclRefExpr>(
      getNoCast(Call->getCallee()));
  if (DeclRef == nullptr) {
    return nullptr;
  }

  return llvm::dyn_cast_or_null<clang::FunctionDecl>(DeclRef->getDecl());
}

clang::Expr *stripParenExprs(clang::Expr *Expr) {
  while (auto *Paren = llvm::dyn_cast_or_null<clang::ParenExpr>(Expr)) {
    Expr = Paren->getSubExpr();
  }
  return Expr;
}

bool isFloatingPointExpr(const clang::Expr *Expr) {
  if (Expr == nullptr) {
    return false;
  }
  clang::QualType Type = Expr->getType();
  return !Type.isNull() && Type->isFloatingType();
}

bool isBooleanConditionExpr(const clang::Expr *Expr) {
  if (Expr == nullptr) {
    return false;
  }
  clang::QualType Type = Expr->getType();
  if (!Type.isNull() && Type->isBooleanType()) {
    return true;
  }
  if (const auto *BO = llvm::dyn_cast<clang::BinaryOperator>(Expr)) {
    switch (BO->getOpcode()) {
    case clang::BO_EQ:
    case clang::BO_NE:
    case clang::BO_LT:
    case clang::BO_LE:
    case clang::BO_GT:
    case clang::BO_GE:
    case clang::BO_LAnd:
    case clang::BO_LOr:
      return true;
    default:
      return false;
    }
  }
  if (const auto *Unary = llvm::dyn_cast<clang::UnaryOperator>(Expr)) {
    return Unary->getOpcode() == clang::UO_LNot;
  }
  return false;
}

clang::Expr *invertConditionExpr(clang::ASTContext &Ctx, clang::Expr *Cond,
                                 bool InBooleanContext) {
  if (!Cond) {
    return nullptr;
  }
  Cond = stripParenExprs(Cond);
  if (auto *Unary = llvm::dyn_cast_or_null<clang::UnaryOperator>(Cond);
      Unary != nullptr && Unary->getOpcode() == clang::UO_LNot) {
    clang::Expr *Inner = stripParenExprs(Unary->getSubExpr());
    if (InBooleanContext || isBooleanConditionExpr(Inner)) {
      // In an If/While/Do-while condition, testing Inner is equivalent to
      // testing !(!Inner), so drop the redundant second logical negation.
      return Inner;
    }
  }
  if (auto *BO = llvm::dyn_cast_or_null<clang::BinaryOperator>(Cond)) {
    clang::BinaryOperatorKind Opcode = BO->getOpcode();
    bool IsRelational = Opcode == clang::BO_LT || Opcode == clang::BO_LE ||
                        Opcode == clang::BO_GT || Opcode == clang::BO_GE;
    if (IsRelational && (isFloatingPointExpr(BO->getLHS()) ||
                         isFloatingPointExpr(BO->getRHS()))) {
      // Relational inversion is not NaN-safe for floating-point operands:
      // !(a < b) differs from a >= b when either operand is NaN.
      return createUnaryOperator(Ctx, Cond, clang::UO_LNot, Ctx.IntTy,
                                 clang::VK_PRValue);
    }
    clang::BinaryOperatorKind Inverted;
    switch (Opcode) {
    case clang::BO_EQ:
      Inverted = clang::BO_NE;
      break;
    case clang::BO_NE:
      Inverted = clang::BO_EQ;
      break;
    case clang::BO_LT:
      Inverted = clang::BO_GE;
      break;
    case clang::BO_GT:
      Inverted = clang::BO_LE;
      break;
    case clang::BO_LE:
      Inverted = clang::BO_GT;
      break;
    case clang::BO_GE:
      Inverted = clang::BO_LT;
      break;
    default:
      return createUnaryOperator(Ctx, Cond, clang::UO_LNot, Ctx.IntTy,
                                 clang::VK_PRValue);
    }
    return createBinaryOperator(Ctx, BO->getLHS(), BO->getRHS(), Inverted,
                                BO->getType(), BO->getValueKind());
  }
  return createUnaryOperator(Ctx, Cond, clang::UO_LNot, Ctx.IntTy,
                             clang::VK_PRValue);
}

class RenderedStmtCleaner {
  clang::ASTContext &Ctx;

public:
  explicit RenderedStmtCleaner(clang::ASTContext &Ctx) : Ctx(Ctx) {}

  static clang::GotoStmt *singleGotoStmt(clang::Stmt *Stmt) {
    if (auto *Goto = llvm::dyn_cast_or_null<clang::GotoStmt>(Stmt)) {
      return Goto;
    }
    auto *Compound = llvm::dyn_cast_or_null<clang::CompoundStmt>(Stmt);
    if (Compound == nullptr || Compound->size() != 1) {
      return nullptr;
    }
    return llvm::dyn_cast_or_null<clang::GotoStmt>(Compound->body_front());
  }

  static bool stmtContainsAnyLabel(const clang::Stmt *Stmt) {
    if (Stmt == nullptr) {
      return false;
    }
    if (llvm::isa<clang::LabelStmt>(Stmt)) {
      return true;
    }
    for (const clang::Stmt *Child : Stmt->children()) {
      if (stmtContainsAnyLabel(Child)) {
        return true;
      }
    }
    return false;
  }

  static bool stmtContainsJumpTarget(const clang::Stmt *Stmt) {
    if (Stmt == nullptr) {
      return false;
    }
    if (llvm::isa<clang::LabelStmt, clang::SwitchCase>(Stmt)) {
      return true;
    }
    for (const clang::Stmt *Child : Stmt->children()) {
      if (stmtContainsJumpTarget(Child)) {
        return true;
      }
    }
    return false;
  }

  clang::Expr *invertCond(clang::Expr *Cond) {
    return invertConditionExpr(Ctx, Cond, /*InBooleanContext=*/true);
  }

  static bool isSideEffectFreeLiteralExpr(const clang::Expr *Expr) {
    while (Expr != nullptr) {
      if (const auto *Paren = llvm::dyn_cast<clang::ParenExpr>(Expr)) {
        Expr = Paren->getSubExpr();
        continue;
      }
      if (const auto *Cast = llvm::dyn_cast<clang::CastExpr>(Expr)) {
        Expr = Cast->getSubExpr();
        continue;
      }
      break;
    }
    if (Expr == nullptr) {
      return false;
    }
    if (llvm::isa<clang::IntegerLiteral>(Expr) ||
        llvm::isa<clang::CharacterLiteral>(Expr) ||
        llvm::isa<clang::FloatingLiteral>(Expr)) {
      return true;
    }
    if (const auto *Unary = llvm::dyn_cast<clang::UnaryOperator>(Expr)) {
      switch (Unary->getOpcode()) {
      case clang::UO_Plus:
      case clang::UO_Minus:
      case clang::UO_LNot:
      case clang::UO_Not:
        return isSideEffectFreeLiteralExpr(Unary->getSubExpr());
      default:
        return false;
      }
    }
    return false;
  }

  static bool isSafeReturnStatement(const clang::ReturnStmt *Ret) {
    if (Ret == nullptr) {
      return false;
    }
    const clang::Expr *Value = Ret->getRetValue();
    return Value == nullptr || isSideEffectFreeLiteralExpr(Value);
  }

  void collectSafeReturnTargetsInStmt(
      const clang::Stmt *Stmt,
      std::map<const clang::LabelDecl *, clang::ReturnStmt *> &Targets) {
    if (Stmt == nullptr) {
      return;
    }
    if (const auto *Compound = llvm::dyn_cast<clang::CompoundStmt>(Stmt)) {
      std::vector<clang::Stmt *> Body(Compound->body_begin(),
                                      Compound->body_end());
      collectSafeReturnTargetsInList(Body, Targets);
      return;
    }
    if (const auto *If = llvm::dyn_cast<clang::IfStmt>(Stmt)) {
      collectSafeReturnTargetsInStmt(If->getThen(), Targets);
      collectSafeReturnTargetsInStmt(If->getElse(), Targets);
      return;
    }
    if (const auto *Switch = llvm::dyn_cast<clang::SwitchStmt>(Stmt)) {
      collectSafeReturnTargetsInStmt(Switch->getBody(), Targets);
      return;
    }
    if (const auto *Case = llvm::dyn_cast<clang::CaseStmt>(Stmt)) {
      collectSafeReturnTargetsInStmt(Case->getSubStmt(), Targets);
      return;
    }
    if (const auto *Default = llvm::dyn_cast<clang::DefaultStmt>(Stmt)) {
      collectSafeReturnTargetsInStmt(Default->getSubStmt(), Targets);
      return;
    }
    if (const auto *While = llvm::dyn_cast<clang::WhileStmt>(Stmt)) {
      collectSafeReturnTargetsInStmt(While->getBody(), Targets);
      return;
    }
    if (const auto *Do = llvm::dyn_cast<clang::DoStmt>(Stmt)) {
      collectSafeReturnTargetsInStmt(Do->getBody(), Targets);
      return;
    }
    if (const auto *For = llvm::dyn_cast<clang::ForStmt>(Stmt)) {
      collectSafeReturnTargetsInStmt(For->getBody(), Targets);
      return;
    }
    if (const auto *Label = llvm::dyn_cast<clang::LabelStmt>(Stmt)) {
      collectSafeReturnTargetsInStmt(Label->getSubStmt(), Targets);
    }
  }

  void collectSafeReturnTargetsInList(
      const std::vector<clang::Stmt *> &List,
      std::map<const clang::LabelDecl *, clang::ReturnStmt *> &Targets) {
    for (std::size_t I = 0; I < List.size(); ++I) {
      clang::Stmt *Stmt = List[I];
      if (auto *Label = llvm::dyn_cast_or_null<clang::LabelStmt>(Stmt)) {
        clang::ReturnStmt *Ret = nullptr;
        if (auto *Sub =
                llvm::dyn_cast<clang::ReturnStmt>(Label->getSubStmt())) {
          Ret = Sub;
        } else if (I + 1 < List.size()) {
          if (auto *NextRet =
                  llvm::dyn_cast<clang::ReturnStmt>(List[I + 1])) {
            Ret = NextRet;
          } else if (auto *Compound =
                         llvm::dyn_cast<clang::CompoundStmt>(List[I + 1])) {
            if (Compound->size() == 1) {
              Ret = llvm::dyn_cast<clang::ReturnStmt>(Compound->body_front());
            }
          }
        }
        if (Label->getDecl() != nullptr && isSafeReturnStatement(Ret)) {
          Targets.emplace(Label->getDecl(), Ret);
        }
      }
      collectSafeReturnTargetsInStmt(Stmt, Targets);
    }
  }

  bool inlineSafeReturnGotosInStmt(
      clang::Stmt *&Stmt,
      const std::map<const clang::LabelDecl *, clang::ReturnStmt *> &Targets) {
    if (Stmt == nullptr) {
      return false;
    }
    if (auto *Goto = llvm::dyn_cast<clang::GotoStmt>(Stmt)) {
      auto It = Targets.find(Goto->getLabel());
      if (It == Targets.end()) {
        return false;
      }
      Stmt = clang::ReturnStmt::Create(Ctx, clang::SourceLocation(),
                                       It->second->getRetValue(), nullptr);
      return true;
    }
    if (auto *Compound = llvm::dyn_cast<clang::CompoundStmt>(Stmt)) {
      std::vector<clang::Stmt *> Body(Compound->body_begin(),
                                      Compound->body_end());
      if (!inlineSafeReturnGotosInList(Body, Targets)) {
        return false;
      }
      Stmt = clang::CompoundStmt::Create(
          Ctx, Body, clang::FPOptionsOverride(), clang::SourceLocation(),
          clang::SourceLocation());
      return true;
    }
    if (auto *If = llvm::dyn_cast<clang::IfStmt>(Stmt)) {
      bool Changed = false;
      clang::Stmt *Then = If->getThen();
      if (inlineSafeReturnGotosInStmt(Then, Targets)) {
        If->setThen(Then);
        Changed = true;
      }
      clang::Stmt *Else = If->getElse();
      if (inlineSafeReturnGotosInStmt(Else, Targets)) {
        If->setElse(Else);
        Changed = true;
      }
      return Changed;
    }
    if (auto *Switch = llvm::dyn_cast<clang::SwitchStmt>(Stmt)) {
      clang::Stmt *Body = Switch->getBody();
      if (inlineSafeReturnGotosInStmt(Body, Targets)) {
        Switch->setBody(Body);
        return true;
      }
      return false;
    }
    if (auto *Case = llvm::dyn_cast<clang::CaseStmt>(Stmt)) {
      clang::Stmt *Sub = Case->getSubStmt();
      if (inlineSafeReturnGotosInStmt(Sub, Targets)) {
        Case->setSubStmt(Sub);
        return true;
      }
      return false;
    }
    if (auto *Default = llvm::dyn_cast<clang::DefaultStmt>(Stmt)) {
      clang::Stmt *Sub = Default->getSubStmt();
      if (inlineSafeReturnGotosInStmt(Sub, Targets)) {
        Default->setSubStmt(Sub);
        return true;
      }
      return false;
    }
    if (auto *While = llvm::dyn_cast<clang::WhileStmt>(Stmt)) {
      clang::Stmt *Body = While->getBody();
      if (inlineSafeReturnGotosInStmt(Body, Targets)) {
        While->setBody(Body);
        return true;
      }
      return false;
    }
    if (auto *Do = llvm::dyn_cast<clang::DoStmt>(Stmt)) {
      clang::Stmt *Body = Do->getBody();
      if (inlineSafeReturnGotosInStmt(Body, Targets)) {
        Do->setBody(Body);
        return true;
      }
      return false;
    }
    if (auto *For = llvm::dyn_cast<clang::ForStmt>(Stmt)) {
      clang::Stmt *Body = For->getBody();
      if (inlineSafeReturnGotosInStmt(Body, Targets)) {
        For->setBody(Body);
        return true;
      }
      return false;
    }
    if (auto *Label = llvm::dyn_cast<clang::LabelStmt>(Stmt)) {
      clang::Stmt *Sub = Label->getSubStmt();
      if (inlineSafeReturnGotosInStmt(Sub, Targets)) {
        Label->setSubStmt(Sub);
        return true;
      }
    }
    return false;
  }

  bool inlineSafeReturnGotosInList(
      std::vector<clang::Stmt *> &List,
      const std::map<const clang::LabelDecl *, clang::ReturnStmt *> &Targets) {
    bool Changed = false;
    for (clang::Stmt *&Stmt : List) {
      Changed |= inlineSafeReturnGotosInStmt(Stmt, Targets);
    }
    return Changed;
  }

  static void countGotoRefsInStmt(
      const clang::Stmt *Stmt,
      std::map<const clang::LabelDecl *, unsigned> &Counts) {
    if (Stmt == nullptr) {
      return;
    }
    if (const auto *Goto = llvm::dyn_cast<clang::GotoStmt>(Stmt)) {
      if (Goto->getLabel() != nullptr) {
        ++Counts[Goto->getLabel()];
      }
    }
    for (const clang::Stmt *Child : Stmt->children()) {
      countGotoRefsInStmt(Child, Counts);
    }
  }

  void countAllGotoRefs(
      const std::vector<clang::Stmt *> &Stmts,
      std::map<const clang::LabelDecl *, unsigned> &Counts) const {
    for (const clang::Stmt *Stmt : Stmts) {
      countGotoRefsInStmt(Stmt, Counts);
    }
  }

  bool invertForwardSkipInStmt(
      clang::Stmt *&Stmt,
      const std::map<const clang::LabelDecl *, unsigned> &Counts) {
    if (Stmt == nullptr) {
      return false;
    }
    if (auto *Compound = llvm::dyn_cast<clang::CompoundStmt>(Stmt)) {
      std::vector<clang::Stmt *> Body(Compound->body_begin(),
                                      Compound->body_end());
      if (!invertForwardSkipInList(Body, Counts)) {
        return false;
      }
      Stmt = clang::CompoundStmt::Create(
          Ctx, Body, clang::FPOptionsOverride(), clang::SourceLocation(),
          clang::SourceLocation());
      return true;
    }
    if (auto *If = llvm::dyn_cast<clang::IfStmt>(Stmt)) {
      clang::Stmt *Then = If->getThen();
      if (invertForwardSkipInStmt(Then, Counts)) {
        If->setThen(Then);
        return true;
      }
      clang::Stmt *Else = If->getElse();
      if (invertForwardSkipInStmt(Else, Counts)) {
        If->setElse(Else);
        return true;
      }
      return false;
    }
    if (auto *Switch = llvm::dyn_cast<clang::SwitchStmt>(Stmt)) {
      clang::Stmt *Body = Switch->getBody();
      if (invertForwardSkipInStmt(Body, Counts)) {
        Switch->setBody(Body);
        return true;
      }
      return false;
    }
    if (auto *Case = llvm::dyn_cast<clang::CaseStmt>(Stmt)) {
      clang::Stmt *Sub = Case->getSubStmt();
      if (invertForwardSkipInStmt(Sub, Counts)) {
        Case->setSubStmt(Sub);
        return true;
      }
      return false;
    }
    if (auto *Default = llvm::dyn_cast<clang::DefaultStmt>(Stmt)) {
      clang::Stmt *Sub = Default->getSubStmt();
      if (invertForwardSkipInStmt(Sub, Counts)) {
        Default->setSubStmt(Sub);
        return true;
      }
      return false;
    }
    if (auto *While = llvm::dyn_cast<clang::WhileStmt>(Stmt)) {
      clang::Stmt *Body = While->getBody();
      if (invertForwardSkipInStmt(Body, Counts)) {
        While->setBody(Body);
        return true;
      }
      return false;
    }
    if (auto *Do = llvm::dyn_cast<clang::DoStmt>(Stmt)) {
      clang::Stmt *Body = Do->getBody();
      if (invertForwardSkipInStmt(Body, Counts)) {
        Do->setBody(Body);
        return true;
      }
      return false;
    }
    if (auto *For = llvm::dyn_cast<clang::ForStmt>(Stmt)) {
      clang::Stmt *Body = For->getBody();
      if (invertForwardSkipInStmt(Body, Counts)) {
        For->setBody(Body);
        return true;
      }
      return false;
    }
    if (auto *Label = llvm::dyn_cast<clang::LabelStmt>(Stmt)) {
      clang::Stmt *Sub = Label->getSubStmt();
      if (invertForwardSkipInStmt(Sub, Counts)) {
        Label->setSubStmt(Sub);
        return true;
      }
    }
    return false;
  }

  bool invertForwardSkipInList(
      std::vector<clang::Stmt *> &List,
      const std::map<const clang::LabelDecl *, unsigned> &Counts) {
    for (clang::Stmt *&Stmt : List) {
      if (invertForwardSkipInStmt(Stmt, Counts)) {
        return true;
      }
    }

    for (std::size_t I = 0; I < List.size(); ++I) {
      auto *If = llvm::dyn_cast_or_null<clang::IfStmt>(List[I]);
      if (If == nullptr || If->getElse() != nullptr) {
        continue;
      }
      clang::GotoStmt *Goto = singleGotoStmt(If->getThen());
      if (Goto == nullptr || Goto->getLabel() == nullptr) {
        continue;
      }
      auto CountIt = Counts.find(Goto->getLabel());
      if (CountIt == Counts.end() || CountIt->second != 1) {
        continue;
      }

      std::size_t LabelIndex = List.size();
      for (std::size_t J = I + 1; J < List.size(); ++J) {
        if (auto *Label = llvm::dyn_cast_or_null<clang::LabelStmt>(List[J])) {
          if (Label->getDecl() == Goto->getLabel() &&
              llvm::isa<clang::NullStmt>(Label->getSubStmt()) && J > I + 1) {
            LabelIndex = J;
          }
          break;
        }
        if (stmtContainsAnyLabel(List[J])) {
          break;
        }
      }
      if (LabelIndex == List.size()) {
        continue;
      }

      std::vector<clang::Stmt *> Body;
      Body.reserve(LabelIndex - I - 1);
      for (std::size_t J = I + 1; J < LabelIndex; ++J) {
        Body.push_back(List[J]);
      }
      clang::Expr *Inverted = invertCond(If->getCond());
      clang::Stmt *NewThen = clang::CompoundStmt::Create(
          Ctx, Body, clang::FPOptionsOverride(), clang::SourceLocation(),
          clang::SourceLocation());
      auto *NewIf = clang::IfStmt::Create(
          Ctx, clang::SourceLocation(), clang::IfStatementKind::Ordinary,
          nullptr, nullptr, Inverted, clang::SourceLocation(),
          clang::SourceLocation(), NewThen, clang::SourceLocation(), nullptr);
      std::vector<clang::Stmt *> Replacement;
      Replacement.reserve(List.size() - (LabelIndex - I) + 1);
      Replacement.insert(Replacement.end(), List.begin(), List.begin() + I);
      Replacement.push_back(NewIf);
      Replacement.insert(Replacement.end(), List.begin() + LabelIndex + 1,
                         List.end());
      List = std::move(Replacement);
      return true;
    }
    return false;
  }

  static bool hasGotoRef(
      const std::map<const clang::LabelDecl *, unsigned> &Counts,
      const clang::LabelDecl *Decl) {
    auto It = Counts.find(Decl);
    return It != Counts.end() && It->second != 0;
  }

  void removeDeadLabelsInList(
      std::vector<clang::Stmt *> &List,
      const std::map<const clang::LabelDecl *, unsigned> &Counts) {
    std::vector<clang::Stmt *> Filtered;
    Filtered.reserve(List.size());
    for (clang::Stmt *Stmt : List) {
      if (auto *Label = llvm::dyn_cast_or_null<clang::LabelStmt>(Stmt);
          Label != nullptr && !hasGotoRef(Counts, Label->getDecl())) {
        clang::Stmt *Sub = Label->getSubStmt();
        if (Sub != nullptr && !llvm::isa<clang::NullStmt>(Sub)) {
          removeDeadLabelsInStmt(Sub, Counts);
          Filtered.push_back(Sub);
        }
        continue;
      }
      removeDeadLabelsInStmt(Stmt, Counts);
      if (Stmt != nullptr) {
        Filtered.push_back(Stmt);
      }
    }
    List = std::move(Filtered);
  }

  void removeDeadLabelsInStmt(
      clang::Stmt *&Stmt,
      const std::map<const clang::LabelDecl *, unsigned> &Counts) {
    if (Stmt == nullptr) {
      return;
    }
    if (auto *Label = llvm::dyn_cast<clang::LabelStmt>(Stmt)) {
      if (!hasGotoRef(Counts, Label->getDecl())) {
        clang::Stmt *Sub = Label->getSubStmt();
        if (Sub == nullptr) {
          Stmt = new (Ctx) clang::NullStmt(clang::SourceLocation());
        } else {
          removeDeadLabelsInStmt(Sub, Counts);
          Stmt = Sub;
        }
        return;
      }
      clang::Stmt *Sub = Label->getSubStmt();
      removeDeadLabelsInStmt(Sub, Counts);
      Label->setSubStmt(Sub);
      return;
    }
    if (auto *Compound = llvm::dyn_cast<clang::CompoundStmt>(Stmt)) {
      std::vector<clang::Stmt *> Body(Compound->body_begin(),
                                      Compound->body_end());
      removeDeadLabelsInList(Body, Counts);
      Stmt = clang::CompoundStmt::Create(
          Ctx, Body, clang::FPOptionsOverride(), clang::SourceLocation(),
          clang::SourceLocation());
      return;
    }
    if (auto *If = llvm::dyn_cast<clang::IfStmt>(Stmt)) {
      clang::Stmt *Then = If->getThen();
      removeDeadLabelsInStmt(Then, Counts);
      If->setThen(Then);
      clang::Stmt *Else = If->getElse();
      if (Else != nullptr) {
        removeDeadLabelsInStmt(Else, Counts);
        If->setElse(Else);
      }
      return;
    }
    if (auto *Switch = llvm::dyn_cast<clang::SwitchStmt>(Stmt)) {
      clang::Stmt *Body = Switch->getBody();
      removeDeadLabelsInStmt(Body, Counts);
      Switch->setBody(Body);
      return;
    }
    if (auto *Case = llvm::dyn_cast<clang::CaseStmt>(Stmt)) {
      clang::Stmt *Sub = Case->getSubStmt();
      removeDeadLabelsInStmt(Sub, Counts);
      Case->setSubStmt(Sub);
      return;
    }
    if (auto *Default = llvm::dyn_cast<clang::DefaultStmt>(Stmt)) {
      clang::Stmt *Sub = Default->getSubStmt();
      removeDeadLabelsInStmt(Sub, Counts);
      Default->setSubStmt(Sub);
      return;
    }
    if (auto *While = llvm::dyn_cast<clang::WhileStmt>(Stmt)) {
      clang::Stmt *Body = While->getBody();
      removeDeadLabelsInStmt(Body, Counts);
      While->setBody(Body);
      return;
    }
    if (auto *Do = llvm::dyn_cast<clang::DoStmt>(Stmt)) {
      clang::Stmt *Body = Do->getBody();
      removeDeadLabelsInStmt(Body, Counts);
      Do->setBody(Body);
      return;
    }
    if (auto *For = llvm::dyn_cast<clang::ForStmt>(Stmt)) {
      clang::Stmt *Body = For->getBody();
      removeDeadLabelsInStmt(Body, Counts);
      For->setBody(Body);
      return;
    }
  }

  void run(std::vector<clang::Stmt *> &Stmts) {
    std::map<const clang::LabelDecl *, clang::ReturnStmt *> ReturnTargets;
    collectSafeReturnTargetsInList(Stmts, ReturnTargets);
    if (!ReturnTargets.empty()) {
      inlineSafeReturnGotosInList(Stmts, ReturnTargets);
    }

    while (true) {
      std::map<const clang::LabelDecl *, unsigned> Counts;
      countAllGotoRefs(Stmts, Counts);
      if (!invertForwardSkipInList(Stmts, Counts)) {
        break;
      }
    }

    std::map<const clang::LabelDecl *, unsigned> Counts;
    countAllGotoRefs(Stmts, Counts);
    removeDeadLabelsInList(Stmts, Counts);

    removeRedundantReturnsInList(Stmts);
    for (clang::Stmt *&Stmt : Stmts) {
      removeRedundantReturnsInStmt(Stmt);
    }
  }

  static bool isUnconditionalTerminator(const clang::Stmt *Stmt) {
    return llvm::isa_and_nonnull<clang::ReturnStmt>(Stmt) ||
           llvm::isa_and_nonnull<clang::GotoStmt>(Stmt) ||
           llvm::isa_and_nonnull<clang::BreakStmt>(Stmt) ||
           llvm::isa_and_nonnull<clang::ContinueStmt>(Stmt);
  }

  static bool stmtEndsWithUnconditionalTerminator(const clang::Stmt *Stmt) {
    if (Stmt == nullptr) {
      return false;
    }
    if (isUnconditionalTerminator(Stmt)) {
      return true;
    }
    if (const auto *Compound = llvm::dyn_cast<clang::CompoundStmt>(Stmt)) {
      const clang::Stmt *Last = nullptr;
      for (const clang::Stmt *Child : Compound->body()) {
        if (Child != nullptr) {
          Last = Child;
        }
      }
      return stmtEndsWithUnconditionalTerminator(Last);
    }
    if (const auto *Case = llvm::dyn_cast<clang::CaseStmt>(Stmt)) {
      return stmtEndsWithUnconditionalTerminator(Case->getSubStmt());
    }
    if (const auto *Default = llvm::dyn_cast<clang::DefaultStmt>(Stmt)) {
      return stmtEndsWithUnconditionalTerminator(Default->getSubStmt());
    }
    if (const auto *Label = llvm::dyn_cast<clang::LabelStmt>(Stmt)) {
      return stmtEndsWithUnconditionalTerminator(Label->getSubStmt());
    }
    return false;
  }

  void removeRedundantReturnsInList(std::vector<clang::Stmt *> &List) {
    std::vector<clang::Stmt *> Filtered;
    Filtered.reserve(List.size());
    bool AfterTerminator = false;
    for (clang::Stmt *Stmt : List) {
      if (Stmt == nullptr) {
        continue;
      }
      // After an unconditional terminator, an unlabeled sibling return is
      // unreachable dead code. Labeled returns are kept because a goto may
      // still enter at the label.
      if (AfterTerminator && llvm::isa<clang::ReturnStmt>(Stmt) &&
          !stmtContainsJumpTarget(Stmt)) {
        continue;
      }
      Filtered.push_back(Stmt);
      if (stmtContainsJumpTarget(Stmt)) {
        AfterTerminator = stmtEndsWithUnconditionalTerminator(Stmt);
      } else if (isUnconditionalTerminator(Stmt)) {
        AfterTerminator = true;
      }
    }
    List = std::move(Filtered);
  }

  void removeRedundantReturnsInStmt(clang::Stmt *&Stmt) {
    if (Stmt == nullptr) {
      return;
    }
    if (auto *Compound = llvm::dyn_cast<clang::CompoundStmt>(Stmt)) {
      std::vector<clang::Stmt *> Body(Compound->body_begin(),
                                      Compound->body_end());
      removeRedundantReturnsInList(Body);
      for (clang::Stmt *&Child : Body) {
        removeRedundantReturnsInStmt(Child);
      }
      Stmt = clang::CompoundStmt::Create(
          Ctx, Body, clang::FPOptionsOverride(), clang::SourceLocation(),
          clang::SourceLocation());
      return;
    }
    if (auto *If = llvm::dyn_cast<clang::IfStmt>(Stmt)) {
      clang::Stmt *Then = If->getThen();
      removeRedundantReturnsInStmt(Then);
      If->setThen(Then);
      clang::Stmt *Else = If->getElse();
      if (Else != nullptr) {
        removeRedundantReturnsInStmt(Else);
        If->setElse(Else);
      }
      return;
    }
    if (auto *Switch = llvm::dyn_cast<clang::SwitchStmt>(Stmt)) {
      clang::Stmt *Body = Switch->getBody();
      removeRedundantReturnsInStmt(Body);
      Switch->setBody(Body);
      return;
    }
    if (auto *Case = llvm::dyn_cast<clang::CaseStmt>(Stmt)) {
      clang::Stmt *Sub = Case->getSubStmt();
      removeRedundantReturnsInStmt(Sub);
      Case->setSubStmt(Sub);
      return;
    }
    if (auto *Default = llvm::dyn_cast<clang::DefaultStmt>(Stmt)) {
      clang::Stmt *Sub = Default->getSubStmt();
      removeRedundantReturnsInStmt(Sub);
      Default->setSubStmt(Sub);
      return;
    }
    if (auto *While = llvm::dyn_cast<clang::WhileStmt>(Stmt)) {
      clang::Stmt *Body = While->getBody();
      removeRedundantReturnsInStmt(Body);
      While->setBody(Body);
      return;
    }
    if (auto *Do = llvm::dyn_cast<clang::DoStmt>(Stmt)) {
      clang::Stmt *Body = Do->getBody();
      removeRedundantReturnsInStmt(Body);
      Do->setBody(Body);
      return;
    }
    if (auto *For = llvm::dyn_cast<clang::ForStmt>(Stmt)) {
      clang::Stmt *Body = For->getBody();
      removeRedundantReturnsInStmt(Body);
      For->setBody(Body);
      return;
    }
    if (auto *Label = llvm::dyn_cast<clang::LabelStmt>(Stmt)) {
      clang::Stmt *Sub = Label->getSubStmt();
      removeRedundantReturnsInStmt(Sub);
      Label->setSubStmt(Sub);
    }
  }

};

std::set<st::BlockId> blockSetOf(const std::vector<st::BlockId> &Blocks) {
  return std::set<st::BlockId>(Blocks.begin(), Blocks.end());
}

bool blockSetsEqual(const std::vector<st::BlockId> &Lhs,
                    const std::vector<st::BlockId> &Rhs) {
  return blockSetOf(Lhs) == blockSetOf(Rhs);
}

std::vector<st::BlockId> cfgSuccessorsOf(const st::CFGBlock &Block) {
  std::vector<st::BlockId> Result;
  std::set<st::BlockId> Seen;
  auto Add = [&](st::BlockId Id) {
    if (Id != st::InvalidBlockId && Seen.insert(Id).second) {
      Result.push_back(Id);
    }
  };
  for (st::BlockId Succ : Block.Successors) {
    Add(Succ);
  }
  for (const st::SwitchCase &Case : Block.Cases) {
    Add(Case.Target);
  }
  return Result;
}

bool buildRegionViewFromOverride(const st::StructuredCFG &Cfg,
                                 const st::RegionTree &Regions,
                                 const inter::StructuringOverride &Override,
                                 inter::RegionView &Out,
                                 std::string &Error) {
  Error.clear();
  auto Fail = [](const std::string &Message) -> bool {
    throw StructuringDriverError(Message);
  };
  std::set<st::BlockId> OverrideBlocks;
  for (st::BlockId Id : Override.Blocks) {
    if (Cfg.getBlock(Id) == nullptr) {
      return Fail("override references unknown block B" + std::to_string(Id));
    }
    if (!OverrideBlocks.insert(Id).second) {
      return Fail("override blocks list contains duplicate B" +
                  std::to_string(Id));
    }
  }
  if (OverrideBlocks.count(Override.RegionEntry) == 0) {
    return Fail("region_entry B" + std::to_string(Override.RegionEntry) +
                " is not listed in blocks");
  }
  if (Cfg.getBlock(Override.RegionEntry) == nullptr) {
    return Fail("region_entry references unknown block B" +
                std::to_string(Override.RegionEntry));
  }

  const bool IsLocalOverride = Override.RegionExit != st::InvalidBlockId;
  if (IsLocalOverride) {
    if (OverrideBlocks.count(Override.RegionExit) != 0) {
      return Fail("region_exit B" + std::to_string(Override.RegionExit) +
                  " must not be part of the overridden region blocks");
    }
    if (Cfg.getBlock(Override.RegionExit) == nullptr) {
      return Fail("region_exit references unknown block B" +
                  std::to_string(Override.RegionExit));
    }

    // Every block in a local override must be reachable from region_entry
    // through edges internal to the override block set.
    std::set<st::BlockId> Reachable;
    std::vector<st::BlockId> Worklist{Override.RegionEntry};
    Reachable.insert(Override.RegionEntry);
    while (!Worklist.empty()) {
      const st::BlockId Current = Worklist.back();
      Worklist.pop_back();
      const st::CFGBlock *Block = Cfg.getBlock(Current);
      if (Block == nullptr) {
        continue;
      }
      for (st::BlockId Succ : cfgSuccessorsOf(*Block)) {
        if (OverrideBlocks.count(Succ) != 0 &&
            Reachable.insert(Succ).second) {
          Worklist.push_back(Succ);
        }
      }
    }
    for (st::BlockId Id : Override.Blocks) {
      if (Reachable.count(Id) == 0) {
        return Fail("override block B" + std::to_string(Id) +
                    " is unreachable (not reachable from region_entry B" +
                    std::to_string(Override.RegionEntry) +
                    " inside the override blocks");
      }
    }

    // Unique entry: no edge from outside the override block set may enter
    // any block other than region_entry.
    for (const st::CFGBlock &Block : Cfg.blocks()) {
      if (OverrideBlocks.count(Block.Id) != 0) {
        continue;
      }
      for (st::BlockId Succ : cfgSuccessorsOf(Block)) {
        if (OverrideBlocks.count(Succ) != 0 &&
            Succ != Override.RegionEntry) {
          return Fail("override violates unique entry: external entry edge B" +
                      std::to_string(Block.Id) + " -> B" +
                      std::to_string(Succ) +
                      " into a block other than region_entry B" +
                      std::to_string(Override.RegionEntry));
        }
      }
    }

    // Non-returning edges leaving the override block set must all target the
    // declared region_exit (and it must be the only external successor).
    std::set<st::BlockId> ExternalSuccessors;
    for (st::BlockId Id : Override.Blocks) {
      const st::CFGBlock *Block = Cfg.getBlock(Id);
      if (Block == nullptr ||
          Block->Terminator == st::TerminatorKind::Return ||
          Block->Terminator == st::TerminatorKind::Unreachable) {
        continue;
      }
      for (st::BlockId Succ : cfgSuccessorsOf(*Block)) {
        if (OverrideBlocks.count(Succ) == 0) {
          ExternalSuccessors.insert(Succ);
        }
      }
    }
    if (ExternalSuccessors.size() != 1 ||
        *ExternalSuccessors.begin() != Override.RegionExit) {
      std::string Actual;
      for (st::BlockId Succ : ExternalSuccessors) {
        if (!Actual.empty()) {
          Actual += ", ";
        }
        Actual += "B" + std::to_string(Succ);
      }
      if (Actual.empty()) {
        Actual = "(none)";
      }
      return Fail("override external successor(s) {" + Actual +
                  "} must equal {region_exit B" +
                  std::to_string(Override.RegionExit) + "}");
    }
  }

  st::RegionId Selected = st::InvalidRegionId;
  for (const st::Region &R : Regions.regions()) {
    if (R.Head != Override.RegionEntry) {
      continue;
    }
    if (Override.RegionExit != st::InvalidBlockId) {
      if (R.Follow != Override.RegionExit) {
        continue;
      }
    } else if (R.Kind != st::RegionKind::Root) {
      continue;
    }
    if (blockSetsEqual(R.Blocks, Override.Blocks)) {
      Selected = R.Id;
      break;
    }
  }

  if (Selected != st::InvalidRegionId) {
    Out = inter::extractRegionViewForRegion(Cfg, Regions, Selected, 0,
                                            Override.FoldClean);
    return true;
  }

  if (Override.RegionExit == st::InvalidBlockId) {
    return Fail("whole-function override (region_exit=null) must match the "
                "root region exactly (entry B" +
                std::to_string(Override.RegionEntry) + ", " +
                std::to_string(OverrideBlocks.size()) + " blocks)");
  }

  st::RegionTree Synth = Regions;
  std::set<st::RegionId> Reparent;
  for (const st::Region &R : Regions.regions()) {
    if (R.Kind != st::RegionKind::NaturalLoop) {
      continue;
    }
    if (R.Blocks.size() >= Override.Blocks.size()) {
      continue;
    }
    bool IsSubset = true;
    for (st::BlockId Id : R.Blocks) {
      if (OverrideBlocks.count(Id) == 0) {
        IsSubset = false;
        break;
      }
    }
    if (IsSubset) {
      Reparent.insert(R.Id);
    }
  }
  for (st::Region &R : Synth.regions()) {
    R.Children.erase(
        std::remove_if(R.Children.begin(), R.Children.end(),
                       [&](st::RegionId Id) {
                         return Reparent.count(Id) != 0;
                       }),
        R.Children.end());
  }

  st::Region NewRegion;
  NewRegion.Kind = st::RegionKind::NaturalLoop;
  NewRegion.Head = Override.RegionEntry;
  NewRegion.Follow = Override.RegionExit;
  NewRegion.Blocks = Override.Blocks;
  NewRegion.Successors = {Override.RegionExit};
  for (st::RegionId Id : Reparent) {
    NewRegion.Children.push_back(Id);
  }
  st::RegionId NewId = Synth.addRegion(std::move(NewRegion));
  st::RegionId RootId = Synth.root();
  if (st::Region *Root = Synth.getRegion(RootId)) {
    Root->Children.push_back(NewId);
  }
  Out = inter::extractRegionViewForRegion(Cfg, Synth, NewId, 0,
                                          Override.FoldClean);
  return true;
}

void collectOwnedBlocks(const st::StructuredTree &Tree, st::NodeId Id,
                        std::set<st::BlockId> &Out,
                        std::set<st::NodeId> &Visited) {
  const st::StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr || !Visited.insert(Id).second) {
    return;
  }
  if (Node->Kind == st::StructuredNodeKind::BasicBlock &&
      Node->Block != st::InvalidBlockId) {
    Out.insert(Node->Block);
  } else if ((Node->Kind == st::StructuredNodeKind::Return ||
              Node->Kind == st::StructuredNodeKind::Unreachable) &&
             Node->Block != st::InvalidBlockId) {
    Out.insert(Node->Block);
  }
  for (st::NodeId Child : Node->Children) {
    collectOwnedBlocks(Tree, Child, Out, Visited);
  }
  collectOwnedBlocks(Tree, Node->Then, Out, Visited);
  collectOwnedBlocks(Tree, Node->Else, Out, Visited);
  collectOwnedBlocks(Tree, Node->Body, Out, Visited);
  collectOwnedBlocks(Tree, Node->Default, Out, Visited);
  for (const st::StructuredSwitchCase &Case : Node->StructuredCases) {
    collectOwnedBlocks(Tree, Case.Body, Out, Visited);
  }
}

void collectOwnedBlockOrder(const st::StructuredTree &Tree, st::NodeId Id,
                            std::vector<st::BlockId> &Out,
                            std::set<st::NodeId> &Visited) {
  const st::StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr || !Visited.insert(Id).second) {
    return;
  }
  if (Node->Kind == st::StructuredNodeKind::BasicBlock &&
      Node->Block != st::InvalidBlockId) {
    Out.push_back(Node->Block);
  } else if ((Node->Kind == st::StructuredNodeKind::Return ||
              Node->Kind == st::StructuredNodeKind::Unreachable) &&
             Node->Block != st::InvalidBlockId) {
    Out.push_back(Node->Block);
  }
  for (st::NodeId Child : Node->Children) {
    collectOwnedBlockOrder(Tree, Child, Out, Visited);
  }
  collectOwnedBlockOrder(Tree, Node->Then, Out, Visited);
  collectOwnedBlockOrder(Tree, Node->Else, Out, Visited);
  collectOwnedBlockOrder(Tree, Node->Body, Out, Visited);
  collectOwnedBlockOrder(Tree, Node->Default, Out, Visited);
  for (const st::StructuredSwitchCase &Case : Node->StructuredCases) {
    collectOwnedBlockOrder(Tree, Case.Body, Out, Visited);
  }
}

bool isControlNodeKind(st::StructuredNodeKind Kind) {
  switch (Kind) {
  case st::StructuredNodeKind::If:
  case st::StructuredNodeKind::Switch:
  case st::StructuredNodeKind::While:
  case st::StructuredNodeKind::DoWhile:
  case st::StructuredNodeKind::InfiniteLoop:
    return true;
  default:
    return false;
  }
}

// A control node whose Block metadata names a block outside the target region
// is only wrapping the region from its parent Sequence (for example
// Sequence[BasicBlock(B_parent), If(Block=B_parent, Then=Subtree(R))], where
// collectMatchedBlocks skips B_parent because a sibling BasicBlock owns it).
// An If/Switch with no Block metadata is a synthetic guard (indicator,
// compound, or otherwise unowned condition) and is likewise not the region
// subtree. Such nodes must never be selected as the subtree for the target
// region; otherwise reusing R<id> copies the parent If/Switch around R and
// re-evaluates its condition. Loop nodes keep the explicit-block check because
// their block metadata is only an entry marker and may legitimately be
// invalid while the body owns the target blocks.
bool isExternalRegionControlWrapper(const st::StructuredNode *Node,
                                    const std::set<st::BlockId> &Wanted) {
  if (Node == nullptr || !isControlNodeKind(Node->Kind)) {
    return false;
  }
  if (Node->Kind == st::StructuredNodeKind::If ||
      Node->Kind == st::StructuredNodeKind::Switch) {
    return Node->Block == st::InvalidBlockId ||
           Wanted.count(Node->Block) == 0;
  }
  return Node->Block != st::InvalidBlockId &&
         Wanted.count(Node->Block) == 0;
}

// Collects blocks owned by rendering a subtree. Only BasicBlock nodes own
// blocks directly; control-node Block metadata is used solely as an entry
// marker when the corresponding header block is not already rendered as a
// BasicBlock sibling in the parent Sequence (e.g., a loop header that has no
// separate BasicBlock node). This prevents a control node whose header block
// was already rendered as a preceding sibling from claiming that block twice.
void collectMatchedBlocks(const st::StructuredTree &Tree, st::NodeId Id,
                          const st::StructuredNode *ParentNode,
                          std::set<st::BlockId> &OutSet,
                          std::vector<st::BlockId> &OutOrdered,
                          std::set<st::NodeId> &Visited) {
  const st::StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr || !Visited.insert(Id).second) {
    return;
  }
  auto AddBlock = [&](st::BlockId Block) {
    if (Block != st::InvalidBlockId) {
      OutSet.insert(Block);
      OutOrdered.push_back(Block);
    }
  };
  if (Node->Kind == st::StructuredNodeKind::BasicBlock) {
    AddBlock(Node->Block);
  } else if (Node->Kind == st::StructuredNodeKind::Return ||
             Node->Kind == st::StructuredNodeKind::Unreachable) {
    AddBlock(Node->Block);
  } else if (isControlNodeKind(Node->Kind) &&
             Node->Block != st::InvalidBlockId) {
    bool HasSiblingBasicBlock = false;
    if (ParentNode != nullptr &&
        ParentNode->Kind == st::StructuredNodeKind::Sequence) {
      for (st::NodeId SiblingId : ParentNode->Children) {
        if (SiblingId == Id) {
          continue;
        }
        std::set<st::BlockId> SiblingOwned;
        std::set<st::NodeId> SiblingVisited;
        collectOwnedBlocks(Tree, SiblingId, SiblingOwned, SiblingVisited);
        if (SiblingOwned.count(Node->Block) != 0) {
          HasSiblingBasicBlock = true;
          break;
        }
      }
    }
    if (!HasSiblingBasicBlock) {
      AddBlock(Node->Block);
    }
  }
  for (st::NodeId Child : Node->Children) {
    collectMatchedBlocks(Tree, Child, Node, OutSet, OutOrdered, Visited);
  }
  collectMatchedBlocks(Tree, Node->Then, Node, OutSet, OutOrdered, Visited);
  collectMatchedBlocks(Tree, Node->Else, Node, OutSet, OutOrdered, Visited);
  collectMatchedBlocks(Tree, Node->Body, Node, OutSet, OutOrdered, Visited);
  collectMatchedBlocks(Tree, Node->Default, Node, OutSet, OutOrdered,
                       Visited);
  for (const st::StructuredSwitchCase &Case : Node->StructuredCases) {
    collectMatchedBlocks(Tree, Case.Body, Node, OutSet, OutOrdered, Visited);
  }
}

void collectTreeChildren(const st::StructuredNode &Node,
                         std::vector<st::NodeId> &Out) {
  for (st::NodeId Child : Node.Children) {
    Out.push_back(Child);
  }
  Out.push_back(Node.Then);
  Out.push_back(Node.Else);
  Out.push_back(Node.Body);
  Out.push_back(Node.Default);
  for (const st::StructuredSwitchCase &Case : Node.StructuredCases) {
    Out.push_back(Case.Body);
  }
}

void buildSubtreeParentMap(const st::StructuredTree &Tree, st::NodeId Id,
                           st::NodeId Parent,
                           std::map<st::NodeId, st::NodeId> &Parents,
                           std::vector<st::NodeId> &Order,
                           std::set<st::NodeId> &Visited) {
  const st::StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr || !Visited.insert(Id).second) {
    return;
  }
  Parents.emplace(Id, Parent);
  Order.push_back(Id);
  std::vector<st::NodeId> Children;
  collectTreeChildren(*Node, Children);
  for (st::NodeId Child : Children) {
    if (Child != st::InvalidNodeId) {
      buildSubtreeParentMap(Tree, Child, Id, Parents, Order, Visited);
    }
  }
}

struct RegionSubtreeMatch {
  enum class Kind { None, SingleNode, SequenceSlice };
  Kind kind = Kind::None;
  st::NodeId Node = st::InvalidNodeId;
  st::NodeId ParentSequence = st::InvalidNodeId;
  std::size_t Begin = 0;
  std::size_t End = 0; // exclusive

  bool IsValid() const { return kind != Kind::None; }
};

struct RegionSubtreeCandidate {
  RegionSubtreeMatch Match;
  std::vector<st::NodeId> CoverNodes;
};

enum class SubtreeMatchStatus { NotFound, Unique, Ambiguous };

bool candidateContains(const RegionSubtreeCandidate &Outer,
                       const RegionSubtreeCandidate &Inner,
                       const std::map<st::NodeId, st::NodeId> &Parents) {
  st::NodeId Start = Inner.Match.kind == RegionSubtreeMatch::Kind::SingleNode
                         ? Inner.Match.Node
                         : Inner.Match.ParentSequence;
  if (Start == st::InvalidNodeId) {
    return false;
  }
  for (st::NodeId Covered : Outer.CoverNodes) {
    st::NodeId Current = Start;
    std::set<st::NodeId> Guard;
    while (Current != st::InvalidNodeId && Guard.insert(Current).second) {
      if (Current == Covered) {
        return true;
      }
      auto It = Parents.find(Current);
      if (It == Parents.end() || It->second == Current) {
        break;
      }
      Current = It->second;
    }
  }
  return false;
}

std::string describeMatch(const RegionSubtreeMatch &Match) {
  if (Match.kind == RegionSubtreeMatch::Kind::SingleNode) {
    return "node #" + std::to_string(Match.Node);
  }
  return "sequence #" + std::to_string(Match.ParentSequence) + " children [" +
         std::to_string(Match.Begin) + "," + std::to_string(Match.End) + ")";
}

SubtreeMatchStatus locateRegionSubtree(const st::StructuredTree &Tree,
                                       st::NodeId Root,
                                       const std::vector<st::BlockId> &RegionBlocks,
                                       st::BlockId RegionEntry,
                                       RegionSubtreeMatch &Out,
                                       std::string &Detail) {
  Out = RegionSubtreeMatch{};
  Detail.clear();
  if (Root == st::InvalidNodeId) {
    Detail = "invalid tree root";
    return SubtreeMatchStatus::NotFound;
  }
  const std::set<st::BlockId> Wanted = blockSetOf(RegionBlocks);
  if (Wanted.empty()) {
    Detail = "target region has no blocks";
    return SubtreeMatchStatus::NotFound;
  }

  std::map<st::NodeId, st::NodeId> Parents;
  std::vector<st::NodeId> Order;
  std::set<st::NodeId> Visited;
  buildSubtreeParentMap(Tree, Root, st::InvalidNodeId, Parents, Order,
                        Visited);

  std::vector<RegionSubtreeCandidate> RawCandidates;
  for (st::NodeId Id : Order) {
    const st::StructuredNode *Node = Tree.getNode(Id);
    if (Node == nullptr) {
      continue;
    }
    if (Node->Kind == st::StructuredNodeKind::Sequence) {
      const std::size_t ChildCount = Node->Children.size();
      struct RawSlice {
        std::size_t Begin = 0;
        std::size_t End = 0;
      };
      std::vector<RawSlice> MatchingSlices;
      for (std::size_t Begin = 0; Begin < ChildCount; ++Begin) {
        std::set<st::BlockId> UnionBlocks;
        std::vector<st::BlockId> UnionOrdered;
        std::set<st::NodeId> SliceVisited;
        for (std::size_t End = Begin + 1; End <= ChildCount; ++End) {
          const st::StructuredNode *ChildNode =
              Tree.getNode(Node->Children[End - 1]);
          if (ChildNode == nullptr) {
            continue;
          }
          collectMatchedBlocks(Tree, Node->Children[End - 1], Node,
                               UnionBlocks, UnionOrdered, SliceVisited);
          if (UnionBlocks != Wanted || UnionOrdered.empty() ||
              UnionOrdered.front() != RegionEntry) {
            continue;
          }
          bool HasExternalWrapper = false;
          for (std::size_t Index = Begin; Index < End; ++Index) {
            const st::StructuredNode *SliceNode =
                Tree.getNode(Node->Children[Index]);
            if (isExternalRegionControlWrapper(SliceNode, Wanted)) {
              HasExternalWrapper = true;
              break;
            }
          }
          if (!HasExternalWrapper) {
            MatchingSlices.push_back({Begin, End});
          }
        }
      }
      for (const RawSlice &Slice : MatchingSlices) {
        bool StrictlyContained = false;
        for (const RawSlice &Other : MatchingSlices) {
          if (Other.Begin <= Slice.Begin && Slice.End <= Other.End &&
              (Other.Begin < Slice.Begin || Slice.End < Other.End)) {
            StrictlyContained = true;
            break;
          }
        }
        if (StrictlyContained) {
          continue;
        }
        RegionSubtreeCandidate Candidate;
        Candidate.Match.kind = RegionSubtreeMatch::Kind::SequenceSlice;
        Candidate.Match.ParentSequence = Id;
        Candidate.Match.Begin = Slice.Begin;
        Candidate.Match.End = Slice.End;
        for (std::size_t Index = Slice.Begin; Index < Slice.End; ++Index) {
          Candidate.CoverNodes.push_back(Node->Children[Index]);
        }
        RawCandidates.push_back(std::move(Candidate));
      }
      continue;
    }

    if (isExternalRegionControlWrapper(Node, Wanted)) {
      continue;
    }

    // Non-sequence nodes are matched directly only when they are not already
    // represented by a contiguous slice of their parent Sequence. Loop nodes
    // are kept as candidates too because a loop header block is metadata for
    // the loop tail (DoWhile) and can make the parent slice fail its entry
    // order check while the loop still owns exactly the target blocks.
    auto ParentIt = Parents.find(Id);
    bool ParentIsSequence = false;
    if (ParentIt != Parents.end()) {
      const st::StructuredNode *ParentNode =
          Tree.getNode(ParentIt->second);
      ParentIsSequence =
          ParentNode != nullptr &&
          ParentNode->Kind == st::StructuredNodeKind::Sequence;
    }
    const bool IsLoopNode =
        Node->Kind == st::StructuredNodeKind::While ||
        Node->Kind == st::StructuredNodeKind::DoWhile ||
        Node->Kind == st::StructuredNodeKind::InfiniteLoop;
    if (ParentIsSequence && !IsLoopNode) {
      continue;
    }
    std::set<st::BlockId> Owned;
    std::vector<st::BlockId> Ordered;
    std::set<st::NodeId> OwnedVisited;
    const st::StructuredNode *ParentNode = nullptr;
    if (ParentIt != Parents.end()) {
      ParentNode = Tree.getNode(ParentIt->second);
    }
    collectMatchedBlocks(Tree, Id, ParentNode, Owned, Ordered,
                         OwnedVisited);
    if (Owned != Wanted) {
      continue;
    }
    if (Ordered.empty()) {
      continue;
    }
    bool StartsAtEntry = Ordered.front() == RegionEntry;
    if (!StartsAtEntry && IsLoopNode && Node->Body != st::InvalidNodeId) {
      std::set<st::BlockId> BodyOwned;
      std::vector<st::BlockId> BodyOrdered;
      std::set<st::NodeId> BodyVisited;
      collectMatchedBlocks(Tree, Node->Body, Node, BodyOwned, BodyOrdered,
                           BodyVisited);
      StartsAtEntry = !BodyOrdered.empty() &&
                      BodyOrdered.front() == RegionEntry;
    }
    if (!StartsAtEntry) {
      continue;
    }
    RegionSubtreeCandidate Candidate;
    Candidate.Match.kind = RegionSubtreeMatch::Kind::SingleNode;
    Candidate.Match.Node = Id;
    Candidate.CoverNodes.push_back(Id);
    RawCandidates.push_back(std::move(Candidate));
  }

  // Deduplicate identical matches and keep the outermost nested match when
  // loop/sequence wrappers all own the same target blocks.
  std::vector<RegionSubtreeCandidate> UniqueCandidates;
  for (std::size_t CandidateIndex = 0;
       CandidateIndex < RawCandidates.size(); ++CandidateIndex) {
    const RegionSubtreeCandidate &Candidate = RawCandidates[CandidateIndex];
    bool Duplicate = false;
    for (std::size_t ExistingIndex = 0; ExistingIndex < CandidateIndex;
         ++ExistingIndex) {
      const RegionSubtreeCandidate &Existing = RawCandidates[ExistingIndex];
      if (Existing.Match.kind == Candidate.Match.kind &&
          Existing.Match.Node == Candidate.Match.Node &&
          Existing.Match.ParentSequence == Candidate.Match.ParentSequence &&
          Existing.Match.Begin == Candidate.Match.Begin &&
          Existing.Match.End == Candidate.Match.End) {
        Duplicate = true;
        break;
      }
    }
    if (Duplicate) {
      continue;
    }
    bool InnerOfAnother = false;
    for (std::size_t OtherIndex = 0; OtherIndex < RawCandidates.size();
         ++OtherIndex) {
      if (OtherIndex == CandidateIndex) {
        continue;
      }
      const RegionSubtreeCandidate &Other = RawCandidates[OtherIndex];
      if (Other.Match.kind == Candidate.Match.kind &&
          Other.Match.Node == Candidate.Match.Node &&
          Other.Match.ParentSequence == Candidate.Match.ParentSequence &&
          Other.Match.Begin == Candidate.Match.Begin &&
          Other.Match.End == Candidate.Match.End) {
        continue;
      }
      if (candidateContains(Other, Candidate, Parents) &&
          !candidateContains(Candidate, Other, Parents)) {
        InnerOfAnother = true;
        break;
      }
    }
    if (!InnerOfAnother) {
      UniqueCandidates.push_back(Candidate);
    }
  }

  if (UniqueCandidates.empty()) {
    Detail = "no unique structured subtree matches blocks {" +
             [&]() {
               std::string Text;
               for (st::BlockId Block : RegionBlocks) {
                 if (!Text.empty()) {
                   Text += ", ";
                 }
                 Text += "B" + std::to_string(Block);
               }
               return Text;
             }() +
             "}";
    return SubtreeMatchStatus::NotFound;
  }
  if (UniqueCandidates.size() > 1) {
    Detail = "multiple structured subtrees match blocks {";
    bool First = true;
    for (st::BlockId Block : RegionBlocks) {
      if (!First) {
        Detail += ", ";
      }
      First = false;
      Detail += "B" + std::to_string(Block);
    }
    Detail += "}: ";
    for (std::size_t I = 0; I < UniqueCandidates.size(); ++I) {
      if (I != 0) {
        Detail += "; ";
      }
      Detail += describeMatch(UniqueCandidates[I].Match);
    }
    return SubtreeMatchStatus::Ambiguous;
  }
  Out = UniqueCandidates.front().Match;
  return SubtreeMatchStatus::Unique;
}

bool findRegionSubtreeNode(const st::StructuredTree &Tree, st::NodeId Root,
                           const std::vector<st::BlockId> &RegionBlocks,
                           st::BlockId RegionEntry,
                           RegionSubtreeMatch &Out) {
  std::string Detail;
  SubtreeMatchStatus Status =
      locateRegionSubtree(Tree, Root, RegionBlocks, RegionEntry, Out, Detail);
  if (Status == SubtreeMatchStatus::Unique) {
    return true;
  }
  if (Status == SubtreeMatchStatus::Ambiguous) {
    throw StructuringDriverError(
        "cannot uniquely locate structured subtree for region entry B" +
        std::to_string(RegionEntry) + ": " + Detail);
  }
  throw StructuringDriverError(
      "cannot locate structured subtree for region entry B" +
      std::to_string(RegionEntry) + ": " + Detail);
}

st::NodeId copyStructuredSubtree(const st::StructuredTree &Src,
                                 st::NodeId SrcId, st::StructuredTree &Dst,
                                 std::map<st::NodeId, st::NodeId> &Copied) {
  auto Found = Copied.find(SrcId);
  if (Found != Copied.end()) {
    return Found->second;
  }
  const st::StructuredNode *Source = Src.getNode(SrcId);
  if (Source == nullptr) {
    return st::InvalidNodeId;
  }
  st::StructuredNode Copy = *Source;
  st::NodeId NewId = Dst.addNode(st::StructuredNode{});
  Copied.emplace(SrcId, NewId);
  auto Remap = [&](st::NodeId Child) -> st::NodeId {
    if (Child == st::InvalidNodeId) {
      return st::InvalidNodeId;
    }
    return copyStructuredSubtree(Src, Child, Dst, Copied);
  };
  Copy.Then = Remap(Copy.Then);
  Copy.Else = Remap(Copy.Else);
  Copy.Body = Remap(Copy.Body);
  Copy.Default = Remap(Copy.Default);
  for (st::NodeId &Child : Copy.Children) {
    Child = Remap(Child);
  }
  for (st::StructuredSwitchCase &Case : Copy.StructuredCases) {
    Case.Body = Remap(Case.Body);
  }
  Dst.nodes()[NewId] = std::move(Copy);
  return NewId;
}

void replaceStructuredNodeRef(st::StructuredTree &Tree, st::NodeId OldId,
                              st::NodeId NewId) {
  auto Replace = [&](st::NodeId &Slot) {
    if (Slot == OldId) {
      Slot = NewId;
    }
  };
  for (st::StructuredNode &Node : Tree.nodes()) {
    Replace(Node.Then);
    Replace(Node.Else);
    Replace(Node.Body);
    Replace(Node.Default);
    for (st::NodeId &Child : Node.Children) {
      Replace(Child);
    }
    for (st::StructuredSwitchCase &Case : Node.StructuredCases) {
      Replace(Case.Body);
    }
  }
}

st::NodeId copyRegionMatch(const st::StructuredTree &Src,
                           const RegionSubtreeMatch &Match,
                           st::StructuredTree &Dst,
                           std::map<st::NodeId, st::NodeId> &Copied) {
  if (Match.kind == RegionSubtreeMatch::Kind::SingleNode) {
    return copyStructuredSubtree(Src, Match.Node, Dst, Copied);
  }
  if (Match.kind != RegionSubtreeMatch::Kind::SequenceSlice) {
    return st::InvalidNodeId;
  }
  const st::StructuredNode *Parent = Src.getNode(Match.ParentSequence);
  if (Parent == nullptr ||
      Parent->Kind != st::StructuredNodeKind::Sequence ||
      Match.End > Parent->Children.size() || Match.Begin >= Match.End) {
    return st::InvalidNodeId;
  }
  std::vector<st::NodeId> Children;
  Children.reserve(Match.End - Match.Begin);
  for (std::size_t Index = Match.Begin; Index < Match.End; ++Index) {
    st::NodeId CopiedChild =
        copyStructuredSubtree(Src, Parent->Children[Index], Dst, Copied);
    if (CopiedChild == st::InvalidNodeId) {
      return st::InvalidNodeId;
    }
    Children.push_back(CopiedChild);
  }
  st::StructuredNode Sequence;
  Sequence.Kind = st::StructuredNodeKind::Sequence;
  Sequence.Children = std::move(Children);
  return Dst.addNode(std::move(Sequence));
}

void replaceRegionMatch(st::StructuredTree &Tree,
                        const RegionSubtreeMatch &Match, st::NodeId NewSub) {
  if (Match.kind == RegionSubtreeMatch::Kind::SingleNode) {
    if (Match.Node == Tree.root()) {
      Tree.setRoot(NewSub);
    } else {
      replaceStructuredNodeRef(Tree, Match.Node, NewSub);
    }
    return;
  }
  if (Match.kind != RegionSubtreeMatch::Kind::SequenceSlice ||
      Match.ParentSequence >= Tree.nodes().size()) {
    return;
  }
  st::StructuredNode &Parent = Tree.nodes()[Match.ParentSequence];
  if (Parent.Kind != st::StructuredNodeKind::Sequence ||
      Match.End > Parent.Children.size() || Match.Begin >= Match.End) {
    return;
  }
  std::vector<st::NodeId> Children;
  Children.reserve(Parent.Children.size() - (Match.End - Match.Begin) + 1);
  for (std::size_t Index = 0; Index < Match.Begin; ++Index) {
    Children.push_back(Parent.Children[Index]);
  }
  Children.push_back(NewSub);
  for (std::size_t Index = Match.End; Index < Parent.Children.size();
       ++Index) {
    Children.push_back(Parent.Children[Index]);
  }
  Parent.Children = std::move(Children);
}

bool subtreeContainsLabel(const st::StructuredTree &Tree, st::NodeId Id,
                          std::set<st::NodeId> &Visited) {
  const st::StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr || !Visited.insert(Id).second) {
    return false;
  }
  if (Node->Kind == st::StructuredNodeKind::Label) {
    return true;
  }
  std::vector<st::NodeId> Children;
  collectTreeChildren(*Node, Children);
  for (st::NodeId Child : Children) {
    if (Child != st::InvalidNodeId &&
        subtreeContainsLabel(Tree, Child, Visited)) {
      return true;
    }
  }
  return false;
}

bool subtreeContainsLabel(const st::StructuredTree &Tree, st::NodeId Id) {
  std::set<st::NodeId> Visited;
  return subtreeContainsLabel(Tree, Id, Visited);
}

// The C CFG keeps a no-successor block with statements as Fallthrough (for
// example `call noreturn; unreachable`). CF-GKAT needs a closed terminator for
// such blocks; treating them as Unreachable is the faithful IR semantics.
void normalizeInteractiveCFG(st::StructuredCFG &Cfg) {
  for (st::CFGBlock &Block : Cfg.blocks()) {
    if (Block.Terminator == st::TerminatorKind::Fallthrough &&
        Block.Successors.empty()) {
      Block.Terminator = st::TerminatorKind::Unreachable;
    }
  }
}

void validateNoDuplicateIndicatorDeclarations(
    const sk::Statement &Stmt,
    std::map<std::string, sk::SourceLocation> &FirstDeclarations) {
  switch (Stmt.Kind) {
  case sk::StatementKind::IndicatorDeclaration: {
    auto It = FirstDeclarations.find(Stmt.Name);
    if (It != FirstDeclarations.end()) {
      throw StructuringDriverError(
          "indicator variable '" + Stmt.Name +
          "' is declared more than once in this override at " +
          std::to_string(Stmt.Loc.Line) + ":" +
          std::to_string(Stmt.Loc.Column) + " (first declared at " +
          std::to_string(It->second.Line) + ":" +
          std::to_string(It->second.Column) + ")");
    }
    FirstDeclarations.emplace(Stmt.Name, Stmt.Loc);
    break;
  }
  case sk::StatementKind::Block:
    for (const sk::StatementPtr &Child : Stmt.Statements) {
      if (Child) {
        validateNoDuplicateIndicatorDeclarations(*Child, FirstDeclarations);
      }
    }
    break;
  case sk::StatementKind::If:
  case sk::StatementKind::While:
  case sk::StatementKind::DoWhile:
    if (Stmt.Body) {
      validateNoDuplicateIndicatorDeclarations(*Stmt.Body, FirstDeclarations);
    }
    if (Stmt.Else) {
      validateNoDuplicateIndicatorDeclarations(*Stmt.Else, FirstDeclarations);
    }
    break;
  case sk::StatementKind::Switch:
    for (const sk::SwitchGroup &Group : Stmt.Groups) {
      for (const sk::StatementPtr &Child : Group.Body) {
        if (Child) {
          validateNoDuplicateIndicatorDeclarations(*Child, FirstDeclarations);
        }
      }
    }
    break;
  case sk::StatementKind::Label:
    if (Stmt.Body) {
      validateNoDuplicateIndicatorDeclarations(*Stmt.Body, FirstDeclarations);
    }
    break;
  default:
    break;
  }
}

void validateNoDuplicateIndicatorDeclarations(
    const sk::SkeletonProgram &Program) {
  std::map<std::string, sk::SourceLocation> FirstDeclarations;
  for (const sk::StatementPtr &Stmt : Program.Statements) {
    if (Stmt) {
      validateNoDuplicateIndicatorDeclarations(*Stmt, FirstDeclarations);
    }
  }
}

class StructuringDriverAdapter {
  CFG &Cfg;
  clang::ASTContext &Ctx;
  StructuringDriver &SA;
  SAFuncContext &FCtx;

  std::vector<clang::Stmt *> Payloads;
  st::StructuredCFG SharedCfg;
  std::map<st::VVarId, clang::VarDecl *> DephicationVarDecls;
  std::map<clang::VarDecl *, clang::DeclStmt *> CopiedDephicationDecls;
  std::map<st::BlockId, clang::LabelStmt *> Labels;
  std::map<clang::ValueDecl *, st::PayloadRef> ConditionDeclPayloads;
  std::map<std::string, st::PayloadRef> ConditionIntegerPayloads;
  std::map<std::string, clang::VarDecl *> SkeletonIndicatorVars;
  std::set<std::string> SkeletonIndicatorDeclared;
  std::size_t CurrentOverrideIndex = 0;
  // RetDupPass can clone one default return into two AST nodes; keep the
  // payloads separate for rendering, but share origin for simple return values.
  std::optional<st::PayloadRef> SimpleVoidReturnPayload;
  std::map<clang::ValueDecl *, st::PayloadRef> SimpleReturnDeclPayloads;
  std::map<std::string, st::PayloadRef> SimpleReturnIntegerPayloads;
  // P1 merge-graph work needs a shared identity for obviously identical call
  // statements. Keep this intentionally narrow: direct zero-argument calls only.
  std::map<clang::FunctionDecl *, st::PayloadRef> SimpleCallPayloads;
  std::set<st::BlockId> TargetedLabels;
  // Full-tree goto target counts; used to avoid removing a label that is
  // still referenced from another rendered region.
  std::map<st::BlockId, unsigned> TargetedLabelCounts;
  // A targeted break can be rendered as an early return.  Remember the original
  // terminal block so the later sequence walk does not print that return again.
  std::set<st::BlockId> InlinedTerminalTargets;
  // SAILR deoptimization runs on its own copy of StructuredCFG, producing new
  // block ids that are not present in SharedCfg.  Remember blocks (including
  // empty trap blocks with no payloads) that came from a block with an
  // Unreachable terminator so copied terminal blocks still render
  // `__builtin_unreachable()`.
  std::set<st::BlockId> UnreachableBlockIds;
  // A structured subtree may be rendered from more than one place (for
  // example when a switch default/case pair or a region fallback reuses one
  // subtree).  Emit each LabelStmt at most once so one function never prints
  // the same label twice.
  std::set<clang::LabelStmt *> EmittedLabelStmts;
  // Blocks that already own an explicit Label node in the structured tree.
  std::set<st::BlockId> LabelNodeBlocks;
  // Synthetic `void __builtin_unreachable(void)` declaration used when an
  // Unreachable node is rendered. Kept out of the printed declaration lists
  // and referenced only by the generated CallExpr.
  clang::FunctionDecl *UnreachableFunctionDecl = nullptr;

  // Some cleanup rules can leave loop-control nodes outside real loops; this
  // tracks where break/continue can be emitted as C syntax.
  struct RenderContext {
    bool Breakable = false;
    bool Continuable = false;
    st::BlockId BreakTarget = st::InvalidBlockId;
    // CFG block that execution reaches when the current statement falls
    // through normally. Used to decide whether an If node with only a Then
    // branch needs an explicit follow goto.
    st::BlockId FallthroughBlock = st::InvalidBlockId;
    bool MaterializeFollowGotos = true;
  };

public:
  StructuringDriverAdapter(StructuringDriver &SA, SAFuncContext &FCtx)
      : Cfg(SA.getRenderCFG()), Ctx(SA.getRenderASTContext()), SA(SA),
        FCtx(FCtx) {}

  void execute() {
    std::unique_ptr<st::Structurer> Structurer =
        st::createStructurer(SA.getStructurerName());
    assert(Structurer != nullptr);
    SharedCfg = buildCFG();
    const Options &Opts = SA.getOptions();
    const bool CaptureRequested =
        ActiveInteractiveCapture != nullptr &&
        ActiveInteractiveCapture->Active &&
        ActiveInteractiveCapture->FunctionName ==
            SA.getFunctionName().str();
    st::StructuredCFG InteractiveCfg;
    st::RegionTree BaseRegions;
    if (CaptureRequested || !Opts.StructuringConfigPath.empty()) {
      InteractiveCfg = SharedCfg;
      normalizeInteractiveCFG(InteractiveCfg);
      BaseRegions = st::RegionIdentifier::identifyRoot(InteractiveCfg);
    }
    if (CaptureRequested) {
      ActiveInteractiveCapture->Cfg = InteractiveCfg;
      ActiveInteractiveCapture->Regions = BaseRegions;
      ActiveInteractiveCapture->Payloads = Payloads;
      ActiveInteractiveCapture->Ctx = &Ctx;
      ActiveInteractiveCapture->Captured = true;
    }
    auto MaterializeHook =
        [this](const st::PayloadMaterializeContext &Context,
               st::PayloadMaterializeKind, st::PayloadRef Payload,
               std::size_t) -> std::optional<st::PayloadRef> {
      return materializePayload(Context, Payload);
    };
    SharedCfg.setPayloadMaterializeHook(
        MaterializeHook, /*SupportsPredecessorRewrite=*/true,
        /*SupportsGroupedPredecessorRewrite=*/true);
    SharedCfg.setPayloadMaterializeResultHook(
        [this](const st::PayloadMaterializeContext &Context,
               st::PayloadMaterializeResult Result,
               const std::vector<st::PayloadRef> &) {
          if (Result != st::PayloadMaterializeResult::Committed ||
              Context.CopyBlock == st::InvalidBlockId) {
            return;
          }
          const bool SourceUnreachable =
              Context.OriginalTerminator == st::TerminatorKind::Unreachable ||
              Context.NewTerminator == st::TerminatorKind::Unreachable ||
              (Context.CopiedFromBlock != st::InvalidBlockId &&
               UnreachableBlockIds.count(Context.CopiedFromBlock) != 0) ||
              (Context.SourceBlock != st::InvalidBlockId &&
               UnreachableBlockIds.count(Context.SourceBlock) != 0);
          if (SourceUnreachable) {
            UnreachableBlockIds.insert(Context.CopyBlock);
          }
        });
    st::StructuredTree Tree;
    bool TreeInitialized = false;

    if (!Opts.StructuringConfigPath.empty()) {
      std::string Error;
      std::optional<inter::StructuringConfig> Config =
          inter::loadStructuringConfigFile(Opts.StructuringConfigPath, &Error);
      if (!Config.has_value()) {
        throw StructuringDriverError(
            "failed to load structuring config '" +
            Opts.StructuringConfigPath + "': " + Error);
      }
      const std::string CurrentFunctionName = SA.getFunctionName().str();
      std::vector<std::string> CandidateKeys;
      CandidateKeys.push_back(CurrentFunctionName);
      auto AliasIt =
          Opts.structuring_function_aliases.find(CurrentFunctionName);
      if (AliasIt != Opts.structuring_function_aliases.end()) {
        for (const std::string &Alias : AliasIt->second) {
          if (std::find(CandidateKeys.begin(), CandidateKeys.end(), Alias) ==
              CandidateKeys.end()) {
            CandidateKeys.push_back(Alias);
          }
        }
      }
      std::vector<const std::string *> MatchedKeys;
      for (const std::string &Key : CandidateKeys) {
        if (Config->Functions.find(Key) != Config->Functions.end()) {
          MatchedKeys.push_back(&Key);
        }
      }
      if (MatchedKeys.size() > 1) {
        std::string KeysText;
        for (const std::string *Key : MatchedKeys) {
          if (!KeysText.empty()) {
            KeysText += ", ";
          }
          KeysText += "'" + *Key + "'";
        }
        throw StructuringDriverError(
            "ambiguous structuring config for function '" +
            CurrentFunctionName + "': multiple matching entries in '" +
            Opts.StructuringConfigPath + "' (" + KeysText +
            "); keep exactly one function key");
      }
      if (MatchedKeys.size() == 1) {
        const std::string &MatchedKey = *MatchedKeys.front();
        auto FuncIt = Config->Functions.find(MatchedKey);
        std::size_t OverrideIndex = 0;
        for (const inter::StructuringOverride &Override :
             FuncIt->second.Overrides) {
          SkeletonIndicatorVars.clear();
          SkeletonIndicatorDeclared.clear();
          CurrentOverrideIndex = OverrideIndex;
          inter::RegionView View;
          if (!buildRegionViewFromOverride(InteractiveCfg, BaseRegions,
                                           Override, View, Error)) {
            throw StructuringDriverError("function '" +
                                         SA.getFunctionName().str() +
                                         "': " + Error);
          }
          inter::RegionCheckResult Check =
              inter::verifyRegionSkeleton(InteractiveCfg, View,
                                          Override.Skeleton);
          if (!Check.Ok) {
            std::string Message =
                "function '" + SA.getFunctionName().str() +
                "' skeleton override for entry B" +
                std::to_string(Override.RegionEntry) +
                " failed CF-GKAT verification";
            if (!Check.ParseDiagnostics.empty()) {
              for (const sk::SkeletonDiagnostic &Diag :
                   Check.ParseDiagnostics) {
                Message += "\n  " + Diag.toString();
              }
            } else if (!Check.Verify.Error.empty()) {
              Message += "\n  verification error: " + Check.Verify.Error;
            } else if (Check.Verify.Witness.has_value()) {
              Message += "\n" +
                         inter::formatCounterexample(
                             View, *Check.Verify.Witness,
                             Check.IndicatorNames);
            }
            throw StructuringDriverError(Message);
          }

          st::StructuredTree OverrideTree;
          st::NodeId OverrideRoot = st::InvalidNodeId;
          if (!buildSkeletonTree(View, InteractiveCfg, BaseRegions, Override,
                                 Check.Program, Structurer.get(), OverrideTree,
                                 OverrideRoot, Error)) {
            throw StructuringDriverError(
                "function '" + SA.getFunctionName().str() +
                "': failed to build structured tree from skeleton: " + Error);
          }
          const bool IsRootOverride =
              View.Region == BaseRegions.root();
          if (IsRootOverride) {
            Tree = std::move(OverrideTree);
            Tree.setRoot(OverrideRoot);
            TreeInitialized = true;
          } else {
            if (!TreeInitialized) {
              Tree = Structurer->structure(SharedCfg);
              TreeInitialized = true;
            }
            RegionSubtreeMatch Match;
            try {
              findRegionSubtreeNode(Tree, Tree.root(), Override.Blocks,
                                    Override.RegionEntry, Match);
            } catch (const StructuringDriverError &LocateError) {
              throw StructuringDriverError(
                  "function '" + SA.getFunctionName().str() + "': " +
                  LocateError.what());
            }
            std::map<st::NodeId, st::NodeId> Copied;
            st::NodeId NewSub = copyStructuredSubtree(
                OverrideTree, OverrideRoot, Tree, Copied);
            if (NewSub == st::InvalidNodeId) {
              throw StructuringDriverError(
                  "function '" + SA.getFunctionName().str() +
                  "': failed to copy skeleton subtree into structured tree");
            }
            replaceRegionMatch(Tree, Match, NewSub);
          }
          ++OverrideIndex;
        }
      }
    }
    if (!TreeInitialized) {
      Tree = Structurer->structure(SharedCfg);
    }
    {
      // Replaced subtrees stay in Tree.nodes(), so scan only nodes reachable
      // from the current root; otherwise an orphaned Label node suppresses the
      // synthetic entry label that a remaining Goto still targets.
      std::map<st::NodeId, st::NodeId> ReachableParents;
      std::vector<st::NodeId> ReachableOrder;
      std::set<st::NodeId> ReachableVisited;
      buildSubtreeParentMap(Tree, Tree.root(), st::InvalidNodeId,
                            ReachableParents, ReachableOrder,
                            ReachableVisited);
      for (st::NodeId Id : ReachableOrder) {
        const st::StructuredNode *N = Tree.getNode(Id);
        if (N != nullptr && N->Kind == st::StructuredNodeKind::Label &&
            N->Block != st::InvalidBlockId) {
          LabelNodeBlocks.insert(N->Block);
        }
      }
    }
    collectGotoTargets(Tree, Tree.root(), {});
    std::vector<clang::Stmt *> Stmts;
    renderNode(Tree, Tree.root(), Stmts, {});
    while (foldGuardedGotoOverReturn(Stmts)) {
    }
    // The root sequence is rendered straight into Stmts (no enclosing
    // renderCompound), so apply the same precise unreachable-tail
    // drop here: Phoenix cleanup conservatively retains labelled
    // chunks whose goto may still be created by a parent region, and
    // dead tails after a top-level return must not leak into output.
    dropUnreachableRenderedStmts(Stmts);
    cleanupRenderedStatements(Ctx, Stmts);
    prependUsedCopiedDephicationDecls(Stmts);
    replaceCFG(std::move(Stmts));
  }

private:
  st::PayloadRef addPayload(clang::Stmt *Stmt) {
    if (Stmt == nullptr) {
      return {};
    }
    Payloads.push_back(Stmt);
    return {Payloads.size() - 1};
  }

  void setSimpleReturnOrigin(st::StructuredCFG &Cfg, st::PayloadRef Payload,
                             clang::ReturnStmt *Ret) {
    if (!Payload.isValid() || Ret == nullptr) {
      return;
    }

    clang::Expr *Value = Ret->getRetValue();
    if (Value == nullptr) {
      if (!SimpleVoidReturnPayload.has_value()) {
        SimpleVoidReturnPayload = Payload;
        return;
      }
      Cfg.setPayloadOrigin(Payload.Id, SimpleVoidReturnPayload->Id);
      return;
    }

    clang::Expr *NoCastValue = getNoCast(Value);
    if (auto *Literal =
            llvm::dyn_cast_or_null<clang::IntegerLiteral>(NoCastValue)) {
      std::string Key = llvm::toString(Literal->getValue(), 10,
                                       /*isSigned=*/false);
      auto It = SimpleReturnIntegerPayloads.find(Key);
      if (It == SimpleReturnIntegerPayloads.end()) {
        SimpleReturnIntegerPayloads.emplace(std::move(Key), Payload);
        return;
      }

      Cfg.setPayloadOrigin(Payload.Id, It->second.Id);
      return;
    }

    auto *DeclRef =
        llvm::dyn_cast_or_null<clang::DeclRefExpr>(NoCastValue);
    if (DeclRef == nullptr || DeclRef->getDecl() == nullptr) {
      return;
    }

    clang::ValueDecl *Decl = DeclRef->getDecl();
    auto It = SimpleReturnDeclPayloads.find(Decl);
    if (It == SimpleReturnDeclPayloads.end()) {
      SimpleReturnDeclPayloads.emplace(Decl, Payload);
      return;
    }
    Cfg.setPayloadOrigin(Payload.Id, It->second.Id);
  }

  void setSimpleCallOrigin(st::StructuredCFG &Cfg, st::PayloadRef Payload,
                           clang::Stmt *Stmt) {
    if (!Payload.isValid()) {
      return;
    }

    clang::FunctionDecl *Callee = directZeroArgCallee(simpleCallExpr(Stmt));
    if (Callee == nullptr) {
      return;
    }

    auto It = SimpleCallPayloads.find(Callee);
    if (It == SimpleCallPayloads.end()) {
      SimpleCallPayloads.emplace(Callee, Payload);
      return;
    }
    Cfg.setPayloadOrigin(Payload.Id, It->second.Id);
  }

  st::PayloadRef addConditionComparedPayload(clang::Expr *Expr) {
    auto *DeclRef =
        llvm::dyn_cast_or_null<clang::DeclRefExpr>(getNoCast(Expr));
    if (DeclRef == nullptr) {
      return addPayload(Expr);
    }

    clang::ValueDecl *Decl = DeclRef->getDecl();
    auto It = ConditionDeclPayloads.find(Decl);
    if (It != ConditionDeclPayloads.end()) {
      return It->second;
    }

    st::PayloadRef Payload = addPayload(Expr);
    ConditionDeclPayloads.emplace(Decl, Payload);
    return Payload;
  }

  st::PayloadRef addConditionIntegerPayload(clang::IntegerLiteral *Literal) {
    std::string Key = llvm::toString(Literal->getValue(), 10,
                                    /*isSigned=*/false);
    auto It = ConditionIntegerPayloads.find(Key);
    if (It != ConditionIntegerPayloads.end()) {
      return It->second;
    }

    st::PayloadRef Payload = addPayload(Literal);
    ConditionIntegerPayloads.emplace(std::move(Key), Payload);
    return Payload;
  }

  clang::Stmt *getPayload(st::PayloadRef Ref) const {
    if (!Ref.isValid()) {
      return nullptr;
    }
    assert(Ref.Id < Payloads.size());
    return Payloads[Ref.Id];
  }

  clang::Expr *requireExprPayload(st::PayloadRef Ref,
                                  const std::string &Context) const {
    if (!Ref.isValid()) {
      throw StructuringDriverError(Context +
                                   ": condition payload is empty");
    }
    if (Ref.Id >= Payloads.size()) {
      throw StructuringDriverError(
          Context + ": payload#" + std::to_string(Ref.Id) +
          " is out of range");
    }
    clang::Stmt *Payload = Payloads[Ref.Id];
    if (Payload == nullptr) {
      throw StructuringDriverError(
          Context + ": payload#" + std::to_string(Ref.Id) +
          " is null (expected an expression)");
    }
    auto *Expr = llvm::dyn_cast<clang::Expr>(Payload);
    if (Expr == nullptr) {
      throw StructuringDriverError(
          Context + ": payload#" + std::to_string(Ref.Id) +
          " is not a Clang expression");
    }
    return Expr;
  }

  void validateViewConditionPayloads(const inter::RegionView &View) const {
    for (const auto &Entry : View.CondPayloads) {
      requireExprPayload(Entry.second,
                         "condition c" + std::to_string(Entry.first));
    }
    for (const auto &Entry : View.SwitchPayloads) {
      requireExprPayload(Entry.second,
                         "switch s" + std::to_string(Entry.first));
    }
    for (const auto &SwitchEntry : View.SwitchCasePayloads) {
      for (const auto &CaseEntry : SwitchEntry.second) {
        requireExprPayload(
            CaseEntry.second,
            "switch s" + std::to_string(SwitchEntry.first) + " case " +
                std::to_string(CaseEntry.first));
      }
    }
  }

  clang::Expr *makeSkeletonIntLiteral(std::int64_t Value) {
    llvm::APInt Bits(32, static_cast<std::uint64_t>(Value),
                     /*isSigned=*/true);
    return clang::IntegerLiteral::Create(Ctx, Bits, Ctx.IntTy,
                                         clang::SourceLocation());
  }

  std::set<std::string> collectUsedLocalNames() {
    std::set<std::string> Used;
    clang::FunctionDecl *FD = SA.getFunctionDecl();
    if (FD != nullptr) {
      for (clang::ParmVarDecl *Param : FD->parameters()) {
        if (Param != nullptr && Param->getIdentifier() != nullptr) {
          Used.insert(Param->getNameAsString());
        }
      }
      for (clang::Decl *Decl : FD->decls()) {
        if (auto *Var = llvm::dyn_cast_or_null<clang::VarDecl>(Decl);
            Var != nullptr && Var->getIdentifier() != nullptr) {
          Used.insert(Var->getNameAsString());
        }
      }
    }
    std::set<clang::ValueDecl *> Decls;
    DeclRefCollector Collector(Decls);
    for (clang::Stmt *Stmt : Payloads) {
      if (Stmt != nullptr) {
        Collector.TraverseStmt(Stmt);
      }
    }
    for (clang::ValueDecl *Decl : Decls) {
      if (auto *Var = llvm::dyn_cast_or_null<clang::VarDecl>(Decl);
          Var != nullptr && Var->getIdentifier() != nullptr) {
        Used.insert(Var->getNameAsString());
      }
    }
    for (const auto &Entry : SkeletonIndicatorVars) {
      if (Entry.second != nullptr &&
          Entry.second->getIdentifier() != nullptr) {
        Used.insert(Entry.second->getNameAsString());
      }
    }
    return Used;
  }

  clang::VarDecl *getOrCreateSkeletonIndicator(const std::string &Name) {
    auto It = SkeletonIndicatorVars.find(Name);
    if (It != SkeletonIndicatorVars.end()) {
      return It->second;
    }
    std::set<std::string> Used = collectUsedLocalNames();
    std::string Base = "__notdec_ind_" +
                       std::to_string(CurrentOverrideIndex) + "_" + Name;
    std::string CName = Base;
    unsigned Suffix = 1;
    while (Used.count(CName) != 0) {
      CName = Base + "_" + std::to_string(Suffix++);
    }
    clang::IdentifierInfo *II = &Ctx.Idents.get(CName);
    clang::VarDecl *Decl = clang::VarDecl::Create(
        Ctx, SA.getFunctionDecl(), clang::SourceLocation(),
        clang::SourceLocation(), II, Ctx.IntTy, nullptr, clang::SC_None);
    SkeletonIndicatorVars.emplace(Name, Decl);
    return Decl;
  }

  clang::Expr *buildSkeletonConditionExpr(const sk::ConditionPtr &Condition,
                                          const inter::RegionView &View) {
    if (!Condition) {
      return makeSkeletonIntLiteral(1);
    }
    switch (Condition->Kind) {
    case sk::ConditionKind::Constant:
      return makeSkeletonIntLiteral(Condition->ConstantValue ? 1 : 0);
    case sk::ConditionKind::CondRef: {
      auto It = View.CondPayloads.find(Condition->Cond);
      if (It == View.CondPayloads.end()) {
        throw StructuringDriverError(
            "condition c" + std::to_string(Condition->Cond) +
            " has no payload in the region view");
      }
      return requireExprPayload(
          It->second, "condition c" + std::to_string(Condition->Cond));
    }
    case sk::ConditionKind::IndicatorCompare: {
      clang::VarDecl *Var = getOrCreateSkeletonIndicator(Condition->Indicator);
      clang::Expr *Lhs = makeDeclRefExpr(Var);
      clang::Expr *Rhs = makeSkeletonIntLiteral(Condition->Value);
      clang::BinaryOperatorKind Op =
          Condition->Compare == sk::CompareKind::Equal ? clang::BO_EQ
                                                       : clang::BO_NE;
      return createBinaryOperator(Ctx, Lhs, Rhs, Op, Ctx.IntTy,
                                  clang::VK_PRValue);
    }
    case sk::ConditionKind::Not: {
      clang::Expr *Inner =
          buildSkeletonConditionExpr(Condition->Left, View);
      if (Inner == nullptr) {
        return nullptr;
      }
      return createUnaryOperator(Ctx, Inner, clang::UO_LNot, Ctx.IntTy,
                                 clang::VK_PRValue);
    }
    case sk::ConditionKind::And:
    case sk::ConditionKind::Or: {
      clang::Expr *Lhs =
          buildSkeletonConditionExpr(Condition->Left, View);
      clang::Expr *Rhs =
          buildSkeletonConditionExpr(Condition->Right, View);
      if (Lhs == nullptr || Rhs == nullptr) {
        return nullptr;
      }
      clang::BinaryOperatorKind Op = Condition->Kind == sk::ConditionKind::And
                                         ? clang::BO_LAnd
                                         : clang::BO_LOr;
      return createBinaryOperator(Ctx, Lhs, Rhs, Op, Ctx.IntTy,
                                  clang::VK_PRValue);
    }
    }
    return nullptr;
  }

  std::optional<st::PayloadRef> materializeSkeletonRequest(
      const sk::MaterializationRequest &Request,
      const inter::RegionView &View) {
    clang::Stmt *Stmt = nullptr;
    switch (Request.Kind) {
    case sk::MaterializationKind::CompoundCondition: {
      clang::Expr *Expr =
          buildSkeletonConditionExpr(Request.Condition, View);
      if (Expr == nullptr) {
        return std::nullopt;
      }
      Stmt = Expr;
      break;
    }
    case sk::MaterializationKind::ConstantCondition: {
      bool Value =
          Request.Condition &&
                  Request.Condition->Kind == sk::ConditionKind::Constant
              ? Request.Condition->ConstantValue
              : false;
      Stmt = makeSkeletonIntLiteral(Value ? 1 : 0);
      break;
    }
    case sk::MaterializationKind::IndicatorCondition: {
      if (!Request.Condition ||
          Request.Condition->Kind != sk::ConditionKind::IndicatorCompare) {
        return std::nullopt;
      }
      clang::VarDecl *Var =
          getOrCreateSkeletonIndicator(Request.Condition->Indicator);
      clang::Expr *Lhs = makeDeclRefExpr(Var);
      clang::Expr *Rhs =
          makeSkeletonIntLiteral(Request.Condition->Value);
      clang::BinaryOperatorKind Op =
          Request.Condition->Compare == sk::CompareKind::Equal
              ? clang::BO_EQ
              : clang::BO_NE;
      Stmt = createBinaryOperator(Ctx, Lhs, Rhs, Op, Ctx.IntTy,
                                  clang::VK_PRValue);
      break;
    }
    case sk::MaterializationKind::IndicatorDeclaration: {
      if (!SkeletonIndicatorDeclared.insert(Request.Indicator).second) {
        throw StructuringDriverError(
            "indicator variable '" + Request.Indicator +
            "' is declared more than once in this override at " +
            std::to_string(Request.Loc.Line) + ":" +
            std::to_string(Request.Loc.Column));
      }
      clang::VarDecl *Var = getOrCreateSkeletonIndicator(Request.Indicator);
      if (Var->getInit() != nullptr) {
        throw StructuringDriverError(
            "indicator variable '" + Request.Indicator +
            "' would be initialized more than once at " +
            std::to_string(Request.Loc.Line) + ":" +
            std::to_string(Request.Loc.Column));
      }
      Var->setInit(makeSkeletonIntLiteral(Request.Value));
      Stmt = new (Ctx)
          clang::DeclStmt(clang::DeclGroupRef(Var), clang::SourceLocation(),
                          clang::SourceLocation());
      break;
    }
    case sk::MaterializationKind::IndicatorAssignment: {
      clang::VarDecl *Var = getOrCreateSkeletonIndicator(Request.Indicator);
      Stmt = createBinaryOperator(
          Ctx, makeDeclRefExpr(Var), makeSkeletonIntLiteral(Request.Value),
          clang::BO_Assign, Ctx.IntTy, clang::VK_LValue);
      break;
    }
    case sk::MaterializationKind::FoldedRegion:
      return std::nullopt;
    }
    if (Stmt == nullptr) {
      return std::nullopt;
    }
    return addPayload(Stmt);
  }

  bool buildSkeletonTree(const inter::RegionView &View,
                         const st::StructuredCFG &InteractiveCfg,
                         const st::RegionTree &Regions,
                         const inter::StructuringOverride &Override,
                         const sk::SkeletonProgram &Program,
                         st::Structurer *Structurer,
                         st::StructuredTree &OutTree, st::NodeId &OutRoot,
                         std::string &Error) {
    (void)Override;
    validateViewConditionPayloads(View);
    validateNoDuplicateIndicatorDeclarations(Program);
    sk::StructuredTreeBuildOptions Options;
    Options.Validation.AllowedBlocks = View.AllowedBlocks;
    Options.Validation.AllowedRegions = View.AllowedRegions;
    Options.Validation.AllowedConds = View.AllowedConds;
    Options.Validation.AllowedSwitches = View.AllowedSwitches;
    Options.RequireBlockInCFG = true;
    Options.BlockPayloads =
        [](st::BlockId Id, const st::StructuredCFG &Cfg)
        -> std::vector<st::PayloadRef> {
      if (const st::CFGBlock *Body = Cfg.getBodyBlock(Id)) {
        return Body->Statements;
      }
      if (const st::CFGBlock *Block = Cfg.getBlock(Id)) {
        return Block->Statements;
      }
      return {};
    };
    Options.ConditionPayload =
        [&View](sk::CondId Id, const st::StructuredCFG &) -> st::PayloadRef {
      auto It = View.CondPayloads.find(Id);
      if (It == View.CondPayloads.end()) {
        throw StructuringDriverError(
            "condition c" + std::to_string(Id) +
            " has no payload in the region view");
      }
      return It->second;
    };
    Options.SwitchPayload =
        [this, &View](sk::SwitchId Id,
                      const st::StructuredCFG &) -> st::PayloadRef {
      auto It = View.SwitchPayloads.find(Id);
      if (It == View.SwitchPayloads.end()) {
        throw StructuringDriverError(
            "switch s" + std::to_string(Id) +
            " has no payload in the region view");
      }
      requireExprPayload(It->second, "switch s" + std::to_string(Id));
      return It->second;
    };
    Options.SwitchCasePayload =
        [this, &View](sk::SwitchId Id, std::int64_t Value,
                      const st::StructuredCFG &) -> st::PayloadRef {
      auto SwitchIt = View.SwitchCasePayloads.find(Id);
      if (SwitchIt == View.SwitchCasePayloads.end()) {
        return {};
      }
      auto CaseIt = SwitchIt->second.find(Value);
      if (CaseIt == SwitchIt->second.end()) {
        return {};
      }
      requireExprPayload(
          CaseIt->second,
          "switch s" + std::to_string(Id) + " case " +
              std::to_string(Value));
      return CaseIt->second;
    };
    Options.ResolveCondBlock = [&View](sk::CondId Id) -> st::BlockId {
      auto It = View.CondSourceBlocks.find(Id);
      return It == View.CondSourceBlocks.end() ? st::InvalidBlockId
                                                : It->second;
    };
    Options.ResolveSwitchBlock = [&View](sk::SwitchId Id) -> st::BlockId {
      auto It = View.SwitchSourceBlocks.find(Id);
      return It == View.SwitchSourceBlocks.end() ? st::InvalidBlockId
                                                  : It->second;
    };
    Options.Materialize =
        [this, &View](const sk::MaterializationRequest &Request)
        -> std::optional<st::PayloadRef> {
      return materializeSkeletonRequest(Request, View);
    };
    std::optional<st::StructuredTree> FoldSourceTree;
    if (!View.FoldedRegions.empty() && Structurer != nullptr) {
      FoldSourceTree = Structurer->structure(SharedCfg);
    }
    std::map<st::RegionId, std::size_t> FoldedRegionBuildCounts;
    Options.BuildRegion =
        [this, &Regions, &FoldSourceTree, &FoldedRegionBuildCounts](
            st::RegionId Id, st::StructuredTree &Tree,
            const st::StructuredCFG &Cfg) -> st::NodeId {
      const st::Region *Region = Regions.getRegion(Id);
      if (Region == nullptr) {
        return st::InvalidNodeId;
      }
      const std::size_t BuildCount = ++FoldedRegionBuildCounts[Id];
      const st::BlockId RegionEntry =
          Region->Head != st::InvalidBlockId
              ? Region->Head
              : (Region->Blocks.empty() ? st::InvalidBlockId
                                        : Region->Blocks.front());
      st::NodeId Result = st::InvalidNodeId;
      if (FoldSourceTree.has_value()) {
        RegionSubtreeMatch Match;
        std::string Detail;
        SubtreeMatchStatus Status = locateRegionSubtree(
            *FoldSourceTree, FoldSourceTree->root(), Region->Blocks,
            RegionEntry, Match, Detail);
        if (Status == SubtreeMatchStatus::Ambiguous) {
          throw StructuringDriverError(
              "function '" + SA.getFunctionName().str() +
              "': folded region R" + std::to_string(Id) +
              " is ambiguous: " + Detail);
        }
        if (Status == SubtreeMatchStatus::Unique) {
          std::map<st::NodeId, st::NodeId> Copied;
          Result = copyRegionMatch(*FoldSourceTree, Match, Tree, Copied);
        }
      }
      if (Result == st::InvalidNodeId) {
        st::GotoStructurer RegionStructurer;
        Result = RegionStructurer.structureRegion(Cfg, *Region, Tree);
      }
      if (Result != st::InvalidNodeId && BuildCount > 1 &&
          subtreeContainsLabel(Tree, Result)) {
        throw StructuringDriverError(
            "function '" + SA.getFunctionName().str() +
            "': folded region R" + std::to_string(Id) +
            " is referenced multiple times in one skeleton and contains "
            "Label nodes; label deduplication would point gotos at the wrong "
            "copy");
      }
      return Result;
    };

    sk::StructuredTreeBuildResult Result =
        sk::buildStructuredTree(Program, InteractiveCfg, Options);
    if (!Result.ok()) {
      Error.clear();
      for (const sk::SkeletonDiagnostic &Diag : Result.Diagnostics) {
        if (!Error.empty()) {
          Error += "\n";
        }
        Error += Diag.toString();
      }
      return false;
    }
    for (const sk::MaterializationRequest &Request :
         Result.MaterializationRequests) {
      if (!Request.Resolved) {
        throw StructuringDriverError(
            "function '" + SA.getFunctionName().str() +
            "': failed to materialize '" + Request.Text + "' at " +
            std::to_string(Request.Loc.Line) + ":" +
            std::to_string(Request.Loc.Column));
      }
    }
    OutTree = std::move(Result.Tree);
    OutRoot = Result.Root;
    return true;
  }

  std::optional<st::PayloadRef> materializePayload(
      const st::PayloadMaterializeContext &Context, st::PayloadRef Payload) {
    if (!Payload.isValid()) {
      return Payload;
    }

    clang::Stmt *Stmt = Payloads[Payload.Id];
    std::map<clang::ValueDecl *, clang::ValueDecl *> Replacements =
        dephicationDeclReplacements(Context);
    if (!Replacements.empty()) {
      clang::StmtResult Rewritten =
          rewriteDeclRefs(Stmt, std::move(Replacements));
      if (Rewritten.isInvalid()) {
        return std::nullopt;
      }
      Stmt = Rewritten.get();
    }

    Payloads.push_back(Stmt);
    return st::PayloadRef{Payloads.size() - 1};
  }

  std::optional<st::ConditionCompareKind>
  conditionCompareKindFromBinaryOperator(clang::BinaryOperatorKind Opcode) {
    switch (Opcode) {
    case clang::BO_EQ:
      return st::ConditionCompareKind::Equal;
    case clang::BO_NE:
      return st::ConditionCompareKind::NotEqual;
    case clang::BO_GT:
      return st::ConditionCompareKind::GreaterThan;
    case clang::BO_GE:
      return st::ConditionCompareKind::GreaterEqual;
    case clang::BO_LT:
      return st::ConditionCompareKind::LessThan;
    case clang::BO_LE:
      return st::ConditionCompareKind::LessEqual;
    default:
      return std::nullopt;
    }
  }

  st::ConditionCompareKind
  swappedConditionCompareKind(st::ConditionCompareKind Kind) {
    switch (Kind) {
    case st::ConditionCompareKind::GreaterThan:
      return st::ConditionCompareKind::LessThan;
    case st::ConditionCompareKind::GreaterEqual:
      return st::ConditionCompareKind::LessEqual;
    case st::ConditionCompareKind::LessThan:
      return st::ConditionCompareKind::GreaterThan;
    case st::ConditionCompareKind::LessEqual:
      return st::ConditionCompareKind::GreaterEqual;
    case st::ConditionCompareKind::Equal:
    case st::ConditionCompareKind::NotEqual:
      return Kind;
    }
    return Kind;
  }

  std::optional<st::ConditionCompare>
  conditionCompareFromBranchCondition(clang::Stmt *Stmt) {
    auto *Expr = llvm::dyn_cast_or_null<clang::Expr>(Stmt);
    auto *BO =
        llvm::dyn_cast_or_null<clang::BinaryOperator>(getNoCast(Expr));
    if (BO == nullptr) {
      return std::nullopt;
    }

    std::optional<st::ConditionCompareKind> InitialKind =
        conditionCompareKindFromBinaryOperator(BO->getOpcode());
    if (!InitialKind.has_value()) {
      return std::nullopt;
    }
    st::ConditionCompareKind Kind = *InitialKind;

    clang::Expr *Compared = BO->getLHS();
    auto *Constant =
        llvm::dyn_cast_or_null<clang::IntegerLiteral>(getNoCast(BO->getRHS()));
    if (Constant == nullptr) {
      Constant =
          llvm::dyn_cast_or_null<clang::IntegerLiteral>(getNoCast(BO->getLHS()));
      Compared = BO->getRHS();
      Kind = swappedConditionCompareKind(Kind);
    }
    if (Constant == nullptr) {
      return std::nullopt;
    }

    bool HasIntegerValue = Constant->getValue().getBitWidth() <= 64;
    // Keep the true edge aligned with this builder's successor order. Later
    // passes should not need to infer polarity from payload text.
    std::size_t TrueTargetIndex = 0;
    return st::ConditionCompare{
        .ComparedValue = addConditionComparedPayload(Compared),
        .ConstantValue = addConditionIntegerPayload(Constant),
        .HasIntegerValue = HasIntegerValue,
        .SignedPredicate = true,
        .SignedIntegerValue = HasIntegerValue ? Constant->getValue().getSExtValue() : 0,
        .UnsignedIntegerValue = HasIntegerValue ? Constant->getValue().getZExtValue() : 0,
        .TrueTargetIndex = TrueTargetIndex,
        .EqualTargetIndex = Kind == st::ConditionCompareKind::NotEqual
                                ? std::size_t{1}
                                : TrueTargetIndex,
        .Kind = Kind};
  }

  std::map<clang::ValueDecl *, clang::ValueDecl *>
  dephicationDeclReplacements(
      const st::PayloadMaterializeContext &Context) {
    std::map<clang::ValueDecl *, clang::ValueDecl *> Replacements;
    for (const auto &Copy : Context.DephicationVVarCopies) {
      clang::VarDecl *Source = dephicationVarDecl(Copy.first);
      clang::VarDecl *Target =
          copiedDephicationVarDecl(Copy.second, Context);
      if (Source != nullptr && Target != nullptr && Source != Target) {
        Replacements.emplace(Source, Target);
      }
    }
    if (Context.CurrentDephicationIncoming.has_value()) {
      const st::DephicationIncoming &Incoming =
          *Context.CurrentDephicationIncoming;
      if (Incoming.SourceTarget != Incoming.Target) {
        clang::VarDecl *Source = dephicationVarDecl(Incoming.SourceTarget);
        clang::VarDecl *Target =
            copiedDephicationVarDecl(Incoming.Target, Context);
        if (Source != nullptr && Target != nullptr && Source != Target) {
          Replacements.emplace(Source, Target);
        }
      }
    }
    return Replacements;
  }

  clang::VarDecl *dephicationVarDecl(st::VVarId VVar) const {
    auto It = DephicationVarDecls.find(VVar);
    return It == DephicationVarDecls.end() ? nullptr : It->second;
  }

  clang::StmtResult rewriteDeclRefs(
      clang::Stmt *Stmt,
      std::map<clang::ValueDecl *, clang::ValueDecl *> Replacements) {
    DeclRefRewriter Rewriter(Ctx, std::move(Replacements));
    if (auto *Expr = llvm::dyn_cast_or_null<clang::Expr>(Stmt)) {
      return Rewriter.TransformExpr(Expr).get();
    }
    if (llvm::isa_and_nonnull<clang::ReturnStmt>(Stmt)) {
      return Rewriter.TransformStmt(Stmt);
    }
    return Stmt;
  }

  clang::VarDecl *copiedDephicationVarDecl(
      st::VVarId VVar, const st::PayloadMaterializeContext &Context) {
    auto Existing = DephicationVarDecls.find(VVar);
    if (Existing != DephicationVarDecls.end()) {
      return Existing->second;
    }

    const st::DephicationVVar *Record = nullptr;
    for (const st::DephicationVVar &Candidate : Context.DephicationVVars) {
      if (Candidate.Id == VVar) {
        Record = &Candidate;
        break;
      }
    }
    for (const st::DephicationVVar &Candidate : SharedCfg.dephicationVVars()) {
      if (Candidate.Id == VVar) {
        Record = &Candidate;
        break;
      }
    }
    if (Record == nullptr || Record->SourceId == st::InvalidVVarId) {
      return nullptr;
    }

    clang::VarDecl *Source = dephicationVarDecl(Record->SourceId);
    if (Source == nullptr) {
      return nullptr;
    }

    std::string Name = Record->Name + "_copy" + std::to_string(Record->Id);
    clang::IdentifierInfo *II = &Ctx.Idents.get(llvm::StringRef(Name));
    clang::VarDecl *Copy = clang::VarDecl::Create(
        Ctx, Source->getDeclContext(), clang::SourceLocation(),
        clang::SourceLocation(), II, Source->getType(), nullptr,
        clang::SC_None);
    clang::DeclStmt *Decl = new (Ctx) clang::DeclStmt(
        clang::DeclGroupRef(Copy), clang::SourceLocation(),
        clang::SourceLocation());
    DephicationVarDecls.emplace(VVar, Copy);
    CopiedDephicationDecls.emplace(Copy, Decl);
    return Copy;
  }

  void prependUsedCopiedDephicationDecls(std::vector<clang::Stmt *> &Stmts) {
    if (CopiedDephicationDecls.empty()) {
      return;
    }

    std::set<clang::ValueDecl *> UsedDecls;
    DeclRefCollector Collector(UsedDecls);
    for (clang::Stmt *Stmt : Stmts) {
      Collector.TraverseStmt(Stmt);
    }

    std::vector<clang::Stmt *> DeclStmts;
    for (const auto &Entry : CopiedDephicationDecls) {
      if (UsedDecls.count(Entry.first) != 0) {
        DeclStmts.push_back(Entry.second);
      }
    }
    Stmts.insert(Stmts.begin(), DeclStmts.begin(), DeclStmts.end());
  }

  const st::CFGBlock *getSharedBlock(st::BlockId Id) const {
    return SharedCfg.getBlock(Id);
  }

  clang::LabelStmt *getOrCreateLabelStmt(st::BlockId Id) {
    auto &Label = Labels[Id];
    if (Label == nullptr) {
      Label = SA.createStructuredBlockLabelStmt(Id);
    }
    return Label;
  }

  clang::LabelDecl *getOrCreateLabel(st::BlockId Id) {
    return getOrCreateLabelStmt(Id)->getDecl();
  }

  clang::FunctionDecl *getOrCreateUnreachableFunctionDecl() {
    if (UnreachableFunctionDecl != nullptr) {
      return UnreachableFunctionDecl;
    }
    clang::DeclContext *DC = Ctx.getTranslationUnitDecl();
    if (clang::FunctionDecl *Current = SA.getFunctionDecl()) {
      if (Current->getDeclContext() != nullptr) {
        DC = Current->getDeclContext();
      }
    }
    clang::IdentifierInfo *II = &Ctx.Idents.get("__builtin_unreachable");
    clang::FunctionProtoType::ExtProtoInfo EPI;
    clang::QualType FnTy = Ctx.getFunctionType(Ctx.VoidTy, {}, EPI);
    UnreachableFunctionDecl = clang::FunctionDecl::Create(
        Ctx, DC, clang::SourceLocation(), clang::SourceLocation(), II, FnTy,
        nullptr, clang::SC_Extern);
    return UnreachableFunctionDecl;
  }

  clang::Stmt *makeUnreachableCall() {
    clang::FunctionDecl *Fn = getOrCreateUnreachableFunctionDecl();
    return clang::CallExpr::Create(
        Ctx, makeDeclRefExpr(Fn), {}, Ctx.VoidTy, clang::VK_PRValue,
        clang::SourceLocation(), clang::FPOptionsOverride());
  }

  static bool isUnreachableCallStmt(const clang::Stmt *Stmt) {
    const auto *Call = llvm::dyn_cast_or_null<clang::CallExpr>(Stmt);
    if (Call == nullptr) {
      return false;
    }
    const clang::Expr *Callee = Call->getCallee();
    while (const auto *Cast = llvm::dyn_cast<clang::CastExpr>(Callee)) {
      Callee = Cast->getSubExpr();
    }
    const auto *DeclRef = llvm::dyn_cast_or_null<clang::DeclRefExpr>(Callee);
    return DeclRef != nullptr && DeclRef->getDecl() != nullptr &&
           DeclRef->getDecl()->getName() == "__builtin_unreachable";
  }

  void appendUnreachableCall(std::vector<clang::Stmt *> &Stmts) {
    if (!Stmts.empty() && isUnreachableCallStmt(Stmts.back())) {
      return;
    }
    Stmts.push_back(makeUnreachableCall());
  }

  void emitSyntheticTargetLabel(std::vector<clang::Stmt *> &Stmts,
                                st::BlockId Block) {
    if (Block == st::InvalidBlockId || TargetedLabels.count(Block) == 0 ||
        LabelNodeBlocks.count(Block) != 0) {
      return;
    }
    clang::LabelStmt *LabelStmt = getOrCreateLabelStmt(Block);
    if (EmittedLabelStmts.insert(LabelStmt).second) {
      Stmts.push_back(LabelStmt);
    }
  }

  void collectGotoTargets(const st::StructuredTree &Tree, st::NodeId Id,
                          RenderContext Context) {
    const st::StructuredNode *Node = Tree.getNode(Id);
    if (Node == nullptr) {
      return;
    }
    auto AddTarget = [&](st::BlockId Target) {
      if (Target != st::InvalidBlockId) {
        TargetedLabels.insert(Target);
        ++TargetedLabelCounts[Target];
      }
    };
    if (Node->Kind == st::StructuredNodeKind::Goto &&
        !canInlineTerminalTarget(Node->Target) &&
        Node->Target != st::InvalidBlockId) {
      AddTarget(Node->Target);
    }
    if (Node->Kind == st::StructuredNodeKind::Break &&
        !canRenderBreak(Context, Node->Target) &&
        !canInlineTerminalTarget(Node->Target) &&
        Node->Target != st::InvalidBlockId) {
      AddTarget(Node->Target);
    }
    if (Node->Kind == st::StructuredNodeKind::Continue &&
        !Context.Continuable && Node->Target != st::InvalidBlockId) {
      AddTarget(Node->Target);
    }
    if (shouldMaterializeFollowGoto(Tree, *Node, Context)) {
      st::BlockId Follow = ifFollowTarget(Node->Block, Node->ConditionNegated,
                                         Node->TrueTarget, Node->FalseTarget);
      if (!canInlineTerminalTarget(Follow)) {
        AddTarget(Follow);
      }
    }
    // Fallback If/Switch nodes render their branch targets as direct gotos
    // without creating explicit Goto nodes in the tree. Account for those
    // targets too, otherwise their Label nodes are never emitted and the
    // printed goto is undeclared.
    if (Node->Kind == st::StructuredNodeKind::If &&
        !(Node->Children.empty() &&
          (Node->Then != st::InvalidNodeId || Node->Else != st::InvalidNodeId))) {
      st::BlockId TrueTarget = Node->TrueTarget;
      st::BlockId FalseTarget = Node->FalseTarget;
      if (TrueTarget == st::InvalidBlockId ||
          FalseTarget == st::InvalidBlockId) {
        const st::CFGBlock *Block =
            Node->Block != st::InvalidBlockId
                ? SharedCfg.getBlock(Node->Block)
                : nullptr;
        if (Block != nullptr && Block->Successors.size() >= 2) {
          if (TrueTarget == st::InvalidBlockId) {
            TrueTarget = Block->Successors[0];
          }
          if (FalseTarget == st::InvalidBlockId) {
            FalseTarget = Block->Successors[1];
          }
        }
      }
      AddTarget(TrueTarget);
      AddTarget(FalseTarget);
    }
    if (Node->Kind == st::StructuredNodeKind::Switch &&
        !(Node->Children.empty() &&
          (!Node->StructuredCases.empty() ||
           Node->Default != st::InvalidNodeId))) {
      st::BlockId DefaultTarget = Node->DefaultTarget;
      if (DefaultTarget == st::InvalidBlockId) {
        const st::CFGBlock *Block =
            Node->Block != st::InvalidBlockId
                ? SharedCfg.getBlock(Node->Block)
                : nullptr;
        if (Block != nullptr && !Block->Successors.empty()) {
          DefaultTarget = Block->Successors.front();
        }
      }
      AddTarget(DefaultTarget);
      for (const st::SwitchCase &Case : Node->Cases) {
        AddTarget(Case.Target);
      }
    }

    RenderContext ChildContext = Context;
    if (Node->Kind == st::StructuredNodeKind::While ||
        Node->Kind == st::StructuredNodeKind::DoWhile ||
        Node->Kind == st::StructuredNodeKind::InfiniteLoop) {
      ChildContext.Breakable = true;
      ChildContext.Continuable = true;
      ChildContext.FallthroughBlock = Node->Block;
      ChildContext.MaterializeFollowGotos = false;
      if (Node->BreakTarget != st::InvalidBlockId) {
        ChildContext.BreakTarget = Node->BreakTarget;
      }
    }

    if (Node->Kind == st::StructuredNodeKind::Sequence) {
      for (std::size_t I = 0; I < Node->Children.size(); ++I) {
        RenderContext SeqChildContext = Context;
        SeqChildContext.FallthroughBlock =
            continuationAfterChild(Tree, *Node, I, Context);
        collectGotoTargets(Tree, Node->Children[I], SeqChildContext);
      }
    } else {
      for (st::NodeId Child : Node->Children) {
        collectGotoTargets(Tree, Child, ChildContext);
      }
    }
    RenderContext SwitchContext = Context;
    if (Node->Kind == st::StructuredNodeKind::Switch) {
      SwitchContext.Breakable = true;
      SwitchContext.MaterializeFollowGotos = false;
    }
    for (const st::StructuredSwitchCase &Case : Node->StructuredCases) {
      collectGotoTargets(Tree, Case.Body, SwitchContext);
    }
    collectGotoTargets(Tree, Node->Then, Context);
    collectGotoTargets(Tree, Node->Else, Context);
    collectGotoTargets(Tree, Node->Body, ChildContext);
    collectGotoTargets(Tree, Node->Default, SwitchContext);
  }

  static st::BlockId firstFallthroughBlock(const st::StructuredTree &Tree,
                                           st::NodeId Id) {
    const st::StructuredNode *Node = Tree.getNode(Id);
    if (Node == nullptr) {
      return st::InvalidBlockId;
    }
    switch (Node->Kind) {
    case st::StructuredNodeKind::Sequence:
      for (st::NodeId Child : Node->Children) {
        st::BlockId Block = firstFallthroughBlock(Tree, Child);
        if (Block != st::InvalidBlockId) {
          return Block;
        }
        const st::StructuredNode *ChildNode = Tree.getNode(Child);
        if (ChildNode != nullptr && ChildNode->Kind !=
                                        st::StructuredNodeKind::Sequence) {
          return st::InvalidBlockId;
        }
      }
      return st::InvalidBlockId;
    case st::StructuredNodeKind::BasicBlock:
    case st::StructuredNodeKind::Label:
    case st::StructuredNodeKind::If:
    case st::StructuredNodeKind::Switch:
    case st::StructuredNodeKind::While:
    case st::StructuredNodeKind::InfiniteLoop:
      return Node->Block;
    case st::StructuredNodeKind::DoWhile:
      return firstFallthroughBlock(Tree, Node->Body);
    case st::StructuredNodeKind::Goto:
      return Node->Target;
    case st::StructuredNodeKind::Break:
    case st::StructuredNodeKind::Continue:
    case st::StructuredNodeKind::Return:
    case st::StructuredNodeKind::Unreachable:
    case st::StructuredNodeKind::SetIndicator:
      return st::InvalidBlockId;
    }
    return st::InvalidBlockId;
  }

  static st::BlockId continuationAfterChild(const st::StructuredTree &Tree,
                                            const st::StructuredNode &Seq,
                                            std::size_t ChildIndex,
                                            RenderContext Context) {
    for (std::size_t I = ChildIndex + 1; I < Seq.Children.size(); ++I) {
      const st::StructuredNode *Next = Tree.getNode(Seq.Children[I]);
      if (Next != nullptr && Next->Kind == st::StructuredNodeKind::Sequence &&
          Next->Children.empty()) {
        continue;
      }
      return firstFallthroughBlock(Tree, Seq.Children[I]);
    }
    return Context.FallthroughBlock;
  }

  st::BlockId ifFollowTarget(st::BlockId Header, bool ConditionNegated,
                             st::BlockId TrueTarget,
                             st::BlockId FalseTarget) const {
    st::BlockId Follow =
        ConditionNegated ? TrueTarget : FalseTarget;
    if (Follow == st::InvalidBlockId && Header != st::InvalidBlockId) {
      const st::CFGBlock *Block = SharedCfg.getBlock(Header);
      if (Block != nullptr && Block->Successors.size() >= 2) {
        Follow = ConditionNegated ? Block->Successors[0]
                                  : Block->Successors[1];
      }
    }
    return Follow;
  }

  bool shouldMaterializeFollowGoto(const st::StructuredTree &Tree,
                                   const st::StructuredNode &Node,
                                   RenderContext Context) const {
    if (!Context.MaterializeFollowGotos ||
        Node.Kind != st::StructuredNodeKind::If ||
        Node.Else != st::InvalidNodeId ||
        Node.Then == st::InvalidNodeId ||
        !st::structuredNodeHasCondition(Node)) {
      return false;
    }
    st::BlockId Follow = ifFollowTarget(Node.Block, Node.ConditionNegated,
                                       Node.TrueTarget, Node.FalseTarget);
    return Follow != st::InvalidBlockId &&
           Follow != Context.FallthroughBlock;
  }

  st::StructuredCFG buildCFG() {
    st::StructuredCFG Ret;
    std::map<std::pair<st::BlockId, std::string>, st::VVarId> DephicationVVars;

    for (CFGBlock *Block : Cfg) {
      st::CFGBlock NewBlock;
      NewBlock.Id = Block->getBlockID();
      bool HasReturnStmt = false;
      bool LLVMUnreachable = false;
      if (!Block->isSAILRDephicationEdge()) {
        try {
          if (llvm::BasicBlock *LLVMBB = FCtx.getBlock(*Block)) {
            if (llvm::Instruction *Term = LLVMBB->getTerminator()) {
              LLVMUnreachable = llvm::isa<llvm::UnreachableInst>(Term);
            }
          }
        } catch (const std::out_of_range &) {
          LLVMUnreachable = false;
        }
      }
      std::vector<st::PayloadRef> Statements;
      if (Block->isSAILRDephicationEdge()) {
        NewBlock.Origin = st::CFGBlockOrigin::Synthetic;
        NewBlock.CopyKind = st::CFGBlockCopyKind::SyntheticForwarder;
        NewBlock.CreatedBy = st::CFGBlockCreator::SAILRDephication;
        NewBlock.SyntheticSource = Block->getSAILRDephicationSourceBlock();
        NewBlock.SyntheticTarget = Block->getSAILRDephicationTargetBlock();
      }

      for (auto It = Block->begin(); It != Block->end(); ++It) {
        if (clang::Stmt *Stmt = getStmt(*It)) {
          if (Stmt == Block->getTerminatorStmt()) {
            continue;
          }
          HasReturnStmt |= llvm::isa<clang::ReturnStmt>(Stmt);
          NewBlock.CallCount += callExprCount(Stmt);
          st::PayloadRef Payload = addPayload(Stmt);
          NewBlock.Statements.push_back(Payload);
          Statements.push_back(Payload);
          setSimpleReturnOrigin(Ret, Payload,
                                llvm::dyn_cast<clang::ReturnStmt>(Stmt));
          setSimpleCallOrigin(Ret, Payload, Stmt);
        }
      }

      if (HasReturnStmt ||
          llvm::isa_and_nonnull<clang::ReturnStmt>(Block->getTerminatorStmt())) {
        NewBlock.Terminator = st::TerminatorKind::Return;
      } else if ((LLVMUnreachable && Block->succ_size() == 0) ||
                 (Block->succ_size() == 0 && Block->size() == 0 &&
                  Block->getTerminatorStmt() == nullptr)) {
        // LLVM unreachable lowers to an empty, closed CFG block in this C CFG.
        // A block that still carries statements (for example call noreturn();
        // unreachable) is also a SAILR terminal when its LLVM terminator is
        // UnreachableInst and it has no CFG successors. Keep the original
        // narrow fallback for CFG blocks without a reverse LLVM mapping.
        NewBlock.Terminator = st::TerminatorKind::Unreachable;
      } else {
        for (CFGBlock *Succ : Block->succs()) {
          NewBlock.Successors.push_back(Succ->getBlockID());
        }
      }

      if (NewBlock.Terminator == st::TerminatorKind::Return) {
        // keep terminal blocks closed so structuring can treat them as exits
      } else if (NewBlock.Terminator == st::TerminatorKind::Unreachable) {
        // keep trap blocks closed for the same reason
      } else if (Block->succ_size() == 2) {
        NewBlock.Terminator = st::TerminatorKind::Branch;
        NewBlock.Condition = addPayload(Block->getTerminatorStmt());
        if (std::optional<st::ConditionCompare> Compare =
                conditionCompareFromBranchCondition(
                    Block->getTerminatorStmt())) {
          Ret.setConditionCompare(NewBlock.Condition, *Compare);
        }
      } else if (Block->succ_size() > 2) {
        NewBlock.Terminator = st::TerminatorKind::Switch;
        auto &Term = std::get<SwitchTerminator>(Block->getTerminator());
        NewBlock.Condition = addPayload(Term.getStmt());
        auto SuccIt = Block->succ_begin();
        if (SuccIt != Block->succ_end()) {
          ++SuccIt;
        }
        for (clang::Stmt *Case : Term.cases()) {
          assert(SuccIt != Block->succ_end());
          st::SwitchCase NewCase;
          NewCase.Value = addPayload(Case);
          NewCase.Target = (*SuccIt)->getBlockID();
          if (auto *Literal =
                  llvm::dyn_cast_or_null<clang::IntegerLiteral>(Case)) {
            const llvm::APInt &Bits = Literal->getValue();
            if (Bits.getBitWidth() <= 64) {
              NewCase.CaseValue = Bits.getSExtValue();
            }
          }
          NewBlock.Cases.push_back(NewCase);
          ++SuccIt;
        }
      }

      Ret.addBlock(std::move(NewBlock));
      {
        const st::CFGBlock *Added = Ret.getBlock(Block->getBlockID());
        if (Added != nullptr &&
            Added->Terminator == st::TerminatorKind::Unreachable) {
          UnreachableBlockIds.insert(Added->Id);
        }
      }
      if (Block->isSAILRDephicationEdge()) {
        for (const auto &Assignment : Block->getSAILRDephicationAssignments()) {
          if (Assignment.StatementIndex >= Statements.size()) {
            continue;
          }
          st::BlockId Merge = Block->getSAILRDephicationTargetBlock();
          auto Key = std::make_pair(Merge, Assignment.TargetName);
          auto It = DephicationVVars.find(Key);
          if (It == DephicationVVars.end()) {
            It = DephicationVVars
                     .emplace(Key, Ret.addDephicationVVar(Assignment.TargetName,
                                                          Merge))
                     .first;
          }
          Ret.addDephicationIncoming(
              It->second, Block->getSAILRDephicationSourceBlock(), Merge,
              Block->getBlockID(), Statements[Assignment.StatementIndex],
              Assignment.IncomingName);
          if (clang::VarDecl *Decl =
                  assignmentTargetVar(Payloads[Statements[Assignment.StatementIndex]
                                            .Id])) {
            DephicationVarDecls.emplace(It->second, Decl);
          }
        }
      }
    }

    return Ret;
  }

  void renderNode(const st::StructuredTree &Tree, st::NodeId Id,
                  std::vector<clang::Stmt *> &Stmts, RenderContext Context) {
    const st::StructuredNode *Node = Tree.getNode(Id);
    assert(Node != nullptr);

    switch (Node->Kind) {
    case st::StructuredNodeKind::Sequence:
      for (std::size_t I = 0; I < Node->Children.size(); ++I) {
        RenderContext ChildContext = Context;
        ChildContext.FallthroughBlock =
            continuationAfterChild(Tree, *Node, I, Context);
        renderNode(Tree, Node->Children[I], Stmts, ChildContext);
      }
      break;
    case st::StructuredNodeKind::Label:
      if (TargetedLabels.count(Node->Block) != 0) {
        clang::LabelStmt *LabelStmt = getOrCreateLabelStmt(Node->Block);
        if (EmittedLabelStmts.insert(LabelStmt).second) {
          Stmts.push_back(LabelStmt);
        }
      }
      break;
    case st::StructuredNodeKind::BasicBlock:
      emitSyntheticTargetLabel(Stmts, Node->Block);
      if (InlinedTerminalTargets.count(Node->Block) != 0 &&
          TargetedLabels.count(Node->Block) == 0) {
        // A terminal return block can be shared by several predecessors:
        // one path may inline it through a goto, while another path (for
        // example the follow block after an if) still needs its own copy.
        // Only suppress the later BasicBlock node when the block has a single
        // predecessor, i.e. it is the same path already emitted above.
        const st::CFGBlock *InlinedBlock = SharedCfg.getBlock(Node->Block);
        const std::size_t PredCount =
            InlinedBlock != nullptr
                ? SharedCfg.predecessorsOf(Node->Block).size()
                : 0;
        if (PredCount <= 1) {
          break;
        }
      }
      for (st::PayloadRef Ref : Node->Statements) {
        Stmts.push_back(getPayload(Ref));
      }
      if (Node->Block != st::InvalidBlockId) {
        const st::CFGBlock *Block = SharedCfg.getBlock(Node->Block);
        bool IsUnreachable =
            UnreachableBlockIds.count(Node->Block) != 0 ||
            (Block != nullptr &&
             Block->Terminator == st::TerminatorKind::Unreachable);
        if (IsUnreachable) {
          appendUnreachableCall(Stmts);
        }
      }
      break;
    case st::StructuredNodeKind::If:
      emitSyntheticTargetLabel(Stmts, Node->Block);
      if (Node->Children.empty() && (Node->Then != st::InvalidNodeId ||
                                     Node->Else != st::InvalidNodeId)) {
        renderIf(Tree, *Node, Stmts, Context);
      } else {
        renderIf(*Node, Stmts);
      }
      break;
    case st::StructuredNodeKind::Switch:
      emitSyntheticTargetLabel(Stmts, Node->Block);
      if (Node->Children.empty() && (!Node->StructuredCases.empty() ||
                                     Node->Default != st::InvalidNodeId)) {
        Stmts.push_back(renderSwitch(Tree, *Node, Context));
      } else {
        Stmts.push_back(renderSwitch(*Node));
      }
      break;
    case st::StructuredNodeKind::Goto:
      if (!renderTargetedTerminal(Node->Target, Stmts)) {
        Stmts.push_back(SA.makeGotoStmt(getOrCreateLabel(Node->Target)));
      }
      break;
    case st::StructuredNodeKind::Return:
      break;
    case st::StructuredNodeKind::Unreachable:
      appendUnreachableCall(Stmts);
      break;
    case st::StructuredNodeKind::Break:
      if (!canRenderBreak(Context, Node->Target) &&
          Node->Target != st::InvalidBlockId) {
        if (!renderTargetedTerminal(Node->Target, Stmts)) {
          Stmts.push_back(SA.makeGotoStmt(getOrCreateLabel(Node->Target)));
        }
      } else {
        Stmts.push_back(new (Ctx) clang::BreakStmt(clang::SourceLocation()));
      }
      break;
    case st::StructuredNodeKind::Continue:
      if (!Context.Continuable && Node->Target != st::InvalidBlockId) {
        Stmts.push_back(SA.makeGotoStmt(getOrCreateLabel(Node->Target)));
      } else {
        Stmts.push_back(new (Ctx)
                            clang::ContinueStmt(clang::SourceLocation()));
      }
      break;
    case st::StructuredNodeKind::While:
      emitSyntheticTargetLabel(Stmts, Node->Block);
      Stmts.push_back(renderWhile(Tree, *Node));
      break;
    case st::StructuredNodeKind::DoWhile:
      Stmts.push_back(renderDoWhile(Tree, *Node));
      break;
    case st::StructuredNodeKind::InfiniteLoop:
      emitSyntheticTargetLabel(Stmts, Node->Block);
      Stmts.push_back(renderInfiniteLoop(Tree, *Node));
      break;
    case st::StructuredNodeKind::SetIndicator:
      throw StructuringDriverError(
          "structured tree SetIndicator node is Solidity-only");
    }
  }

  bool canRenderBreak(RenderContext Context, st::BlockId Target) const {
    if (!Context.Breakable) {
      return false;
    }
    return Target == st::InvalidBlockId ||
           Context.BreakTarget == st::InvalidBlockId ||
           Target == Context.BreakTarget;
  }

  bool canInlineTerminalTarget(st::BlockId Target) const {
    const st::CFGBlock *Block = SharedCfg.getBlock(Target);
    return Block != nullptr && Block->Terminator == st::TerminatorKind::Return;
  }

  static st::BlockId singleContinueTarget(const st::StructuredTree &Tree,
                                          st::NodeId Id) {
    const st::StructuredNode *Node = Tree.getNode(Id);
    if (Node == nullptr) {
      return st::InvalidBlockId;
    }
    if (Node->Kind == st::StructuredNodeKind::Continue) {
      return Node->Target;
    }
    if (Node->Kind != st::StructuredNodeKind::Sequence ||
        Node->Children.size() != 1) {
      return st::InvalidBlockId;
    }
    return singleContinueTarget(Tree, Node->Children.front());
  }

  clang::Stmt *renderSwitchFallthroughCaseTarget(st::BlockId Target) {
    const st::CFGBlock *Block = SharedCfg.getBlock(Target);
    if (Block == nullptr || Block->Terminator != st::TerminatorKind::Fallthrough ||
        Block->Successors.size() != 1 || Block->Statements.empty() ||
        SharedCfg.predecessorsOf(Target).size() != 1) {
      return nullptr;
    }

    // The shared latch is rendered immediately after the switch. A C switch
    // break preserves that fallthrough without turning the case into a goto.
    std::vector<clang::Stmt *> Stmts;
    for (st::PayloadRef Ref : Block->Statements) {
      Stmts.push_back(getPayload(Ref));
    }
    Stmts.push_back(new (Ctx) clang::BreakStmt(clang::SourceLocation()));
    return clang::CompoundStmt::Create(Ctx, Stmts, clang::FPOptionsOverride(),
                                       clang::SourceLocation(),
                                       clang::SourceLocation());
  }

  clang::Stmt *renderSwitchCaseBody(const st::StructuredTree &Tree,
                                    const SwitchBodyLabel &BodyLabel,
                                    RenderContext Context) {
    st::BlockId ContinueTarget = singleContinueTarget(Tree, BodyLabel.Body);
    if (ContinueTarget != st::InvalidBlockId &&
        ContinueTarget == BodyLabel.Target) {
      if (clang::Stmt *Inline =
              renderSwitchFallthroughCaseTarget(ContinueTarget)) {
        return Inline;
      }
    }
    return renderCompound(Tree, BodyLabel.Body, Context);
  }

  bool renderTargetedTerminal(st::BlockId Target,
                              std::vector<clang::Stmt *> &Stmts) {
    if (!canInlineTerminalTarget(Target)) {
      return false;
    }

    const st::CFGBlock *Block = SharedCfg.getBlock(Target);
    const st::CFGBlock *BodyBlock = SharedCfg.getBodyBlock(Target);
    if (BodyBlock == nullptr) {
      BodyBlock = Block;
    }
    for (st::PayloadRef Ref : BodyBlock->Statements) {
      Stmts.push_back(getPayload(Ref));
    }
    InlinedTerminalTargets.insert(Target);
    return true;
  }

  static bool isRenderedTransfer(const clang::Stmt *Stmt) {
    if (Stmt == nullptr) {
      return false;
    }
    if (const auto *Call = llvm::dyn_cast<clang::CallExpr>(Stmt)) {
      const clang::Expr *Callee = Call->getCallee();
      while (const auto *Cast = llvm::dyn_cast<clang::CastExpr>(Callee)) {
        Callee = Cast->getSubExpr();
      }
      if (const auto *DeclRef =
              llvm::dyn_cast<clang::DeclRefExpr>(Callee)) {
        const clang::NamedDecl *CalleeDecl = DeclRef->getDecl();
        if (CalleeDecl != nullptr &&
            CalleeDecl->getName() == "__builtin_unreachable") {
          return true;
        }
      }
    }
    if (llvm::isa<clang::GotoStmt>(Stmt) ||
        llvm::isa<clang::BreakStmt>(Stmt) ||
        llvm::isa<clang::ContinueStmt>(Stmt) ||
        llvm::isa<clang::ReturnStmt>(Stmt)) {
      return true;
    }
    if (const auto *Compound = llvm::dyn_cast<clang::CompoundStmt>(Stmt)) {
      return !Compound->body_empty() &&
             isRenderedTransfer(Compound->body_back());
    }
    if (const auto *If = llvm::dyn_cast<clang::IfStmt>(Stmt)) {
      return isRenderedTransfer(If->getThen()) &&
             isRenderedTransfer(If->getElse());
    }
    return false;
  }

  static bool isRenderedReturn(const clang::Stmt *Stmt) {
    if (Stmt == nullptr) {
      return false;
    }
    if (llvm::isa<clang::ReturnStmt>(Stmt)) {
      return true;
    }
    if (const auto *Compound = llvm::dyn_cast<clang::CompoundStmt>(Stmt)) {
      return !Compound->body_empty() &&
             isRenderedReturn(Compound->body_back());
    }
    if (const auto *If = llvm::dyn_cast<clang::IfStmt>(Stmt)) {
      return isRenderedReturn(If->getThen()) &&
             isRenderedReturn(If->getElse());
    }
    return false;
  }

  static bool isRenderedContinue(const clang::Stmt *Stmt) {
    if (Stmt == nullptr) {
      return false;
    }
    if (llvm::isa<clang::ContinueStmt>(Stmt)) {
      return true;
    }
    if (const auto *Compound = llvm::dyn_cast<clang::CompoundStmt>(Stmt)) {
      return !Compound->body_empty() &&
             isRenderedContinue(Compound->body_back());
    }
    if (const auto *If = llvm::dyn_cast<clang::IfStmt>(Stmt)) {
      return isRenderedContinue(If->getThen()) &&
             isRenderedContinue(If->getElse());
    }
    return false;
  }

  static bool isTrueLiteral(const clang::Expr *Expr) {
    const auto *Literal = llvm::dyn_cast_or_null<clang::IntegerLiteral>(Expr);
    return Literal != nullptr && Literal->getValue().isOne();
  }

  static clang::GotoStmt *singleGotoStmt(clang::Stmt *Stmt) {
    if (auto *Goto = llvm::dyn_cast_or_null<clang::GotoStmt>(Stmt)) {
      return Goto;
    }
    auto *Compound = llvm::dyn_cast_or_null<clang::CompoundStmt>(Stmt);
    if (Compound == nullptr || Compound->size() != 1) {
      return nullptr;
    }
    return llvm::dyn_cast_or_null<clang::GotoStmt>(Compound->body_front());
  }

  static bool singleContinueStmt(const clang::Stmt *Stmt) {
    if (llvm::isa_and_nonnull<clang::ContinueStmt>(Stmt)) {
      return true;
    }
    const auto *Compound = llvm::dyn_cast_or_null<clang::CompoundStmt>(Stmt);
    return Compound != nullptr && Compound->size() == 1 &&
           llvm::isa<clang::ContinueStmt>(Compound->body_front());
  }

  static bool stmtContainsLabel(const clang::Stmt *Stmt,
                                const clang::LabelDecl *Label) {
    if (Stmt == nullptr || Label == nullptr) {
      return false;
    }
    if (const auto *LabelStmt = llvm::dyn_cast<clang::LabelStmt>(Stmt)) {
      if (LabelStmt->getDecl() == Label) {
        return true;
      }
    }
    for (const clang::Stmt *Child : Stmt->children()) {
      if (stmtContainsLabel(Child, Label)) {
        return true;
      }
    }
    return false;
  }

  static unsigned countGotoTargets(const clang::Stmt *Stmt,
                                   const clang::LabelDecl *Label) {
    if (Stmt == nullptr || Label == nullptr) {
      return 0;
    }
    unsigned Count = 0;
    if (const auto *Goto = llvm::dyn_cast<clang::GotoStmt>(Stmt)) {
      Count += Goto->getLabel() == Label ? 1 : 0;
    }
    for (const clang::Stmt *Child : Stmt->children()) {
      Count += countGotoTargets(Child, Label);
    }
    return Count;
  }

  static bool stmtContainsAnyLabel(const clang::Stmt *Stmt) {
    if (Stmt == nullptr) {
      return false;
    }
    if (llvm::isa<clang::LabelStmt>(Stmt)) {
      return true;
    }
    for (const clang::Stmt *Child : Stmt->children()) {
      if (stmtContainsAnyLabel(Child)) {
        return true;
      }
    }
    return false;
  }

  static void collectSingleContinueCases(
      clang::Stmt *Stmt, std::vector<clang::SwitchCase *> &Cases) {
    if (Stmt == nullptr) {
      return;
    }
    if (auto *Case = llvm::dyn_cast<clang::CaseStmt>(Stmt)) {
      if (singleContinueStmt(Case->getSubStmt())) {
        Cases.push_back(Case);
      } else {
        collectSingleContinueCases(Case->getSubStmt(), Cases);
      }
      return;
    }
    if (auto *Default = llvm::dyn_cast<clang::DefaultStmt>(Stmt)) {
      if (singleContinueStmt(Default->getSubStmt())) {
        Cases.push_back(Default);
      } else {
        collectSingleContinueCases(Default->getSubStmt(), Cases);
      }
      return;
    }
    for (clang::Stmt *Child : Stmt->children()) {
      collectSingleContinueCases(Child, Cases);
    }
  }

  // Only inspect cases owned by the current switch. A nested switch may also
  // contain a single goto, but moving this switch's tail into it is wrong.
  static void collectTopLevelSingleGotoCases(
      clang::Stmt *Stmt,
      std::vector<std::pair<clang::SwitchCase *, clang::GotoStmt *>> &Cases) {
    if (Stmt == nullptr) {
      return;
    }
    if (auto *Case = llvm::dyn_cast<clang::CaseStmt>(Stmt)) {
      if (clang::GotoStmt *Goto = singleGotoStmt(Case->getSubStmt())) {
        Cases.push_back({Case, Goto});
      } else if (llvm::isa_and_nonnull<clang::SwitchCase>(
                     Case->getSubStmt())) {
        collectTopLevelSingleGotoCases(Case->getSubStmt(), Cases);
      }
      return;
    }
    if (auto *Default = llvm::dyn_cast<clang::DefaultStmt>(Stmt)) {
      if (clang::GotoStmt *Goto = singleGotoStmt(Default->getSubStmt())) {
        Cases.push_back({Default, Goto});
      } else if (llvm::isa_and_nonnull<clang::SwitchCase>(
                     Default->getSubStmt())) {
        collectTopLevelSingleGotoCases(Default->getSubStmt(), Cases);
      }
      return;
    }
    auto *Compound = llvm::dyn_cast<clang::CompoundStmt>(Stmt);
    if (Compound == nullptr) {
      return;
    }
    for (clang::Stmt *Child : Stmt->children()) {
      if (llvm::isa_and_nonnull<clang::SwitchCase>(Child)) {
        collectTopLevelSingleGotoCases(Child, Cases);
      }
    }
  }

  void setSwitchCaseBody(clang::SwitchCase *Case, clang::Stmt *Body) {
    if (auto *CaseStmt = llvm::dyn_cast<clang::CaseStmt>(Case)) {
      CaseStmt->setSubStmt(Body);
      return;
    }
    llvm::cast<clang::DefaultStmt>(Case)->setSubStmt(Body);
  }

  // SAILR can leave a forward label inside the following loop body. When the
  // skipped path is only a return, render that as the guard instead of a goto.
  bool foldGuardedGotoOverReturn(std::vector<clang::Stmt *> &Stmts) {
    for (unsigned Index = 0; Index + 2 < Stmts.size(); ++Index) {
      auto *If = llvm::dyn_cast_or_null<clang::IfStmt>(Stmts[Index]);
      if (If == nullptr || If->getElse() != nullptr) {
        continue;
      }
      clang::GotoStmt *Goto = singleGotoStmt(If->getThen());
      if (Goto == nullptr || !isRenderedReturn(Stmts[Index + 1]) ||
          !stmtContainsLabel(Stmts[Index + 2], Goto->getLabel())) {
        continue;
      }

      std::vector<clang::Stmt *> ThenStmts = {Stmts[Index + 1]};
      clang::Stmt *Then = clang::CompoundStmt::Create(
          Ctx, ThenStmts, clang::FPOptionsOverride(), clang::SourceLocation(),
          clang::SourceLocation());
      auto *FoldedIf = clang::IfStmt::Create(
          Ctx, clang::SourceLocation(), clang::IfStatementKind::Ordinary,
          nullptr, nullptr, invertCond(If->getCond()), clang::SourceLocation(),
          clang::SourceLocation(), Then, clang::SourceLocation(), nullptr);
      Stmts[Index] = FoldedIf;
      Stmts.erase(Stmts.begin() + Index + 1);
      return true;
    }
    return false;
  }

  // A loop-header switch can render as an inner while whose case-local latch
  // sits immediately after the switch. Move that latch into the only continue
  // case, then let the outer loop own the real iteration.
  bool foldSwitchContinueLatchIntoCase(std::vector<clang::Stmt *> &Stmts) {
    for (unsigned Index = 0; Index < Stmts.size(); ++Index) {
      auto *While = llvm::dyn_cast_or_null<clang::WhileStmt>(Stmts[Index]);
      if (While == nullptr || !isTrueLiteral(While->getCond())) {
        continue;
      }
      auto *Body = llvm::dyn_cast_or_null<clang::CompoundStmt>(While->getBody());
      if (Body == nullptr || Body->size() < 2) {
        continue;
      }

      std::vector<clang::Stmt *> BodyStmts(Body->body_begin(),
                                           Body->body_end());
      for (unsigned SwitchIndex = 0; SwitchIndex + 1 < BodyStmts.size();
           ++SwitchIndex) {
        auto *Switch =
            llvm::dyn_cast_or_null<clang::SwitchStmt>(BodyStmts[SwitchIndex]);
        if (Switch == nullptr) {
          continue;
        }

        std::vector<clang::Stmt *> Tail(BodyStmts.begin() + SwitchIndex + 1,
                                        BodyStmts.end());
        if (Tail.empty() || !isRenderedContinue(Tail.back())) {
          continue;
        }

        std::vector<std::pair<clang::SwitchCase *, clang::GotoStmt *>>
            GotoCases;
        collectTopLevelSingleGotoCases(Switch->getBody(), GotoCases);
        if (GotoCases.size() == 1 && Tail.size() >= 3 &&
            isRenderedContinue(Tail.front())) {
          const clang::LabelDecl *TargetLabel =
              GotoCases.front().second->getLabel();
          unsigned TargetGotoCount = 0;
          for (clang::Stmt *Stmt : Stmts) {
            TargetGotoCount += countGotoTargets(Stmt, TargetLabel);
          }
          bool TargetLabelOnlyReferencedHere = false;
          if (const clang::IdentifierInfo *TargetIdent =
                  TargetLabel->getIdentifier()) {
            llvm::StringRef TargetName = TargetIdent->getName();
            if (TargetName.consume_front("structured_block_")) {
              unsigned TargetId = 0;
              if (!TargetName.getAsInteger(10, TargetId)) {
                auto CountIt = TargetedLabelCounts.find(TargetId);
                TargetLabelOnlyReferencedHere =
                    CountIt != TargetedLabelCounts.end() &&
                    CountIt->second <= 1;
              }
            }
          }
          auto *Label = llvm::dyn_cast_or_null<clang::LabelStmt>(Tail[1]);
          if (Label != nullptr && Label->getDecl() == TargetLabel &&
              TargetGotoCount == 1 && TargetLabelOnlyReferencedHere) {
            std::vector<clang::Stmt *> LabelTail(Tail.begin() + 2,
                                                 Tail.end());
            bool LabelTailHasNestedLabel = false;
            for (clang::Stmt *TailStmt : LabelTail) {
              LabelTailHasNestedLabel |= stmtContainsAnyLabel(TailStmt);
            }
            if (!LabelTailHasNestedLabel &&
                isRenderedContinue(LabelTail.back())) {
              auto *MovedTail = clang::CompoundStmt::Create(
                  Ctx, LabelTail, clang::FPOptionsOverride(),
                  clang::SourceLocation(), clang::SourceLocation());
              setSwitchCaseBody(GotoCases.front().first, MovedTail);

              std::vector<clang::Stmt *> Replacement(
                  BodyStmts.begin(), BodyStmts.begin() + SwitchIndex + 1);
              Stmts.erase(Stmts.begin() + Index);
              Stmts.insert(Stmts.begin() + Index, Replacement.begin(),
                           Replacement.end());
              return true;
            }
          }
        }

        bool HasLabel = false;
        for (clang::Stmt *TailStmt : Tail) {
          HasLabel |= stmtContainsAnyLabel(TailStmt);
        }
        if (HasLabel) {
          continue;
        }

        std::vector<clang::SwitchCase *> ContinueCases;
        collectSingleContinueCases(Switch->getBody(), ContinueCases);
        if (ContinueCases.size() != 1) {
          continue;
        }

        auto *MovedTail = clang::CompoundStmt::Create(
            Ctx, Tail, clang::FPOptionsOverride(), clang::SourceLocation(),
            clang::SourceLocation());
        setSwitchCaseBody(ContinueCases.front(), MovedTail);

        std::vector<clang::Stmt *> Replacement(
            BodyStmts.begin(), BodyStmts.begin() + SwitchIndex + 1);
        Stmts.erase(Stmts.begin() + Index);
        Stmts.insert(Stmts.begin() + Index, Replacement.begin(),
                     Replacement.end());
        return true;
      }
    }
    return false;
  }

  bool stmtContainsTargetedLabel(const clang::Stmt *Stmt) {
    if (Stmt == nullptr) {
      return false;
    }
    if (const auto *Label = llvm::dyn_cast<clang::LabelStmt>(Stmt)) {
      // Keep the statement when it carries a label that some rendered
      // goto actually targets -- not merely any nested LabelStmt
      // (dead labelled chunks after a return must still be dropped).
      // Non-structured labels are conservatively treated as targeted.
      llvm::StringRef Name = Label->getDecl()->getIdentifier()->getName();
      if (Name.consume_front("structured_block_")) {
        unsigned Id = 0;
        if (!Name.getAsInteger(10, Id)) {
          return TargetedLabels.count(Id) != 0;
        }
      }
      return true;
    }
    for (const clang::Stmt *Child : Stmt->children()) {
      if (stmtContainsTargetedLabel(Child)) {
        return true;
      }
    }
    return false;
  }

  void dropUnreachableRenderedStmts(std::vector<clang::Stmt *> &Stmts) {
    std::vector<clang::Stmt *> Filtered;
    Filtered.reserve(Stmts.size());
    bool AfterTransfer = false;
    for (clang::Stmt *Stmt : Stmts) {
      // Keep any statement containing a targeted label anywhere
      // inside it, not just a top-level LabelStmt: dropping a
      // compound/control statement with a nested targeted LabelStmt
      // orphaned external gotos targeting that label.
      if (AfterTransfer && !stmtContainsTargetedLabel(Stmt)) {
        continue;
      }
      Filtered.push_back(Stmt);
      AfterTransfer = isRenderedTransfer(Stmt);
    }
    Stmts = std::move(Filtered);
  }

  clang::Stmt *renderCompound(const st::StructuredTree &Tree, st::NodeId Id,
                              RenderContext Context) {
    std::vector<clang::Stmt *> Stmts;
    renderNode(Tree, Id, Stmts, Context);
    while (foldGuardedGotoOverReturn(Stmts)) {
    }
    while (foldSwitchContinueLatchIntoCase(Stmts)) {
    }
    dropUnreachableRenderedStmts(Stmts);
    return clang::CompoundStmt::Create(Ctx, Stmts, clang::FPOptionsOverride(),
                                       clang::SourceLocation(),
                                       clang::SourceLocation());
  }

  clang::Expr *invertCond(clang::Expr *Cond) {
    return invertConditionExpr(Ctx, Cond, /*InBooleanContext=*/true);
  }

  clang::Expr *buildStructuredConditionExpr(
      const st::StructuredCondition &Condition) {
    switch (Condition.NodeKind) {
    case st::StructuredCondition::Kind::Leaf: {
      clang::Expr *Leaf = requireExprPayload(
          Condition.Payload, "structured condition leaf");
      return Condition.Negated ? invertCond(Leaf) : Leaf;
    }
    case st::StructuredCondition::Kind::Not:
      if (Condition.Left == nullptr) {
        throw StructuringDriverError(
            "structured condition negation is missing operand");
      }
      return invertCond(buildStructuredConditionExpr(*Condition.Left));
    case st::StructuredCondition::Kind::And:
    case st::StructuredCondition::Kind::Or: {
      if (Condition.Left == nullptr || Condition.Right == nullptr) {
        throw StructuringDriverError(
            "structured condition binary operator is missing operand");
      }
      clang::Expr *Lhs = buildStructuredConditionExpr(*Condition.Left);
      clang::Expr *Rhs = buildStructuredConditionExpr(*Condition.Right);
      clang::BinaryOperatorKind Op =
          Condition.NodeKind == st::StructuredCondition::Kind::And
              ? clang::BO_LAnd
              : clang::BO_LOr;
      return createBinaryOperator(Ctx, Lhs, Rhs, Op, Ctx.IntTy,
                                  clang::VK_PRValue);
    }
    case st::StructuredCondition::Kind::IndicatorEq:
      throw StructuringDriverError(
          "structured condition IndicatorEq is Solidity-only");
    }
    throw StructuringDriverError("structured condition has unknown node kind");
  }

  clang::Expr *conditionExpr(const st::StructuredNode &Node) {
    clang::Expr *Cond = nullptr;
    if (Node.ConditionTree != nullptr) {
      Cond = buildStructuredConditionExpr(*Node.ConditionTree);
    } else {
      Cond = requireExprPayload(Node.Condition,
                                "structured node condition");
    }
    return Node.ConditionNegated ? invertCond(Cond) : Cond;
  }

  clang::Expr *trueExpr() {
    return clang::IntegerLiteral::Create(Ctx, llvm::APInt(32, 1, false),
                                         Ctx.IntTy, clang::SourceLocation());
  }

  void renderIf(const st::StructuredTree &Tree, const st::StructuredNode &Node,
                std::vector<clang::Stmt *> &Stmts, RenderContext Context) {
    auto *Cond = conditionExpr(Node);
    clang::Stmt *Then = Node.Then == st::InvalidNodeId
                            ? nullptr
                            : renderCompound(Tree, Node.Then, Context);
    clang::Stmt *Else = Node.Else == st::InvalidNodeId
                            ? nullptr
                            : renderCompound(Tree, Node.Else, Context);
    if (Else == nullptr && shouldMaterializeFollowGoto(Tree, Node, Context)) {
      st::BlockId Follow = ifFollowTarget(
          Node.Block, Node.ConditionNegated, Node.TrueTarget, Node.FalseTarget);
      std::vector<clang::Stmt *> ElseStmts;
      if (!renderTargetedTerminal(Follow, ElseStmts)) {
        ElseStmts.push_back(SA.makeGotoStmt(getOrCreateLabel(Follow)));
      }
      if (!ElseStmts.empty()) {
        Else = clang::CompoundStmt::Create(
            Ctx, ElseStmts, clang::FPOptionsOverride(),
            clang::SourceLocation(), clang::SourceLocation());
      }
    }
    // `else { if (...) ... }` 里的 else 体只有一个 if 时，直接挂这个 IfStmt，
    // 打印出来就是 `else if (...)`。长 if/else 链（例如编译器展开的
    // strcmp 循环）可读性差别很大。这里只处理 else 分支，then 分支保留块
    // 作用域。
    if (auto *ElseBlock = llvm::dyn_cast_or_null<clang::CompoundStmt>(Else);
        ElseBlock != nullptr && ElseBlock->size() == 1) {
      if (llvm::isa<clang::IfStmt>(ElseBlock->body_front())) {
        Else = ElseBlock->body_front();
      }
    }
    auto *If = clang::IfStmt::Create(
        Ctx, clang::SourceLocation(), clang::IfStatementKind::Ordinary, nullptr,
        nullptr, Cond, clang::SourceLocation(), clang::SourceLocation(), Then,
        clang::SourceLocation(), Else);
    Stmts.push_back(If);
  }

  void renderIf(const st::StructuredNode &Node,
                std::vector<clang::Stmt *> &Stmts) {
    st::BlockId TrueTarget = Node.TrueTarget;
    st::BlockId FalseTarget = Node.FalseTarget;
    if (Node.Block != st::InvalidBlockId &&
        (TrueTarget == st::InvalidBlockId ||
         FalseTarget == st::InvalidBlockId)) {
      const st::CFGBlock *Block = SharedCfg.getBlock(Node.Block);
      if (Block != nullptr && Block->Successors.size() == 2) {
        if (TrueTarget == st::InvalidBlockId) {
          TrueTarget = Block->Successors[0];
        }
        if (FalseTarget == st::InvalidBlockId) {
          FalseTarget = Block->Successors[1];
        }
      }
    }
    auto *Cond = conditionExpr(Node);
    if (TrueTarget != st::InvalidBlockId) {
      auto *ThenGoto = SA.makeGotoStmt(getOrCreateLabel(TrueTarget));
      auto *If = clang::IfStmt::Create(
          Ctx, clang::SourceLocation(), clang::IfStatementKind::Ordinary,
          nullptr, nullptr, Cond, clang::SourceLocation(),
          clang::SourceLocation(), ThenGoto, clang::SourceLocation());
      Stmts.push_back(If);
    }
    if (FalseTarget != st::InvalidBlockId) {
      Stmts.push_back(SA.makeGotoStmt(getOrCreateLabel(FalseTarget)));
    }
  }

  clang::Stmt *renderSwitch(const st::StructuredTree &Tree,
                            const st::StructuredNode &Node,
                            RenderContext Context) {
    auto *Cond = requireExprPayload(Node.Condition, "switch condition");
    Cond = SA.castRenderSwitchCondition(Cond);
    Context.Breakable = true;
    Context.MaterializeFollowGotos = false;

    auto *Switch = clang::SwitchStmt::Create(
        Ctx, nullptr, nullptr, Cond, clang::SourceLocation(),
        clang::SourceLocation());
    std::vector<clang::Stmt *> Cases;
    std::vector<SwitchBodyLabel> BodyLabels;
    std::map<SwitchBodyKey, std::size_t> BodyLabelIndex;
    st::BlockId DefaultTarget = Node.DefaultTarget;
    if (DefaultTarget == st::InvalidBlockId &&
        Node.Block != st::InvalidBlockId) {
      const st::CFGBlock *Block = SharedCfg.getBlock(Node.Block);
      if (Block != nullptr && !Block->Successors.empty()) {
        DefaultTarget = Block->Successors.front();
      }
    }

    auto BodyKey = [&](st::NodeId Body, st::BlockId Target) {
      if (Target != st::InvalidBlockId && Target == DefaultTarget) {
        return SwitchBodyKey{st::StructuredNodeKind::Goto, Target,
                             st::InvalidNodeId};
      }
      // NOTE: non-default cases must NOT be merged by Target alone:
      // copied regions (e.g. SAILR dephication copies) can share a
      // target block while carrying different bodies. Sharing is
      // expressed upstream by reusing one Body NodeId for equivalent
      // bodies (Phoenix switch builders), which the Body key below
      // already dedups into a single `case A: case B:` chain.
      return SwitchBodyKey{st::StructuredNodeKind::Sequence,
                           st::InvalidBlockId, Body};
    };

    auto AppendSwitchLabel = [&](st::NodeId Body,
                                 st::BlockId Target,
                                 clang::SwitchCase *Label) {
      SwitchBodyKey Key = BodyKey(Body, Target);
      auto It = BodyLabelIndex.find(Key);
      if (It != BodyLabelIndex.end()) {
        SwitchBodyLabel &BodyLabel = BodyLabels[It->second];
        if (auto *CaseLabel =
                llvm::dyn_cast<clang::CaseStmt>(BodyLabel.LastLabel)) {
          CaseLabel->setSubStmt(Label);
        } else {
          llvm::cast<clang::DefaultStmt>(BodyLabel.LastLabel)->setSubStmt(Label);
        }
        BodyLabel.LastLabel = Label;
      } else {
        BodyLabelIndex.emplace(Key, BodyLabels.size());
        BodyLabels.push_back({Label, Body, Target});
        Cases.push_back(Label);
      }
      Switch->addSwitchCase(Label);
    };

    for (const auto &Case : Node.StructuredCases) {
      auto *CaseStmt = clang::CaseStmt::Create(
          Ctx, requireExprPayload(Case.Value, "switch case value"), nullptr,
          clang::SourceLocation(), clang::SourceLocation(),
          clang::SourceLocation());
      AppendSwitchLabel(Case.Body, Case.Target, CaseStmt);
    }

    if (Node.Default != st::InvalidNodeId) {
      auto *Default = new (Ctx) clang::DefaultStmt(
          clang::SourceLocation(), clang::SourceLocation(), nullptr);
      AppendSwitchLabel(Node.Default, DefaultTarget, Default);
    }

    for (const SwitchBodyLabel &BodyLabel : BodyLabels) {
      if (auto *CaseLabel = llvm::dyn_cast<clang::CaseStmt>(BodyLabel.LastLabel)) {
        CaseLabel->setSubStmt(renderSwitchCaseBody(Tree, BodyLabel, Context));
      } else {
        llvm::cast<clang::DefaultStmt>(BodyLabel.LastLabel)->setSubStmt(
            renderSwitchCaseBody(Tree, BodyLabel, Context));
      }
    }

    auto *Body = clang::CompoundStmt::Create(
        Ctx, Cases, clang::FPOptionsOverride(), clang::SourceLocation(),
        clang::SourceLocation());
    Switch->setBody(Body);
    return Switch;
  }

  clang::Stmt *renderSwitch(const st::StructuredNode &Node) {
    st::BlockId DefaultTarget = Node.DefaultTarget;
    if (DefaultTarget == st::InvalidBlockId &&
        Node.Block != st::InvalidBlockId) {
      const st::CFGBlock *Block = SharedCfg.getBlock(Node.Block);
      if (Block != nullptr && !Block->Successors.empty()) {
        DefaultTarget = Block->Successors.front();
      }
    }

    auto *Cond = requireExprPayload(Node.Condition, "switch condition");
    Cond = SA.castRenderSwitchCondition(Cond);

    auto *Switch = clang::SwitchStmt::Create(
        Ctx, nullptr, nullptr, Cond, clang::SourceLocation(),
        clang::SourceLocation());
    std::vector<clang::Stmt *> Cases;

    clang::Stmt *DefaultBody = nullptr;
    if (DefaultTarget != st::InvalidBlockId) {
      DefaultBody = SA.makeGotoStmt(getOrCreateLabel(DefaultTarget));
    } else {
      DefaultBody = new (Ctx) clang::NullStmt(clang::SourceLocation());
    }
    auto *Default = new (Ctx) clang::DefaultStmt(
        clang::SourceLocation(), clang::SourceLocation(), DefaultBody);

    for (const auto &Case : Node.Cases) {
      auto *CaseStmt = clang::CaseStmt::Create(
          Ctx, requireExprPayload(Case.Value, "switch case value"), nullptr,
          clang::SourceLocation(), clang::SourceLocation(),
          clang::SourceLocation());
      assert(Case.Target != st::InvalidBlockId);
      CaseStmt->setSubStmt(SA.makeGotoStmt(getOrCreateLabel(Case.Target)));
      Switch->addSwitchCase(CaseStmt);
      Cases.push_back(CaseStmt);
    }

    Switch->addSwitchCase(Default);
    Cases.push_back(Default);
    auto *Body = clang::CompoundStmt::Create(
        Ctx, Cases, clang::FPOptionsOverride(), clang::SourceLocation(),
        clang::SourceLocation());
    Switch->setBody(Body);
    return Switch;
  }

  clang::Stmt *renderWhile(const st::StructuredTree &Tree,
                           const st::StructuredNode &Node) {
    RenderContext BodyContext{/*Breakable=*/true, /*Continuable=*/true,
                              Node.BreakTarget};
    BodyContext.FallthroughBlock = Node.Block;
    BodyContext.MaterializeFollowGotos = false;
    return clang::WhileStmt::Create(
        Ctx, nullptr, conditionExpr(Node),
        renderCompound(Tree, Node.Body, BodyContext),
        clang::SourceLocation(), clang::SourceLocation(),
        clang::SourceLocation());
  }

  clang::Stmt *renderDoWhile(const st::StructuredTree &Tree,
                             const st::StructuredNode &Node) {
    RenderContext BodyContext{/*Breakable=*/true, /*Continuable=*/true,
                              Node.BreakTarget};
    BodyContext.FallthroughBlock = Node.Block;
    BodyContext.MaterializeFollowGotos = false;
    clang::Stmt *Body = renderCompound(Tree, Node.Body, BodyContext);
    if (Node.Block != st::InvalidBlockId &&
        TargetedLabels.count(Node.Block) != 0 &&
        LabelNodeBlocks.count(Node.Block) == 0) {
      if (auto *BodyCompound = llvm::dyn_cast<clang::CompoundStmt>(Body)) {
        clang::LabelStmt *LabelStmt = getOrCreateLabelStmt(Node.Block);
        if (EmittedLabelStmts.insert(LabelStmt).second) {
          std::vector<clang::Stmt *> BodyStmts(BodyCompound->body_begin(),
                                               BodyCompound->body_end());
          // Jumping to a do-while's condition block must evaluate the
          // condition without re-running the body; place the label at the end
          // of the body immediately before the closing brace.
          BodyStmts.push_back(LabelStmt);
          Body = clang::CompoundStmt::Create(
              Ctx, BodyStmts, clang::FPOptionsOverride(),
              clang::SourceLocation(), clang::SourceLocation());
        }
      }
    }
    return new (Ctx) clang::DoStmt(
        Body, conditionExpr(Node), clang::SourceLocation(),
        clang::SourceLocation(), clang::SourceLocation());
  }

  clang::Stmt *renderInfiniteLoop(const st::StructuredTree &Tree,
                                  const st::StructuredNode &Node) {
    RenderContext BodyContext{/*Breakable=*/true, /*Continuable=*/true,
                              Node.BreakTarget};
    BodyContext.FallthroughBlock = Node.Block;
    BodyContext.MaterializeFollowGotos = false;
    return clang::WhileStmt::Create(
        Ctx, nullptr, trueExpr(), renderCompound(Tree, Node.Body, BodyContext),
        clang::SourceLocation(), clang::SourceLocation(),
        clang::SourceLocation());
  }

  void replaceCFG(std::vector<clang::Stmt *> Stmts) {
    CFGBlock &Entry = Cfg.getEntry();
    Entry.clear();
    Entry.succ_clear();
    Entry.pred_clear();
    for (clang::Stmt *Stmt : Stmts) {
      Entry.appendStmt(Stmt);
    }

    for (CFGBlock *Block : std::vector<CFGBlock *>(Cfg.begin(), Cfg.end())) {
      if (Block == &Entry) {
        continue;
      }
      Block->succ_clear();
      Block->pred_clear();
      Cfg.remove(Block);
    }
  }
};

bool labelChainEndsWithNullStmt(const clang::Stmt *Stmt) {
  while (Stmt != nullptr) {
    if (llvm::isa<clang::NullStmt>(Stmt)) {
      return true;
    }
    if (const auto *Label = llvm::dyn_cast<clang::LabelStmt>(Stmt)) {
      Stmt = Label->getSubStmt();
      continue;
    }
    if (const auto *Case = llvm::dyn_cast<clang::CaseStmt>(Stmt)) {
      Stmt = Case->getSubStmt();
      continue;
    }
    if (const auto *Default = llvm::dyn_cast<clang::DefaultStmt>(Stmt)) {
      Stmt = Default->getSubStmt();
      continue;
    }
    return false;
  }
  return false;
}

clang::Expr *makeVoidZeroExpr(clang::ASTContext &Ctx) {
  clang::Expr *Zero = clang::IntegerLiteral::Create(
      Ctx, llvm::APInt(32, 0, false), Ctx.IntTy, clang::SourceLocation());
  return clang::CStyleCastExpr::Create(
      Ctx, Ctx.VoidTy, clang::VK_PRValue, clang::CK_ToVoid, Zero, nullptr,
      clang::FPOptionsOverride(), Ctx.getTrivialTypeSourceInfo(Ctx.VoidTy),
      clang::SourceLocation(), clang::SourceLocation());
}

// StmtPrinter::VisitNullStmt is intentionally silent, so a trailing LabelStmt
// whose sub-stmt chain ends in NullStmt prints as a dangling label before `}`
// or a do-while condition (clang -Wc23-extensions). Append an explicit,
// side-effect-free `(void)0;` sibling while keeping the LabelStmt's own
// sub-stmt as NullStmt for GotoFallback assertions and folding.
class TrailingLabelNormalizer {
  clang::ASTContext &Ctx;

  void normalizeList(std::vector<clang::Stmt *> &List) {
    for (clang::Stmt *&Stmt : List) {
      normalizeStmt(Stmt);
    }
    // NullStmt placeholders (for example unused load slots) print nothing, so
    // the effective end of the statement list is the last non-NullStmt child.
    std::size_t LastVisible = List.size();
    while (LastVisible > 0 &&
           (List[LastVisible - 1] == nullptr ||
            llvm::isa<clang::NullStmt>(List[LastVisible - 1]))) {
      --LastVisible;
    }
    if (LastVisible > 0) {
      if (auto *Label = llvm::dyn_cast_or_null<clang::LabelStmt>(
              List[LastVisible - 1])) {
        if (labelChainEndsWithNullStmt(Label->getSubStmt())) {
          List.insert(List.begin() + static_cast<std::ptrdiff_t>(LastVisible),
                      makeVoidZeroExpr(Ctx));
        }
      }
    }
  }

  void normalizeBody(clang::Stmt *&Body) {
    if (Body == nullptr) {
      return;
    }
    if (auto *Label = llvm::dyn_cast<clang::LabelStmt>(Body)) {
      if (labelChainEndsWithNullStmt(Label->getSubStmt())) {
        std::vector<clang::Stmt *> BodyList = {Label, makeVoidZeroExpr(Ctx)};
        Body = clang::CompoundStmt::Create(
            Ctx, BodyList, clang::FPOptionsOverride(),
            clang::SourceLocation(), clang::SourceLocation());
        return;
      }
    }
    normalizeStmt(Body);
  }

  void normalizeStmt(clang::Stmt *&Stmt) {
    if (Stmt == nullptr) {
      return;
    }
    if (auto *Compound = llvm::dyn_cast<clang::CompoundStmt>(Stmt)) {
      std::vector<clang::Stmt *> Body(Compound->body_begin(),
                                      Compound->body_end());
      normalizeList(Body);
      Stmt = clang::CompoundStmt::Create(
          Ctx, Body, clang::FPOptionsOverride(), clang::SourceLocation(),
          clang::SourceLocation());
      return;
    }
    if (auto *If = llvm::dyn_cast<clang::IfStmt>(Stmt)) {
      clang::Stmt *Then = If->getThen();
      normalizeBody(Then);
      If->setThen(Then);
      clang::Stmt *Else = If->getElse();
      if (Else != nullptr) {
        normalizeBody(Else);
        If->setElse(Else);
      }
      return;
    }
    if (auto *While = llvm::dyn_cast<clang::WhileStmt>(Stmt)) {
      clang::Stmt *Body = While->getBody();
      normalizeBody(Body);
      While->setBody(Body);
      return;
    }
    if (auto *Do = llvm::dyn_cast<clang::DoStmt>(Stmt)) {
      clang::Stmt *Body = Do->getBody();
      normalizeBody(Body);
      Do->setBody(Body);
      return;
    }
    if (auto *For = llvm::dyn_cast<clang::ForStmt>(Stmt)) {
      clang::Stmt *Body = For->getBody();
      normalizeBody(Body);
      For->setBody(Body);
      return;
    }
    if (auto *Switch = llvm::dyn_cast<clang::SwitchStmt>(Stmt)) {
      clang::Stmt *Body = Switch->getBody();
      normalizeBody(Body);
      Switch->setBody(Body);
      return;
    }
    if (auto *Case = llvm::dyn_cast<clang::CaseStmt>(Stmt)) {
      clang::Stmt *Sub = Case->getSubStmt();
      normalizeBody(Sub);
      Case->setSubStmt(Sub);
      return;
    }
    if (auto *Default = llvm::dyn_cast<clang::DefaultStmt>(Stmt)) {
      clang::Stmt *Sub = Default->getSubStmt();
      normalizeBody(Sub);
      Default->setSubStmt(Sub);
      return;
    }
    if (auto *Label = llvm::dyn_cast<clang::LabelStmt>(Stmt)) {
      clang::Stmt *Sub = Label->getSubStmt();
      normalizeStmt(Sub);
      Label->setSubStmt(Sub);
      return;
    }
  }

public:
  explicit TrailingLabelNormalizer(clang::ASTContext &Ctx) : Ctx(Ctx) {}

  void run(std::vector<clang::Stmt *> &Stmts) { normalizeList(Stmts); }
  void run(clang::Stmt *&Root) { normalizeStmt(Root); }
};

} // namespace

void cleanupRenderedStatements(clang::ASTContext &Ctx,
                               std::vector<clang::Stmt *> &Stmts) {
  RenderedStmtCleaner Cleaner(Ctx);
  Cleaner.run(Stmts);
  TrailingLabelNormalizer Normalizer(Ctx);
  Normalizer.run(Stmts);
}

// Final AST-level pass used after local-variable coalescing/final expression
// normalization, which can drop the statement that used to follow a label and
// expose a trailing LabelStmt again.
void normalizeTrailingLabels(clang::ASTContext &Ctx, clang::Stmt *&Root) {
  TrailingLabelNormalizer Normalizer(Ctx);
  Normalizer.run(Root);
}

void StructuringDriver::execute() {
  StructuringDriverAdapter Adapter(*this, FCtx);
  Adapter.execute();
}

const Options &StructuringDriver::getOptions() const {
  return FCtx.getOpts();
}

llvm::StringRef StructuringDriver::getFunctionName() const {
  return FCtx.getFunction().getName();
}

clang::FunctionDecl *StructuringDriver::getFunctionDecl() const {
  return FCtx.getFunctionDecl();
}

clang::LabelStmt *
StructuringDriver::createStructuredBlockLabelStmt(unsigned BlockId) {
  std::string Name = "structured_block_" + std::to_string(BlockId);
  clang::IdentifierInfo *II = FCtx.getIdentifierInfo(Name);
  auto *Decl = clang::LabelDecl::Create(Ctx, FCtx.getFunctionDecl(),
                                        clang::SourceLocation(), II);
  return new (Ctx)
      clang::LabelStmt(clang::SourceLocation(), Decl,
                       new (Ctx) clang::NullStmt(clang::SourceLocation()));
}

} // namespace notdec::llvm2c
