#include <cassert>
#include <map>
#include <memory>
#include <optional>
#include <set>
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
#include <llvm/Support/Casting.h>

#include "notdec-backends/Structuring/StructurerRegistry.h"
#include "notdec-llvm2c/CFG.h"
#include "notdec-llvm2c/StructuralAnalysis.h"
#include "notdec-llvm2c/StructuringDriver.h"
#include "notdec-llvm2c/Utils.h"

namespace notdec::llvm2c {

namespace st = notdec::backend::structuring;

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

class StructuringDriverAdapter {
  CFG &Cfg;
  clang::ASTContext &Ctx;
  StructuringDriver &SA;

  std::vector<clang::Stmt *> Payloads;
  st::StructuredCFG SharedCfg;
  std::map<st::VVarId, clang::VarDecl *> DephicationVarDecls;
  std::map<clang::VarDecl *, clang::DeclStmt *> CopiedDephicationDecls;
  std::map<st::BlockId, clang::LabelStmt *> Labels;
  std::map<clang::ValueDecl *, st::PayloadRef> ConditionDeclPayloads;
  std::map<std::string, st::PayloadRef> ConditionIntegerPayloads;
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
  // A structured subtree may be rendered from more than one place (for
  // example when a switch default/case pair or a region fallback reuses one
  // subtree).  Emit each LabelStmt at most once so one function never prints
  // the same label twice.
  std::set<clang::LabelStmt *> EmittedLabelStmts;
  // Blocks that already own an explicit Label node in the structured tree.
  std::set<st::BlockId> LabelNodeBlocks;

  // Some cleanup rules can leave loop-control nodes outside real loops; this
  // tracks where break/continue can be emitted as C syntax.
  struct RenderContext {
    bool Breakable = false;
    bool Continuable = false;
    st::BlockId BreakTarget = st::InvalidBlockId;
  };

public:
  StructuringDriverAdapter(StructuringDriver &SA)
      : Cfg(SA.getRenderCFG()), Ctx(SA.getRenderASTContext()), SA(SA) {}

  void execute() {
    std::unique_ptr<st::Structurer> Structurer =
        st::createStructurer(SA.getStructurerName());
    assert(Structurer != nullptr);
    SharedCfg = buildCFG();
    SharedCfg.setPayloadMaterializeHook(
        [this](const st::PayloadMaterializeContext &Context,
               st::PayloadMaterializeKind, st::PayloadRef Payload,
               std::size_t) -> std::optional<st::PayloadRef> {
          return materializePayload(Context, Payload);
        },
        /*SupportsPredecessorRewrite=*/true,
        /*SupportsGroupedPredecessorRewrite=*/true);
    st::StructuredTree Tree = Structurer->structure(SharedCfg);
    for (const st::StructuredNode &N : Tree.nodes()) {
      if (N.Kind == st::StructuredNodeKind::Label &&
          N.Block != st::InvalidBlockId) {
        LabelNodeBlocks.insert(N.Block);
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
      if (Node->BreakTarget != st::InvalidBlockId) {
        ChildContext.BreakTarget = Node->BreakTarget;
      }
    }

    for (st::NodeId Child : Node->Children) {
      collectGotoTargets(Tree, Child, ChildContext);
    }
    RenderContext SwitchContext = Context;
    if (Node->Kind == st::StructuredNodeKind::Switch) {
      SwitchContext.Breakable = true;
    }
    for (const st::StructuredSwitchCase &Case : Node->StructuredCases) {
      collectGotoTargets(Tree, Case.Body, SwitchContext);
    }
    collectGotoTargets(Tree, Node->Then, Context);
    collectGotoTargets(Tree, Node->Else, Context);
    collectGotoTargets(Tree, Node->Body, ChildContext);
    collectGotoTargets(Tree, Node->Default, SwitchContext);
  }

  st::StructuredCFG buildCFG() {
    st::StructuredCFG Ret;
    std::map<std::pair<st::BlockId, std::string>, st::VVarId> DephicationVVars;

    for (CFGBlock *Block : Cfg) {
      st::CFGBlock NewBlock;
      NewBlock.Id = Block->getBlockID();
      bool HasReturnStmt = false;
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
      } else if (Block->succ_size() == 0 && Block->size() == 0 &&
                 Block->getTerminatorStmt() == nullptr) {
        // LLVM unreachable lowers to an empty, closed CFG block in this C CFG.
        // Mark only that narrow shape as a SAILR terminal.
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
          NewBlock.Cases.push_back({addPayload(Case), (*SuccIt)->getBlockID()});
          ++SuccIt;
        }
      }

      Ret.addBlock(std::move(NewBlock));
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
      for (st::NodeId Child : Node->Children) {
        renderNode(Tree, Child, Stmts, Context);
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
        break;
      }
      for (st::PayloadRef Ref : Node->Statements) {
        Stmts.push_back(getPayload(Ref));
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
    case st::StructuredNodeKind::Unreachable:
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

  clang::Expr *conditionExpr(const st::StructuredNode &Node) {
    auto *Cond = llvm::cast<clang::Expr>(getPayload(Node.Condition));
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
    auto *Cond = llvm::cast<clang::Expr>(getPayload(Node.Condition));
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
    auto *Cond = llvm::cast<clang::Expr>(getPayload(Node.Condition));
    Cond = SA.castRenderSwitchCondition(Cond);
    Context.Breakable = true;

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
          Ctx, llvm::cast<clang::Expr>(getPayload(Case.Value)), nullptr,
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

    auto *Cond = llvm::cast<clang::Expr>(getPayload(Node.Condition));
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
          Ctx, llvm::cast<clang::Expr>(getPayload(Case.Value)), nullptr,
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

} // namespace

void cleanupRenderedStatements(clang::ASTContext &Ctx,
                               std::vector<clang::Stmt *> &Stmts) {
  RenderedStmtCleaner Cleaner(Ctx);
  Cleaner.run(Stmts);
}

void StructuringDriver::execute() {
  StructuringDriverAdapter Adapter(*this);
  Adapter.execute();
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
