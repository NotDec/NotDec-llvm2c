#include "notdec-llvm2c/CBackendHelpers.h"

#include <algorithm>
#include <cassert>
#include <functional>
#include <map>
#include <memory>
#include <set>
#include <string>
#include <utility>
#include <vector>

#include <clang/AST/ASTContext.h>
#include <clang/AST/Decl.h>
#include <clang/AST/Expr.h>
#include <clang/AST/OperationKinds.h>
#include <clang/AST/Stmt.h>
#include <clang/AST/Type.h>
#include <clang/Analysis/CFG.h>
#include <llvm/ADT/SmallString.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/Intrinsics.h>

#include "notdec-llvm2c/CCodeTransform.h"

namespace notdec::llvm2c {

// 这些函数原来散在 StructuralAnalysis.cpp 的顶部；拆 TU 后 CFGBuilder 也要用，
// 声明在 CBackendHelpers.h。定义集中在这里，避免每个 TU 各带一份小块工具。

// LLVM overflow intrinsics return {value, overflow}. Keep the value half as
// normal arithmetic, and model the overflow flag with a fake helper call. Other
// aggregate returns still need dedicated handling.
std::optional<llvm::Instruction::BinaryOps>
overflowIntrinsicBinaryOp(llvm::Intrinsic::ID ID) {
  switch (ID) {
  case llvm::Intrinsic::sadd_with_overflow:
  case llvm::Intrinsic::uadd_with_overflow:
    return llvm::Instruction::Add;
  case llvm::Intrinsic::ssub_with_overflow:
  case llvm::Intrinsic::usub_with_overflow:
    return llvm::Instruction::Sub;
  case llvm::Intrinsic::smul_with_overflow:
  case llvm::Intrinsic::umul_with_overflow:
    return llvm::Instruction::Mul;
  default:
    return std::nullopt;
  }
}

bool isHandledOverflowIntrinsic(const llvm::Function &F) {
  return overflowIntrinsicBinaryOp(F.getIntrinsicID()).has_value();
}

llvm::StringRef
overflowIntrinsicHelperPrefix(llvm::Intrinsic::ID ID) {
  switch (ID) {
  case llvm::Intrinsic::sadd_with_overflow:
    return "llvm_sadd_is_overflow_i";
  case llvm::Intrinsic::uadd_with_overflow:
    return "llvm_uadd_is_overflow_i";
  case llvm::Intrinsic::ssub_with_overflow:
    return "llvm_ssub_is_overflow_i";
  case llvm::Intrinsic::usub_with_overflow:
    return "llvm_usub_is_overflow_i";
  case llvm::Intrinsic::smul_with_overflow:
    return "llvm_smul_is_overflow_i";
  case llvm::Intrinsic::umul_with_overflow:
    return "llvm_umul_is_overflow_i";
  default:
    return "";
  }
}

std::optional<std::string>
overflowHelperTypeSuffix(llvm::StringRef FName) {
  for (llvm::StringRef Prefix :
       {"llvm_sadd_is_overflow_", "llvm_uadd_is_overflow_",
        "llvm_ssub_is_overflow_", "llvm_usub_is_overflow_",
        "llvm_smul_is_overflow_", "llvm_umul_is_overflow_"}) {
    if (FName.starts_with(Prefix)) {
      return FName.drop_front(Prefix.size()).str();
    }
  }
  return std::nullopt;
}


bool canIgnore(llvm::Instruction::CastOps OpCode) {
  switch (OpCode) {
  case llvm::Instruction::PtrToInt:
  case llvm::Instruction::IntToPtr:
  case llvm::Instruction::BitCast:
    return true;
  default:
    return false;
  }
  return false;
}


/// Handle the cast instruction. Shared by instruction visitor and expr
/// builder (for ConstantExpr operators).

/// Check if the block is the entry block of the function, or a must via block
/// that follows the entry.
bool isEntryLikeBlock(llvm::BasicBlock &bb) {
  llvm::Function *F = bb.getParent();
  llvm::BasicBlock *entry = &F->getEntryBlock();
  // from entry, continue if unique successor and predecessor.
  do {
    if (entry == &bb) {
      return true;
    }
    entry = entry->getUniqueSuccessor();
  } while (entry != nullptr && entry->getUniquePredecessor() != nullptr);
  return false;
}

std::string sharedValueName(llvm::Value &Val) {
  if (Val.hasName()) {
    return Val.getName().str();
  }
  if (auto *C = llvm::dyn_cast<llvm::ConstantInt>(&Val)) {
    llvm::SmallString<32> Text;
    C->getValue().toString(Text, 10, /*isSigned=*/false);
    return Text.str().str();
  }
  return "incoming";
}

namespace {

using clang::ASTContext;
using clang::BinaryOperator;
using clang::CFGBlock;
using clang::CFGElement;
using clang::CFGStmt;
using clang::CompoundStmt;
using clang::Decl;
using clang::DeclRefExpr;
using clang::DeclStmt;
using clang::Expr;
using clang::FunctionDecl;
using clang::ImplicitCastExpr;
using clang::IntegerLiteral;
using clang::ParmVarDecl;
using clang::QualType;
using clang::Stmt;
using clang::VarDecl;

template <typename T>
void addUnique(std::vector<T *> &Vec, T *Ptr) {
  if (Ptr == nullptr) {
    return;
  }
  if (std::find(Vec.begin(), Vec.end(), Ptr) == Vec.end()) {
    Vec.push_back(Ptr);
  }
}

template <typename T>
bool containsPtr(const std::vector<T *> &Vec, const T *Ptr) {
  return std::find(Vec.begin(), Vec.end(), Ptr) != Vec.end();
}

bool isTrackedLocalVar(const VarDecl *VD, const FunctionDecl *FD) {
  if (VD == nullptr || FD == nullptr) {
    return false;
  }
  if (VD->isStaticLocal()) {
    return false;
  }
  if (!VD->isLocalVarDeclOrParm()) {
    return false;
  }
  return VD->getDeclContext() == FD;
}

bool isExactScalarType(ASTContext &Ctx, QualType Ty) {
  if (Ty.isNull()) {
    return false;
  }
  if (Ty.isConstQualified() || Ty.isVolatileQualified()) {
    return false;
  }
  if (!Ty->isScalarType() || Ty->isAnyComplexType() ||
      Ty->isMemberPointerType() || Ty->isAtomicType()) {
    return false;
  }
  if (Ty->isArrayType() || Ty->isRecordType() || Ty->isVoidType() ||
      Ty->isFunctionType() || Ty->isReferenceType()) {
    return false;
  }
  (void)Ctx;
  return true;
}

bool sameExactType(ASTContext &Ctx, QualType A, QualType B) {
  if (A.isNull() || B.isNull()) {
    return false;
  }
  if (A.getCanonicalType() != B.getCanonicalType()) {
    return false;
  }
  return Ctx.hasSameType(A, B);
}

bool isGeneratedTempName(llvm::StringRef Name) {
  if (Name.empty()) {
    return false;
  }
  llvm::StringRef Rest;
  if (Name.starts_with("buf")) {
    Rest = Name.drop_front(3);
  } else if (Name.starts_with("v") || Name.starts_with("p") ||
             Name.starts_with("s") || Name.starts_with("f")) {
    Rest = Name.drop_front(1);
  } else {
    return false;
  }
  if (Rest.empty()) {
    return false;
  }
  auto IsDigits = [](llvm::StringRef S) {
    if (S.empty()) {
      return false;
    }
    return std::all_of(S.begin(), S.end(),
                       [](char C) { return C >= '0' && C <= '9'; });
  };
  if (IsDigits(Rest)) {
    return true;
  }
  std::size_t Pos = Rest.find('_');
  if (Pos == llvm::StringRef::npos) {
    return false;
  }
  return IsDigits(Rest.substr(0, Pos)) && IsDigits(Rest.drop_front(Pos + 1));
}

Expr *stripParens(Expr *E) {
  while (auto *P = llvm::dyn_cast_or_null<clang::ParenExpr>(E)) {
    E = P->getSubExpr();
  }
  return E;
}

bool isLValueToRValueCast(const clang::CastExpr *Cast) {
  return Cast != nullptr && Cast->getCastKind() == clang::CK_LValueToRValue;
}

VarDecl *simpleLValueVar(Expr *E) {
  E = stripParens(E);
  auto *DR = llvm::dyn_cast_or_null<DeclRefExpr>(E);
  if (DR == nullptr) {
    return nullptr;
  }
  return llvm::dyn_cast<VarDecl>(DR->getDecl());
}

VarDecl *simpleReadVar(Expr *E) {
  E = stripParens(E);
  while (auto *Cast = llvm::dyn_cast_or_null<clang::CastExpr>(E)) {
    auto *ICE = llvm::dyn_cast<ImplicitCastExpr>(Cast);
    if (ICE == nullptr || !isLValueToRValueCast(ICE)) {
      break;
    }
    E = stripParens(ICE->getSubExpr());
  }
  auto *DR = llvm::dyn_cast_or_null<DeclRefExpr>(E);
  if (DR == nullptr) {
    return nullptr;
  }
  return llvm::dyn_cast<VarDecl>(DR->getDecl());
}

VarDecl *readVarThroughCasts(Expr *E) {
  E = stripParens(E);
  while (auto *Cast = llvm::dyn_cast_or_null<clang::CastExpr>(E)) {
    E = stripParens(Cast->getSubExpr());
  }
  auto *DR = llvm::dyn_cast_or_null<DeclRefExpr>(E);
  if (DR == nullptr) {
    return nullptr;
  }
  return llvm::dyn_cast<VarDecl>(DR->getDecl());
}

struct VarAccess {
  std::vector<VarDecl *> Reads;
  std::vector<VarDecl *> Writes;
  std::vector<VarDecl *> MustDefs;
  std::vector<DeclRefExpr *> ReadRefs;
  std::vector<DeclRefExpr *> WriteRefs;
};

void collectExprAccess(Expr *E, VarAccess &A, bool TopLevel,
                       const FunctionDecl *FD);

void collectTypeSizeExprsRec(QualType QT, std::vector<Expr *> &Out,
                             std::set<const clang::Type *> &Visited) {
  if (QT.isNull()) {
    return;
  }
  const clang::Type *T = QT.getTypePtr();
  if (T == nullptr) {
    return;
  }
  T = T->getUnqualifiedDesugaredType();
  if (T == nullptr || !Visited.insert(T).second) {
    return;
  }
  if (auto *VAT = llvm::dyn_cast<clang::VariableArrayType>(T)) {
    if (Expr *Size = VAT->getSizeExpr()) {
      Out.push_back(Size);
    }
    collectTypeSizeExprsRec(VAT->getElementType(), Out, Visited);
    return;
  }
  if (auto *DAT = llvm::dyn_cast<clang::DependentSizedArrayType>(T)) {
    if (Expr *Size = DAT->getSizeExpr()) {
      Out.push_back(Size);
    }
    collectTypeSizeExprsRec(DAT->getElementType(), Out, Visited);
    return;
  }
  if (auto *AT = llvm::dyn_cast<clang::ArrayType>(T)) {
    collectTypeSizeExprsRec(AT->getElementType(), Out, Visited);
    return;
  }
  if (auto *PT = llvm::dyn_cast<clang::PointerType>(T)) {
    collectTypeSizeExprsRec(PT->getPointeeType(), Out, Visited);
    return;
  }
  if (auto *MPT = llvm::dyn_cast<clang::MemberPointerType>(T)) {
    collectTypeSizeExprsRec(MPT->getPointeeType(), Out, Visited);
    return;
  }
  if (auto *BT = llvm::dyn_cast<clang::BlockPointerType>(T)) {
    collectTypeSizeExprsRec(BT->getPointeeType(), Out, Visited);
    return;
  }
  if (auto *RT = llvm::dyn_cast<clang::ReferenceType>(T)) {
    collectTypeSizeExprsRec(RT->getPointeeType(), Out, Visited);
    return;
  }
  if (auto *ATT = llvm::dyn_cast<clang::AttributedType>(T)) {
    collectTypeSizeExprsRec(ATT->getModifiedType(), Out, Visited);
    return;
  }
}

void collectTypeSizeExprs(QualType Ty, std::vector<Expr *> &Out) {
  std::set<const clang::Type *> Visited;
  collectTypeSizeExprsRec(Ty, Out, Visited);
}

void collectTypeSizeExprAccess(QualType Ty, VarAccess &A,
                               const FunctionDecl *FD) {
  std::vector<Expr *> SizeExprs;
  collectTypeSizeExprs(Ty, SizeExprs);
  for (Expr *Size : SizeExprs) {
    collectExprAccess(Size, A, false, FD);
  }
}

void addReadAccess(DeclRefExpr *DR, VarAccess &A, const FunctionDecl *FD) {
  if (DR == nullptr) {
    return;
  }
  auto *VD = llvm::dyn_cast<VarDecl>(DR->getDecl());
  if (!isTrackedLocalVar(VD, FD)) {
    return;
  }
  addUnique(A.Reads, VD);
  addUnique(A.ReadRefs, DR);
}

void addWriteAccess(DeclRefExpr *DR, bool MustDef, VarAccess &A,
                    const FunctionDecl *FD) {
  if (DR == nullptr) {
    return;
  }
  auto *VD = llvm::dyn_cast<VarDecl>(DR->getDecl());
  if (!isTrackedLocalVar(VD, FD)) {
    return;
  }
  addUnique(A.Writes, VD);
  addUnique(A.WriteRefs, DR);
  if (MustDef) {
    addUnique(A.MustDefs, VD);
  }
}

void handleAssignmentLHS(Expr *LHS, bool MustDef, VarAccess &A,
                         const FunctionDecl *FD) {
  LHS = stripParens(LHS);
  if (auto *DR = llvm::dyn_cast_or_null<DeclRefExpr>(LHS)) {
    addWriteAccess(DR, MustDef, A, FD);
    return;
  }
  // Complex lvalue: the base pointer / index expressions are reads; the
  // written memory does not name a local scalar.
  collectExprAccess(LHS, A, false, FD);
}

void handleCompoundLHS(Expr *LHS, bool MustDef, VarAccess &A,
                       const FunctionDecl *FD) {
  LHS = stripParens(LHS);
  if (auto *DR = llvm::dyn_cast_or_null<DeclRefExpr>(LHS)) {
    addReadAccess(DR, A, FD);
    addWriteAccess(DR, MustDef, A, FD);
    return;
  }
  collectExprAccess(LHS, A, false, FD);
}

void collectAddrOfOperandReads(Expr *E, VarAccess &A, const FunctionDecl *FD) {
  if (E == nullptr) {
    return;
  }
  E = stripParens(E);
  if (llvm::isa<DeclRefExpr>(E)) {
    // Taking the address of a variable does not read its value. The variable
    // itself is marked address-taken separately and excluded from candidates.
    return;
  }
  if (auto *AR = llvm::dyn_cast<clang::ArraySubscriptExpr>(E)) {
    // `&p[i]` / `&a[i]`: evaluating the base pointer and index may read values.
    collectExprAccess(AR->getBase(), A, false, FD);
    collectExprAccess(AR->getIdx(), A, false, FD);
    return;
  }
  if (auto *UO = llvm::dyn_cast<clang::UnaryOperator>(E);
      UO != nullptr && UO->getOpcode() == clang::UO_Deref) {
    // `&*p` is equivalent to p for evaluation purposes.
    collectExprAccess(UO->getSubExpr(), A, false, FD);
    return;
  }
  collectExprAccess(E, A, false, FD);
}

void collectExprAccess(Expr *E, VarAccess &A, bool TopLevel,
                       const FunctionDecl *FD) {
  if (E == nullptr) {
    return;
  }
  if (auto *P = llvm::dyn_cast<clang::ParenExpr>(E)) {
    collectExprAccess(P->getSubExpr(), A, TopLevel, FD);
    return;
  }
  if (auto *Cast = llvm::dyn_cast<clang::CastExpr>(E)) {
    collectExprAccess(Cast->getSubExpr(), A, TopLevel, FD);
    return;
  }
  if (auto *DR = llvm::dyn_cast<DeclRefExpr>(E)) {
    addReadAccess(DR, A, FD);
    return;
  }
  if (auto *BO = llvm::dyn_cast<BinaryOperator>(E)) {
    if (BO->getOpcode() == clang::BO_Assign) {
      handleAssignmentLHS(BO->getLHS(), TopLevel, A, FD);
      collectExprAccess(BO->getRHS(), A, false, FD);
      return;
    }
    if (BO->isAssignmentOp()) {
      handleCompoundLHS(BO->getLHS(), TopLevel, A, FD);
      collectExprAccess(BO->getRHS(), A, false, FD);
      return;
    }
    if (BO->getOpcode() == clang::BO_Comma) {
      collectExprAccess(BO->getLHS(), A, TopLevel, FD);
      collectExprAccess(BO->getRHS(), A, TopLevel, FD);
      return;
    }
    collectExprAccess(BO->getLHS(), A, false, FD);
    collectExprAccess(BO->getRHS(), A, false, FD);
    return;
  }
  if (auto *UO = llvm::dyn_cast<clang::UnaryOperator>(E)) {
    switch (UO->getOpcode()) {
    case clang::UO_AddrOf:
      collectAddrOfOperandReads(UO->getSubExpr(), A, FD);
      return;
    case clang::UO_PreInc:
    case clang::UO_PreDec:
    case clang::UO_PostInc:
    case clang::UO_PostDec:
      handleCompoundLHS(UO->getSubExpr(), TopLevel, A, FD);
      return;
    default:
      collectExprAccess(UO->getSubExpr(), A, false, FD);
      return;
    }
  }
  if (auto *CO = llvm::dyn_cast<clang::ConditionalOperator>(E)) {
    collectExprAccess(CO->getCond(), A, false, FD);
    collectExprAccess(CO->getTrueExpr(), A, false, FD);
    collectExprAccess(CO->getFalseExpr(), A, false, FD);
    return;
  }
  if (auto *Call = llvm::dyn_cast<clang::CallExpr>(E)) {
    collectExprAccess(Call->getCallee(), A, false, FD);
    for (Expr *Arg : Call->arguments()) {
      collectExprAccess(Arg, A, false, FD);
    }
    return;
  }
  if (auto *CLE = llvm::dyn_cast<clang::CompoundLiteralExpr>(E)) {
    collectExprAccess(CLE->getInitializer(), A, false, FD);
    return;
  }
  // Generic fallback for other expression nodes (member access, subscript,
  // initializer lists, literals, etc.).
  for (Stmt *Child : E->children()) {
    if (auto *CE = llvm::dyn_cast_or_null<Expr>(Child)) {
      collectExprAccess(CE, A, false, FD);
    } else if (Child != nullptr) {
      VarAccess Tmp;
      // Statements cannot normally appear inside expressions in C; ignore
      // them here rather than recursing into code that might be duplicated.
      (void)Tmp;
    }
  }
}

void collectStmtAccess(Stmt *S, VarAccess &A, bool TopLevel,
                       const FunctionDecl *FD) {
  if (S == nullptr) {
    return;
  }
  if (auto *DS = llvm::dyn_cast<DeclStmt>(S)) {
    for (Decl *D : DS->decls()) {
      auto *VD = llvm::dyn_cast<VarDecl>(D);
      if (VD != nullptr) {
        collectTypeSizeExprAccess(VD->getType(), A, FD);
        if (VD->hasInit()) {
          collectExprAccess(VD->getInit(), A, false, FD);
          if (isTrackedLocalVar(VD, FD)) {
            addUnique(A.Writes, VD);
            addUnique(A.MustDefs, VD);
          }
        }
      } else if (auto *TD = llvm::dyn_cast<clang::TypedefDecl>(D)) {
        collectTypeSizeExprAccess(TD->getUnderlyingType(), A, FD);
      }
    }
    return;
  }
  if (auto *E = llvm::dyn_cast<Expr>(S)) {
    collectExprAccess(E, A, TopLevel, FD);
    return;
  }
  if (auto *Ret = llvm::dyn_cast<clang::ReturnStmt>(S)) {
    if (Ret->getRetValue() != nullptr) {
      collectExprAccess(Ret->getRetValue(), A, false, FD);
    }
    return;
  }
  if (auto *If = llvm::dyn_cast<clang::IfStmt>(S)) {
    if (If->hasInitStorage() && If->getInit() != nullptr) {
      collectStmtAccess(If->getInit(), A, false, FD);
    }
    if (If->getCond() != nullptr) {
      collectExprAccess(If->getCond(), A, false, FD);
    }
    collectStmtAccess(If->getThen(), A, false, FD);
    collectStmtAccess(If->getElse(), A, false, FD);
    return;
  }
  if (auto *Label = llvm::dyn_cast<clang::LabelStmt>(S)) {
    collectStmtAccess(Label->getSubStmt(), A, TopLevel, FD);
    return;
  }
  // Generic statement recursion handles loops, switch, case/default, compound
  // statements, labels, and any future simple statement.
  for (Stmt *Child : S->children()) {
    collectStmtAccess(Child, A, false, FD);
  }
}

void collectAllDeclRefs(Stmt *S, std::vector<DeclRefExpr *> &Out) {
  if (S == nullptr) {
    return;
  }
  if (auto *DR = llvm::dyn_cast<DeclRefExpr>(S)) {
    Out.push_back(DR);
    return;
  }
  if (auto *DS = llvm::dyn_cast<DeclStmt>(S)) {
    for (Decl *D : DS->decls()) {
      if (auto *VD = llvm::dyn_cast<VarDecl>(D)) {
        std::vector<Expr *> SizeExprs;
        collectTypeSizeExprs(VD->getType(), SizeExprs);
        for (Expr *Size : SizeExprs) {
          collectAllDeclRefs(Size, Out);
        }
        if (VD->hasInit()) {
          collectAllDeclRefs(VD->getInit(), Out);
        }
      } else if (auto *TD = llvm::dyn_cast<clang::TypedefDecl>(D)) {
        std::vector<Expr *> SizeExprs;
        collectTypeSizeExprs(TD->getUnderlyingType(), SizeExprs);
        for (Expr *Size : SizeExprs) {
          collectAllDeclRefs(Size, Out);
        }
      }
    }
    return;
  }
  for (Stmt *Child : S->children()) {
    collectAllDeclRefs(Child, Out);
  }
}

void collectLocalVarsStmt(Stmt *S, const FunctionDecl *FD,
                          std::vector<VarDecl *> &Order,
                          std::set<const VarDecl *> &Seen) {
  if (S == nullptr) {
    return;
  }
  if (auto *DS = llvm::dyn_cast<DeclStmt>(S)) {
    for (Decl *D : DS->decls()) {
      if (auto *VD = llvm::dyn_cast<VarDecl>(D)) {
        if (isTrackedLocalVar(VD, FD) && Seen.insert(VD).second) {
          Order.push_back(VD);
        }
      }
    }
    return;
  }
  for (Stmt *Child : S->children()) {
    collectLocalVarsStmt(Child, FD, Order, Seen);
  }
}

void collectTopLevelVars(const FunctionDecl *FD,
                         std::set<const VarDecl *> &Out) {
  Stmt *Body = FD->getBody();
  if (Body == nullptr) {
    return;
  }
  if (auto *CS = llvm::dyn_cast<CompoundStmt>(Body)) {
    for (Stmt *Child : CS->body()) {
      if (auto *DS = llvm::dyn_cast<DeclStmt>(Child)) {
        for (Decl *D : DS->decls()) {
          if (auto *VD = llvm::dyn_cast<VarDecl>(D)) {
            if (isTrackedLocalVar(VD, FD)) {
              Out.insert(VD);
            }
          }
        }
      }
    }
    return;
  }
  if (auto *DS = llvm::dyn_cast<DeclStmt>(Body)) {
    for (Decl *D : DS->decls()) {
      if (auto *VD = llvm::dyn_cast<VarDecl>(D)) {
        if (isTrackedLocalVar(VD, FD)) {
          Out.insert(VD);
        }
      }
    }
  }
}

void markAddressedLValue(Expr *E, std::set<const VarDecl *> &Out);

void collectAllDeclRefVars(Stmt *S, std::set<const VarDecl *> &Out) {
  std::vector<DeclRefExpr *> Refs;
  collectAllDeclRefs(S, Refs);
  for (DeclRefExpr *DR : Refs) {
    if (auto *VD = llvm::dyn_cast<VarDecl>(DR->getDecl())) {
      Out.insert(VD);
    }
  }
}

void markAddressedLValue(Expr *E, std::set<const VarDecl *> &Out) {
  if (E == nullptr) {
    return;
  }
  E = stripParens(E);
  if (auto *DR = llvm::dyn_cast<DeclRefExpr>(E)) {
    if (auto *VD = llvm::dyn_cast<VarDecl>(DR->getDecl())) {
      Out.insert(VD);
    }
    return;
  }
  if (auto *ME = llvm::dyn_cast<clang::MemberExpr>(E)) {
    if (!ME->isArrow()) {
      markAddressedLValue(ME->getBase(), Out);
    }
    return;
  }
  if (llvm::isa<clang::ArraySubscriptExpr>(E)) {
    // Array-to-pointer decay of the base is handled separately; taking the
    // address of an element does not take the address of a pointer variable.
    return;
  }
  if (auto *UO = llvm::dyn_cast<clang::UnaryOperator>(E)) {
    if (UO->getOpcode() == clang::UO_Deref) {
      return;
    }
    markAddressedLValue(UO->getSubExpr(), Out);
    return;
  }
  if (auto *Cast = llvm::dyn_cast<clang::CastExpr>(E)) {
    markAddressedLValue(Cast->getSubExpr(), Out);
    return;
  }
  // Conservative fallback: mark every variable referenced inside an
  // unusual lvalue expression.
  collectAllDeclRefVars(E, Out);
}

void collectAddressTakenStmt(Stmt *S, const FunctionDecl *FD,
                             std::set<const VarDecl *> &Out) {
  if (S == nullptr) {
    return;
  }
  if (auto *DS = llvm::dyn_cast<DeclStmt>(S)) {
    for (Decl *D : DS->decls()) {
      if (auto *VD = llvm::dyn_cast<VarDecl>(D)) {
        std::vector<Expr *> SizeExprs;
        collectTypeSizeExprs(VD->getType(), SizeExprs);
        for (Expr *Size : SizeExprs) {
          collectAllDeclRefVars(Size, Out);
        }
        if (VD->hasInit()) {
          collectAddressTakenStmt(VD->getInit(), FD, Out);
        }
      } else if (auto *TD = llvm::dyn_cast<clang::TypedefDecl>(D)) {
        std::vector<Expr *> SizeExprs;
        collectTypeSizeExprs(TD->getUnderlyingType(), SizeExprs);
        for (Expr *Size : SizeExprs) {
          collectAllDeclRefVars(Size, Out);
        }
      }
    }
    return;
  }
  if (auto *UO = llvm::dyn_cast<clang::UnaryOperator>(S);
      UO != nullptr && UO->getOpcode() == clang::UO_AddrOf) {
    markAddressedLValue(UO->getSubExpr(), Out);
  }
  if (auto *Cast = llvm::dyn_cast<ImplicitCastExpr>(S);
      Cast != nullptr && Cast->getCastKind() == clang::CK_ArrayToPointerDecay) {
    markAddressedLValue(Cast->getSubExpr(), Out);
  }
  for (Stmt *Child : S->children()) {
    collectAddressTakenStmt(Child, FD, Out);
  }
}

struct BodyInfo {
  FunctionDecl *FD = nullptr;
  std::vector<VarDecl *> AllLocalVars;
  std::set<const VarDecl *> AllLocalSet;
  std::set<const VarDecl *> TopLevelVars;
  std::set<const VarDecl *> AddressTaken;
};

BodyInfo collectBodyInfo(ASTContext &Ctx, FunctionDecl *FD) {
  (void)Ctx;
  BodyInfo Info;
  Info.FD = FD;
  if (FD == nullptr || FD->getBody() == nullptr) {
    return Info;
  }
  collectLocalVarsStmt(FD->getBody(), FD, Info.AllLocalVars,
                       Info.AllLocalSet);
  collectTopLevelVars(FD, Info.TopLevelVars);
  collectAddressTakenStmt(FD->getBody(), FD, Info.AddressTaken);
  return Info;
}

bool isSupportedExprClass(const Expr *E) {
  switch (E->getStmtClass()) {
  case Stmt::DeclRefExprClass:
  case Stmt::StringLiteralClass:
  case Stmt::CharacterLiteralClass:
  case Stmt::IntegerLiteralClass:
  case Stmt::FloatingLiteralClass:
  case Stmt::CXXBoolLiteralExprClass:
  case Stmt::ImplicitValueInitExprClass:
  case Stmt::PredefinedExprClass:
  case Stmt::UnaryExprOrTypeTraitExprClass:
  case Stmt::BinaryOperatorClass:
  case Stmt::CompoundAssignOperatorClass:
  case Stmt::UnaryOperatorClass:
  case Stmt::CallExprClass:
  case Stmt::MemberExprClass:
  case Stmt::ArraySubscriptExprClass:
  case Stmt::ParenExprClass:
  case Stmt::CStyleCastExprClass:
  case Stmt::ImplicitCastExprClass:
  case Stmt::ConditionalOperatorClass:
  case Stmt::CompoundLiteralExprClass:
  case Stmt::InitListExprClass:
  case Stmt::DesignatedInitExprClass:
  case Stmt::VAArgExprClass:
    return true;
  default:
    return false;
  }
}

bool isSupportedStmtClass(const Stmt *S) {
  switch (S->getStmtClass()) {
  case Stmt::CompoundStmtClass:
  case Stmt::DeclStmtClass:
  case Stmt::ReturnStmtClass:
  case Stmt::IfStmtClass:
  case Stmt::WhileStmtClass:
  case Stmt::DoStmtClass:
  case Stmt::ForStmtClass:
  case Stmt::SwitchStmtClass:
  case Stmt::CaseStmtClass:
  case Stmt::DefaultStmtClass:
  case Stmt::LabelStmtClass:
  case Stmt::GotoStmtClass:
  case Stmt::BreakStmtClass:
  case Stmt::ContinueStmtClass:
  case Stmt::NullStmtClass:
    return true;
  default:
    return false;
  }
}

bool typeHasSizeExprs(QualType Ty) {
  std::vector<Expr *> SizeExprs;
  collectTypeSizeExprs(Ty, SizeExprs);
  return !SizeExprs.empty();
}

bool hasUnsupportedAstNode(Stmt *S) {
  if (S == nullptr) {
    return false;
  }
  if (auto *DS = llvm::dyn_cast<DeclStmt>(S)) {
    for (Decl *D : DS->decls()) {
      if (auto *VD = llvm::dyn_cast<VarDecl>(D)) {
        if (hasUnsupportedAstNode(VD->getInit())) {
          return true;
        }
        std::vector<Expr *> SizeExprs;
        collectTypeSizeExprs(VD->getType(), SizeExprs);
        for (Expr *Size : SizeExprs) {
          if (hasUnsupportedAstNode(Size)) {
            return true;
          }
        }
      } else if (auto *TD = llvm::dyn_cast<clang::TypedefDecl>(D)) {
        std::vector<Expr *> SizeExprs;
        collectTypeSizeExprs(TD->getUnderlyingType(), SizeExprs);
        for (Expr *Size : SizeExprs) {
          if (hasUnsupportedAstNode(Size)) {
            return true;
          }
        }
      } else if (!llvm::isa<clang::EnumDecl>(D) &&
                 !llvm::isa<clang::RecordDecl>(D)) {
        // Unknown local declaration kind: its contents might contain
        // references that the rewriter does not traverse.
        return true;
      }
    }
    return false;
  }
  if (auto *E = llvm::dyn_cast<Expr>(S)) {
    if (!isSupportedExprClass(E)) {
      return true;
    }
    if (auto *UETT = llvm::dyn_cast<clang::UnaryExprOrTypeTraitExpr>(E)) {
      if (!UETT->isArgumentType()) {
        // DeclRefExpr inside sizeof(expr) is not rewritten today; bail out
        // conservatively instead of leaving stale variable names behind.
        return true;
      }
      if (typeHasSizeExprs(UETT->getArgumentType())) {
        return true;
      }
    }
    if (auto *Cast = llvm::dyn_cast<clang::CStyleCastExpr>(E)) {
      if (Cast->getTypeInfoAsWritten() != nullptr &&
          typeHasSizeExprs(Cast->getTypeInfoAsWritten()->getType())) {
        return true;
      }
    }
    if (auto *CLE = llvm::dyn_cast<clang::CompoundLiteralExpr>(E)) {
      if (CLE->getTypeSourceInfo() != nullptr &&
          typeHasSizeExprs(CLE->getTypeSourceInfo()->getType())) {
        return true;
      }
    }
  } else {
    if (!isSupportedStmtClass(S)) {
      return true;
    }
    if (auto *Switch = llvm::dyn_cast<clang::SwitchStmt>(S)) {
      if (Switch->getInit() != nullptr ||
          Switch->getConditionVariable() != nullptr) {
        return true;
      }
    }
  }
  for (Stmt *Child : S->children()) {
    if (hasUnsupportedAstNode(Child)) {
      return true;
    }
  }
  return false;
}

bool isCandidateVar(ASTContext &Ctx, const BodyInfo &Info, VarDecl *VD,
                    const LocalVarCoalescingOptions &Opts) {
  if (VD == nullptr || !isTrackedLocalVar(VD, Info.FD)) {
    return false;
  }
  if (llvm::isa<ParmVarDecl>(VD)) {
    return false;
  }
  if (!Info.TopLevelVars.count(VD)) {
    return false;
  }
  if (VD->hasInit() || VD->isStaticLocal()) {
    return false;
  }
  if (!isExactScalarType(Ctx, VD->getType())) {
    return false;
  }
  if (Info.AddressTaken.count(VD) != 0) {
    return false;
  }
  std::string Name = VD->getNameAsString();
  if (Opts.ProtectedVarNames.count(Name) != 0) {
    return false;
  }
  if (!Opts.AllowAllScalarTemps && !isGeneratedTempName(Name)) {
    return false;
  }
  return true;
}

bool isCopySourceEligible(const BodyInfo &Info, VarDecl *VD) {
  if (VD == nullptr || !isTrackedLocalVar(VD, Info.FD)) {
    return false;
  }
  if (Info.AddressTaken.count(VD) != 0) {
    return false;
  }
  if (VD->isStaticLocal()) {
    return false;
  }
  if (!isExactScalarType(VD->getASTContext(), VD->getType())) {
    return false;
  }
  // Only copy-propagate from local variables. Parameters are intentionally
  // left alone: the generated C often names a parameter-derived temporary as
  // a real local (and existing naming regressions assert that local survives);
  // adjacent copy inlining still handles the `t = arg; y = t;` shape.
  if (llvm::isa<ParmVarDecl>(VD)) {
    return false;
  }
  return Info.TopLevelVars.count(VD) != 0;
}

void collectDirectExprStmts(Stmt *S, std::vector<Expr *> &Out) {
  if (S == nullptr) {
    return;
  }
  if (auto *E = llvm::dyn_cast<Expr>(S)) {
    Out.push_back(E);
    return;
  }
  if (auto *DS = llvm::dyn_cast<DeclStmt>(S)) {
    (void)DS;
    return;
  }
  if (auto *CS = llvm::dyn_cast<CompoundStmt>(S)) {
    for (Stmt *Child : CS->body()) {
      collectDirectExprStmts(Child, Out);
    }
    return;
  }
  if (auto *If = llvm::dyn_cast<clang::IfStmt>(S)) {
    collectDirectExprStmts(If->getThen(), Out);
    collectDirectExprStmts(If->getElse(), Out);
    return;
  }
  if (auto *While = llvm::dyn_cast<clang::WhileStmt>(S)) {
    collectDirectExprStmts(While->getBody(), Out);
    return;
  }
  if (auto *Do = llvm::dyn_cast<clang::DoStmt>(S)) {
    collectDirectExprStmts(Do->getBody(), Out);
    return;
  }
  if (auto *For = llvm::dyn_cast<clang::ForStmt>(S)) {
    collectDirectExprStmts(For->getInit(), Out);
    collectDirectExprStmts(For->getInc(), Out);
    collectDirectExprStmts(For->getBody(), Out);
    return;
  }
  if (auto *Switch = llvm::dyn_cast<clang::SwitchStmt>(S)) {
    collectDirectExprStmts(Switch->getBody(), Out);
    return;
  }
  if (auto *Case = llvm::dyn_cast<clang::CaseStmt>(S)) {
    collectDirectExprStmts(Case->getSubStmt(), Out);
    return;
  }
  if (auto *Default = llvm::dyn_cast<clang::DefaultStmt>(S)) {
    collectDirectExprStmts(Default->getSubStmt(), Out);
    return;
  }
  if (auto *Label = llvm::dyn_cast<clang::LabelStmt>(S)) {
    collectDirectExprStmts(Label->getSubStmt(), Out);
  }
}

bool isSelfAssignment(Stmt *S) {
  auto *E = llvm::dyn_cast_or_null<Expr>(S);
  if (E == nullptr) {
    return false;
  }
  auto *BO = llvm::dyn_cast<BinaryOperator>(stripParens(E));
  if (BO == nullptr || BO->getOpcode() != clang::BO_Assign) {
    return false;
  }
  VarDecl *L = simpleLValueVar(BO->getLHS());
  VarDecl *R = simpleReadVar(BO->getRHS());
  if (L == nullptr || R == nullptr || L != R) {
    return false;
  }
  return !L->getType().isVolatileQualified();
}

bool isPureScalarExpr(Expr *E) {
  if (E == nullptr) {
    return true;
  }
  E = stripParens(E);
  if (llvm::isa<DeclRefExpr>(E) || llvm::isa<IntegerLiteral>(E) ||
      llvm::isa<clang::FloatingLiteral>(E) ||
      llvm::isa<clang::CharacterLiteral>(E) ||
      llvm::isa<clang::CXXBoolLiteralExpr>(E) ||
      llvm::isa<clang::ImplicitValueInitExpr>(E)) {
    if (auto *DR = llvm::dyn_cast<DeclRefExpr>(E)) {
      if (auto *VD = llvm::dyn_cast<VarDecl>(DR->getDecl())) {
        if (VD->getType().isVolatileQualified()) {
          return false;
        }
      }
    }
    return true;
  }
  if (auto *Cast = llvm::dyn_cast<clang::CastExpr>(E)) {
    return isPureScalarExpr(Cast->getSubExpr());
  }
  if (auto *UO = llvm::dyn_cast<clang::UnaryOperator>(E)) {
    switch (UO->getOpcode()) {
    case clang::UO_Plus:
    case clang::UO_Minus:
    case clang::UO_LNot:
    case clang::UO_Not:
      return isPureScalarExpr(UO->getSubExpr());
    default:
      return false;
    }
  }
  if (auto *BO = llvm::dyn_cast<BinaryOperator>(E)) {
    if (BO->isAssignmentOp() || BO->getOpcode() == clang::BO_Comma) {
      return false;
    }
    switch (BO->getOpcode()) {
    case clang::BO_Add:
    case clang::BO_Sub:
    case clang::BO_Mul:
    case clang::BO_And:
    case clang::BO_Or:
    case clang::BO_Xor:
    case clang::BO_EQ:
    case clang::BO_NE:
    case clang::BO_LT:
    case clang::BO_LE:
    case clang::BO_GT:
    case clang::BO_GE:
    case clang::BO_LAnd:
    case clang::BO_LOr:
      return isPureScalarExpr(BO->getLHS()) &&
             isPureScalarExpr(BO->getRHS());
    default:
      return false;
    }
  }
  if (auto *CO = llvm::dyn_cast<clang::ConditionalOperator>(E)) {
    return isPureScalarExpr(CO->getCond()) &&
           isPureScalarExpr(CO->getTrueExpr()) &&
           isPureScalarExpr(CO->getFalseExpr());
  }
  return false;
}

bool hasUnsafeInlineSideEffect(Stmt *S) {
  if (S == nullptr) {
    return false;
  }
  if (auto *BO = llvm::dyn_cast<BinaryOperator>(S)) {
    if (BO->isAssignmentOp()) {
      return true;
    }
  }
  if (auto *UO = llvm::dyn_cast<UnaryOperator>(S)) {
    switch (UO->getOpcode()) {
    case clang::UO_PreInc:
    case clang::UO_PreDec:
    case clang::UO_PostInc:
    case clang::UO_PostDec:
      return true;
    default:
      break;
    }
  }
  if (llvm::isa<clang::CallExpr>(S)) {
    return true;
  }
  if (auto *DS = llvm::dyn_cast<DeclStmt>(S)) {
    for (Decl *D : DS->decls()) {
      if (auto *VD = llvm::dyn_cast<VarDecl>(D)) {
        if (hasUnsafeInlineSideEffect(VD->getInit())) {
          return true;
        }
      }
    }
    return false;
  }
  for (Stmt *Child : S->children()) {
    if (hasUnsafeInlineSideEffect(Child)) {
      return true;
    }
  }
  return false;
}

struct DynamicBits {
  std::vector<uint64_t> W;

  DynamicBits() = default;
  explicit DynamicBits(std::size_t N)
      : W((N + 63) / 64, 0) {}

  void set(std::size_t I) { W[I >> 6] |= (uint64_t(1) << (I & 63)); }
  void reset(std::size_t I) { W[I >> 6] &= ~(uint64_t(1) << (I & 63)); }
  bool test(std::size_t I) const {
    return (W[I >> 6] & (uint64_t(1) << (I & 63))) != 0;
  }
  bool any() const {
    for (uint64_t X : W) {
      if (X != 0) {
        return true;
      }
    }
    return false;
  }
  std::size_t count() const {
    std::size_t N = 0;
    for (uint64_t X : W) {
      N += static_cast<std::size_t>(__builtin_popcountll(X));
    }
    return N;
  }
  bool operator==(const DynamicBits &Other) const { return W == Other.W; }
  bool operator!=(const DynamicBits &Other) const { return W != Other.W; }
  DynamicBits operator|(const DynamicBits &Other) const {
    DynamicBits R;
    R.W.resize(W.size());
    for (std::size_t I = 0; I < W.size(); ++I) {
      R.W[I] = W[I] | Other.W[I];
    }
    return R;
  }
  DynamicBits &operator|=(const DynamicBits &Other) {
    for (std::size_t I = 0; I < W.size(); ++I) {
      W[I] |= Other.W[I];
    }
    return *this;
  }
  DynamicBits andNot(const DynamicBits &Other) const {
    DynamicBits R;
    R.W.resize(W.size());
    for (std::size_t I = 0; I < W.size(); ++I) {
      R.W[I] = W[I] & ~Other.W[I];
    }
    return R;
  }
  template <typename Fn> void forEach(Fn F) const {
    for (std::size_t Wi = 0; Wi < W.size(); ++Wi) {
      uint64_t X = W[Wi];
      while (X != 0) {
        unsigned Bit = static_cast<unsigned>(__builtin_ctzll(X));
        F(Wi * 64 + Bit);
        X &= X - 1;
      }
    }
  }
};

struct LivenessEvent {
  Stmt *S = nullptr;
  bool IsTerminator = false;
  VarAccess Access;
};

struct LivenessBlock {
  unsigned Id = 0;
  std::vector<LivenessEvent> Events;
  std::vector<unsigned> Succs;
};

struct FunctionCFG {
  std::unique_ptr<clang::CFG> Cfg;
  std::vector<LivenessBlock> Blocks;
  std::vector<std::vector<unsigned>> Preds;
  unsigned Entry = 0;
  std::map<Stmt *, std::vector<std::pair<unsigned, unsigned>>> StmtPositions;
};

FunctionCFG buildFunctionCFG(ASTContext &Ctx, FunctionDecl *FD) {
  FunctionCFG Out;
  if (FD == nullptr || FD->getBody() == nullptr) {
    return Out;
  }
  clang::CFG::BuildOptions BO;
  BO.AddScopes = false;
  BO.AddImplicitDtors = false;
  BO.AddTemporaryDtors = false;
  BO.AddInitializers = false;
  BO.AddLifetime = false;
  BO.AddLoopExit = false;
  BO.AddEHEdges = false;
  BO.PruneTriviallyFalseEdges = false;
  Out.Cfg = clang::CFG::buildCFG(FD, FD->getBody(), &Ctx, BO);
  if (!Out.Cfg) {
    return Out;
  }
  std::map<const CFGBlock *, unsigned> BlockIds;
  for (auto It = Out.Cfg->begin(); It != Out.Cfg->end(); ++It) {
    const CFGBlock *B = *It;
    BlockIds[B] = static_cast<unsigned>(Out.Blocks.size());
    LivenessBlock LB;
    LB.Id = BlockIds[B];
    Out.Blocks.push_back(std::move(LB));
  }
  auto EntryIt = BlockIds.find(&Out.Cfg->getEntry());
  if (EntryIt != BlockIds.end()) {
    Out.Entry = EntryIt->second;
  }
  std::vector<Expr *> DirectExprs;
  collectDirectExprStmts(FD->getBody(), DirectExprs);
  std::set<Stmt *> DirectExprSet(DirectExprs.begin(), DirectExprs.end());

  for (auto It = Out.Cfg->begin(); It != Out.Cfg->end(); ++It) {
    const CFGBlock *B = *It;
    unsigned BIdx = BlockIds[B];
    LivenessBlock &LB = Out.Blocks[BIdx];
    for (auto ElemIt = B->begin(); ElemIt != B->end(); ++ElemIt) {
      CFGElement Elem = *ElemIt;
      auto CS = Elem.getAs<CFGStmt>();
      if (!CS) {
        continue;
      }
      Stmt *S = const_cast<Stmt *>(CS->getStmt());
      if (S == nullptr || llvm::isa<clang::LabelStmt>(S) ||
          llvm::isa<clang::CaseStmt>(S) ||
          llvm::isa<clang::DefaultStmt>(S)) {
        continue;
      }
      LivenessEvent Ev;
      Ev.S = S;
      Ev.IsTerminator = false;
      collectStmtAccess(S, Ev.Access,
                        DirectExprSet.count(S) != 0, FD);
      if (!Ev.Access.Reads.empty() || !Ev.Access.Writes.empty() ||
          !Ev.Access.ReadRefs.empty() || !Ev.Access.WriteRefs.empty()) {
        Out.StmtPositions[S].push_back(
            {BIdx, static_cast<unsigned>(LB.Events.size())});
        LB.Events.push_back(std::move(Ev));
      }
    }
    if (const Stmt *Term = B->getTerminatorStmt()) {
      Stmt *TermS = const_cast<Stmt *>(Term);
      LivenessEvent Ev;
      Ev.S = TermS;
      Ev.IsTerminator = true;
      if (auto *Sw = llvm::dyn_cast<clang::SwitchStmt>(TermS)) {
        if (Sw->getCond() != nullptr) {
          collectExprAccess(Sw->getCond(), Ev.Access, false, FD);
        }
      } else if (auto *If = llvm::dyn_cast<clang::IfStmt>(TermS)) {
        if (If->getCond() != nullptr) {
          collectExprAccess(If->getCond(), Ev.Access, false, FD);
        }
      } else if (auto *While = llvm::dyn_cast<clang::WhileStmt>(TermS)) {
        if (While->getCond() != nullptr) {
          collectExprAccess(While->getCond(), Ev.Access, false, FD);
        }
      } else if (auto *Do = llvm::dyn_cast<clang::DoStmt>(TermS)) {
        if (Do->getCond() != nullptr) {
          collectExprAccess(Do->getCond(), Ev.Access, false, FD);
        }
      } else if (auto *For = llvm::dyn_cast<clang::ForStmt>(TermS)) {
        if (For->getCond() != nullptr) {
          collectExprAccess(For->getCond(), Ev.Access, false, FD);
        }
      } else {
        collectStmtAccess(TermS, Ev.Access, false, FD);
      }
      if (!Ev.Access.Reads.empty() || !Ev.Access.Writes.empty() ||
          !Ev.Access.ReadRefs.empty() || !Ev.Access.WriteRefs.empty()) {
        Out.StmtPositions[TermS].push_back(
            {BIdx, static_cast<unsigned>(LB.Events.size())});
        LB.Events.push_back(std::move(Ev));
      }
    }
    for (auto SuccIt = B->succ_begin(); SuccIt != B->succ_end(); ++SuccIt) {
      const clang::CFGBlock *Reachable = SuccIt->getReachableBlock();
      const clang::CFGBlock *Unreachable = SuccIt->getPossiblyUnreachableBlock();
      auto AddSucc = [&](const CFGBlock *SB) {
        if (SB == nullptr) {
          return;
        }
        auto SIt = BlockIds.find(SB);
        if (SIt == BlockIds.end()) {
          return;
        }
        unsigned Idx = SIt->second;
        if (std::find(LB.Succs.begin(), LB.Succs.end(), Idx) ==
            LB.Succs.end()) {
          LB.Succs.push_back(Idx);
        }
      };
      AddSucc(Reachable);
      AddSucc(Unreachable);
    }
  }

  Out.Preds.assign(Out.Blocks.size(), {});
  for (unsigned B = 0; B < Out.Blocks.size(); ++B) {
    for (unsigned S : Out.Blocks[B].Succs) {
      if (std::find(Out.Preds[S].begin(), Out.Preds[S].end(), B) ==
          Out.Preds[S].end()) {
        Out.Preds[S].push_back(B);
      }
    }
  }
  return Out;
}

struct LivenessResult {
  std::vector<VarDecl *> Candidates;
  std::map<const VarDecl *, int> CandidateIndex;
  std::vector<DynamicBits> Interference;
  DynamicBits EntryLiveIn;
};

LivenessResult computeLivenessAndInterference(
    ASTContext &Ctx, const BodyInfo &Info, const FunctionCFG &CFG,
    const LocalVarCoalescingOptions &Opts) {
  LivenessResult Res;
  for (VarDecl *VD : Info.AllLocalVars) {
    if (isCandidateVar(Ctx, Info, VD, Opts)) {
      Res.CandidateIndex[VD] = static_cast<int>(Res.Candidates.size());
      Res.Candidates.push_back(VD);
    }
  }
  const std::size_t N = Res.Candidates.size();
  const std::size_t B = CFG.Blocks.size();
  Res.Interference.assign(N, DynamicBits(N));
  Res.EntryLiveIn = DynamicBits(N);
  if (N == 0 || B == 0) {
    return Res;
  }
  auto CandidateOf = [&](const VarDecl *VD) -> int {
    auto It = Res.CandidateIndex.find(VD);
    return It == Res.CandidateIndex.end() ? -1 : It->second;
  };

  std::vector<DynamicBits> Gen(B, DynamicBits(N));
  std::vector<DynamicBits> Def(B, DynamicBits(N));
  for (std::size_t Bi = 0; Bi < B; ++Bi) {
    DynamicBits Killed(N);
    for (const LivenessEvent &Ev : CFG.Blocks[Bi].Events) {
      for (const VarDecl *V : Ev.Access.Reads) {
        int I = CandidateOf(V);
        if (I >= 0 && !Killed.test(static_cast<std::size_t>(I))) {
          Gen[Bi].set(static_cast<std::size_t>(I));
        }
      }
      for (const VarDecl *V : Ev.Access.MustDefs) {
        int I = CandidateOf(V);
        if (I >= 0) {
          Def[Bi].set(static_cast<std::size_t>(I));
          Killed.set(static_cast<std::size_t>(I));
        }
      }
    }
  }

  std::vector<DynamicBits> LiveIn(B, DynamicBits(N));
  std::vector<DynamicBits> LiveOut(B, DynamicBits(N));
  bool Changed = true;
  while (Changed) {
    Changed = false;
    for (std::size_t Bi = 0; Bi < B; ++Bi) {
      DynamicBits OutBits(N);
      for (unsigned Succ : CFG.Blocks[Bi].Succs) {
        OutBits |= LiveIn[Succ];
      }
      DynamicBits InBits = OutBits.andNot(Def[Bi]);
      InBits |= Gen[Bi];
      if (OutBits != LiveOut[Bi] || InBits != LiveIn[Bi]) {
        LiveOut[Bi] = std::move(OutBits);
        LiveIn[Bi] = std::move(InBits);
        Changed = true;
      }
    }
  }
  if (CFG.Entry < B) {
    Res.EntryLiveIn = LiveIn[CFG.Entry];
  }

  auto AddClique = [&](const DynamicBits &Set) {
    Set.forEach([&](std::size_t I) {
      Res.Interference[I] |= Set;
    });
    Set.forEach([&](std::size_t I) {
      Res.Interference[I].reset(I);
    });
  };

  for (std::size_t Bi = 0; Bi < B; ++Bi) {
    AddClique(LiveIn[Bi]);
    AddClique(LiveOut[Bi]);
    DynamicBits Live = LiveOut[Bi];
    const auto &Events = CFG.Blocks[Bi].Events;
    for (std::size_t EIdx = Events.size(); EIdx > 0; --EIdx) {
      const LivenessEvent &Ev = Events[EIdx - 1];
      DynamicBits After = Live;
      DynamicBits Before = After;
      for (const VarDecl *V : Ev.Access.MustDefs) {
        int I = CandidateOf(V);
        if (I >= 0) {
          Before.reset(static_cast<std::size_t>(I));
        }
      }
      for (const VarDecl *V : Ev.Access.Reads) {
        int I = CandidateOf(V);
        if (I >= 0) {
          Before.set(static_cast<std::size_t>(I));
        }
      }
      AddClique(Before);
      AddClique(After);
      DynamicBits Writes(N);
      for (const VarDecl *V : Ev.Access.Writes) {
        int I = CandidateOf(V);
        if (I >= 0) {
          Writes.set(static_cast<std::size_t>(I));
        }
      }
      // A write of v while w is live (before or after the event) competes
      // for storage even if v's new value is itself dead: sharing storage
      // would clobber w. Include may-defs as well as must-defs.
      DynamicBits Touch = Before | After;
      Touch |= Writes;
      Writes.forEach([&](std::size_t WI) {
        Res.Interference[WI] |= Touch;
        Res.Interference[WI].reset(WI);
        Touch.forEach([&](std::size_t TI) {
          if (TI != WI) {
            Res.Interference[TI].set(WI);
          }
        });
      });
      Live = Before;
    }
  }
  return Res;
}

// --------------------------------------------------------------------------
// AST rewriting
// --------------------------------------------------------------------------

class LocalVarExprRewriter
    : public StmtTransform<LocalVarExprRewriter> {
public:
  LocalVarExprRewriter(
      ASTContext &Ctx,
      const std::map<DeclRefExpr *, VarDecl *> &RefRepl,
      const std::map<VarDecl *, VarDecl *> &DeclRepl)
      : StmtTransform<LocalVarExprRewriter>(Ctx), RefRepl(RefRepl),
        DeclRepl(DeclRepl) {}

  clang::ExprResult TransformDeclRefExpr(DeclRefExpr *E) {
    if (E == nullptr) {
      return E;
    }
    VarDecl *NewDecl = nullptr;
    auto RefIt = RefRepl.find(E);
    if (RefIt != RefRepl.end()) {
      NewDecl = RefIt->second;
    } else if (auto *Old = llvm::dyn_cast<VarDecl>(E->getDecl())) {
      auto DeclIt = DeclRepl.find(Old);
      if (DeclIt != DeclRepl.end()) {
        NewDecl = DeclIt->second;
      }
    }
    if (NewDecl == nullptr || NewDecl == E->getDecl()) {
      return E;
    }
    return DeclRefExpr::Create(
        Context, E->getQualifierLoc(), E->getTemplateKeywordLoc(), NewDecl,
        E->refersToEnclosingVariableOrCapture(), E->getLocation(),
        NewDecl->getType().getNonReferenceType(), E->getValueKind());
  }

  clang::ExprResult TransformStringLiteral(clang::StringLiteral *E) {
    return E;
  }
  clang::ExprResult TransformCharacterLiteral(clang::CharacterLiteral *E) {
    return E;
  }
  clang::ExprResult TransformUnaryExprOrTypeTraitExpr(
      clang::UnaryExprOrTypeTraitExpr *E) {
    return E;
  }
  clang::ExprResult TransformDesignatedInitExpr(
      clang::DesignatedInitExpr *E) {
    if (E == nullptr) {
      return E;
    }
    const unsigned NumSubExprs = E->getNumSubExprs();
    std::vector<clang::Expr *> NewSubExprs;
    NewSubExprs.reserve(NumSubExprs);
    bool Changed = false;
    for (unsigned I = 0; I < NumSubExprs; ++I) {
      clang::Expr *Old = E->getSubExpr(I);
      clang::ExprResult R = TransformExpr(Old);
      if (R.isInvalid()) {
        return clang::ExprError();
      }
      if (R.get() != Old) {
        Changed = true;
      }
      NewSubExprs.push_back(R.get());
    }
    if (!Changed) {
      return E;
    }
    std::vector<clang::DesignatedInitExpr::Designator> Designators(
        E->designators().begin(), E->designators().end());
    std::vector<clang::Expr *> IndexExprs;
    for (unsigned I = 1; I < NumSubExprs; ++I) {
      IndexExprs.push_back(NewSubExprs[I]);
    }
    clang::Expr *Init = NewSubExprs.empty() ? E->getInit() : NewSubExprs[0];
    return clang::DesignatedInitExpr::Create(
        Context, Designators, IndexExprs, E->getEqualOrColonLoc(),
        E->usesGNUSyntax(), Init);
  }
  clang::ExprResult TransformPredefinedExpr(clang::PredefinedExpr *E) {
    return E;
  }
  clang::ExprResult TransformCompoundAssignOperator(
      clang::CompoundAssignOperator *E) {
    clang::ExprResult LHS = TransformExpr(E->getLHS());
    if (LHS.isInvalid()) {
      return clang::ExprError();
    }
    clang::ExprResult RHS = TransformExpr(E->getRHS());
    if (RHS.isInvalid()) {
      return clang::ExprError();
    }
    if (LHS.get() == E->getLHS() && RHS.get() == E->getRHS()) {
      return E;
    }
    return clang::CompoundAssignOperator::Create(
        Context, LHS.get(), RHS.get(), E->getOpcode(), E->getType(),
        E->getValueKind(), E->getObjectKind(), E->getOperatorLoc(),
        E->getFPFeatures(), E->getComputationLHSType(),
        E->getComputationResultType());
  }

private:
  const std::map<DeclRefExpr *, VarDecl *> &RefRepl;
  const std::map<VarDecl *, VarDecl *> &DeclRepl;
};

struct RewriteConfig {
  std::map<DeclRefExpr *, VarDecl *> RefRepl;
  std::map<VarDecl *, VarDecl *> DeclRepl;
  std::set<Stmt *> DropStmts;
  std::map<Stmt *, Stmt *> StmtRepl;
  std::set<VarDecl *> RemoveDecls;
  std::set<VarDecl *> WriteOnlyDeadVars;
  bool DropSelfAssign = true;

  bool empty() const {
    return RefRepl.empty() && DeclRepl.empty() && DropStmts.empty() &&
           StmtRepl.empty() && RemoveDecls.empty() &&
           WriteOnlyDeadVars.empty() && !DropSelfAssign;
  }
};

class LocalVarBodyRewriter {
public:
  LocalVarBodyRewriter(ASTContext &Ctx, RewriteConfig &Cfg)
      : Ctx(Ctx), Cfg(Cfg) {}

  bool DidChange = false;

  Stmt *rewriteBody(Stmt *Body) {
    if (Body == nullptr) {
      return nullptr;
    }
    if (auto *CS = llvm::dyn_cast<CompoundStmt>(Body)) {
      std::vector<Stmt *> OldBody(CS->body_begin(), CS->body_end());
      std::vector<Stmt *> NewBody;
      rewriteStmtList(OldBody, NewBody);
      if (!DidChange) {
        return CS;
      }
      return CompoundStmt::Create(Ctx, NewBody, clang::FPOptionsOverride(),
                                  clang::SourceLocation(),
                                  clang::SourceLocation());
    }
    Stmt *New = rewriteStmt(Body, true);
    return DidChange ? New : Body;
  }

private:
  ASTContext &Ctx;
  RewriteConfig &Cfg;

  Expr *rewriteExpr(Expr *E) {
    if (E == nullptr) {
      return nullptr;
    }
    LocalVarExprRewriter R(Ctx, Cfg.RefRepl, Cfg.DeclRepl);
    clang::ExprResult Res = R.TransformExpr(E);
    if (Res.isInvalid() || Res.get() == nullptr) {
      return E;
    }
    if (Res.get() != E) {
      DidChange = true;
    }
    return Res.get();
  }

  std::vector<Stmt *> rewriteDeclStmt(DeclStmt *DS) {
    std::vector<Decl *> Kept;
    bool RemovedAny = false;
    for (Decl *D : DS->decls()) {
      auto *VD = llvm::dyn_cast<VarDecl>(D);
      if (VD != nullptr && Cfg.RemoveDecls.count(VD) != 0 && !VD->hasInit()) {
        RemovedAny = true;
        DidChange = true;
        continue;
      }
      if (VD != nullptr && VD->hasInit()) {
        Expr *OldInit = VD->getInit();
        Expr *NewInit = rewriteExpr(OldInit);
        if (NewInit != OldInit) {
          VD->setInit(NewInit);
          DidChange = true;
        }
      }
      Kept.push_back(D);
    }
    if (!RemovedAny && Kept.size() == 1) {
      return {DS};
    }
    std::vector<Stmt *> Out;
    for (Decl *D : Kept) {
      auto *NewDS = new (Ctx)
          DeclStmt(clang::DeclGroupRef(D), clang::SourceLocation(),
                   clang::SourceLocation());
      Out.push_back(NewDS);
    }
    return Out;
  }

  bool processExprStatement(Expr *E, Stmt *&Out) {
    Expr *NE = rewriteExpr(E);
    if (Cfg.DropSelfAssign && isSelfAssignment(NE)) {
      DidChange = true;
      Out = nullptr;
      return true;
    }
    if (!Cfg.WriteOnlyDeadVars.empty()) {
      Expr *Core = stripParens(NE);
      if (auto *BO = llvm::dyn_cast<BinaryOperator>(Core);
          BO != nullptr && BO->getOpcode() == clang::BO_Assign) {
        VarDecl *LHSVar = simpleLValueVar(BO->getLHS());
        if (LHSVar != nullptr && Cfg.WriteOnlyDeadVars.count(LHSVar) != 0 &&
            simpleReadVar(BO->getRHS()) != LHSVar) {
          Expr *RHS = BO->getRHS();
          DidChange = true;
          if (isPureScalarExpr(RHS)) {
            Out = nullptr;
            return true;
          }
          Out = RHS;
          return true;
        }
      }
    }
    Out = NE;
    return true;
  }

  void rewriteStmtList(const std::vector<Stmt *> &In,
                       std::vector<Stmt *> &Out) {
    for (Stmt *S : In) {
      if (S == nullptr) {
        continue;
      }
      if (auto It = Cfg.StmtRepl.find(S); It != Cfg.StmtRepl.end()) {
        if (It->second != nullptr) {
          Out.push_back(It->second);
        }
        DidChange = true;
        continue;
      }
      if (Cfg.DropStmts.count(S) != 0) {
        DidChange = true;
        continue;
      }
      if (auto *DS = llvm::dyn_cast<DeclStmt>(S)) {
        std::vector<Stmt *> Parts = rewriteDeclStmt(DS);
        Out.insert(Out.end(), Parts.begin(), Parts.end());
        continue;
      }
      if (auto *CS = llvm::dyn_cast<CompoundStmt>(S)) {
        std::vector<Stmt *> OldBody(CS->body_begin(), CS->body_end());
        std::vector<Stmt *> Body;
        rewriteStmtList(OldBody, Body);
        if (Body.size() == CS->size()) {
          bool Same = true;
          std::size_t I = 0;
          for (Stmt *Child : OldBody) {
            if (I >= Body.size() || Body[I] != Child) {
              Same = false;
              break;
            }
            ++I;
          }
          if (Same) {
            Out.push_back(CS);
            continue;
          }
        }
        DidChange = true;
        Out.push_back(CompoundStmt::Create(
            Ctx, Body, clang::FPOptionsOverride(), clang::SourceLocation(),
            clang::SourceLocation()));
        continue;
      }
      if (auto *E = llvm::dyn_cast<Expr>(S)) {
        Stmt *NS = nullptr;
        if (processExprStatement(E, NS) && NS != nullptr) {
          Out.push_back(NS);
        }
        continue;
      }
      Stmt *NS = rewriteStmt(S, false);
      if (NS != nullptr) {
        Out.push_back(NS);
      }
    }
  }

  Stmt *makeNullStmt() {
    return new (Ctx) clang::NullStmt(clang::SourceLocation());
  }

  Stmt *rewriteStmt(Stmt *S, bool AllowDrop) {
    if (S == nullptr) {
      return nullptr;
    }
    if (auto It = Cfg.StmtRepl.find(S); It != Cfg.StmtRepl.end()) {
      DidChange = true;
      return It->second;
    }
    if (Cfg.DropStmts.count(S) != 0) {
      DidChange = true;
      return AllowDrop ? nullptr : makeNullStmt();
    }
    if (auto *DS = llvm::dyn_cast<DeclStmt>(S)) {
      std::vector<Stmt *> Parts = rewriteDeclStmt(DS);
      if (Parts.empty()) {
        return AllowDrop ? nullptr : makeNullStmt();
      }
      if (Parts.size() == 1) {
        return Parts[0];
      }
      return CompoundStmt::Create(Ctx, Parts, clang::FPOptionsOverride(),
                                  clang::SourceLocation(),
                                  clang::SourceLocation());
    }
    if (auto *CS = llvm::dyn_cast<CompoundStmt>(S)) {
      std::vector<Stmt *> OldBody(CS->body_begin(), CS->body_end());
      std::vector<Stmt *> Body;
      rewriteStmtList(OldBody, Body);
      if (Body.size() == CS->size()) {
        bool Same = true;
        std::size_t I = 0;
        for (Stmt *Child : OldBody) {
          if (I >= Body.size() || Body[I] != Child) {
            Same = false;
            break;
          }
          ++I;
        }
        if (Same) {
          return CS;
        }
      }
      DidChange = true;
      return CompoundStmt::Create(Ctx, Body, clang::FPOptionsOverride(),
                                  clang::SourceLocation(),
                                  clang::SourceLocation());
    }
    if (auto *E = llvm::dyn_cast<Expr>(S)) {
      Stmt *NS = nullptr;
      processExprStatement(E, NS);
      if (NS == nullptr) {
        return AllowDrop ? nullptr : makeNullStmt();
      }
      return NS;
    }
    if (auto *Ret = llvm::dyn_cast<clang::ReturnStmt>(S)) {
      Expr *OldVal = Ret->getRetValue();
      Expr *NewVal = rewriteExpr(OldVal);
      if (NewVal == OldVal) {
        return Ret;
      }
      DidChange = true;
      return clang::ReturnStmt::Create(Ctx, Ret->getReturnLoc(), NewVal,
                                       Ret->getNRVOCandidate());
    }
    if (auto *If = llvm::dyn_cast<clang::IfStmt>(S)) {
      if (If->hasInitStorage() && If->getInit() != nullptr) {
        Stmt *OldInit = If->getInit();
        Stmt *NewInit = rewriteStmt(OldInit, true);
        if (NewInit != OldInit) {
          If->setInit(NewInit);
          DidChange = true;
        }
      }
      if (If->getCond() != nullptr) {
        Expr *OldCond = If->getCond();
        Expr *NewCond = rewriteExpr(OldCond);
        if (NewCond != OldCond) {
          If->setCond(NewCond);
          DidChange = true;
        }
      }
      if (If->getThen() != nullptr) {
        Stmt *OldThen = If->getThen();
        Stmt *NewThen = rewriteStmt(OldThen, false);
        if (NewThen == nullptr) {
          NewThen = makeNullStmt();
        }
        if (NewThen != OldThen) {
          If->setThen(NewThen);
          DidChange = true;
        }
      }
      if (If->getElse() != nullptr) {
        Stmt *OldElse = If->getElse();
        Stmt *NewElse = rewriteStmt(OldElse, false);
        if (NewElse == nullptr) {
          NewElse = makeNullStmt();
        }
        if (NewElse != OldElse) {
          If->setElse(NewElse);
          DidChange = true;
        }
      }
      return If;
    }
    if (auto *While = llvm::dyn_cast<clang::WhileStmt>(S)) {
      if (While->getCond() != nullptr) {
        Expr *OldCond = While->getCond();
        Expr *NewCond = rewriteExpr(OldCond);
        if (NewCond != OldCond) {
          While->setCond(NewCond);
          DidChange = true;
        }
      }
      Stmt *OldBody = While->getBody();
      Stmt *NewBody = rewriteStmt(OldBody, false);
      if (NewBody == nullptr) {
        NewBody = makeNullStmt();
      }
      if (NewBody != OldBody) {
        While->setBody(NewBody);
        DidChange = true;
      }
      return While;
    }
    if (auto *Do = llvm::dyn_cast<clang::DoStmt>(S)) {
      Stmt *OldBody = Do->getBody();
      Stmt *NewBody = rewriteStmt(OldBody, false);
      if (NewBody == nullptr) {
        NewBody = makeNullStmt();
      }
      if (NewBody != OldBody) {
        Do->setBody(NewBody);
        DidChange = true;
      }
      Expr *OldCond = Do->getCond();
      Expr *NewCond = rewriteExpr(OldCond);
      if (NewCond != OldCond) {
        Do->setCond(NewCond);
        DidChange = true;
      }
      return Do;
    }
    if (auto *For = llvm::dyn_cast<clang::ForStmt>(S)) {
      if (For->getInit() != nullptr) {
        Stmt *OldInit = For->getInit();
        Stmt *NewInit = nullptr;
        if (auto *DS = llvm::dyn_cast<DeclStmt>(OldInit)) {
          // Keep the declaration structure of a for-init statement. Candidate
          // declarations are restricted to function top-level scope, so no
          // declaration in a for-init can be removed here; only rewrite init
          // expressions.
          for (Decl *D : DS->decls()) {
            if (auto *VD = llvm::dyn_cast<VarDecl>(D)) {
              if (VD->hasInit()) {
                Expr *OldI = VD->getInit();
                Expr *NewI = rewriteExpr(OldI);
                if (NewI != OldI) {
                  VD->setInit(NewI);
                  DidChange = true;
                }
              }
            }
          }
          NewInit = DS;
        } else {
          NewInit = rewriteStmt(OldInit, true);
        }
        if (NewInit != OldInit) {
          For->setInit(NewInit);
          DidChange = true;
        }
      }
      if (For->getCond() != nullptr) {
        Expr *OldCond = For->getCond();
        Expr *NewCond = rewriteExpr(OldCond);
        if (NewCond != OldCond) {
          For->setCond(NewCond);
          DidChange = true;
        }
      }
      if (For->getInc() != nullptr) {
        Expr *OldInc = For->getInc();
        Expr *NewInc = rewriteExpr(OldInc);
        if (NewInc != OldInc) {
          For->setInc(NewInc);
          DidChange = true;
        }
      }
      Stmt *OldBody = For->getBody();
      Stmt *NewBody = rewriteStmt(OldBody, false);
      if (NewBody == nullptr) {
        NewBody = makeNullStmt();
      }
      if (NewBody != OldBody) {
        For->setBody(NewBody);
        DidChange = true;
      }
      return For;
    }
    if (auto *Switch = llvm::dyn_cast<clang::SwitchStmt>(S)) {
      if (Switch->getCond() != nullptr) {
        Expr *OldCond = Switch->getCond();
        Expr *NewCond = rewriteExpr(OldCond);
        if (NewCond != OldCond) {
          Switch->setCond(NewCond);
          DidChange = true;
        }
      }
      Stmt *OldBody = Switch->getBody();
      Stmt *NewBody = rewriteStmt(OldBody, false);
      if (NewBody == nullptr) {
        NewBody = makeNullStmt();
      }
      if (NewBody != OldBody) {
        Switch->setBody(NewBody);
        DidChange = true;
      }
      return Switch;
    }
    if (auto *Case = llvm::dyn_cast<clang::CaseStmt>(S)) {
      Stmt *OldSub = Case->getSubStmt();
      Stmt *NewSub = rewriteStmt(OldSub, false);
      if (NewSub == nullptr) {
        NewSub = makeNullStmt();
      }
      if (NewSub != OldSub) {
        Case->setSubStmt(NewSub);
        DidChange = true;
      }
      return Case;
    }
    if (auto *Default = llvm::dyn_cast<clang::DefaultStmt>(S)) {
      Stmt *OldSub = Default->getSubStmt();
      Stmt *NewSub = rewriteStmt(OldSub, false);
      if (NewSub == nullptr) {
        NewSub = makeNullStmt();
      }
      if (NewSub != OldSub) {
        Default->setSubStmt(NewSub);
        DidChange = true;
      }
      return Default;
    }
    if (auto *Label = llvm::dyn_cast<clang::LabelStmt>(S)) {
      Stmt *OldSub = Label->getSubStmt();
      Stmt *NewSub = rewriteStmt(OldSub, false);
      if (NewSub == nullptr) {
        NewSub = makeNullStmt();
      }
      if (NewSub != OldSub) {
        Label->setSubStmt(NewSub);
        DidChange = true;
      }
      return Label;
    }
    return S;
  }
};

bool applyRewrite(ASTContext &Ctx, FunctionDecl *FD, RewriteConfig &Cfg) {
  if (FD == nullptr || FD->getBody() == nullptr || Cfg.empty()) {
    return false;
  }
  LocalVarBodyRewriter Rewriter(Ctx, Cfg);
  Stmt *OldBody = FD->getBody();
  Stmt *NewBody = Rewriter.rewriteBody(OldBody);
  if (NewBody != nullptr && NewBody != OldBody) {
    FD->setBody(NewBody);
  }
  return Rewriter.DidChange;
}

struct GenericAccessIndex {
  VarAccess All;
  std::vector<DeclRefExpr *> AllRefs;
  std::map<const VarDecl *, std::vector<DeclRefExpr *>> RefsByVar;
  std::map<const DeclRefExpr *, bool> IsReadRef;
  std::map<const DeclRefExpr *, bool> IsWriteRef;
};

GenericAccessIndex collectGenericAccess(ASTContext &Ctx, FunctionDecl *FD) {
  (void)Ctx;
  GenericAccessIndex Index;
  if (FD == nullptr || FD->getBody() == nullptr) {
    return Index;
  }
  collectStmtAccess(FD->getBody(), Index.All, false, FD);
  for (DeclRefExpr *DR : Index.All.ReadRefs) {
    Index.IsReadRef[DR] = true;
  }
  for (DeclRefExpr *DR : Index.All.WriteRefs) {
    Index.IsWriteRef[DR] = true;
  }
  collectAllDeclRefs(FD->getBody(), Index.AllRefs);
  for (DeclRefExpr *DR : Index.AllRefs) {
    if (auto *VD = llvm::dyn_cast<VarDecl>(DR->getDecl())) {
      Index.RefsByVar[VD].push_back(DR);
    }
  }
  return Index;
}

bool analyzeCopyValidity(
    const FunctionCFG &CFG, unsigned CopyBlock, unsigned CopyEvent,
    const VarDecl *Target, const VarDecl *Source,
    std::vector<std::vector<char>> &ValidIn) {
  const std::size_t B = CFG.Blocks.size();
  ValidIn.assign(B, {});
  for (std::size_t Bi = 0; Bi < B; ++Bi) {
    ValidIn[Bi].assign(CFG.Blocks[Bi].Events.size(), 0);
  }
  auto EventWrites = [](const LivenessEvent &Ev, const VarDecl *V) {
    return containsPtr(Ev.Access.Writes, V);
  };
  auto TransferBlock = [&](unsigned Bi, bool In) {
    bool V = In;
    const auto &Events = CFG.Blocks[Bi].Events;
    for (std::size_t Ei = 0; Ei < Events.size(); ++Ei) {
      const LivenessEvent &Ev = Events[Ei];
      if (Bi == CopyBlock && Ei == CopyEvent) {
        V = true;
      } else if (EventWrites(Ev, Target) || EventWrites(Ev, Source)) {
        V = false;
      }
    }
    return V;
  };
  std::vector<char> BlockIn(B, 0);
  std::vector<char> BlockOut(B, 0);
  bool Changed = true;
  unsigned Iterations = 0;
  while (Changed) {
    Changed = false;
    if (++Iterations > B * 4 + 16) {
      return false;
    }
    for (unsigned Bi = 0; Bi < B; ++Bi) {
      bool In = false;
      if (Bi != CFG.Entry && !CFG.Preds[Bi].empty()) {
        In = true;
        for (unsigned P : CFG.Preds[Bi]) {
          if (!BlockOut[P]) {
            In = false;
            break;
          }
        }
      }
      bool Out = TransferBlock(Bi, In);
      if (static_cast<char>(In) != BlockIn[Bi] ||
          static_cast<char>(Out) != BlockOut[Bi]) {
        BlockIn[Bi] = static_cast<char>(In);
        BlockOut[Bi] = static_cast<char>(Out);
        Changed = true;
      }
    }
  }
  for (unsigned Bi = 0; Bi < B; ++Bi) {
    bool V = BlockIn[Bi] != 0;
    const auto &Events = CFG.Blocks[Bi].Events;
    for (std::size_t Ei = 0; Ei < Events.size(); ++Ei) {
      ValidIn[Bi][Ei] = static_cast<char>(V);
      const LivenessEvent &Ev = Events[Ei];
      if (Bi == CopyBlock && Ei == CopyEvent) {
        V = true;
      } else if (EventWrites(Ev, Target) || EventWrites(Ev, Source)) {
        V = false;
      }
    }
  }
  return true;
}

struct CopyCandidate {
  Expr *CopyExpr = nullptr;
  Stmt *CopyStmt = nullptr;
  VarDecl *Target = nullptr;
  VarDecl *Source = nullptr;
  unsigned Block = 0;
  unsigned Event = 0;
  std::vector<DeclRefExpr *> ReadRefs;
};

bool runCopyPropagationRound(ASTContext &Ctx, FunctionDecl *FD,
                             const BodyInfo &Info,
                             const LocalVarCoalescingOptions &Opts) {
  (void)Opts;
  FunctionCFG CFG = buildFunctionCFG(Ctx, FD);
  if (CFG.Blocks.empty()) {
    return false;
  }
  GenericAccessIndex Index = collectGenericAccess(Ctx, FD);
  std::map<const DeclRefExpr *, std::vector<std::pair<unsigned, unsigned>>>
      ReadRefEvents;
  for (unsigned Bi = 0; Bi < CFG.Blocks.size(); ++Bi) {
    for (unsigned Ei = 0; Ei < CFG.Blocks[Bi].Events.size(); ++Ei) {
      const LivenessEvent &Ev = CFG.Blocks[Bi].Events[Ei];
      for (DeclRefExpr *DR : Ev.Access.ReadRefs) {
        ReadRefEvents[DR].push_back({Bi, Ei});
      }
    }
  }
  std::set<const VarDecl *> CandidateSet;
  for (VarDecl *VD : Info.AllLocalVars) {
    if (isCandidateVar(Ctx, Info, VD, Opts)) {
      CandidateSet.insert(VD);
    }
  }

  std::vector<Expr *> DirectExprs;
  collectDirectExprStmts(FD->getBody(), DirectExprs);
  std::vector<CopyCandidate> Candidates;
  for (Expr *E : DirectExprs) {
    auto *BO = llvm::dyn_cast<BinaryOperator>(stripParens(E));
    if (BO == nullptr || BO->getOpcode() != clang::BO_Assign) {
      continue;
    }
    VarDecl *T = simpleLValueVar(BO->getLHS());
    VarDecl *X = simpleReadVar(BO->getRHS());
    if (T == nullptr || X == nullptr || T == X) {
      continue;
    }
    if (!CandidateSet.count(T) || !isCopySourceEligible(Info, X)) {
      continue;
    }
    if (!sameExactType(Ctx, T->getType(), X->getType())) {
      continue;
    }
    if (Ctx.hasSameType(T->getType(), X->getType()) &&
        T->getType().isVolatileQualified()) {
      continue;
    }
    auto PosIt = CFG.StmtPositions.find(E);
    if (PosIt == CFG.StmtPositions.end() || PosIt->second.size() != 1) {
      continue;
    }
    unsigned Bi = PosIt->second[0].first;
    unsigned Ei = PosIt->second[0].second;
    if (CFG.Blocks[Bi].Events[Ei].IsTerminator) {
      continue;
    }
    CopyCandidate C;
    C.CopyExpr = E;
    C.CopyStmt = E;
    C.Target = T;
    C.Source = X;
    C.Block = Bi;
    C.Event = Ei;
    Candidates.push_back(std::move(C));
  }
  if (Candidates.empty()) {
    return false;
  }

  std::set<const VarDecl *> UsedVars;
  RewriteConfig Cfg;
  for (CopyCandidate &Cand : Candidates) {
    if (UsedVars.count(Cand.Target) != 0 ||
        UsedVars.count(Cand.Source) != 0) {
      continue;
    }
    std::vector<DeclRefExpr *> RefList;
    auto RefIt = Index.RefsByVar.find(Cand.Target);
    if (RefIt != Index.RefsByVar.end()) {
      RefList = RefIt->second;
    }
    std::vector<std::vector<char>> ValidIn;
    if (!analyzeCopyValidity(CFG, Cand.Block, Cand.Event, Cand.Target,
                             Cand.Source, ValidIn)) {
      continue;
    }
    bool Safe = true;
    std::vector<DeclRefExpr *> ReplaceRefs;
    for (DeclRefExpr *DR : RefList) {
      bool IsRead = Index.IsReadRef.count(DR) != 0;
      bool IsWrite = Index.IsWriteRef.count(DR) != 0;
      if (IsRead && IsWrite) {
        Safe = false;
        break;
      }
      if (IsWrite) {
        continue;
      }
      if (!IsRead) {
        Safe = false;
        break;
      }
      auto EvIt = ReadRefEvents.find(DR);
      if (EvIt == ReadRefEvents.end() || EvIt->second.empty()) {
        Safe = false;
        break;
      }
      for (const auto &Pos : EvIt->second) {
        const LivenessEvent &Ev = CFG.Blocks[Pos.first].Events[Pos.second];
        if (Pos.first >= ValidIn.size() ||
            Pos.second >= ValidIn[Pos.first].size() ||
            !ValidIn[Pos.first][Pos.second]) {
          Safe = false;
          break;
        }
        if (containsPtr(Ev.Access.Writes, Cand.Source) ||
            containsPtr(Ev.Access.Writes, Cand.Target)) {
          Safe = false;
          break;
        }
      }
      if (!Safe) {
        break;
      }
      ReplaceRefs.push_back(DR);
    }
    if (!Safe) {
      continue;
    }
    // The copy assignment's write of Target is removed below. If Target has
    // further writes later but no reads after them, dead-assignment cleanup
    // handles them separately; all reads have been proven replaceable above.
    for (DeclRefExpr *DR : ReplaceRefs) {
      Cfg.RefRepl[DR] = Cand.Source;
    }
    Cfg.DropStmts.insert(Cand.CopyStmt);
    UsedVars.insert(Cand.Target);
    UsedVars.insert(Cand.Source);
  }
  if (Cfg.RefRepl.empty() && Cfg.DropStmts.empty()) {
    return false;
  }
  return applyRewrite(Ctx, FD, Cfg);
}

bool runAdjacentInlineRound(ASTContext &Ctx, FunctionDecl *FD,
                            const BodyInfo &Info,
                            const LocalVarCoalescingOptions &Opts) {
  RewriteConfig Cfg;
  GenericAccessIndex Index = collectGenericAccess(Ctx, FD);
  std::set<const VarDecl *> CandidateSet;
  for (VarDecl *VD : Info.AllLocalVars) {
    if (isCandidateVar(Ctx, Info, VD, Opts)) {
      CandidateSet.insert(VD);
    }
  }
  // An inlined expression is printed without clang adding precedence
  // parentheses around a reconstructed child node. Treat only self-delimiting
  // expressions as safe without an extra ParenExpr; strip implicit casts first
  // because the printer does not emit them.
  auto IsAtomicInlineExpr = [](Expr *E) -> bool {
    while (auto *ICE = llvm::dyn_cast_or_null<ImplicitCastExpr>(E)) {
      E = ICE->getSubExpr();
    }
    if (E == nullptr) {
      return true;
    }
    switch (E->getStmtClass()) {
    case Stmt::DeclRefExprClass:
    case Stmt::IntegerLiteralClass:
    case Stmt::FloatingLiteralClass:
    case Stmt::CharacterLiteralClass:
    case Stmt::StringLiteralClass:
    case Stmt::ParenExprClass:
    case Stmt::CallExprClass:
    case Stmt::ArraySubscriptExprClass:
    case Stmt::MemberExprClass:
      return true;
    default:
      return false;
    }
  };
  auto RebuildReplacingLeaf = [&](Expr *E, DeclRefExpr *Leaf, Expr *Repl,
                                  bool &Ok) -> Expr * {
    auto WrapIfNeeded = [&](Expr *ExprToWrap, bool NeedParens) -> Expr * {
      if (!NeedParens || IsAtomicInlineExpr(ExprToWrap)) {
        return ExprToWrap;
      }
      return new (Ctx) clang::ParenExpr(clang::SourceLocation(),
                                        clang::SourceLocation(), ExprToWrap);
    };
    std::function<Expr *(Expr *, bool)> Rewrite =
        [&](Expr *Cur, bool NeedParens) -> Expr * {
      if (Cur == nullptr) {
        Ok = false;
        return nullptr;
      }
      if (auto *P = llvm::dyn_cast<clang::ParenExpr>(Cur)) {
        // The enclosing ParenExpr already groups the replacement.
        Expr *NewSub = Rewrite(P->getSubExpr(), false);
        if (!Ok) {
          return nullptr;
        }
        if (NewSub == P->getSubExpr()) {
          return P;
        }
        return new (Ctx) clang::ParenExpr(P->getLParen(), P->getRParen(),
                                          NewSub);
      }
      if (auto *ICE = llvm::dyn_cast<ImplicitCastExpr>(Cur)) {
        if (ICE->getCastKind() == clang::CK_LValueToRValue &&
            stripParens(ICE->getSubExpr()) == Leaf) {
          return WrapIfNeeded(Repl, NeedParens);
        }
        Expr *NewSub = Rewrite(ICE->getSubExpr(), NeedParens);
        if (!Ok) {
          return nullptr;
        }
        if (NewSub == ICE->getSubExpr()) {
          return ICE;
        }
        return ImplicitCastExpr::Create(
            Ctx, ICE->getType(), ICE->getCastKind(), NewSub, nullptr,
            ICE->getValueKind(), ICE->getFPFeatures());
      }
      if (auto *C = llvm::dyn_cast<clang::CStyleCastExpr>(Cur)) {
        // A cast operand is not implicitly parenthesized by the printer.
        Expr *NewSub = Rewrite(C->getSubExpr(), true);
        if (!Ok) {
          return nullptr;
        }
        if (NewSub == C->getSubExpr()) {
          return C;
        }
        return clang::CStyleCastExpr::Create(
            Ctx, C->getType(), C->getValueKind(), C->getCastKind(), NewSub,
            nullptr, C->getFPFeatures(), C->getTypeInfoAsWritten(),
            C->getLParenLoc(), C->getRParenLoc());
      }
      if (auto *DR = llvm::dyn_cast<DeclRefExpr>(Cur)) {
        if (DR == Leaf) {
          return WrapIfNeeded(Repl, NeedParens);
        }
        Ok = false;
        return nullptr;
      }
      Ok = false;
      return nullptr;
    };
    Ok = true;
    return Rewrite(E, false);
  };
  auto TryPair = [&](Stmt *First, Stmt *Second) -> bool {
    auto *E1 = llvm::dyn_cast_or_null<Expr>(First);
    auto *E2 = llvm::dyn_cast_or_null<Expr>(Second);
    if (E1 == nullptr || E2 == nullptr) {
      return false;
    }
    auto *BO1 = llvm::dyn_cast<BinaryOperator>(stripParens(E1));
    auto *BO2 = llvm::dyn_cast<BinaryOperator>(stripParens(E2));
    if (BO1 == nullptr || BO2 == nullptr ||
        BO1->getOpcode() != clang::BO_Assign ||
        BO2->getOpcode() != clang::BO_Assign) {
      return false;
    }
    VarDecl *T = simpleLValueVar(BO1->getLHS());
    VarDecl *Y = simpleLValueVar(BO2->getLHS());
    VarDecl *CopySource = readVarThroughCasts(BO2->getRHS());
    if (T == nullptr || Y == nullptr || CopySource != T) {
      return false;
    }
    if (!CandidateSet.count(T) || T == Y) {
      return false;
    }
    if (!isTrackedLocalVar(Y, FD) ||
        Info.AddressTaken.count(Y) != 0 ||
        !isExactScalarType(Ctx, Y->getType())) {
      return false;
    }
    Expr *RHS1 = BO1->getRHS();
    if (!sameExactType(Ctx, RHS1->getType(), T->getType())) {
      return false;
    }
    if (Y->getType().isVolatileQualified() ||
        T->getType().isVolatileQualified()) {
      return false;
    }
    VarAccess RHS1Access;
    collectExprAccess(RHS1, RHS1Access, false, FD);
    if (containsPtr(RHS1Access.Writes, Y) ||
        hasUnsafeInlineSideEffect(RHS1)) {
      return false;
    }
    auto RefIt = Index.RefsByVar.find(T);
    if (RefIt == Index.RefsByVar.end() || RefIt->second.size() != 2) {
      return false;
    }
    // Both references must be exactly: LHS of First and RHS of Second.
    auto *LHS1 = llvm::dyn_cast_or_null<DeclRefExpr>(stripParens(BO1->getLHS()));
    auto *RHS2Core = stripParens(BO2->getRHS());
    while (auto *Cast = llvm::dyn_cast_or_null<clang::CastExpr>(RHS2Core)) {
      RHS2Core = stripParens(Cast->getSubExpr());
    }
    DeclRefExpr *RHS2DR = llvm::dyn_cast_or_null<DeclRefExpr>(RHS2Core);
    if (LHS1 == nullptr || RHS2DR == nullptr) {
      return false;
    }
    if (RefIt->second[0] != LHS1 && RefIt->second[0] != RHS2DR) {
      return false;
    }
    if (RefIt->second[1] != LHS1 && RefIt->second[1] != RHS2DR) {
      return false;
    }
    if (LHS1 == RHS2DR) {
      return false;
    }
    bool RebuiltOk = false;
    Expr *NewRHS2 =
        RebuildReplacingLeaf(BO2->getRHS(), RHS2DR, RHS1, RebuiltOk);
    if (!RebuiltOk || NewRHS2 == nullptr ||
        !sameExactType(Ctx, NewRHS2->getType(),
                       BO2->getRHS()->getType())) {
      return false;
    }
    auto *NewAssign = BinaryOperator::Create(
        Ctx, BO2->getLHS(), NewRHS2, clang::BO_Assign, BO2->getType(),
        BO2->getValueKind(), BO2->getObjectKind(), BO2->getOperatorLoc(),
        BO2->getFPFeatures());
    Cfg.StmtRepl[Second] = NewAssign;
    Cfg.DropStmts.insert(First);
    return true;
  };
  std::function<void(Stmt *)> ScanStmt = [&](Stmt *S) {
    if (S == nullptr) {
      return;
    }
    auto ScanList = [&](const std::vector<Stmt *> &List) {
      for (std::size_t I = 0; I + 1 < List.size();) {
        if (Cfg.DropStmts.count(List[I]) != 0 ||
            Cfg.StmtRepl.count(List[I]) != 0) {
          ++I;
          continue;
        }
        if (TryPair(List[I], List[I + 1])) {
          I += 2;
        } else {
          ++I;
        }
      }
      for (Stmt *Child : List) {
        ScanStmt(Child);
      }
    };
    if (auto *CS = llvm::dyn_cast<CompoundStmt>(S)) {
      std::vector<Stmt *> Body(CS->body_begin(), CS->body_end());
      ScanList(Body);
      return;
    }
    if (auto *If = llvm::dyn_cast<clang::IfStmt>(S)) {
      if (If->getThen() != nullptr) {
        std::vector<Stmt *> One{If->getThen()};
        // TryPair is only valid for two adjacent siblings; recurse into child.
        ScanStmt(If->getThen());
      }
      if (If->getElse() != nullptr) {
        ScanStmt(If->getElse());
      }
      return;
    }
    if (auto *While = llvm::dyn_cast<clang::WhileStmt>(S)) {
      ScanStmt(While->getBody());
      return;
    }
    if (auto *Do = llvm::dyn_cast<clang::DoStmt>(S)) {
      ScanStmt(Do->getBody());
      return;
    }
    if (auto *For = llvm::dyn_cast<clang::ForStmt>(S)) {
      ScanStmt(For->getBody());
      return;
    }
    if (auto *Switch = llvm::dyn_cast<clang::SwitchStmt>(S)) {
      ScanStmt(Switch->getBody());
      return;
    }
    if (auto *Case = llvm::dyn_cast<clang::CaseStmt>(S)) {
      ScanStmt(Case->getSubStmt());
      return;
    }
    if (auto *Default = llvm::dyn_cast<clang::DefaultStmt>(S)) {
      ScanStmt(Default->getSubStmt());
      return;
    }
    if (auto *Label = llvm::dyn_cast<clang::LabelStmt>(S)) {
      ScanStmt(Label->getSubStmt());
    }
  };
  ScanStmt(FD->getBody());
  if (Cfg.DropStmts.empty() && Cfg.StmtRepl.empty()) {
    return false;
  }
  return applyRewrite(Ctx, FD, Cfg);
}

bool runCleanupRound(ASTContext &Ctx, FunctionDecl *FD,
                     const LocalVarCoalescingOptions &Opts) {
  BodyInfo Info = collectBodyInfo(Ctx, FD);
  GenericAccessIndex Index = collectGenericAccess(Ctx, FD);
  std::map<const VarDecl *, std::size_t> ReadCounts;
  for (DeclRefExpr *DR : Index.All.ReadRefs) {
    if (auto *VD = llvm::dyn_cast<VarDecl>(DR->getDecl())) {
      ++ReadCounts[VD];
    }
  }
  RewriteConfig Cfg;
  Cfg.DropSelfAssign = true;
  for (VarDecl *VD : Info.AllLocalVars) {
    if (!isCandidateVar(Ctx, Info, VD, Opts)) {
      continue;
    }
    if (ReadCounts[VD] == 0) {
      Cfg.WriteOnlyDeadVars.insert(VD);
    }
  }
  bool Changed = applyRewrite(Ctx, FD, Cfg);

  // Remove declarations that are left completely unreferenced after the
  // assignment/self-assignment cleanup. Run a second small rewrite pass in
  // the same call to converge faster.
  BodyInfo Info2 = collectBodyInfo(Ctx, FD);
  GenericAccessIndex Index2 = collectGenericAccess(Ctx, FD);
  std::set<const VarDecl *> Referenced;
  for (DeclRefExpr *DR : Index2.AllRefs) {
    if (auto *VD = llvm::dyn_cast<VarDecl>(DR->getDecl())) {
      Referenced.insert(VD);
    }
  }
  RewriteConfig DeclCfg;
  for (VarDecl *VD : Info2.AllLocalVars) {
    if (!isCandidateVar(Ctx, Info2, VD, Opts)) {
      continue;
    }
    if (Referenced.count(VD) == 0 && !VD->hasInit()) {
      DeclCfg.RemoveDecls.insert(VD);
    }
  }
  if (!DeclCfg.RemoveDecls.empty()) {
    Changed = applyRewrite(Ctx, FD, DeclCfg) || Changed;
  }
  return Changed;
}

bool runCoalescingRound(ASTContext &Ctx, FunctionDecl *FD,
                        const LocalVarCoalescingOptions &Opts) {
  BodyInfo Info = collectBodyInfo(Ctx, FD);
  FunctionCFG CFG = buildFunctionCFG(Ctx, FD);
  if (CFG.Blocks.empty()) {
    return false;
  }
  LivenessResult Live =
      computeLivenessAndInterference(Ctx, Info, CFG, Opts);
  const std::size_t N = Live.Candidates.size();
  if (N < 2) {
    return false;
  }
  std::vector<int> Parent(N);
  std::vector<std::vector<int>> Members(N);
  for (std::size_t I = 0; I < N; ++I) {
    Parent[I] = static_cast<int>(I);
    Members[I].push_back(static_cast<int>(I));
  }
  std::function<int(int)> Find = [&](int X) {
    if (Parent[X] == X) {
      return X;
    }
    Parent[X] = Find(Parent[X]);
    return Parent[X];
  };
  auto ClassesInterfere = [&](int A, int B) {
    for (int IA : Members[A]) {
      for (int IB : Members[B]) {
        if (Live.Interference[IA].test(static_cast<std::size_t>(IB))) {
          return true;
        }
      }
    }
    return false;
  };
  auto UnionClasses = [&](int A, int B) {
    if (A == B) {
      return;
    }
    if (Members[A].size() < Members[B].size()) {
      std::swap(A, B);
    }
    for (int IB : Members[B]) {
      Parent[IB] = A;
      Members[A].push_back(IB);
    }
    Members[B].clear();
  };

  // First: move coalescing along direct same-type copy edges.
  std::vector<Expr *> DirectExprs;
  collectDirectExprStmts(FD->getBody(), DirectExprs);
  for (Expr *E : DirectExprs) {
    auto *BO = llvm::dyn_cast<BinaryOperator>(stripParens(E));
    if (BO == nullptr || BO->getOpcode() != clang::BO_Assign) {
      continue;
    }
    VarDecl *L = simpleLValueVar(BO->getLHS());
    VarDecl *R = simpleReadVar(BO->getRHS());
    if (L == nullptr || R == nullptr || L == R) {
      continue;
    }
    auto LI = Live.CandidateIndex.find(L);
    auto RI = Live.CandidateIndex.find(R);
    if (LI == Live.CandidateIndex.end() ||
        RI == Live.CandidateIndex.end()) {
      continue;
    }
    if (!sameExactType(Ctx, L->getType(), R->getType())) {
      continue;
    }
    int RootL = Find(LI->second);
    int RootR = Find(RI->second);
    if (RootL == RootR || ClassesInterfere(RootL, RootR)) {
      continue;
    }
    UnionClasses(RootL, RootR);
  }

  // Then greedily merge remaining classes (graph coloring) in declaration
  // order; the earliest declared member becomes the representative for the
  // class so every later reference remains in scope.
  std::vector<int> Roots;
  for (std::size_t I = 0; I < N; ++I) {
    int R = Find(static_cast<int>(I));
    if (std::find(Roots.begin(), Roots.end(), R) == Roots.end()) {
      Roots.push_back(R);
    }
  }
  std::vector<std::vector<int>> Classes; // list of candidate indices
  for (int R : Roots) {
    auto &Ms = Members[R];
    std::sort(Ms.begin(), Ms.end());
    bool Merged = false;
    for (std::size_t CI = 0; CI < Classes.size(); ++CI) {
      if (Classes[CI].empty() || Ms.empty()) {
        continue;
      }
      if (!sameExactType(Ctx,
                         Live.Candidates[static_cast<std::size_t>(Ms.front())]
                             ->getType(),
                         Live.Candidates[static_cast<std::size_t>(
                             Classes[CI].front())]
                             ->getType())) {
        continue;
      }
      bool Conflict = false;
      for (int A : Ms) {
        for (int B : Classes[CI]) {
          if (Live.Interference[static_cast<std::size_t>(A)].test(
                  static_cast<std::size_t>(B))) {
            Conflict = true;
            break;
          }
        }
        if (Conflict) {
          break;
        }
      }
      if (!Conflict) {
        Classes[CI].insert(Classes[CI].end(), Ms.begin(), Ms.end());
        Merged = true;
        break;
      }
    }
    if (!Merged) {
      Classes.push_back(Ms);
    }
  }
  RewriteConfig Cfg;
  for (auto &Class : Classes) {
    if (Class.size() < 2) {
      continue;
    }
    std::sort(Class.begin(), Class.end());
    int RepIdx = Class.front();
    VarDecl *Rep = Live.Candidates[static_cast<std::size_t>(RepIdx)];
    for (int Idx : Class) {
      if (Idx == RepIdx) {
        continue;
      }
      VarDecl *Old = Live.Candidates[static_cast<std::size_t>(Idx)];
      Cfg.DeclRepl[Old] = Rep;
      Cfg.RemoveDecls.insert(Old);
    }
  }
  if (Cfg.DeclRepl.empty()) {
    return false;
  }
  return applyRewrite(Ctx, FD, Cfg);
}

} // namespace

void coalesceLocalVariables(clang::ASTContext &Ctx, clang::FunctionDecl *FD,
                            const LocalVarCoalescingOptions &Opts) {
  if (FD == nullptr || FD->getBody() == nullptr) {
    return;
  }
  if (hasUnsupportedAstNode(FD->getBody())) {
    return;
  }
  // Phase 1: copy propagation, adjacent-copy inlining, and dead cleanup.
  for (unsigned Round = 0; Round < 16; ++Round) {
    BodyInfo Info = collectBodyInfo(Ctx, FD);
    bool Changed = false;
    bool InlineChanged = runAdjacentInlineRound(Ctx, FD, Info, Opts);
    if (InlineChanged) {
      Changed = true;
    }
    bool CopyChanged = runCopyPropagationRound(Ctx, FD, Info, Opts);
    if (CopyChanged) {
      Changed = true;
    }
    bool CleanupChanged = runCleanupRound(Ctx, FD, Opts);
    if (CleanupChanged) {
      Changed = true;
    }
    if (!Changed) {
      break;
    }
  }
  // Phase 2: liveness/interference based move coalescing + coloring.
  bool CoalesceChanged = runCoalescingRound(Ctx, FD, Opts);
  if (CoalesceChanged) {
    for (unsigned Round = 0; Round < 8; ++Round) {
      if (!runCleanupRound(Ctx, FD, Opts)) {
        break;
      }
    }
  }
}

} // namespace notdec::llvm2c
