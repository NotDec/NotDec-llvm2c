#include <cassert>
#include <cstdlib>
#include <clang/AST/Decl.h>
#include <iostream>
#include <llvm/IR/Verifier.h>
#include <type_traits>
#include <vector>

#include <llvm/ADT/APInt.h>
#include <llvm/IR/BasicBlock.h>
#include <llvm/IR/CFG.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/Instruction.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/PassManager.h>
#include <llvm/Passes/PassBuilder.h>
#include <llvm/Passes/StandardInstrumentations.h>
#include <llvm/Support/Casting.h>
#include <llvm/Transforms/Scalar/Reg2Mem.h>
#include <llvm/Transforms/Scalar/SimplifyCFG.h>
#include <llvm/Transforms/Utils/Local.h>

#include <clang/AST/ASTContext.h>
#include <clang/AST/Expr.h>
#include <clang/AST/OperationKinds.h>
#include <clang/Basic/SourceLocation.h>
#include <clang/Tooling/Tooling.h>

#include "notdec-llvm2c/Utils.h"

#define DEBUG_TYPE "notdec-backend-utils"

namespace notdec::llvm2c {

namespace {

bool useDualPointerTemplateMode() {
  const char *Env = std::getenv("NOTDEC_LLVM2C_DUAL_PTR_TEMPLATE");
  return Env != nullptr && Env[0] != '\0' && Env[0] != '0';
}

} // namespace

const char *KIND_STACK_POINTER = "notdec.stackpointer";

bool isSPByMetadata(llvm::GlobalVariable *GV) {
  if (llvm::MDNode *MD = GV->getMetadata(KIND_STACK_POINTER)) {
    if (MD->getNumOperands() > 0) {
      if (auto *SizeMD = llvm::dyn_cast<llvm::MDString>(MD->getOperand(0))) {
        if (SizeMD->getString() == "true") {
          return true;
        }
      }
    }
  }
  return false;
}

clang::QualType getBoolTy(clang::ASTContext &Ctx) {
  return Ctx.BoolTy;
}

clang::QualType stripTopLevelObjectConst(clang::ASTContext &Ctx,
                                         clang::QualType Ty) {
  if (Ty.isNull()) {
    return Ty;
  }
  // Only remove the local fast const qualifier on the object itself.
  Ty.removeLocalConst();

  // Typedef/using aliases can hide const in their canonical type. Handle them
  // before the pointer fast path so `typedef int *const P; P p;` is stripped,
  // while aliases without hidden const (e.g. `FILE *` or `typedef int MyInt`)
  // are returned unchanged to preserve readable sugar. Clang 22 has no
  // separate ElaboratedType node; its keyword/qualifier lives on TypedefType
  // (and TagType, which cannot hide object const).
  if (llvm::isa<clang::TypedefType>(Ty) ||
      llvm::isa<clang::UsingType>(Ty)) {
    clang::QualType Canon = Ty.getCanonicalType();
    clang::QualType Stripped = stripTopLevelObjectConst(Ctx, Canon);
    if (Stripped != Canon) {
      return Stripped;
    }
    return Ty;
  }

  // Pointers: never touch pointee const. `const char *` stays unchanged,
  // while `struct S *const` has already lost its own local const above.
  if (Ty->isPointerType()) {
    return Ty;
  }

  // Arrays in C carry const on their element type rather than on the array
  // QualType. Strip recursively and rebuild the same array shape when needed.
  if (const clang::ArrayType *AT = Ctx.getAsArrayType(Ty)) {
    clang::QualType ElemTy = AT->getElementType();
    clang::QualType NewElemTy = stripTopLevelObjectConst(Ctx, ElemTy);
    if (NewElemTy == ElemTy) {
      return Ty;
    }
    if (const auto *CAT = llvm::dyn_cast<clang::ConstantArrayType>(AT)) {
      return Ctx.getConstantArrayType(NewElemTy, CAT->getSize(),
                                      CAT->getSizeExpr(),
                                      CAT->getSizeModifier(),
                                      CAT->getIndexTypeCVRQualifiers());
    }
    if (const auto *VAT = llvm::dyn_cast<clang::VariableArrayType>(AT)) {
      return Ctx.getVariableArrayType(NewElemTy, VAT->getSizeExpr(),
                                      VAT->getSizeModifier(),
                                      VAT->getIndexTypeCVRQualifiers());
    }
    if (const auto *DAT =
            llvm::dyn_cast<clang::DependentSizedArrayType>(AT)) {
      return Ctx.getDependentSizedArrayType(
          NewElemTy, DAT->getSizeExpr(), DAT->getSizeModifier(),
          DAT->getIndexTypeCVRQualifiers());
    }
    return Ctx.getIncompleteArrayType(NewElemTy, AT->getSizeModifier(),
                                      AT->getIndexTypeCVRQualifiers());
  }
  return Ty;
}

unsigned getLLVMTypeSize(llvm::Type *Ty, unsigned PointerSizeInBits) {
  if (Ty->isPointerTy()) {
    assert(PointerSizeInBits != 0);
    return PointerSizeInBits;
  }
  auto Size = Ty->getPrimitiveSizeInBits();
  assert(Size != 0);
  return Size;
}

std::string join(std::string path, std::string elem) {
  return path.back() == '/' ? path + elem : path + "/" + elem;
}

void printModule(llvm::Module &M, const char *path) {
  std::error_code EC;
  llvm::raw_fd_ostream os(path, EC);
  if (EC) {
    std::cerr << "Cannot open output file: " << path << std::endl;
    std::cerr << EC.message() << std::endl;
    std::abort();
  }
  M.print(os, nullptr);
}

std::unique_ptr<clang::ASTUnit> buildAST(llvm::StringRef FileName,
                                        llvm::StringRef TargetTriple) {
  auto FileNameStr = FileName.str();
  bool UseCppMode = useDualPointerTemplateMode();
  if (!FileName.ends_with(".c") && !FileName.ends_with(".cpp") &&
      !FileName.ends_with(".cc")) {
    FileNameStr += UseCppMode ? ".cpp" : ".c";
  }
  // 以前这里硬编码 wasm32：对 wasm 输入是对的，对 x86-64/arm 输入会让
  // ASTContext 的 long/指针宽度和模块 DataLayout 不一致，所有按
  // Ctx.getTypeSize/getTypeAlign 做的布局计算（全局 offset、alloca 尺寸、
  // 数组 stride）都会算错。改成用模块 triple，空 triple 才退回历史默认值。
  std::string EffectiveTriple = TargetTriple.str();
  if (EffectiveTriple.empty()) {
    EffectiveTriple = "wasm32-unknown-wasi";
  }
  std::vector<std::string> Args = {"-target", EffectiveTriple,
                                   "-fparse-all-comments"};
  if (UseCppMode) {
    Args.push_back("-xc++");
    Args.push_back("-std=c++17");
  }
  auto AST = clang::tooling::buildASTFromCodeWithArgs(
      "", Args, FileNameStr, "clang-tool",
      std::make_shared<clang::PCHContainerOperations>());
  assert(AST != nullptr && "Failed to build AST");
  return AST;
}


// ===============
// Precedence
// ===============

PrecedenceLevel getPrecedence(clang::Expr *E) {
  // Unary
  if (auto U = llvm::dyn_cast<clang::UnaryOperator>(E)) {
    return getOperatorPrecedence(U->getOpcode());
  } else if (llvm::isa<clang::CallExpr>(E)) {
    return SuffixUnary;
  } else if (llvm::isa<clang::ArraySubscriptExpr>(E)) {
    return SuffixUnary;
  } else if (llvm::isa<clang::MemberExpr>(E)) {
    return SuffixUnary;
  } else if (llvm::isa<clang::CompoundLiteralExpr>(E)) {
    return SuffixUnary;
  } else if (llvm::isa<clang::CastExpr>(E)) {
    return PrefixUnary;
  } else if (llvm::isa<clang::UnaryExprOrTypeTraitExpr>(E)) {
    return PrefixUnary;
  }
  // binary operator
  if (auto B = llvm::dyn_cast<clang::BinaryOperator>(E)) {
    return getOperatorPrecedence(B->getOpcode());
  }
  // ternary operator
  if (llvm::isa<clang::ConditionalOperator>(E) ||
      llvm::isa<clang::BinaryConditionalOperator>(E)) {
    return Conditional;
  }
  return Unknown;
}

bool isRightAssociative(PrecedenceLevel PL) {
  return PL == Conditional || PL == Assignment || PL == PrefixUnary;
}

bool isLeftAssociative(PrecedenceLevel PL) { return !isRightAssociative(PL); }

bool isUnary(PrecedenceLevel PL) {
  return PL == PrefixUnary || PL == SuffixUnary;
}

static bool isBitwisePrecedence(PrecedenceLevel PL) {
  return PL == InclusiveOr || PL == ExclusiveOr || PL == And;
}

static bool isComparisonPrecedence(PrecedenceLevel PL) {
  return PL == Equality || PL == Relational || PL == Spaceship;
}

bool needParen(PrecedenceLevel PParent, PrecedenceLevel PChild, bool isLeft) {
  if (PParent == Unknown || PChild == Unknown) {
    // LLVM_DEBUG(llvm::dbgs() << "Unknown PrecedenceLevel found!\n");
    return false;
  }
  // if parent is higher precedence, then need paren
  if (PParent > PChild) {
    return true;
  }
  // if parent is same precedence, then need paren if associative equals
  // current location
  if (!isUnary(PParent) && PParent == PChild) {
    // Clang 22 rejects chained relational/spaceship comparisons such as
    // `a < b < c` with `error: chained comparison ... [-Wparentheses]`; both
    // sides of an identical relational/spaceship node need explicit parens.
    if (PParent == Relational || PParent == Spaceship) {
      return true;
    }
    return isLeft ? isRightAssociative(PParent) : isLeftAssociative(PParent);
  }
  // Clang -Wparentheses: bitwise ops wrapping a comparison/equality are
  // parsed as comparison-first, but the precedence difference is warning-prone
  // and needs explicit parentheses.
  if (isBitwisePrecedence(PParent) && isComparisonPrecedence(PChild)) {
    return true;
  }
  // Clang -Wbitwise-op-parentheses: mixing different bitwise operators.
  if (isBitwisePrecedence(PParent) && isBitwisePrecedence(PChild)) {
    return true;
  }
  // Clang -Wlogical-op-parentheses: '&&' within '||'.
  if (PParent == LogicalOr && PChild == LogicalAnd) {
    return true;
  }
  // Clang -Wshift-op-parentheses: additive expressions inside a shift.
  if (PParent == Shift && PChild == Additive) {
    return true;
  }
  return false;
}

std::string llvmObjToString(const llvm::Module *t) {
  std::string str;
  llvm::raw_string_ostream ss(str);
  if (t)
    t->print(ss, nullptr);
  else
    ss << "nullptr";
  return ss.str();
}

clang::Expr *getNoCast(clang::Expr *E) {
  clang::Expr *ENoCast = E;
  while (auto Cast = llvm::dyn_cast_or_null<clang::CastExpr>(ENoCast)) {
    ENoCast = Cast->getSubExpr();
  }
  return ENoCast;
}

clang::Expr *makeNonArrow(clang::MemberExpr *M) {
  assert(M->isArrow());
  M->setArrow(false);
  return M;
  // assert(!M->hasExplicitTemplateArgs());
  // assert(!M->getTemplateArgs());

  // clang::Expr *base = M->getBase();
  // bool isArrow = false; // convert from -> to .

  // return clang::MemberExpr::Create(
  //     Ctx, base, isArrow, M->getOperatorLoc(), M->getQualifierLoc(),
  //     M->getTemplateKeywordLoc(), M->getMemberDecl(), M->getFoundDecl(),
  //     M->getMemberNameInfo(), nullptr, M->getType(), M->getValueKind(),
  //     M->getObjectKind(), clang::NOUR_None);
}

clang::Expr *makeArrow(clang::MemberExpr *M) {
  assert(!M->isArrow());
  M->setArrow(true);
  return M;
}

clang::Expr *createMemberExpr(clang::ASTContext &Ctx, clang::Expr *Base,
                              clang::FieldDecl *Field) {
  // check if the val is deref, if so, then remove it and use arrow expr.
  bool useArrow = false;
  if (auto DerefInner = getDerefInner(Base)) {
    Base = DerefInner;
    useArrow = true;
  }
  // Propagate the base object's cv qualifiers to the member lvalue so that
  // `const struct S *p; p->field = ...` is caught by checkCast and receives
  // an explicit cast instead of printing an invalid read-only assignment.
  clang::QualType BaseTy =
      useArrow ? Base->getType()->getPointeeType() : Base->getType();
  const unsigned BaseCVR = BaseTy.getCVRQualifiers();
  clang::QualType FieldTy = Field->getType().withCVRQualifiers(BaseCVR);
  return clang::MemberExpr::Create(
      Ctx, addParenthesis<clang::MemberExpr>(Ctx, Base, true), useArrow,
      clang::SourceLocation(), clang::NestedNameSpecifierLoc(),
      clang::SourceLocation(), Field,
      clang::DeclAccessPair::make(Field, Field->getAccess()),
      clang::DeclarationNameInfo(), nullptr, FieldTy, clang::VK_LValue,
      clang::OK_Ordinary, clang::NOUR_None);
}

clang::Expr *getDerefInner(clang::Expr *E) {
  clang::Expr *ENoCast = getNoCast(E);
  if (llvm::isa<clang::UnaryOperator>(ENoCast) &&
      llvm::cast<clang::UnaryOperator>(ENoCast)->getOpcode() ==
          clang::UO_Deref) {
    return llvm::cast<clang::UnaryOperator>(ENoCast)->getSubExpr();
  }
  // eliminate arrow operator is incorrect.
  // // arrow operator = deref + non-arrow. return non-arrow
  // if (auto MemberExpr = llvm::dyn_cast<clang::MemberExpr>(E)) {
  //   if (MemberExpr->isArrow()) {
  //     return makeNonArrow(MemberExpr);
  //   }
  // }
  return nullptr;
}

clang::Expr *getAddrofInner(clang::Expr *E) {
  clang::Expr *ENoCast = getNoCast(E);
  if (llvm::isa<clang::UnaryOperator>(ENoCast) &&
      llvm::cast<clang::UnaryOperator>(ENoCast)->getOpcode() ==
          clang::UO_AddrOf) {
    return llvm::cast<clang::UnaryOperator>(ENoCast)->getSubExpr();
  }
  return nullptr;
}

clang::Expr *addrOf(clang::ASTContext &Ctx, clang::Expr *E, bool NoElimMember) {
  // eliminate addrOf + deref
  clang::Expr *ENoCast = getNoCast(E);
  if (llvm::isa<clang::UnaryOperator>(ENoCast) &&
      llvm::cast<clang::UnaryOperator>(ENoCast)->getOpcode() ==
          clang::UO_Deref) {
    return llvm::cast<clang::UnaryOperator>(ENoCast)->getSubExpr();
  }
  // eliminate addrOf + array subscript 0.
  if (!NoElimMember) {
    if (auto ArraySub = llvm::dyn_cast<clang::ArraySubscriptExpr>(E)) {
      if (auto Index =
              llvm::dyn_cast<clang::IntegerLiteral>(ArraySub->getIdx())) {
        if (Index->getValue() == 0) {
          return llvm::cast<clang::ArraySubscriptExpr>(E)->getBase();
        }
      }
    }
  }

  // eliminate arrow operator is incorrect.
  // // eliminate arrow operator.
  // if (auto MemberExpr = llvm::dyn_cast<clang::MemberExpr>(E)) {
  //   if (MemberExpr->isArrow()) {
  //     return makeNonArrow(MemberExpr);
  //   }
  // }
  return createUnaryOperator(Ctx, E, clang::UO_AddrOf,
                             Ctx.getPointerType(E->getType()),
                             clang::VK_LValue);
}

clang::Expr *deref(clang::ASTContext &Ctx, clang::Expr *E, bool SkipCast) {
  // eliminate deref + addrOf
  clang::Expr *ENoCast = E;
  if (SkipCast) {
    clang::CastExpr *Cast = nullptr;
    // only when same size.
    while ((Cast = llvm::dyn_cast<clang::CastExpr>(ENoCast)) &&
           (Ctx.getTypeSize(Cast->getType()) ==
            Ctx.getTypeSize(ENoCast->getType()))) {
      ENoCast = Cast->getSubExpr();
    }
  }

  if (llvm::isa<clang::UnaryOperator>(ENoCast) &&
      llvm::cast<clang::UnaryOperator>(ENoCast)->getOpcode() ==
          clang::UO_AddrOf) {
    return llvm::cast<clang::UnaryOperator>(ENoCast)->getSubExpr();
  }
  // use arrow operator is incorrect
  // // use arrow operator.
  // if (auto MemberExpr = llvm::dyn_cast<clang::MemberExpr>(E)) {
  //   if (!MemberExpr->isArrow()) {
  //     return makeArrow(MemberExpr);
  //   }
  // }
  clang::QualType Ty = E->getType();
  if (Ty->isPointerType()) {
    assert(!Ty->isVoidPointerType());
    Ty = Ty->getPointeeType();
  } else if (Ty->isArrayType()) {
    Ty = Ty->castAsArrayTypeUnsafe()->getElementType();
    // Create array subscript operator
    auto ArrSub = new (Ctx) clang::ArraySubscriptExpr(
        addParenthesis<clang::ArraySubscriptExpr>(Ctx, (E), false),
        clang::IntegerLiteral::Create(Ctx, llvm::APInt::getZero(32), Ctx.IntTy,
                                      clang::SourceLocation()),
        Ty, clang::VK_LValue, clang::OK_Ordinary, clang::SourceLocation());
    return ArrSub;
  } else {
    llvm::errs() << __FILE__ << ":" << __LINE__ << ": "
                 << "ERROR: CFGBuilder.deref: unexpected type: ";
    Ty.dump();
    llvm::errs() << "\n";
    // std::abort();
  }
  return createUnaryOperator(Ctx, E, clang::UO_Deref, Ty, clang::VK_LValue);
}

} // namespace notdec::llvm2c
