#include "notdec-llvm2c/StructuralAnalysis.h"

#include <clang/AST/Expr.h>
#include <clang/Basic/TargetInfo.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/Instructions.h>

#include "notdec-llvm2c/TypeManager.h"
#include "notdec-llvm2c/Utils.h"

namespace notdec::llvm2c {

clang::Expr *coerceExprToInteger(clang::ASTContext &Ctx, clang::Expr *E,
                                 clang::QualType IntTy);

namespace {

bool isPointerLikeQualType(clang::QualType QT) {
  return !QT.isNull() && (QT->isAnyPointerType() || QT->isArrayType() ||
                          QT->isFunctionType());
}

clang::QualType getPointerWidthIntTy(clang::ASTContext &Ctx, TypeBuilder &TB,
                                     bool Signed) {
  clang::QualType Ty = Signed ? Ctx.getIntPtrType() : Ctx.getUIntPtrType();
  if (Ty.isNull()) {
    Ty = Ctx.getIntTypeForBitwidth(TB.getPointerSizeInBits(),
                                   Signed ? 1 : 0);
  }
  if (Ty.isNull()) {
    Ty = Signed ? Ctx.LongTy : Ctx.UnsignedLongTy;
  }
  return Ty;
}

clang::QualType getPointerWidthUnsignedIntTy(clang::ASTContext &Ctx,
                                             TypeBuilder &TB) {
  return getPointerWidthIntTy(Ctx, TB, false);
}

// Like createCStyleCastExpr, but never strips an existing outer cast from the
// operand.  Two-step casts depend on both CStyleCastExpr nodes surviving in
// the AST.
clang::Expr *createCStyleCastNoStrip(clang::ASTContext &Ctx,
                                     clang::QualType QT,
                                     clang::ExprValueKind VK,
                                     clang::CastKind CK, clang::Expr *Sub) {
  assert(!QT.isNull());
  if (QT->canDecayToPointerType()) {
    QT = Ctx.getDecayedType(QT);
  }
  return clang::CStyleCastExpr::Create(
      Ctx, QT, VK, CK,
      addParenthesis<clang::CStyleCastExpr>(Ctx, Sub, true), nullptr,
      clang::FPOptionsOverride(), Ctx.getTrivialTypeSourceInfo(QT),
      clang::SourceLocation(), clang::SourceLocation());
}

clang::Expr *decayArrayOrFunctionExpr(clang::ASTContext &Ctx,
                                      clang::Expr *E) {
  if (E == nullptr) {
    return nullptr;
  }
  clang::QualType QT = E->getType();
  if (QT.isNull() ||
      (!QT->isArrayType() && !QT->isFunctionType())) {
    return E;
  }
  clang::CastKind DecayKind = QT->isArrayType()
                                  ? clang::CK_ArrayToPointerDecay
                                  : clang::CK_FunctionToPointerDecay;
  clang::QualType DecayedTy = Ctx.getDecayedType(QT);
  return clang::ImplicitCastExpr::Create(
      Ctx, DecayedTy, DecayKind, E, nullptr, clang::VK_PRValue,
      clang::FPOptionsOverride());
}

clang::QualType getDecayedPointerLikeTy(clang::ASTContext &Ctx,
                                        const clang::Expr *E) {
  if (E == nullptr) {
    return clang::QualType();
  }
  clang::QualType QT = E->getType();
  if (QT.isNull()) {
    return QT;
  }
  if (QT->isArrayType() || QT->isFunctionType()) {
    QT = Ctx.getDecayedType(QT);
  }
  return QT;
}

bool isPointerLikeExpr(clang::ASTContext &Ctx, const clang::Expr *E) {
  clang::QualType QT = getDecayedPointerLikeTy(Ctx, E);
  return !QT.isNull() &&
         (QT->isAnyPointerType() || QT->isPointerType());
}

bool isFunctionPointerTy(clang::QualType Decayed) {
  return !Decayed.isNull() &&
         (Decayed->isFunctionPointerType() ||
          (Decayed->isPointerType() &&
           Decayed->getPointeeType()->isFunctionType()));
}

clang::Expr *coerceExprToIntegerNoStrip(clang::ASTContext &Ctx,
                                        clang::Expr *E,
                                        clang::QualType IntTy) {
  if (E == nullptr) {
    return nullptr;
  }
  if (IntTy.isNull()) {
    IntTy = Ctx.getIntPtrType();
    if (IntTy.isNull()) {
      IntTy = Ctx.LongTy;
    }
  }
  clang::QualType SrcTy = E->getType();
  if (SrcTy.isNull()) {
    return E;
  }
  if (SrcTy->isIntegerType()) {
    if (Ctx.hasSameType(Ctx.getCanonicalType(SrcTy),
                        Ctx.getCanonicalType(IntTy))) {
      return E;
    }
    return createCStyleCastNoStrip(Ctx, IntTy, clang::VK_PRValue,
                                   clang::CK_IntegralCast, E);
  }
  clang::Expr *Src = decayArrayOrFunctionExpr(Ctx, E);
  SrcTy = Src->getType();
  if (SrcTy->isAnyPointerType() || SrcTy->isNullPtrType()) {
    return createCStyleCastNoStrip(Ctx, IntTy, clang::VK_PRValue,
                                   clang::CK_PointerToIntegral, Src);
  }
  if (SrcTy->isFloatingType()) {
    return createCStyleCastNoStrip(Ctx, IntTy, clang::VK_PRValue,
                                   clang::CK_FloatingToIntegral, Src);
  }
  if (SrcTy->isEnumeralType() || SrcTy->isBooleanType()) {
    return createCStyleCastNoStrip(Ctx, IntTy, clang::VK_PRValue,
                                   clang::CK_IntegralCast, Src);
  }
  return createCStyleCastNoStrip(Ctx, IntTy, clang::VK_PRValue,
                                 clang::CK_BitCast, Src);
}

clang::QualType getUnsignedIntTypeForBitwidth(clang::ASTContext &Ctx,
                                              TypeBuilder &TB,
                                              unsigned Bits,
                                              llvm::Type *FallbackIRTy) {
  clang::QualType Ty = Ctx.getIntTypeForBitwidth(Bits, /*Signed=*/0);
  if (Ty.isNull() && FallbackIRTy != nullptr) {
    Ty = TB.visitType(*FallbackIRTy);
  }
  return Ty;
}

clang::Expr *truncatePointerDiffExpr(clang::ASTContext &Ctx,
                                     clang::Expr *Diff,
                                     clang::QualType TruncTy) {
  clang::Expr *TruncExpr = createCStyleCastExpr(
      Ctx, TruncTy, clang::VK_PRValue, clang::CK_IntegralCast, Diff);
  // TypeBuilder::checkCast unconditionally strips the outermost CastExpr.
  // Wrap the truncation in a ParenExpr so the subsequent conversion to
  // ExpectedTy keeps the IR-width truncation.
  return new (Ctx) clang::ParenExpr(clang::SourceLocation(),
                                    clang::SourceLocation(), TruncExpr);
}

// A frozen-IR pointer difference can carry its operands through `trunc`
// instructions.  Re-reading P/Q to rebuild the subtraction is only safe when
// that cannot evaluate a side-effecting expression twice.  Loads are not
// assumed to be materialized by the CFG builder, so reject them together with
// calls and memory/side-effecting instructions.  PHIs are materialized by the
// CFG builder, and pure instructions are checked transitively (bounded depth)
// so a hidden load/call operand is also rejected.
bool isSafeToRevisitPointerDiffSource(const llvm::Value *V,
                                      unsigned Depth = 0) {
  if (V == nullptr) {
    return false;
  }
  if (llvm::isa<llvm::Argument>(V) || llvm::isa<llvm::GlobalValue>(V) ||
      llvm::isa<llvm::Constant>(V) || llvm::isa<llvm::PHINode>(V)) {
    return true;
  }
  const auto *Inst = llvm::dyn_cast<llvm::Instruction>(V);
  if (Inst == nullptr) {
    return false;
  }
  if (llvm::isa<llvm::LoadInst>(Inst) || llvm::isa<llvm::CallBase>(Inst) ||
      llvm::isa<llvm::StoreInst>(Inst) ||
      llvm::isa<llvm::AtomicRMWInst>(Inst) ||
      llvm::isa<llvm::AtomicCmpXchgInst>(Inst) ||
      llvm::isa<llvm::FenceInst>(Inst)) {
    return false;
  }
  if (Inst->mayHaveSideEffects() || Inst->mayReadOrWriteMemory()) {
    return false;
  }
  if (Depth >= 8) {
    return false;
  }
  for (const llvm::Use &Op : Inst->operands()) {
    if (!isSafeToRevisitPointerDiffSource(Op.get(), Depth + 1)) {
      return false;
    }
  }
  return true;
}

} // namespace

// 表达式层面的自由函数：cast 选择、比较/二元运算、有符号性转换。
//
// 从 StructuralAnalysis.cpp 和 CFGBuilder.cpp 里抽出来的：它们既被
// ExprBuilder（常量表达式）调用，也被 CFGBuilder（指令）调用，放在任何一个
// 指令发射 TU 里都别扭。
// 声明仍在 StructuralAnalysis.h（handleBinary/handleCmp/createCCast 等），
// 因为 ExprBuilder/CFGBuilder 都要用。

clang::CastKind convertCastKind(llvm::Instruction::CastOps OpCode,
                                bool isBool) {
  clang::CastKind ck;
  switch (OpCode) {
  case llvm::Instruction::Trunc:
    ck = clang::CK_IntegralCast;
    break;
  case llvm::Instruction::ZExt:
    ck = clang::CK_IntegralCast;
    break;
  case llvm::Instruction::SExt:
    ck = clang::CK_IntegralCast;
    break;
  case llvm::Instruction::FPTrunc:
    ck = clang::CK_FloatingCast;
    break;
  case llvm::Instruction::FPExt:
    ck = clang::CK_FloatingCast;
    break;
  case llvm::Instruction::UIToFP:
    ck = clang::CK_IntegralToFloating;
    break;
  case llvm::Instruction::SIToFP:
    ck = clang::CK_IntegralToFloating;
    break;
  case llvm::Instruction::FPToUI:
    if (isBool) {
      ck = clang::CK_FloatingToBoolean;
    } else {
      ck = clang::CK_FloatingToIntegral;
    }
    break;
  case llvm::Instruction::FPToSI:
    ck = clang::CK_FloatingToIntegral;
    break;
  case llvm::Instruction::PtrToInt:
    if (isBool) {
      ck = clang::CK_PointerToBoolean;
    } else {
      ck = clang::CK_PointerToIntegral;
    }
    break;
  case llvm::Instruction::IntToPtr:
    ck = clang::CK_IntegralToPointer;
    break;
  case llvm::Instruction::BitCast:
    ck = clang::CK_BitCast;
    break;
  case llvm::Instruction::AddrSpaceCast:
    ck = clang::CK_AddressSpaceConversion;
    break;
  default:
    // 未知 cast：按位重解释处理。打印成 C 强转，语义上是"重新解释这块内存"，
    // 对无法命名的 cast 种类是最保守的选择。调用方（visitCastInst）负责记诊断。
    ck = clang::CK_BitCast;
    break;
  }
  return ck;
}
clang::Expr *createCCast(clang::ASTContext &Ctx, ExprBuilder &EB,
                         TypeBuilder &TB, llvm::Instruction::CastOps OpCode,
                         llvm::User *User, clang::QualType destTy,
                         clang::Expr *Val) {
  auto srcTy = Val->getType();
  if (destTy->canDecayToPointerType()) {
    destTy = Ctx.getDecayedType(destTy);
  }
  if (TB.isTypeCompatible(srcTy, destTy)) {
    // no need to cast
    return Val;
  }
  bool isBool = destTy->isBooleanType();

  clang::CastKind ck = convertCastKind(OpCode, isBool);
  // Fixup CastKind. Actually we should not use OpCode to infer ck here.
  if (srcTy->isPointerType() && destTy->isPointerType()) {
    ck = clang::CK_BitCast;
  }

  if (srcTy->isPointerType() && destTy->isIntegerType() &&
      !destTy->isBooleanType()) {
    const unsigned SrcSize = Ctx.getTypeSize(srcTy);
    const unsigned DestSize = Ctx.getTypeSize(destTy);
    if (SrcSize != DestSize) {
      // LLVM ptrtoint widening is a zero extension, so use an unsigned
      // pointer-width intermediate in that direction.
      const bool WantSigned =
          (DestSize < SrcSize) && destTy->isSignedIntegerType();
      clang::QualType PtrIntTy = getPointerWidthIntTy(Ctx, TB, WantSigned);
      clang::Expr *Inner = createCStyleCastNoStrip(
          Ctx, PtrIntTy, clang::VK_PRValue, clang::CK_PointerToIntegral, Val);
      return createCStyleCastNoStrip(
          Ctx, destTy, clang::VK_PRValue, clang::CK_IntegralCast, Inner);
    }
  } else if (srcTy->isIntegerType() && !srcTy->isBooleanType() &&
             destTy->isPointerType()) {
    const unsigned SrcSize = Ctx.getTypeSize(srcTy);
    const unsigned DestSize = Ctx.getTypeSize(destTy);
    if (SrcSize != DestSize) {
      bool IsZeroLiteral = false;
      if (auto *IL = llvm::dyn_cast<clang::IntegerLiteral>(Val)) {
        IsZeroLiteral = IL->getValue().isZero();
      }
      if (!IsZeroLiteral) {
        clang::Expr *Inner = nullptr;
        const bool ZeroExtend = OpCode == llvm::Instruction::ZExt ||
                                OpCode == llvm::Instruction::IntToPtr;
        if (ZeroExtend) {
          clang::QualType UPtrTy = getPointerWidthIntTy(Ctx, TB, false);
          if (srcTy->isSignedIntegerType()) {
            clang::QualType USrcTy = Ctx.getCorrespondingUnsignedType(srcTy);
            if (USrcTy.isNull()) {
              USrcTy = Ctx.getIntTypeForBitwidth(SrcSize, 0);
            }
            Inner = USrcTy.isNull()
                        ? Val
                        : createCStyleCastNoStrip(
                              Ctx, USrcTy, clang::VK_PRValue,
                              clang::CK_IntegralCast, Val);
          } else {
            Inner = Val;
          }
          Inner = createCStyleCastNoStrip(
              Ctx, UPtrTy, clang::VK_PRValue, clang::CK_IntegralCast, Inner);
        } else if (OpCode == llvm::Instruction::SExt) {
          clang::QualType SPtrTy = getPointerWidthIntTy(Ctx, TB, true);
          if (srcTy->isUnsignedIntegerType()) {
            clang::QualType SSrcTy = Ctx.getCorrespondingSignedType(srcTy);
            if (SSrcTy.isNull()) {
              SSrcTy = Ctx.getIntTypeForBitwidth(SrcSize, 1);
            }
            Inner = SSrcTy.isNull()
                        ? Val
                        : createCStyleCastNoStrip(
                              Ctx, SSrcTy, clang::VK_PRValue,
                              clang::CK_IntegralCast, Val);
          } else {
            Inner = Val;
          }
          Inner = createCStyleCastNoStrip(
              Ctx, SPtrTy, clang::VK_PRValue, clang::CK_IntegralCast, Inner);
        } else {
          clang::QualType MidTy =
              getPointerWidthIntTy(Ctx, TB, srcTy->isSignedIntegerType());
          Inner = createCStyleCastNoStrip(
              Ctx, MidTy, clang::VK_PRValue, clang::CK_IntegralCast, Val);
        }
        return createCStyleCastNoStrip(
            Ctx, destTy, clang::VK_PRValue, clang::CK_IntegralToPointer,
            Inner);
      }
    }
  }
  return createCStyleCastExpr(Ctx, destTy, clang::VK_PRValue, ck, Val);
}
Conversion getSignedness(llvm::Instruction::BinaryOps op) {
  switch (op) {
  case llvm::Instruction::Add:
  case llvm::Instruction::Sub:
  case llvm::Instruction::Mul:
  case llvm::Instruction::And:
  case llvm::Instruction::Or:
  case llvm::Instruction::Xor:
  case llvm::Instruction::Shl:
    return None;
  case llvm::Instruction::LShr:
    return Logical;
  case llvm::Instruction::AShr:
    return Arithmetic;
  case llvm::Instruction::UDiv:
  case llvm::Instruction::URem:
    return Unsigned;
  case llvm::Instruction::SDiv:
  case llvm::Instruction::SRem:
    return Signed;
  case llvm::Instruction::FAdd:
  case llvm::Instruction::FSub:
  case llvm::Instruction::FMul:
  case llvm::Instruction::FDiv:
  case llvm::Instruction::FRem:
    return None;
  default:
    return None;
  }
}
Conversion getSignedness(llvm::CmpInst::Predicate op) {
  switch (op) {
  case llvm::CmpInst::ICMP_UGT:
  case llvm::CmpInst::ICMP_UGE:
  case llvm::CmpInst::ICMP_ULT:
  case llvm::CmpInst::ICMP_ULE:
    return Unsigned;
  case llvm::CmpInst::ICMP_SGT:
  case llvm::CmpInst::ICMP_SGE:
  case llvm::CmpInst::ICMP_SLT:
  case llvm::CmpInst::ICMP_SLE:
    return Signed;
  case llvm::CmpInst::ICMP_EQ:
  case llvm::CmpInst::ICMP_NE:
    return None;
  default:
    return None;
  }
}
std::optional<clang::BinaryOperatorKind>
convertOp(llvm::CmpInst::Predicate op) {
  switch (op) {
  case llvm::CmpInst::Predicate::ICMP_EQ:
    return clang::BO_EQ;
  case llvm::CmpInst::Predicate::ICMP_NE:
    return clang::BO_NE;
  case llvm::CmpInst::Predicate::ICMP_UGT:
    return clang::BO_GT;
  case llvm::CmpInst::Predicate::ICMP_UGE:
    return clang::BO_GE;
  case llvm::CmpInst::Predicate::ICMP_ULT:
    return clang::BO_LT;
  case llvm::CmpInst::Predicate::ICMP_ULE:
    return clang::BO_LE;
  case llvm::CmpInst::Predicate::ICMP_SGT:
    return clang::BO_GT;
  case llvm::CmpInst::Predicate::ICMP_SGE:
    return clang::BO_GE;
  case llvm::CmpInst::Predicate::ICMP_SLT:
    return clang::BO_LT;
  case llvm::CmpInst::Predicate::ICMP_SLE:
    return clang::BO_LE;
  case llvm::CmpInst::FCMP_FALSE:
  case llvm::CmpInst::FCMP_TRUE:
    llvm_unreachable("CFGBuilder.convertOp: FCMP_FALSE or FCMP_TRUE should "
                     "be considered ahead of time.");
  // TODO handle ordered and unordered comparison
  // probably by converting unordered comparison to ordered comparison plus
  // negation, or a function call.
  case llvm::CmpInst::FCMP_OEQ:
  case llvm::CmpInst::FCMP_UEQ:
    return clang::BO_EQ;
  case llvm::CmpInst::FCMP_OGT:
  case llvm::CmpInst::FCMP_UGT:
    return clang::BO_GT;
  case llvm::CmpInst::FCMP_OGE:
  case llvm::CmpInst::FCMP_UGE:
    return clang::BO_GE;
  case llvm::CmpInst::FCMP_OLT:
  case llvm::CmpInst::FCMP_ULT:
    return clang::BO_LT;
  case llvm::CmpInst::FCMP_OLE:
  case llvm::CmpInst::FCMP_ULE:
    return clang::BO_LE;
  case llvm::CmpInst::FCMP_ONE:
  case llvm::CmpInst::FCMP_UNE:
    return clang::BO_NE;
  case llvm::CmpInst::FCMP_ORD:
  case llvm::CmpInst::FCMP_UNO:
    llvm_unreachable("CFGBuilder.convertOp: FCMP_ORD or FCMP_UNO should "
                     "already be handled");
  case llvm::CmpInst::BAD_FCMP_PREDICATE:
  case llvm::CmpInst::BAD_ICMP_PREDICATE:
    return std::nullopt;
  }
  assert(false && "Error: unhandled llvm::CmpInst::Predicate");
  return std::nullopt;
}
std::optional<clang::BinaryOperatorKind>
convertOp(llvm::Instruction::BinaryOps op) {
  switch (op) {
  case llvm::Instruction::Add:
  case llvm::Instruction::FAdd:
    return clang::BO_Add;
  case llvm::Instruction::Sub:
  case llvm::Instruction::FSub:
    return clang::BO_Sub;
  case llvm::Instruction::Mul:
  case llvm::Instruction::FMul:
    return clang::BO_Mul;
  case llvm::Instruction::UDiv:
  case llvm::Instruction::SDiv:
  case llvm::Instruction::FDiv:
    return clang::BO_Div;
  case llvm::Instruction::URem:
  case llvm::Instruction::SRem:
  case llvm::Instruction::FRem:
    return clang::BO_Rem;

  case llvm::Instruction::Shl:
    return clang::BO_Shl;
  case llvm::Instruction::LShr:
    return clang::BO_Shr;
  case llvm::Instruction::AShr:
    return clang::BO_Shr;

  case llvm::Instruction::And:
    return clang::BO_And;
  case llvm::Instruction::Or:
    return clang::BO_Or;
  case llvm::Instruction::Xor:
    return clang::BO_Xor;
  default:
    return std::nullopt;
  }
}
clang::DeclRefExpr *makeDeclRefExpr(clang::ValueDecl *D,
                                    bool RefersToEnclosingVariableOrCapture) {
  clang::ASTContext &Ctx = D->getASTContext();
  clang::QualType Type = D->getType().getNonReferenceType();

  clang::DeclRefExpr *DR = clang::DeclRefExpr::Create(
      Ctx, clang::NestedNameSpecifierLoc(), clang::SourceLocation(), D,
      RefersToEnclosingVariableOrCapture, clang::SourceLocation(), Type,
      clang::VK_LValue);
  return DR;
}

// makeSigned/makeUnsigned 只处理部分 BuiltinType 和 BitIntType；bool、枚举
// 以及 char8_t/char16_t 等未覆盖的 Builtin 类型传入会触发 llvm_unreachable。
// 这里先判断目标类型是否在安全转换集合内，避免后续符号翻转崩溃。
static bool canFlipIntegerSignedness(clang::QualType Ty) {
  if (Ty.isNull() || Ty->isBooleanType() || Ty->isEnumeralType()) {
    return false;
  }
  const clang::QualType Canon = Ty->getCanonicalTypeInternal();
  if (llvm::isa<clang::BitIntType>(Canon)) {
    return true;
  }
  const auto *BT = llvm::dyn_cast<clang::BuiltinType>(Canon);
  if (BT == nullptr) {
    return false;
  }
  switch (BT->getKind()) {
  // TB.makeSigned 支持的 unsigned BuiltinType。
  case clang::BuiltinType::WChar_U:
  case clang::BuiltinType::Char_U:
  case clang::BuiltinType::UChar:
  case clang::BuiltinType::UShort:
  case clang::BuiltinType::UInt:
  case clang::BuiltinType::ULong:
  case clang::BuiltinType::ULongLong:
  case clang::BuiltinType::UInt128:
  // TB.makeUnsigned 支持的 signed BuiltinType。
  case clang::BuiltinType::WChar_S:
  case clang::BuiltinType::Char_S:
  case clang::BuiltinType::SChar:
  case clang::BuiltinType::Short:
  case clang::BuiltinType::Int:
  case clang::BuiltinType::Long:
  case clang::BuiltinType::LongLong:
  case clang::BuiltinType::Int128:
    return true;
  default:
    return false;
  }
}

clang::Expr *castSigned(clang::ASTContext &Ctx, TypeBuilder &TB,
                        clang::Expr *E) {
  if (E == nullptr) {
    return nullptr;
  }
  if (E->getType()->isUnsignedIntegerType() &&
      canFlipIntegerSignedness(E->getType())) {
    auto ty = TB.makeSigned(Ctx, E->getType());
    return createCStyleCastExpr(Ctx, ty, clang::VK_PRValue,
                                clang::CK_IntegralCast, E);
  }
  return E;
}
clang::Expr *castUnsigned(clang::ASTContext &Ctx, TypeBuilder &TB,
                          clang::Expr *E) {
  if (E == nullptr) {
    return nullptr;
  }
  if (E->getType()->isSignedIntegerType() &&
      canFlipIntegerSignedness(E->getType())) {
    auto ty = TB.makeUnsigned(Ctx, E->getType());
    return createCStyleCastExpr(Ctx, ty, clang::VK_PRValue,
                                clang::CK_IntegralCast, E);
  }
  return E;
}

clang::Expr *handleCmp(clang::ASTContext &Ctx, TypeBuilder &TB, ExprBuilder &EB,
                       llvm::CmpInst::Predicate OpCode, llvm::User *Result,
                       llvm::Value *Op0, llvm::Value *Op1) {
  clang::Expr *cmp;
  clang::Expr *lhs = EB.visitValue(Op0, Result, 0);
  clang::Expr *rhs = nullptr;
  // handle FCMP_FALSE and FCMP_TRUE case
  // TODO: return typedef TRUE and FALSE
  if (OpCode == llvm::CmpInst::FCMP_FALSE) {
    // create int 0
    return clang::IntegerLiteral::Create(Ctx, llvm::APInt(32, 0, false),
                                         Ctx.IntTy, clang::SourceLocation());
  } else if (OpCode == llvm::CmpInst::FCMP_TRUE) {
    return clang::IntegerLiteral::Create(Ctx, llvm::APInt(32, 1, false),
                                         Ctx.IntTy, clang::SourceLocation());
  }

  const bool IsFPPredicate = llvm::CmpInst::isFPPredicate(OpCode);
  clang::QualType FloatTy = Ctx.DoubleTy;
  if (IsFPPredicate && Op0 != nullptr &&
      Op0->getType()->isFloatingPointTy()) {
    clang::QualType Converted = TB.visitType(*Op0->getType());
    if (!Converted.isNull() && Converted->isFloatingType()) {
      FloatTy = Converted;
    }
  }
  auto EnsureFloating = [&](clang::Expr *E) -> clang::Expr * {
    if (E == nullptr || E->getType()->isFloatingType()) {
      return E;
    }
    return TB.checkCast(E, FloatTy);
  };
  if (IsFPPredicate) {
    lhs = EnsureFloating(lhs);
  }

  if (OpCode == llvm::CmpInst::FCMP_ORD ||
      OpCode == llvm::CmpInst::FCMP_UNO) {
    // ord: yields true if both operands are not a QNAN.
    // convert to op1 == op1 && op2 == op2.
    // uno: yields true if either operand is a QNAN.
    // convert to op1 != op1 || op2 != op2.
    // https://stackoverflow.com/a/570694/13798540
    // op1 != op1 can check if one number is NAN.
    // Specialize for case where op2 is Constant.
    assert(!llvm::isa<llvm::Constant>(Op0)); // because of inst combine.
    lhs = createBinaryOperator(
        Ctx, lhs, lhs,
        OpCode == llvm::CmpInst::FCMP_ORD ? clang::BO_EQ : clang::BO_NE,
        TB.getType(Result), clang::VK_PRValue);
    if (llvm::isa<llvm::Constant>(Op1)) {
      return lhs;
    } else {
      rhs = EB.visitValue(Op1, Result, 1);
      rhs = EnsureFloating(rhs);
      rhs = createBinaryOperator(Ctx, rhs, rhs, clang::BO_NE,
                                 TB.getType(Result), clang::VK_PRValue);
      cmp = createBinaryOperator(
          Ctx, lhs, rhs,
          OpCode == llvm::CmpInst::FCMP_ORD ? clang::BO_LAnd : clang::BO_LOr,
          TB.getType(Result), clang::VK_PRValue);
      return cmp;
    }
    // unreachable.
    llvm_unreachable(
        "CFGBuilder.visitCmpInst FCMP_ORD / FCMP_UNO: unreachable");
  }

  auto op = convertOp(OpCode);
  assert(op.has_value() && "CFGBuilder.visitCmpInst: unexpected predicate");
  Conversion cv = getSignedness(OpCode);
  rhs = EB.visitValue(Op1, Result, 1);

  if (IsFPPredicate) {
    rhs = EnsureFloating(rhs);
  } else if (llvm::CmpInst::isIntPredicate(OpCode)) {
    // 目标整型按 icmp 的符号性和 IR 操作数位宽（指针取指针宽度）选择。
    unsigned BitWidth = 0;
    if (Op0 != nullptr) {
      llvm::Type *OpTy = Op0->getType();
      if (OpTy->isPointerTy()) {
        BitWidth = TB.getPointerSizeInBits();
      } else if (OpTy->isIntegerTy()) {
        BitWidth = OpTy->getIntegerBitWidth();
      }
    }
    if (BitWidth == 0) {
      BitWidth = TB.getPointerSizeInBits();
    }
    const bool IsUnsigned = (cv == Unsigned);
    clang::QualType IntTy =
        Ctx.getIntTypeForBitwidth(BitWidth, IsUnsigned ? 0 : 1);
    if (IntTy.isNull()) {
      unsigned PtrWidth = TB.getPointerSizeInBits();
      IntTy = Ctx.getIntTypeForBitwidth(PtrWidth, IsUnsigned ? 0 : 1);
    }
    if (IntTy.isNull()) {
      IntTy = IsUnsigned ? Ctx.UnsignedLongTy : Ctx.LongTy;
    }
    if (lhs != nullptr && lhs->getType()->isFloatingType()) {
      lhs = TB.checkCast(lhs, IntTy);
    }
    if (rhs != nullptr && rhs->getType()->isFloatingType()) {
      rhs = TB.checkCast(rhs, IntTy);
    }
    if (cv == Signed) {
      lhs = castSigned(Ctx, TB, lhs);
      rhs = castSigned(Ctx, TB, rhs);
    } else if (cv == Unsigned) {
      lhs = castUnsigned(Ctx, TB, lhs);
      rhs = castUnsigned(Ctx, TB, rhs);
    }
    if (lhs == nullptr || rhs == nullptr) {
      return nullptr;
    }
    if (op == clang::BO_EQ || op == clang::BO_NE) {
      const bool LhsPtrLike = isPointerLikeExpr(Ctx, lhs);
      const bool RhsPtrLike = isPointerLikeExpr(Ctx, rhs);
      if (LhsPtrLike && RhsPtrLike) {
        clang::QualType LhsDecayed = getDecayedPointerLikeTy(Ctx, lhs);
        clang::QualType RhsDecayed = getDecayedPointerLikeTy(Ctx, rhs);
        const bool HasFuncPtr =
            isFunctionPointerTy(LhsDecayed) ||
            isFunctionPointerTy(RhsDecayed);
        if (HasFuncPtr) {
          clang::QualType UPtrTy = getPointerWidthIntTy(Ctx, TB, false);
          lhs = coerceExprToIntegerNoStrip(Ctx, lhs, UPtrTy);
          rhs = coerceExprToIntegerNoStrip(Ctx, rhs, UPtrTy);
        } else {
          clang::QualType LhsPointee = LhsDecayed->getPointeeType();
          clang::QualType RhsPointee = RhsDecayed->getPointeeType();
          const bool HasVoid =
              LhsPointee->isVoidType() || RhsPointee->isVoidType();
          const bool SamePointee = Ctx.hasSameType(
              Ctx.getCanonicalType(LhsPointee),
              Ctx.getCanonicalType(RhsPointee));
          if (!HasVoid && !SamePointee) {
            const bool HasVolatile =
                LhsPointee.isVolatileQualified() ||
                RhsPointee.isVolatileQualified();
            clang::QualType TargetPointee = Ctx.VoidTy.withConst();
            if (HasVolatile) {
              TargetPointee = TargetPointee.withVolatile();
            }
            clang::QualType TargetTy = Ctx.getPointerType(TargetPointee);
            lhs = createCStyleCastNoStrip(
                Ctx, TargetTy, clang::VK_PRValue, clang::CK_BitCast,
                decayArrayOrFunctionExpr(Ctx, lhs));
            rhs = createCStyleCastNoStrip(
                Ctx, TargetTy, clang::VK_PRValue, clang::CK_BitCast,
                decayArrayOrFunctionExpr(Ctx, rhs));
          }
        }
      } else {
        // ensure both pointer type or integer type, for eq and ne.
        if (lhs->getType()->isAnyPointerType() &&
            !rhs->getType()->isAnyPointerType()) {
          rhs = TB.checkCast(rhs, lhs->getType());
        }
        if (!lhs->getType()->isAnyPointerType() &&
            rhs->getType()->isAnyPointerType()) {
          lhs = TB.checkCast(lhs, rhs->getType());
        }
      }
    } else {
      auto IsPointerLike = [](const clang::Expr *E) {
        clang::QualType QT = E->getType();
        return !QT.isNull() &&
               (QT->isAnyPointerType() || QT->isArrayType() ||
                QT->isFunctionType());
      };
      auto IsArithmeticComparable = [](const clang::Expr *E) {
        clang::QualType QT = E->getType();
        return !QT.isNull() &&
               (QT->isArithmeticType() || QT->isEnumeralType());
      };
      const bool LhsPointerLike = IsPointerLike(lhs);
      const bool RhsPointerLike = IsPointerLike(rhs);
      if (LhsPointerLike && RhsPointerLike) {
        clang::QualType LhsDecayed = getDecayedPointerLikeTy(Ctx, lhs);
        clang::QualType RhsDecayed = getDecayedPointerLikeTy(Ctx, rhs);
        const bool HasFuncPtr =
            isFunctionPointerTy(LhsDecayed) ||
            isFunctionPointerTy(RhsDecayed);
        if (HasFuncPtr) {
          lhs = coerceExprToIntegerNoStrip(Ctx, lhs, IntTy);
          rhs = coerceExprToIntegerNoStrip(Ctx, rhs, IntTy);
        } else {
          clang::QualType LhsPointee = LhsDecayed->getPointeeType();
          clang::QualType RhsPointee = RhsDecayed->getPointeeType();
          const bool HasVoid =
              LhsPointee->isVoidType() || RhsPointee->isVoidType();
          const bool HasIncomplete =
              LhsPointee->isIncompleteType() ||
              RhsPointee->isIncompleteType();
          const bool HasVolatile =
              LhsPointee.isVolatileQualified() ||
              RhsPointee.isVolatileQualified();
          const bool SameCanon = Ctx.hasSameType(
              LhsDecayed.getUnqualifiedType(),
              RhsDecayed.getUnqualifiedType());
          if (!(SameCanon && !HasVoid && !HasIncomplete)) {
            clang::QualType TargetPointee = Ctx.CharTy.withConst();
            if (HasVolatile) {
              TargetPointee = TargetPointee.withVolatile();
            }
            clang::QualType TargetTy = Ctx.getPointerType(TargetPointee);
            lhs = createCStyleCastNoStrip(
                Ctx, TargetTy, clang::VK_PRValue, clang::CK_BitCast,
                decayArrayOrFunctionExpr(Ctx, lhs));
            rhs = createCStyleCastNoStrip(
                Ctx, TargetTy, clang::VK_PRValue, clang::CK_BitCast,
                decayArrayOrFunctionExpr(Ctx, rhs));
          }
        }
      } else if (LhsPointerLike || RhsPointerLike ||
                 !IsArithmeticComparable(lhs) ||
                 !IsArithmeticComparable(rhs)) {
        // 关系比较不允许指针与非指针（或非算术类型）混比：双侧统一转为
        // 按 icmp 符号性选出的整型，保持原始位语义。
        lhs = coerceExprToInteger(Ctx, lhs, IntTy);
        rhs = coerceExprToInteger(Ctx, rhs, IntTy);
      }
    }
  }
  cmp = createBinaryOperator(Ctx, lhs, rhs, *op, TB.getType(Result),
                             clang::VK_PRValue);
  return cmp;
}

clang::Expr *handleBinary(clang::ASTContext &Ctx, ExprBuilder &EB,
                          TypeBuilder &TB, llvm::Instruction::BinaryOps OpCode,
                          llvm::User &Result, llvm::Value *L, llvm::Value *R,
                          std::map<clang::Decl *, StructInfo> *StructInfos,
                          QualType ExpectedTy) {
  auto op = convertOp(OpCode);
  assert(op.has_value() && "CFGBuilder.visitBinaryOperator: unexpected op type");
  Conversion cv = getSignedness(OpCode);
  if (ExpectedTy.isNull()) {
    ExpectedTy = TB.getType(&Result);
  }
  const bool ExpectedIsInteger =
      !ExpectedTy.isNull() && ExpectedTy->isIntegerType();
  const llvm::Type *ResultIRTy = Result.getType();
  const bool ResultIsInteger =
      ResultIRTy != nullptr && ResultIRTy->isIntegerTy();
  const unsigned IRBits =
      ResultIsInteger ? ResultIRTy->getIntegerBitWidth() : 0;

  // Mode 1b: frozen IR fallback for
  //   sub iN (trunc iM %p to iN), (trunc iM %q to iN)
  // where %p/%q are pointer-width integers recovered as pointers.  Rebuild the
  // difference in pointer-width unsigned arithmetic so the emitted C does not
  // cast a pointer directly to a narrow integer type (`(int)p - (int)q`).
  // Detect this before visiting L/R so the narrow `trunc` expressions are not
  // materialized just to be discarded.
  if (OpCode == llvm::Instruction::Sub && ExpectedIsInteger &&
      ResultIsInteger && IRBits > 1) {
    auto *SubInst = llvm::dyn_cast<llvm::Instruction>(&Result);
    auto *LTrunc = llvm::dyn_cast_or_null<llvm::TruncInst>(L);
    auto *RTrunc = llvm::dyn_cast_or_null<llvm::TruncInst>(R);
    if (SubInst != nullptr && LTrunc != nullptr && RTrunc != nullptr &&
        LTrunc != RTrunc && LTrunc->hasOneUse() && RTrunc->hasOneUse() &&
        LTrunc->getParent() == SubInst->getParent() &&
        RTrunc->getParent() == SubInst->getParent() &&
        LTrunc->getType()->isIntegerTy(IRBits) &&
        RTrunc->getType()->isIntegerTy(IRBits)) {
      const unsigned PtrBits = TB.getPointerSizeInBits();
      llvm::Value *P = LTrunc->getOperand(0);
      llvm::Value *Q = RTrunc->getOperand(0);
      const bool PtrWidthInts =
          P != nullptr && Q != nullptr &&
          P->getType()->isIntegerTy(PtrBits) &&
          Q->getType()->isIntegerTy(PtrBits);
      if (PtrWidthInts &&
          isSafeToRevisitPointerDiffSource(P) &&
          isSafeToRevisitPointerDiffSource(Q)) {
        // Type queries and expression construction must use the real use-site
        // keys (P used by LTrunc, Q used by RTrunc), never (Result, 0/1).
        clang::QualType PTy = TB.getType(getExtValuePtr(P, LTrunc, 0));
        clang::QualType QTy = TB.getType(getExtValuePtr(Q, RTrunc, 0));
        if (isPointerLikeQualType(PTy) && isPointerLikeQualType(QTy)) {
          clang::Expr *PExpr = EB.visitValue(P, LTrunc, 0);
          clang::Expr *QExpr = EB.visitValue(Q, RTrunc, 0);
          if (PExpr != nullptr && QExpr != nullptr) {
            clang::QualType PtrIntTy =
                getPointerWidthUnsignedIntTy(Ctx, TB);
            PExpr = TB.checkCast(PExpr, PtrIntTy);
            QExpr = TB.checkCast(QExpr, PtrIntTy);
            clang::Expr *diff =
                createBinaryOperator(Ctx, PExpr, QExpr, clang::BO_Sub,
                                     PtrIntTy, clang::VK_PRValue);
            if (IRBits < PtrBits) {
              clang::QualType TruncTy = getUnsignedIntTypeForBitwidth(
                  Ctx, TB, IRBits, Result.getType());
              if (!TruncTy.isNull()) {
                clang::Expr *TruncDiff =
                    truncatePointerDiffExpr(Ctx, diff, TruncTy);
                return TB.checkCast(TruncDiff, ExpectedTy);
              }
            }
            return TB.checkCast(diff, ExpectedTy);
          }
        }
      }
    }
  }

  // insert conversion if needed
  clang::Expr *lhs = EB.visitValue(L, &Result, 0);
  clang::Expr *rhs = EB.visitValue(R, &Result, 1);

  // If it is add or sub with ptr, handle it like a gep
  if (OpCode == llvm::Instruction::Add || OpCode == llvm::Instruction::Sub) {
    // Check if it is ptr/array + number or ptr/array - number
    if (OpCode == llvm::Instruction::Add && lhs->getType()->isIntegerType() &&
        (rhs->getType()->isPointerType() || rhs->getType()->isArrayType())) {
      std::swap(L, R);
      std::swap(lhs, rhs);
    }
    if ((lhs->getType()->isPointerType() || lhs->getType()->isArrayType()) &&
        rhs->getType()->isIntegerType()) {
      return TB.ptrAdd(lhs, rhs);
    }
  }

  // handle logical and/or
  if (*op == clang::BO_And && Result.getType()->isIntegerTy(1)) {
    op = clang::BO_LAnd;
  }
  if (*op == clang::BO_Or && Result.getType()->isIntegerTy(1)) {
    op = clang::BO_LOr;
  }

  auto ArithTy = ExpectedTy;
  bool TruncatePtrDiff = false;
  clang::QualType PtrDiffTruncTy;
  bool IsFloatOp = OpCode == llvm::Instruction::FAdd ||
                   OpCode == llvm::Instruction::FSub ||
                   OpCode == llvm::Instruction::FMul ||
                   OpCode == llvm::Instruction::FDiv ||
                   OpCode == llvm::Instruction::FRem;
  if (IsFloatOp) {
    if (!ArithTy->isFloatingType()) {
      // 恢复类型不是浮点（指针/数组等）时按 IR 结果类型做浮点运算，
      // 否则操作数会被强转成指针再做浮点运算，生成非法 C。
      auto ResTy = TB.visitType(*Result.getType());
      ArithTy = ResTy->isFloatingType() ? ResTy : Ctx.DoubleTy;
    }
  } else if (OpCode == llvm::Instruction::Sub && ExpectedIsInteger &&
             ResultIsInteger && IRBits > 1 &&
             isPointerLikeQualType(lhs->getType()) &&
             isPointerLikeQualType(rhs->getType())) {
    // Mode 1a: `sub i64 %p, %q` where both operands are recovered pointers and
    // the result is expected to be an integer.  Subtract in pointer-width
    // unsigned arithmetic and cast the result to ExpectedTy; casting the
    // pointers directly to a narrow type would trigger
    // -Wpointer-to-int-cast and truncate before the subtraction.
    ArithTy = getPointerWidthUnsignedIntTy(Ctx, TB);
    if (IRBits < TB.getPointerSizeInBits()) {
      TruncatePtrDiff = true;
      PtrDiffTruncTy =
          getUnsignedIntTypeForBitwidth(Ctx, TB, IRBits, Result.getType());
    }
  } else if (!ArithTy->isIntegralOrEnumerationType() &&
             !ArithTy->isBooleanType()) {
    // 指针、数组（checkCast 会把它衰变到指针）等非整型结果不能直接做
    // 位运算/移位/乘除模，也不能做双指针加减：C 里全是非法表达式。
    // 例如 i24/i56 的恢复类型经 lowerIntegerFallback 降级为 char[3]/
    // char[7] 时，原先只判 isPointerType() 会漏掉数组，于是操作数被
    // 强转成 char* 后再 &/|/>>，生成 `(char *)x >> (char *)8`。
    // 改成在同指针宽度的无符号整型上运算，下面 checkCast 再把结果
    // 转回 ExpectedTy。合法的 ptr+int / int+ptr 已在上面提前走 ptrAdd。
    const unsigned PtrBits = TB.getPointerSizeInBits();
    bool ReplacedWithWideTy = false;
    if (ResultIsInteger && IRBits > PtrBits) {
      clang::QualType WideTy = Ctx.getIntTypeForBitwidth(IRBits, /*Signed=*/0);
      if (WideTy.isNull() && Ctx.getTargetInfo().hasBitIntType() &&
          IRBits <= Ctx.getTargetInfo().getMaxBitIntWidth()) {
        WideTy = Ctx.getBitIntType(/*Unsigned=*/true, IRBits);
      }
      if (!WideTy.isNull() && WideTy->isIntegralOrEnumerationType()) {
        ArithTy = WideTy;
        ReplacedWithWideTy = true;
      }
    }
    if (!ReplacedWithWideTy) {
      ArithTy = Ctx.getIntTypeForBitwidth(PtrBits, 0);
      if (ArithTy.isNull()) {
        ArithTy = Ctx.getIntTypeForBitwidth(64, 0);
      }
    }
  }
  // 符号性必须在 checkCast 之后仍然保留：AShr/SDiv/SRem 需要 signed 操作数，
  // LShr/UDiv/URem 需要 unsigned 操作数。若两边都 checkCast 到同一个
  // ArithTy，ExpectedTy 的符号性会把前面 castSigned/castUnsigned 的效果覆盖
  // 掉（例如 unsigned ExpectedTy 下 AShr 退化成逻辑右移）。因此基于
  // ArithTy 分别计算左右操作数的目标类型，再各自 checkCast。
  clang::QualType LhsArithTy = ArithTy;
  clang::QualType RhsArithTy = ArithTy;
  if (!IsFloatOp) {
    const bool LhsCanFlip =
        !LhsArithTy->isBooleanType() && !LhsArithTy->isEnumeralType() &&
        canFlipIntegerSignedness(LhsArithTy);
    const bool RhsCanFlip =
        !RhsArithTy->isBooleanType() && !RhsArithTy->isEnumeralType() &&
        canFlipIntegerSignedness(RhsArithTy);
    if ((cv == Signed || cv == Arithmetic) && LhsCanFlip &&
        LhsArithTy->isUnsignedIntegerType()) {
      LhsArithTy = TB.makeSigned(Ctx, LhsArithTy);
    } else if ((cv == Unsigned || cv == Logical) && LhsCanFlip &&
               LhsArithTy->isSignedIntegerType()) {
      LhsArithTy = TB.makeUnsigned(Ctx, LhsArithTy);
    }
    if (cv == Signed && RhsCanFlip && RhsArithTy->isUnsignedIntegerType()) {
      RhsArithTy = TB.makeSigned(Ctx, RhsArithTy);
    } else if (cv == Unsigned && RhsCanFlip &&
               RhsArithTy->isSignedIntegerType()) {
      RhsArithTy = TB.makeUnsigned(Ctx, RhsArithTy);
    }
    if (OpCode == llvm::Instruction::Shl && LhsCanFlip &&
        LhsArithTy->isSignedIntegerType()) {
      // LLVM shl shifts bit patterns; a signed C left shift of a negative
      // value is UB and triggers -Wshift-negative-value. Shift an unsigned
      // copy instead; the final checkCast restores the result type.
      LhsArithTy = TB.makeUnsigned(Ctx, LhsArithTy);
    }
  }
  lhs = TB.checkCast(lhs, LhsArithTy);
  rhs = TB.checkCast(rhs, RhsArithTy);
  // for normal arithmetic addition, use lhs's type.
  clang::Expr *binop = createBinaryOperator(Ctx, lhs, rhs, *op,
                                            lhs->getType(), clang::VK_PRValue);
  if (TruncatePtrDiff && !PtrDiffTruncTy.isNull()) {
    clang::Expr *TruncDiff =
        truncatePointerDiffExpr(Ctx, binop, PtrDiffTruncTy);
    binop = TB.checkCast(TruncDiff, ExpectedTy);
  } else {
    binop = TB.checkCast(binop, ExpectedTy);
  }
  return binop;
}

} // namespace notdec::llvm2c
