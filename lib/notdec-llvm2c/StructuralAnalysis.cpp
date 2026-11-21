#include <cassert>
#include <algorithm>
#include <cctype>
#include <clang/Sema/Ownership.h>
#include <cstddef>
#include <cstdlib>
#include <limits>
#include <llvm/IR/Instruction.h>
#include <map>
#include <memory>
#include <optional>
#include <set>
#include <string>
#include <utility>

#include "llvm/ADT/PostOrderIterator.h"
#include "llvm/Analysis/MemoryDependenceAnalysis.h"
#include "llvm/Analysis/MemorySSA.h"
#include <llvm/ADT/APInt.h>
#include <llvm/ADT/ArrayRef.h>
#include <llvm/ADT/SmallVector.h>
#include <llvm/ADT/StringRef.h>
#include <llvm/ADT/Twine.h>
#include <llvm/IR/Argument.h>
#include <llvm/IR/BasicBlock.h>
#include <llvm/IR/CFG.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/GlobalObject.h>
#include <llvm/IR/GlobalValue.h>
#include <llvm/IR/InstrTypes.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/Intrinsics.h>
#include <llvm/IR/LLVMContext.h>
#include <llvm/IR/Operator.h>
#include <llvm/IR/Type.h>
#include <llvm/IR/Use.h>
#include <llvm/IR/Value.h>
#include <llvm/IR/Verifier.h>
#include <llvm/Support/Casting.h>
#include <llvm/Support/raw_ostream.h>
#include <llvm/Transforms/Scalar/GVN.h>

#include <clang/AST/ASTContext.h>
#include <clang/AST/Comment.h>
#include <clang/AST/Decl.h>
#include <clang/AST/Expr.h>
#include <clang/AST/ExprCXX.h>
#include <clang/AST/OperationKinds.h>
#include <clang/AST/PrettyPrinter.h>
#include <clang/AST/RawCommentList.h>
#include <clang/AST/Stmt.h>
#include <clang/AST/Type.h>
#include <clang/ASTMatchers/ASTMatchFinder.h>
#include <clang/ASTMatchers/ASTMatchers.h>
#include <clang/Analysis/CFG.h>
#include <clang/Basic/LLVM.h>
#include <clang/Basic/LangOptions.h>
#include <clang/Basic/SourceLocation.h>
#include <clang/Basic/Specifiers.h>
#include <clang/Basic/TokenKinds.h>
#include <clang/Frontend/ASTUnit.h>
#include <clang/Tooling/Transformer/RewriteRule.h>
#include <variant>
#include <vector>

#include "ASTManager.h"
#include "ASTPrinter/DeclPrinter.h"
#include "notdec-backends/Core/HType.h"
#include "notdec-backends/Core/Utils.h"
#include "TypeManager.h"
#include "notdec-backends/Core/ValueUseAnalysis.h"
#include "notdec-backends/Structuring/StructurerRegistry.h"
#include "notdec-llvm2c/CFG.h"
#include "notdec-llvm2c/CompoundConditionBuilder.h"
#include "notdec-llvm2c/GotoFallback.h"
#include "notdec-llvm2c/Interface.h"
#include "notdec-llvm2c/StructuralAnalysis.h"
#include "notdec-llvm2c/StructuringDriver.h"
#include "notdec-llvm2c/Utils.h"

#define DEBUG_TYPE "structural-analysis"

namespace notdec::llvm2c {

static constexpr llvm::StringLiteral kValueCTypesFile = "ValueCTypes.txt";

static std::string escapeName(std::string Name) {
  for (auto &c : Name) {
    if (!std::isalnum(c) && c != '_') {
      c = '_';
    }
  }
  return Name;
}

static std::string sharedValueName(llvm::Value &Val) {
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

// LLVM overflow intrinsics return {value, overflow}. Keep the value half as
// normal arithmetic, and model the overflow flag with a fake helper call. Other
// aggregate returns still need dedicated handling.
static std::optional<llvm::Instruction::BinaryOps>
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

static bool isHandledOverflowIntrinsic(const llvm::Function &F) {
  return overflowIntrinsicBinaryOp(F.getIntrinsicID()).has_value();
}

static llvm::StringRef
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

static std::optional<std::string>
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

static clang::FieldDecl *fieldAtIndex(llvm::StructType &StructTy,
                                      clang::QualType StructQTy,
                                      unsigned Index) {
  auto *RecordTy = StructQTy->getAs<clang::RecordType>();
  if (RecordTy == nullptr || Index >= StructTy.getNumElements()) {
    return nullptr;
  }
  auto Field = RecordTy->getDecl()->field_begin();
  std::advance(Field, Index);
  if (Field == RecordTy->getDecl()->field_end()) {
    return nullptr;
  }
  return *Field;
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

/// Handle the cast instruction. Shared by instruction visitor and expr
/// builder (for ConstantExpr operators).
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

  clang::Expr *expr =
      createCStyleCastExpr(Ctx, destTy, clang::VK_PRValue, ck, Val);
  return expr;
}

void CFGBuilder::visitInstruction(llvm::Instruction &I) {
  llvm::errs() << "Warning: CFGBuilder: Cannot handle: " << I << "\n";
  LLVM_DEBUG(std::abort());
}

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

void CFGBuilder::visitAllocaInst(llvm::AllocaInst &I) {
  // check if the instruction is in the entry block.
  if (isEntryLikeBlock(*I.getParent()) && !I.isArrayAllocation()) {
    // create a local variable
    auto II = FCtx.getIdentifierInfo(FCtx.getIdentifierNamer().getTempName(I));
    auto PTy = FCtx.getTypeBuilder().getType(&I);

    // for array type, we do not need to get pointee type.
    auto VDTy = toLValueType(
        Ctx, PTy->getPointeeType().isNull() ? PTy : PTy->getPointeeType());

    if (VDTy->isVoidType()) {
      // 恢复类型只到 void* 时，退回 IR 的分配类型；两者都不可表达就退到 char，
      // 至少能打印出合法声明，而不是 `void temp_0;`。
      VDTy = FCtx.getTypeBuilder().visitType(*I.getAllocatedType());
      if (VDTy->isVoidType()) {
        VDTy = Ctx.CharTy;
      }
      FCtx.getSAContext().getDiagnostics().note(
          FCtx.getFunction().getName(), llvmObjToString(&I),
          "alloca with unknown pointee type lowered to a byte buffer");
    }

    // TODO: ensure that type size is the same to ensure semantic.
    clang::VarDecl *VD = clang::VarDecl::Create(
        Ctx, FCtx.getFunctionDecl(), clang::SourceLocation(),
        clang::SourceLocation(), II, VDTy, nullptr, clang::SC_None);

    // Create a decl statement.
    clang::DeclStmt *DS = new (Ctx)
        clang::DeclStmt(clang::DeclGroupRef(VD), clang::SourceLocation(),
                        clang::SourceLocation());
    VarDecls.push_back(DS);
    FCtx.getFunctionDecl()->addDecl(VD);
    // When alloca is referenced, it refers to the address of the DeclRefExpr
    auto addr = addrOf(Ctx, makeDeclRefExpr(VD));
    FCtx.addMapping(&I, *addr);
  } else {
    auto *FD = FCtx.getSAContext().getIntrinsic("alloca");
    if (I.isArrayAllocation()) {
      // `alloca T, N`: the operand is the element count while C alloca() takes
      // a byte size.  The legacy wasm2llvm shape was `alloca i8, N`; clang also
      // emits typed VLAs (`alloca i32, i64 25`), so scale by the element size
      // instead of requiring i8.
      auto Arg = EB.visitValue(I.getOperand(0), &I, 0);
      QualType SizeTy = FD->getParamDecl(0)->getType();
      Arg = getTypeBuilder().checkCast(Arg, SizeTy);
      auto AT = I.getAllocatedType();
      auto &DL = I.getModule()->getDataLayout();
      assert(AT->isSized() && "alloca: allocated type must be sized");
      const uint64_t ElemSize = DL.getTypeAllocSize(AT).getFixedValue();
      if (ElemSize != 1) {
        auto *SizeLit = clang::IntegerLiteral::Create(
            Ctx, llvm::APInt(Ctx.getTypeSize(SizeTy), ElemSize), SizeTy,
            clang::SourceLocation());
        Arg = clang::BinaryOperator::Create(
            Ctx, Arg, SizeLit, clang::BO_Mul, SizeTy, clang::VK_PRValue,
            clang::OK_Ordinary, clang::SourceLocation(),
            clang::FPOptionsOverride());
      }
      clang::Expr *CallArgStorage[] = {Arg};
      llvm::ArrayRef<clang::Expr *> CallArgs(CallArgStorage);
      auto Call = clang::CallExpr::Create(
          Ctx, makeDeclRefExpr(FD), CallArgs, FD->getReturnType(),
          clang::VK_PRValue, clang::SourceLocation(),
          clang::FPOptionsOverride());
      addExprOrStmt(I, *Call);
    } else {
      auto AT = I.getAllocatedType();
      auto &DL = I.getModule()->getDataLayout();
      assert(AT->isSized() && DL.getTypeAllocSize(AT).getFixedValue() != 0);

      auto PTy = FD->getParamDecl(0)->getType();
      auto Size = llvm::APInt(Ctx.getTypeSize(PTy),
                              DL.getTypeAllocSize(AT).getFixedValue());
      auto Arg = clang::IntegerLiteral::Create(Ctx, Size, PTy,
                                               clang::SourceLocation());
      clang::Expr *CallArgStorage[] = {Arg};
      llvm::ArrayRef<clang::Expr *> CallArgs(CallArgStorage);
      auto Call = clang::CallExpr::Create(
          Ctx, makeDeclRefExpr(FD), CallArgs, FD->getReturnType(),
          clang::VK_PRValue, clang::SourceLocation(),
          clang::FPOptionsOverride());
      addExprOrStmt(I, *Call);
    }
  }
}

namespace {

// GEP 的结构化索引遍历。
//
// 设计原因：以前这里只按"恢复出来的 clang 类型"walk 索引列表，遇到形状不一致
// 就 abort。但恢复类型只是 IR 的更好读表达，不是布局真值；clang -O2 的 IR 里
// 指针元素、标量元素、多级聚合索引都会让形状对不上。现在遍历时并行跟踪 IR
// 类型和 clang 类型，每一步都比较步长/元素大小：两边一致才走结构形式
// （p->field / p[i]），不一致就返回 nullptr 交给字节偏移兜底。
//
// 返回 nullptr 时设置 Why 说明原因，供诊断使用。
clang::Expr *tryStructuralGEP(clang::ASTContext &Ctx, TypeBuilder &TB,
                              clang::Expr *Val, llvm::GEPOperator &I,
                              llvm::ArrayRef<clang::Expr *> Indexes,
                              std::string &Why) {
  const llvm::DataLayout &DL = TB.DL;
  const clang::Type *Ty = Val->getType().getTypePtr();
  llvm::Type *IRTy = I.getSourceElementType();

  auto ClangSize = [&](clang::QualType T) -> std::optional<int64_t> {
    auto R = expectedToOptional(TB.getTypeSizeInChars(T));
    return R;
  };
  auto IRSize = [&](llvm::Type *T) -> std::optional<int64_t> {
    if (T == nullptr || !T->isSized()) {
      return std::nullopt;
    }
    return static_cast<int64_t>(DL.getTypeAllocSize(T).getFixedValue());
  };
  auto IsZeroIndex = [](clang::Expr *Index) {
    if (Index == nullptr) {
      return true;
    }
    auto *IL = llvm::dyn_cast<clang::IntegerLiteral>(Index);
    return IL != nullptr && IL->getValue().isZero();
  };

  for (unsigned i = 0; i < Indexes.size(); i++) {
    clang::Expr *Index = Indexes[i];
    if (i == 0) {
      // 第 0 个索引按 SourceElementType 的整个对象大小步进。
      auto *PointerTy = Ty->getAs<clang::PointerType>();
      if (PointerTy == nullptr) {
        Why = "base expression is not a pointer";
        return nullptr;
      }
      auto PointeeTy = PointerTy->getPointeeType();
      auto CTSize = ClangSize(PointeeTy);
      auto IRStep = IRSize(IRTy);
      if (!CTSize || !IRStep || *CTSize != *IRStep) {
        Why = "pointer step size does not match the GEP source element type";
        return nullptr;
      }
      Ty = PointeeTy.getTypePtr();
      if (IsZeroIndex(Index)) {
        Val = deref(Ctx, Val);
      } else {
        Val = createBinaryOperator(Ctx, Val, Index, clang::BO_Add,
                                   Val->getType(), clang::VK_LValue);
        Val = deref(Ctx, Val);
      }
      continue;
    }

    if (auto *ArrayTy = Ty->getAsArrayTypeUnsafe()) {
      auto *IRArray = llvm::dyn_cast<llvm::ArrayType>(IRTy);
      auto *IRVector = llvm::dyn_cast<llvm::VectorType>(IRTy);
      auto IRStep = IRArray != nullptr
                        ? IRSize(IRArray->getElementType())
                        : (IRVector != nullptr
                               ? IRSize(llvm::cast<llvm::VectorType>(IRTy)
                                            ->getElementType())
                               : std::nullopt);
      auto CTSize = ClangSize(ArrayTy->getElementType());
      if (!IRStep || !CTSize || *CTSize != *IRStep) {
        Why = "array element size does not match the GEP element type";
        return nullptr;
      }
      Ty = ArrayTy->getElementType().getTypePtr();
      IRTy = IRArray != nullptr ? IRArray->getElementType()
                                : llvm::cast<llvm::VectorType>(IRTy)
                                      ->getElementType();
      Val = new (Ctx) clang::ArraySubscriptExpr(
          addParenthesis<ArraySubscriptExpr>(Ctx, Val, false), Index,
          ArrayTy->getElementType(), clang::VK_LValue, clang::OK_Ordinary,
          clang::SourceLocation());
      continue;
    }

    if (auto *RecordTy = Ty->getAs<clang::RecordType>()) {
      auto *IRStruct = llvm::dyn_cast<llvm::StructType>(IRTy);
      auto *IL = llvm::dyn_cast_or_null<clang::IntegerLiteral>(Index);
      if (IRStruct == nullptr || IL == nullptr) {
        // 结构体字段索引必须是常量；IR 保证这一点，不满足说明两边类型已经
        // 走到不同的分支上了。
        Why = "struct field access is not a constant index";
        return nullptr;
      }
      const uint64_t IndexNum = IL->getValue().getZExtValue();
      clang::RecordDecl *Decl = RecordTy->getDecl();
      Decl = Decl->getDefinition() != nullptr ? Decl->getDefinition() : Decl;
      if (IndexNum >= Decl->getNumFields() ||
          IndexNum >= IRStruct->getNumElements()) {
        Why = "struct field index is out of range";
        return nullptr;
      }
      clang::FieldDecl *TargetField = nullptr;
      auto FieldIt = Decl->field_begin();
      std::advance(FieldIt, IndexNum);
      TargetField = *FieldIt;
      if (TargetField == nullptr) {
        Why = "struct field index does not resolve to a field";
        return nullptr;
      }
      auto CTSize = ClangSize(TargetField->getType());
      auto IRStep = IRSize(IRStruct->getElementType(IndexNum));
      if (!CTSize || !IRStep || *CTSize != *IRStep) {
        Why = "struct field size does not match the GEP field type";
        return nullptr;
      }
      Val = createMemberExpr(Ctx, Val, TargetField);
      Ty = TargetField->getType().getTypePtr();
      IRTy = IRStruct->getElementType(IndexNum);
      continue;
    }

    Why = "index applied to a non-aggregate type";
    return nullptr;
  }
  // implicit addrOf at the end of GEP
  return addrOf(Ctx, Val);
}

// GEP 的字节偏移兜底形式：(T*)((char*)base + off)。
//
// 偏移按 IR 自己的类型和 DataLayout 计算：第一索引乘 SourceElementType 的
// alloc size，后续数组索引乘元素 size，结构体索引直接累加字段 offset。动态
// 索引用 i64 乘法物化。GEP 的语义本来就是字节偏移，所以这条路径与恢复类型
// 无关、永远可用。
clang::Expr *buildByteOffsetGEP(clang::ASTContext &Ctx, TypeBuilder &TB,
                                clang::Expr *Base, llvm::GEPOperator &I,
                                llvm::ArrayRef<clang::Expr *> Indexes) {
  const llvm::DataLayout &DL = TB.DL;
  llvm::Type *CurTy = I.getSourceElementType();
  int64_t ConstOff = 0;
  clang::Expr *DynOff = nullptr;

  clang::QualType PtrDiffTy = Ctx.getPointerDiffType();
  auto MakeOffsetLiteral = [&](int64_t Value) -> clang::Expr * {
    return clang::IntegerLiteral::Create(
        Ctx, llvm::APInt(64, static_cast<uint64_t>(Value), /*isSigned=*/true),
        PtrDiffTy, clang::SourceLocation());
  };
  auto WidenToPtrDiff = [&](clang::Expr *E) -> clang::Expr * {
    if (E == nullptr) {
      return nullptr;
    }
    if (Ctx.getTypeSize(E->getType()) == Ctx.getTypeSize(PtrDiffTy)) {
      return E;
    }
    return createCStyleCastExpr(Ctx, PtrDiffTy, clang::VK_PRValue,
                                clang::CK_IntegralCast, E);
  };
  auto Accumulate = [&](clang::Expr *Index, int64_t Stride) -> bool {
    if (Index == nullptr) {
      // 零索引由 visitValue 表示为 nullptr，常量部分已经在 ConstOff 里。
      return false;
    }
    clang::Expr *Widened = WidenToPtrDiff(Index);
    if (Widened == nullptr) {
      return false;
    }
    clang::Expr *Term =
        Stride == 1
            ? Widened
            : createBinaryOperator(Ctx, Widened, MakeOffsetLiteral(Stride),
                                   clang::BO_Mul, clang::QualType(PtrDiffTy),
                                   clang::VK_PRValue);
    DynOff = DynOff == nullptr
                 ? Term
                 : createBinaryOperator(Ctx, DynOff, Term, clang::BO_Add,
                                        clang::QualType(PtrDiffTy),
                                        clang::VK_PRValue);
    return true;
  };

  for (unsigned i = 0; i < I.getNumIndices(); ++i) {
    llvm::Value *IndexV = *(I.idx_begin() + i);
    auto *CI = llvm::dyn_cast<llvm::ConstantInt>(IndexV);
    clang::Expr *IndexE = i < Indexes.size() ? Indexes[i] : nullptr;

    if (i == 0) {
      if (!CurTy->isSized()) {
        return nullptr;
      }
      const int64_t Stride =
          static_cast<int64_t>(DL.getTypeAllocSize(CurTy).getFixedValue());
      if (CI != nullptr) {
        ConstOff += CI->getValue().getSExtValue() * Stride;
      } else if (!Accumulate(IndexE, Stride)) {
        return nullptr;
      }
      continue;
    }

    if (auto *AT = llvm::dyn_cast<llvm::ArrayType>(CurTy)) {
      const int64_t Stride = static_cast<int64_t>(
          DL.getTypeAllocSize(AT->getElementType()).getFixedValue());
      if (CI != nullptr) {
        ConstOff += CI->getValue().getSExtValue() * Stride;
      } else if (!Accumulate(IndexE, Stride)) {
        return nullptr;
      }
      CurTy = AT->getElementType();
      continue;
    }

    if (auto *VT = llvm::dyn_cast<llvm::FixedVectorType>(CurTy)) {
      const int64_t Stride = static_cast<int64_t>(
          DL.getTypeAllocSize(VT->getElementType()).getFixedValue());
      if (CI != nullptr) {
        ConstOff += CI->getValue().getSExtValue() * Stride;
      } else if (!Accumulate(IndexE, Stride)) {
        return nullptr;
      }
      CurTy = VT->getElementType();
      continue;
    }

    if (auto *ST = llvm::dyn_cast<llvm::StructType>(CurTy)) {
      if (CI == nullptr) {
        return nullptr;
      }
      const uint64_t IndexNum = CI->getValue().getZExtValue();
      if (IndexNum >= ST->getNumElements()) {
        return nullptr;
      }
      ConstOff += static_cast<int64_t>(
          DL.getStructLayout(ST)->getElementOffset(IndexNum));
      CurTy = ST->getElementType(IndexNum);
      continue;
    }

    return nullptr;
  }

  // 拼出 (char*)base + off。
  clang::QualType CharPtrTy = Ctx.getPointerType(Ctx.CharTy);
  clang::Expr *BasePtr = Base;
  if (!BasePtr->getType()->isPointerType()) {
    BasePtr = createCStyleCastExpr(Ctx, CharPtrTy, clang::VK_PRValue,
                                   clang::CK_IntegralToPointer, BasePtr);
  } else if (!Ctx.hasSameType(BasePtr->getType()->getPointeeType(),
                              Ctx.CharTy)) {
    // 必须显式转 char*：否则 `p + 8` 会按 p 的元素大小步进，语义就错了
    // （例如 struct* + 8 是 8 个结构体，不是 8 字节）。
    BasePtr = createCStyleCastExpr(Ctx, CharPtrTy, clang::VK_PRValue,
                                   clang::CK_BitCast, BasePtr);
  }

  clang::Expr *Offset = DynOff;
  if (ConstOff != 0) {
    clang::Expr *ConstExpr = MakeOffsetLiteral(ConstOff);
    Offset = Offset == nullptr
                 ? ConstExpr
                 : createBinaryOperator(Ctx, Offset, ConstExpr, clang::BO_Add,
                                        clang::QualType(PtrDiffTy),
                                        clang::VK_PRValue);
  }
  clang::Expr *Addr = BasePtr;
  if (Offset != nullptr) {
    Addr = createBinaryOperator(Ctx, BasePtr, Offset, clang::BO_Add,
                                clang::QualType(CharPtrTy), clang::VK_PRValue);
  }
  clang::QualType ResultTy = Ctx.getPointerType(
      TB.visitType(*I.getResultElementType()));
  return createCStyleCastExpr(Ctx, ResultTy, clang::VK_PRValue,
                              clang::CK_BitCast, Addr);
}

} // namespace

clang::Expr *TypeBuilder::ptrAdd(clang::Expr *Val, clang::Expr *Index) {
  if (CT) {
    return CT->handlePtrAdd(Val, Index);
  } else {
    // create cast to char* and add.
    auto CharPtrTy = Ctx.getPointerType(Ctx.CharTy);
    auto Casted = createCStyleCastExpr(Ctx, CharPtrTy, clang::VK_LValue,
                                       clang::CK_BitCast, Val);
    auto Add = createBinaryOperator(Ctx, Casted, Index, clang::BO_Add,
                                    CharPtrTy, clang::VK_LValue);
    return Add;
  }
}

std::vector<clang::Expr *> TypeBuilder::tryGepZero(clang::Expr *Val) {
  return CT->tryAddZero(Val);
}

clang::Expr *handleGEP(clang::ASTContext &Ctx, ExprBuilder &EB, TypeBuilder &TB,
                       llvm::GEPOperator &I, llvm::StringRef FunctionName) {
  clang::Expr *Val = EB.visitValue(I.getPointerOperand(), &I, 0);
  clang::QualType SourceTy = TB.visitType(*I.getSourceElementType());
  clang::QualType SourcePtrTy = Ctx.getPointerType(SourceTy);
  bool NeedCast = Val->getType()->isVoidPointerType();
  if (!NeedCast && Val->getType()->isPointerType()) {
    clang::QualType Pointee = Val->getType()->getPointeeType();
    // GEP carries its own source element type.  When the recovered AST type is
    // a different kind (type-punned global, union member, layout-equivalent
    // struct vs array), reinterpret first: otherwise the index walk below
    // follows the wrong layout, e.g. it rejects a dynamic index into what the
    // GEP knows is an array as a non-constant struct field index.
    NeedCast = !Pointee.isNull() &&
               (Pointee->isArrayType() != SourceTy->isArrayType() ||
                Pointee->isRecordType() != SourceTy->isRecordType() ||
                Pointee->isPointerType() != SourceTy->isPointerType() ||
                Pointee->isIntegerType() != SourceTy->isIntegerType());
  }
  if (NeedCast) {
    Val = createCStyleCastExpr(Ctx, SourcePtrTy, clang::VK_PRValue,
                               clang::CK_BitCast, Val);
  }
  llvm::SmallVector<clang::Expr *, 8> Indices;

  if (I.hasAllZeroIndices()) {
    return Val;
  }

  for (unsigned i = 0; i < I.getNumIndices(); i++) {
    llvm::Value *LIndex = *(I.idx_begin() + i);
    clang::Expr *Index = EB.visitValue(LIndex, &I, i + 1);
    Indices.push_back(Index);
  }

  // i8 GEP 是字节偏移语义（CanonicalizeGEPPass 产出的规范形式）。结构化 walk
  // 会把它当成"按恢复类型的元素步进"，步长完全可能不对，所以直接走字节路径。
  const bool IsByteGEP = I.getSourceElementType()->isIntegerTy(8) &&
                         I.getNumIndices() == 1 &&
                         llvm::cast<llvm::IntegerType>(I.getSourceElementType())
                                 ->getBitWidth() == 8;

  std::string Why;
  clang::Expr *Structural = IsByteGEP
                                ? nullptr
                                : tryStructuralGEP(Ctx, TB, Val, I, Indices, Why);
  if (Structural != nullptr) {
    return Structural;
  }

  clang::Expr *BytePath = buildByteOffsetGEP(Ctx, TB, Val, I, Indices);
  if (BytePath != nullptr) {
    if (!IsByteGEP && TB.getDiagnostics() != nullptr) {
      // 结构化访问不可用是常态（恢复类型和 IR 形状不一致），只在 strict 之下
      // 才值得当错误；这里记 note，交互流程里能数出有多少处退化成字节访问。
      TB.getDiagnostics()->note(FunctionName, llvmObjToString(&I),
                                std::string("GEP lowered to byte-offset "
                                            "arithmetic: ") +
                                    Why);
    }
    return BytePath;
  }

  if (TB.getDiagnostics() != nullptr) {
    TB.getDiagnostics()->error(
        FunctionName, llvmObjToString(&I),
        "GEP cannot be lowered to either structural or byte-offset form");
  }
  return Val;
}

void CFGBuilder::visitGetElementPtrInst(llvm::GetElementPtrInst &I) {
  addExprOrStmt(I, *handleGEP(Ctx, EB, getTypeBuilder(),
                              llvm::cast<llvm::GEPOperator>(I),
                              I.getFunction()->getName()));
}

void CFGBuilder::visitStoreInst(llvm::StoreInst &I) {
  // skip store undef value
  if (isa<llvm::UndefValue>(I.getValueOperand())) {
    llvm::errs() << "Skipping undef store! Probably uninitialized variable?: "
                 << I << "\n";
    return;
  }

  if (I.getPointerOperand()->getName() == "new_104204" && I.getValueOperand()->getName() == "new_104200") {
    llvm::errs() << "here";
  }

  // store = assign + deref left.
  clang::Expr *Val = EB.visitValue(I.getValueOperand(), &I, 0);
  clang::Expr *Ptr = EB.visitValue(I.getPointerOperand(), &I, 1);
  Ptr = getNoCast(Ptr);
  // implicit inttoptr
  if (!Ptr->getType()->isPointerType()) {
    Ptr = createCStyleCastExpr(
        Ctx, getTypeBuilder().visitType(*I.getPointerOperandType()),
        clang::VK_PRValue, clang::CastKind::CK_BitCast, Ptr);
  }
  // 1. 确定assign的类型
  clang::Expr *Val1 = Val;
  clang::Expr *Ptr1 = Ptr;
  // assign最终的类型。
  QualType Ty;
  llvm::Type *StoreTy = I.getValueOperand()->getType();
  std::optional<unsigned> StoreSize;

  // Aggregate store has no scalar bitwidth, so keep the recovered record type.
  if (StoreTy->isAggregateType()) {
    Ty = getTypeBuilder().visitType(*StoreTy);
  } else {
    StoreSize =
        getLLVMTypeSize(StoreTy, getTypeBuilder().getPointerSizeInBits());
  }

  if (StoreSize && *StoreSize == 1) {
    Ty = getBoolTy(Ctx);
  }

  // 2. 优先左边的类型
  if (Ty.isNull()) {
    // 获得左边指针+0可能的值，依次判断类型
    auto Vals2 = getTypeBuilder().tryAddZero(Ptr);
    Vals2.insert(Vals2.begin(), Ptr);
    for (auto V : Vals2) {
      assert(V->getType()->isPointerType());
      auto VTy = toLValueType(Ctx, V->getType());
      auto Pte = VTy->getPointeeType();
      // 检查类型是否符合store的大小
      if (Pte->isArrayType() || Pte->isRecordType()) {
        continue;
      }
      auto TS = expectedToOptional(getTypeBuilder().getTypeSize(Pte));
      if (StoreSize && TS && *TS == *StoreSize) {
        Ty = Pte;
        Ptr1 = V;
        break;
      }
    }
  }

  if (Ty.isNull()) {
    if (!Val1->getType()->isArrayType()) {
      auto TS =
          expectedToOptional(getTypeBuilder().getTypeSize(Val1->getType()));
      if (StoreSize && TS && *TS == *StoreSize) {
        Ty = Val1->getType();
      }
    }
  }

  // use simple int if the type is not found.
  if (Ty.isNull()) {
    FCtx.getSAContext().getDiagnostics().warning(
        FCtx.getFunction().getName(), llvmObjToString(&I),
        "no recovered type for store; falling back to the IR width");
    // 聚合 store 一定在前面拿到类型；走到这里说明恢复结果和 IR 宽度对不上。
    // release 下 assert 被编掉后再解引用空 optional 就是 UB，这里显式退化。
    if (!StoreSize) {
      StoreSize =
          getLLVMTypeSize(StoreTy, getTypeBuilder().getPointerSizeInBits());
    }
    if (StoreSize) {
      Ty = Ctx.getIntTypeForBitwidth(*StoreSize, true);
    }
    if (Ty.isNull()) {
      Ty = getTypeBuilder().visitType(*StoreTy);
    }
  }

  Ty = toLValueType(Ctx, Ty);
  Val1 = getTypeBuilder().checkCast(Val1, Ty);
  Ptr1 = getTypeBuilder().checkCast(Ptr1, Ctx.getPointerType(Ty));
  auto PtrD = deref(Ctx, Ptr1, false);

  // // if there is addrof, cast may be eliminated, we need to cast again.
  // PtrD = getTypeBuilder().checkCast(PtrD, Ty);
  clang::Expr *assign = createBinaryOperator(Ctx, PtrD, Val1, clang::BO_Assign,
                                             Ptr->getType(), clang::VK_LValue);
  addExprOrStmt(I, *assign);
}

void CFGBuilder::visitLoadInst(llvm::LoadInst &I) {
  clang::Expr *Ptr = EB.visitValue(I.getPointerOperand(), &I, 0);
  Ptr = getNoCast(Ptr);
  // implicit inttoptr
  if (!Ptr->getType()->isPointerType()) {
    Ptr = createCStyleCastExpr(
        Ctx, getTypeBuilder().visitType(*I.getPointerOperandType()),
        clang::VK_PRValue, clang::CastKind::CK_BitCast, Ptr);
  }

  clang::Expr *Ptr1 = Ptr;
  // load type
  QualType Ty;
  llvm::Type *LoadTy = I.getType();
  std::optional<unsigned> Size;

  // Aggregate load has no scalar bitwidth, so keep the recovered record type.
  if (LoadTy->isAggregateType()) {
    Ty = getTypeBuilder().visitType(*LoadTy);
  } else {
    Size = getLLVMTypeSize(LoadTy, getTypeBuilder().getPointerSizeInBits());
  }

  if (Size && *Size == 1) {
    Ty = getBoolTy(Ctx);
  }

  if (Ty.isNull()) {
    auto Vals2 = getTypeBuilder().tryAddZero(Ptr);
    Vals2.insert(Vals2.begin(), Ptr);
    for (auto V : Vals2) {
      assert(V->getType()->isPointerType());
      auto VTy = V->getType();
      // VTy = toLValueType(Ctx, VTy);
      auto Pte = VTy->getPointeeType();
      // 检查类型是否符合store的大小
      if (Pte->isArrayType() || Pte->isRecordType()) {
        continue;
      }
      auto TS = expectedToOptional(getTypeBuilder().getTypeSize(Pte));
      if (Size && TS && *TS == *Size) {
        Ty = Pte;
        Ptr1 = V;
        break;
      }
    }
  }

  if (Ty.isNull()) {
    FCtx.getSAContext().getDiagnostics().warning(
        FCtx.getFunction().getName(), llvmObjToString(&I),
        "no recovered type for load; falling back to the IR type");
    Ty = getTypeBuilder().visitType(*LoadTy);
  }

  assert(!Ty->isVoidType());
  Ptr1 = getTypeBuilder().checkCast(Ptr1, Ctx.getPointerType(Ty));
  Ptr1 = deref(Ctx, Ptr1, false);

  // TODO: 尝试重写Ptr1，确保其指针唯一。
  SimpleRewriter SR(Ctx);
  auto R = SR.TransformExpr(Ptr1);
  assert(!R.isInvalid());
  Ptr1 = R.get();
  assert(Ptr1 != nullptr);

  // 获取一个槽位用来放临时表达式
  auto Ind = allocateSlot();

  // 调用专用函数，暂存到Map同时，存储相关Info
  LoadExprCreater LEC(Ind, getFCtx(), *getBlk(), I, Ptr1, Ty);
  FCtx.addLoadExpr(I, Ptr1, LEC);

  // TODO然后去改addExprOrStmt里面加入语句的地方，都wrap起来。
  // addExprOrStmt(I, *Ptr1);
}

LoadExprCreater::LoadExprCreater(size_t Ind, SAFuncContext &FCtx, CFGBlock &Blk,
                                 llvm::LoadInst &Load, clang::Expr *E,
                                 QualType Ty)
    : FCtx(FCtx), Blk(Blk), Ind(Ind), Load(Load), E(E), Ty(Ty) {
  assert(Ind < Blk.size());
}

// Checks if this->Load can be moved before InsertLoc
bool LoadExprCreater::canClone(llvm::Instruction *InsertLoc) {
  if (&this->Load == InsertLoc) {
    return true;
  }
  if (this->Load.isVolatile()) {
    return false;
  }
  // 获得MemorySSA，然后分析
  auto &MSSAR =
      FCtx.getFAM().getResult<llvm::MemorySSAAnalysis>(FCtx.getFunction());
  auto &MSSA = MSSAR.getMSSA();
  auto &DT =
      FCtx.getFAM().getResult<llvm::DominatorTreeAnalysis>(FCtx.getFunction());
  // MSSA.ensureOptimizedUses();
  auto Walker = MSSA.getWalker();

  llvm::MemoryLocation Loc = llvm::MemoryLocation::get(&Load);

  llvm::MemoryUse *LoadMU = cast<llvm::MemoryUse>(MSSA.getMemoryAccess(&Load));
  llvm::MemoryAccess *UserMA = nullptr;
  // Because we insert before, we do not need to consider it.
  // auto UserMA1 = MSSA.getMemoryAccess(InsertLoc);
  // if (UserMA1 && !isa<llvm::MemoryUse>(UserMA1)) {
  //   UserMA = UserMA1;
  // }
  // Walk backward to find the most recent memory access (non-MemoryUse) in the
  // block. Because getClobberingMemoryAccess assert arg is not MemoryUse.
  llvm::BasicBlock *BB = InsertLoc->getParent();
  auto It = InsertLoc->getIterator();
  while (UserMA == nullptr) {
    while (It != BB->begin()) {
      --It;
      // if we met the load inst without any memory def in the middle.
      if (&*It == &this->Load) {
        return true;
      }
      auto UserMA1 = MSSA.getMemoryAccess(&*It);
      if (UserMA1 && !isa<llvm::MemoryUse>(UserMA1)) {
        UserMA = UserMA1;
      }
      if (UserMA)
        break;
    }
    // If still nullptr, get for the block (if any)
    if (!UserMA) {
      UserMA = MSSA.getMemoryAccess(BB);
    }
    // If still nullptr, get from only dominator
    if (!UserMA) {
      if (auto Pred = BB->getSinglePredecessor()) {
        BB = Pred;
        It = Pred->end();
        continue;
      }
    }
    // If still nullptr, walk to direct dominator
    if (!UserMA) {
      auto *BBNode = DT.getNode(BB);
      if (BBNode) {
        auto *IDomNode = BBNode->getIDom();
        if (IDomNode) {
          auto *ImmediateDominator = IDomNode->getBlock();
          BB = ImmediateDominator;
          It = ImmediateDominator->end();
          continue;
        }
      }
    }
    if (UserMA) {
      break;
    }
    if (UserMA == nullptr) {
      llvm::errs() << "Cannot find memory SSA for this inst!\n";
      MemorySSAAnnotatedWriter MSSAW(&MSSA);
      BB->getParent()->print(llvm::errs(), &MSSAW);
      llvm::errs() << "We are checking if " << this->Load
                   << " can be moved before " << *InsertLoc << "!\n";
    }
    assert(UserMA != nullptr);
  }
  // auto *UserMU = dyn_cast<llvm::MemoryUse>(UserMA);
  llvm::MemoryAccess *DefAtLoad = Walker->getClobberingMemoryAccess(LoadMU);
  llvm::MemoryAccess *DefAtUser =
      Walker->getClobberingMemoryAccess(UserMA, Loc);
  if (DefAtLoad == DefAtUser) {
    return true; // Good to reuse
  } else {
    return false; // Value updated! Cannot reuse.
  }
}

clang::Expr *LoadExprCreater::getSafeExpr() {
  if (Cached) {
    return Cached;
  }
  auto DRef = FCtx.cacheExpr(Load, E, Blk, Ty, Ind);
  this->Cached = DRef;
  return DRef;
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
  } else if (OpCode == llvm::CmpInst::FCMP_ORD ||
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
  if (cv == Signed) {
    lhs = castSigned(Ctx, TB, lhs);
  } else if (cv == Unsigned) {
    lhs = castUnsigned(Ctx, TB, lhs);
  }
  rhs = EB.visitValue(Op1, Result, 1);
  if (cv == Signed) {
    lhs = castSigned(Ctx, TB, lhs);
  } else if (cv == Unsigned) {
    lhs = castUnsigned(Ctx, TB, lhs);
  }
  // ensure both pointer type or integer type, for eq and ne.
  if (op == clang::BO_EQ || op == clang::BO_NE) {
    if (lhs->getType()->isAnyPointerType() &&
        !rhs->getType()->isAnyPointerType()) {
      rhs = TB.checkCast(rhs, lhs->getType());
    }
    if (!lhs->getType()->isAnyPointerType() &&
        rhs->getType()->isAnyPointerType()) {
      lhs = TB.checkCast(lhs, rhs->getType());
    }
  }
  cmp = createBinaryOperator(Ctx, lhs, rhs, *op, TB.getType(Result),
                             clang::VK_PRValue);
  return cmp;
}

void CFGBuilder::visitCmpInst(llvm::CmpInst &I) {
  auto cmp = handleCmp(Ctx, FCtx.getTypeBuilder(), EB, I.getPredicate(), &I,
                       I.getOperand(0), I.getOperand(1));
  addExprOrStmt(I, *cmp);
  return;
}

/// Get the signedness of the binary operator.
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

/// Convert the LLVM compare operator to Clang binary operator op.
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

/// Convert the LLVM binary operator to a Clang binary operator op.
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
    return clang::BO_Shl;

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

void CFGBuilder::visitCallInst(llvm::CallInst &I) {
  if (auto Target = I.getCalledFunction()) {
    if (Target->getName().starts_with("llvm.dbg") ||
        Target->getName().starts_with("llvm.lifetime") ||
        Target->getName().starts_with("llvm.assume")) {
      return;
    }
    if (isHandledOverflowIntrinsic(*Target)) {
      // The extractvalue users below turn the value/overflow parts into C.
      return;
    }
  }
  // See also:
  // https://github.com/llvm/llvm-project/blob/d8e5a0c42bd8796cce9caa53aacab88c7cb2a3eb/clang/lib/Analysis/BodyFarm.cpp#L245
  auto makeDefaultExpr = [&](llvm::Type *Ty) -> clang::Expr * {
    auto QTy = getTypeBuilder().visitType(*Ty);
    if (QTy.isNull() || QTy->isVoidType()) {
      return nullptr;
    }
    return new (Ctx) clang::ImplicitValueInitExpr(QTy.getNonReferenceType());
  };
  llvm::SmallVector<clang::Expr *, 16> Args(I.arg_size());
  for (unsigned i = 0; i < I.arg_size(); i++) {
    Args[i] = EB.visitValue(I.getArgOperand(i), &I, i);
    if (Args[i] == nullptr) {
      llvm::errs() << "Warning: failed to build call argument " << i
                   << ", using default value for: " << I << "\n";
      Args[i] = makeDefaultExpr(I.getArgOperand(i)->getType());
    }
  }
  llvm::Function *Callee = I.getCalledFunction();
  clang::QualType Ret;
  clang::Expr *FRef;
  clang::QualType FunctionType;
  if (Callee != nullptr) {
    auto FD = FCtx.getSAContext().getFunctionDecl(*Callee);
    if (FD == nullptr) {
      llvm::errs() << "Warning: missing function declaration for "
                   << Callee->getName() << ", declaring from IR type.\n";
      FD = FCtx.getSAContext().declareFunctionFromIR(*Callee);
    }
    if (FD == nullptr) {
      llvm::errs() << "Warning: failed to declare call target: " << I << "\n";
      if (auto *Fallback = makeDefaultExpr(I.getType())) {
        addExprOrStmt(I, *Fallback);
      }
      return;
    }
    FunctionType = FD->getType();
    clang::QualType Ty = FD->getType();
    FRef = makeDeclRefExpr(FD);
    if (Ty->isLValueReferenceType() && FRef->getType()->isFunctionType()) {
      Ty = Ctx.getPointerType(Ty.getNonReferenceType());
      FRef = makeImplicitCast(FRef, Ty, clang::CK_FunctionToPointerDecay);
    }
    Ret = FD->getReturnType();

    if (Callee->isIntrinsic()) {
      if (FD->param_size() < Args.size()) {
        Args.resize(FD->param_size());
      }
    }

    // Handle argument casts
    auto *FT = llvm::cast<clang::FunctionProtoType>(FunctionType);
    auto Params = FT->getParamTypes();
    for (unsigned i = 0; i < Params.size(); i++) {
      auto ParamTy = Params[i];
      Args[i] = FCtx.getTypeBuilder().checkCast(Args[i], ParamTy);
    }
  } else {
    // Function pointer call.
    // TODO: What is the return type here?
    auto CalleeExpr = EB.visitValue(I.getCalledOperand(), &I, I.arg_size());
    auto RetTy = getTypeBuilder().getType(&I);
    llvm::SmallVector<clang::QualType, 16> ArgTypes;
    for (auto Arg : Args) {
      ArgTypes.push_back(Arg != nullptr ? Arg->getType() : Ctx.IntTy);
    }
    FunctionType =
        Ctx.getFunctionType(RetTy, ArgTypes, FunctionProtoType::ExtProtoInfo());

    // FunctionType = CalleeExpr->getType();
    if (CalleeExpr == nullptr) {
      llvm::errs() << "Warning: failed to build indirect call callee: " << I
                   << "\n";
      if (auto *Fallback = makeDefaultExpr(I.getType())) {
        addExprOrStmt(I, *Fallback);
      }
      return;
    }
    auto Ty = CalleeExpr->getType();
    auto FuncPtrTy = Ctx.getPointerType(FunctionType);
    if (Ty->isPointerType()) {
      Ty = Ty->getPointeeType();
      CalleeExpr = getTypeBuilder().checkCast(CalleeExpr, FuncPtrTy);
    } else {
      CalleeExpr = getTypeBuilder().checkCast(CalleeExpr, FuncPtrTy);
    }
    FRef = CalleeExpr;

    // create func ptr type cast
    if (Ty->isFunctionType()) {
      Ret = llvm::cast<clang::FunctionType>(Ty)->getReturnType();
    } else {
      llvm::errs() << "Warning: indirect call operand is not a function "
                      "pointer, using inferred call type: "
                   << I << "\n";
      Ret = RetTy;
    }

    llvm::errs() << "CFGBuilder.visitCallInst: Warning: Func ptr call does no "
                    "arg casting.\n";
  }

  FRef = addParenthesis<clang::CallExpr>(Ctx, FRef, false);
  // TODO? CallExpr type is function return type or not?
  clang::Expr *Call = clang::CallExpr::Create(
      Ctx, FRef, Args, Ret, clang::VK_PRValue, clang::SourceLocation(),
      clang::FPOptionsOverride());

  // Check for High type
  auto Ty2 = getTypeBuilder().getHighType(&I);
  if (!Ty2.isNull()) {
    Call = getTypeBuilder().checkCast(Call, Ty2);
  }

  addExprOrStmt(I, *Call);
}

// Lower the common native-lifting shape "%x = extractvalue (call {..}), N".
// Other aggregate producers, such as insertvalue chains, still need their own
// lowering because they already encode per-field construction.
clang::Expr *materializeAggregateCallField(clang::ASTContext &Ctx,
                                           SAFuncContext &FCtx,
                                           CFGBlock &Blk,
                                           llvm::CallInst &Call,
                                           llvm::ExtractValueInst &Extract,
                                           unsigned Index) {
  auto *StructTy = llvm::dyn_cast<llvm::StructType>(Call.getType());
  if (StructTy == nullptr) {
    return nullptr;
  }
  clang::QualType StructQTy = FCtx.getTypeBuilder().visitStructType(*StructTy);
  clang::FieldDecl *Field = fieldAtIndex(*StructTy, StructQTy, Index);
  if (Field == nullptr) {
    return nullptr;
  }

  clang::Expr *Base = nullptr;
  if (FCtx.isExpr(&Call)) {
    Base = FCtx.getExpr(&Call);
  } else {
    Base = ExprBuilder(FCtx).visitValue(&Call, &Extract, 0);
  }
  if (Base == nullptr) {
    return nullptr;
  }

  if (llvm::isa<clang::CallExpr>(Base)) {
    auto II = FCtx.getIdentifierInfo(FCtx.getIdentifierNamer().getTempName(Call));
    auto *VD = clang::VarDecl::Create(
        Ctx, FCtx.getFunctionDecl(), clang::SourceLocation(),
        clang::SourceLocation(), II, StructQTy, nullptr, clang::SC_None);
    auto *Decl = new (Ctx)
        clang::DeclStmt(clang::DeclGroupRef(VD), clang::SourceLocation(),
                        clang::SourceLocation());
    FCtx.getCFG().getEntry().prependStmt(Decl);

    auto *Assign = createBinaryOperator(
        Ctx, makeDeclRefExpr(VD), Base, clang::BO_Assign, StructQTy,
        clang::VK_PRValue);
    FCtx.addStmt(Blk, *Assign, Call);

    Base = makeDeclRefExpr(VD);
    FCtx.addMapping(&Call, *Base);
  }

  return createMemberExpr(Ctx, Base, Field);
}

// Lower "%x = extractvalue aggregate_expr, N" when the aggregate is already
// available as a C record expression, for example an aggregate load.
static clang::Expr *materializeAggregateExprField(clang::ASTContext &Ctx,
                                                  SAFuncContext &FCtx,
                                                  ExprBuilder &EB,
                                                  llvm::Value *Aggregate,
                                                  llvm::ExtractValueInst &Extract,
                                                  unsigned Index) {
  auto *StructTy = llvm::dyn_cast<llvm::StructType>(Aggregate->getType());
  if (StructTy == nullptr) {
    return nullptr;
  }
  clang::QualType StructQTy = FCtx.getTypeBuilder().visitStructType(*StructTy);
  clang::FieldDecl *Field = fieldAtIndex(*StructTy, StructQTy, Index);
  if (Field == nullptr) {
    return nullptr;
  }

  clang::Expr *Base = EB.visitValue(Aggregate, &Extract, 0, StructQTy);
  if (Base == nullptr) {
    return nullptr;
  }
  return createMemberExpr(Ctx, Base, Field);
}

// Handle the common SSA form "%x = extractvalue (insertvalue chain), N" by
// forwarding to the most recent inserted operand for field N. This intentionally
// stays single-level; nested aggregate construction needs separate handling.
static llvm::Value *
findInsertValueField(llvm::Value *Aggregate,
                     llvm::ArrayRef<unsigned> ExtractIndices) {
  if (ExtractIndices.size() != 1) {
    return nullptr;
  }
  unsigned WantedIndex = ExtractIndices.front();
  llvm::Value *Cur = Aggregate;
  while (auto *Insert = llvm::dyn_cast<llvm::InsertValueInst>(Cur)) {
    if (Insert->getNumIndices() == 1 && *Insert->idx_begin() == WantedIndex) {
      return Insert->getInsertedValueOperand();
    }
    Cur = Insert->getAggregateOperand();
  }
  return nullptr;
}

void CFGBuilder::visitExtractValueInst(llvm::ExtractValueInst &I) {
  if (auto Call = llvm::dyn_cast<llvm::CallInst>(I.getAggregateOperand())) {
    if (auto Target = Call->getCalledFunction()) {
      if (std::optional<llvm::Instruction::BinaryOps> Op =
              overflowIntrinsicBinaryOp(Target->getIntrinsicID())) {
        assert(I.getNumIndices() == 1);
        auto Ind = *I.idx_begin();
        auto Op0 = Call->getArgOperand(0);
        auto Op1 = Call->getArgOperand(1);
        if (Ind == 0) {
          auto binop = handleBinary(Ctx, EB, FCtx.getTypeBuilder(), *Op, *Call,
                                    Op0, Op1,
                                    nullptr, // &FCtx.getSAContext().getHighTypes().StructInfos
                                    getTypeBuilder().getType(&I));
          addExprOrStmt(I, *binop);
          return;
        } else if (Ind == 1) {
          // create call to fake library function llvm_*_is_overflow_ty()
          auto BitWidth = Target->getArg(0)->getType()->getIntegerBitWidth();
          std::string HelperName =
              overflowIntrinsicHelperPrefix(Target->getIntrinsicID()).str() +
              std::to_string(BitWidth);
          auto FD = FCtx.getSAContext().getIntrinsic(HelperName);
          auto Ty = Ctx.getIntTypeForBitwidth(BitWidth, 1);
          auto Arg0 = EB.visitValue(Op0, Call, 0);
          Arg0 = getTypeBuilder().checkCast(Arg0, Ty);
          auto Arg1 = EB.visitValue(Op1, Call, 1);
          Arg1 = getTypeBuilder().checkCast(Arg1, Ty);
          clang::Expr *CallArgsStorage[] = {Arg0, Arg1};
          llvm::ArrayRef<clang::Expr *> CallArgs(CallArgsStorage);
          auto Call = clang::CallExpr::Create(
              Ctx, makeDeclRefExpr(FD), CallArgs, FD->getReturnType(),
              clang::VK_PRValue, clang::SourceLocation(),
              clang::FPOptionsOverride());
          addExprOrStmt(I, *Call);
          return;
        } else {
          assert(false);
        }
      }
    }
    if (I.getNumIndices() == 1) {
      unsigned Index = *I.idx_begin();
      if (clang::Expr *Field =
              materializeAggregateCallField(Ctx, FCtx, *Blk, *Call, I,
                                            Index)) {
        addExprOrStmt(I, *Field);
        return;
      }
    }
  }
  if (llvm::Value *Inserted =
          findInsertValueField(I.getAggregateOperand(), I.getIndices())) {
    auto Ty = getTypeBuilder().getType(&I);
    if (clang::Expr *Field = EB.visitValue(Inserted, &I, 0, Ty)) {
      addExprOrStmt(I, *Field);
      return;
    }
  }
  if (I.getNumIndices() == 1) {
    unsigned Index = *I.idx_begin();
    if (clang::Expr *Field = materializeAggregateExprField(
            Ctx, FCtx, EB, I.getAggregateOperand(), I, Index)) {
      addExprOrStmt(I, *Field);
      return;
    }
  }
  assert(false && "Unhandled ExtractValueInst!");
}

void CFGBuilder::visitFreezeInst(llvm::FreezeInst &I) {
  auto Arg = EB.visitValue(I.getOperand(0), &I, 0);
  addExprOrStmt(I, *Arg);
  return;
}

clang::Expr *TypeBuilder::checkCast(clang::Expr *Val, clang::QualType To) {
  // Cannot cast to array
  if (To->isArrayType()) {
    To = Ctx.getDecayedType(To);
  }
  // remove any cast expr?
  while (auto Cast = llvm::dyn_cast<clang::CastExpr>(Val)) {
    Val = Cast->getSubExpr();
  }

  if (isTypeCompatible(Val->getType(), To)) {
    return Val;
  }
  if (CT) {
    if (auto R = CT->gepCast(Val, To)) {
      return R;
    }
  }
  // TODO should we use CK_Bitcast here?
  return createCStyleCastExpr(Ctx, To, clang::VK_PRValue, clang::CK_BitCast,
                              Val);
}

IdentifierNamer &SAFuncContext::getIdentifierNamer() {
  return getSAContext().getIdentifierNamer();
}

clang::Expr *SAFuncContext::cacheExpr(llvm::Instruction &Inst,
                                      clang::Expr *Expr, CFGBlock &block,
                                      QualType Ty, std::optional<size_t> Slot) {
  // Create a local variable for it, in order to be faithful to the IR.
  auto Name = getIdentifierNamer().getTempName(Inst);

  llvm::SmallString<128> Buf;
  clang::IdentifierInfo *II2 = getIdentifierInfo(Name);
  if (Ty.isNull()) {
    Ty = toLValueType(getASTContext(), Expr->getType());
  }
  if (Ty->canDecayToPointerType()) {
    Ty = Ctx.getASTContext().getDecayedType(Ty);
  }

  if (Ty->isArrayType()) {
    llvm::errs() << "here\n";
  }

  clang::VarDecl *Decl = clang::VarDecl::Create(
      getASTContext(), FD, clang::SourceLocation(), clang::SourceLocation(),
      II2, Ty, nullptr, clang::SC_None);

  clang::DeclStmt *DS = new (getASTContext())
      clang::DeclStmt(clang::DeclGroupRef(Decl), clang::SourceLocation(),
                      clang::SourceLocation());
  VarDecls.push_back(DS);
  clang::Expr *assign = createBinaryOperator(
      getASTContext(), makeDeclRefExpr(Decl), TB.checkCast(Expr, Ty),
      clang::BO_Assign, Decl->getType(), clang::VK_LValue);

  addStmt(block, *assign, Inst, Slot);
  return makeDeclRefExpr(Decl);
}

void SAFuncContext::addStmt(CFGBlock &Block, clang::Stmt &Stmt,
                            llvm::Instruction &InsertLoc,
                            std::optional<size_t> Slot) {
  LoadCloneRewriter R(getASTContext(), LoadInfoMap, InsertLoc);
  auto NewStmtR = R.TransformStmt(&Stmt);
  auto NewStmt = NewStmtR.get();
  assert(NewStmt != nullptr);
  if (auto E = llvm::dyn_cast<Expr>(NewStmt)) {
    NewStmt = getNoCast(E);
  }

  if (Slot) {
    assert(isa<llvm::LoadInst>(&InsertLoc));
    if (Block.updateStmt(*Slot, NewStmt)) {
      return;
    }
  }
  Block.appendStmt(NewStmt);
}

void SAFuncContext::registerPhiRewrite(llvm::PHINode &Phi, CFGBlock &Block,
                                       clang::VarDecl &Var,
                                       llvm::BasicBlock &IncomingBlock,
                                       unsigned IncomingIndex) {
  PendingPhiRewrites.push_back(
      {.Phi = &Phi,
       .Var = &Var,
       .Block = &Block,
       .IncomingBlock = &IncomingBlock,
       .IncomingIndex = IncomingIndex});
}

void SAFuncContext::materializePhiRewrites() {
  if (PendingPhiRewrites.empty()) {
    return;
  }

  struct PhiRewriteGroup {
    CFGBlock *IncomingBlock = nullptr;
    CFGBlock *MergeBlock = nullptr;
    std::vector<const PendingPhiRewrite *> Rewrites;
  };

  std::vector<PhiRewriteGroup> Groups;
  for (const PendingPhiRewrite &Rewrite : PendingPhiRewrites) {
    assert(Rewrite.Phi != nullptr);
    assert(Rewrite.Var != nullptr);
    assert(Rewrite.Block != nullptr);
    assert(Rewrite.IncomingBlock != nullptr);
    CFGBlock *IncomingBlock = getBlock(*Rewrite.IncomingBlock);
    auto It = std::find_if(
        Groups.begin(), Groups.end(), [&](const PhiRewriteGroup &Group) {
          return Group.IncomingBlock == IncomingBlock &&
                 Group.MergeBlock == Rewrite.Block;
        });
    if (It == Groups.end()) {
      Groups.push_back({.IncomingBlock = IncomingBlock,
                        .MergeBlock = Rewrite.Block,
                        .Rewrites = {&Rewrite}});
    } else {
      It->Rewrites.push_back(&Rewrite);
    }
  }

  for (const PhiRewriteGroup &Group : Groups) {
    CFGBlock *EdgeBlock = *Cfg->createBlock();
    for (const PendingPhiRewrite *Rewrite : Group.Rewrites) {
      assert(Rewrite != nullptr);
      auto *IncomingValue =
          Rewrite->Phi->getIncomingValue(Rewrite->IncomingIndex);
      auto *IncomingExpr =
          ExprBuilder(*this).visitValue(IncomingValue, Rewrite->Phi,
                                        Rewrite->IncomingIndex,
                                        Rewrite->Var->getType());
      auto *IncomingStmt = createBinaryOperator(
          getASTContext(), makeDeclRefExpr(Rewrite->Var), IncomingExpr,
          clang::BO_Assign, Rewrite->Var->getType(), clang::VK_LValue);
      unsigned StatementIndex = EdgeBlock->size();
      EdgeBlock->appendStmt(IncomingStmt);
      EdgeBlock->addSAILRDephicationAssignment(
          StatementIndex, Rewrite->Var->getNameAsString(),
          sharedValueName(*IncomingValue));
    }
    EdgeBlock->setSAILRDephicationEdge(Group.IncomingBlock->getBlockID(),
                                       Group.MergeBlock->getBlockID());
    replaceAllSucc(Group.IncomingBlock, Group.MergeBlock, EdgeBlock);
    addEdge(EdgeBlock, Group.MergeBlock);
  }
  PendingPhiRewrites.clear();
}

void SAFuncContext::setTerminator(CFGBlock &block, CFGTerminator Term,
                                  llvm::Instruction &InsertLoc) {
  LoadCloneRewriter R(getASTContext(), LoadInfoMap, InsertLoc);
  StmtResult NewCond;
  if (auto *BT = std::get_if<BranchTerminator>(&Term)) {
    NewCond = R.TransformStmt(BT->getStmt());
    assert(NewCond.get() != nullptr);
    block.setTerminator(NewCond.get());
  } else if (auto ST = std::get_if<SwitchTerminator>(&Term)) {
    NewCond = R.TransformStmt(ST->getStmt());
    assert(NewCond.get() != nullptr);
    block.setTerminator(SwitchTerminator(NewCond.get()));
  } else {
    assert(false && "Unreachable");
  }
}

void SAFuncContext::addExprOrStmt(llvm::Value &V, clang::Stmt &Stmt,
                                  CFGBlock &Block, QualType Ty) {
  // non-instruction or expr-like instruction.
  if (!llvm::isa<llvm::Instruction>(&V) || llvm::isa<llvm::Argument>(&V)) {
    ExprMap[&V] = &llvm::cast<clang::Expr>(Stmt);
    return;
  }
  auto &I = llvm::cast<llvm::Instruction>(V);
  if (V.getNumUses() == 0) {
    // Treat as stmt
    addStmt(Block, Stmt, I);
    return;
  }
  assert(llvm::isa<clang::Expr>(&Stmt) &&
         "SAFuncContext.addExprOrStmt: Instruction has uses but is not Expr?");
  auto &Expr = llvm::cast<clang::Expr>(Stmt);
  auto &Inst = *llvm::cast<llvm::Instruction>(&V);

  bool canCache = false;

  using namespace llvm;
  if (dyn_cast<LoadInst>(&Inst)) {
    canCache = false;

    // auto &MSSAR = FAM.getResult<llvm::MemorySSAAnalysis>(Func);
    // auto &MSSA = MSSAR.getMSSA();
    // auto Walker = MSSA.getWalker();
    // MemoryUse *LoadMU = cast<MemoryUse>(MSSA.getMemoryAccess(LI));

    // bool allUserGood = true;
    // for (User *U : LI->users()) {
    //   if (Instruction *UsrI = dyn_cast<Instruction>(U)) {
    //     // 只关心再次访问内存的指令（比如另一个 load/store/atomicrmw/...）
    //     MemoryAccess *UserMA = MSSA.getMemoryAccess(UsrI);
    //     if (!UserMA)
    //       continue;

    //     // 确定 UserMA 也是一个 MemoryUse（读）或 MemoryDef（写）
    //     // 对于“读后读”一致性检查，我们比较它们背后的“最近写入”是不是同一个。
    //     if (auto *UserMU = dyn_cast<MemoryUse>(UserMA)) {
    //       MemoryAccess *DefAtLoad =
    //       Walker->getClobberingMemoryAccess(LoadMU); MemoryAccess *DefAtUser
    //       = Walker->getClobberingMemoryAccess(UserMU);

    //       if (DefAtLoad == DefAtUser) {
    //         // ——在 LI 和 UsrI 之间，没有其他 Store 改写这块内存——
    //         // LI 加载的值和 UsrI 处读取的值是相同的
    //       } else {
    //         // 之间被某个 Store（或 MemoryDef）修改过
    //         allUserGood = false;
    //       }
    //     }
    //   }
    // }

    // if (allUserGood) {
    //   canCache = true;
    // }

  } else if (notdec::backend::core::onlyUsedInCurrentBlock(Inst) ||
             isAddrOf(&Expr)) {
    canCache = true;
  }

  if (canCache) {
    ExprMap[&V] = &Expr; // wait to be folded
  } else {
    auto Cache = cacheExpr(Inst, &Expr, Block, Ty);
    ExprMap[&V] = Cache;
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

clang::Expr *castSigned(clang::ASTContext &Ctx, TypeBuilder &TB,
                        clang::Expr *E) {
  if (E->getType()->isUnsignedIntegerType()) {
    auto ty = TB.makeSigned(Ctx, E->getType());
    return createCStyleCastExpr(Ctx, ty, clang::VK_PRValue,
                                clang::CK_IntegralCast, E);
  }
  return E;
}

clang::Expr *castUnsigned(clang::ASTContext &Ctx, TypeBuilder &TB,
                          clang::Expr *E) {
  if (E->getType()->isSignedIntegerType()) {
    auto ty = TB.makeUnsigned(Ctx, E->getType());
    return createCStyleCastExpr(Ctx, ty, clang::VK_PRValue,
                                clang::CK_IntegralCast, E);
  }
  return E;
}

void CFGBuilder::visitUnaryOperator(llvm::UnaryOperator &I) {
  clang::UnaryOperatorKind op;
  switch (I.getOpcode()) {
  case llvm::Instruction::FNeg:
    op = clang::UO_Minus;
    break;
  default:
    if (FCtx.getSAContext().getOpts().strict) {
      std::abort();
    }
    // 未知一元运算：记诊断并跳过这条语句，继续生成其余代码。
    FCtx.getSAContext().getDiagnostics().warning(
        FCtx.getFunction().getName(), llvmObjToString(&I),
        "unexpected unary opcode skipped");
    return;
  }
  clang::Expr *expr =
      createUnaryOperator(Ctx, EB.visitValue(I.getOperand(0), &I, 0), op,
                          getType(&I, nullptr, -1), clang::VK_PRValue);
  addExprOrStmt(I, *expr);
}

clang::Expr *handleLLVMCast(clang::ASTContext &Ctx, llvm::LLVMContext &LCtx,
                            ExprBuilder &EB, TypeBuilder &TB,
                            llvm::Instruction::CastOps OpCode,
                            llvm::Type *srcTy, llvm::Type *destTy,
                            llvm::Value *Operand, llvm::User *User,
                            long OpInd) {
  auto Val = EB.visitValue(Operand, User, OpInd);
  // If zext i1 to integer, then ignore.
  if (srcTy->isIntegerTy(1)) {
    srcTy = llvm::Type::getInt32Ty(LCtx);
  }
  if (destTy->isIntegerTy(1)) {
    destTy = llvm::Type::getInt32Ty(LCtx);
  }
  if (srcTy == destTy) {
    // no need to cast
    return Val;
  }
  // TODO handle signness and ZExt SExt
  clang::CastKind ck = convertCastKind(OpCode, destTy->isIntegerTy(1));

  clang::Expr *expr = createCStyleCastExpr(Ctx, TB.visitType(*destTy),
                                           clang::VK_PRValue, ck, Val);
  return expr;
}

void CFGBuilder::visitCastInst(llvm::CastInst &I) {
  // Ignore reg2mem alloca point inserted by reg2mem.
  if (I.getNumUses() == 0 && I.getName().starts_with("reg2mem alloca point")) {
    return;
  }
  auto *Val = EB.visitValue(I.getOperand(0), &I, 0);
  auto destTy = getType(&I, nullptr, -1);
  // if there is HighTypes, ignore low level casts.
  if (FCtx.getSAContext().hasHighTypes() && canIgnore(I.getOpcode())) {
    // no need to cast
    FCtx.addMapping(&I, *Val);
    return;
  } else {
    auto expr = createCCast(Ctx, EB, FCtx.getTypeBuilder(), I.getOpcode(), &I,
                            destTy, Val);
    addExprOrStmt(I, *expr);
  }
}

clang::Expr *handleBinary(clang::ASTContext &Ctx, ExprBuilder &EB,
                          TypeBuilder &TB, llvm::Instruction::BinaryOps OpCode,
                          llvm::User &Result, llvm::Value *L, llvm::Value *R,
                          std::map<clang::Decl *, StructInfo> *StructInfos,
                          QualType ExpectedTy) {
  auto op = convertOp(OpCode);
  assert(op.has_value() && "CFGBuilder.visitBinaryOperator: unexpected op type");
  Conversion cv = getSignedness(OpCode);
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

  if (cv == Signed || cv == Arithmetic) {
    lhs = castSigned(Ctx, TB, lhs);
  } else if (cv == Unsigned || cv == Logical) {
    lhs = castUnsigned(Ctx, TB, lhs);
  }
  if (cv == Signed) {
    rhs = castSigned(Ctx, TB, rhs);
  } else if (cv == Unsigned) {
    rhs = castUnsigned(Ctx, TB, rhs);
  }

  // handle logical and/or
  if (*op == clang::BO_And && Result.getType()->isIntegerTy(1)) {
    op = clang::BO_LAnd;
  }
  if (*op == clang::BO_Or && Result.getType()->isIntegerTy(1)) {
    op = clang::BO_LOr;
  }

  if (ExpectedTy.isNull()) {
    ExpectedTy = TB.getType(&Result);
  }
  auto ArithTy = ExpectedTy;
  if (ArithTy->isPointerType()) {
    ArithTy = Ctx.getIntTypeForBitwidth(TB.getPointerSizeInBits(), 0);
  }
  lhs = TB.checkCast(lhs, ArithTy);
  rhs = TB.checkCast(rhs, ArithTy);
  // for normal arithmetic addition, use lhs's type.
  clang::Expr *binop = createBinaryOperator(Ctx, lhs, rhs, *op,
                                            lhs->getType(), clang::VK_PRValue);
  binop = TB.checkCast(binop, ExpectedTy);
  return binop;
}

void CFGBuilder::visitBinaryOperator(llvm::BinaryOperator &I) {
  auto binop =
      handleBinary(Ctx, EB, FCtx.getTypeBuilder(), I.getOpcode(), I,
                   I.getOperand(0), I.getOperand(1),
                   nullptr // &FCtx.getSAContext().getHighTypes().StructInfos
      );
  assert(binop != nullptr && "CFGBuilder.visitBinaryOperator: binop is null?");
  addExprOrStmt(I, *binop);
  return;
}

void CFGBuilder::visitReturnInst(llvm::ReturnInst &I) {
  clang::Stmt *ret;
  clang::Expr *retVal = nullptr;
  if (I.getReturnValue() != nullptr) {
    retVal = EB.visitValue(I.getReturnValue(), &I, 0);
  }
  if (retVal) {
    auto RetTy = FCtx.getFunctionDecl()->getReturnType();
    retVal = getTypeBuilder().checkCast(retVal, RetTy);
  }
  ret =
      clang::ReturnStmt::Create(Ctx, clang::SourceLocation(), retVal, nullptr);
  addExprOrStmt(I, *ret);
  // not add to terminator!
  // Blk->setTerminator(CFGTerminator(ret));
}

/// Convert SelectInst to Ternary operator `?:`.
/// If the usage matches the and/or logical operator, then convert to && or ||
void CFGBuilder::visitSelectInst(llvm::SelectInst &I) {
  auto &TB = FCtx.getTypeBuilder();
  auto RTy = TB.getTypeL(&I);
  clang::Expr *cond = EB.visitValue(I.getCondition(), &I, 0);
  if (I.getType()->isIntegerTy(1)) {
    // select i1 expr1, i1 true, i1 expr2 -> expr1 || expr2
    if (auto i = llvm::dyn_cast<llvm::ConstantInt>(I.getTrueValue())) {
      if (i->isOne()) {
        clang::Expr *fl = EB.visitValue(I.getFalseValue(), &I, 2);
        auto exp = createBinaryOperator(Ctx, cond, fl, clang::BO_LOr, RTy,
                                        clang::VK_PRValue);
        addExprOrStmt(I, *exp);
        return;
      }
    }
    // select i1 expr1, i1 expr2, i1 false -> expr1 && expr2
    if (auto i = llvm::dyn_cast<llvm::ConstantInt>(I.getFalseValue())) {
      if (i->isZero()) {
        clang::Expr *tr = EB.visitValue(I.getTrueValue(), &I, 1);
        auto exp = createBinaryOperator(Ctx, cond, tr, clang::BO_LAnd, RTy,
                                        clang::VK_PRValue);
        addExprOrStmt(I, *exp);
        return;
      }
    }
  }
  // TODO: find a common type, ensure same type.
  clang::Expr *tr = EB.visitValue(I.getTrueValue(), &I, 1, RTy);
  clang::Expr *fl = EB.visitValue(I.getFalseValue(), &I, 2, RTy);
  auto exp =
      createConditionalOperator(Ctx, cond, tr, fl, RTy, clang::VK_PRValue);
  addExprOrStmt(I, *exp);
}

void CFGBuilder::visitSwitchInst(llvm::SwitchInst &I) {
  assert(I.getNumSuccessors() > 2 &&
         "CFGBuilder.visitSwitchInst: SwitchInst with less than 2 successors?");
  FCtx.setTerminator(
      *Blk, SwitchTerminator(EB.visitValue(I.getCondition(), &I, 0)), I);
  // Add case expressions
  auto cases = std::get_if<SwitchTerminator>(&Blk->getTerminator());
  for (auto &expr : I.cases()) {
    auto *CaseValue = expr.getCaseValue();
    auto CaseTy = getTypeBuilder().visitType(*CaseValue->getType());
    cases->cases().push_back(clang::IntegerLiteral::Create(
        Ctx, CaseValue->getValue(), CaseTy, clang::SourceLocation()));
  }
  // there is not default value for switch.
  // cases->cases().push_back(EB.visitValue(I.case_default()->getCaseValue()));
}

const llvm::StringSet<> SAContext::Keywords = {
#define KEYWORD(NAME, FLAGS) #NAME,
#include "clang/Basic/TokenKinds.def"
#undef KEYWORD
};

bool SAContext::isKeyword(llvm::StringRef Name) {
  return Keywords.find(Name) != Keywords.end();
}

template <class T>
clang::IdentifierInfo *getNewIdentifierInfo(T &Names,
                                            clang::IdentifierTable &Idents,
                                            llvm::StringRef Name) {
  llvm::SmallString<128> Buf;
  auto Iter = Names.find(Name);
  unsigned ID = 0;
  while (Iter != Names.end()) {
    // already exist, add suffix to the name
    Iter = Names.find((Name + llvm::Twine(ID)).toStringRef(Buf));
    ++ID;
  }
  return &Idents.get(Name);
}

// clang::IdentifierInfo *getGlobalIdentifierInfo(clang::ASTContext &Ctx,
//                                                llvm::StringRef Name) {
//   auto &Idents = Ctx.Idents;
//   return getNewIdentifierInfo(Idents, Idents, Name);
// }

ExprBuilder::ExprBuilder(SAFuncContext &FCtx)
    : FCtx(&FCtx), SCtx(FCtx.getSAContext()), Ctx(FCtx.getASTContext()),
      TB(FCtx.getTypeBuilder()) {}

clang::ASTContext &SAFuncContext::getASTContext() {
  return Ctx.getASTContext();
}

void demoteSSAFixHT(llvm::Module &M, llvm::ModuleAnalysisManager &MAM,
                    HTypeResult &HT, const char *DebugDir) {
  // Keep both the demoted stack slot type and the original Phi type name.
  // The stack slot carries a pointer to the original Phi type; later passes
  // only need to see that demoted slot, not the deleted Phi node itself.
  std::map<std::pair<llvm::Function *, std::string>, HType *>
      SlotNameMapUpper;
  std::map<std::pair<llvm::Function *, std::string>, HType *>
      SlotNameMapLower;
  std::set<std::pair<llvm::Function *, std::string>> ContraVariantNameSet;
  std::set<const llvm::Value *> DemotedValues;
  auto PointerSize = M.getDataLayout().getPointerSize();
  // first find all phi and its address. move the type to name map.
  for (llvm::Function &F : M) {
    for (llvm::BasicBlock &BB : F) {
      for (llvm::Instruction &I : BB) {
        if (llvm::isa<llvm::PHINode>(&I)) {
          llvm::PHINode &PN = llvm::cast<llvm::PHINode>(I);
          // The demote pass names the new alloca from the PHI name. Unnamed
          // PHIs all have an empty string here, so give them stable per-function
          // names before using the name as the HType handoff key.
          if (!PN.hasName()) {
            PN.setName("notdec.phi");
          }
          auto wrapDemotedType = [&](HType *Ty) {
            if (Ty == nullptr) {
              return Ty;
            }
            return HT.HTCtx->getPointerType(false, PointerSize, Ty);
          };
          auto NameKey = std::make_pair(&F, PN.getName().str());
          auto *UpperTy = wrapDemotedType(HT.getValueType(&PN, false));
          auto *LowerTy = wrapDemotedType(HT.getValueType(&PN, true));
          if (HT.ContraVariantValues.count(&PN) != 0) {
            ContraVariantNameSet.insert(NameKey);
          }
          DemotedValues.insert(&PN);
          auto ItUpper = SlotNameMapUpper.insert({NameKey, UpperTy});
          auto ItLower = SlotNameMapLower.insert({NameKey, LowerTy});
          assert(ItUpper.second && "decompileModule: duplicate phi name?");
          assert(ItLower.second && "decompileModule: duplicate phi name?");
        }
      }
    }
  }

  HT.eraseTypesForDemotedValues(DemotedValues);

  if (DebugDir) {
    // demote SSA using reg2mem
    printModule(M, join(DebugDir, "llvm2c-before-demotessa.ll").c_str());
  }
  notdec::llvm2c::demoteSSA(M, MAM);
  if (DebugDir) {
    // demote SSA using reg2mem
    printModule(M, join(DebugDir, "llvm2c-after-demotessa.ll").c_str());
  }

  // find all phi alloca and phi reload, set type as previous.
  for (llvm::Function &F : M) {
    for (llvm::BasicBlock &BB : F) {
      for (llvm::Instruction &I : BB) {
        if (llvm::isa<llvm::AllocaInst>(&I)) {
          llvm::AllocaInst &AI = llvm::cast<llvm::AllocaInst>(I);
          if (!HT.hasValueType(&AI, false) && !HT.hasValueType(&AI, true)) {
            auto N1 = AI.getName().str();
            if (!llvm::StringRef(N1).ends_with(".reg2mem")) {
              continue;
            }
            auto N = N1.substr(0, N1.length() - 8);
            AI.setName(N);
            auto Key = std::make_pair(&F, N);
            auto UpperIt = SlotNameMapUpper.find(Key);
            auto LowerIt = SlotNameMapLower.find(Key);
            if (UpperIt == SlotNameMapUpper.end() ||
                LowerIt == SlotNameMapLower.end()) {
              continue;
            }
            auto UpperTy = UpperIt->second;
            auto LowerTy = LowerIt->second;
            if (UpperTy != nullptr) {
              auto I1 = HT.ValueTypesUpper.insert({&AI, UpperTy});
              assert(I1.second && "decompileModule: duplicate alloca name?");
            }
            if (LowerTy != nullptr) {
              auto I1 = HT.ValueTypesLower.insert({&AI, LowerTy});
              assert(I1.second && "decompileModule: duplicate alloca name?");
            }
            if (ContraVariantNameSet.count({&F, N}) != 0) {
              HT.ContraVariantValues.insert(&AI);
            }
          }
        }
      }
    }
  }
}

namespace {

// 收集模块里所有"活着的" llvm::Value，用于在 IR 变换之后清理 HType 结果里
// 指向已删除值的条目。只做指针比较，不解引用被删掉的对象。
std::set<const llvm::Value *> collectModuleValues(const llvm::Module &M) {
  std::set<const llvm::Value *> Values;
  for (const llvm::GlobalVariable &GV : M.globals()) {
    Values.insert(&GV);
    if (GV.hasInitializer()) {
      for (const llvm::Value *Op : GV.getInitializer()->operand_values()) {
        Values.insert(Op);
      }
    }
  }
  for (const llvm::Function &F : M) {
    Values.insert(&F);
    for (const llvm::Argument &Arg : F.args()) {
      Values.insert(&Arg);
    }
    for (const llvm::BasicBlock &BB : F) {
      Values.insert(&BB);
      for (const llvm::Instruction &I : BB) {
        Values.insert(&I);
        for (const llvm::Value *Op : I.operand_values()) {
          Values.insert(Op);
        }
      }
    }
  }
  return Values;
}

// 把结果里指向"曾经在模块里、现在不在了"的条目标记为过期。
bool isStaleValue(const ExtValuePtr &Value,
                  const std::set<const llvm::Value *> &Before,
                  const std::set<const llvm::Value *> &After) {
  auto Gone = [&](const llvm::Value *V) {
    return V != nullptr && Before.count(V) != 0 && After.count(V) == 0;
  };
  if (auto *V = std::get_if<llvm::Value *>(&Value)) {
    return Gone(*V);
  }
  if (auto *C = std::get_if<UConstant>(&Value)) {
    return Gone(C->Val) || Gone(C->User);
  }
  if (auto *S = std::get_if<StackObject>(&Value)) {
    return Gone(S->Allocator);
  }
  if (auto *H = std::get_if<HeapObject>(&Value)) {
    return Gone(H->Allocator);
  }
  if (auto *R = std::get_if<ReturnValue>(&Value)) {
    return Gone(R->Func);
  }
  return false;
}

} // namespace

/// Decompile the module to c and print to a file.
CodegenDiagnostics decompileModule(CodegenRequest Req,
                                   llvm::raw_fd_ostream &OS) {
  llvm::Module &M = Req.M;
  llvm::ModuleAnalysisManager &MAM = Req.MAM;
  Options opts = std::move(Req.Opts);
  std::unique_ptr<HTypeResult> HT = std::move(Req.Types);
  CodegenDiagnostics Diags;

  auto WorkDir = opts.workDir.empty() ? nullptr : opts.workDir.c_str();
  if (WorkDir) {
    if (std::error_code EC = llvm::sys::fs::create_directories(WorkDir)) {
      llvm::errs() << "Error: failed to create work directory '" << WorkDir
                   << "': " << EC.message() << "\n";
      std::abort();
    }
  }

  if (llvm::verifyModule(M, &llvm::errs())) {
    Diags.error("", M.getName(), "input module does not verify");
  }

  // 之后会改 IR（demote SSA、GEP 规范化）。先记下当前所有值，改完再把
  // HTypeResult 里指向已删除值的条目清掉——否则打印阶段会解引用悬空指针
  // （实测：-g 触发 writeValueCTypes 时 SIGSEGV）。
  std::set<const llvm::Value *> ValuesBefore;
  if (HT != nullptr) {
    ValuesBefore = collectModuleValues(M);
  }

  bool UseLegacyPhiDemotion =
      opts.sailrDephicationMode == SAILRDephicationMode::LegacyDemoteSSA;
  if (!opts.noDemoteSSA && UseLegacyPhiDemotion) {
    if (HT) {
      demoteSSAFixHT(M, MAM, *HT, WorkDir);
    } else {
      demoteSSA(M, MAM);
    }
  }

  if (llvm::verifyModule(M, &llvm::errs())) {
    Diags.error("", M.getName(), "module does not verify after SSA demotion");
  }

  if (opts.canonicalizeGEP) {
    // GEP 规范化和降级放在 SSA demote 之后、结构分析之前：新插入的 i64
    // 偏移算术不需要恢复类型，backend 会按 IR 类型打印它们。
    llvm::ModulePassManager GEPMPM;
    GEPMPM.addPass(
        llvm::createModuleToFunctionPassAdaptor(CanonicalizeGEPPass()));
    GEPMPM.run(M, MAM);
    if (llvm::verifyModule(M, &llvm::errs())) {
      Diags.error("", M.getName(),
                  "module does not verify after GEP canonicalization");
    }
  }

  if (HT != nullptr && !ValuesBefore.empty()) {
    const std::set<const llvm::Value *> ValuesAfter = collectModuleValues(M);
    const std::size_t Erased = HT->eraseValueTypesIf(
        [&](const ExtValuePtr &V) {
          return isStaleValue(V, ValuesBefore, ValuesAfter);
        });
    if (Erased != 0) {
      Diags.note("", M.getName(),
                 "dropped " + std::to_string(Erased) +
                     " recovered type entr(ies) for values removed by IR "
                     "preparation (SSA demotion / GEP canonicalization)");
    }
  }

  LLVM_DEBUG(
      llvm::dbgs() << "\n========= IR before structural analysis =========\n");
  LLVM_DEBUG(llvm::dbgs() << M);
  LLVM_DEBUG(llvm::dbgs()
             << "\n========= End IR before structural analysis =========\n");

  // convert to shared ptr for easier usage
  std::shared_ptr<HTypeResult> HTR = (HT == nullptr ? nullptr : std::move(HT));
  // 用模块自己的 triple 建 AST；空 triple 退回历史默认 wasm32 并告警，
  // 因为那意味着后续所有布局计算都按 32 位指针走。
  std::string Triple = M.getTargetTriple().str();
  if (Triple.empty()) {
    Diags.warning("", M.getName(),
                  "module has no target triple; building the clang AST for "
                  "wasm32, which can disagree with the module data layout");
  }
  std::shared_ptr<ASTUnit> AST = buildAST(M.getName(), Triple);
  std::shared_ptr<ASTManager> AM = std::make_shared<ASTManager>(OS, AST);
  std::shared_ptr<ClangTypeResult> CT =
      HTR == nullptr ? nullptr : std::make_shared<ClangTypeResult>(HTR, AM);
  if (CT != nullptr) {
    CT->setDiagnostics(&Diags);
  }

  // 布局一致性是 C 产物可用的前提：AST 里的指针宽度必须等于模块 DataLayout。
  {
    clang::ASTContext &ASTCtx = AM->getASTContext();
    const unsigned ASTPtrBits =
        static_cast<unsigned>(ASTCtx.getTypeSize(ASTCtx.VoidPtrTy));
    const unsigned ModPtrBits = M.getDataLayout().getPointerSizeInBits();
    if (ASTPtrBits != ModPtrBits) {
      Diags.error("", M.getName(),
                  llvm::Twine("clang target pointer width ")
                          .concat(llvm::Twine(ASTPtrBits))
                          .concat(" bits disagrees with module data layout ")
                          .concat(llvm::Twine(ModPtrBits))
                          .concat(" bits")
                          .str());
    }
  }

  if (CT != nullptr) {
    CT->defineDecls();
    if (WorkDir) {
      CT->writeValueCTypes(join(WorkDir, kValueCTypesFile.str()));
    }
  }

  SAContext Ctx(const_cast<llvm::Module &>(M), MAM, AM, opts, CT, Diags);
  Ctx.createDecls();

  for (const llvm::Function &F : M) {
    if (F.isDeclaration()) {
      continue;
    }
    SAFuncContext &FuncCtx =
        Ctx.getFuncContext(const_cast<llvm::Function &>(F));

    FuncCtx.run();
    LLVM_DEBUG(llvm::dbgs() << "Function: " << F.getName() << "\n");
    // LLVM_DEBUG(FuncCtx.getFunctionDecl()->dump());
  }

  // Print the AST
  DeclPrinter DP(OS, Ctx.getASTContext().getPrintingPolicy(),
                 Ctx.getASTContext(), 0, MyPrintingPolicy(), CT);
  AM->print(DP, opts.filterUnusedDefinitions);

  Diags.printSummary(llvm::errs());
  if (!opts.diagnosticsPath.empty()) {
    std::string Error;
    if (!Diags.writeJSON(opts.diagnosticsPath, Error)) {
      llvm::errs() << "Error: " << Error << "\n";
    }
  }
  return Diags;
}

clang::StorageClass SAContext::getStorageClass(llvm::GlobalValue &GV) {
  return GV.isDeclaration() ? clang::SC_Extern
         : GV.getLinkage() == llvm::GlobalValue::LinkageTypes::InternalLinkage
             ? clang::SC_Static
             : clang::SC_None;
}

clang::FunctionDecl *
SAContext::createFunctionDecl(TranslationUnitDecl *TUD, const char *Name,
                              ArrayRef<const char *> ParamNames,
                              ArrayRef<QualType> ParamTys, QualType RetTy,
                              bool isVariadic) {
  auto ParamSize = ParamNames.size();
  assert(ParamSize == ParamTys.size());
  // C 函数不能返回数组或函数类型。类型降级会把无法表达的 IR 类型映射成
  // char[N]，返回值位置必须换成 void*，否则打印出非法 C。
  if (RetTy->isArrayType() || RetTy->isFunctionType()) {
    Diags.warning("", Name,
                  "function return type cannot be expressed in C; using void*");
    RetTy = getASTContext().VoidPtrTy;
  }
  clang::FunctionDecl *FD = nullptr;
  // create function type
  auto FTy = getASTContext().getFunctionType(
      RetTy, ParamTys, clang::FunctionProtoType::ExtProtoInfo());

  // create function decl
  clang::IdentifierInfo *II = getIdentifierInfo(Name);
  clang::FunctionProtoType::ExtProtoInfo EPI;
  EPI.Variadic = isVariadic;
  FD = clang::FunctionDecl::Create(
      getASTContext(), TUD, clang::SourceLocation(), clang::SourceLocation(),
      II, FTy, nullptr, clang::SC_Extern);

  // create function parameters
  llvm::SmallVector<clang::ParmVarDecl *, 4> Params;
  for (decltype(ParamSize) i = 0; i < ParamSize; ++i) {
    clang::IdentifierInfo *ArgII = getIdentifierInfo(ParamNames[i]);
    clang::ParmVarDecl *PVD = clang::ParmVarDecl::Create(
        getASTContext(), FD, clang::SourceLocation(), clang::SourceLocation(),
        ArgII, ParamTys[i], nullptr, clang::SC_None, nullptr);
    Params.push_back(PVD);
  }
  FD->setParams(Params);
  return FD;
}

static QualType getFallbackQualType(clang::ASTContext &Ctx, llvm::Type *Ty) {
  if (Ty->isVoidTy()) {
    return Ctx.VoidTy;
  }
  if (Ty->isPointerTy()) {
    return Ctx.VoidPtrTy;
  }
  if (Ty->isIntegerTy()) {
    auto BitWidth = Ty->getIntegerBitWidth();
    auto IntTy = Ctx.getIntTypeForBitwidth(BitWidth, /*Signed=*/0);
    if (!IntTy.isNull()) {
      return IntTy;
    }
  }
  if (Ty->isFloatTy()) {
    return Ctx.FloatTy;
  }
  if (Ty->isDoubleTy()) {
    return Ctx.DoubleTy;
  }
  return Ctx.IntTy;
}

clang::FunctionDecl *SAContext::declareFunctionFromIR(llvm::Function &F) {
  auto *TUD = AM->getFunctionDeclarations();
  std::string Name = F.isIntrinsic() ? escapeName(F.getName().str())
                                     : getIdentifierNamer().getFuncName(F).str();
  if (auto *FD = AM->getFuncDeclaration(Name.c_str())) {
    globalDecls[&F] = FD;
    return FD;
  }

  auto RetTy = getTypeBuilder().visitType(*F.getReturnType());
  if (RetTy.isNull()) {
    RetTy = getFallbackQualType(getASTContext(), F.getReturnType());
  }

  llvm::SmallVector<std::string, 8> NameStorage;
  llvm::SmallVector<const char *, 8> ParamNames;
  llvm::SmallVector<QualType, 8> ParamTys;
  NameStorage.reserve(F.arg_size());
  ParamNames.reserve(F.arg_size());
  ParamTys.reserve(F.arg_size());
  unsigned Index = 0;
  for (auto &Arg : F.args()) {
    NameStorage.push_back(std::string("a") + std::to_string(Index++));
    ParamNames.push_back(NameStorage.back().c_str());
    auto ParamTy = getTypeBuilder().visitType(*Arg.getType());
    if (ParamTy.isNull()) {
      ParamTy = getFallbackQualType(getASTContext(), Arg.getType());
    }
    ParamTys.push_back(ParamTy);
  }

  auto *FD = createFunctionDecl(TUD, Name.c_str(), ParamNames, ParamTys, RetTy,
                                F.isVarArg());
  TUD->addDecl(FD);
  globalDecls[&F] = FD;
  return FD;
}

static unsigned getIntBitWidth(std::string suffix) {
  unsigned bitwidth = 0;
  if (suffix == "i8") {
    bitwidth = 8;
  } else if (suffix == "i16") {
    bitwidth = 16;
  } else if (suffix == "i32") {
    bitwidth = 32;
  } else if (suffix == "i64") {
    bitwidth = 64;
  } else {
    assert(false &&
           "unsupported bitwidth for llvm_*_is_overflow_ intrinsic");
  }
  return bitwidth;
}

static QualType getSimpleTypeFromIRName(clang::ASTContext &Ctx,
                                        std::string suffix,
                                        unsigned int Signed) {
  if (suffix == "i8") {
    return Ctx.getIntTypeForBitwidth(8, Signed);
  } else if (suffix == "i16") {
    return Ctx.getIntTypeForBitwidth(16, Signed);
  } else if (suffix == "i32") {
    return Ctx.getIntTypeForBitwidth(32, Signed);
  } else if (suffix == "i64") {
    return Ctx.getIntTypeForBitwidth(64, Signed);
  } else if (suffix == "f16") {
    return Ctx.Float16Ty;
  } else if (suffix == "f32") {
    return Ctx.FloatTy;
  } else if (suffix == "f64") {
    return Ctx.DoubleTy;
  }
  assert(false && "unsupported type name!");
}

clang::FunctionDecl *SAContext::getIntrinsic(std::string FName) {
  // Check if already declared
  if (auto F1 = AM->getFuncDeclaration(FName.c_str())) {
    return F1;
  }
  auto *TUD = AM->getFunctionDeclarations();
  clang::FunctionDecl *FD = nullptr;
  if (FName == "alloca") {
    // create a declaration
    // void * alloca ( size_t size );
    constexpr int ParamSize = 1;
    const char *Names[ParamSize] = {"size"};
    QualType ParamTys[ParamSize] = {getASTContext().UnsignedLongTy};
    QualType RetTy = getASTContext().VoidPtrTy;

    FD = createFunctionDecl(TUD, "alloca", Names, ParamTys, RetTy);
    TUD->addDecl(FD);
  } else if (std::optional<std::string> suffix =
                 overflowHelperTypeSuffix(FName)) {
    // support i8 i16 i32 i64 suffix
    unsigned bitwidth = getIntBitWidth(*suffix);

    // Get integer type for the given bitwidth (signed)
    QualType IntTy =
        getASTContext().getIntTypeForBitwidth(bitwidth, /*Signed=*/1);
    if (IntTy.isNull()) {
      assert(false && "failed to get integer type for bitwidth");
    }

    // Parameters: (T, T)
    constexpr int ParamSize = 2;
    const char *Names[ParamSize] = {"a", "b"};
    QualType ParamTys[ParamSize] = {IntTy, IntTy};

    FD = createFunctionDecl(TUD, FName.c_str(), Names, ParamTys,
                            getASTContext().BoolTy);
    TUD->addDecl(FD);
  } else if (startswith(FName, "llvm_undef_")) {
    std::string suffix = FName.substr(strlen("llvm_undef_"));
    // Get integer type for the given bitwidth (signed)
    QualType RetTy = getSimpleTypeFromIRName(getASTContext(), suffix, 0);
    FD = createFunctionDecl(TUD, FName.c_str(), {}, {}, RetTy);
    TUD->addDecl(FD);
  } else {
    assert(false && "unhandled intrinsic.");
  }
  return FD;
}

clang::FunctionDecl *SAContext::getIntrinsic(llvm::Function &F) {
  using namespace llvm;
  std::set<llvm::Intrinsic::ID> GeneralHandlingIntrinsicID = {
      Intrinsic::fshl,     Intrinsic::fshr,      Intrinsic::bswap,
      Intrinsic::ctlz,     Intrinsic::ctpop,     Intrinsic::cttz,
      Intrinsic::ushl_sat, Intrinsic::usub_sat,  Intrinsic::uadd_sat,
      Intrinsic::sshl_sat, Intrinsic::ssub_sat,  Intrinsic::sadd_sat,
      Intrinsic::maxnum,   Intrinsic::minnum,    Intrinsic::maximum,
      Intrinsic::minimum,  Intrinsic::nearbyint, Intrinsic::smin,
      Intrinsic::smax,     Intrinsic::umin,      Intrinsic::umax,
  };

  auto *TUD = AM->getFunctionDeclarations();
  clang::FunctionDecl *FD = nullptr;
  if (F.getIntrinsicID() == llvm::Intrinsic::memset) {
    if (auto F1 = AM->getFuncDeclaration("memset")) {
      return F1;
    }
    // create a declaration
    // void * memset ( void * ptr, int value, size_t num );
    // const int ParamSize = 3;
    const char *Names[] = {"ptr", "value", "num"};
    QualType ParamTys[3] = {getASTContext().VoidPtrTy, getASTContext().IntTy,
                            getASTContext().UnsignedLongTy};
    QualType RetTy = getASTContext().VoidPtrTy;

    FD = createFunctionDecl(TUD, "memset", Names, ParamTys, RetTy);
    TUD->addDecl(FD);
  } else if (F.getIntrinsicID() == llvm::Intrinsic::memcpy) {
    // call void @llvm.memcpy.p0i8.p0i8.i64(i8* %6, i8* inttoptr (i32 1136 to
    // i8*), i64 44, i1 false)

    if (auto F1 = AM->getFuncDeclaration("memcpy")) {
      return F1;
    }
    // void *memcpy(void *destination, const void *source, size_t num);
    const char *Names[] = {"destination", "source", "num"};
    QualType ParamTys[3] = {getASTContext().VoidPtrTy,
                            getASTContext().VoidPtrTy.withConst(),
                            getASTContext().UnsignedLongTy};
    QualType RetTy = getASTContext().VoidPtrTy;

    FD = createFunctionDecl(TUD, "memcpy", Names, ParamTys, RetTy);
    TUD->addDecl(FD);
  } else if (F.getIntrinsicID() == llvm::Intrinsic::fabs) {
    if (auto F1 = AM->getFuncDeclaration("fabs")) {
      return F1;
    }
    const char *Names[] = {"x"};
    QualType RetTy = getTypeBuilder().visitType(*F.getReturnType());
    QualType ParamTys[1] = {RetTy};

    FD = createFunctionDecl(TUD, "fabs", Names, ParamTys, RetTy);
    TUD->addDecl(FD);
  } else if (F.getIntrinsicID() == llvm::Intrinsic::stacksave) {
    // clang emits the stack save/restore pair for VLA-like allocations; map it
    // to the builtins of the same name so the printed C stays compilable.
    if (auto F1 = AM->getFuncDeclaration("__builtin_stack_save")) {
      return F1;
    }
    FD = createFunctionDecl(TUD, "__builtin_stack_save", {}, {},
                            getASTContext().VoidPtrTy);
    TUD->addDecl(FD);
  } else if (F.getIntrinsicID() == llvm::Intrinsic::stackrestore) {
    if (auto F1 = AM->getFuncDeclaration("__builtin_stack_restore")) {
      return F1;
    }
    const char *Names[] = {"addr"};
    QualType ParamTys[1] = {getASTContext().VoidPtrTy};
    FD = createFunctionDecl(TUD, "__builtin_stack_restore", Names, ParamTys,
                            getASTContext().VoidTy);
    TUD->addDecl(FD);
  } else if (F.getIntrinsicID() == llvm::Intrinsic::abs) {
    if (auto F1 = AM->getFuncDeclaration("abs")) {
      return F1;
    }
    const char *Names[] = {"x"};
    QualType RetTy = getASTContext().getIntTypeForBitwidth(
        F.getReturnType()->getIntegerBitWidth(), true);
    QualType ParamTys[1] = {RetTy};

    FD = createFunctionDecl(TUD, "abs", Names, ParamTys, RetTy);
    TUD->addDecl(FD);
  } else if (GeneralHandlingIntrinsicID.count(F.getIntrinsicID())) {
    // general handling
    auto CFName = escapeName(F.getName().str());
    if (auto F1 = AM->getFuncDeclaration(CFName.c_str())) {
      return F1;
    }
    QualType RetTy = getTypeBuilder().visitType(*F.getReturnType());
    std::list<std::array<char, 3>> NamesBuf;
    llvm::SmallVector<const char *> Names;
    llvm::SmallVector<QualType> ParamTys;
    long i = 1;
    for (auto &Arg : F.args()) {
      assert(i <= 9);
      NamesBuf.emplace_back();
      NamesBuf.back()[0] = 'a';
      NamesBuf.back()[1] = static_cast<char>(('0' + i));
      NamesBuf.back()[2] = '\x00';
      Names.push_back(NamesBuf.back().data());
      ParamTys.push_back(getTypeBuilder().visitType(*Arg.getType()));
      i++;
    }

    FD = createFunctionDecl(TUD, CFName.c_str(), Names, ParamTys, RetTy);
    TUD->addDecl(FD);
  } else if (F.getIntrinsicID() == llvm::Intrinsic::fmuladd) {
    // clang contracts `a * b + c` into llvm.fmuladd by default.  A fused call
    // is a legal choice for fmuladd (LangRef allows either), and fma/fmaf are
    // ordinary C library declarations.
    QualType RetTy = getTypeBuilder().visitType(*F.getReturnType());
    const bool IsFloat = F.getReturnType()->isFloatTy();
    assert((IsFloat || F.getReturnType()->isDoubleTy()) &&
           "fmuladd: only scalar float/double are handled");
    const char *FName = IsFloat ? "fmaf" : "fma";
    if (auto F1 = AM->getFuncDeclaration(FName)) {
      return F1;
    }
    const char *Names[] = {"x", "y", "z"};
    QualType ParamTys[] = {RetTy, RetTy, RetTy};
    FD = createFunctionDecl(TUD, FName, Names, ParamTys, RetTy);
    TUD->addDecl(FD);
  } else {
    // 未知 intrinsic：按 IR 的函数类型声明一个同名函数。以前这里 assert(false)，
    // release 下被编掉后返回 nullptr，调用点再解引用——静默 UB。声明成同名函数
    // 至少让打印可以继续，诊断里会列出这个 intrinsic 的名字。
    if (getOpts().strict) {
      assert(false && "unhandled intrinsic.");
    }
    Diags.warning("", F.getName(),
                  "unhandled intrinsic declared from its IR signature");
    auto CFName = escapeName(F.getName().str());
    llvm::SmallVector<std::string, 4> NameStorage;
    llvm::SmallVector<const char *, 4> Names;
    llvm::SmallVector<QualType, 4> ParamTys;
    for (auto &Arg : F.args()) {
      NameStorage.push_back("a" + std::to_string(Arg.getArgNo()));
      Names.push_back(NameStorage.back().c_str());
      ParamTys.push_back(getTypeBuilder().visitType(*Arg.getType()));
    }
    QualType RetTy = getTypeBuilder().visitType(*F.getReturnType());
    FD = createFunctionDecl(TUD, CFName.c_str(), Names, ParamTys, RetTy,
                            F.isVarArg());
    TUD->addDecl(FD);
  }
  return FD;
}

void SAContext::createDecls() {
  // visit all record definitions
  for (llvm::StructType *Ty : M.getIdentifiedStructTypes()) {
    // 之前这里无条件 errs() 一行 "Creating struct: ..."，交互循环每次重跑都会
    // 刷屏。结构性信息降级成 note，只进诊断 JSON。
    std::string TyText;
    llvm::raw_string_ostream TyOS(TyText);
    TyOS << *Ty;
    TyOS.flush();
    Diags.note("", TyText, "declaring IR struct type");
    // create RecordDecls
    TB.visitStructType(*Ty);
  }

  // TODO: add comments
  // getASTContext().addComment(
  //     clang::RawComment(getASTContext().getSourceManager(),
  //                       clang::SourceRange(), clang::CommentOptions(),
  //                       false));

  auto *TUD = AM->getFunctionDeclarations();
  // create function decls
  for (llvm::Function &F : M) {
    if (F.isIntrinsic()) {
      continue;
    }
    getIdentifierNamer().clearFuncCount();
    // llvm::errs() << "SAContext: Declare Function: " << F.getName() << "\n";

    // create function decl
    clang::IdentifierInfo *II =
        getIdentifierInfo(getIdentifierNamer().getFuncName(F));
    clang::FunctionProtoType::ExtProtoInfo EPI;
    EPI.Variadic = F.isVarArg();
    clang::FunctionDecl *FD = clang::FunctionDecl::Create(
        getASTContext(), TUD, clang::SourceLocation(), clang::SourceLocation(),
        II, TB.getFunctionType(F, EPI), nullptr, getStorageClass(F));

    // create function parameters
    llvm::SmallVector<clang::ParmVarDecl *, 8> Params;
    for (llvm::Argument &Arg : F.args()) {
      clang::IdentifierInfo *ArgII =
          getIdentifierInfo(getIdentifierNamer().getArgName(Arg));
      // 参数声明必须和 FD 的函数类型用同一套 ABI 规则，否则打印出来的
      // 参数类型会和函数类型不一致（`extern int printf(long, ...)`）。
      clang::ParmVarDecl *PVD = clang::ParmVarDecl::Create(
          getASTContext(), FD, clang::SourceLocation(), clang::SourceLocation(),
          ArgII, TB.getParamType(Arg), nullptr, clang::SC_None, nullptr);
      Params.push_back(PVD);
    }
    FD->setParams(Params);
    TUD->addDecl(FD);

    globalDecls.insert(std::make_pair(&F, FD));
  }

  // handle intrinsic functions
  for (llvm::Function &F : M) {
    if (F.getName().starts_with("llvm.dbg") ||
        F.getName().starts_with("llvm.lifetime") ||
        F.getName().starts_with("llvm.assume")) {
      continue;
    }
    if (isHandledOverflowIntrinsic(F)) {
      // handle it at the extractvalue inst.
      continue;
    }
    if (!F.isIntrinsic()) {
      continue;
    }
    // 未使用的 intrinsic 声明不需要进 C 产物：它们的参数/返回类型常常是
    // `<4 x i32>` 这类 C 里没有对应物的向量类型，为它们生成声明只会把
    // 降级占位（char[N]）带进输出，还可能引入非法签名。clang -O2 的 IR 在
    // 标量化后仍保留大量这种残留声明，跳过是安全的：没有调用点。
    if (F.use_empty()) {
      Diags.note("", F.getName(), "skipped unused intrinsic declaration");
      continue;
    }
    clang::FunctionDecl *FD = getIntrinsic(F);

    globalDecls.insert(std::make_pair(&F, FD));
  }

  TUD = AM->getGlobalDefinitions();
  // create global variable decls
  for (llvm::GlobalVariable &GV : M.globals()) {
    if (CT) {
      if (isSPByMetadata(&GV)) {
        if (GV.getNumUses() == 0) {
          continue;
        }
      }
    }
    clang::IdentifierInfo *II =
        getIdentifierInfo(getIdentifierNamer().getGlobName(GV));
    // LLVM 22 global pointers are opaque. Use the stored value type here so
    // array/struct globals keep their real declaration shape.
    QualType StorageTy = TB.visitType(*GV.getValueType());
    QualType PTy =
        StorageTy->getPointeeType().isNull() ? StorageTy : StorageTy->getPointeeType();

    if (!GV.getName().starts_with("table_") && CT != nullptr &&
        CT->hasType(&GV)) {
      QualType RecoveredTy = TB.getType(&GV);
      if (TB.isTypeCompatible(RecoveredTy, PTy)) {
        PTy = RecoveredTy;
      } else {
        QualType RecoveredPointeeTy = RecoveredTy->getPointeeType();
        if (!RecoveredPointeeTy.isNull() &&
            TB.isTypeCompatible(RecoveredPointeeTy, PTy)) {
          PTy = RecoveredPointeeTy;
        } else {
          PTy = RecoveredTy;
        }
      }
    }

    // C 不允许 void 变量。恢复结果是 bottom/void 时（LLVM 22 的不透明指针让
    // `getPointeeType` 拿到 void 很常见），按 IR 值的种类退回 void*/char。
    if (PTy->isVoidType()) {
      Diags.warning("", GV.getName(),
                    "global recovered as void; using pointer/char instead");
      PTy = GV.getValueType()->isPointerTy() ? getASTContext().VoidPtrTy
                                             : getASTContext().CharTy;
    }
    if (GV.isConstant()) {
      PTy = PTy.withConst();
    }
    clang::VarDecl *VD = clang::VarDecl::Create(
        getASTContext(), TUD, clang::SourceLocation(), clang::SourceLocation(),
        II, PTy, nullptr, getStorageClass(GV));

    TUD->addDecl(VD);
    globalDecls.insert(std::make_pair(&GV, VD));
  }

  // create global variable initializers
  // defer because initializer may refer to the address of globals that have not
  // created.
  for (llvm::GlobalVariable &GV : M.globals()) {
    if (!globalDecls.count(&GV)) {
      continue;
    }
    auto VD = getGlobalVarDecl(GV);
    if (GV.hasInitializer()) {
      VD->setInit(
          EB.visitInitializer(GV.getInitializer(), &GV, 0, VD->getType()));
    }
  }
}

void SAFuncContext::run() {
  // will not run over declaration
  assert(!Func.isDeclaration());
  Ctx.getIdentifierNamer().clearFuncCount();
  auto PrevFD = Ctx.getFunctionDecl(Func);
  assert(PrevFD != nullptr && "SAFuncContext::run: FunctionDecl is null, not "
                              "created by `SAContext::createDecls`?");
  // 1. build the CFGBlocks
  CFGBuilder Builder(*this, VarDecls);
  auto *TUD = Ctx.getASTManager().getFunctionDefinitions();

  // create function decl again, and set the previous declaration.
  clang::IdentifierInfo *II =
      Ctx.getIdentifierInfo(getSAContext().getIdentifierNamer().getFuncName(Func));
  clang::FunctionProtoType::ExtProtoInfo EPI;
  EPI.Variadic = Func.isVarArg();
  FD = clang::FunctionDecl::Create(
      getASTContext(), TUD, clang::SourceLocation(), clang::SourceLocation(),
      II, PrevFD->getType(), nullptr, SAContext::getStorageClass(Func));
  FD->setPreviousDeclaration(PrevFD);
  // 复用声明的 ParmVarDecl。以前这里不设置 params：FunctionDecl::getNumParams()
  // 读的是函数类型上的参数个数，而 ParamInfo 是空的，打印时等于越界读，得到
  // 的类型也可能和声明不一致（`void* arg_2` 的声明配 `long arg_2` 的定义）。
  FD->setParams(PrevFD->parameters());

  std::deque<llvm::BasicBlock *> TopoSort;
  for (llvm::po_iterator<llvm::BasicBlock *>
           I = po_begin(&Func.getEntryBlock()),
           IE = po_end(&Func.getEntryBlock());
       I != IE; ++I) {
    TopoSort.push_front(*I);
  }
  for (llvm::BasicBlock *bb : TopoSort) {
    // create initial CFGBlocks by converting each instructions (except for
    // Terminators) to Clang AST
    Builder.run(*bb);
  }
  Cfg->sanityCheck();

  // connect the edges
  // for if block, the true edge comes first in the successor list.
  // for switch block, first successor is the default branch, then the edge
  // sequences matches the switch expr list.
  for (llvm::BasicBlock &bb : Func) {
    auto term = bb.getTerminator();
    for (auto succ : llvm::successors(term)) {
      auto src = getBlock(bb);
      auto dst = getBlock(*succ);
      LLVM_DEBUG(llvm::dbgs() << "Adding edge from " << src->getBlockID()
                              << " to " << dst->getBlockID() << "\n");
      addEdge(src, dst);
    }
  }
  Cfg->sanityCheck();
  materializePhiRewrites();

  // // Create the stub exit block.
  // // TODO the exit block is currently not used. Edges to exit block are not
  // // maintained.
  // CFG::iterator Exit = Cfg->createBlock();
  // Cfg->setExit(*Exit);

  LLVM_DEBUG(llvm::dbgs() << "========" << Func.getName() << ": "
                          << "Before CFGCleaner ========"
                          << "\n");
  LLVM_DEBUG(Cfg->dump(getASTContext().getLangOpts(), getOpts().enableColor));

  // clean up empty blocks
  CFGCleaner CC(*this);
  CC.execute();

  LLVM_DEBUG(llvm::dbgs() << "========" << Func.getName() << ": "
                          << "Before Structural Analysis ========"
                          << "\n");
  LLVM_DEBUG(Cfg->dump(getASTContext().getLangOpts(), getOpts().enableColor));

  // create logical and/or
  CompoundConditionBuilder CCB(*this);
  CCB.execute();

  // ============== structural analysis ==============
  std::string_view StructurerName = getOpts().structurer;
  if (StructurerName.empty() ||
      notdec::backend::structuring::createStructurer(StructurerName) ==
          nullptr) {
    llvm::errs() << "SAFuncContext::run: unknown algorithm: "
                 << getOpts().structurer << "\n";
    std::abort();
  }
  StructuringDriver SA(*this, StructurerName);
  SA.execute();

  LLVM_DEBUG(llvm::dbgs() << "========" << Func.getName() << ": "
                          << "After Structural Analysis ========"
                          << "\n");
  LLVM_DEBUG(Cfg->dump(getASTContext().getLangOpts(), getOpts().enableColor));

  if (Cfg->size() > 1) {
    GotoFallback SA(*this);
    SA.execute();
  }

  // Finalize steps
  // After structural analysis, if things goes well, the CFG should have only
  // one linear block. But we still pick up other blocks if there are any.
  std::set<CFGBlock *> visited;
  std::vector<clang::Stmt *> Stmts = std::move(VarDecls);

  assert(&Cfg->front() == &Cfg->getEntry());
  for (auto BB : *Cfg) {
    // add labelStmt
    StmtCFGPass::addAllStmtTo(BB, Stmts, true);
  }

  // create a compound stmt as function body
  auto CS = clang::CompoundStmt::Create(
      getASTContext(), Stmts, clang::FPOptionsOverride(),
      clang::SourceLocation(), clang::SourceLocation());
  FD->setBody(CS);
  TUD->addDecl(FD);
}

clang::Expr *ExprBuilder::createCompoundLiteralExpr(llvm::Value *Val,
                                                    llvm::User *User,
                                                    long OpInd) {
  auto ObjTy = TB.getType(getExtValuePtr(Val, User, OpInd));
  clang::Expr *ret = new (Ctx) clang::CompoundLiteralExpr(
      clang::SourceLocation(), Ctx.getTrivialTypeSourceInfo(ObjTy), ObjTy,
      clang::VK_LValue, visitValue(Val, User, OpInd), false);
  ret = clang::ImplicitCastExpr::Create(Ctx, ObjTy, clang::CK_LValueToRValue,
                                        ret, nullptr, clang::VK_PRValue,
                                        clang::FPOptionsOverride());
  return ret;
}

clang::Expr *ExprBuilder::visitInsertValueInst(llvm::InsertValueInst &I) {
  // Native summaries commonly build aggregate returns as a linear insertvalue
  // chain over undef. Keep this as a single-level record literal builder; nested
  // aggregate construction still needs a separate, explicit lowering rule.
  auto *StructTy = llvm::dyn_cast<llvm::StructType>(I.getType());
  if (StructTy == nullptr) {
    return nullptr;
  }

  clang::QualType StructQTy = TB.visitStructType(*StructTy);
  auto *RecordTy = StructQTy->getAs<clang::RecordType>();
  if (RecordTy == nullptr) {
    return nullptr;
  }

  llvm::SmallVector<clang::FieldDecl *, 8> Fields;
  for (auto *Field : RecordTy->getDecl()->fields()) {
    Fields.push_back(Field);
  }
  if (Fields.size() != StructTy->getNumElements()) {
    return nullptr;
  }

  llvm::SmallVector<clang::Expr *, 8> Inits(Fields.size(), nullptr);
  llvm::SmallVector<bool, 8> HasInit(Fields.size(), false);
  llvm::Value *Cur = &I;
  while (auto *Insert = llvm::dyn_cast<llvm::InsertValueInst>(Cur)) {
    if (Insert->getNumIndices() != 1) {
      return nullptr;
    }
    unsigned Index = *Insert->idx_begin();
    if (Index >= Inits.size()) {
      return nullptr;
    }
    if (!HasInit[Index]) {
      clang::QualType FieldTy = Fields[Index]->getType();
      Inits[Index] =
          visitValue(Insert->getInsertedValueOperand(), Insert, 1, FieldTy);
      if (Inits[Index] == nullptr) {
        return nullptr;
      }
      HasInit[Index] = true;
    }
    Cur = Insert->getAggregateOperand();
  }

  bool AllFieldsSet = llvm::all_of(HasInit, [](bool Set) { return Set; });
  if (!AllFieldsSet && !llvm::isa<llvm::UndefValue>(Cur)) {
    return nullptr;
  }

  for (unsigned Index = 0; Index < Inits.size(); ++Index) {
    if (Inits[Index] == nullptr) {
      Inits[Index] = getUndef(Fields[Index]->getType());
    }
  }

  auto *Init = new (Ctx) clang::InitListExpr(
      Ctx, clang::SourceLocation(), Inits, clang::SourceLocation());
  return new (Ctx) clang::CompoundLiteralExpr(
      clang::SourceLocation(), Ctx.getTrivialTypeSourceInfo(StructQTy),
      StructQTy, clang::VK_LValue, Init, false);
}

clang::Expr *ExprBuilder::visitValue(llvm::Value *Val, llvm::User *User,
                                     long OpInd, clang::QualType Ty) {
  // if (Ty.isNull()) {
  //   Ty = TB.getType(Val, User, OpInd);
  // }

  clang::Expr *Ret = nullptr;

  // Check for ExprMap
  if (FCtx != nullptr && FCtx->isExpr(Val)) {
    Ret = FCtx->getExpr(Val);
  } else {
    // if (auto V = std::get_if<llvm::Value *>(&Val)) {
    if (Val == nullptr) {
      return nullptr;
    }
    if (llvm::Instruction *Inst =
            llvm::dyn_cast_or_null<llvm::Instruction>(Val)) {
      Ret = visit(*Inst);
    } else if (llvm::Constant *C =
                   llvm::dyn_cast_or_null<llvm::Constant>(Val)) {
      Ret = visitConstant(*C, User, OpInd, Ty);
    } else {
      if (SCtx.getOpts().strict) {
        std::abort();
      }
      // 例如 Function/BasicBlock/Argument 之外的值种类。给出零值兜底并记录，
      // 让整份输出还能继续生成。
      SCtx.getDiagnostics().error(
          FCtx != nullptr ? FCtx->getFunction().getName() : llvm::StringRef(),
          llvmObjToString(Val), "unhandled value kind lowered to a zero value");
      Ret = makeFallbackExpr(*Val, Ty, "unhandled value");
      if (Ret == nullptr) {
        return nullptr;
      }
    }
  }

  // Add cast if needed
  if (!Ty.isNull() && !Ret->getType().isNull()) {
    Ret = TB.checkCast(Ret, Ty);
  }
  return Ret;
}

clang::QualType TypeBuilder::getFunctionType(
    llvm::Function &F, const clang::FunctionProtoType::ExtProtoInfo &EPI) {
  return visitFunctionType(*F.getFunctionType(), EPI, &F);
}

clang::QualType TypeBuilder::reconcileAbiType(llvm::Type *IRTy,
                                              clang::QualType Recovered,
                                              llvm::StringRef FuncName) {
  // ABI 边界上"指针永不打成整数"：IR 说这个参数/返回值是 ptr，就必须打印成
  // 指针类型。恢复结果给出 64 位整数（top:64 / sint:64）时，C 里把它当整数
  // 传递会得到 `printf(long, ...)` 这类既不可读也不可靠的签名。反方向保留
  // 恢复结果（IR 是整数而恢复成指针，正是 PNDiff 要表达的）。
  if (IRTy == nullptr || !IRTy->isPointerTy()) {
    return Recovered;
  }
  if (!Recovered.isNull() && Recovered->isPointerType()) {
    return Recovered;
  }
  if (Diag != nullptr) {
    Diag->note(FuncName, llvmObjToString(IRTy),
               "IR pointer type had a non-pointer recovered type at an ABI "
               "boundary; using void*");
  }
  return Ctx.getPointerType(Ctx.VoidTy);
}

clang::QualType TypeBuilder::getParamType(const llvm::Argument &Arg) {
  return reconcileAbiType(Arg.getType(),
                          getTypeL(const_cast<llvm::Argument *>(&Arg)),
                          Arg.getParent()->getName());
}

clang::QualType TypeBuilder::visitFunctionType(
    llvm::FunctionType &Ty, const clang::FunctionProtoType::ExtProtoInfo &EPI,
    llvm::Function *ActualFunc) {
  llvm::SmallVector<clang::QualType, 8> Args(Ty.getNumParams());
  for (unsigned i = 0; i < Ty.getNumParams(); i++) {
    if (ActualFunc != nullptr) {
      Args[i] = getParamType(*ActualFunc->getArg(i));
    } else {
      Args[i] = visitType(*Ty.getParamType(i));
    }
  }
  clang::QualType RetTy;
  bool InHighType = false;
  if (ActualFunc != nullptr && !ActualFunc->getReturnType()->isVoidTy()) {
    auto RetV = ReturnValue{.Func = ActualFunc};
    if (CT != nullptr && CT->hasType(RetV)) {
      InHighType = true;
      RetTy = reconcileAbiType(ActualFunc->getReturnType(), getTypeL(RetV),
                               ActualFunc->getName());
    }
  }

  if (!InHighType) {
    // if (ActualFunc != nullptr) {
    //   llvm::errs() << "Function: " << ActualFunc->getName()
    //                << " has no return value type in HighTypes"
    //                << "\n";
    // }
    RetTy = visitType(*Ty.getReturnType());
  }
  return Ctx.getFunctionType(RetTy, Args, EPI);
}

clang::RecordDecl *TypeBuilder::createRecordDecl(llvm::StructType &Ty,
                                                 bool isDefinition,
                                                 bool isNotLiteral) {
  clang::IdentifierInfo *II = nullptr;
  if (Ty.hasName()) {
    II = getIdentifierInfo(VN->getStructName(Ty));
  }

  auto TUD = AM->getGlobalDefinitions();
  clang::RecordDecl *prev = nullptr;
  clang::RecordDecl *decl = clang::RecordDecl::Create(
      Ctx, clang::TagTypeKind::Struct, TUD, clang::SourceLocation(),
      clang::SourceLocation(), II, prev);
  // Set free standing so that unnamed struct can be combined:
  // (`struct {int x;} a,b`)
  // This also requires that the var decl uses a ElaboratedType whose owned
  // tag decl is the previous RecordDecl See also
  // https://lists.llvm.org/pipermail/cfe-dev/2021-February/067631.html
  decl->setFreeStanding(isNotLiteral);
  // save to map early so that recursive pointers are allowed, for example:
  // `struct A { struct A *a; };`
  typeMap[&Ty] = decl;
  if (isDefinition) {
    decl->startDefinition();
    for (unsigned i = 0; i < Ty.getNumElements(); i++) {
      auto FieldTy = visitType(*Ty.getElementType(i));
      // TODO handle field name.
      clang::IdentifierInfo *FieldII = getIdentifierInfo(VN->getFieldName(i));
      clang::FieldDecl *FieldDecl = clang::FieldDecl::Create(
          Ctx, decl, clang::SourceLocation(), clang::SourceLocation(), FieldII,
          FieldTy, nullptr, nullptr, false, clang::ICIS_NoInit);
      decl->addDecl(FieldDecl);
    }
    decl->completeDefinition();
  }
  TUD->addDecl(decl);
  return decl;
}

clang::QualType TypeBuilder::visitStructType(llvm::StructType &Ty) {
  // return if is cached in type map
  if (typeMap.find(&Ty) != typeMap.end()) {
    clang::RecordDecl *decl = llvm::cast<clang::RecordDecl>(typeMap[&Ty]);
    // 带 Struct 关键字，否则打印出的 `struct_item *` 在 C 里是未声明的标识符。
    return Ctx.getTagType(clang::ElaboratedTypeKeyword::Struct, std::nullopt,
                          decl, false);
  }
  // if type not visited yet, create it.
  if (Ty.isLiteral()) {
    // Handle unnamed struct definition: (`struct {int x;} a,b`)
    // See also
    // https://lists.llvm.org/pipermail/cfe-dev/2021-February/067631.html
    // create a non-freestanding RecordDecl in place.
    auto decl = createRecordDecl(Ty, true, false);
    // This also requires that the var decl uses a ElaboratedType whose owned
    // tag decl is the previous RecordDecl
    auto ElabTy = Ctx.getTagType(clang::ElaboratedTypeKeyword::Struct,
                                 std::nullopt, decl, true);
    return ElabTy;
  } else {
    // insertion is done in createRecordDecl
    return Ctx.getTagType(clang::ElaboratedTypeKeyword::Struct, std::nullopt,
                          createRecordDecl(Ty, true, true), false);
  }
}

clang::QualType TypeBuilder::getType(ExtValuePtr Val) {
  clang::QualType Ret;
  auto *V = std::get_if<llvm::Value *>(&Val);

  // Override main func sig
  if (V != nullptr) {
    if (auto Arg = llvm::dyn_cast<llvm::Argument>(*V)) {
      if (Arg->getParent()->getName() == "main") {
        if (Arg->getArgNo() == 0) {
          return Ctx.IntTy;
        } else if (Arg->getArgNo() == 1) {
          return Ctx.getPointerType(Ctx.getPointerType(Ctx.CharTy));
        }
      }
    }
  }

  llvm::Function *F;
  if (CT != nullptr && CT->hasType(Val)) {
    Ret = getHighType(Val);
  } else if ((V != nullptr) &&
             (F = llvm::dyn_cast_or_null<llvm::Function>(*V))) {
    llvm::errs()
        << "Warning: getType for function (call getFunctionType instead!): "
        << F->getName() << "\n";
    Ret = getFunctionType(*F, clang::FunctionProtoType::ExtProtoInfo());
    Ret = Ctx.getPointerType(Ret);
  } else {
    Ret = visitType(*notdec::getType(Val));
    // TODO if int type, and if value is negative constant, we use signed type.
  }

  assert(!Ret.isNull() && "TypeBuilder.getType: Ret is null?");
  return Ret;
}

  clang::QualType TypeBuilder::visitType(llvm::Type &Ty) {
  if (Ty.isPointerTy()) {
    // LLVM 22 uses opaque pointers. When IR pointee information is gone,
    // fall back to void* here and rely on recovered high-level types to
    // recover more precise pointee types where available.
    return Ctx.getPointerType(Ctx.VoidTy);
  } else if (Ty.isFunctionTy()) {
    return visitFunctionType(llvm::cast<llvm::FunctionType>(Ty),
                             clang::FunctionProtoType::ExtProtoInfo());
  } else if (Ty.isArrayTy()) {
    return Ctx.getConstantArrayType(visitType(*Ty.getArrayElementType()),
                                    llvm::APInt(32, Ty.getArrayNumElements()),
                                    nullptr, clang::ArraySizeModifier::Normal,
                                    0);
  } else if (Ty.isStructTy()) {
    auto StructTy = llvm::cast<llvm::StructType>(&Ty);
    return visitStructType(*StructTy);
  }
  // simple primitive types
  if (Ty.isFloatTy()) {
    return Ctx.FloatTy;
  } else if (Ty.isDoubleTy()) {
    return Ctx.DoubleTy;
  } else if (Ty.isVoidTy()) {
    return Ctx.VoidTy;
  } else if (Ty.isIntegerTy(1)) {
    return Ctx.IntTy;
    // return Ctx.BoolTy;
  } else if (Ty.isIntegerTy(8)) {
    return Ctx.CharTy;
  }

  if (Ty.isIntegerTy()) {
    // default to signed
    // TODO create unk32
    auto ret = Ctx.getIntTypeForBitwidth(Ty.getIntegerBitWidth(), true);
    if (ret.isNull()) {
      reportTypeFallback(Ty, "no exact integer type for this bit width");
      ret = Ctx.getBitIntType(true, Ty.getIntegerBitWidth());
    }
    return ret;
  }

  // 其余类型（向量、可扩展向量、x86_mmx、token、metadata 等）在 C 里没有
  // 直接对应物。以前这里 abort，一个未使用的向量 intrinsic 声明就能杀掉整份
  // 输出。改成"按大小退化成字节数组"：作为存储类型是合法的 C，作为值类型
  // 也至少能通过打印，配合诊断告诉用户这里是占位。
  reportTypeFallback(Ty, "unsupported IR type lowered to an opaque byte blob");
  if (Ty.isSized()) {
    const uint64_t SizeBytes = DL.getTypeAllocSize(&Ty).getFixedValue();
    if (SizeBytes != 0 && SizeBytes <= std::numeric_limits<unsigned>::max()) {
      return Ctx.getConstantArrayType(Ctx.CharTy,
                                      llvm::APInt(32, SizeBytes), nullptr,
                                      clang::ArraySizeModifier::Normal, 0);
    }
  }
  return Ctx.VoidTy;
}

void TypeBuilder::reportTypeFallback(llvm::Type &Ty, llvm::StringRef Reason) {
  if (Diag == nullptr) {
    return;
  }
  std::string Text;
  llvm::raw_string_ostream OS(Text);
  OS << Ty;
  OS.flush();
  Diag->warning("", Text, Reason.str());
}

// This is separated because zero initializer requires type information
clang::Expr *ExprBuilder::visitInitializer(llvm::Value *Val, llvm::User *User,
                                           long OpInd, clang::QualType Ty) {

  return visitValue(Val, User, OpInd, Ty);
}

clang::Expr *ExprBuilder::getUndef(clang::QualType Ty) {
  if (Ty->isIntegerType()) {
    auto Size = Ctx.getTypeSize(Ty);
    auto Target = SCtx.getIntrinsic("llvm_undef_i" + std::to_string(Size));
    assert(Target != nullptr);
    return clang::CallExpr::Create(Ctx, makeDeclRefExpr(Target), {}, Ty,
                                   clang::VK_PRValue, clang::SourceLocation(),
                                   clang::FPOptionsOverride());
  } else if (Ty->isFloatingType()) {
    auto Target =
        SCtx.getIntrinsic("llvm_undef_f" + std::to_string(Ctx.getTypeSize(Ty)));
    assert(Target != nullptr);
    return clang::CallExpr::Create(Ctx, makeDeclRefExpr(Target), {}, Ty,
                                   clang::VK_PRValue, clang::SourceLocation(),
                                   clang::FPOptionsOverride());
  } else if (auto *RecordTy = Ty->getAs<clang::RecordType>()) {
    // Preserve undef at field granularity instead of silently choosing zero.
    llvm::SmallVector<clang::Expr *, 8> Inits;
    for (auto *Field : RecordTy->getDecl()->fields()) {
      Inits.push_back(getUndef(Field->getType()));
    }
    auto *Init = new (Ctx) clang::InitListExpr(
        Ctx, clang::SourceLocation(), Inits, clang::SourceLocation());
    return new (Ctx) clang::CompoundLiteralExpr(
        clang::SourceLocation(), Ctx.getTrivialTypeSourceInfo(Ty), Ty,
        clang::VK_LValue, Init, false);
  } else if (Ty->isArrayType()) {
    return new (Ctx) clang::ImplicitValueInitExpr(Ty);
  }
  assert(false && "TODO");
}

clang::Expr *ExprBuilder::getNull(clang::QualType Ty) {
  bool isCpp = false;
  if (isCpp) {
    return new (Ctx) clang::CXXNullPtrLiteralExpr(Ty, clang::SourceLocation());
  } else {
    clang::Expr *Zero = clang::IntegerLiteral::Create(
        Ctx, llvm::APInt(32, 0, false), Ctx.IntTy, clang::SourceLocation());
    if (!Ty.isNull()) {
      Zero = createCStyleCastExpr(Ctx, Ty, clang::VK_PRValue,
                                  clang::CK_NullToPointer, Zero);
    }
    return Zero;
  }
}

// 无法转换的值/常量的兜底表达式：标量和指针用 0，其它类型返回 nullptr
// （调用方拿不到表达式时保持旧行为）。诊断由调用方记录。
clang::Expr *ExprBuilder::makeFallbackExpr(llvm::Value &Val, clang::QualType Ty,
                                           llvm::StringRef Reason) {
  if (Ty.isNull()) {
    Ty = TB.visitType(*Val.getType());
  }
  if (Ty.isNull() || Ty->isVoidType()) {
    return nullptr;
  }
  if (auto *FD = FCtx != nullptr ? FCtx->getSAContext().getFunctionDecl(
                                       FCtx->getFunction())
                                 : nullptr) {
    (void)FD;
  }
  if (Ty->isPointerType()) {
    return getNull(Ty);
  }
  if (Ty->isIntegerType()) {
    return clang::IntegerLiteral::Create(Ctx, llvm::APInt(
                                                  Ctx.getTypeSize(Ty), 0, false),
                                         Ty, clang::SourceLocation());
  }
  if (Ty->isFloatingType()) {
    return clang::FloatingLiteral::Create(
        Ctx, llvm::APFloat::getZero(Ctx.getFloatTypeSemantics(Ty)), true, Ty,
        clang::SourceLocation());
  }
  return nullptr;
}

clang::Expr *ExprBuilder::visitConstant(llvm::Constant &C, llvm::User *User,
                                        long OpInd, clang::QualType Ty) {
  // Check HighTypes for possible type.
  auto CT = TB.CT;
  if (CT != nullptr) {
    ExtValuePtr Val = getExtValuePtr(&C, User, OpInd);
    if (CT->hasType(Val)) {
      Ty = CT->getType(Val);
    } else if (CT->hasType(&C)) {
      Ty = CT->getType(&C);
    }
  }

  if (llvm::UndefValue *UV = llvm::dyn_cast<llvm::UndefValue>(&C)) {
    if (Ty.isNull()) {
      Ty = TB.visitType(*UV->getType());
    }
    if (Ty->isPointerType()) {
      return getNull(Ty);
    }
    return getUndef(Ty);
  } else if (llvm::GlobalObject *GO = llvm::dyn_cast<llvm::GlobalObject>(&C)) {
    // global variables and functions
    return addrOf(Ctx, makeDeclRefExpr(SCtx.getGlobalDecl(*GO)));
  } else if (llvm::ConstantAggregate *CA =
                 llvm::dyn_cast<llvm::ConstantAggregate>(&C)) {
    // Struct and array initializers.  The expected type decides the element
    // types: arrays use the element type, records use one field type per
    // operand (global initializers pass the VarDecl's record type), and
    // anything else falls back to untyped elements.
    if (Ty.isNull()) {
      Ty = TB.visitType(*CA->getType());
    }
    llvm::SmallVector<clang::Expr *> vec(CA->getNumOperands());
    if (Ty->isArrayType()) {
      auto ElemTy = Ty->getArrayElementTypeNoTypeQual();
      for (unsigned i = 0; i < CA->getNumOperands(); i++) {
        vec[i] = visitValue(CA->getOperand(i), CA, i,
                            clang::QualType(ElemTy, 0));
      }
    } else if (auto *RT = Ty->getAs<clang::RecordType>()) {
      unsigned i = 0;
      for (clang::FieldDecl *Field : RT->getDecl()->fields()) {
        if (i >= CA->getNumOperands()) {
          break;
        }
        vec[i] = visitValue(CA->getOperand(i), CA, i, Field->getType());
        ++i;
      }
      for (; i < CA->getNumOperands(); ++i) {
        vec[i] = visitValue(CA->getOperand(i), CA, i, clang::QualType());
      }
    } else {
      for (unsigned i = 0; i < CA->getNumOperands(); i++) {
        vec[i] = visitValue(CA->getOperand(i), CA, i, clang::QualType());
      }
    }
    return new (Ctx) clang::InitListExpr(Ctx, clang::SourceLocation(), vec,
                                         clang::SourceLocation());
  } else if (llvm::ConstantDataSequential *CS =
                 llvm::dyn_cast<llvm::ConstantDataSequential>(&C)) {
    // TODO split into multiple C string?
    if (CS->isString()) {
      return clang::StringLiteral::Create(
          Ctx, CS->getAsString(), clang::StringLiteralKind::Ordinary, false,
          Ctx.getStringLiteralArrayType(Ctx.CharTy, CS->getNumElements()),
          {clang::SourceLocation()});
    }
    // struct and array
    llvm::SmallVector<clang::Expr *> vec(CS->getNumElements());
    for (unsigned i = 0; i < CS->getNumElements(); i++) {
      vec[i] =
          visitValue(CS->getElementAsConstant(i), CS, i, clang::QualType());
    }
    return new (Ctx) clang::InitListExpr(Ctx, clang::SourceLocation(), vec,
                                         clang::SourceLocation());
  } else if (llvm::dyn_cast<llvm::ConstantAggregateZero>(&C)) {
    assert(!Ty.isNull() && "ExprBuilder.visitConstant: Ty is null?");
    auto ret = new (Ctx) clang::InitListExpr(Ctx, clang::SourceLocation(), {},
                                             clang::SourceLocation());
    ret->setArrayFiller(new (Ctx) clang::ImplicitValueInitExpr(Ty));
    return ret;
    // We create ImplicitValueInitExpr for zero initializer but it requires
    // type information, so use visitInitializer instead llvm::errs() <<
    // __FILE__ << ":" << __LINE__ << ": "
    //              << "Error: ExprBuilder.visitConstant cannot handle "
    //                 "ConstantAggregateZero, use visitInitializer
    //                 instead.\n";
  } else if (llvm::dyn_cast<llvm::ConstantPointerNull>(&C)) {
    return getNull(Ty);
  } else if (llvm::ConstantInt *CI = llvm::dyn_cast<llvm::ConstantInt>(&C)) {
    auto Val = CI->getValue();
    if (Val.getBitWidth() == 1) {
      bool useBool = true;
      if (useBool) {
        return new (Ctx) clang::CXXBoolLiteralExpr(!Val.isZero(), Ctx.BoolTy,
                                                   clang::SourceLocation());
      } else {
        return createCStyleCastExpr(
            Ctx, Ctx.BoolTy, clang::VK_PRValue, clang::CK_BitCast,
            clang::IntegerLiteral::Create(Ctx,
                                          Val.zext(Ctx.getIntWidth(Ctx.IntTy)),
                                          Ctx.IntTy, clang::SourceLocation()));
      }
    }
    if (Val.getBitWidth() == 1) {
      Val = Val.zext(32);
    }

    if (Ty.isNull()) {
      Ty = getType(CI, User, OpInd);
    }

    // if constant is zero, and type is pointer type, the use nullptr
    if (Ty->isPointerType() || Ty->isArrayType()) {
      if (Val.isZero()) {
        return getNull(Ty);
      }
      // try to get global variable
      clang::Expr *Ret = nullptr;
      if (TB.CT && (Ret = TB.CT->getGlobal(Val.getZExtValue()))) {
        return Ret;
      } else {
        return createCStyleCastExpr(Ctx, Ty, clang::VK_PRValue,
                                    clang::CK_BitCast,
                                    clang::IntegerLiteral::Create(
                                        Ctx, Val, TB.visitType(*CI->getType()),
                                        clang::SourceLocation()));
      }
    }
    if (!Ty->isIntegerType()) {
      return createCStyleCastExpr(
          Ctx, Ty, clang::VK_PRValue, clang::CK_BitCast,
          clang::IntegerLiteral::Create(Ctx, Val, TB.visitType(*CI->getType()),
                                        clang::SourceLocation()));
    }

    // TODO: eliminate Ui8 Ui16 i8 i16 suffix?
    // https://stackoverflow.com/questions/33659846/microsoft-integer-literal-extensions-where-documented
    // if value is negative, create signed literal then cast.
    if (Val.getBitWidth() > 8 && Val.isNegative() &&
        Ty->isUnsignedIntegerType()) {
      auto SignedTy = Ctx.getIntTypeForBitwidth(Val.getBitWidth(), true);
      if (SignedTy.isNull()) {
        SignedTy = Ctx.getBitIntType(false, Val.getBitWidth());
      }
      clang::Expr *Ret = clang::IntegerLiteral::Create(
          Ctx, Val, SignedTy, clang::SourceLocation());
      Ret = createCStyleCastExpr(Ctx, Ty, clang::VK_PRValue, clang::CK_BitCast,
                                 Ret);
      return Ret;
    } else {
      if (Val.getBitWidth() != Ctx.getIntWidth(Ty)) {
        llvm::errs() << "Error: Incorrect int type bitwidth? expect "
                     << Val.getBitWidth() << " but got " << Ctx.getIntWidth(Ty)
                     << "\n";
        Ty = TB.visitType(*CI->getType());
      }
      return clang::IntegerLiteral::Create(Ctx, Val, Ty,
                                           clang::SourceLocation());
    }

  } else if (llvm::ConstantFP *CFP = llvm::dyn_cast<llvm::ConstantFP>(&C)) {
    auto Ty = getType(CFP, User, OpInd);
    if (Ty.isNull()) {
      Ty = TB.visitType(*C.getType());
    }
    if (!Ty->isFloatingType()) {
      llvm::errs() << "Error: ConstantFP is not floating type: " << C << "\n";
      Ty = TB.visitType(*C.getType());
    }
    return clang::FloatingLiteral::Create(Ctx, CFP->getValueAPF(), true, Ty,
                                          clang::SourceLocation());
  } else if (llvm::ConstantExpr *CE = llvm::dyn_cast<llvm::ConstantExpr>(&C)) {
    // https://llvm.org/docs/LangRef.html#constant-expressions
    // handle gep
    if (CE->getOpcode() == llvm::Instruction::GetElementPtr) {
      llvm::StringRef UserFunc;
      if (auto *UI = llvm::dyn_cast_or_null<llvm::Instruction>(User);
          UI != nullptr && UI->getFunction() != nullptr) {
        UserFunc = UI->getFunction()->getName();
      }
      return handleGEP(Ctx, *this, TB, *llvm::cast<llvm::GEPOperator>(CE),
                       UserFunc);
    }
    // handle casts
    switch (CE->getOpcode()) {
    case llvm::Instruction::IntToPtr: {
      auto PtrTy = Ty.isNull() ? TB.visitType(*CE->getType()) : Ty;
      return visitValue(CE->getOperand(0), CE, 0, PtrTy);
    }

    case llvm::Instruction::Trunc:
    case llvm::Instruction::ZExt:
    case llvm::Instruction::SExt:
    case llvm::Instruction::FPTrunc:
    case llvm::Instruction::FPExt:
    case llvm::Instruction::UIToFP:
    case llvm::Instruction::SIToFP:
    case llvm::Instruction::FPToUI:
    case llvm::Instruction::FPToSI:
    case llvm::Instruction::PtrToInt:
    case llvm::Instruction::BitCast:
    case llvm::Instruction::AddrSpaceCast:
      return createCCast(
          Ctx, *this, TB, (llvm::Instruction::CastOps)CE->getOpcode(), CE,
          TB.getType(getExtValuePtr(CE, User, OpInd)),
          visitValue(CE->getOperand(0), CE, 0));

    case llvm::Instruction::ICmp:
    case llvm::Instruction::FCmp:
      {
        auto *TmpInst = CE->getAsInstruction();
        auto *Cmp = llvm::cast<llvm::CmpInst>(TmpInst);
        auto *Ret = handleCmp(Ctx, TB, *this, Cmp->getPredicate(), CE,
                              CE->getOperand(0), CE->getOperand(1));
        TmpInst->deleteValue();
        return Ret;
      }
    case llvm::Instruction::Add:
    case llvm::Instruction::FAdd:
    case llvm::Instruction::Sub:
    case llvm::Instruction::FSub:
    case llvm::Instruction::Mul:
    case llvm::Instruction::FMul:
    case llvm::Instruction::UDiv:
    case llvm::Instruction::SDiv:
    case llvm::Instruction::FDiv:
    case llvm::Instruction::URem:
    case llvm::Instruction::SRem:
    case llvm::Instruction::FRem:
    case llvm::Instruction::Shl:
    case llvm::Instruction::LShr:
    case llvm::Instruction::AShr:
    case llvm::Instruction::And:
    case llvm::Instruction::Or:
    case llvm::Instruction::Xor:
      return handleBinary(Ctx, *this, TB,
                          (llvm::Instruction::BinaryOps)CE->getOpcode(), *CE,
                          CE->getOperand(0), CE->getOperand(1), nullptr);
    default:
      if (SCtx.getOpts().strict) {
        std::abort();
      }
      SCtx.getDiagnostics().warning(
          FCtx != nullptr ? FCtx->getFunction().getName() : llvm::StringRef(),
          llvmObjToString(&C),
          "unsupported constant expression lowered to a zero value");
      if (auto *Fallback = makeFallbackExpr(C, Ty, "constant expression")) {
        return Fallback;
      }
      return nullptr;
    }
  }
  if (SCtx.getOpts().strict) {
    std::abort();
  }
  SCtx.getDiagnostics().warning(
      FCtx != nullptr ? FCtx->getFunction().getName() : llvm::StringRef(),
      llvmObjToString(&C), "unsupported constant lowered to a zero value");
  if (auto *Fallback = makeFallbackExpr(C, Ty, "constant")) {
    return Fallback;
  }
  return nullptr;
}

/// get the label for the block. Create if not exist.
clang::LabelDecl *StmtCFGPass::getBlockLabel(CFGBlock *Blk,
                                                     bool prepend) {
  if (auto label = Blk->getLabel()) {
    return llvm::cast<clang::LabelStmt>(label)->getDecl();
  } else {
    // if prepend and already has a label, return the label
    if (prepend) {
      if (Blk->size() > 0 && Blk->front().getAs<CFGStmt>().has_value()) {
        if (auto label = llvm::dyn_cast<clang::LabelStmt>(
                Blk->front().getAs<CFGStmt>()->getStmt())) {
          return label->getDecl();
        }
      }
    }
    auto &astCtx = FCtx.getASTContext();
    auto bb = FCtx.getBlock(*Blk);
    clang::IdentifierInfo *II = FCtx.getIdentifierInfo(
        getIdentifierNamer().getBlockName(*bb, Blk->getBlockID()));
    auto LabelDecl = clang::LabelDecl::Create(astCtx, FCtx.getFunctionDecl(),
                                              clang::SourceLocation(), II);
    // create LabelStmt
    clang::LabelStmt *LabelStmt = new (astCtx)
        clang::LabelStmt(clang::SourceLocation(), LabelDecl,
                         new (astCtx) clang::NullStmt(clang::SourceLocation()));
    if (prepend) {
      Blk->prependStmt(LabelStmt);
    } else {
      Blk->setLabel(LabelStmt);
    }
    return LabelDecl;
  }
}

SAFuncContext::SAFuncContext(SAContext &Ctx, llvm::Function &Func,
                             llvm::FunctionAnalysisManager &FAM)
    : Ctx(Ctx), Func(Func), FAM(FAM), TB(Ctx.getTypeBuilder()) {
  Cfg = std::make_unique<CFG>();
  Names = std::make_unique<llvm::StringSet<>>();
}

void IdentifierNamer::escapeBuf() {
  for (auto &c : Buf) {
    if (!std::isalnum(c) && c != '_') {
      c = '_';
    }
  }
}

llvm::StringRef IdentifierNamer::getValueName(llvm::Value &Val, const char *prefix,
                                         unsigned int &id) {
  Buf.clear();
  llvm::raw_svector_ostream OS(Buf);
  if (Val.hasName() && !SAContext::isKeyword(Val.getName())) {
    if (std::isdigit(Val.getName().front())) {
      OS << "_";
    }
    OS << Val.getName();
    escapeBuf();

    if (isAllUnderline()) {
      // not a useful name
      Buf.clear();
    }
  }
  if (Buf.empty()) {
    OS << prefix << id++;
  }
  return OS.str();
}

llvm::StringRef IdentifierNamer::getTypeName(llvm::StructType &Ty,
                                        const char *prefix, unsigned int &id) {
  Buf.clear();
  llvm::raw_svector_ostream OS(Buf);
  if (Ty.hasName() && !SAContext::isKeyword(Ty.getName())) {
    OS << Ty.getName();
    escapeBuf();
  } else {
    OS << prefix << id++;
  }
  return OS.str();
}

const Options &SAFuncContext::getOpts() const { return Ctx.getOpts(); }

} // namespace notdec::llvm2c
