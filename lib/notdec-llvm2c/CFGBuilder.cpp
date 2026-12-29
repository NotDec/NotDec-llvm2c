#define DEBUG_TYPE "cfg-builder"

#ifndef NDEBUG
#include <llvm/Support/Debug.h>
#endif

#include "notdec-llvm2c/StructuralAnalysis.h"

#include <llvm/ADT/SmallPtrSet.h>
#include <llvm/ADT/SmallVector.h>
#include <clang/AST/Expr.h>
#include <llvm/IR/CFG.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/Intrinsics.h>
#include <llvm/IR/Operator.h>

#include "notdec-llvm2c/CBackendHelpers.h"
#include "notdec-llvm2c/GEPLowering.h"
#include "notdec-llvm2c/TypeManager.h"
#include "notdec-llvm2c/Utils.h"

namespace notdec::llvm2c {

// 按字段序号从 clang 记录体里取字段（IR 结构体元素 <-> 恢复记录字段）。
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

// Lower the value half of an overflow intrinsic result `{ T, i1 }` using the
// same arithmetic lowering as a normal binary operator.
static clang::Expr *buildOverflowIntrinsicValue(
    clang::ASTContext &Ctx, ExprBuilder &EB, TypeBuilder &TB,
    llvm::Instruction::BinaryOps Op, llvm::CallInst &Call,
    clang::QualType TargetTy) {
  llvm::Value *Op0 = Call.getArgOperand(0);
  llvm::Value *Op1 = Call.getArgOperand(1);
  clang::Expr *Binop =
      handleBinary(Ctx, EB, TB, Op, Call, Op0, Op1, nullptr, TargetTy);
  if (Binop == nullptr) {
    return nullptr;
  }
  if (!TargetTy.isNull()) {
    Binop = TB.checkCast(Binop, TargetTy);
  }
  return Binop;
}

// Lower the overflow flag half of an overflow intrinsic result by calling the
// synthetic llvm_<op>_is_overflow_i<BitWidth> helper declared in SAContext.
static clang::Expr *buildOverflowIntrinsicFlag(
    clang::ASTContext &Ctx, ExprBuilder &EB, TypeBuilder &TB,
    SAFuncContext &FCtx, llvm::CallInst &Call, llvm::Function &Target) {
  if (Target.arg_size() < 1) {
    return nullptr;
  }
  auto BitWidth = Target.getArg(0)->getType()->getIntegerBitWidth();
  std::string HelperName =
      overflowIntrinsicHelperPrefix(Target.getIntrinsicID()).str() +
      std::to_string(BitWidth);
  auto FD = FCtx.getSAContext().getIntrinsic(HelperName);
  if (FD == nullptr) {
    return nullptr;
  }
  auto Ty = Ctx.getIntTypeForBitwidth(BitWidth, 1);
  auto Op0 = Call.getArgOperand(0);
  auto Op1 = Call.getArgOperand(1);
  auto Arg0 = EB.visitValue(Op0, &Call, 0);
  if (Arg0 == nullptr) {
    return nullptr;
  }
  Arg0 = TB.checkCast(Arg0, Ty);
  auto Arg1 = EB.visitValue(Op1, &Call, 1);
  if (Arg1 == nullptr) {
    return nullptr;
  }
  Arg1 = TB.checkCast(Arg1, Ty);
  clang::Expr *CallArgsStorage[] = {Arg0, Arg1};
  llvm::ArrayRef<clang::Expr *> CallArgs(CallArgsStorage);
  return clang::CallExpr::Create(
      Ctx, makeDeclRefExpr(FD), CallArgs, FD->getReturnType(),
      clang::VK_PRValue, clang::SourceLocation(),
      clang::FPOptionsOverride());
}

// Materialize the whole `{ T, i1 }` overflow intrinsic result as a C compound
// literal so non-extractvalue users (store/ret/select/call, including the
// aggregate stores introduced by demoteSSA) get a real record expression.
static clang::Expr *buildOverflowIntrinsicAggregate(
    clang::ASTContext &Ctx, ExprBuilder &EB, TypeBuilder &TB,
    SAFuncContext &FCtx, llvm::CallInst &Call,
    llvm::Instruction::BinaryOps Op) {
  auto *Target = Call.getCalledFunction();
  auto *StructTy = llvm::dyn_cast<llvm::StructType>(Call.getType());
  if (Target == nullptr || StructTy == nullptr ||
      StructTy->getNumElements() != 2) {
    return nullptr;
  }
  clang::QualType StructQTy = TB.visitStructType(*StructTy);
  clang::FieldDecl *Field0 = fieldAtIndex(*StructTy, StructQTy, 0);
  clang::FieldDecl *Field1 = fieldAtIndex(*StructTy, StructQTy, 1);
  if (Field0 == nullptr || Field1 == nullptr) {
    return nullptr;
  }
  clang::Expr *Value = buildOverflowIntrinsicValue(
      Ctx, EB, TB, Op, Call, Field0->getType());
  clang::Expr *Overflow =
      buildOverflowIntrinsicFlag(Ctx, EB, TB, FCtx, Call, *Target);
  if (Value == nullptr || Overflow == nullptr) {
    return nullptr;
  }
  Value = TB.checkCast(Value, Field0->getType());
  Overflow = TB.checkCast(Overflow, Field1->getType());
  clang::Expr *Inits[] = {Value, Overflow};
  auto *Init = new (Ctx) clang::InitListExpr(
      Ctx, clang::SourceLocation(), Inits, clang::SourceLocation());
  return new (Ctx) clang::CompoundLiteralExpr(
      clang::SourceLocation(), Ctx.getTrivialTypeSourceInfo(StructQTy),
      StructQTy, clang::VK_LValue, Init, false);
}

static bool hasOnlyDirectExtractValueUsers(const llvm::CallInst &Call) {
  for (const llvm::User *U : Call.users()) {
    auto *Extract = llvm::dyn_cast<llvm::ExtractValueInst>(U);
    if (Extract == nullptr || Extract->getAggregateOperand() != &Call) {
      return false;
    }
  }
  return true;
}

static bool isKeepaliveOrMetadataCall(const llvm::CallBase &Call) {
  const llvm::Function *Target = Call.getCalledFunction();
  if (Target == nullptr) {
    return false;
  }
  llvm::StringRef Name = Target->getName();
  return Name == "notdec.register.native_frame.keep" ||
         Name.starts_with("llvm.dbg") || Name.starts_with("llvm.lifetime");
}

// 仅通过保活/元数据调用（可直接或经由 bitcast/addrspacecast 中转）消费的值
// 不需要在 C 里保留：调用本身被 visitCallInst 跳过，声明/转换也应一起跳过。
static bool hasOnlyKeepaliveOrMetadataUses(
    const llvm::Value &V,
    llvm::SmallPtrSetImpl<const llvm::Value *> &Visited) {
  if (!Visited.insert(&V).second) {
    return true;
  }
  for (const llvm::User *U : V.users()) {
    if (auto *Call = llvm::dyn_cast<llvm::CallBase>(U)) {
      if (isKeepaliveOrMetadataCall(*Call)) {
        continue;
      }
    }
    if (auto *Cast = llvm::dyn_cast<llvm::CastInst>(U)) {
      if ((Cast->getOpcode() == llvm::Instruction::BitCast ||
           Cast->getOpcode() == llvm::Instruction::AddrSpaceCast) &&
          hasOnlyKeepaliveOrMetadataUses(*Cast, Visited)) {
        continue;
      }
    }
    return false;
  }
  return true;
}

// CFGBuilder / LoadExprCreater：把 IR 指令翻译成 clang 语句和表达式，并挂到
// 语句 CFG 上。拆 TU 的依据是它只依赖 CFGBuilder/SAFuncContext 的公开接口
// （addExprOrStmt/addMapping/cacheExpr），不碰结构恢复。
// LoadExprCreater 是 load 的复制/提升辅助，和 load 翻译放在一起。

void CFGBuilder::visitInstruction(llvm::Instruction &I) {
  llvm::errs() << "Warning: CFGBuilder: Cannot handle: " << I << "\n";
  LLVM_DEBUG(std::abort());
}


void CFGBuilder::visitAllocaInst(llvm::AllocaInst &I) {
  // check if the instruction is in the entry block.
  if (isEntryLikeBlock(*I.getParent()) && !I.isArrayAllocation()) {
    // 只被 native_frame.keep / dbg / lifetime 使用的 entry alloca 是死局部
    // 变量（典型是孤立的 notdec_stack.native），不生成 C 声明。
    llvm::SmallPtrSet<const llvm::Value *, 8> Visited;
    if (!I.use_empty() && hasOnlyKeepaliveOrMetadataUses(I, Visited)) {
      return;
    }
    // create a local variable
    auto PTy = FCtx.getTypeBuilder().getType(&I);

    // for array type, we do not need to get pointee type.
    auto VDTy = toLValueType(
        Ctx, PTy->getPointeeType().isNull() ? PTy : PTy->getPointeeType());

    // C 局部变量必须是可实例化的完整对象类型：void、前向不完整类型（例如
    // `typedef struct _notdec_opaque_DIR DIR;` 的 DIR）以及函数类型都不能直接
    // 作为栈槽声明类型（否则会打印出 `void temp_0;` / `DIR buf0;` 等非法 C）。
    auto IsNonInstantiablePointee = [](clang::QualType Ty) {
      return Ty->isVoidType() || Ty->isIncompleteType() ||
             Ty->isFunctionType();
    };
    if (IsNonInstantiablePointee(VDTy)) {
      // 恢复类型不可实例化时，退回 IR 的分配类型；两者都不可表达就退到 char，
      // 至少能打印出合法声明（如 `char buf0[136];`）。
      const bool RecoveredVoid = VDTy->isVoidType();
      VDTy = FCtx.getTypeBuilder().visitType(*I.getAllocatedType());
      if (IsNonInstantiablePointee(VDTy)) {
        VDTy = Ctx.CharTy;
      }
      FCtx.getSAContext().getDiagnostics().note(
          FCtx.getFunction().getName(), llvmObjToString(&I),
          RecoveredVoid
              ? "alloca with unknown pointee type lowered to a byte buffer"
              : "alloca with incomplete/non-instantiable pointee type lowered "
                "to allocated stack buffer type");
    }
    // The stack slot is declared without an initializer and written later
    // through stores. Strip only its top-level const so the slot is writable
    // while pointee const (for example `const char *`) is preserved.
    VDTy = stripTopLevelObjectConst(Ctx, VDTy);

    auto II = FCtx.getIdentifierInfo(
        FCtx.getIdentifierNamer().getTempName(I, VDTy));

    // TODO: ensure that type size is the same to ensure semantic.
    clang::VarDecl *VD = clang::VarDecl::Create(
        Ctx, FCtx.getFunctionDecl(), clang::SourceLocation(),
        clang::SourceLocation(), II, VDTy, nullptr, clang::SC_None);
    // Preserve the LLVM stack-frame provenance explicitly: later interactive
    // renaming may give this local a default name (`buf0`) and the record a
    // user semantic name (`alloc_buffer_frame`), so name heuristics cannot be
    // trusted.  The original alloca name is still available here.
    llvm::StringRef AllocaName = I.getName();
    if (AllocaName.starts_with("notdec_stack") ||
        AllocaName.starts_with("frame") || AllocaName == "stack") {
      FCtx.getSAContext().getASTManager().markStackFrameVarDecl(VD);
    }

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
  if (Ptr == nullptr) {
    FCtx.getSAContext().getDiagnostics().warning(
        FCtx.getFunction().getName(), llvmObjToString(&I),
        "store with a null pointer expression skipped");
    return;
  }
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
    if (Val1 != nullptr && !Val1->getType()->isArrayType()) {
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

  if (Ty.isNull() || Ty->isVoidType()) {
    FCtx.getSAContext().getDiagnostics().warning(
        FCtx.getFunction().getName(), llvmObjToString(&I),
        "store has no valid recovered type; skipped");
    return;
  }
  Ty = toLValueType(Ctx, Ty);
  // Dereferencing a pointer-to-const yields a const lvalue for assignment
  // checks; strip the top-level const so the explicit cast to T * is emitted
  // instead of producing an invalid write through const.
  Ty = stripTopLevelObjectConst(Ctx, Ty);
  if (Val1 == nullptr) {
    Val1 = new (Ctx) clang::ImplicitValueInitExpr(Ty.getNonReferenceType());
  }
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

  // A loaded value is an rvalue: top-level cv qualifiers on the pointee must
  // not turn the cached temporary/local variable into a const object.
  clang::QualType ValueTy = Ty;
  ValueTy = stripTopLevelObjectConst(Ctx, ValueTy);

  // 调用专用函数，暂存到Map同时，存储相关Info
  LoadExprCreater LEC(Ind, getFCtx(), *getBlk(), I, Ptr1, ValueTy);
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

namespace {

// Checks whether the value loaded by L is still valid at InsertLoc (just
// before InsertLoc). We scan backwards from InsertLoc along predecessor edges
// and stop at L (the load itself is before InsertLoc on that path) or at any
// MemoryDef that may clobber L's location.
bool isLoadUnclobberedBefore(const llvm::LoadInst &L,
                             llvm::Instruction *InsertLoc,
                             SAFuncContext &FCtx) {
  if (&L == InsertLoc) {
    return true;
  }
  if (L.isVolatile()) {
    return false;
  }
  auto &MSSAR =
      FCtx.getFAM().getResult<llvm::MemorySSAAnalysis>(FCtx.getFunction());
  auto &MSSA = MSSAR.getMSSA();
  auto Walker = MSSA.getWalker();
  llvm::MemoryLocation Loc = llvm::MemoryLocation::get(&L);

  auto ClobbersLoc = [&](llvm::MemoryAccess *MA) {
    if (!llvm::isa<llvm::MemoryDef>(MA)) {
      return false;
    }
    // The location-aware overload returns the starting MemoryDef itself when
    // it may clobber Loc, otherwise it skips non-aliasing defs.
    return Walker->getClobberingMemoryAccess(MA, Loc) == MA;
  };

  struct ScanPos {
    llvm::BasicBlock *BB;
    llvm::Instruction *StopBefore; // nullptr scans from the block end.
  };
  llvm::SmallVector<ScanPos, 16> Worklist;
  Worklist.push_back({InsertLoc->getParent(), InsertLoc});
  llvm::SmallPtrSet<llvm::BasicBlock *, 16> FullyScanned;
  bool SawLoad = false;

  while (!Worklist.empty()) {
    ScanPos Pos = Worklist.pop_back_val();
    llvm::BasicBlock *BB = Pos.BB;
    if (Pos.StopBefore == nullptr && !FullyScanned.insert(BB).second) {
      continue;
    }
    auto It =
        Pos.StopBefore != nullptr ? Pos.StopBefore->getIterator() : BB->end();
    bool ReachedLoad = false;
    while (It != BB->begin()) {
      --It;
      llvm::Instruction *Inst = &*It;
      if (Inst == &L) {
        ReachedLoad = true;
        SawLoad = true;
        break;
      }
      llvm::MemoryAccess *MA = MSSA.getMemoryAccess(Inst);
      if (MA != nullptr && ClobbersLoc(MA)) {
        return false;
      }
    }
    if (ReachedLoad) {
      continue;
    }
    if (llvm::pred_empty(BB)) {
      // A backward path reached the entry without seeing L, so L does not
      // dominate InsertLoc. Do not clone the load there.
      return false;
    }
    for (llvm::BasicBlock *Pred : llvm::predecessors(BB)) {
      Worklist.push_back({Pred, nullptr});
    }
  }
  return SawLoad;
}

} // namespace

// Checks if this->Load can be moved before InsertLoc
bool LoadExprCreater::canClone(llvm::Instruction *InsertLoc) {
  if (&this->Load == InsertLoc) {
    return true;
  }
  if (!isLoadUnclobberedBefore(this->Load, InsertLoc, FCtx)) {
    return false;
  }

  // Cloning this load also recomputes the C expression for its pointer
  // operand. If that address DAG contains another load that is clobbered
  // before InsertLoc, recomputing the address would read the updated value
  // (e.g. the loop-carried RBP reload after its reg2mem slot is stored).
  // Walk the pointer operand DAG conservatively; PHIs and calls are already
  // materialized separately, so do not follow across them.
  constexpr unsigned MaxAddressDAGNodes = 256;
  llvm::SmallPtrSet<const llvm::Value *, 32> Visited;
  llvm::SmallVector<const llvm::Value *, 32> Worklist;
  Worklist.push_back(this->Load.getPointerOperand());
  while (!Worklist.empty()) {
    const llvm::Value *V = Worklist.pop_back_val();
    if (V == nullptr || !Visited.insert(V).second) {
      continue;
    }
    if (Visited.size() > MaxAddressDAGNodes) {
      return false;
    }
    if (auto *DepLoad = llvm::dyn_cast<llvm::LoadInst>(V)) {
      if (!isLoadUnclobberedBefore(*DepLoad, InsertLoc, FCtx)) {
        return false;
      }
    }
    auto *Inst = llvm::dyn_cast<llvm::Instruction>(V);
    if (Inst == nullptr) {
      continue;
    }
    if (llvm::isa<llvm::PHINode>(Inst) || llvm::isa<llvm::CallBase>(Inst) ||
        llvm::isa<llvm::InvokeInst>(Inst)) {
      continue;
    }
    for (const llvm::Value *Op : Inst->operands()) {
      if (Op == nullptr || llvm::isa<llvm::Constant>(Op) ||
          llvm::isa<llvm::Argument>(Op)) {
        continue;
      }
      Worklist.push_back(Op);
    }
  }
  return true;
}

clang::Expr *LoadExprCreater::getSafeExpr() {
  if (Cached) {
    return Cached;
  }
  auto DRef = FCtx.cacheExpr(Load, E, Blk, Ty, Ind);
  this->Cached = DRef;
  return DRef;
}


void CFGBuilder::visitCmpInst(llvm::CmpInst &I) {
  auto cmp = handleCmp(Ctx, FCtx.getTypeBuilder(), EB, I.getPredicate(), &I,
                       I.getOperand(0), I.getOperand(1));
  addExprOrStmt(I, *cmp);
  return;
}

void CFGBuilder::visitCallInst(llvm::CallInst &I) {
  if (auto Target = I.getCalledFunction()) {
    if (Target->getName() == "notdec.register.native_frame.keep" ||
        Target->getName().starts_with("llvm.dbg") ||
        Target->getName().starts_with("llvm.lifetime") ||
        Target->getName().starts_with("llvm.assume")) {
      return;
    }
    if (isHandledOverflowIntrinsic(*Target)) {
      if (hasOnlyDirectExtractValueUsers(I)) {
        // The extractvalue users below turn the value/overflow parts into C.
        return;
      }
      auto Op = overflowIntrinsicBinaryOp(Target->getIntrinsicID());
      if (Op) {
        if (clang::Expr *Agg = buildOverflowIntrinsicAggregate(
                Ctx, EB, FCtx.getTypeBuilder(), FCtx, I, *Op)) {
          addExprOrStmt(I, *Agg);
          return;
        }
      }
      FCtx.getSAContext().getDiagnostics().warning(
          FCtx.getFunction().getName(), llvmObjToString(&I),
          "failed to lower overflow intrinsic aggregate result");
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
      const auto IntrinsicID = Callee->getIntrinsicID();
      if (IntrinsicID == llvm::Intrinsic::memset ||
          IntrinsicID == llvm::Intrinsic::memcpy ||
          IntrinsicID == llvm::Intrinsic::memmove) {
        // memset/memcpy/memmove 的 IR 签名第 4 个参数是 isvolatile，C 原型
        // 只有 3 个参数；固定裁剪掉多余的 volatile 实参，避免参数错位。
        if (Args.size() > 3) {
          Args.resize(3);
        }
      } else if (FD->param_size() < Args.size()) {
        Args.resize(FD->param_size());
      }
    }

    // Handle argument casts
    auto *FT = llvm::cast<clang::FunctionProtoType>(FunctionType);
    auto Params = FT->getParamTypes();
    for (unsigned i = 0; i < Params.size(); i++) {
      // Params 可能比裁剪后的 Args 多，越界读取 Args[i] 会触发 UB。
      if (i >= Args.size()) {
        break;
      }
      auto ParamTy = Params[i];
      auto &TB = FCtx.getTypeBuilder();
      // 常量实参在 visitValue 时通常按自身的恢复类型（如 i64 -> long）生成
      // 整数字面量，哪怕形参是指针也不会进入 visitConstant 的指针分支。
      // 对非零且落在 MemoryDecl 覆盖范围内的整数常量，这里按指针形参语义
      // 重解析为全局符号；未命中时保留原有整数字面量与强转行为。
      if (ParamTy->isPointerType() && i < I.arg_size()) {
        if (auto *CI =
                llvm::dyn_cast<llvm::ConstantInt>(I.getArgOperand(i))) {
          auto Val = CI->getValue();
          if (!Val.isZero() && Val.getActiveBits() <= 64 && TB.CT) {
            if (auto *Global = TB.CT->getGlobal(Val.getZExtValue())) {
              Args[i] = TB.checkCast(Global, ParamTy);
              continue;
            }
          }
        }
      }
      Args[i] = TB.checkCast(Args[i], ParamTy);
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
    if (!RetTy.isNull() && (RetTy->isArrayType() || RetTy->isFunctionType())) {
      RetTy = Ctx.getDecayedType(RetTy);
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
    }
    // Report non-function-pointer callees using the recovered (pre-cast) type
    // before the cast below repairs it to a function pointer type.
    if (!Ty->isFunctionType()) {
      llvm::errs() << "Warning: indirect call operand is not a function "
                      "pointer, using inferred call type: "
                   << I << "\n";
    }
    CalleeExpr = getTypeBuilder().checkCast(CalleeExpr, FuncPtrTy);
    FRef = CalleeExpr;

    // create func ptr type cast
    // Derive the call's return type from the post-cast function pointer: the
    // cast may repair a wrong recovered signature (for example recovered
    // `void (*)(void)` for `%r = call i64 %fn(...)`). The recovered pre-cast
    // return type is only used to detect a stale `void` signature and route it
    // through the defensive repair below.
    const clang::FunctionType *PostCastFT = nullptr;
    if (FRef != nullptr && FRef->getType()->isPointerType()) {
      PostCastFT =
          FRef->getType()->getPointeeType()->getAs<clang::FunctionType>();
    }
    if (PostCastFT != nullptr) {
      Ret = PostCastFT->getReturnType();
    } else {
      Ret = RetTy;
    }

    // Extra defense for non-void calls: never keep a missing/void C result
    // type. Fall back to the recovered call result type, then the IR result
    // type, and make sure the callee is cast to the matching function pointer.
    // If the recovered (pre-cast) callee signature carries a stale `void`
    // return for a non-void call, route it through the same defensive repair.
    clang::QualType RecoveredRet;
    if (Ty->isFunctionType()) {
      RecoveredRet = llvm::cast<clang::FunctionType>(Ty)->getReturnType();
    }
    if (!I.getType()->isVoidTy() && !RecoveredRet.isNull() &&
        RecoveredRet->isVoidType()) {
      Ret = RecoveredRet;
    }
    if (!I.getType()->isVoidTy() && (Ret.isNull() || Ret->isVoidType())) {
      clang::QualType FallbackRet = RetTy;
      if (FallbackRet.isNull() || FallbackRet->isVoidType()) {
        FallbackRet = getTypeBuilder().visitType(*I.getType());
      }
      if (FallbackRet.isNull() || FallbackRet->isVoidType()) {
        FallbackRet = Ctx.UnsignedLongTy;
      }
      if (!FallbackRet.isNull() && !FallbackRet->isVoidType()) {
        if (FallbackRet->isArrayType() || FallbackRet->isFunctionType()) {
          FallbackRet = Ctx.getDecayedType(FallbackRet);
        }
        Ret = FallbackRet;
        FunctionType = Ctx.getFunctionType(
            Ret, ArgTypes, FunctionProtoType::ExtProtoInfo());
        FuncPtrTy = Ctx.getPointerType(FunctionType);
        if (FRef != nullptr && FRef->getType().getCanonicalType() !=
                                   FuncPtrTy.getCanonicalType()) {
          FRef = getTypeBuilder().checkCast(FRef, FuncPtrTy);
        }
      }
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
  // Aggregate-returning calls must keep the recovered struct return type;
  // casting the whole call result to a scalar HType breaks field accesses at
  // extractvalue/call sites.
  if (!I.getType()->isVoidTy() && !Ret.isNull() && !Ret->isVoidType() &&
      !I.getType()->isAggregateType()) {
    auto Ty2 = getTypeBuilder().getHighType(&I);
    if (!Ty2.isNull()) {
      Call = getTypeBuilder().checkCast(Call, Ty2);
    }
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
    clang::QualType TempTy = stripTopLevelObjectConst(Ctx, StructQTy);
    auto II = FCtx.getIdentifierInfo(
        FCtx.getIdentifierNamer().getTempName(Call, TempTy));
    auto *VD = clang::VarDecl::Create(
        Ctx, FCtx.getFunctionDecl(), clang::SourceLocation(),
        clang::SourceLocation(), II, TempTy, nullptr, clang::SC_None);
    auto *Decl = new (Ctx)
        clang::DeclStmt(clang::DeclGroupRef(VD), clang::SourceLocation(),
                        clang::SourceLocation());
    FCtx.getCFG().getEntry().prependStmt(Decl);

    auto *Assign = createBinaryOperator(
        Ctx, makeDeclRefExpr(VD), Base, clang::BO_Assign, TempTy,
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
        if (Ind == 0) {
          clang::Expr *binop = buildOverflowIntrinsicValue(
              Ctx, EB, FCtx.getTypeBuilder(), *Op, *Call,
              getTypeBuilder().getType(&I));
          if (binop == nullptr) {
            FCtx.getSAContext().getDiagnostics().warning(
                FCtx.getFunction().getName(), llvmObjToString(&I),
                "failed to lower overflow intrinsic value result");
            return;
          }
          addExprOrStmt(I, *binop);
          return;
        } else if (Ind == 1) {
          clang::Expr *Flag = buildOverflowIntrinsicFlag(
              Ctx, EB, FCtx.getTypeBuilder(), FCtx, *Call, *Target);
          if (Flag == nullptr) {
            FCtx.getSAContext().getDiagnostics().warning(
                FCtx.getFunction().getName(), llvmObjToString(&I),
                "failed to lower overflow intrinsic flag result");
            return;
          }
          addExprOrStmt(I, *Flag);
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

void CFGBuilder::visitVAArgInst(llvm::VAArgInst &I) {
  // 之前缺这个入口，InstVisitor 缺省实现只打印 "CFGBuilder: Cannot handle"
  // 后把值留在 ExprMap 之外，随后使用方走 ExprBuilder 拿到 nullptr 而崩溃。
  // 表达式本体由 ExprBuilder 生成（clang::VAArgExpr），这里同其它值指令一样
  // 注册到语句 CFG 上（带副作用/多次使用时由 addExprOrStmt 落地为临时变量）。
  clang::Expr *E = EB.visitVAArgInst(I);
  if (E == nullptr) {
    FCtx.getSAContext().getDiagnostics().warning(
        FCtx.getFunction().getName(), llvmObjToString(&I),
        "va_arg without an expression skipped");
    return;
  }
  addExprOrStmt(I, *E);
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


void CFGBuilder::visitCastInst(llvm::CastInst &I) {
  // Ignore reg2mem alloca point inserted by reg2mem.
  if (I.getNumUses() == 0 && I.getName().starts_with("reg2mem alloca point")) {
    return;
  }
  if (!I.use_empty() &&
      (I.getOpcode() == llvm::Instruction::BitCast ||
       I.getOpcode() == llvm::Instruction::AddrSpaceCast)) {
    llvm::SmallPtrSet<const llvm::Value *, 8> Visited;
    if (hasOnlyKeepaliveOrMetadataUses(I, Visited)) {
      return;
    }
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
  } else if (FCtx.getFunction().getName() == "main" &&
             !FCtx.getFunctionDecl()->getReturnType()->isVoidType()) {
    // A `void main` (normalized to C `int main`) falls through on `ret void`.
    clang::QualType RetTy = FCtx.getFunctionDecl()->getReturnType();
    clang::Expr *Zero = clang::IntegerLiteral::Create(
        Ctx, llvm::APInt(Ctx.getIntWidth(Ctx.IntTy), 0, false), Ctx.IntTy,
        clang::SourceLocation());
    retVal = getTypeBuilder().checkCast(Zero, RetTy);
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
  clang::QualType RTy;
  if (I.getType()->isAggregateType()) {
    // A single recovered scalar/pointer slot cannot describe an aggregate
    // select result (e.g. `{ i64, i1 }` from overflow intrinsics): keep the IR
    // aggregate type instead of casting struct literals through char*.
    RTy = TB.visitType(*I.getType());
  } else {
    RTy = TB.getTypeL(&I);
  }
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
  const bool DelayPointerCast =
      !RTy.isNull() && RTy->isPointerType() && !RTy->isRecordType();
  const clang::QualType BranchHint =
      DelayPointerCast ? clang::QualType() : RTy;
  clang::Expr *tr = EB.visitValue(I.getTrueValue(), &I, 1, BranchHint);
  clang::Expr *fl = EB.visitValue(I.getFalseValue(), &I, 2, BranchHint);
  if ((RTy.isNull() || !RTy->isRecordType()) && tr != nullptr &&
      fl != nullptr && tr->getType()->isRecordType() &&
      fl->getType()->isRecordType() &&
      TB.isTypeCompatible(tr->getType(), fl->getType())) {
    RTy = tr->getType();
  }
  if (DelayPointerCast && tr != nullptr && fl != nullptr) {
    auto DecayBranchType = [&](clang::QualType Ty) {
      if (!Ty.isNull() && (Ty->isArrayType() || Ty->canDecayToPointerType())) {
        return Ctx.getDecayedType(Ty);
      }
      return Ty;
    };
    clang::QualType TrTy = DecayBranchType(tr->getType());
    clang::QualType FlTy = DecayBranchType(fl->getType());
    // Only adopt a branch type as the conditional result when it is still a
    // pointer type: two null pointer branches can lower to bare integer 0,
    // which must not degrade the select's pointer result type.
    if (!TrTy.isNull() && TrTy->isPointerType() &&
        TB.isTypeCompatible(FlTy, TrTy)) {
      RTy = TrTy;
    } else if (!FlTy.isNull() && FlTy->isPointerType() &&
               TB.isTypeCompatible(TrTy, FlTy)) {
      RTy = FlTy;
    }
  }
  if (!RTy.isNull()) {
    tr = TB.checkCast(tr, RTy);
    fl = TB.checkCast(fl, RTy);
  }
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

} // namespace notdec::llvm2c
