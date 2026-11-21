#define DEBUG_TYPE "cfg-builder"

#ifndef NDEBUG
#include <llvm/Support/Debug.h>
#endif

#include "notdec-llvm2c/StructuralAnalysis.h"

#include <clang/AST/Expr.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/Instructions.h>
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

} // namespace notdec::llvm2c
