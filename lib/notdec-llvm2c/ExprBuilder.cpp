#include "notdec-llvm2c/StructuralAnalysis.h"

#include <llvm/IR/Operator.h>

#include "notdec-llvm2c/GEPLowering.h"

#include <clang/AST/Expr.h>
#include <llvm/IR/Constants.h>

#include "notdec-llvm2c/TypeManager.h"
#include "notdec-llvm2c/Utils.h"

namespace notdec::llvm2c {

namespace {

bool IsSyntheticRecordField(TypeBuilder &TB, clang::RecordDecl *RD,
                            clang::FieldDecl *Field) {
  if (Field->isImplicit()) {
    return true;
  }
  return TB.CT != nullptr && TB.CT->isRecoveredRecord(RD) &&
         TB.CT->isSyntheticField(Field);
}

clang::Expr *MakeFieldDesignatedInit(clang::ASTContext &Ctx,
                                     clang::FieldDecl *Field,
                                     clang::Expr *Init) {
  if (Init == nullptr) {
    Init = new (Ctx) clang::ImplicitValueInitExpr(Field->getType());
  }
  llvm::SmallVector<clang::DesignatedInitExpr::Designator> Designators;
  llvm::SmallVector<clang::Expr *> IndexExprs;
  Designators.push_back(
      clang::DesignatedInitExpr::Designator::CreateFieldDesignator(
          Field->getIdentifier(), clang::SourceLocation(),
          clang::SourceLocation()));
  return clang::DesignatedInitExpr::Create(Ctx, Designators, IndexExprs,
                                            clang::SourceLocation(), false,
                                            Init);
}

} // namespace

// ExprBuilder：把 IR 值和常量转成 clang 表达式（含零值兜底、聚合字面量）。
//
// 从 StructuralAnalysis.cpp 拆出来的：这一部分只依赖 ExprBuilder 自己的
// ExprMap/FCtx 和 TypeBuilder，不直接改语句 CFG。
// 成员声明见 StructuralAnalysis.h。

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

clang::Expr *ExprBuilder::visitVAArgInst(llvm::VAArgInst &I) {
  // va_arg 没有对应的 CallInst，InstVisitor 的缺省实现返回 nullptr，
  // visitValue 随后解引用空指针（fmt/join 在这里段错误）。生成
  // clang::VAArgExpr（打印为 __builtin_va_arg(ap, T)）；类型取恢复类型，
  // 没有恢复类型时 TypeBuilder 回退到 IR 类型（i64 -> long）。
  clang::QualType Ty = TB.getType(&I);
  if (Ty.isNull() || Ty->isVoidType()) {
    Ty = TB.visitType(*I.getType());
  }
  clang::Expr *ArgList = visitValue(I.getPointerOperand(), &I, 0);
  if (ArgList == nullptr) {
    // 操作数建不出来时不能造 VAArgExpr（子表达式不可为空），退回零值兜底；
    // 聚合类型兜底不到标量时用 ImplicitValueInitExpr，保证非空返回。
    if (clang::Expr *Fallback = makeFallbackExpr(I, Ty, "va_arg operand")) {
      return Fallback;
    }
    if (!Ty.isNull() && !Ty->isVoidType()) {
      return new (Ctx) clang::ImplicitValueInitExpr(Ty.getNonReferenceType());
    }
    return nullptr;
  }
  if (Ty.isNull() || Ty->isVoidType()) {
    Ty = TB.visitType(*I.getType());
  }
  if (Ty.isNull() || Ty->isVoidType()) {
    return makeFallbackExpr(I, Ty, "va_arg");
  }
  // 数组恢复类型（如窄整型片段降级的 char[N]）不能作 va_arg 的类型实参，
  // 衰变到指针，与 checkCast 对数组目标的处理一致。
  if (Ty->isArrayType()) {
    Ty = Ctx.getDecayedType(Ty);
  }
  // LLVM 的 va_arg 操作数是指向 va_list 对象的指针，而 C 的
  // __builtin_va_arg 要求首个实参本身是 __builtin_va_list 左值。
  // 这里统一规范化为 *(__builtin_va_list *)expr，避免把
  // &notdec_stack_native 或指针形参直接传给 __builtin_va_arg。
  clang::QualType VaListTy = Ctx.getBuiltinVaListType();
  if (!VaListTy.isNull()) {
    clang::QualType VaListPtrTy = Ctx.getPointerType(VaListTy);
    bool AlreadyVaListPtr = false;
    if (ArgList->getType()->isPointerType()) {
      clang::QualType Pointee = ArgList->getType()->getPointeeType();
      AlreadyVaListPtr =
          Ctx.getCanonicalType(Pointee) == Ctx.getCanonicalType(VaListTy);
    }
    if (!AlreadyVaListPtr) {
      clang::QualType ArgTy = ArgList->getType();
      if (!ArgTy->isPointerType() && !ArgTy->isArrayType() &&
          !ArgTy->isIntegerType()) {
        // 意外的聚合值左值：先取址再强转为 __builtin_va_list *。
        if (ArgList->isLValue()) {
          ArgList = addrOf(Ctx, ArgList);
        }
      }
      clang::CastKind CK = ArgList->getType()->isIntegerType()
                               ? clang::CK_IntegralToPointer
                               : clang::CK_BitCast;
      ArgList = createCStyleCastExpr(Ctx, VaListPtrTy, clang::VK_PRValue, CK,
                                     ArgList);
    }
    // 不能走 deref(Ctx, ArgList, true)：它会抵消
    // *(__builtin_va_list *)&x 中的 cast 和取址，退回到原始操作数。
    ArgList = createUnaryOperator(Ctx, ArgList, clang::UO_Deref, VaListTy,
                                  clang::VK_LValue);
  }
  // TypeSourceInfo 必须非空：RecursiveASTVisitor::TraverseVAArgExpr 会直接
  // 解引用 getWrittenTypeInfo()，--filter-unused-definitions 的遍历也一样。
  auto *TSI = Ctx.getTrivialTypeSourceInfo(Ty);
  return new (Ctx) clang::VAArgExpr(clang::SourceLocation(), ArgList, TSI,
                                    clang::SourceLocation(), Ty,
                                    /*IsMS*/ false);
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
  if (Ret == nullptr) {
    // 未处理指令的缺省实现返回 nullptr；不兜底时下一行解引用即崩溃
    // （ExprBuilder: unhandled instruction 之后的 va_arg 段错误点）。
    // 先给零值兜底，仍兜不住时把 nullptr 交给调用方。
    Ret = makeFallbackExpr(*Val, Ty, "unhandled instruction");
    if (Ret == nullptr) {
      return nullptr;
    }
  }
  if (!Ty.isNull() && !Ret->getType().isNull()) {
    Ret = TB.checkCast(Ret, Ty);
  }
  return Ret;
}


// This is separated because zero initializer requires type information
clang::Expr *ExprBuilder::visitInitializer(llvm::Value *Val, llvm::User *User,
                                           long OpInd, clang::QualType Ty) {

  return visitValue(Val, User, OpInd, Ty);
}

clang::Expr *ExprBuilder::getUndef(clang::QualType Ty) {
  if (Ty->isIntegerType()) {
    unsigned Size = Ty->isBooleanType()
                        ? 1
                        : (Ty->isBitIntType() ? Ctx.getIntWidth(Ty)
                                              : Ctx.getTypeSize(Ty));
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
    clang::RecordDecl *RD = RecordTy->getDecl();
    const bool IsUnion = RD->getTagKind() == clang::TagTypeKind::Union;
    llvm::SmallVector<clang::FieldDecl *, 8> RealFields;
    bool SkippedSynthetic = false;
    for (auto *Field : RD->fields()) {
      if (IsSyntheticRecordField(TB, RD, Field)) {
        SkippedSynthetic = true;
        continue;
      }
      RealFields.push_back(Field);
    }
    llvm::SmallVector<clang::Expr *, 8> Inits;
    if (SkippedSynthetic) {
      // 有合成字段时改用指定初始化器：跳过的前导 padding 保持零初始化，
      // 真实字段仍能正确绑定；union 只初始化第一个真实成员。
      if (IsUnion && !RealFields.empty()) {
        RealFields.resize(1);
      }
      for (auto *Field : RealFields) {
        Inits.push_back(MakeFieldDesignatedInit(Ctx, Field,
                                                getUndef(Field->getType())));
      }
    } else {
      for (auto *Field : RealFields) {
        Inits.push_back(getUndef(Field->getType()));
      }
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
  if (!Ty.isNull() && Ty->canDecayToPointerType()) {
    Ty = Ctx.getDecayedType(Ty);
  }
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
      clang::RecordDecl *RD = RT->getDecl();
      const bool IsUnion = RD->getTagKind() == clang::TagTypeKind::Union;
      llvm::SmallVector<clang::FieldDecl *, 8> RealFields;
      bool SkippedSynthetic = false;
      for (clang::FieldDecl *Field : RD->fields()) {
        if (IsSyntheticRecordField(TB, RD, Field)) {
          SkippedSynthetic = true;
          continue;
        }
        RealFields.push_back(Field);
      }
      if (SkippedSynthetic) {
        // IR operand 序号对应 HType 真实字段，而 C 字段列表前面多了合成
        // padding / 匿名 wrapper；用指定初始化器避免把 operand 0 塞给
        // leading_padding_0 或 wrapper，也避免与 union offset>0 成员错位。
        llvm::SmallVector<clang::Expr *, 8> Designated;
        auto AddFieldInit = [&](clang::FieldDecl *Field, unsigned OpIdx) {
          clang::Expr *Init = visitValue(CA->getOperand(OpIdx), CA, OpIdx,
                                         Field->getType());
          Designated.push_back(MakeFieldDesignatedInit(Ctx, Field, Init));
        };
        if (IsUnion) {
          if (!RealFields.empty() && CA->getNumOperands() > 0) {
            AddFieldInit(RealFields.front(), 0);
          }
        } else {
          for (unsigned OpIdx = 0;
               OpIdx < CA->getNumOperands() && OpIdx < RealFields.size();
               ++OpIdx) {
            AddFieldInit(RealFields[OpIdx], OpIdx);
          }
        }
        return new (Ctx) clang::InitListExpr(
            Ctx, clang::SourceLocation(), Designated,
            clang::SourceLocation());
      }
      unsigned i = 0;
      for (clang::FieldDecl *Field : RealFields) {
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

    // 非标准位宽整数常量（i24/i56/i128 等）的恢复类型可能经
    // lowerIntegerFallback 退化成 char[N]。此时位宽与指针宽度不同，
    // 说明它本质是整数常量而非指针，回退到 _BitInt(N) 走整型字面量路径。
    if (Ty->isArrayType() &&
        Val.getBitWidth() != TB.getPointerSizeInBits()) {
      Ty = TB.visitType(*CI->getType());
    }

    // if constant is zero, and type is pointer type, the use nullptr
    if (Ty->isPointerType() || Ty->isArrayType()) {
      if (Val.isZero()) {
        if (Ty->canDecayToPointerType()) {
          Ty = Ctx.getDecayedType(Ty);
        }
        return getNull(Ty);
      }
      // try to get global variable
      clang::Expr *Ret = nullptr;
      if (Val.getActiveBits() <= 64 && TB.CT &&
          (Ret = TB.CT->getGlobal(Val.getZExtValue()))) {
        return Ret;
      } else {
        if (Ty->canDecayToPointerType()) {
          Ty = Ctx.getDecayedType(Ty);
        }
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


ExprBuilder::ExprBuilder(SAFuncContext &FCtx)
    : FCtx(&FCtx), SCtx(FCtx.getSAContext()), Ctx(FCtx.getASTContext()),
      TB(FCtx.getTypeBuilder()) {}

} // namespace notdec::llvm2c
