#include "notdec-llvm2c/StructuralAnalysis.h"

#include <algorithm>

#include <clang/AST/Decl.h>
#include <clang/AST/DeclTemplate.h>
#include <clang/AST/Expr.h>
#include <clang/AST/Type.h>
#include <clang/Basic/TargetInfo.h>
#include <llvm/ADT/APInt.h>
#include <llvm/IR/DerivedTypes.h>

#include "notdec-llvm2c/Passes.h"
#include "notdec-llvm2c/TypeManager.h"
#include "notdec-llvm2c/Utils.h"

namespace notdec::llvm2c {

// TypeBuilder：把 IR 类型和恢复出来的 HType 转成 clang 类型。
//
// 从 StructuralAnalysis.cpp 拆出来的：这一部分只依赖 ASTContext、HTypeResult
// 和恢复侧的 ABI 规则，不碰语句 CFG；和 GEP lowering 一起构成"类型侧"。
// 成员声明见 StructuralAnalysis.h 里的 TypeBuilder。

static bool isIntegerLiteralCastTarget(clang::QualType To) {
  if (!To->isBuiltinType()) {
    return false;
  }
  const auto *BT =
      llvm::dyn_cast<clang::BuiltinType>(To->getCanonicalTypeInternal());
  if (BT == nullptr) {
    return false;
  }
  // StmtPrinter 对 char/short 会打印 i8/Ui16 这类非标准 C 后缀，因此只对
  // int/long/long long 及其无符号版本重建字面量。
  switch (BT->getKind()) {
  case clang::BuiltinType::Int:
  case clang::BuiltinType::UInt:
  case clang::BuiltinType::Long:
  case clang::BuiltinType::ULong:
  case clang::BuiltinType::LongLong:
  case clang::BuiltinType::ULongLong:
    return true;
  default:
    return false;
  }
}

// Hosted C requires `main` to return int.  Only normalize an externally
// visible, non-EVM `main` whose IR signature can be expressed by that C return
// type: the return must be void or scalar integer, and module-internal direct
// call sites must not consume a wider value without a safe truncation to the
// int width.
static bool canNormalizeCMainReturnType(llvm::Function &F) {
  if (F.getName() != "main" || !F.hasExternalLinkage() || F.isIntrinsic()) {
    return false;
  }
  llvm::Module *M = F.getParent();
  if (M == nullptr || isEvmModule(*M)) {
    return false;
  }
  llvm::Type *RetTy = F.getReturnType();
  const bool IsVoid = RetTy->isVoidTy();
  if (!IsVoid && !RetTy->isIntegerTy()) {
    return false;
  }
  const bool WideInteger = !IsVoid && RetTy->getIntegerBitWidth() > 32;
  for (llvm::User *U : F.users()) {
    auto *Call = llvm::dyn_cast<llvm::CallBase>(U);
    if (Call == nullptr || Call->getCalledFunction() != &F) {
      return false;
    }
    if (!WideInteger || Call->use_empty()) {
      continue;
    }
    for (llvm::User *CallUser : Call->users()) {
      auto *Trunc = llvm::dyn_cast<llvm::TruncInst>(CallUser);
      if (Trunc == nullptr ||
          Trunc->getDestTy()->getIntegerBitWidth() > 32) {
        return false;
      }
    }
  }
  return true;
}

clang::Expr *TypeBuilder::checkCast(clang::Expr *Val, clang::QualType To) {
  if (Val == nullptr) {
    return nullptr;
  }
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
  // 整型字面量向标准整型目标的转换若数值无损且类型打印安全，直接重建为
  // 目标类型的字面量，消除 `(unsigned long)72L` 这类冗余强转。
  if (auto *IL = llvm::dyn_cast<clang::IntegerLiteral>(Val)) {
    if (isIntegerLiteralCastTarget(To)) {
      const unsigned ToWidth = Ctx.getIntWidth(To);
      const llvm::APInt Src = IL->getValue();
      const unsigned SrcWidth = Src.getBitWidth();
      const unsigned CmpWidth = std::max(ToWidth, SrcWidth) + 1;
      const bool SrcSigned = IL->getType()->isSignedIntegerType();
      const llvm::APInt V =
          SrcSigned ? Src.sext(CmpWidth) : Src.zext(CmpWidth);
      bool Fits = false;
      if (To->isSignedIntegerType()) {
        const llvm::APInt Min =
            llvm::APInt::getSignedMinValue(ToWidth).sext(CmpWidth);
        const llvm::APInt Max =
            llvm::APInt::getSignedMaxValue(ToWidth).sext(CmpWidth);
        // 精确排除 To 的最小值：它打印成 `-<2^(W-1)>` 后，正号部分的
        // 字面量类型会溢出到更宽类型，可能改变后续运算的符号语义。
        Fits = V.sgt(Min) && V.sle(Max);
      } else {
        const llvm::APInt Max =
            llvm::APInt::getMaxValue(ToWidth).zext(CmpWidth);
        Fits = V.isNonNegative() && V.ule(Max);
      }
      if (Fits) {
        return clang::IntegerLiteral::Create(Ctx, V.trunc(ToWidth), To,
                                             IL->getLocation());
      }
    }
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

clang::QualType TypeBuilder::getFunctionType(
    llvm::Function &F, const clang::FunctionProtoType::ExtProtoInfo &EPI,
    const ExternalDeclPrototypePlan *PrecomputedPlan) {
  return visitFunctionType(*F.getFunctionType(), EPI, &F, PrecomputedPlan);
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

clang::QualType TypeBuilder::getParamType(
    const llvm::Argument &Arg,
    const ExternalDeclPrototypePlan *PrecomputedPlan) {
  if (CT != nullptr && Arg.getParent() != nullptr &&
      Arg.getParent()->isDeclaration()) {
    if (PrecomputedPlan != nullptr) {
      const unsigned Index = Arg.getArgNo();
      if (Index < PrecomputedPlan->ParamTypeOverrides.size() &&
          !PrecomputedPlan->ParamTypeOverrides[Index].isNull()) {
        return PrecomputedPlan->ParamTypeOverrides[Index];
      }
    } else {
      ExternalDeclPrototypePlan Plan = planExternalDeclPrototype(
          *const_cast<llvm::Function *>(Arg.getParent()), *CT, Ctx, Diag);
      const unsigned Index = Arg.getArgNo();
      if (Index < Plan.ParamTypeOverrides.size() &&
          !Plan.ParamTypeOverrides[Index].isNull()) {
        return Plan.ParamTypeOverrides[Index];
      }
    }
  }
  return reconcileAbiType(Arg.getType(),
                          getTypeL(const_cast<llvm::Argument *>(&Arg)),
                          Arg.getParent()->getName());
}

clang::QualType TypeBuilder::visitFunctionType(
    llvm::FunctionType &Ty, const clang::FunctionProtoType::ExtProtoInfo &EPI,
    llvm::Function *ActualFunc,
    const ExternalDeclPrototypePlan *PrecomputedPlan) {
  ExternalDeclPrototypePlan LocalPlan;
  if (PrecomputedPlan == nullptr && ActualFunc != nullptr && CT != nullptr) {
    LocalPlan = planExternalDeclPrototype(*ActualFunc, *CT, Ctx, Diag);
  }
  const ExternalDeclPrototypePlan &ProtoPlan =
      PrecomputedPlan != nullptr ? *PrecomputedPlan : LocalPlan;
  llvm::SmallVector<clang::QualType, 8> Args;
  if (ProtoPlan.ApplyFixedParams) {
    Args.append(ProtoPlan.FixedParamTypes.begin(),
                ProtoPlan.FixedParamTypes.end());
  } else {
    Args.resize(Ty.getNumParams());
    for (unsigned i = 0; i < Ty.getNumParams(); i++) {
      if (i < ProtoPlan.ParamTypeOverrides.size() &&
          !ProtoPlan.ParamTypeOverrides[i].isNull()) {
        Args[i] = ProtoPlan.ParamTypeOverrides[i];
      } else if (ActualFunc != nullptr) {
        Args[i] = getParamType(*ActualFunc->getArg(i), &ProtoPlan);
      } else {
        Args[i] = visitType(*Ty.getParamType(i));
      }
    }
  }
  clang::QualType RetTy;
  bool InHighType = false;
  if (ProtoPlan.ApplyReturnType) {
    InHighType = true;
    RetTy = ProtoPlan.ReturnType;
  } else if (ActualFunc != nullptr &&
      !ActualFunc->getReturnType()->isVoidTy() &&
      !ActualFunc->getReturnType()->isAggregateType()) {
    // A single-slot ReturnValue{.Func, Index=0} describes only field 0 of an
    // aggregate return. Applying it here would collapse the function signature
    // to a scalar while insertvalue / materializeAggregateCallField still
    // expect the aggregate struct type.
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
  if (!RetTy.isNull() && (RetTy->isArrayType() || RetTy->isFunctionType())) {
    if (Diag != nullptr) {
      Diag->warning(
          ActualFunc != nullptr ? ActualFunc->getName() : "",
          clangObjToString(RetTy),
          "function return type cannot be expressed in C; decaying to pointer");
    }
    RetTy = Ctx.getDecayedType(RetTy);
  }
  if (ActualFunc != nullptr && canNormalizeCMainReturnType(*ActualFunc)) {
    RetTy = Ctx.IntTy;
  }
  // NOTE: a variadic-with-no-fixed-parameters type (`declare i64
  // @__uflow(...)`) must stay a FunctionProtoType here -- CFGBuilder
  // cast<FunctionProtoType>s function types unconditionally. The
  // ill-formed `extern T f(...);` spelling is avoided at print time
  // instead (DeclPrinter/TypePrinter emit `()` for this shape).
  return Ctx.getFunctionType(RetTy, Args, EPI);
}

clang::RecordDecl *TypeBuilder::createRecordDecl(llvm::StructType &Ty,
                                                 bool isDefinition,
                                                 bool isNotLiteral) {
  // Every IR struct (including arbitrary literal structs such as
  // `{ i64, i64 }`, not just overflow `{ T, i1 }`) needs a tag name. Without
  // one, global definitions print an empty anonymous `struct { ... };` and
  // later references print invalid C `struct (unnamed)`.
  clang::IdentifierInfo *II = getIdentifierInfo(VN->getStructName(Ty));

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
  // Forward-declare the named record in TypeDeclarations so function
  // declarations (printed before GlobalDefinitions) can refer to the tag at
  // file scope.
  auto *TypeDeclsTUD = AM->getTypeDeclarations();
  clang::RecordDecl *ForwardDecl = clang::RecordDecl::Create(
      Ctx, clang::TagTypeKind::Struct, TypeDeclsTUD, clang::SourceLocation(),
      clang::SourceLocation(), II, nullptr);
  ForwardDecl->setFreeStanding(true);
  TypeDeclsTUD->addDecl(ForwardDecl);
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
  // Define every struct (including literal ones) as a named free-standing
  // definition in GlobalDefinitions. OwnsTag=false keeps references as
  // `struct struct_N` instead of emitting inline anonymous bodies or a
  // duplicate inline definition of an already-defined tag.
  auto decl = createRecordDecl(Ty, true, true);
  return Ctx.getTagType(clang::ElaboratedTypeKeyword::Struct, std::nullopt,
                        decl, false);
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
  if (Ty.isHalfTy()) {
    if (!Ctx.Float16Ty.isNull()) {
      return Ctx.Float16Ty;
    }
    if (!Ctx.HalfTy.isNull()) {
      return Ctx.HalfTy;
    }
    return Ctx.FloatTy;
  } else if (Ty.isBFloatTy()) {
    if (!Ctx.BFloat16Ty.isNull()) {
      return Ctx.BFloat16Ty;
    }
    return Ctx.Float16Ty;
  } else if (Ty.isFloatTy()) {
    return Ctx.FloatTy;
  } else if (Ty.isDoubleTy()) {
    return Ctx.DoubleTy;
  } else if (Ty.isX86_FP80Ty()) {
    return Ctx.LongDoubleTy;
  } else if (Ty.isFP128Ty() || Ty.isPPC_FP128Ty()) {
    if (Ctx.getTargetInfo().hasFloat128Type() && !Ctx.Float128Ty.isNull()) {
      return Ctx.Float128Ty;
    }
    return Ctx.LongDoubleTy;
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

} // namespace notdec::llvm2c
