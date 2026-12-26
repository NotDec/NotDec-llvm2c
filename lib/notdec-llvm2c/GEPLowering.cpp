#include "notdec-llvm2c/GEPLowering.h"

#include <llvm/IR/Operator.h>
#include <llvm/Support/Error.h>

#include "notdec-llvm2c/StructuralAnalysis.h"
#include "notdec-llvm2c/Utils.h"

namespace notdec::llvm2c {

namespace {

// tryHandlePtrAdd 返回的是成员地址表达式（可能带 cast/paren）。找到最终
// 成员访问对应的 FieldDecl，用于过滤 padding/synthetic 字段。
clang::FieldDecl *getGEPMemberTargetField(clang::Expr *E) {
  clang::Expr *Cur = E;
  while (Cur != nullptr) {
    if (auto *Cast = llvm::dyn_cast<clang::CastExpr>(Cur)) {
      Cur = Cast->getSubExpr();
      continue;
    }
    if (auto *Paren = llvm::dyn_cast<clang::ParenExpr>(Cur)) {
      Cur = Paren->getSubExpr();
      continue;
    }
    if (auto *UO = llvm::dyn_cast<clang::UnaryOperator>(Cur)) {
      if (UO->getOpcode() == clang::UO_AddrOf) {
        Cur = UO->getSubExpr();
        continue;
      }
    }
    break;
  }
  if (auto *ME = llvm::dyn_cast_or_null<clang::MemberExpr>(Cur)) {
    return llvm::dyn_cast<clang::FieldDecl>(ME->getMemberDecl());
  }
  return nullptr;
}

} // namespace

// 把任意恢复类型的表达式转成目标整型（缺省为指针宽度的 long），用于指针
// 算术索引与比较操作数。指针/数组走 PointerToIntegral，浮点走
// FloatingToIntegral，避免生成 `ptr + ptr` 或 `double >= ptr` 这类非法 C。
clang::Expr *coerceExprToInteger(clang::ASTContext &Ctx, clang::Expr *E,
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
    return createCStyleCastExpr(Ctx, IntTy, clang::VK_PRValue,
                                clang::CK_IntegralCast, E);
  }
  clang::Expr *Src = E;
  if (SrcTy->isArrayType() || SrcTy->isFunctionType()) {
    const clang::CastKind DecayKind = SrcTy->isArrayType()
                                          ? clang::CK_ArrayToPointerDecay
                                          : clang::CK_FunctionToPointerDecay;
    clang::QualType DecayedTy = Ctx.getDecayedType(SrcTy);
    Src = clang::ImplicitCastExpr::Create(
        Ctx, DecayedTy, DecayKind, Src, nullptr, clang::VK_PRValue,
        clang::FPOptionsOverride());
    SrcTy = Src->getType();
  }
  if (SrcTy->isAnyPointerType() || SrcTy->isNullPtrType()) {
    return createCStyleCastExpr(Ctx, IntTy, clang::VK_PRValue,
                                clang::CK_PointerToIntegral, Src);
  }
  if (SrcTy->isFloatingType()) {
    return createCStyleCastExpr(Ctx, IntTy, clang::VK_PRValue,
                                clang::CK_FloatingToIntegral, Src);
  }
  if (SrcTy->isEnumeralType() || SrcTy->isBooleanType()) {
    return createCStyleCastExpr(Ctx, IntTy, clang::VK_PRValue,
                                clang::CK_IntegralCast, Src);
  }
  return createCStyleCastExpr(Ctx, IntTy, clang::VK_PRValue,
                              clang::CK_BitCast, Src);
}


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
  // Keep the full QualType through the traversal: qualifiers on the base
  // object (e.g. const struct S * or const char (*)[N]) must reach the final
  // member/subscript lvalue so stores can cast away const explicitly.
  clang::QualType Ty = Val->getType();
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
      const auto *PointerTy = Ty->getAs<clang::PointerType>();
      if (PointerTy == nullptr) {
        Why = "base expression is not a pointer";
        return nullptr;
      }
      clang::QualType PointeeTy = PointerTy->getPointeeType();
      auto CTSize = ClangSize(PointeeTy);
      auto IRStep = IRSize(IRTy);
      if (!CTSize || !IRStep || *CTSize != *IRStep) {
        Why = "pointer step size does not match the GEP source element type";
        return nullptr;
      }
      Ty = PointeeTy;
      if (IsZeroIndex(Index)) {
        Val = deref(Ctx, Val);
      } else {
        clang::Expr *IntIndex = Index;
        if (Index != nullptr && !Index->getType()->isIntegerType()) {
          IntIndex = coerceExprToInteger(Ctx, Index, clang::QualType());
        }
        Val = createBinaryOperator(Ctx, Val, IntIndex, clang::BO_Add,
                                   Val->getType(), clang::VK_LValue);
        Val = deref(Ctx, Val);
      }
      continue;
    }

    if (const clang::ArrayType *ArrayTy = Ctx.getAsArrayType(Ty)) {
      clang::QualType ElemTy = ArrayTy->getElementType();
      auto *IRArray = llvm::dyn_cast<llvm::ArrayType>(IRTy);
      auto *IRVector = llvm::dyn_cast<llvm::VectorType>(IRTy);
      auto IRStep = IRArray != nullptr
                        ? IRSize(IRArray->getElementType())
                        : (IRVector != nullptr
                               ? IRSize(llvm::cast<llvm::VectorType>(IRTy)
                                            ->getElementType())
                               : std::nullopt);
      auto CTSize = ClangSize(ElemTy);
      if (!IRStep || !CTSize || *CTSize != *IRStep) {
        Why = "array element size does not match the GEP element type";
        return nullptr;
      }
      Ty = ElemTy;
      IRTy = IRArray != nullptr ? IRArray->getElementType()
                                : llvm::cast<llvm::VectorType>(IRTy)
                                      ->getElementType();
      Val = new (Ctx) clang::ArraySubscriptExpr(
          addParenthesis<ArraySubscriptExpr>(Ctx, Val, false), Index,
          ElemTy, clang::VK_LValue, clang::OK_Ordinary,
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
      // union 的字段都从偏移 0 解释，不能按 IR struct 元素序号映射到字段；
      // 带合成前导 padding / 匿名 wrapper implicit 字段的 recovered record
      // 的 C 字段序号也与 IR struct 序号错位，统一退回字节偏移 GEP。
      if (Decl->getTagKind() == clang::TagTypeKind::Union) {
        Why = "record is a union; using byte-offset GEP";
        return nullptr;
      }
      const bool IsRecovered =
          TB.CT != nullptr && TB.CT->isRecoveredRecord(Decl);
      if (IsRecovered) {
        auto FirstField = Decl->field_begin();
        if (FirstField == Decl->field_end() || FirstField->isImplicit() ||
            !TB.CT->isMappedField(*FirstField) ||
            TB.CT->isSyntheticField(*FirstField)) {
          Why = "record has a synthetic leading field; using byte-offset GEP";
          return nullptr;
        }
      }
      if (IndexNum >= Decl->getNumFields() ||
          IndexNum >= IRStruct->getNumElements()) {
        Why = "struct field index is out of range";
        return nullptr;
      }
      clang::FieldDecl *TargetField = nullptr;
      auto FieldIt = Decl->field_begin();
      std::advance(FieldIt, IndexNum);
      TargetField = *FieldIt;
      if (TargetField == nullptr || TargetField->isImplicit() ||
          (IsRecovered && TB.CT->isSyntheticField(TargetField))) {
        Why = "struct field index resolves to a synthetic/implicit field";
        return nullptr;
      }
      auto CTSize = ClangSize(TargetField->getType());
      auto IRStep = IRSize(IRStruct->getElementType(IndexNum));
      if (!CTSize || !IRStep || *CTSize != *IRStep) {
        Why = "struct field size does not match the GEP field type";
        return nullptr;
      }
      Val = createMemberExpr(Ctx, Val, TargetField);
      Ty = Val->getType();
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

  clang::QualType PtrDiffTy = Ctx.getIntPtrType();
  if (PtrDiffTy.isNull()) {
    PtrDiffTy = Ctx.LongTy;
  }
  auto MakeOffsetLiteral = [&](int64_t Value) -> clang::Expr * {
    return clang::IntegerLiteral::Create(
        Ctx, llvm::APInt(64, static_cast<uint64_t>(Value), /*isSigned=*/true),
        PtrDiffTy, clang::SourceLocation());
  };
  auto WidenToPtrDiff = [&](clang::Expr *E) -> clang::Expr * {
    if (E == nullptr) {
      return nullptr;
    }
    if (E->getType()->isIntegerType()) {
      if (Ctx.getTypeSize(E->getType()) == Ctx.getTypeSize(PtrDiffTy)) {
        return E;
      }
      return createCStyleCastExpr(Ctx, PtrDiffTy, clang::VK_PRValue,
                                  clang::CK_IntegralCast, E);
    }
    return coerceExprToInteger(Ctx, E, PtrDiffTy);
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


clang::Expr *TypeBuilder::ptrAdd(clang::Expr *Val, clang::Expr *Index) {
  if (CT) {
    return CT->handlePtrAdd(Val, Index);
  } else {
    if (Index != nullptr && !Index->getType()->isIntegerType()) {
      Index = coerceExprToInteger(Ctx, Index, Ctx.getIntPtrType());
    }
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
  clang::Expr *OrigVal = Val;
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

  // 常量 i8 字节 GEP 在按值内嵌 struct 的栈帧上很常见（字段的地址），
  // 若基址仍是 record 指针，先尝试按恢复布局还原成成员访问；失败（含
  // padding/synthetic 目标）再回退到字节偏移形式。
  if (IsByteGEP && TB.CT != nullptr && Indices.size() == 1 &&
      Indices[0] != nullptr && OrigVal != nullptr &&
      OrigVal->getType()->isPointerType() &&
      !OrigVal->getType()->isVoidPointerType()) {
    auto *CI = llvm::dyn_cast<llvm::ConstantInt>(*I.idx_begin());
    if (CI != nullptr && CI->getSExtValue() > 0) {
      clang::QualType CanonPointee = Ctx.getCanonicalType(
          OrigVal->getType()->getPointeeType());
      if (auto *RT = llvm::dyn_cast<clang::RecordType>(
              CanonPointee.getTypePtr())) {
        clang::RecordDecl *Decl = RT->getDecl();
        if (Decl != nullptr && Decl->getDefinition() != nullptr) {
          clang::Expr *Candidate =
              TB.CT->tryHandlePtrAdd(OrigVal, Indices[0], /*Quiet=*/true);
          if (Candidate != nullptr && Candidate->getType()->isPointerType()) {
            clang::FieldDecl *Target = getGEPMemberTargetField(Candidate);
            if (Target != nullptr && TB.CT->isMappedField(Target) &&
                !TB.CT->isSyntheticField(Target) &&
                !TB.CT->isPaddingField(Target)) {
              return Candidate;
            }
          }
        }
      }
    }
  }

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

} // namespace notdec::llvm2c
