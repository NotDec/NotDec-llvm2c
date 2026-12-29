#include "notdec-llvm2c/TypeManager.h"
#include "CCodeTransform.h"
#include "DependencyVisitors.h"
#include "notdec-backends/Core/HType.h"
#include "notdec-backends/Core/StructManager.h"
#include "StructuralAnalysis.h"
#include "Utils.h"
#include <cassert>
#include <cstdlib>
#include <clang/AST/ASTContext.h>
#include <clang/AST/Attr.h>
#include <clang/AST/Decl.h>
#include <clang/AST/DeclCXX.h>
#include <clang/AST/DeclTemplate.h>
#include <clang/AST/Expr.h>
#include <clang/AST/OperationKinds.h>
#include <clang/AST/Type.h>
#include <clang/Basic/TargetInfo.h>
#include <clang/Basic/Specifiers.h>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <limits>
#include <llvm/ADT/APFloat.h>
#include <llvm/ADT/APInt.h>
#include <llvm/ADT/ArrayRef.h>
#include <llvm/Support/Casting.h>
#include <llvm/Support/Endian.h>
#include <llvm/Support/Error.h>
#include <llvm/Support/ErrorHandling.h>
#include <llvm/Support/raw_ostream.h>
#include <llvm/IR/Instructions.h>
#include <optional>
#include <variant>
#include <vector>

namespace notdec::llvm2c {

clang::Expr *coerceExprToInteger(clang::ASTContext &Ctx, clang::Expr *E,
                                 clang::QualType IntTy);

namespace {

std::string sanitizeSingleLine(llvm::StringRef Text);
std::string formatIRTypeForValue(const ExtValuePtr &Val);
bool canLowerToClangType(const HType *Ty);

template <typename T> T *getClangDecl(void *Ptr) {
  return llvm::cast<T>(static_cast<clang::Decl *>(Ptr));
}

} // namespace

clang::QualType removeArrayType(clang::ASTContext &Ctx, clang::QualType Ty) {
  unsigned Quals = Ty.getQualifiers().getFastQualifiers();
  if (Ty->isArrayType()) {
    return clang::QualType(Ty->getArrayElementTypeNoTypeQual(), Quals);
  }
  if (Ty->isPointerType()) {
    return clang::QualType(
        Ctx.getPointerType(removeArrayType(Ctx, Ty->getPointeeType()))
            .getTypePtr(),
        Quals);
  }
  return Ty;
}

clang::QualType toLValueType(clang::ASTContext &Ctx, clang::QualType Ty) {
  if (Ty->isArrayType()) {
    return Ty;
  } else {
    return removeArrayType(Ctx, Ty);
  }
}

bool ClangTypeResult::hasType(ExtValuePtr Val) {
  return Result->hasDefaultValueType(Val);
}

clang::QualType ClangTypeResult::getType(ExtValuePtr Val) {
  auto *Ty = Result->getDefaultValueType(Val);
  assert(Ty != nullptr && "ClangTypeResult::getType: missing default type");
  return convertType(Ty);
}

void ClangTypeResult::writeValueCTypes(llvm::StringRef Path) {
  std::error_code EC;
  llvm::raw_fd_ostream Out(Path, EC);
  if (EC) {
    llvm::errs() << "Cannot open output file " << Path << ": " << EC.message()
                 << "\n";
    return;
  }

  struct ValueCTypeEntry {
    std::string Stable;
    std::string Line;
  };

  std::vector<ValueCTypeEntry> Entries;
  Entries.reserve(Result->ValueTypesLower.size());
  for (const auto &Ent : Result->ValueTypesLower) {
    const auto &Value = Ent.first;
    if (auto V = std::get_if<llvm::Value *>(&Value); V != nullptr && *V == nullptr) {
      continue;
    }
    HType *HTy = Result->getDefaultValueType(Value);
    std::string Stable = toStableString(Value);
    std::string Verbose = sanitizeSingleLine(toString(Value, true));
    std::string Line = Result->ContraVariantValues.count(Value) != 0 ? "[-]" : "[+]";
    Line += " ";
    Line += Stable;
    if (!Verbose.empty() && Verbose != Stable) {
      Line += " (" + Verbose + ")";
    }
    Line += " => ";
    if (HTy != nullptr && canLowerToClangType(HTy)) {
      Line += sanitizeSingleLine(clangObjToString(convertType(HTy)));
    } else {
      Line += "<unlowered>";
    }
    Line += " ; ir=" + formatIRTypeForValue(Value);
    Line += " ; htype=";
    Line += HTy == nullptr ? "<null>" : sanitizeSingleLine(HTy->getAsString());
    Entries.push_back({Stable, std::move(Line)});
  }

  std::sort(Entries.begin(), Entries.end(),
            [](const ValueCTypeEntry &LHS, const ValueCTypeEntry &RHS) {
              return LHS.Stable < RHS.Stable;
            });

  Out << "# Final Value -> lowered Clang C type mapping\n\n";
  for (const auto &Entry : Entries) {
    Out << Entry.Line << "\n";
  }
  if (Result->MemoryType != nullptr) {
    Out << "\n[memory] <memory> => "
        << (canLowerToClangType(Result->MemoryType)
                ? sanitizeSingleLine(
                      clangObjToString(convertType(Result->MemoryType)))
                : std::string("<unlowered>"))
        << " ; htype="
        << sanitizeSingleLine(Result->MemoryType->getAsString()) << "\n";
  }
}

clang::RecordDecl *createRecordDecl(clang::ASTContext &Ctx,
                                    TranslationUnitDecl *TUD,
                                    clang::TagTypeKind Kind,
                                    llvm::StringRef Name) {
  auto *II = &Ctx.Idents.get(Name);
  // Create a Struct type for it.
  clang::RecordDecl *decl =
      clang::RecordDecl::Create(Ctx, Kind, TUD, clang::SourceLocation(),
                                clang::SourceLocation(), II, nullptr);
  return decl;
}

namespace {

bool useDualPointerTemplateMode() {
  const char *Env = std::getenv("NOTDEC_LLVM2C_DUAL_PTR_TEMPLATE");
  return Env != nullptr && Env[0] != '\0' && Env[0] != '0';
}

std::string sanitizeSingleLine(llvm::StringRef Text) {
  std::string Result = Text.str();
  for (char &Ch : Result) {
    if (Ch == '\n' || Ch == '\r' || Ch == '\t') {
      Ch = ' ';
    }
  }
  return Result;
}

std::string formatIRTypeForValue(const ExtValuePtr &Val) {
  llvm::Type *Ty = nullptr;
  if (auto V = std::get_if<llvm::Value *>(&Val)) {
    if (*V != nullptr) {
      if (auto *F = llvm::dyn_cast<llvm::Function>(*V)) {
        Ty = F->getFunctionType();
      } else {
        Ty = (*V)->getType();
      }
    }
  } else if (auto Ret = std::get_if<ReturnValue>(&Val)) {
    Ty = Ret->Func->getReturnType();
  } else if (auto Const = std::get_if<UConstant>(&Val)) {
    Ty = Const->Val->getType();
  } else if (auto Addr = std::get_if<ConstantAddr>(&Val)) {
    Ty = Addr->Val->getType();
  } else if (auto Stack = std::get_if<StackObject>(&Val)) {
    Ty = Stack->Allocator->getAllocatedType();
  } else if (auto Heap = std::get_if<HeapObject>(&Val)) {
    Ty = Heap->Allocator->getType();
  }
  return Ty == nullptr ? "<null>" : sanitizeSingleLine(llvmObjToString(Ty));
}

bool canLowerToClangTypeImpl(const HType *Ty, std::set<const HType *> &Visited) {
  if (Ty == nullptr) {
    return false;
  }
  if (!Visited.insert(Ty).second) {
    return true;
  }
  if (Ty->isTopType() || Ty->isBottomType() || Ty->isIntType() ||
      Ty->isFloatType() || Ty->isTypeVariableType()) {
    return true;
  }
  if (auto *PT = llvm::dyn_cast<ast::PointerType>(Ty)) {
    return PT->getPointeeType() == nullptr ||
           canLowerToClangTypeImpl(PT->getPointeeType(), Visited);
  }
  if (auto *FT = llvm::dyn_cast<ast::FunctionType>(Ty)) {
    for (auto *Ret : FT->getReturnType()) {
      if (!canLowerToClangTypeImpl(Ret, Visited)) {
        return false;
      }
    }
    for (auto *Param : FT->getParamTypes()) {
      if (!canLowerToClangTypeImpl(Param, Visited)) {
        return false;
      }
    }
    return true;
  }
  if (auto *DPT = llvm::dyn_cast<ast::DualPointerType>(Ty)) {
    bool LoadOK = DPT->getLoadType() == nullptr ||
                  canLowerToClangTypeImpl(DPT->getLoadType(), Visited);
    bool StoreOK = DPT->getStoreType() == nullptr ||
                   canLowerToClangTypeImpl(DPT->getStoreType(), Visited);
    return LoadOK && StoreOK;
  }
  if (auto *Set = llvm::dyn_cast<ast::SetUnionType>(Ty)) {
    for (auto *Term : Set->getTypes()) {
      if (!canLowerToClangTypeImpl(Term, Visited)) {
        return false;
      }
    }
    return true;
  }
  if (auto *Set = llvm::dyn_cast<ast::SetInterType>(Ty)) {
    for (auto *Term : Set->getTypes()) {
      if (!canLowerToClangTypeImpl(Term, Visited)) {
        return false;
      }
    }
    return true;
  }
  if (auto *AT = llvm::dyn_cast<ast::ArrayType>(Ty)) {
    return canLowerToClangTypeImpl(AT->getElementType(), Visited);
  }
  if (auto *RT = llvm::dyn_cast<ast::RecordType>(Ty)) {
    return RT->getDecl() != nullptr && RT->getDecl()->getASTDecl() != nullptr;
  }
  if (auto *UT = llvm::dyn_cast<ast::UnionType>(Ty)) {
    return UT->getDecl() != nullptr && UT->getDecl()->getASTDecl() != nullptr;
  }
  if (auto *TT = llvm::dyn_cast<ast::TypedefType>(Ty)) {
    return TT->getDecl() != nullptr && TT->getDecl()->getASTDecl() != nullptr;
  }
  if (auto *RT = llvm::dyn_cast<ast::RecursiveBindingType>(Ty)) {
    auto *Anchor = RT->getBinder()->getAnchorDecl();
    return Anchor != nullptr && Anchor->getASTDecl() != nullptr;
  }
  if (auto *RT = llvm::dyn_cast<ast::RecursiveRefType>(Ty)) {
    auto *Anchor = RT->getBinder()->getAnchorDecl();
    return Anchor != nullptr && Anchor->getASTDecl() != nullptr;
  }
  return false;
}

bool canLowerToClangType(const HType *Ty) {
  std::set<const HType *> Visited;
  return canLowerToClangTypeImpl(Ty, Visited);
}

clang::QualType lowerIntegerFallback(clang::ASTContext &Ctx, unsigned BitSize,
                                     bool IsSigned) {
  if (BitSize == 0) {
    return Ctx.VoidPtrTy;
  }
  if (BitSize == 1) {
    return getBoolTy(Ctx);
  }
  if (BitSize == 8) {
    return Ctx.CharTy;
  }
  auto Ret = Ctx.getIntTypeForBitwidth(BitSize, IsSigned);
  if (Ret.isNull()) {
    Ret = Ctx.getConstantArrayType(Ctx.CharTy, llvm::APInt(32, BitSize / 8),
                                   nullptr, clang::ArraySizeModifier::Normal,
                                   0);
  }
  return Ret;
}

std::optional<unsigned>
getFallbackBitSize(const std::vector<const ast::TypeVariableType *> &Vars) {
  std::optional<unsigned> Ret;
  for (auto *Var : Vars) {
    auto SizeBits = Var->getSizeBits();
    if (!SizeBits || *SizeBits == 0) {
      continue;
    }
    Ret = Ret ? std::max(*Ret, *SizeBits) : *SizeBits;
  }
  return Ret;
}

std::optional<uint64_t> estimateTypeWidthBitsImpl(
    const HType *Ty, std::set<const HType *> &Visited,
    uint64_t PointerSizeBits, const ast::HTypeContext *HTCtx = nullptr) {
  if (Ty == nullptr) {
    return std::nullopt;
  }
  if (!Visited.insert(Ty).second) {
    return std::nullopt;
  }

  auto EstimateAggregateWidth =
      [](const ast::TypedDecl *Decl) -> std::optional<uint64_t> {
    if (Decl == nullptr) {
      return std::nullopt;
    }
    const auto Range = ast::getRange(Decl);
    if (Range.Start < 0 || Range.Size <= 0) {
      return std::nullopt;
    }
    const uint64_t Start = static_cast<uint64_t>(Range.Start);
    const uint64_t Size = static_cast<uint64_t>(Range.Size);
    const uint64_t Max = std::numeric_limits<uint64_t>::max();
    if (Start > Max - Size) {
      return std::nullopt;
    }
    const uint64_t End = Start + Size;
    if (End > Max / 8) {
      return std::nullopt;
    }
    return End * 8;
  };

  // binarysub 的 PointerType 构造把 (PointerSize, IsConst) 传给了
  // SimpleType(K, Canon, IsConst, BitSize)：存下来的 BitSize 实际是 0/1
  // （isConst），不是指针宽度。若按 SimpleType 处理，结构体指针的估宽会
  // 是 0，同宽整数（如 u64）便能靠“更宽”把它压下去。用目标指针宽度为准。
  if (llvm::isa<ast::PointerType>(Ty)) {
    return PointerSizeBits;
  }
  if (auto *ST = llvm::dyn_cast<ast::SimpleType>(Ty)) {
    return ST->getBitSize();
  }
  if (llvm::isa<ast::DualPointerType>(Ty)) {
    // DualPointerType::getPointerSize() 存的是 pointee 访问宽度 psize
    // (例如 char 指针为 8 bit)，不是指针自身的位宽；与 PointerType 一致
    // 按目标指针宽度估宽，否则 u64 会因为这个偏小的位宽把指针项压下去。
    return PointerSizeBits;
  }
  if (auto *TV = llvm::dyn_cast<ast::TypeVariableType>(Ty)) {
    if (auto SizeBits = TV->getSizeBits()) {
      return *SizeBits;
    }
    return std::nullopt;
  }
  if (auto *RT = llvm::dyn_cast<ast::RecursiveBindingType>(Ty)) {
    return RT->getBinder()->getSizeBits();
  }
  if (auto *RT = llvm::dyn_cast<ast::RecursiveRefType>(Ty)) {
    return RT->getBinder()->getSizeBits();
  }
  if (auto *TT = llvm::dyn_cast<ast::TypedefType>(Ty)) {
    return estimateTypeWidthBitsImpl(TT->getDecl()->getType(), Visited,
                                     PointerSizeBits, HTCtx);
  }
  if (auto *AT = llvm::dyn_cast<ast::ArrayType>(Ty)) {
    auto ElemBits = estimateTypeWidthBitsImpl(AT->getElementType(), Visited,
                                              PointerSizeBits, HTCtx);
    if (!ElemBits || !AT->getNumElements().has_value()) {
      return std::nullopt;
    }
    return (*ElemBits) * (*AT->getNumElements());
  }
  if (auto *Set = llvm::dyn_cast<ast::SetUnionType>(Ty)) {
    std::optional<uint64_t> MaxBits;
    for (auto *Term : Set->getTypes()) {
      auto Bits =
          estimateTypeWidthBitsImpl(Term, Visited, PointerSizeBits, HTCtx);
      if (!Bits) {
        continue;
      }
      MaxBits = MaxBits ? std::max(*MaxBits, *Bits) : *Bits;
    }
    return MaxBits;
  }
  if (auto *Set = llvm::dyn_cast<ast::SetInterType>(Ty)) {
    std::optional<uint64_t> MaxBits;
    for (auto *Term : Set->getTypes()) {
      auto Bits =
          estimateTypeWidthBitsImpl(Term, Visited, PointerSizeBits, HTCtx);
      if (!Bits) {
        continue;
      }
      MaxBits = MaxBits ? std::max(*MaxBits, *Bits) : *Bits;
    }
    return MaxBits;
  }
  if (auto *RT = llvm::dyn_cast<ast::RecordType>(Ty)) {
    auto *Decl = RT->getDecl();
    // 只有完整已知布局的名义 record 才有可靠的整型宽度。普通/匿名
    // struct 的 range 估宽会压过同宽或更窄的指针项，改变 set 降级语义。
    if (HTCtx == nullptr || Decl == nullptr ||
        !HTCtx->isNominalDecl(Decl) || Decl->getFields().empty()) {
      return std::nullopt;
    }
    return EstimateAggregateWidth(Decl);
  }
  return std::nullopt;
}

std::optional<uint64_t> estimateTypeWidthBits(const HType *Ty,
                                              uint64_t PointerSizeBits,
                                              const ast::HTypeContext *HTCtx = nullptr) {
  std::set<const HType *> Visited;
  return estimateTypeWidthBitsImpl(Ty, Visited, PointerSizeBits, HTCtx);
}

// 是否指向（或本身就是）record/union 类型的展开结果。typedef 与 const 的
// canonical 类型已经折叠到被指类型上，这里再显式解开 typedef / 递归绑定，
// 避免别名层挡住“结构体指针”这一最高语义档的判定。
bool isRecordOrUnionTypeImpl(const HType *Ty,
                             std::set<const HType *> &Visited) {
  if (Ty == nullptr) {
    return false;
  }
  Ty = Ty->getCanonicalType();
  if (!Visited.insert(Ty).second) {
    return false;
  }
  if (llvm::isa<ast::RecordType>(Ty) || llvm::isa<ast::UnionType>(Ty)) {
    return true;
  }
  if (auto *TT = llvm::dyn_cast<ast::TypedefType>(Ty)) {
    return isRecordOrUnionTypeImpl(TT->getDecl()->getType(), Visited);
  }
  ast::TypedDecl *Anchor = nullptr;
  if (auto *RB = llvm::dyn_cast<ast::RecursiveBindingType>(Ty)) {
    Anchor = RB->getBinder()->getAnchorDecl();
  } else if (auto *RR = llvm::dyn_cast<ast::RecursiveRefType>(Ty)) {
    Anchor = RR->getBinder()->getAnchorDecl();
  }
  return Anchor != nullptr &&
         (llvm::isa<ast::RecordDecl>(Anchor) ||
          llvm::isa<ast::UnionDecl>(Anchor));
}

bool isRecordOrUnionType(const HType *Ty) {
  std::set<const HType *> Visited;
  return isRecordOrUnionTypeImpl(Ty, Visited);
}

// 同位宽集合类型降级时的语义信息量（数值越大越优先）。位宽仍是第一判据，
// 只有位宽相等（或都未知）才用它打破平局：这样 `u64 & struct Foo*` 不会再
// 因为 u64 排在前面而把结构体指针丢掉，退化成 `unsigned long`。
//   100 指向 Record/Union 的指针（含 DualPointer 的 load/store 指向 struct/union）
//    80 Record/Union/Array/Function、递归聚合体，或其他非 void* 指针
//    60 void* 指针（DualPointer 两侧都为空也按 void* 算）
//    40 FloatingType
//    10 IntegerType / TopType / BottomType
//     0 未知 / 其他（TypeVariable 等）
int getSetLoweringRankImpl(const HType *Ty, std::set<const HType *> &Visited) {
  if (Ty == nullptr) {
    return 0;
  }
  const HType *Canon = Ty->getCanonicalType();
  if (!Visited.insert(Canon).second) {
    return 0;
  }
  if (auto *PT = llvm::dyn_cast<ast::PointerType>(Canon)) {
    HType *Pointee = PT->getPointeeType();
    if (Pointee == nullptr) {
      return 60; // void*
    }
    return isRecordOrUnionType(Pointee) ? 100 : 80;
  }
  if (auto *DPT = llvm::dyn_cast<ast::DualPointerType>(Canon)) {
    if (isRecordOrUnionType(DPT->getLoadType()) ||
        isRecordOrUnionType(DPT->getStoreType())) {
      return 100;
    }
    return (DPT->getLoadType() != nullptr ||
            DPT->getStoreType() != nullptr)
               ? 80
               : 60; // void* 形状的双指针
  }
  if (llvm::isa<ast::RecordType>(Canon) || llvm::isa<ast::UnionType>(Canon) ||
      llvm::isa<ast::ArrayType>(Canon) ||
      llvm::isa<ast::FunctionType>(Canon)) {
    return 80;
  }
  if (llvm::isa<ast::RecursiveBindingType>(Canon) ||
      llvm::isa<ast::RecursiveRefType>(Canon)) {
    return isRecordOrUnionType(Canon) ? 80 : 0;
  }
  if (auto *Set = llvm::dyn_cast<ast::SetUnionType>(Canon)) {
    int Best = 0;
    for (auto *Term : Set->getTypes()) {
      Best = std::max(Best, getSetLoweringRankImpl(Term, Visited));
    }
    return Best;
  }
  if (auto *Set = llvm::dyn_cast<ast::SetInterType>(Canon)) {
    int Best = 0;
    for (auto *Term : Set->getTypes()) {
      Best = std::max(Best, getSetLoweringRankImpl(Term, Visited));
    }
    return Best;
  }
  if (llvm::isa<ast::FloatingType>(Canon)) {
    return 40;
  }
  if (llvm::isa<ast::IntegerType>(Canon) || llvm::isa<ast::TopType>(Canon) ||
      llvm::isa<ast::BottomType>(Canon)) {
    return 10;
  }
  return 0;
}

int getSetLoweringRank(const HType *Ty) {
  std::set<const HType *> Visited;
  return getSetLoweringRankImpl(Ty, Visited);
}

bool IsUnsafeScalarConversion(llvm::Type *ActualTy, clang::QualType ParamQt,
                              const clang::ASTContext &Ctx) {
  if (ActualTy == nullptr || ParamQt.isNull()) {
    return true;
  }
  if (ActualTy->isAggregateType() || ActualTy->isVectorTy() ||
      ActualTy->isVoidTy()) {
    return true;
  }
  if (!ActualTy->isIntegerTy() && !ActualTy->isPointerTy() &&
      !ActualTy->isFloatingPointTy()) {
    return true;
  }
  if (ParamQt->isAggregateType() || ParamQt->isVectorType() ||
      ParamQt->isVoidType()) {
    return true;
  }
  const bool ActualFloat = ActualTy->isFloatingPointTy();
  const bool ParamFloat = ParamQt->isFloatingType();
  if (ActualFloat != ParamFloat) {
    // Never change the ABI register class between integer/pointer and
    // floating point.
    return true;
  }
  if (ActualFloat) {
    return ActualTy->getPrimitiveSizeInBits().getFixedValue() !=
           Ctx.getTypeSize(ParamQt);
  }
  if (ActualTy->isPointerTy() && !ParamQt->isPointerType()) {
    // ABI boundary rule: an IR pointer must not be printed as an integer.
    return true;
  }
  if (ActualTy->isIntegerTy() && ParamQt->isPointerType()) {
    // Integer-to-pointer override is only ABI-safe at the pointer width.
    return ActualTy->getIntegerBitWidth() != Ctx.getTypeSize(ParamQt);
  }
  return false;
}

// C11 pointee qualifier gate.  Recursively walks both canonical pointer
// chains and rejects any conversion that would drop source const/volatile or
// (at deeper levels) add a qualifier that C forbids.  Arrays decay first, and
// target void* is only allowed when the first-level qualifiers are preserved
// (there is no deeper level behind void).
bool IsUnsafePointerQualifierConversion(clang::QualType ActualC,
                                        clang::QualType ParamQt,
                                        const clang::ASTContext &Ctx) {
  if (ActualC.isNull() || ParamQt.isNull()) {
    return true;
  }
  auto Normalize = [&](clang::QualType QT) -> clang::QualType {
    QT = QT.getCanonicalType();
    // Clang's ASTContext::getDecayedType can only be called on array and
    // function types.
    if (QT->isArrayType() || QT->isFunctionType()) {
      QT = Ctx.getDecayedType(QT).getCanonicalType();
    }
    return QT;
  };
  clang::QualType SrcQt = Normalize(ActualC);
  clang::QualType DstQt = Normalize(ParamQt);
  if (!SrcQt->isPointerType() || !DstQt->isPointerType()) {
    return false;
  }
  for (unsigned Depth = 0; Depth < 64; ++Depth) {
    if (!SrcQt->isPointerType() || !DstQt->isPointerType()) {
      return false;
    }
    clang::QualType SrcPte = SrcQt->getPointeeType();
    clang::QualType DstPte = DstQt->getPointeeType();
    const bool SrcConst = SrcPte.isConstQualified();
    const bool SrcVol = SrcPte.isVolatileQualified();
    const bool DstConst = DstPte.isConstQualified();
    const bool DstVol = DstPte.isVolatileQualified();
    if (Depth == 0) {
      // C11 allows adding cv qualifiers to the first pointed-to type but
      // forbids dropping any source qualifier.
      if ((SrcConst && !DstConst) || (SrcVol && !DstVol)) {
        return true;
      }
    } else {
      // At deeper levels C requires exact qualifier agreement; this rejects
      // both const-dropping (const char** -> char**) and unsafe const-adding
      // (char** -> const char**).
      if (SrcConst != DstConst || SrcVol != DstVol) {
        return true;
      }
    }
    clang::QualType SrcPteU =
        SrcPte.getCanonicalType().getUnqualifiedType();
    clang::QualType DstPteU =
        DstPte.getCanonicalType().getUnqualifiedType();
    if (DstPteU->isVoidType()) {
      // void has no deeper pointee levels; first-level qualifiers were
      // already checked above, so const T* -> const void* is accepted while
      // const T* -> void* was rejected.
      return false;
    }
    if (!SrcPteU->isPointerType() || !DstPteU->isPointerType()) {
      if (SrcPteU->isPointerType()) {
        // Target pointer chain ends earlier than the source chain (and is
        // not void): any deeper source cv qualifier would be discarded.
        clang::QualType Cur = SrcPteU;
        while (Cur->isPointerType()) {
          clang::QualType Pte = Cur->getPointeeType();
          if (Pte.isConstQualified() || Pte.isVolatileQualified()) {
            return true;
          }
          Cur = Normalize(Pte).getUnqualifiedType();
        }
      }
      return false;
    }
    SrcQt = SrcPteU;
    DstQt = DstPteU;
  }
  return true;
}

} // namespace

ExternalDeclPrototypePlan
planExternalDeclPrototype(llvm::Function &F, ClangTypeResult &CT,
                          clang::ASTContext &Ctx, CodegenDiagnostics *Diag) {
  ExternalDeclPrototypePlan Plan;
  if (!F.isDeclaration() || F.isIntrinsic()) {
    return Plan;
  }
  const auto *Override = CT.getExternalDeclPrototypeOverride(&F);
  if (Override == nullptr) {
    return Plan;
  }

  auto Note = [&](llvm::StringRef Reason, llvm::StringRef Example) {
    if (Diag != nullptr) {
      Diag->note(F.getName(), Example, Reason);
    }
  };

  // Prototype upgrades are only safe when every use of the declaration is a
  // direct call operand.  Address escaping (global initializer, callback arg,
  // function-pointer cast, etc.) skips the whole upgrade.
  llvm::SmallVector<const llvm::CallBase *, 8> Calls;
  for (const llvm::Use &U : F.uses()) {
    const auto *User = U.getUser();
    const auto *CB = llvm::dyn_cast<llvm::CallBase>(User);
    if (CB == nullptr || CB->getCalledFunction() != &F ||
        &U != &CB->getCalledOperandUse()) {
      Note("skip external prototype upgrade: function address escapes or is "
           "not a direct call",
           llvmObjToString(User));
      return Plan;
    }
    Calls.push_back(CB);
  }

  auto LowerType = [&](HType *T) -> clang::QualType {
    if (T == nullptr || !canLowerToClangType(T)) {
      return clang::QualType();
    }
    return CT.convertExternalPrototypeType(T);
  };
  auto ValidValueType = [&](clang::QualType QT) -> clang::QualType {
    if (QT.isNull()) {
      return clang::QualType();
    }
    if (QT->isArrayType() || QT->isFunctionType()) {
      QT = Ctx.getDecayedType(QT);
    }
    if (QT.isNull() || QT->isVoidType() || QT->isIncompleteType()) {
      return clang::QualType();
    }
    return QT;
  };
  if (Override->ReturnType != nullptr) {
    clang::QualType RetTy = ValidValueType(LowerType(Override->ReturnType));
    if (RetTy.isNull()) {
      Note("skip external prototype return upgrade: summary return type cannot "
           "be lowered to a valid C value type",
           "");
    } else if (F.getReturnType()->isVoidTy()) {
      // Existing path: a void LLVM declaration upgraded to a concrete C
      // return type.
      Plan.ApplyReturnType = true;
      Plan.ReturnType = RetTy;
    } else if (!F.getReturnType()->isAggregateType() &&
               !F.getReturnType()->isVectorTy()) {
      // Authoritative decl_prototype return override for a non-void LLVM
      // declaration (for example a lifted i64 declaration that really
      // returns void*).  It goes through the same ABI/category/width and
      // pointer-qualifier gates as parameter overrides.
      bool Unsafe = IsUnsafeScalarConversion(F.getReturnType(), RetTy, Ctx);
      if (!Unsafe && RetTy->isPointerType()) {
        ExtValuePtr RetKey(ReturnValue{.Func = &F});
        if (CT.hasType(RetKey)) {
          clang::QualType ActualC = CT.getType(RetKey);
          if (!ActualC.isNull() &&
              IsUnsafePointerQualifierConversion(ActualC, RetTy, Ctx)) {
            Unsafe = true;
          }
        }
      }
      if (Unsafe) {
        Note("skip external prototype return override: ABI category, width, "
             "or pointer qualifier conversion is unsafe",
             "");
      } else {
        Plan.ApplyReturnType = true;
        Plan.ReturnType = RetTy;
      }
    } else {
      Note("skip external prototype return override: aggregate/vector return "
           "cannot be replaced by a scalar prototype",
           "");
    }
  } else if (!F.getReturnType()->isVoidTy() && Override->ReturnIsVoid) {
    const llvm::CallBase *Consumer = nullptr;
    for (const llvm::CallBase *CB : Calls) {
      if (!CB->use_empty()) {
        Consumer = CB;
        break;
      }
    }
    if (Consumer == nullptr) {
      Plan.ApplyReturnType = true;
      Plan.ReturnType = Ctx.VoidTy;
    } else {
      Note("skip external prototype void-return downgrade: call site consumes "
           "the return value",
           llvmObjToString(Consumer));
    }
  }

  auto IsUnsafeCallArgument = [&](const llvm::CallBase *CB, unsigned I,
                                  llvm::Value *ArgVal,
                                  clang::QualType ParamQt) -> bool {
    llvm::Type *ActualTy = ArgVal->getType();
    if (IsUnsafeScalarConversion(ActualTy, ParamQt, Ctx)) {
      return true;
    }
    if (ParamQt->isPointerType()) {
      ExtValuePtr ExtVal =
          getExtValuePtr(ArgVal, const_cast<llvm::CallBase *>(CB),
                         static_cast<long>(I));
      if (CT.hasType(ExtVal)) {
        clang::QualType ActualC = CT.getType(ExtVal);
        if (!ActualC.isNull() &&
            IsUnsafePointerQualifierConversion(ActualC, ParamQt, Ctx)) {
          return true;
        }
      } else if (ActualTy->isPointerTy() &&
                 !ParamQt->getPointeeType().isConstQualified()) {
        // No recovered C type: conservatively skip unknown pointer operands
        // when the target pointee is mutable.  A const-qualified target keeps
        // the pre-existing fallback for unknown operands.
        return true;
      }
    }
    return false;
  };

  if (F.isVarArg() && F.arg_size() == 0 &&
      !Override->FixedParamTypes.empty()) {
    const unsigned FixedCount =
        static_cast<unsigned>(Override->FixedParamTypes.size());
    const llvm::CallBase *BadCall = nullptr;
    for (const llvm::CallBase *CB : Calls) {
      if (CB->arg_size() < FixedCount) {
        BadCall = CB;
        break;
      }
    }
    bool ValidParams = BadCall == nullptr;
    if (ValidParams) {
      for (HType *ParamHy : Override->FixedParamTypes) {
        clang::QualType ParamQt = ValidValueType(LowerType(ParamHy));
        if (ParamQt.isNull()) {
          ValidParams = false;
          break;
        }
        Plan.FixedParamTypes.push_back(ParamQt);
      }
    }
    if (ValidParams) {
      for (const llvm::CallBase *CB : Calls) {
        for (unsigned I = 0; I < FixedCount; ++I) {
          llvm::Value *ArgVal = CB->getArgOperand(I);
          clang::QualType ParamQt = Plan.FixedParamTypes[I];
          const bool Unsafe = IsUnsafeCallArgument(CB, I, ArgVal, ParamQt);
          if (Unsafe) {
            BadCall = CB;
            ValidParams = false;
            break;
          }
        }
        if (!ValidParams) {
          break;
        }
      }
    }
    if (ValidParams) {
      Plan.ApplyFixedParams = true;
    } else {
      Plan.FixedParamTypes.clear();
      Note("skip external prototype fixed-parameter upgrade: call arity or "
           "lowered parameter type or C-cast compatibility is unsafe",
           BadCall != nullptr ? llvmObjToString(BadCall) : "");
    }
  }

  if (F.arg_size() > 0 && !Override->ParamTypeOverrides.empty()) {
    std::vector<clang::QualType> AppliedOverrides(F.arg_size());
    bool AnyApplied = false;
    const size_t SlotCount =
        std::min<size_t>(F.arg_size(), Override->ParamTypeOverrides.size());
    for (size_t I = 0; I < SlotCount; ++I) {
      HType *ParamHy = Override->ParamTypeOverrides[I];
      if (ParamHy == nullptr) {
        continue;
      }
      clang::QualType ParamQt = ValidValueType(LowerType(ParamHy));
      if (ParamQt.isNull()) {
        Note("skip external prototype fixed parameter override: summary "
             "parameter type cannot be lowered to a valid C value type",
             llvmObjToString(F.getArg(static_cast<unsigned>(I))));
        continue;
      }
      const llvm::CallBase *BadCall = nullptr;
      bool Unsafe = false;
      for (const llvm::CallBase *CB : Calls) {
        if (I >= CB->arg_size()) {
          BadCall = CB;
          Unsafe = true;
          break;
        }
        llvm::Value *ArgVal = CB->getArgOperand(static_cast<unsigned>(I));
        llvm::Type *ActualTy = ArgVal->getType();
        if (IsUnsafeCallArgument(CB, I, ArgVal, ParamQt)) {
          BadCall = CB;
          Unsafe = true;
          break;
        }
      }
      if (Unsafe) {
        Note("skip external prototype fixed parameter override: call arity, "
             "C-cast compatibility, or pointee const safety is unsafe",
             BadCall != nullptr ? llvmObjToString(BadCall)
                                : llvmObjToString(F.getArg(static_cast<unsigned>(I))));
        continue;
      }
      AppliedOverrides[I] = ParamQt;
      AnyApplied = true;
    }
    if (AnyApplied) {
      Plan.ParamTypeOverrides = std::move(AppliedOverrides);
    }
  }

  return Plan;
}

ast::TypedDecl *
ClangTypeResult::getDirectAggregateFieldValueDecl(HType *StorageTy) {
  std::function<ast::TypedDecl *(HType *)> FindDirectAggregate =
      [&](HType *ValueTy) -> ast::TypedDecl * {
    if (ValueTy == nullptr || ValueTy->isPointerType() ||
        ValueTy->isDualPointerType()) {
      return nullptr;
    }
    if (auto *RT = llvm::dyn_cast<ast::RecordType>(ValueTy)) {
      return RT->getDecl();
    }
    if (auto *UT = llvm::dyn_cast<ast::UnionType>(ValueTy)) {
      return UT->getDecl();
    }
    if (auto *RT = llvm::dyn_cast<ast::RecursiveBindingType>(ValueTy)) {
      return RT->getBinder()->getAnchorDecl();
    }
    if (auto *RT = llvm::dyn_cast<ast::RecursiveRefType>(ValueTy)) {
      return RT->getBinder()->getAnchorDecl();
    }
    if (auto *Set = llvm::dyn_cast<ast::SetUnionType>(ValueTy)) {
      for (auto *Term : Set->getTypes()) {
        if (auto *Decl = FindDirectAggregate(Term)) {
          return Decl;
        }
      }
    } else if (auto *Set = llvm::dyn_cast<ast::SetInterType>(ValueTy)) {
      for (auto *Term : Set->getTypes()) {
        if (auto *Decl = FindDirectAggregate(Term)) {
          return Decl;
        }
      }
    }
    return nullptr;
  };

  return FindDirectAggregate(StorageTy);
}

std::string ClangTypeResult::formatAggregateDeclType(ast::TypedDecl *Decl) {
  assert(Decl != nullptr && "aggregate decl cannot be null");
  if (llvm::isa<ast::RecordDecl>(Decl)) {
    return "struct " + Decl->getName();
  }
  if (llvm::isa<ast::UnionDecl>(Decl)) {
    return "union " + Decl->getName();
  }
  llvm_unreachable("unsupported aggregate decl kind");
}

void ClangTypeResult::analyzeByValueAggregateCycles() {
  if (HasAnalyzedByValueCycles) {
    return;
  }
  HasAnalyzedByValueCycles = true;

  std::map<ast::TypedDecl *,
           std::vector<std::pair<ast::TypedDecl *, const ast::FieldDecl *>>>
      Graph;
  for (auto &Ent : Result->HTCtx->getDecls()) {
    auto *Decl = Ent.second.get();
    if (auto *RD = llvm::dyn_cast<ast::RecordDecl>(Decl)) {
      for (const auto &Field : RD->getFields()) {
        if (auto *Target = getDirectAggregateFieldValueDecl(Field.Type)) {
          Graph[Decl].push_back({Target, &Field});
        }
      }
    } else if (auto *UD = llvm::dyn_cast<ast::UnionDecl>(Decl)) {
      for (const auto &Member : UD->getMembers()) {
        if (auto *Target = getDirectAggregateFieldValueDecl(Member.Type)) {
          Graph[Decl].push_back({Target, &Member});
        }
      }
    }
  }

  std::map<ast::TypedDecl *, unsigned> Index;
  std::map<ast::TypedDecl *, unsigned> LowLink;
  std::vector<ast::TypedDecl *> Stack;
  std::set<ast::TypedDecl *> OnStack;
  unsigned NextIndex = 0;

  std::function<void(ast::TypedDecl *)> Visit = [&](ast::TypedDecl *Decl) {
    Index[Decl] = NextIndex;
    LowLink[Decl] = NextIndex;
    ++NextIndex;
    Stack.push_back(Decl);
    OnStack.insert(Decl);

    for (const auto &Edge : Graph[Decl]) {
      auto *Target = Edge.first;
      if (!Index.count(Target)) {
        Visit(Target);
        LowLink[Decl] = std::min(LowLink[Decl], LowLink[Target]);
      } else if (OnStack.count(Target)) {
        LowLink[Decl] = std::min(LowLink[Decl], Index[Target]);
      }
    }

    if (LowLink[Decl] != Index[Decl]) {
      return;
    }

    std::set<ast::TypedDecl *> Component;
    while (true) {
      auto *Cur = Stack.back();
      Stack.pop_back();
      OnStack.erase(Cur);
      Component.insert(Cur);
      if (Cur == Decl) {
        break;
      }
    }

    bool IsCycle = Component.size() > 1;
    if (!IsCycle) {
      auto *Only = *Component.begin();
      for (const auto &Edge : Graph[Only]) {
        if (Edge.first == Only) {
          IsCycle = true;
          break;
        }
      }
    }
    if (!IsCycle) {
      return;
    }

    for (auto *Cur : Component) {
      for (const auto &Edge : Graph[Cur]) {
        if (Component.count(Edge.first)) {
          CyclicByValueFields.insert(Edge.second);
        }
      }
    }
  };

  for (const auto &Ent : Result->HTCtx->getDecls()) {
    auto *Decl = Ent.second.get();
    if (!Index.count(Decl)) {
      Visit(Decl);
    }
  }

  if (!CyclicByValueFields.empty()) {
    llvm::errs() << "Warning: notdec-llvm2c detected "
                 << CyclicByValueFields.size()
                 << " by-value recursive aggregate field(s); printing the "
                    "recovered invalid C shape while using pointer fields "
                    "inside Clang AST\n";
  }
}

bool ClangTypeResult::isCyclicByValueField(const ast::FieldDecl &Field) {
  analyzeByValueAggregateCycles();
  return CyclicByValueFields.count(&Field);
}

clang::ClassTemplateDecl *ClangTypeResult::getOrCreateDualPointerTemplateDecl() {
  if (DualPointerTemplateDecl != nullptr) {
    return DualPointerTemplateDecl;
  }

  auto *TUD = AM->getTypeDefinitions();
  auto &PtrId = Ctx.Idents.get("Ptr");
  auto &LoadId = Ctx.Idents.get("TLoad");
  auto &StoreId = Ctx.Idents.get("TStore");

  auto *LoadParam = clang::TemplateTypeParmDecl::Create(
      Ctx, TUD, clang::SourceLocation(), clang::SourceLocation(), 0, 0,
      &LoadId, true, false);
  auto *StoreParam = clang::TemplateTypeParmDecl::Create(
      Ctx, TUD, clang::SourceLocation(), clang::SourceLocation(), 0, 1,
      &StoreId, true, false);
  llvm::SmallVector<clang::NamedDecl *, 2> Params{LoadParam, StoreParam};
  auto *ParamList =
      clang::TemplateParameterList::Create(Ctx, clang::SourceLocation(),
                                           clang::SourceLocation(), Params,
                                           clang::SourceLocation(), nullptr);

  auto *Record = clang::CXXRecordDecl::Create(
      Ctx, clang::TagTypeKind::Union, TUD, clang::SourceLocation(),
      clang::SourceLocation(), &PtrId);
  auto *Template = clang::ClassTemplateDecl::Create(
      Ctx, TUD, clang::SourceLocation(), clang::DeclarationName(&PtrId),
      ParamList, Record);
  Record->setDescribedClassTemplate(Template);
  Record->startDefinition();

  auto LoadTy = Ctx.getTemplateTypeParmType(0, 0, false, LoadParam);
  auto StoreTy = Ctx.getTemplateTypeParmType(0, 1, false, StoreParam);

  auto *LoadField = clang::FieldDecl::Create(
      Ctx, Record, clang::SourceLocation(), clang::SourceLocation(),
      &Ctx.Idents.get("load"), LoadTy, nullptr, nullptr, false,
      clang::ICIS_NoInit);
  auto *StoreField = clang::FieldDecl::Create(
      Ctx, Record, clang::SourceLocation(), clang::SourceLocation(),
      &Ctx.Idents.get("store"), StoreTy, nullptr, nullptr, false,
      clang::ICIS_NoInit);
  Record->addDecl(LoadField);
  Record->addDecl(StoreField);
  Record->completeDefinition();

  TUD->addDecl(Template);
  DualPointerTemplateDecl = Template;
  return DualPointerTemplateDecl;
}

clang::QualType
ClangTypeResult::convertDualPointerTemplateType(const ast::DualPointerType *T) {
  auto lowerViewType = [&](ast::HType *ElemTy) -> clang::QualType {
    if (ElemTy == nullptr) {
      return Ctx.VoidPtrTy;
    }
    auto Lowered = convertType(ElemTy);
    if (Lowered.isNull() || Lowered->isVoidType()) {
      return Ctx.VoidPtrTy;
    }
    return Ctx.getPointerType(Lowered);
  };

  auto *TemplateDecl = getOrCreateDualPointerTemplateDecl();
  llvm::SmallVector<clang::TemplateArgument, 2> Args{
      clang::TemplateArgument(lowerViewType(T->getLoadType())),
      clang::TemplateArgument(lowerViewType(T->getStoreType()))};

  auto Ret = Ctx.getTemplateSpecializationType(
      clang::ElaboratedTypeKeyword::None, clang::TemplateName(TemplateDecl),
      Args, {}, clang::QualType());
  if (T->isConst()) {
    Ret = Ret.withConst();
  }
  return Ret;
}

clang::QualType ClangTypeResult::convertType(HType *T) {
  // Check for cache
  if (auto It = TypeMap.find(T); It != TypeMap.end()) {
    return It->second;
  }

  // convert logic without cache
  auto doConvert = [&](HType *T) -> clang::QualType {
    auto lowerFunctionType =
        [&](const ast::FunctionType *FT) -> clang::QualType {
      clang::QualType RetTy = Ctx.VoidTy;
      if (!FT->getReturnType().empty()) {
        if (FT->getReturnType().size() > 1) {
          if (Diag != nullptr) {
            Diag->note("", T->getAsString(),
                       "lowering multi-return function type by keeping the "
                       "first return");
          }
        }
        RetTy = convertType(FT->getReturnType().front());
      }

      std::vector<clang::QualType> ParamTypes;
      for (auto *Param : FT->getParamTypes()) {
        ParamTypes.push_back(convertType(Param));
      }
      if (!RetTy.isNull() &&
          (RetTy->isArrayType() || RetTy->isFunctionType())) {
        RetTy = Ctx.getDecayedType(RetTy);
      }
      return Ctx.getFunctionType(RetTy, ParamTypes,
                                 clang::FunctionProtoType::ExtProtoInfo());
    };

    auto lowerSetLikeType = [&](HType *Root) -> clang::QualType {
      std::vector<HType *> ConcreteTypes;
      std::vector<const ast::TypeVariableType *> TypeVars;

      auto CollectTerms = [&](llvm::ArrayRef<HType *> Terms) {
        for (auto *Cur : Terms) {
          if (auto *TV = llvm::dyn_cast<ast::TypeVariableType>(Cur)) {
            TypeVars.push_back(TV);
            continue;
          }
          ConcreteTypes.push_back(Cur);
        }
      };

      if (auto *UT = llvm::dyn_cast<ast::SetUnionType>(Root)) {
        CollectTerms(UT->getTypes());
      } else {
        auto *IT = llvm::cast<ast::SetInterType>(Root);
        CollectTerms(IT->getTypes());
      }

      std::vector<HType *> UniqueConcreteTypes;
      for (auto *Candidate : ConcreteTypes) {
        auto *Canon = Candidate->getCanonicalType();
        auto It = std::find_if(UniqueConcreteTypes.begin(),
                               UniqueConcreteTypes.end(), [Canon](HType *Ty) {
                                 return Ty->getCanonicalType() == Canon;
                               });
        if (It == UniqueConcreteTypes.end()) {
          UniqueConcreteTypes.push_back(Candidate);
        }
      }

      if (UniqueConcreteTypes.empty()) {
        if (auto SizeBits = getFallbackBitSize(TypeVars)) {
          return lowerIntegerFallback(Ctx, *SizeBits, true);
        }
        return Ctx.VoidPtrTy;
      }

      if (UniqueConcreteTypes.size() == 1) {
        return convertType(UniqueConcreteTypes.front());
      }

      auto IsNominalTypedefForRecord = [&](ast::RecordDecl *RD) -> bool {
        if (RD == nullptr || !Result || !Result->HTCtx) {
          return false;
        }
        for (const auto &Ent :
             Result->HTCtx->NominalDeclsByCanonicalName) {
          auto *TD = llvm::dyn_cast_or_null<ast::TypedefDecl>(Ent.second);
          if (TD == nullptr) {
            continue;
          }
          auto *RT = llvm::dyn_cast_or_null<ast::RecordType>(TD->getType());
          if (RT != nullptr && RT->getDecl() == RD) {
            return true;
          }
        }
        return false;
      };
      std::set<const HType *> NominalRankVisited;
      std::function<int(HType *)> NominalRankImpl = [&](HType *Ty) -> int {
        if (Ty == nullptr) {
          return 0;
        }
        if (!NominalRankVisited.insert(Ty).second) {
          return 0;
        }
        if (auto *TT = llvm::dyn_cast<ast::TypedefType>(Ty)) {
          if (Result && Result->HTCtx &&
              Result->HTCtx->isNominalDecl(TT->getDecl())) {
            return 2;
          }
        }
        if (auto *RT = llvm::dyn_cast<ast::RecordType>(Ty)) {
          auto *Decl = RT->getDecl();
          if (Decl != nullptr) {
            const bool Nominal =
                Result && Result->HTCtx &&
                (Result->HTCtx->isNominalDecl(Decl) ||
                 IsNominalTypedefForRecord(Decl));
            if (Nominal) {
              return Decl->getFields().empty() ? 2 : 3;
            }
            return Decl->getFields().empty() ? 0 : 1;
          }
        }
        int Best = 0;
        if (auto *PT = llvm::dyn_cast<ast::PointerType>(Ty)) {
          Best =
              std::max(Best, NominalRankImpl(PT->getPointeeType()));
        }
        if (auto *DPT = llvm::dyn_cast<ast::DualPointerType>(Ty)) {
          Best = std::max(Best, NominalRankImpl(DPT->getLoadType()));
          Best = std::max(Best, NominalRankImpl(DPT->getStoreType()));
        }
        if (auto *Set = llvm::dyn_cast<ast::SetUnionType>(Ty)) {
          for (auto *Term : Set->getTypes()) {
            Best = std::max(Best, NominalRankImpl(Term));
          }
        }
        if (auto *Set = llvm::dyn_cast<ast::SetInterType>(Ty)) {
          for (auto *Term : Set->getTypes()) {
            Best = std::max(Best, NominalRankImpl(Term));
          }
        }
        HType *Canon = Ty->getCanonicalType();
        if (Canon != Ty) {
          Best = std::max(Best, NominalRankImpl(Canon));
        }
        return Best;
      };
      auto NominalAwareRecordRank = [&](HType *Ty) -> int {
        NominalRankVisited.clear();
        return NominalRankImpl(Ty);
      };

      HType *Chosen = UniqueConcreteTypes.front();
      const uint64_t PointerWidthBits = Ctx.getTypeSize(Ctx.VoidPtrTy);
      const ast::HTypeContext *HTCtx =
          Result && Result->HTCtx ? Result->HTCtx.get() : nullptr;
      auto ChosenWidthBits =
          estimateTypeWidthBits(Chosen, PointerWidthBits, HTCtx);
      int ChosenRank = getSetLoweringRank(Chosen);
      int ChosenCompleteRank = NominalAwareRecordRank(Chosen);
      for (auto *Candidate : llvm::drop_begin(UniqueConcreteTypes)) {
        auto CandidateWidthBits =
            estimateTypeWidthBits(Candidate, PointerWidthBits, HTCtx);
        int CandidateRank = getSetLoweringRank(Candidate);
        int CandidateCompleteRank = NominalAwareRecordRank(Candidate);
        bool CandidateIsBetter = false;
        if (CandidateWidthBits && !ChosenWidthBits) {
          // 已知位宽优先于未知位宽（保留原有主规则）。
          CandidateIsBetter = true;
        } else if (CandidateWidthBits && ChosenWidthBits) {
          // 更宽优先；同宽时语义信息量大者优先，与出现顺序无关。
          CandidateIsBetter =
              *CandidateWidthBits > *ChosenWidthBits ||
              (*CandidateWidthBits == *ChosenWidthBits &&
               (CandidateRank > ChosenRank ||
                (CandidateRank == ChosenRank &&
                 CandidateCompleteRank > ChosenCompleteRank)));
        } else if (!CandidateWidthBits && !ChosenWidthBits) {
          CandidateIsBetter =
              CandidateRank > ChosenRank ||
              (CandidateRank == ChosenRank &&
               CandidateCompleteRank > ChosenCompleteRank);
        }
        if (CandidateIsBetter) {
          Chosen = Candidate;
          ChosenWidthBits = CandidateWidthBits;
          ChosenRank = CandidateRank;
          ChosenCompleteRank = CandidateCompleteRank;
        }
      }

      llvm::errs() << "Warning: lossy lowering of set type " << Root->getAsString()
                   << " to " << Chosen->getAsString() << "\n";
      return convertType(Chosen);
    };

    if (auto *TT = llvm::dyn_cast<ast::TopType>(T)) {
      return lowerIntegerFallback(Ctx, TT->getBitSize(), true);
    } else if (auto *BT = llvm::dyn_cast<ast::BottomType>(T)) {
      return lowerIntegerFallback(Ctx, BT->getBitSize(), true);
    } else if (auto *IT = llvm::dyn_cast<ast::IntegerType>(T)) {
      return lowerIntegerFallback(Ctx, IT->getBitSize(), IT->isSigned());
    } else if (auto *FT = llvm::dyn_cast<ast::FloatingType>(T)) {
      const unsigned BitSize = FT->getBitSize();
      if (BitSize == 16) {
        if (!Ctx.Float16Ty.isNull()) {
          return Ctx.Float16Ty;
        }
        if (!Ctx.HalfTy.isNull()) {
          return Ctx.HalfTy;
        }
        return Ctx.FloatTy;
      } else if (BitSize == 32) {
        return Ctx.FloatTy;
      } else if (BitSize == 64) {
        return Ctx.DoubleTy;
      } else if (BitSize == 80) {
        return Ctx.LongDoubleTy;
      } else if (BitSize == 128) {
        if (Ctx.getTargetInfo().hasFloat128Type() &&
            !Ctx.Float128Ty.isNull()) {
          return Ctx.Float128Ty;
        }
        return Ctx.LongDoubleTy;
      } else {
        llvm::errs() << "Warning: unsupported floating point bit width "
                     << BitSize << " in ClangTypeResult::convertType; "
                     << "falling back to "
                     << (BitSize > 64 ? "long double" : "double") << "\n";
        return BitSize > 64 ? Ctx.LongDoubleTy : Ctx.DoubleTy;
      }
    } else if (auto *PT = llvm::dyn_cast<ast::PointerType>(T)) {
      if (PT->getPointeeType() == nullptr) {
        if (PT->isPointeeConst()) {
          return Ctx.getPointerType(Ctx.VoidTy.withConst());
        }
        return Ctx.VoidPtrTy;
      }
      return Ctx.getPointerType(convertType(PT->getPointeeType()));
    } else if (auto *FT = llvm::dyn_cast<ast::FunctionType>(T)) {
      return lowerFunctionType(FT);
    } else if (auto *DPT = llvm::dyn_cast<ast::DualPointerType>(T)) {
      if (useDualPointerTemplateMode()) {
        return convertDualPointerTemplateType(DPT);
      }
      HType *Load = DPT->getLoadType();
      HType *Store = DPT->getStoreType();
      HType *Chosen = Load != nullptr ? Load : Store;
      if (Chosen == nullptr) {
        return Ctx.VoidPtrTy;
      }
      clang::QualType Pointee = convertType(Chosen);
      if (Load != nullptr && Store == nullptr && !Pointee.isNull() &&
          !Pointee->isVoidType() && !Pointee->isFunctionType()) {
        // load-only pointer capability lowers to C const T *.
        Pointee = Pointee.withConst();
      }
      return Ctx.getPointerType(Pointee);
    } else if (T->isSetUnionType() || T->isSetInterType()) {
      return lowerSetLikeType(T);
    } else if (auto *AT = llvm::dyn_cast<ast::ArrayType>(T)) {
      if (AT->getNumElements().has_value()) {
        return Ctx.getConstantArrayType(
            convertType(AT->getElementType()),
            llvm::APInt(32, *AT->getNumElements()), nullptr,
            clang::ArraySizeModifier::Normal, 0);
      } else {
        return Ctx.getConstantArrayType(convertType(AT->getElementType()),
                                        llvm::APInt(32, 0), nullptr,
                                        clang::ArraySizeModifier::Star, 0);
      }
    } else if (auto *RT = llvm::dyn_cast<ast::RecordType>(T)) {
      // 必须带 Struct 关键字：getTagType(None, ...) 打印出来是裸名字
      // `struct_77 *field;`，在 C 里非法（clang: must use 'struct' tag）。
      // IR 结构体走 visitStructType 时用的是同一个关键字，两条路径因此一致。
      // C++ 模式下 `struct <name>` 同样合法，不需要额外分支。
      if (auto *ASTRecord = llvm::dyn_cast_or_null<ast::RecordDecl>(
              RT->getDecl());
          ASTRecord != nullptr &&
          ASTRecord->getName().rfind("_notdec_opaque_", 0) == 0) {
        // Field/memory lowering canonicalizes PointerType(TypedefType(FILE))
        // back to PointerType(RecordType(_notdec_opaque_FILE)).  Print the
        // opaque handle through its typedef alias so struct fields and locals
        // consistently read `FILE *` instead of the implementation tag.
        const std::string TypedefName =
            ASTRecord->getName().substr(strlen("_notdec_opaque_"));
        if (auto *TD = llvm::dyn_cast_or_null<ast::TypedefDecl>(
                Result->HTCtx->getDecl(TypedefName))) {
          if (auto *URT =
                  llvm::dyn_cast_or_null<ast::RecordType>(TD->getType());
              URT != nullptr && URT->getDecl() == ASTRecord) {
            if (auto *ClangTD = llvm::dyn_cast_or_null<clang::TypedefDecl>(
                    getDecl(TD))) {
              return Ctx.getTypedefType(clang::ElaboratedTypeKeyword::None,
                                        std::nullopt, ClangTD);
            }
          }
        }
      }
      return Ctx.getTagType(clang::ElaboratedTypeKeyword::Struct,
                            std::nullopt,
                            llvm::cast<clang::RecordDecl>(getDecl(RT->getDecl())),
                            false);
    } else if (auto *UT = llvm::dyn_cast<ast::UnionType>(T)) {
      return Ctx.getTagType(clang::ElaboratedTypeKeyword::Union, std::nullopt,
                            llvm::cast<clang::RecordDecl>(getDecl(UT->getDecl())),
                            false);
    } else if (auto *TT = llvm::dyn_cast<ast::TypedefType>(T)) {
      return Ctx.getTypedefType(clang::ElaboratedTypeKeyword::None,
                                std::nullopt,
                                llvm::cast<clang::TypedefDecl>(
                                    getDecl(TT->getDecl())));
    } else if (auto *TV = llvm::dyn_cast<ast::TypeVariableType>(T)) {
      if (auto SizeBits = TV->getSizeBits()) {
        return lowerIntegerFallback(Ctx, *SizeBits, true);
      }
      return Ctx.VoidPtrTy;
    } else if (auto *RT = llvm::dyn_cast<ast::RecursiveBindingType>(T)) {
      auto *Anchor = RT->getBinder()->getAnchorDecl();
      assert(Anchor != nullptr && "recursive binding missing anchor decl");
      return Ctx.getTagType(clang::ElaboratedTypeKeyword::Struct,
                            std::nullopt,
                            llvm::cast<clang::RecordDecl>(getDecl(Anchor)),
                            false);
    } else if (auto *RT = llvm::dyn_cast<ast::RecursiveRefType>(T)) {
      auto *Anchor = RT->getBinder()->getAnchorDecl();
      assert(Anchor != nullptr && "recursive ref missing anchor decl");
      return Ctx.getTagType(clang::ElaboratedTypeKeyword::Struct,
                            std::nullopt,
                            llvm::cast<clang::RecordDecl>(getDecl(Anchor)),
                            false);
    } else {
      assert(false && "convertDecl: Unhandled type");
    }
  };

  auto Ret = doConvert(T);
  if (!Ret.isNull() && T->isConst() && !Ret->isVoidType() &&
      !Ret->isFunctionType()) {
    Ret = Ret.withConst();
  }
  assert(!Ret.isNull() && "convertType: Ret is null?");
  TypeMap[T] = Ret;
  return Ret;
}

void ClangTypeResult::calcUseRelation() {
  assert(DeclUsage.empty() && ValueUsage.empty());
  auto CollectDeclUsage = [&](ast::TypedDecl *Owner, HType *Ty) {
    std::function<void(HType *)> Visit = [&](HType *Cur) {
      if (Cur == nullptr || Cur->isPointerType() || Cur->isDualPointerType()) {
        return;
      }
      if (auto Decl = Cur->getAsRecordDecl()) {
        DeclUsage[Owner].insert(Decl);
      }
      if (auto Decl = Cur->getAsUnionDecl()) {
        DeclUsage[Owner].insert(Decl);
      }
      if (auto Decl = Cur->getAsTypedefDecl()) {
        DeclUsage[Owner].insert(Decl);
      }
      if (auto *Set = llvm::dyn_cast<ast::SetUnionType>(Cur)) {
        for (auto *Term : Set->getTypes()) {
          Visit(Term);
        }
      } else if (auto *Set = llvm::dyn_cast<ast::SetInterType>(Cur)) {
        for (auto *Term : Set->getTypes()) {
          Visit(Term);
        }
      }
    };
    Visit(Ty);
  };

  // Only record direct usage.
  for (auto &Ent : Result->HTCtx->getDecls()) {
    if (auto *RD = llvm::dyn_cast<ast::RecordDecl>(Ent.second.get())) {
      for (auto &Field : RD->getFields()) {
        CollectDeclUsage(RD, Field.Type);
      }
    }
  }

  for (auto &Ent : Result->ValueTypesLower) {
    auto *Ty = Result->getDefaultValueType(Ent.first);
    if (Ty == nullptr) {
      continue;
    }
    if (auto *RD = Ty->getAsRecordDecl()) {
      ValueUsage[RD].insert(Ent.first);
    }
    if (auto *UD = Ty->getAsUnionDecl()) {
      ValueUsage[UD].insert(Ent.first);
    }
    if (auto *TD = Ty->getAsTypedefDecl()) {
      ValueUsage[TD].insert(Ent.first);
    }
  }
}

bool ClangTypeResult::isRecoveredRecord(const clang::RecordDecl *Decl) const {
  if (Decl == nullptr) {
    return false;
  }
  auto *NonConst = const_cast<clang::RecordDecl *>(Decl);
  if (DeclMap.count(NonConst) != 0) {
    return true;
  }
  const clang::RecordDecl *Def = Decl->getDefinition();
  return Def != nullptr &&
         DeclMap.count(const_cast<clang::RecordDecl *>(Def)) != 0;
}

bool ClangTypeResult::isMappedField(const clang::FieldDecl *Field) const {
  return Field != nullptr &&
         FieldDeclMap.count(const_cast<clang::FieldDecl *>(Field)) != 0;
}

bool ClangTypeResult::isSyntheticField(const clang::FieldDecl *Field) const {
  if (Field == nullptr) {
    return false;
  }
  if (Field->isImplicit()) {
    return true;
  }
  return SyntheticFields.count(Field) != 0;
}

bool ClangTypeResult::isPaddingField(const clang::FieldDecl *Field) const {
  if (Field == nullptr) {
    return false;
  }
  auto It = FieldDeclMap.find(const_cast<clang::FieldDecl *>(Field));
  return It != FieldDeclMap.end() && It->second != nullptr &&
         It->second->isPadding;
}

std::vector<ClangTypeResult::UnionAccessibleField>
ClangTypeResult::getUnionAccessibleFields(clang::RecordDecl *Decl) {
  std::vector<UnionAccessibleField> Fields;
  if (Decl == nullptr) {
    return Fields;
  }
  for (auto *Field : Decl->fields()) {
    if (!Field->isImplicit()) {
      auto It = FieldDeclMap.find(Field);
      const int64_t Start =
          It != FieldDeclMap.end() ? It->second->R.Start : 0;
      Fields.push_back({Field, Start});
      continue;
    }
    // 包装匿名 struct 的 implicit FieldDecl：把包装内的真实成员提升出来。
    const auto *RT = Field->getType()->getAs<clang::RecordType>();
    if (RT == nullptr) {
      continue;
    }
    clang::RecordDecl *Anon = RT->getDecl()->getDefinition();
    if (Anon == nullptr) {
      continue;
    }
    for (auto *Inner : Anon->fields()) {
      if (Inner->isImplicit()) {
        continue;
      }
      auto It = FieldDeclMap.find(Inner);
      if (It == FieldDeclMap.end()) {
        continue;
      }
      Fields.push_back({Inner, It->second->R.Start});
    }
  }
  return Fields;
}

clang::RecordDecl *ClangTypeResult::convertUnion(ast::UnionDecl *UD) {
  auto *TUD = AM->getTypeDefinitions();
  auto Ret = createRecordDecl(Ctx, TUD, clang::TagTypeKind::Union,
                              UD->getName());
  Ret->startDefinition();

  // C11 匿名 struct 的所有成员名都会提升到外层 union 作用域，因此包装内的
  // padding 字段名必须在整个 union 作用域内唯一，并避开已有成员名。
  std::set<std::string> UsedNames;
  for (const auto &Member : UD->getMembers()) {
    if (!Member.Name.empty()) {
      UsedNames.insert(Member.Name);
    }
  }
  unsigned NextPaddingIndex = 0;
  unsigned MemberIndex = 0;

  for (auto &Member : UD->getMembers()) {
    const unsigned CurMemberIndex = MemberIndex++;
    auto *ValueTy = Member.Type;
    auto QT = toLValueType(Ctx, convertType(ValueTy));
    auto *CycleTarget = getDirectAggregateFieldValueDecl(Member.Type);
    bool BreakCycle = CycleTarget != nullptr && isCyclicByValueField(Member);
    if (BreakCycle) {
      QT = Ctx.getPointerType(convertType(ValueTy));
    } else {
      QT = fitFieldType(QT, Member.R.Size, Member.Name, UD->getName());
    }

    if (Member.R.Start > 0) {
      // 非零偏移成员用 C11 匿名包装 struct 承载前导 padding；成员仍可通过
      // `u->field` 访问（匿名 struct 成员提升到 union 作用域）。
      // 包装 record 需要一个 TU 内唯一的内部名：ASTManager 的引用收集按
      // record 名去重，若所有匿名 record 都叫空名，只有第一个会被递归收集。
      // 打印时 DeclPrinter 会按 isAnonymousStructOrUnion() 隐藏该内部名。
      std::string AnonName = UD->getName() + "_notdec_anon_" +
                             std::to_string(CurMemberIndex);
      auto *Anon = clang::RecordDecl::Create(
          Ctx, clang::TagTypeKind::Struct, Ret, clang::SourceLocation(),
          clang::SourceLocation(), &Ctx.Idents.get(AnonName), nullptr);
      Anon->startDefinition();

      std::string PadName;
      do {
        PadName = "padding_" + std::to_string(NextPaddingIndex++);
      } while (UsedNames.count(PadName) != 0);
      UsedNames.insert(PadName);

      auto PadTy = Ctx.getConstantArrayType(
          Ctx.CharTy, llvm::APInt(64, static_cast<uint64_t>(Member.R.Start)),
          nullptr, clang::ArraySizeModifier::Normal, 0);
      auto *PadFD = clang::FieldDecl::Create(
          Ctx, Anon, clang::SourceLocation(), clang::SourceLocation(),
          &Ctx.Idents.get(PadName), PadTy, nullptr, nullptr, false,
          clang::ICIS_NoInit);
      Anon->addDecl(PadFD);
      SyntheticFields.insert(PadFD);

      auto *FD = clang::FieldDecl::Create(
          Ctx, Anon, clang::SourceLocation(), clang::SourceLocation(),
          &Ctx.Idents.get(Member.Name), QT, nullptr, nullptr, false,
          clang::ICIS_NoInit);
      Anon->addDecl(FD);
      FieldDeclMap[FD] = &Member;
      if (BreakCycle) {
        ForcedFieldTypeStrings[FD] = formatAggregateDeclType(CycleTarget);
      }

      // 成员自然对齐会把字段推到 Member.R.Start 之后时，用 packed 保持
      // offsetof(union U, Member.Name) == Member.R.Start。
      // incomplete/cyclic 类型不查询 getTypeAlignInChars（会触发 Clang
      // getASTRecordLayout 断言），跳过对齐检查。
      const int64_t Align = (QT.isNull() || QT->isIncompleteType())
                                ? 0
                                : Ctx.getTypeAlignInChars(QT).getQuantity();
      if (Align > 1 && (Member.R.Start % Align) != 0) {
        Anon->addAttr(clang::PackedAttr::Create(Ctx));
      }

      Anon->completeDefinition();
      Anon->setAnonymousStructOrUnion(true);
      Ret->addDecl(Anon);

      // 保留 Clang 对 C11 匿名 struct 的 implicit FieldDecl：类型引用收集
      // （--filter-unused-definitions）会经它递归到包装 struct 内部类型；
      // DeclPrinter 会跳过 implicit decl，不重复打印。
      auto AnonTy = Ctx.getCanonicalTagType(Anon);
      auto *AnonField = clang::FieldDecl::Create(
          Ctx, Ret, clang::SourceLocation(), clang::SourceLocation(), nullptr,
          AnonTy, nullptr, nullptr, false, clang::ICIS_NoInit);
      AnonField->setImplicit();
      Ret->addDecl(AnonField);
      SyntheticFields.insert(AnonField);
      continue;
    }

    auto *II = &Ctx.Idents.get(Member.Name);
    auto *FD = clang::FieldDecl::Create(
        Ctx, Ret, clang::SourceLocation(), clang::SourceLocation(), II, QT,
        nullptr, nullptr, false, clang::ICIS_NoInit);
    Ret->addDecl(FD);
    FieldDeclMap[FD] = &Member;
    if (BreakCycle) {
      ForcedFieldTypeStrings[FD] = formatAggregateDeclType(CycleTarget);
    }
  }
  Ret->completeDefinition();
  TUD->addDecl(Ret);
  return Ret;
}

// 字段类型必须与恢复出来的字节范围一致，否则打印出的 C 结构体会整体漂移：
// 例如恢复布局说 field 在 [0,4)，而它的类型是 8 字节指针，后续字段就会被推到
// 错误偏移。类型和布局不一致时以布局为准，退化成等宽整数/字节数组。
clang::QualType ClangTypeResult::fitFieldType(clang::QualType QT,
                                              int64_t SizeBytes,
                                              llvm::StringRef FieldName,
                                              llvm::StringRef OwnerName) {
  if (SizeBytes <= 0 || QT.isNull() || QT->isIncompleteType()) {
    return QT;
  }
  auto ActualOpt = llvm::expectedToOptional(getTypeSizeInChars(QT));
  if (ActualOpt && *ActualOpt == SizeBytes) {
    return QT;
  }
  clang::QualType Fallback;
  if (SizeBytes == 1 || SizeBytes == 2 || SizeBytes == 4 || SizeBytes == 8) {
    Fallback =
        Ctx.getIntTypeForBitwidth(static_cast<unsigned>(SizeBytes * 8), false);
  }
  if (Fallback.isNull()) {
    Fallback = Ctx.getConstantArrayType(
        Ctx.CharTy, llvm::APInt(32, static_cast<uint64_t>(SizeBytes)), nullptr,
        clang::ArraySizeModifier::Normal, 0);
  }
  if (Diag != nullptr) {
    std::string Msg = "field type does not match its recovered byte range (" +
                      std::to_string(ActualOpt.value_or(-1)) + " vs " +
                      std::to_string(SizeBytes) +
                      " bytes); using a width-preserving type";
    Diag->warning(OwnerName, FieldName, Msg);
  }
  return Fallback;
}

clang::RecordDecl *ClangTypeResult::convertStruct(ast::RecordDecl *RD,
                                                  bool isMemory) {
  auto *TUD = AM->getTypeDefinitions();
  if (isMemory) {
    TUD = AM->getGlobalDefinitions();
  }
  if (RD->getFields().empty()) {
    // Empty/incomplete records are opaque forward declarations in C11; never
    // complete them into an invalid empty `struct X { };` definition.
    auto *Ret = createRecordDecl(Ctx, TUD, clang::TagTypeKind::Struct,
                                 RD->getName());
    TUD->addDecl(Ret);
    return Ret;
  }
  auto Ret = createRecordDecl(Ctx, TUD, clang::TagTypeKind::Struct,
                              RD->getName());
  Ret->startDefinition();

  // 普通 struct 若最小字段起始偏移 > 0，在首字段前补前导 padding，使 C 布局
  // 与恢复偏移一致。MemoryDecl（isMemory=true）保持原样；负偏移不处理，避免
  // 无符号转换溢出。
  int64_t MinStart = 0;
  if (!isMemory && !RD->getFields().empty()) {
    MinStart = std::numeric_limits<int64_t>::max();
    for (const auto &Field : RD->getFields()) {
      MinStart = std::min<int64_t>(MinStart, Field.R.Start);
    }
    if (MinStart > 0) {
      std::set<std::string> UsedNames;
      for (const auto &Field : RD->getFields()) {
        if (!Field.Name.empty()) {
          UsedNames.insert(Field.Name);
        }
      }
      unsigned PadIndex = 0;
      std::string PadName;
      do {
        PadName = "leading_padding_" + std::to_string(PadIndex++);
      } while (UsedNames.count(PadName) != 0);
      auto PadTy = Ctx.getConstantArrayType(
          Ctx.CharTy, llvm::APInt(64, static_cast<uint64_t>(MinStart)),
          nullptr, clang::ArraySizeModifier::Normal, 0);
      auto *PadFD = clang::FieldDecl::Create(
          Ctx, Ret, clang::SourceLocation(), clang::SourceLocation(),
          &Ctx.Idents.get(PadName), PadTy, nullptr, nullptr, false,
          clang::ICIS_NoInit);
      Ret->addDecl(PadFD);
      SyntheticFields.insert(PadFD);
    } else {
      MinStart = 0;
    }
  }

  bool NeedPacked = false;
  int64_t MaxAlign = 1;
  int64_t TotalEnd = 0;
  for (auto &Field : RD->getFields()) {
    auto *ValueTy = Field.Type;
    auto QT = toLValueType(Ctx, convertType(ValueTy));
    auto *CycleTarget = getDirectAggregateFieldValueDecl(Field.Type);
    bool BreakCycle = CycleTarget != nullptr && isCyclicByValueField(Field);
    if (BreakCycle) {
      QT = Ctx.getPointerType(convertType(ValueTy));
    } else {
      QT = fitFieldType(QT, Field.R.Size, Field.Name, RD->getName());
    }
    // incomplete/cyclic 类型不查询对齐，避免 Clang getASTRecordLayout 断言。
    int64_t Align = 1;
    if (!QT.isNull() && !QT->isIncompleteType() &&
        !QT->isDependentType()) {
      const int64_t ActualAlign =
          Ctx.getTypeAlignInChars(QT).getQuantity();
      if (ActualAlign > 1) {
        Align = ActualAlign;
      }
    }
    MaxAlign = std::max(MaxAlign, Align);
    if (Align > 1 && (Field.R.Start % Align) != 0) {
      NeedPacked = true;
    }
    if (Field.R.Size > 0 &&
        Field.R.Start <=
            std::numeric_limits<int64_t>::max() - Field.R.Size) {
      TotalEnd = std::max(TotalEnd, Field.R.Start + Field.R.Size);
    }
    auto *II = &Ctx.Idents.get(Field.Name);
    auto *FD = clang::FieldDecl::Create(
        Ctx, Ret, clang::SourceLocation(), clang::SourceLocation(), II, QT,
        nullptr, nullptr, false, clang::ICIS_NoInit);
    Ret->addDecl(FD);
    Field.setASTDecl(FD);
    FieldDeclMap[FD] = &Field;
    if (BreakCycle) {
      ForcedFieldTypeStrings[FD] = formatAggregateDeclType(CycleTarget);
    }
  }
  if (MaxAlign > 1 && (TotalEnd % MaxAlign) != 0) {
    NeedPacked = true;
  }
  if (NeedPacked) {
    Ret->addAttr(clang::PackedAttr::Create(Ctx));
  }
  Ret->completeDefinition();
  TUD->addDecl(Ret);
  return Ret;
}

void ClangTypeResult::defineDecls() {
  declareDecls();
  std::set<notdec::ast::TypedDecl *> Visited;

  // Because if one record is embedded, inner record need to be defined first.
  // So, Depth-first search to visit and define type.
  std::function<void(notdec::ast::TypedDecl *)> Visit =
      [&](notdec::ast::TypedDecl *Decl) -> void {
    std::function<void(notdec::ast::HType *)> VisitType =
        [&](notdec::ast::HType *Ty) {
          if (Ty->isArrayType()) {
            VisitType(Ty->getArrayElementType());
          } else if (Ty->isTypedefType()) {
            VisitType(Ty->getAsTypedefDecl()->getType());
          } else if (Ty->isRecordType()) {
            Visit(Ty->getAsRecordDecl());
          } else if (Ty->isUnionType()) {
            Visit(Ty->getAsUnionDecl());
          } else if (auto *RT = llvm::dyn_cast<ast::RecursiveBindingType>(Ty)) {
            if (auto *Anchor = RT->getBinder()->getAnchorDecl()) {
              Visit(Anchor);
            }
          } else if (auto *RT = llvm::dyn_cast<ast::RecursiveRefType>(Ty)) {
            if (auto *Anchor = RT->getBinder()->getAnchorDecl()) {
              Visit(Anchor);
            }
          } else if (auto *Set = llvm::dyn_cast<ast::SetUnionType>(Ty)) {
            for (auto *Term : Set->getTypes()) {
              VisitType(Term);
            }
          } else if (auto *Set = llvm::dyn_cast<ast::SetInterType>(Ty)) {
            for (auto *Term : Set->getTypes()) {
              VisitType(Term);
            }
          }
          // Skip simple type, pointer type, function type
        };

    if (Decl == Result->MemoryDecl) {
      return;
    }

    if (Visited.count(Decl)) {
      return;
    }
    Visited.insert(Decl);

    auto *OldDecl = static_cast<clang::Decl *>(Decl->getASTDecl());
    assert(OldDecl != nullptr && "Decl not declared?");
    clang::Decl *ASTDecl = nullptr;
    if (auto *RD = llvm::dyn_cast<ast::RecordDecl>(Decl)) {
      for (auto &Field : RD->getFields()) {
        VisitType(Field.Type);
      }
      if (RD->getFields().empty()) {
        // declareDecls() already emitted the incomplete forward declaration in
        // TypeDeclarations; keep it instead of emitting an empty definition.
        return;
      }
      auto *CDecl = convertStruct(RD);
      CDecl->setPreviousDecl(llvm::cast<clang::TagDecl>(OldDecl));
      ASTDecl = CDecl;
    } else if (auto *UD = llvm::dyn_cast<ast::UnionDecl>(Decl)) {
      for (auto &Member : UD->getMembers()) {
        VisitType(Member.Type);
      }
      auto *CDecl = convertUnion(UD);
      CDecl->setPreviousDecl(llvm::cast<clang::TagDecl>(OldDecl));
      ASTDecl = CDecl;
    } else if (llvm::dyn_cast<ast::TypedefDecl>(Decl)) {
      // typedef only need declaration, no need to create definition.
      return;
    } else {
      assert(false && "Unknown Decl type");
    }

    if (isa<TagDecl>(ASTDecl)) {
      cast<TagDecl>(ASTDecl)->setFreeStanding(true);
    }
    // replaced with definition.
    Decl->setASTDecl(ASTDecl);
    DeclMap[ASTDecl] = Decl;
  };

  // Add all decls but memory and maintain DeclMap
  for (auto &Ent : Result->HTCtx->getDecls()) {
    auto *Decl = Ent.second.get();
    Visit(Decl);
  }

  // Create the Memory types
  createMemoryDecls();
}

void ClangTypeResult::declareDecls() {
  assert(!createNonFreeStandingStruct && "TODO");
  // if (createNonFreeStandingStruct) {
  //   calcUseRelation();
  // }

  auto *TUD = AM->getTypeDeclarations();
  // Declare all record/union tags before typedefs so a typedef's underlying
  // `struct X` already has its C tag declaration when convertType() lowers the
  // typedef (e.g. FILE -> struct _notdec_opaque_FILE).
  for (auto &Ent : Result->HTCtx->getDecls()) {
    auto *Decl = Ent.second.get();
    if (Decl == Result->MemoryDecl) {
      continue;
    }
    if (auto *RD = llvm::dyn_cast<ast::RecordDecl>(Decl)) {
      auto *CDecl =
          createRecordDecl(Ctx, TUD, clang::TagTypeKind::Struct,
                           RD->getName());
      CDecl->setFreeStanding(true);
      Decl->setASTDecl(CDecl);
      TUD->addDecl(CDecl);
    } else if (auto *UD = llvm::dyn_cast<ast::UnionDecl>(Decl)) {
      auto *CDecl = createRecordDecl(Ctx, TUD, clang::TagTypeKind::Union,
                                     UD->getName());
      CDecl->setFreeStanding(true);
      Decl->setASTDecl(CDecl);
      TUD->addDecl(CDecl);
    }
  }
  for (auto &Ent : Result->HTCtx->getDecls()) {
    auto *Decl = Ent.second.get();
    if (Decl == Result->MemoryDecl) {
      continue;
    }
    if (auto *TD = llvm::dyn_cast<ast::TypedefDecl>(Decl)) {
      clang::QualType UnderlyingType;
      if (auto *RT =
              llvm::dyn_cast_or_null<ast::RecordType>(TD->getType());
          RT != nullptr && RT->getDecl() != nullptr &&
          RT->getDecl()->getName().rfind("_notdec_opaque_", 0) == 0) {
        // The typedef's own underlying type is the forward record tag; do not
        // route it back through the opaque-alias redirect in convertType().
        UnderlyingType = Ctx.getTagType(
            clang::ElaboratedTypeKeyword::Struct, std::nullopt,
            llvm::cast<clang::RecordDecl>(getDecl(RT->getDecl())), false);
      } else {
        UnderlyingType = convertType(TD->getType());
      }
      clang::TypeSourceInfo *TInfo =
          Ctx.getTrivialTypeSourceInfo(UnderlyingType);
      auto *CDecl = clang::TypedefDecl::Create(
          Ctx, TUD, clang::SourceLocation(), clang::SourceLocation(),
          &Ctx.Idents.get(TD->getName()), TInfo);
      Decl->setASTDecl(CDecl);
      TUD->addDecl(CDecl);
    } else if (!llvm::isa<ast::RecordDecl>(Decl) &&
               !llvm::isa<ast::UnionDecl>(Decl)) {
      assert(false && "Unknown Decl type");
    }
  }
}

llvm::APInt stringToAPInt(const std::string &bytes, llvm::endianness endian) {
  const char *ptr = bytes.data();
  size_t len = bytes.size();
  size_t remaining = len;
  std::vector<uint64_t> Data;

  // 处理完整的8字节块
  while (remaining >= sizeof(uint64_t)) {
    uint64_t word = llvm::support::endian::readNext<uint64_t, 1>(ptr, endian);
    Data.push_back(word);
    remaining -= sizeof(uint64_t);
  }

  // 处理剩余字节（不足8字节的情况）
  if (remaining > 0) {
    std::array<uint8_t, sizeof(uint64_t)> buffer = {0};
    std::memcpy(buffer.data(), ptr, remaining);
    uint64_t word = llvm::support::endian::read<uint64_t, 1>(
        reinterpret_cast<const char *>(buffer.data()), endian);
    Data.push_back(word);
  }

  unsigned numBits = bytes.size() * 8;
  return llvm::APInt(numBits, llvm::ArrayRef<uint64_t>(Data));
}

void ClangTypeResult::increaseArraySize(ValueDecl *Decl, int64_t Size) {
  auto AT = llvm::cast<clang::ConstantArrayType>(Decl->getType());
  auto OldSize = AT->getSize().getZExtValue();
  if (Size <= 0 || OldSize >= static_cast<uint64_t>(Size)) {
    return;
  }
  auto NewAT =
      Ctx.getConstantArrayType(AT->getElementType(), llvm::APInt(32, Size),
                               nullptr, clang::ArraySizeModifier::Normal, 0);
  Decl->setType(NewAT);
}

static llvm::APFloat apFloatFromBytes(clang::ASTContext &Ctx,
                                      clang::QualType Ty,
                                      const std::string &data) {
  const llvm::fltSemantics &Sem = Ctx.getFloatTypeSemantics(Ty);
  const unsigned SemBits = llvm::APFloat::getSizeInBits(Sem);
  const unsigned SemBytes = (SemBits + 7) / 8;
  if (data.size() < SemBytes) {
    llvm::errs() << "Warning: insufficient bytes for floating initializer ("
                 << data.size() << " < " << SemBytes << "); using zero\n";
    return llvm::APFloat::getZero(Sem);
  }

  // 按小端字节构造 APInt；x87 80-bit (10 字节) 在 16 字节存储中只取低 10 字节。
  llvm::APInt Bits(SemBits, 0);
  for (unsigned I = 0; I < SemBytes; ++I) {
    const unsigned BitOffset = I * 8;
    const unsigned Remaining = SemBits - BitOffset;
    uint64_t Byte = static_cast<uint8_t>(data[I]);
    if (Remaining < 8) {
      Byte &= (uint64_t(1) << Remaining) - 1;
    }
    Bits |= llvm::APInt(SemBits, Byte) << BitOffset;
  }
  return llvm::APFloat(Sem, Bits);
}

clang::Expr *
ClangTypeResult::decodeInitializer(std::variant<QualType, ValueDecl *> DeclOrTy,
                                   BytesManager &Bytes) {
  ValueDecl *Decl = nullptr;
  clang::QualType Ty;
  if (auto Declp = std::get_if<ValueDecl *>(&DeclOrTy)) {
    Decl = *Declp;
    Ty = Decl->getType();
  } else {
    Ty = std::get<QualType>(DeclOrTy);
  }

  if (Ty->isIntegerType()) {
    auto BitSize = Ctx.getTypeSize(Ty);
    assert(BitSize > 0);
    auto Bs = Bytes.getRange(
        SimpleRange{.Start = 0, .Size = static_cast<OffsetTy>(BitSize / 8)});
    if (!Bs) {
      return nullptr;
    }
    auto Val = stringToAPInt(*Bs, llvm::endianness::little);
    return clang::IntegerLiteral::Create(Ctx, Val, Ty, clang::SourceLocation());
  } else if (Ty->isPointerType()) {
    auto BitSize = Ctx.getTypeSize(Ty);
    assert(BitSize > 0);
    auto Bs = Bytes.getRange(
        SimpleRange{.Start = 0, .Size = static_cast<OffsetTy>(BitSize / 8)});
    if (!Bs) {
      return nullptr;
    }
    auto Val = stringToAPInt(*Bs, llvm::endianness::little);
    return getGlobal(Val.getSExtValue());
  } else if (Ty->isRecordType()) {
    auto *RD = Ty->getAsRecordDecl();
    auto DeclIt = DeclMap.find(RD);
    if (DeclIt == DeclMap.end()) {
      // IR 结构体（TypeBuilder::visitStructType 直接建的）没有 ast::TypedDecl，
      // 不能按恢复布局构造初始化器；返回 nullptr 让调用方走通用路径。
      return nullptr;
    }
    auto ASTDecl = DeclIt->second->getAs<ast::RecordDecl>();
    llvm::SmallVector<clang::Expr *> Inits;
    if (RD->getTagKind() == clang::TagTypeKind::Struct) {
      auto &FS = ASTDecl->getFields();
      for (size_t i = 0; i < FS.size(); i++) {
        auto &Field = FS[i];
        auto *VD = getClangDecl<clang::ValueDecl>(Field.ASTDecl);
        llvm::SmallVector<DesignatedInitExpr::Designator> Designators;
        llvm::SmallVector<clang::Expr *> IndexExprs;
        Designators.push_back(
            DesignatedInitExpr::Designator::CreateFieldDesignator(
                VD->getIdentifier(), clang::SourceLocation(),
                clang::SourceLocation()));

        OffsetTy EndOff = std::numeric_limits<OffsetTy>::max();
        if (i + 1 < FS.size()) {
          EndOff = FS[i + 1].R.Start;
        }

        auto Bs = Bytes.getRange(SimpleRange{.Start = Field.R.Start,
                                             .Size = EndOff - Field.R.Start});
        if (!Bs) {
          continue;
        }
        auto BM1 = BytesManager::fromOneString(*Bs);
        auto Init = decodeInitializer(VD, *BM1);
        auto DIE = clang::DesignatedInitExpr::Create(
            Ctx, Designators, IndexExprs, clang::SourceLocation(), false, Init);
        Inits.push_back(DIE);
      }
    } else if (RD->getTagKind() == clang::TagTypeKind::Union) {
      // C11 匿名 struct 内成员也算 union 成员，但只有 Start == 0 的成员
      // 位于 union 基址；Start > 0 的成员在匿名包装 struct 内带前导
      // padding，不能把 offset=0 的字节写进它。
      auto Accessible = getUnionAccessibleFields(RD);
      clang::FieldDecl *VD = nullptr;
      for (const auto &Entry : Accessible) {
        if (Entry.Start == 0) {
          VD = Entry.Field;
          break;
        }
      }
      if (VD == nullptr) {
        // 没有 offset=0 的成员：无法用 union 初始化表达式表达原始字节。
        // 返回零值占位，避免把错位切片写进 Start > 0 成员。
        return new (Ctx) clang::ImplicitValueInitExpr(Ty);
      }
      auto Init = decodeInitializer(VD, Bytes);
      if (Init != nullptr) {
        llvm::SmallVector<DesignatedInitExpr::Designator> Designators;
        llvm::SmallVector<clang::Expr *> IndexExprs;

        Designators.push_back(
            DesignatedInitExpr::Designator::CreateFieldDesignator(
                VD->getIdentifier(), clang::SourceLocation(),
                clang::SourceLocation()));

        auto DIE = clang::DesignatedInitExpr::Create(
            Ctx, Designators, IndexExprs, clang::SourceLocation(), false, Init);
        Inits.push_back(DIE);
      }
    }

    return new (Ctx) clang::InitListExpr(Ctx, clang::SourceLocation(), Inits,
                                         clang::SourceLocation());
  } else if (Ty->isArrayType()) {
    assert(llvm::isa<clang::ConstantArrayType>(Ty.getTypePtr()) &&
           "Not ConstantArrayType?");
    auto *AT = llvm::cast<clang::ConstantArrayType>(Ty.getTypePtr());
    auto ElemTy = AT->getElementType();
    if (ElemTy->isCharType()) {
      auto Str = Bytes.decodeCStr(0);
      if (!Str.empty()) {
        auto SSize = Str.size();
        if (Decl) {
          increaseArraySize(Decl, SSize);
        }
        if (Str.back() == '\0') {
          SSize -= 1;
          Str.pop_back();
        }
        return clang::StringLiteral::Create(
            Ctx, Str, clang::StringLiteralKind::Ordinary, false,
            Ctx.getStringLiteralArrayType(ElemTy, SSize),
            {clang::SourceLocation()});
      }
    }
    auto ElemSize = getTypeSizeInChars(ElemTy);
    if (auto Err = ElemSize.takeError()) {
      llvm::errs()
          << "ClangTypeResult::decodeInitializer: Failed to get element size: "
          << Err << "\n";
      std::abort();
    }
    llvm::SmallVector<clang::Expr *> Inits;
    for (unsigned Off = 0; true; Off += *ElemSize) {
      auto Bs =
          Bytes.getRange(SimpleRange{.Start = Off, .Size = Off + *ElemSize});
      if (!Bs) {
        break;
      }
      auto BM1 = BytesManager::fromOneString(*Bs);
      auto Init = decodeInitializer(ElemTy, *BM1);
      if (Init == nullptr) {
        Init = new (Ctx) clang::ImplicitValueInitExpr(Ty);
      }
      Inits.push_back(Init);
    }
    if (Inits.size() == 0) {
      return new (Ctx) clang::ImplicitValueInitExpr(Ty);
    }
    if (Decl) {
      increaseArraySize(Decl, Inits.size());
    }
    return new (Ctx) clang::InitListExpr(Ctx, clang::SourceLocation(), Inits,
                                         clang::SourceLocation());
  } else if (Ty->isFloatingType()) {
    auto Size = Ctx.getTypeSizeInChars(Ty).getQuantity();
    auto Val = Bytes.getRange(SimpleRange{.Start = 0, .Size = Size});
    if (!Val) {
      return FloatingLiteral::Create(
          Ctx, llvm::APFloat::getZero(Ctx.getFloatTypeSemantics(Ty)), true, Ty,
          clang::SourceLocation());
    } else {
      return FloatingLiteral::Create(
          Ctx, apFloatFromBytes(Ctx, Ty, *Val), true, Ty,
          clang::SourceLocation());
    }
  } else {
    assert(false && "Unsupported type for initializer");
  }
}

clang::VarDecl *convertDeclaration(clang::ASTContext &Ctx,
                                   clang::TranslationUnitDecl *TUD,
                                   const clang::VarDecl *VD) {
  return clang::VarDecl::Create(Ctx, TUD, clang::SourceLocation(),
                                clang::SourceLocation(), VD->getIdentifier(),
                                VD->getType(), nullptr, clang::SC_None);
}

void ClangTypeResult::createMemoryDecls() {
  auto *MDecl = Result->MemoryDecl;
  if (MDecl == nullptr || MDecl->getFields().empty()) {
    // An empty memory record has no complete layout; skip it rather than
    // emitting an incomplete by-value global definition.
    return;
  }
  auto *TUD = AM->getGlobalDefinitions();

  if (MDecl) {
    if (expandMemory) {
      // split the memory type into individual var decls.
      auto &FS = MDecl->getFields();
      for (size_t i = 0; i < FS.size(); i++) {
        auto &Field = FS[i];
        // Padding fields have no concrete global; emitting an 8KB char array
        // for them would only bloat the C output.
        if (Field.isPadding || Field.R.Size == 0) {
          continue;
        }
        auto Name = Field.Name;
        if (startswith(Name, "field_")) {
          Name = Name.substr(strlen("field_"));
          Name = "global_" + Name;
        }
        clang::IdentifierInfo *II = &Ctx.Idents.get(Name);
        auto CType = toLValueType(Ctx, convertType(Field.Type));
        CType = fitFieldType(CType, Field.R.Size, Name, MDecl->getName());
        clang::VarDecl *VD = clang::VarDecl::Create(
            Ctx, TUD, clang::SourceLocation(), clang::SourceLocation(), II,
            CType, nullptr, clang::SC_None);

        TUD->addDecl(VD);
        Field.setASTDecl(VD);
        FieldDeclMap[VD] = &Field;
      }
      // handle initializer later, may depend on undeclared global.
      for (size_t i = 0; i < FS.size(); i++) {
        auto &Field = FS[i];
        if (Field.ASTDecl == nullptr) {
          continue;
        }
        auto *VD = getClangDecl<clang::VarDecl>(Field.ASTDecl);
        if (MDecl->getBytesManager()) {
          auto EndRange = std::numeric_limits<int64_t>::max();
          if (i + 1 < FS.size()) {
            EndRange = FS[i + 1].R.Start;
          }
          auto SubBytes =
              MDecl->getBytesManager()->getSubBytes(Field.R.Start, EndRange);
          clang::Expr *Init = decodeInitializer(VD, SubBytes);
          VD->setInit(Init);
        }
      }
      // Finally, try to resolve the cyclic dependency issue.
      DeclarationCounterVisitor DCV;
      for (size_t i = 0; i < FS.size(); i++) {
        auto &Field = FS[i];
        if (Field.ASTDecl == nullptr) {
          continue;
        }
        auto *VD = getClangDecl<clang::VarDecl>(Field.ASTDecl);
        if (VD->hasInit()) {
          DCV.TraverseDecl(VD);
        }
        DCV.ignoreDecl(VD);
      }
      auto GD = AM->getGlobalDeclarations();
      for (auto &Ent : DCV.getCounts()) {
        if (Ent.second > 0) {
          auto VD2 = llvm::cast<clang::VarDecl>(Ent.first);
          auto VDecl = convertDeclaration(Ctx, GD, VD2);
          const_cast<VarDecl*>(VD2)->setPreviousDecl(VDecl);
          GD->addDecl(VDecl);
        }
      }
    } else {
      // create non-freestanding memory type.
      auto *CDecl = convertStruct(MDecl, true);
      MDecl->setASTDecl(CDecl);
      CDecl->setFreeStanding(false);
      auto ElabTy = Ctx.getTagType(clang::ElaboratedTypeKeyword::Struct,
                                   std::nullopt, CDecl, true);

      DeclMap[CDecl] = MDecl;

      auto *II = &Ctx.Idents.get("MEMORY");
      MemoryVar = clang::VarDecl::Create(Ctx, TUD, clang::SourceLocation(),
                                         clang::SourceLocation(), II, ElabTy,
                                         nullptr, clang::SC_None);
      if (MDecl->getBytesManager()) {
        clang::Expr *Init =
            decodeInitializer(MemoryVar, *MDecl->getBytesManager());
        MemoryVar->setInit(Init);
      }
      TUD->addDecl(MemoryVar);
      DeclMap[MemoryVar] = MDecl;
    }
  }
}

namespace {

bool isTypeCompatibleImpl(clang::ASTContext &Ctx, clang::QualType FromQ,
                          clang::QualType ToQ, bool canDecay,
                          unsigned Depth) {
  // char[0] vs char (*)[32]
  // if (From->isPointerType() && From->getPointeeType()->isArrayType()) {
  //   return isTypeCompatible(From->getPointeeType(), To);
  // }
  // if (To->isPointerType() && To->getPointeeType()->isArrayType()) {
  //   return isTypeCompatible(From, To->getPointeeType());
  // }

  if (canDecay) {
    if (FromQ->isArrayType()) {
      FromQ = Ctx.getDecayedType(FromQ);
    }
    if (ToQ->isArrayType()) {
      ToQ = Ctx.getDecayedType(ToQ);
    }
  }

  clang::QualType FromC = FromQ.getCanonicalType();
  clang::QualType ToC = ToQ.getCanonicalType();
  const clang::Type *From = FromC.getUnqualifiedType().getTypePtr();
  const clang::Type *To = ToC.getUnqualifiedType().getTypePtr();

  // Top-level cv qualifiers do not affect value compatibility; pointee
  // qualifiers are checked explicitly in the pointer branch below.
  if (FromC.getUnqualifiedType() == ToC.getUnqualifiedType()) {
    return true;
  }
  if (From->isReferenceType() || To->isReferenceType()) {
    assert(false &&
           "TODO isTypeCompatible: reference type is not supposed to exist.");
  }

  if (From->isPointerType() && To->isPointerType()) {
    clang::QualType FromPte = From->getPointeeType();
    clang::QualType ToPte = To->getPointeeType();
    if (Depth == 0) {
      if (ToPte.getUnqualifiedType()->isVoidType() &&
          !FromPte->isFunctionType()) {
        // ISO C11 forbids implicit function pointer to (const) void * conversion.
        // Any T * / const T * / void * may flow into (const) void * without a
        // cast, but dropping the source pointee's const/volatile qualifiers is
        // not allowed (e.g. const void * -> void * stays incompatible).
        return !((FromPte.isConstQualified() && !ToPte.isConstQualified()) ||
                 (FromPte.isVolatileQualified() &&
                  !ToPte.isVolatileQualified()));
      }
      // T * -> const T * / volatile T * is safe, but dropping const or
      // volatile is not.
      if ((FromPte.isConstQualified() && !ToPte.isConstQualified()) ||
          (FromPte.isVolatileQualified() && !ToPte.isVolatileQualified())) {
        return false;
      }
    } else {
      // Deeper pointer levels require identical const/volatile qualification:
      // char ** cannot become const char ** (nor const char *const *),
      // while char ** -> char *const * and const char ** -> const char **
      // are allowed.
      if (FromPte.isConstQualified() != ToPte.isConstQualified() ||
          FromPte.isVolatileQualified() != ToPte.isVolatileQualified()) {
        return false;
      }
    }
    return isTypeCompatibleImpl(Ctx, FromPte, ToPte, false, Depth + 1);
  } else if (From->isPointerType() != To->isPointerType()) {
    // pointer and non-pointer
    return false;
  }
  if (From->isBooleanType() && To->isIntegerType()) {
    return false;
  } else if (From->isIntegerType() && To->isBooleanType()) {
    return false;
  }
  // Incomplete/opaque records and unions cannot be queried for size (Clang
  // asserts in getASTRecordLayout). Different record/union types are never
  // value-compatible here anyway.
  if (From->isStructureOrClassType() || To->isStructureOrClassType() ||
      From->isUnionType() || To->isUnionType()) {
    return false;
  }
  // uncompatible if different size
  if (Ctx.getTypeSize(From) != Ctx.getTypeSize(To)) {
    return false;
  }
  if (From->isIntegerType() && To->isIntegerType()) {
    return false;
  }
  if (From->isStructureOrClassType() || To->isStructureOrClassType()) {
    return false;
  }

  if (From->isVoidType()) {
    return false;
  }
  if (To->isVoidType()) {
    return false;
  }

  if (From->isFloatingType()) {
    return false;
  }
  if (To->isFloatingType()) {
    return false;
  }

  if (From->isAggregateType()) {
    return false;
  }
  if (To->isAggregateType()) {
    return false;
  }

  if (From->isFunctionType() && To->isFunctionType()) {
    return false;
  }
  From->dump();
  To->dump();
  assert(false && "TODO isTypeCompatible: implement the rest.");
}

} // namespace

bool ClangTypeResult::isTypeCompatible(clang::ASTContext &Ctx,
                                       clang::QualType FromQ,
                                       clang::QualType ToQ, bool canDecay) {
  return isTypeCompatibleImpl(Ctx, FromQ, ToQ, canDecay, 0);
}

clang::Expr *ClangTypeResult::gepCast(clang::Expr *Val, clang::QualType To) {
  // try to cast using gep
  if (Val->getType()->isPointerType()) {
    clang::Expr *R = Val;
    auto Exprs = tryAddZero(R);
    for (auto R : Exprs) {
      if (isTypeCompatible(Ctx, R->getType(), To)) {
        return R;
      }
    }
  } else if (llvm::isa<clang::RecordType>(Val->getType())) {
    // try to cast by select union member
    auto *Decl = llvm::cast<clang::RecordDecl>(Val->getType()->getAsTagDecl());
    if (Decl->getTagKind() == clang::TagTypeKind::Union) {
      for (const auto &Entry : getUnionAccessibleFields(Decl)) {
        if (Entry.Start != 0) {
          continue;
        }
        auto R = createMemberExpr(Ctx, Val, Entry.Field);
        if (isTypeCompatible(Ctx, R->getType(), To)) {
          return R;
        }
      }
    }
  }
  return nullptr;
}

std::vector<clang::Expr *> ClangTypeResult::tryAddZero(clang::Expr *Val) {
  std::vector<clang::Expr *> Result;
  assert(Val->getType()->isPointerType());

  std::function<void(clang::Expr *)> addZero = [&](clang::Expr *Val) {
    clang::QualType PointeeQTy = Val->getType()->getPointeeType();
    const clang::Type *PointeeTy = PointeeQTy.getTypePtr();
    if (llvm::isa<clang::RecordType>(PointeeTy)) {
      auto *Decl = llvm::cast<clang::RecordDecl>(PointeeTy->getAsTagDecl());
      auto *StructVal = deref(Ctx, Val);
      if (Decl->getTagKind() == clang::TagTypeKind::Struct) {
        auto DeclIt = DeclMap.find(Decl);
        if (DeclIt == DeclMap.end()) {
          return;
        }
        auto ASTDecl = DeclIt->second->getAs<ast::RecordDecl>();
        const ast::FieldDecl *Target = ASTDecl->getFieldAt(0);
        if (Target != nullptr) {
          auto *FD = getClangDecl<clang::FieldDecl>(Target->ASTDecl);
          assert(FD != nullptr && "Field not declared?");
          auto *ME = createMemberExpr(Ctx, StructVal, FD);
          auto R = addrOf(Ctx, ME);
          Result.push_back(R);
          return addZero(R);
        }
      } else if (Decl->getTagKind() == clang::TagTypeKind::Union) {
        for (const auto &Entry : getUnionAccessibleFields(Decl)) {
          if (Entry.Start != 0) {
            continue;
          }
          auto *ME = createMemberExpr(Ctx, StructVal, Entry.Field);
          auto R = addrOf(Ctx, ME);
          Result.push_back(R);
          addZero(R);
        }
      } else {
        Decl->dump();
        llvm::errs()
            << "Error: Unsupported Record DeclKind for pointer arithmetic: "
            << Decl->getKindName() << "\n";
      }
    } else if (PointeeQTy->isArrayType()) {
      clang::QualType DecayedTy = Ctx.getDecayedType(PointeeQTy);
      clang::QualType ElemTy = Ctx.getAsArrayType(PointeeQTy)->getElementType();
      auto Index = clang::IntegerLiteral::Create(
          Ctx, llvm::APInt(32, 0, false), Ctx.IntTy, clang::SourceLocation());
      Result.push_back(ImplicitCastExpr::Create(
          Ctx, DecayedTy, CastKind::CK_ArrayToPointerDecay, deref(Ctx, Val),
          nullptr, ExprValueKind::VK_PRValue, FPOptionsOverride()));
      auto AS = new (Ctx) clang::ArraySubscriptExpr(
          addParenthesis<clang::ArraySubscriptExpr>(Ctx, deref(Ctx, Val),
                                                    false),
          Index, ElemTy, clang::VK_LValue, clang::OK_Ordinary,
          clang::SourceLocation());
      auto R = addrOf(Ctx, AS, true);
      Result.push_back(R);
      return addZero(R);
    }
  };

  addZero(Val);
  return Result;
}

std::optional<int64_t> getIntValue(clang::Expr *Index) {
  std::optional<int64_t> OffsetNum;
  while (auto Cast = llvm::dyn_cast<clang::CastExpr>(Index)) {
    Index = Cast->getSubExpr();
  }
  if (llvm::dyn_cast<clang::IntegerLiteral>(Index)) {
    OffsetNum =
        llvm::cast<clang::IntegerLiteral>(Index)->getValue().getSExtValue();
  }
  return OffsetNum;
}

// std::pair<int64_t, clang::Expr*> splitConstantFromIndex(clang::Expr* Index) {
//   // TODO
// }

std::optional<int> isPowerOfTwo(int n) {
  if (n <= 0 || (n & (n - 1)) != 0) {
    return std::nullopt;
  }
  int count = 0;
  while (n > 1) {
    n >>= 1;
    ++count;
  }
  return count;
}

int myPow(int x, unsigned int p) {
  if (p == 0)
    return 1;
  if (p == 1)
    return x;

  int tmp = myPow(x, p / 2);
  if (p % 2 == 0)
    return tmp * tmp;
  else
    return x * tmp * tmp;
}

clang::Expr *tryDivideBySize(clang::ASTContext &Ctx, clang::Expr *Index,
                             int Size) {
  assert(Size != 0);
  if (Size == 1) {
    return Index;
  }
  DivideTransform TF(Ctx, Size);
  auto Result = TF.TransformExpr(Index);
  if (Result.isInvalid()) {
    return nullptr;
  } else {
    return Result.get();
  }
}

llvm::Expected<int64_t> ClangTypeResult::getTypeSize(const clang::Type *Ty) {
  if (llvm::isa<clang::RecordType>(Ty)) {
    // .at() 会在"IR 结构体 decl 不在 DeclMap 里"时抛 out_of_range——这类 decl
    // 由 TypeBuilder::visitStructType 直接从 IR 建，不属于 HTypeResult。降级
    // 到 ASTContext 的真实布局而不是终止进程。
    auto It = DeclMap.find(Ty->getAsRecordDecl());
    if (It != DeclMap.end()) {
      auto ASTDecl = It->second;
      auto Range = ast::getRange(ASTDecl);
      if (Range.Start < 0) {
        return llvm::createStringError(
            llvm::inconvertibleErrorCode(),
            "Invalid start offset for a valid size: %d", Range.Start);
      }
      return (Range.Start + Range.Size) * 8;
    }
  }
  // Clang's getTypeSize() asserts when asked for an incomplete type layout.
  // Checking isIncompleteType() (canonical/sugar-aware) protects TypedefType
  // opaque handles (FILE, DIR, ...), incomplete arrays, and incomplete records
  // that are not in DeclMap instead of only direct RecordType nodes.
  if (Ty->isIncompleteType()) {
    if (const auto *RD = Ty->getAsRecordDecl();
        RD != nullptr && !RD->getName().empty()) {
      return llvm::createStringError(
          llvm::inconvertibleErrorCode(),
          "incomplete type has no size: %s",
          RD->getNameAsString().c_str());
    }
    return llvm::createStringError(llvm::inconvertibleErrorCode(),
                                   "incomplete type has no size");
  }
  return Ctx.getTypeSize(Ty);
}

llvm::Expected<int64_t>
ClangTypeResult::getTypeSizeInChars(const clang::Type *Ty) {
  if (llvm::isa<clang::RecordType>(Ty)) {
    auto It = DeclMap.find(Ty->getAsRecordDecl());
    if (It != DeclMap.end()) {
      auto ASTDecl = It->second;
      auto Range = ast::getRange(ASTDecl);
      if (Range.Start < 0) {
        return llvm::createStringError(
            llvm::inconvertibleErrorCode(),
            "Invalid start offset for a valid size: %d", Range.Start);
      }
      return Range.Start + Range.Size;
    }
  }
  if (Ty->isIncompleteType()) {
    if (const auto *RD = Ty->getAsRecordDecl();
        RD != nullptr && !RD->getName().empty()) {
      return llvm::createStringError(
          llvm::inconvertibleErrorCode(),
          "incomplete type has no size: %s",
          RD->getNameAsString().c_str());
    }
    return llvm::createStringError(llvm::inconvertibleErrorCode(),
                                   "incomplete type has no size");
  }
  return Ctx.getTypeSizeInChars(Ty).getQuantity();
}

// TODO: How to handle Union with multiple possible solutions?
clang::Expr *ClangTypeResult::tryHandlePtrAdd(clang::Expr *Base,
                                              clang::Expr *Index,
                                              bool Quiet) {
  assert((Base->getType()->isPointerType() ||
          Base->getType()->canDecayToPointerType()) &&
         "tryHandlePtrAdd: Base is not a pointer type");
  if (Index != nullptr && !Index->getType()->isIntegerType()) {
    Index = coerceExprToInteger(Ctx, Index, Ctx.getIntPtrType());
  }
  clang::QualType ValQTy = Base->getType();
  const clang::Type *ValTy = Base->getType().getTypePtr();

  if (Base->getType()->isVoidPointerType()) {
    return nullptr;
  }

  // 1. pointer arithmetic is only allowed in the beginning, and only once.
  std::optional<int64_t> OffsetNum = getIntValue(Index);
  if (Quiet && (!OffsetNum || *OffsetNum < 0)) {
    return nullptr;
  }
  if (ValTy->isPointerType()) {
    auto ElemTy = Ctx.getCanonicalType(ValTy->getPointeeType().getTypePtr());
    auto ElemSize = llvm::expectedToOptional(getTypeSizeInChars(ElemTy));
    // IsByteGEP 的下钻只表达 record 内部成员偏移；offset >= 整个 record
    // 的大小属于数组步进/越界，不做无意义的指针步进后静默失败，交给
    // buildByteOffsetGEP 保持原字节语义。
    if (Quiet && llvm::isa<clang::RecordType>(ElemTy)) {
      if (!ElemSize || *ElemSize <= 0 || !OffsetNum || *OffsetNum < 0 ||
          *OffsetNum >= *ElemSize) {
        return nullptr;
      }
    }
    // TODO if it is multiple of OffsetNum, try divide Index by ElemSize
    if (ElemSize && *ElemSize != 0 && OffsetNum && *OffsetNum > *ElemSize) {
      // try to divide the index by ElemSize.
      auto NewIndex = *OffsetNum / *ElemSize;
      auto RemainIndex = *OffsetNum % *ElemSize;
      auto NewIndexExpr = clang::IntegerLiteral::Create(
          Ctx, llvm::APInt(32, NewIndex, false), Index->getType(),
          clang::SourceLocation());
      Base = createBinaryOperator(Ctx, Base, NewIndexExpr, clang::BO_Add,
                                  ValQTy, clang::VK_LValue);
      if (RemainIndex == 0) {
        return Base;
      } else {
        // set the remainder index.
        Index = clang::IntegerLiteral::Create(
            Ctx, llvm::APInt(32, RemainIndex, false), Index->getType(),
            clang::SourceLocation());
      }
    }
  }

  while (Index != nullptr) {
    ValQTy = Base->getType();
    const clang::Type *ValTy = ValQTy.getTypePtr();
    auto PointeeTy =
        Ctx.getCanonicalType(ValTy->getPointeeOrArrayElementType());
    auto DerefBase = deref(Ctx, Base);
    // try to get the constant offset.
    OffsetNum = getIntValue(Index);

    if (OffsetNum && OffsetNum.value() == 0) {
      // zero offset means finished
      return Base;
    }

    // Struct or Union type, but index is not constant: fail?
    if (llvm::isa<clang::RecordType>(PointeeTy)) {
      if (!OffsetNum) {
        // TODO try to resolve this case using zero offset conversion?
        if (!Quiet) {
          if (Diag != nullptr) {
            Diag->note(
                "", clangObjToString(Base->getType()),
                "struct/union pointer arithmetic with non-constant index; "
                "falling back to byte-wise pointer arithmetic");
          }
        }
        return nullptr;
      }
      auto *Decl = llvm::cast<clang::RecordDecl>(PointeeTy->getAsTagDecl());
      if (Decl->getTagKind() == clang::TagTypeKind::Struct) {
        auto DeclIt = DeclMap.find(Decl);
        if (DeclIt == DeclMap.end()) {
          // IR 结构体没有恢复布局，按字节偏移继续。
          return nullptr;
        }
        auto ASTDecl = DeclIt->second->getAs<ast::RecordDecl>();
        if (Quiet &&
            (ASTDecl == nullptr || ast::getRange(ASTDecl).Start < 0)) {
          return nullptr;
        }
        const ast::FieldDecl *Target = ASTDecl->getFieldAt(*OffsetNum);
        if (Target == nullptr) {
          if (!Quiet) {
            if (Diag != nullptr) {
              Diag->note(
                  "",
                  "offset " + std::to_string(*OffsetNum) + " in " +
                      clangObjToString(clang::QualType(PointeeTy, 0)),
                  "failed to get field at offset; falling back to byte-wise "
                  "pointer arithmetic");
            }
          }
          return nullptr;
        }
        assert(Target->ASTDecl != nullptr && "Field not declared?");
        auto *FD = getClangDecl<clang::FieldDecl>(Target->ASTDecl);

        auto *ME = createMemberExpr(Ctx, DerefBase, FD);

        Base = addrOf(Ctx, ME);
        auto RemainingOffset = *OffsetNum - Target->R.Start;
        if (RemainingOffset == 0) {
          return Base;
        } else {
          Index = clang::IntegerLiteral::Create(
              Ctx, llvm::APInt(32, RemainingOffset, false), Index->getType(),
              clang::SourceLocation());
        }
      } else if (Decl->getTagKind() == clang::TagTypeKind::Union) {
        // assert(false && "todo");
        if (!Quiet) {
          if (Diag != nullptr) {
            Diag->note("", clangObjToString(Base->getType()),
                       "TODO how to handle ptradd for union?");
          }
        }
        auto Accessible = getUnionAccessibleFields(Decl);
        clang::FieldDecl *ZeroField = nullptr;
        for (const auto &Entry : Accessible) {
          if (Entry.Start == 0) {
            ZeroField = Entry.Field;
            break;
          }
        }
        if (ZeroField == nullptr) {
          return nullptr;
        }
        auto *ME = createMemberExpr(Ctx, DerefBase, ZeroField);
        if (Quiet) {
          // Quiet 下钻不能调用 handlePtrAdd：它失败时会产出 (char*) 兜底，
          // 非空结果会绕过外层的结构化成员判断。
          return tryHandlePtrAdd(addrOf(Ctx, ME), Index, /*Quiet=*/true);
        }
        return handlePtrAdd(addrOf(Ctx, ME), Index);
      } else {
        if (!Quiet) {
          Decl->dump();
          llvm::errs()
              << "Error: Unsupported Record DeclKind for pointer arithmetic: "
              << Decl->getKindName() << "\n";
        }
        return nullptr;
      }
    } else if (auto ArrayTy = PointeeTy->getAsArrayTypeUnsafe()) {
      // Array type: try to divide by size and convert to array indexing?
      auto ElemTy = ArrayTy->getElementType();
      // divide the offset by the size of the type.
      auto ElemSize = getTypeSizeInChars(ElemTy);
      if (auto Err = ElemSize.takeError()) {
        if (!Quiet) {
          llvm::errs() << "Failed to get ArrayElem Size: "
                       << toString(std::move(Err)) << "\n";
        }
        // std::abort();
        return nullptr;
      }

      clang::Expr *CurrentIndex = nullptr;
      // TODO Remaining Offset?
      // clang::Expr *RestIndex = nullptr;
      if (*ElemSize > 1) {
        // try to divide the index by ElemSize.
        CurrentIndex = tryDivideBySize(Ctx, Index, *ElemSize);
        if (!CurrentIndex) {
          // failed to create array subscript
          if (!Quiet) {
            if (Diag != nullptr) {
              Diag->note(
                  "",
                  "element size " + std::to_string(*ElemSize) + " in " +
                      clangObjToString(Base->getType()),
                  "failed to create array subscript, cannot divide by element "
                  "size; falling back to byte-wise pointer arithmetic");
            }
          }
          return nullptr;
        }
      } else {
        // Array size is 1, no need to divide by 1.
        CurrentIndex = Index;
      }

      // Create array indexing?
      auto AS = new (Ctx) clang::ArraySubscriptExpr(
          addParenthesis<clang::ArraySubscriptExpr>(Ctx, deref(Ctx, Base),
                                                    false),
          CurrentIndex, ElemTy, clang::VK_LValue, clang::OK_Ordinary,
          clang::SourceLocation());

      Base = addrOf(Ctx, AS);
      // TODO Remaining Offset?
      // auto RemainingOffset = *OffsetNum % ElemSize;
      // if (RemainingOffset == 0) {
      return Base;
      // } else {
      //   Index = clang::IntegerLiteral::Create(
      //       Ctx, llvm::APInt(32, RemainingOffset, false), Index->getType(),
      //       clang::SourceLocation());
      // }
    } else {
      if (!Quiet) {
        if (Diag != nullptr) {
          Diag->note(
              "", clangObjToString(Base->getType()),
              "unsupported type for pointer arithmetic; falling back to "
              "byte-wise pointer arithmetic");
        }
      }
      return nullptr;
    }
  }
  // when done, should directly return. only break when failed.
  return nullptr;
}

clang::Expr *ClangTypeResult::handlePtrAdd(clang::Expr *Val,
                                           clang::Expr *Index) {
  assert((Val->getType()->isPointerType() ||
          Val->getType()->canDecayToPointerType()) &&
         "handlePtrAdd: Val is not a pointer type");
  if (Index != nullptr && !Index->getType()->isIntegerType()) {
    Index = coerceExprToInteger(Ctx, Index, Ctx.getIntPtrType());
  }
  auto Result = tryHandlePtrAdd(Val, Index);
  if (Result != nullptr) {
    return Result;
  }
  // create cast to char* and add.
  auto CharPtrTy = Ctx.getPointerType(Ctx.CharTy);
  auto Casted = createCStyleCastExpr(Ctx, CharPtrTy, clang::VK_LValue,
                                     clang::CK_BitCast, Val);
  auto Add = createBinaryOperator(Ctx, Casted, Index, clang::BO_Add, CharPtrTy,
                                  clang::VK_LValue);
  return Add;
}

clang::Expr *ClangTypeResult::getGlobal(int64_t Offset) {
  if (!expandMemory) {
    return handlePtrAdd(
        addrOf(Ctx, makeDeclRefExpr(MemoryVar)),
        clang::IntegerLiteral::Create(Ctx, llvm::APInt(32, Offset, false),
                                      Ctx.IntTy, clang::SourceLocation()));
  } else {
    // unroll handlePtrAdd for memory.
    auto MemASTDecl = Result->MemoryDecl;
    const ast::FieldDecl *Target = nullptr;
    if (MemASTDecl) {
      Target = MemASTDecl->getFieldAt(Offset);
    }
    if (Target != nullptr && Target->ASTDecl != nullptr) {
      auto RemainingOffset = Offset - Target->R.Start;
      auto *Var = getClangDecl<clang::VarDecl>(Target->ASTDecl);
      if (RemainingOffset == 0) {
        return addrOf(Ctx, makeDeclRefExpr(Var));
      } else {
        return handlePtrAdd(addrOf(Ctx, makeDeclRefExpr(Var)),
                            clang::IntegerLiteral::Create(
                                Ctx, llvm::APInt(32, RemainingOffset, false),
                                Ctx.IntTy, clang::SourceLocation()));
      }
    }
    // Not covered by a concrete global (e.g. .rodata string address, padding
    // field, or offset outside MemoryDecl): callers fall back to a raw integer
    // cast.
    return nullptr;
  }
}
} // namespace notdec::llvm2c
