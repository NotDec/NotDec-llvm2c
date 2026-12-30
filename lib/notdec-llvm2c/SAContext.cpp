// SAContext：整个模块共享的 C 侧上下文（声明、intrinsic、全局名字、关键字）。
//
// 从 StructuralAnalysis.cpp 拆出来的：它只依赖 ASTManager / TypeBuilder /
// IdentifierNamer，不碰语句 CFG；和 SAFuncContext（每个函数一份）分开。

#include <clang/AST/ASTContext.h>
#include <clang/AST/Decl.h>
#include <clang/AST/Expr.h>
#include <clang/AST/Stmt.h>
#include <clang/AST/Type.h>
#include <clang/Analysis/CFG.h>
#include <clang/Basic/TargetInfo.h>
#include <clang/Basic/TokenKinds.h>
#include <llvm/ADT/APFloat.h>
#include <llvm/ADT/StringExtras.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/Type.h>

#include "ASTManager.h"
#include "notdec-backends/Core/HType.h"
#include "notdec-backends/Core/Utils.h"
#include "notdec-backends/Core/ValueUseAnalysis.h"
#include "notdec-llvm2c/CBackendHelpers.h"
#include "notdec-llvm2c/CFG.h"
#include "notdec-llvm2c/Interface.h"
#include "notdec-llvm2c/StructuralAnalysis.h"
#include "notdec-llvm2c/TypeManager.h"
#include "notdec-llvm2c/Utils.h"

#define DEBUG_TYPE "sa-context"

namespace notdec::llvm2c {

static std::string escapeName(std::string Name) {
  for (auto &c : Name) {
    if (!std::isalnum(c) && c != '_') {
      c = '_';
    }
  }
  return Name;
}




/// Get the signedness of the binary operator.


/// Convert the LLVM compare operator to Clang binary operator op.

/// Convert the LLVM binary operator to a Clang binary operator op.

bool SAContext::isKeyword(llvm::StringRef Name) {
  return Keywords.find(Name) != Keywords.end();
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
  clang::FunctionProtoType::ExtProtoInfo EPI;
  EPI.Variadic = isVariadic;
  auto FTy = getASTContext().getFunctionType(RetTy, ParamTys, EPI);

  // create function decl
  clang::IdentifierInfo *II = getIdentifierInfo(Name);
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
  if (Ty->isHalfTy()) {
    if (!Ctx.Float16Ty.isNull()) {
      return Ctx.Float16Ty;
    }
    if (!Ctx.HalfTy.isNull()) {
      return Ctx.HalfTy;
    }
    return Ctx.FloatTy;
  }
  if (Ty->isBFloatTy()) {
    if (!Ctx.BFloat16Ty.isNull()) {
      return Ctx.BFloat16Ty;
    }
    return Ctx.Float16Ty;
  }
  if (Ty->isFloatTy()) {
    return Ctx.FloatTy;
  }
  if (Ty->isDoubleTy()) {
    return Ctx.DoubleTy;
  }
  if (Ty->isX86_FP80Ty()) {
    return Ctx.LongDoubleTy;
  }
  if (Ty->isFP128Ty() || Ty->isPPC_FP128Ty()) {
    if (Ctx.getTargetInfo().hasFloat128Type() && !Ctx.Float128Ty.isNull()) {
      return Ctx.Float128Ty;
    }
    return Ctx.LongDoubleTy;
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
  } else if (suffix == "f80" || suffix == "f96" || suffix == "f128") {
    return Ctx.LongDoubleTy;
  }
  if (suffix.size() >= 2 && suffix[0] == 'i') {
    unsigned Bits = 0;
    if (suffix[1] >= '0' && suffix[1] <= '9' &&
        llvm::to_integer(llvm::StringRef(suffix).drop_front(1), Bits, 10) &&
        Bits > 0 && Bits <= llvm::IntegerType::MAX_INT_BITS) {
      if (Bits == 1) {
        return Ctx.BoolTy;
      }
      if (Bits == 8 || Bits == 16 || Bits == 32 || Bits == 64) {
        return Ctx.getIntTypeForBitwidth(Bits, Signed);
      }
      if (Bits == 128) {
        QualType T = Signed ? Ctx.Int128Ty : Ctx.UnsignedInt128Ty;
        return T.isNull() ? Ctx.getBitIntType(!Signed, 128) : T;
      }
      return Ctx.getBitIntType(!Signed, Bits);
    }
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
      Intrinsic::ucmp,     Intrinsic::scmp,      Intrinsic::vastart,
      Intrinsic::vaend,    Intrinsic::vacopy,    Intrinsic::sqrt,
      Intrinsic::round,    Intrinsic::floor,     Intrinsic::ceil,
      Intrinsic::trunc,    Intrinsic::rint,      Intrinsic::fabs,
  };

  auto *TUD = AM->getFunctionDeclarations();
  clang::FunctionDecl *FD = nullptr;
  // M2/M6/M3: memset/memcpy/memmove 的统一声明逻辑。
  // - 第 3 参数用 size_t（getSizeType()），随目标位宽变化（x86_64 ->
  //   unsigned long，i386 -> unsigned int），避免截断/错位；
  // - memcpy/memmove 第 2 参数按 pointee const 构造 `const void *`，避免
  //   VoidPtrTy.withConst() 打印成 `void *const source` 触发 clang
  //   -Wincompatible-library-redeclaration；
  // - 仅当既有同名声明恰好 3 个非变参参数时才复用；否则记录降级 warning，
  //   并用 escapeName(llvm.<name>)[_N] 创建独立声明，避免同名冲突/参数错位。
  auto buildMemDecl = [&](const char *DeclName, llvm::Intrinsic::ID ID)
      -> clang::FunctionDecl * {
    // getSizeType() 返回 clang 内部 typedef `__size_t`，直接打印会生成
    // 未定义类型名。取 canonical type 得到目标字宽对应的无符号内建类型：
    // x86_64 -> unsigned long，i386 -> unsigned int。
    QualType SizeTy = getASTContext().getSizeType().getCanonicalType();
    if (ID == llvm::Intrinsic::memset) {
      // void *memset(void *ptr, int value, size_t num);
      const char *Names[] = {"ptr", "value", "num"};
      QualType ParamTys[3] = {getASTContext().VoidPtrTy, getASTContext().IntTy,
                              SizeTy};
      QualType RetTy = getASTContext().VoidPtrTy;
      return createFunctionDecl(TUD, DeclName, Names, ParamTys, RetTy);
    }
    // void *memcpy/memmove(void *destination, const void *source, size_t num);
    const char *Names[] = {"destination", "source", "num"};
    QualType ParamTys[3] = {
        getASTContext().VoidPtrTy,
        getASTContext().getPointerType(getASTContext().VoidTy.withConst()),
        SizeTy};
    QualType RetTy = getASTContext().VoidPtrTy;
    return createFunctionDecl(TUD, DeclName, Names, ParamTys, RetTy);
  };
  auto resolveMemDecl = [&](const char *LibcName,
                            llvm::Intrinsic::ID ID) -> clang::FunctionDecl * {
    if (auto *F1 = AM->getFuncDeclaration(LibcName)) {
      if (F1->getNumParams() == 3 && !F1->isVariadic()) {
        return F1;
      }
      Diags.warning(
          "", F.getName(),
          "existing declaration has incompatible signature; creating a "
          "distinct fallback declaration for the intrinsic");
      std::string Base = escapeName(F.getName().str());
      std::string Candidate = Base;
      for (unsigned Suffix = 1;
           AM->getFuncDeclaration(Candidate.c_str()) != nullptr; ++Suffix) {
        Candidate = Base + "_" + std::to_string(Suffix);
      }
      auto *NewDecl = buildMemDecl(Candidate.c_str(), ID);
      TUD->addDecl(NewDecl);
      return NewDecl;
    }
    auto *NewDecl = buildMemDecl(LibcName, ID);
    TUD->addDecl(NewDecl);
    return NewDecl;
  };

  auto getMathBaseName = [](llvm::Intrinsic::ID ID) -> const char * {
    switch (ID) {
    case llvm::Intrinsic::sqrt:
      return "sqrt";
    case llvm::Intrinsic::round:
      return "round";
    case llvm::Intrinsic::floor:
      return "floor";
    case llvm::Intrinsic::ceil:
      return "ceil";
    case llvm::Intrinsic::trunc:
      return "trunc";
    case llvm::Intrinsic::rint:
      return "rint";
    case llvm::Intrinsic::fabs:
      return "fabs";
    default:
      return nullptr;
    }
  };

  // Shared fallback for general/unsupported intrinsic declarations: reuse a
  // compatible escaped-name declaration or synthesize one from the IR
  // signature. TypeBuilder lowering diagnostics are preserved so degraded
  // signatures (e.g. vector types lowered to byte arrays) remain visible.
  // Incompatible existing names get a `_1`, `_2`, ... suffix so we never emit
  // duplicate C declarations or an unhandled-intrinsic warning.
  auto getOrCreateGenericIntrinsicDecl =
      [&](llvm::Function &F) -> clang::FunctionDecl * {
    clang::ASTContext &Ctx = getASTContext();
    QualType RetTy = getTypeBuilder().visitType(*F.getReturnType());
    llvm::SmallVector<QualType, 4> ParamTys;
    for (auto &Arg : F.args()) {
      QualType ParamTy = getTypeBuilder().visitType(*Arg.getType());
      if (ParamTy.isNull()) {
        ParamTy = Ctx.VoidPtrTy;
      }
      ParamTys.push_back(ParamTy);
    }
    if (RetTy.isNull()) {
      RetTy = Ctx.VoidTy;
    }
    // createFunctionDecl rewrites array/function return types to void* and
    // emits a warning for them.  Signature matching must compare against that
    // effective return type, while createFunctionDecl still receives the
    // original RetTy so it can report the downgrade exactly once.
    const bool RetRewritten =
        RetTy->isArrayType() || RetTy->isFunctionType();
    QualType EffectiveRetTy = RetRewritten ? Ctx.VoidPtrTy : RetTy;

    auto SameTy = [&](QualType A, QualType B) -> bool {
      if (Ctx.hasSameUnqualifiedType(A, B)) {
        return true;
      }
      QualType DA = A->isArrayType() ? Ctx.getDecayedType(A) : A;
      QualType DB = B->isArrayType() ? Ctx.getDecayedType(B) : B;
      return Ctx.hasSameUnqualifiedType(DA, DB);
    };
    auto SameSignature = [&](clang::FunctionDecl *Existing) -> bool {
      if (Existing == nullptr || Existing->isVariadic() != F.isVarArg() ||
          Existing->getNumParams() != ParamTys.size()) {
        return false;
      }
      if (!SameTy(Existing->getReturnType(), EffectiveRetTy)) {
        return false;
      }
      for (unsigned I = 0; I < ParamTys.size(); ++I) {
        if (!SameTy(Existing->getParamDecl(I)->getType(), ParamTys[I])) {
          return false;
        }
      }
      return true;
    };

    std::string BaseName = escapeName(F.getName().str());
    std::string Candidate = BaseName;
    for (unsigned Suffix = 1;; ++Suffix) {
      clang::FunctionDecl *Existing =
          AM->getFuncDeclaration(Candidate.c_str());
      if (Existing == nullptr) {
        break;
      }
      if (SameSignature(Existing)) {
        return Existing;
      }
      Candidate = BaseName + "_" + std::to_string(Suffix);
    }

    llvm::SmallVector<std::string, 4> NameStorage;
    llvm::SmallVector<const char *, 4> Names;
    NameStorage.reserve(ParamTys.size());
    Names.reserve(ParamTys.size());
    for (unsigned I = 0; I < ParamTys.size(); ++I) {
      NameStorage.push_back("a" + std::to_string(I));
      Names.push_back(NameStorage.back().c_str());
    }
    auto *NewDecl = createFunctionDecl(TUD, Candidate.c_str(), Names, ParamTys,
                                       RetTy, F.isVarArg());
    TUD->addDecl(NewDecl);
    return NewDecl;
  };

  // Scalar C99 math intrinsics map to the standard libm entry points:
  // float -> <base>f, double -> <base>, and x86_fp80 -> <base>l only when
  // the target ABI's long double is x87 80-bit extended.  Vector/half/
  // bfloat/fp128, x86_fp80 on targets with a different long double format,
  // or mismatched signatures fall through to the generic escaped-name
  // declaration path (GeneralHandlingIntrinsicID).
  std::string MathCName;
  QualType MathTy;
  if (const char *MathBase = getMathBaseName(F.getIntrinsicID())) {
    if (F.arg_size() == 1 && !F.isVarArg() &&
        F.getArg(0)->getType() == F.getReturnType()) {
      llvm::Type *RetTy = F.getReturnType();
      clang::ASTContext &Ctx = getASTContext();
      const char *Suffix = nullptr;
      if (RetTy->isFloatTy()) {
        MathTy = Ctx.FloatTy;
        Suffix = "f";
      } else if (RetTy->isDoubleTy()) {
        MathTy = Ctx.DoubleTy;
        Suffix = "";
      } else if (RetTy->isX86_FP80Ty()) {
        if (&Ctx.getTargetInfo().getLongDoubleFormat() ==
            &llvm::APFloat::x87DoubleExtended()) {
          MathTy = Ctx.LongDoubleTy;
          Suffix = "l";
        }
      }
      if (Suffix != nullptr && !MathTy.isNull()) {
        MathCName = std::string(MathBase) + Suffix;
      }
    }
  }

  // Scalar 16/32/64-bit llvm.bswap lowers to the Clang/GCC builtin
  // __builtin_bswap{16,32,64}.  The FunctionDecl is synthetic and is
  // intentionally not added to TUD so no redundant extern llvm_bswap_*
  // declaration is printed.  Other widths (e.g. i128) and vector forms fall
  // through to the generic intrinsic declaration path below.
  QualType BswapIntTy;
  const char *BswapBuiltinName = nullptr;
  if (F.getIntrinsicID() == llvm::Intrinsic::bswap && F.arg_size() == 1) {
    auto *RetIntTy = llvm::dyn_cast<llvm::IntegerType>(F.getReturnType());
    if (RetIntTy != nullptr &&
        F.getArg(0)->getType() == F.getReturnType()) {
      switch (RetIntTy->getBitWidth()) {
      case 16:
        BswapBuiltinName = "__builtin_bswap16";
        break;
      case 32:
        BswapBuiltinName = "__builtin_bswap32";
        break;
      case 64:
        BswapBuiltinName = "__builtin_bswap64";
        break;
      default:
        break;
      }
      if (BswapBuiltinName != nullptr) {
        BswapIntTy = getASTContext().getIntTypeForBitwidth(
            RetIntTy->getBitWidth(), /*Signed=*/false);
        if (BswapIntTy.isNull()) {
          BswapBuiltinName = nullptr;
        }
      }
    }
  }

  if (F.getIntrinsicID() == llvm::Intrinsic::memset) {
    // void * memset ( void * ptr, int value, size_t num );
    FD = resolveMemDecl("memset", llvm::Intrinsic::memset);
  } else if (F.getIntrinsicID() == llvm::Intrinsic::memcpy) {
    // call void @llvm.memcpy.p0i8.p0i8.i64(i8* %6, i8* inttoptr (i32 1136 to
    // i8*), i64 44, i1 false)
    // void *memcpy(void *destination, const void *source, size_t num);
    FD = resolveMemDecl("memcpy", llvm::Intrinsic::memcpy);
  } else if (F.getIntrinsicID() == llvm::Intrinsic::memmove) {
    // call void @llvm.memmove.p0.p0.i64(ptr %dst, ptr %src, i64 44,
    //                                   i1 false)
    // void *memmove(void *destination, const void *source, size_t num);
    FD = resolveMemDecl("memmove", llvm::Intrinsic::memmove);
  } else if (!MathCName.empty()) {
    clang::ASTContext &Ctx = getASTContext();
    if (auto *F1 = AM->getFuncDeclaration(MathCName.c_str())) {
      if (!F1->isVariadic() && F1->getNumParams() == 1 &&
          Ctx.hasSameUnqualifiedType(F1->getReturnType(), MathTy) &&
          Ctx.hasSameUnqualifiedType(F1->getParamDecl(0)->getType(),
                                     MathTy)) {
        return F1;
      }
      return getOrCreateGenericIntrinsicDecl(F);
    }
    const char *Names[] = {"x"};
    QualType ParamTys[1] = {MathTy};
    FD = createFunctionDecl(TUD, MathCName.c_str(), Names, ParamTys, MathTy);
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
  } else if (F.getIntrinsicID() == llvm::Intrinsic::trap) {
    // Lower llvm.trap directly to the Clang/GCC builtin `__builtin_trap()`.
    // The FunctionDecl is synthetic and intentionally not added to TUD so no
    // redundant external declaration is printed.
    clang::IdentifierInfo *II = &getASTContext().Idents.get("__builtin_trap");
    clang::FunctionProtoType::ExtProtoInfo EPI;
    clang::QualType FnTy =
        getASTContext().getFunctionType(getASTContext().VoidTy, {}, EPI);
    FD = clang::FunctionDecl::Create(
        getASTContext(), TUD, clang::SourceLocation(), clang::SourceLocation(),
        II, FnTy, nullptr, clang::SC_Extern);
  } else if (BswapBuiltinName != nullptr) {
    // Lower llvm.bswap directly to the Clang/GCC builtin
    // __builtin_bswap{16,32,64}.  The FunctionDecl is synthetic and
    // intentionally not added to TUD so no redundant external declaration is
    // printed.
    const char *Names[] = {"value"};
    QualType ParamTys[1] = {BswapIntTy};
    FD = createFunctionDecl(TUD, BswapBuiltinName, Names, ParamTys, BswapIntTy);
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
    FD = getOrCreateGenericIntrinsicDecl(F);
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
  getIdentifierNamer().setPreserveIRNames(getOpts().preserve_ir_names);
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
    getIdentifierNamer().setCurrentFunction(F.getName());
    getIdentifierNamer().reserveFunctionNames(F);
    // llvm::errs() << "SAContext: Declare Function: " << F.getName() << "\n";

    // create function decl
    clang::IdentifierInfo *II =
        getIdentifierInfo(getIdentifierNamer().getFuncName(F));
    clang::FunctionProtoType::ExtProtoInfo EPI;
    EPI.Variadic = F.isVarArg();
    ExternalDeclPrototypePlan ProtoPlan;
    if (CT != nullptr) {
      ProtoPlan =
          planExternalDeclPrototype(F, *CT, getASTContext(), &Diags);
    }
    clang::FunctionDecl *FD = clang::FunctionDecl::Create(
        getASTContext(), TUD, clang::SourceLocation(), clang::SourceLocation(),
        II, TB.getFunctionType(F, EPI, &ProtoPlan), nullptr,
        getStorageClass(F));

    // create function parameters
    llvm::SmallVector<clang::ParmVarDecl *, 8> Params;
    for (llvm::Argument &Arg : F.args()) {
      clang::IdentifierInfo *ArgII =
          getIdentifierInfo(getIdentifierNamer().getArgName(Arg));
      // 参数声明必须和 FD 的函数类型用同一套 ABI 规则，否则打印出来的
      // 参数类型会和函数类型不一致（`extern int printf(long, ...)`）。
      clang::ParmVarDecl *PVD = clang::ParmVarDecl::Create(
          getASTContext(), FD, clang::SourceLocation(), clang::SourceLocation(),
          ArgII, TB.getParamType(Arg, &ProtoPlan), nullptr, clang::SC_None,
          nullptr);
      Params.push_back(PVD);
    }
    if (ProtoPlan.ApplyFixedParams) {
      for (unsigned I = 0; I < ProtoPlan.FixedParamTypes.size(); ++I) {
        std::string ArgName = "arg" + std::to_string(I);
        clang::IdentifierInfo *ArgII = getIdentifierInfo(ArgName);
        clang::ParmVarDecl *PVD = clang::ParmVarDecl::Create(
            getASTContext(), FD, clang::SourceLocation(),
            clang::SourceLocation(), ArgII, ProtoPlan.FixedParamTypes[I],
            nullptr, clang::SC_None, nullptr);
        Params.push_back(PVD);
      }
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
      // 数组对象必须保留 IR 的存储形状。恢复类型描述的是"从这个对象读出来
      // 的值"——`@.str = [4 x i8] c"dat"` 常被恢复成 char*（或 top:64），
      // 若拿它声明对象会得到 `char *const _str = "dat"`，而使用处是
      // `(void *)&_str`（IR 里 @.str 是数组地址），于是变成"指向指针变量的
      // 指针"，strcmp/printf 拿到的是指针自己的地址，语义错误。
      const bool KeepArrayStorage =
          StorageTy->isArrayType() && !RecoveredTy->isArrayType();
      if (KeepArrayStorage) {
        // 保持 PTy（即 IR 存储类型），不走恢复类型覆盖。
      } else {
        // 恢复类型描述的是全局对象地址的类型（LLVM GlobalVariable 的值就是
        // 对象地址），即 RecoveredTy 通常是指向对象存储类型的指针。声明
        // VarDecl 时需要去掉这层指针，否则 `@stderr = external global i64`
        // 恢复出的 `void **` 会被声明成 `extern void **stderr;`，而加载处
        // `&stderr` 解引用后会多套一层指针。只有 pointee 是合法的完整 C
        // 对象类型时才解包；`void *`、函数指针和不完整结构体指针都不解包，
        // 走后续兼容性/回退分支（兼容性判断也会对不完整类型调用 getTypeSize，
        // 因此同样只对完整对象类型尝试解包）。
        QualType RecoveredPointeeTy = RecoveredTy->getPointeeType();
        if (RecoveredTy->isPointerType() && !RecoveredPointeeTy.isNull() &&
            !RecoveredPointeeTy->isVoidType() &&
            !RecoveredPointeeTy->isFunctionType() &&
            !RecoveredPointeeTy->isIncompleteType()) {
          PTy = RecoveredPointeeTy;
        } else if (TB.isTypeCompatible(RecoveredTy, PTy)) {
          PTy = RecoveredTy;
        } else if (!RecoveredPointeeTy.isNull() &&
            !RecoveredPointeeTy->isVoidType() &&
            !RecoveredPointeeTy->isFunctionType() &&
            !RecoveredPointeeTy->isIncompleteType() &&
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

} // namespace notdec::llvm2c
