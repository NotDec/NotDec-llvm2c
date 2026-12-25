// 回归测试：非标准位宽整型常量（i24/i56/i128）或数组恢复类型不得生成
// 非法的 C-style 数组强转 `(char[N])`。
//
// 恢复类型经 lowerIntegerFallback 后，非标准位宽整数会退化成 char[N]。
// 常量访问路径若把 i56/i24 常量直接按数组类型强转，会生成 `(char[7])`
// 这类非法 C（`used type 'char[N]' where arithmetic or pointer type is
// required`）。指针宽度的常量落在数组恢复类型上时应衰变为指针。底层
// createCStyleCastExpr 与 getNull 也必须把数组/函数目标类型衰变掉。

#include "notdec-llvm2c/StructuralAnalysis.h"
#include "notdec-llvm2c/TypeManager.h"
#include "notdec-llvm2c/Utils.h"

#include <cassert>
#include <cstdio>
#include <cstdlib>
#include <fstream>
#include <memory>
#include <string>

#include <clang/AST/ASTContext.h>
#include <clang/AST/Expr.h>
#include <clang/AST/PrettyPrinter.h>
#include <clang/AST/Type.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/LLVMContext.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/PassManager.h>
#include <llvm/Support/raw_ostream.h>

#include <unistd.h>

namespace {

using notdec::ast::HType;
namespace llvm2c = notdec::llvm2c;

void expect(const char *What, bool Cond) {
  if (!Cond) {
    llvm::errs() << "FAIL: " << What << "\n";
  }
  assert(Cond && What);
}

struct TestExprBuilder : llvm2c::ExprBuilder {
  using llvm2c::ExprBuilder::ExprBuilder;
  using llvm2c::ExprBuilder::getNull;
  using llvm2c::ExprBuilder::visitConstant;
};

struct Fixture {
  std::error_code EC;
  llvm::raw_fd_ostream OS{"/dev/null", EC};
  std::shared_ptr<clang::ASTUnit> AST{
      llvm2c::buildAST("cast-array-type-test.c", "x86_64-unknown-linux-gnu")
          .release()};
  std::shared_ptr<llvm2c::ASTManager> AM{
      std::make_shared<llvm2c::ASTManager>(OS, AST)};
  std::shared_ptr<llvm2c::HTypeResult> Result{
      std::make_shared<llvm2c::HTypeResult>()};
  std::shared_ptr<notdec::ast::HTypeContext> HTCtx{
      std::make_shared<notdec::ast::HTypeContext>()};

  llvm::LLVMContext LLVMCtx;
  llvm::Module Module{"cast-array-type-test", LLVMCtx};
  llvm::ModuleAnalysisManager MAM;
  llvm2c::CodegenDiagnostics Diags;
  std::shared_ptr<llvm2c::ClangTypeResult> CTR;
  std::unique_ptr<llvm2c::SAContext> SCtx;
  std::unique_ptr<TestExprBuilder> EB;
  llvm::Function *Func = nullptr;

  Fixture() {
    Module.setDataLayout("e-p:64:64");
    Result->HTCtx = HTCtx;

    auto *I64 = llvm::Type::getInt64Ty(LLVMCtx);
    auto *FTy = llvm::FunctionType::get(I64, {I64}, /*isVarArg=*/false);
    Func = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                  "dummy", Module);
    (void)llvm::BasicBlock::Create(LLVMCtx, "entry", Func);

    CTR = std::make_shared<llvm2c::ClangTypeResult>(Result, AM);
    CTR->defineDecls();

    llvm2c::Options Opts;
    SCtx = std::make_unique<llvm2c::SAContext>(Module, MAM, AM, Opts, CTR,
                                               Diags);
    EB = std::make_unique<TestExprBuilder>(*SCtx, clangCtx(),
                                           SCtx->getTypeBuilder());
  }

  clang::ASTContext &clangCtx() { return AM->getASTContext(); }
  llvm2c::TypeBuilder &TB() { return SCtx->getTypeBuilder(); }

  clang::QualType arrayType(unsigned N) {
    auto &Ctx = clangCtx();
    return Ctx.getConstantArrayType(Ctx.CharTy, llvm::APInt(32, N), nullptr,
                                    clang::ArraySizeModifier::Normal, 0);
  }

  // visitConstant 的 CT 查询需要真实的常量使用点（User/OpInd）。
  llvm::Instruction *useAsOperand(llvm::Constant *C) {
    auto *Entry = &Func->getEntryBlock();
    return llvm::BinaryOperator::Create(llvm::Instruction::Add, C, C, "use",
                                        Entry);
  }

  std::string print(clang::Expr *E) {
    std::string Str;
    llvm::raw_string_ostream OS(Str);
    clang::PrintingPolicy Policy(clangCtx().getLangOpts());
    E->printPretty(OS, nullptr, Policy);
    OS.flush();
    return Str;
  }

  bool hasArrayCast(const clang::Expr *E) {
    if (auto *Cast = llvm::dyn_cast<clang::CStyleCastExpr>(E)) {
      if (Cast->getType()->isArrayType()) {
        return true;
      }
      if (!Cast->getTypeAsWritten().isNull() &&
          Cast->getTypeAsWritten()->isArrayType()) {
        return true;
      }
    }
    for (const clang::Stmt *Child : E->children()) {
      if (auto *CE = llvm::dyn_cast_or_null<clang::Expr>(Child)) {
        if (hasArrayCast(CE)) {
          return true;
        }
      }
    }
    return false;
  }

  bool isIntegerTy(clang::QualType QT) {
    return !QT.isNull() && QT->isIntegralOrEnumerationType();
  }
};

int Passed = 0;
void check(const char *What, bool Cond) {
  expect(What, Cond);
  ++Passed;
}

void checkNoArrayCast(Fixture &F, const char *What, clang::Expr *E,
                      const std::string &ForbiddenCast) {
  expect(What, E != nullptr);
  std::string Text = F.print(E);
  if (F.hasArrayCast(E) || Text.find(ForbiddenCast) != std::string::npos) {
    llvm::errs() << What << ": unexpected expression: " << Text << "\n";
  }
  check(What, !F.hasArrayCast(E));
  check(What, Text.find(ForbiddenCast) == std::string::npos);
}

void checkClangSyntax(const std::string &Code, const char *Label) {
  static int Counter = 0;
  std::string Path = "/tmp/notdec-cast-array-type-" +
                     std::to_string(::getpid()) + "-" +
                     std::to_string(Counter++) + ".c";
  {
    std::ofstream Out(Path);
    Out << Code;
  }
  std::string Cmd =
      std::string("/sn640/NotDec/llvm-22.1.0.obj/bin/clang") +
      " -fsyntax-only -x c " + Path;
  int Rc = std::system(Cmd.c_str());
  if (Rc != 0) {
    llvm::errs() << "FAIL: " << Label << ": clang -fsyntax-only failed\n"
                 << Code << "\n";
  }
  std::remove(Path.c_str());
  check(Label, Rc == 0);
}

} // namespace

int main() {
  Fixture F;

  // i56 常量（char[7] 恢复类型）：退化为 _BitInt(56) 整型字面量。
  {
    auto *I56Ty = llvm::Type::getIntNTy(F.LLVMCtx, 56);
    auto *CI = llvm::ConstantInt::get(I56Ty, 4503599627370496ULL);
    auto *User = F.useAsOperand(CI);
    clang::Expr *E = F.EB->visitConstant(*CI, User, 0, F.arrayType(7));
    checkNoArrayCast(F, "i56/char[7] has no illegal array cast", E,
                     "(char[7])");
    check("i56/char[7] is integer expr", F.isIntegerTy(E->getType()));
    check("i56/char[7] is not ArrayType", !E->getType()->isArrayType());
    check("i56/char[7] is not pointer", !E->getType()->isPointerType());
  }

  // i24 常量（char[3] 恢复类型）：退化为 _BitInt(24) 整型字面量。
  {
    auto *I24Ty = llvm::Type::getIntNTy(F.LLVMCtx, 24);
    auto *CI = llvm::ConstantInt::get(I24Ty, 16777215ULL);
    auto *User = F.useAsOperand(CI);
    clang::Expr *E = F.EB->visitConstant(*CI, User, 0, F.arrayType(3));
    checkNoArrayCast(F, "i24/char[3] has no illegal array cast", E,
                     "(char[3])");
    check("i24/char[3] is integer expr", F.isIntegerTy(E->getType()));
    check("i24/char[3] is not ArrayType", !E->getType()->isArrayType());
    check("i24/char[3] is not pointer", !E->getType()->isPointerType());
  }

  // 指针宽度常量（64-bit）落在数组恢复类型上：衰变为 char *。
  {
    auto *I64Ty = llvm::Type::getInt64Ty(F.LLVMCtx);

    auto *ZeroCI = llvm::ConstantInt::get(I64Ty, 0);
    auto *ZeroUser = F.useAsOperand(ZeroCI);
    clang::Expr *ZeroE =
        F.EB->visitConstant(*ZeroCI, ZeroUser, 0, F.arrayType(16));
    checkNoArrayCast(F, "i64 zero/char[16] decays to pointer", ZeroE,
                     "(char[16])");
    check("i64 zero/char[16] is pointer",
          ZeroE != nullptr && ZeroE->getType()->isPointerType());
    check("i64 zero/char[16] is not ArrayType",
          ZeroE != nullptr && !ZeroE->getType()->isArrayType());

    // 非零常量走 createCStyleCastExpr 回退路径；清空 CT 避免依赖内存
    // 全局符号表，直接验证数组目标在底层衰变到 char *。
    auto SavedCT = F.TB().CT;
    F.TB().CT = nullptr;
    auto *NonZeroCI = llvm::ConstantInt::get(I64Ty, 0x1234);
    auto *NonZeroUser = F.useAsOperand(NonZeroCI);
    clang::Expr *NonZeroE =
        F.EB->visitConstant(*NonZeroCI, NonZeroUser, 0, F.arrayType(16));
    F.TB().CT = SavedCT;
    checkNoArrayCast(F, "i64 nonzero/char[16] decays to pointer", NonZeroE,
                     "(char[16])");
    check("i64 nonzero/char[16] is pointer",
          NonZeroE != nullptr && NonZeroE->getType()->isPointerType());
    check("i64 nonzero/char[16] is not ArrayType",
          NonZeroE != nullptr && !NonZeroE->getType()->isArrayType());
  }

  // createCStyleCastExpr 传入数组目标类型时自动衰变为指针。
  {
    auto &Ctx = F.clangCtx();
    clang::Expr *Zero = clang::IntegerLiteral::Create(
        Ctx, llvm::APInt(32, 0), Ctx.IntTy, clang::SourceLocation());
    clang::Expr *Cast = llvm2c::createCStyleCastExpr(
        Ctx, F.arrayType(16), clang::VK_PRValue, clang::CK_BitCast, Zero);
    checkNoArrayCast(F, "createCStyleCastExpr decays array type", Cast,
                     "(char[16])");
    check("createCStyleCastExpr target is pointer",
          Cast != nullptr && Cast->getType()->isPointerType());
  }

  // getNull 传入数组目标类型时自动衰变为指针。
  {
    clang::Expr *Null = F.EB->getNull(F.arrayType(16));
    checkNoArrayCast(F, "getNull decays array type", Null, "(char[16])");
    check("getNull target is pointer",
          Null != nullptr && Null->getType()->isPointerType());
  }

  // 整型字面量向标准整型目标的无损转换直接重建目标类型字面量。
  {
    auto &Ctx = F.clangCtx();
    auto *Lit72L = clang::IntegerLiteral::Create(
        Ctx, llvm::APInt(64, 72), Ctx.LongTy, clang::SourceLocation());
    clang::Expr *UL72 = F.TB().checkCast(Lit72L, Ctx.UnsignedLongTy);
    check("72L -> unsigned long rebuilds literal",
          llvm::isa<clang::IntegerLiteral>(UL72));
    check("72L -> unsigned long has target type",
          UL72->getType().getCanonicalType() == Ctx.UnsignedLongTy);
    check("72L -> unsigned long prints 72UL", F.print(UL72) == "72UL");

    auto *Lit1L = clang::IntegerLiteral::Create(
        Ctx, llvm::APInt(64, 1), Ctx.LongTy, clang::SourceLocation());
    clang::Expr *UL1 = F.TB().checkCast(Lit1L, Ctx.UnsignedLongTy);
    check("1L -> unsigned long rebuilds literal",
          llvm::isa<clang::IntegerLiteral>(UL1));
    check("1L -> unsigned long prints 1UL", F.print(UL1) == "1UL");

    clang::Expr *UI72 = F.TB().checkCast(Lit72L, Ctx.UnsignedIntTy);
    check("72L -> unsigned int rebuilds literal",
          llvm::isa<clang::IntegerLiteral>(UI72));
    check("72L -> unsigned int has target type",
          UI72->getType().getCanonicalType() == Ctx.UnsignedIntTy);
    check("72L -> unsigned int prints 72U", F.print(UI72) == "72U");

    auto *Neg1L = clang::IntegerLiteral::Create(
        Ctx, llvm::APInt(64, static_cast<uint64_t>(-1)), Ctx.LongTy,
        clang::SourceLocation());
    clang::Expr *NegInt = F.TB().checkCast(Neg1L, Ctx.IntTy);
    check("negative fitting literal rebuilds to int",
          llvm::isa<clang::IntegerLiteral>(NegInt));
    check("negative fitting literal has int type",
          NegInt->getType().getCanonicalType() == Ctx.IntTy);
    check("negative fitting literal prints -1", F.print(NegInt) == "-1");

    clang::Expr *NegToUnsigned =
        F.TB().checkCast(Neg1L, Ctx.UnsignedLongTy);
    check("negative -> unsigned long keeps cast",
          llvm::isa<clang::CStyleCastExpr>(NegToUnsigned));

    auto *MaxUL = clang::IntegerLiteral::Create(
        Ctx, llvm::APInt::getMaxValue(64), Ctx.UnsignedLongTy,
        clang::SourceLocation());
    clang::Expr *OverflowLong = F.TB().checkCast(MaxUL, Ctx.LongTy);
    check("ULONG_MAX -> long keeps cast",
          llvm::isa<clang::CStyleCastExpr>(OverflowLong));

    auto *BigUL = clang::IntegerLiteral::Create(
        Ctx, llvm::APInt(64, 0x100000000ULL), Ctx.UnsignedLongTy,
        clang::SourceLocation());
    clang::Expr *TruncUInt = F.TB().checkCast(BigUL, Ctx.UnsignedIntTy);
    check("out-of-range -> unsigned int keeps cast",
          llvm::isa<clang::CStyleCastExpr>(TruncUInt));

    auto *MinInt = clang::IntegerLiteral::Create(
        Ctx, llvm::APInt(64, static_cast<uint64_t>(-2147483648LL)),
        Ctx.LongTy, clang::SourceLocation());
    clang::Expr *MinIntCast = F.TB().checkCast(MinInt, Ctx.IntTy);
    check("signed min literal keeps cast to preserve type",
          llvm::isa<clang::CStyleCastExpr>(MinIntCast));

    auto *OneInt = clang::IntegerLiteral::Create(
        Ctx, llvm::APInt(32, 1), Ctx.IntTy, clang::SourceLocation());
    clang::Expr *UShortCast = F.TB().checkCast(OneInt, Ctx.UnsignedShortTy);
    check("1 -> unsigned short keeps cast (no Ui16 literal)",
          llvm::isa<clang::CStyleCastExpr>(UShortCast));
    check("unsigned short cast prints standard C",
          F.print(UShortCast) == "(unsigned short)1");
    clang::Expr *BoolCast = F.TB().checkCast(OneInt, Ctx.BoolTy);
    check("1 -> _Bool keeps cast", llvm::isa<clang::CStyleCastExpr>(BoolCast));

    std::string Code =
        "void literal_casts(void) {\n"
        "  unsigned long a = " + F.print(UL72) + ";\n"
        "  unsigned long b = " + F.print(UL1) + ";\n"
        "  unsigned int c = " + F.print(UI72) + ";\n"
        "  int d = " + F.print(NegInt) + ";\n"
        "  unsigned short e = " + F.print(UShortCast) + ";\n"
        "}\n";
    checkClangSyntax(Code, "rebuilt/kept literal casts are valid C");
  }

  // C 限定符兼容矩阵：顶层值比较忽略 cv，指针 pointee 只允许安全方向
  // （T * -> const T *），更深层指针要求 const 完全一致。
  {
    auto &Ctx = F.clangCtx();
    clang::QualType Char = Ctx.CharTy;
    clang::QualType ConstChar = Char.withConst();
    clang::QualType VolatileChar = Char.withVolatile();
    clang::QualType ConstVolatileChar = Char.withConst().withVolatile();
    clang::QualType CharPtr = Ctx.getPointerType(Char);
    clang::QualType ConstCharPtr = Ctx.getPointerType(ConstChar);
    clang::QualType VolatileCharPtr = Ctx.getPointerType(VolatileChar);
    clang::QualType ConstVolatileCharPtr =
        Ctx.getPointerType(ConstVolatileChar);
    clang::QualType CharPtrPtr = Ctx.getPointerType(CharPtr);
    clang::QualType ConstCharPtrPtr = Ctx.getPointerType(ConstCharPtr);
    clang::QualType VolatileCharPtrPtr = Ctx.getPointerType(VolatileCharPtr);
    clang::QualType CharPtrConstPtr =
        Ctx.getPointerType(CharPtr.withConst());
    clang::QualType CharPtrVolatilePtr =
        Ctx.getPointerType(CharPtr.withVolatile());
    clang::QualType ConstCharPtrConstPtr =
        Ctx.getPointerType(ConstCharPtr.withConst());
    clang::QualType VoidPtr = Ctx.getPointerType(Ctx.VoidTy);
    clang::QualType ConstVoidPtr = Ctx.getPointerType(Ctx.VoidTy.withConst());
    auto MakeArray = [&](clang::QualType Elem) {
      return Ctx.getConstantArrayType(Elem, llvm::APInt(32, 5), nullptr,
                                      clang::ArraySizeModifier::Normal, 0);
    };
    clang::QualType CharArray = MakeArray(Char);
    clang::QualType ConstCharArray = MakeArray(ConstChar);
    auto CheckCompat = [&](const char *What, clang::QualType From,
                           clang::QualType To, bool Expected) {
      bool Actual =
          llvm2c::ClangTypeResult::isTypeCompatible(Ctx, From, To, true);
      if (Actual != Expected) {
        llvm::errs() << What << ": expected " << (Expected ? "true" : "false")
                     << ", got " << (Actual ? "true" : "false") << "\n";
      }
      check(What, Actual == Expected);
    };

    CheckCompat("char * -> const char *", CharPtr, ConstCharPtr, true);
    CheckCompat("const char * -> char *", ConstCharPtr, CharPtr, false);
    CheckCompat("char ** -> const char **", CharPtrPtr, ConstCharPtrPtr,
                false);
    CheckCompat("char ** -> char *const *", CharPtrPtr, CharPtrConstPtr, true);
    CheckCompat("char ** -> const char *const *", CharPtrPtr,
                ConstCharPtrConstPtr, false);
    CheckCompat("const char ** -> const char **", ConstCharPtrPtr,
                ConstCharPtrPtr, true);
    CheckCompat("const char[N] -> const char *", ConstCharArray, ConstCharPtr,
                true);
    CheckCompat("const char[N] -> char *", ConstCharArray, CharPtr, false);
    CheckCompat("char[N] -> const char *", CharArray, ConstCharPtr, true);
    CheckCompat("char * vs void *", CharPtr, VoidPtr, false);
    CheckCompat("void * vs char *", VoidPtr, CharPtr, false);
    CheckCompat("void * -> const void *", VoidPtr, ConstVoidPtr, true);
    CheckCompat("const void * -> void *", ConstVoidPtr, VoidPtr, false);
    CheckCompat("const void * -> const void *", ConstVoidPtr, ConstVoidPtr,
                true);

    CheckCompat("volatile char * -> char *", VolatileCharPtr, CharPtr,
                false);
    CheckCompat("char * -> volatile char *", CharPtr, VolatileCharPtr, true);
    CheckCompat("volatile char * -> volatile char *", VolatileCharPtr,
                VolatileCharPtr, true);
    CheckCompat("const volatile char * -> const char *",
                ConstVolatileCharPtr, ConstCharPtr, false);
    CheckCompat("const volatile char * -> volatile char *",
                ConstVolatileCharPtr, VolatileCharPtr, false);
    CheckCompat("const char * -> const volatile char *", ConstCharPtr,
                ConstVolatileCharPtr, true);
    CheckCompat("char * -> const volatile char *", CharPtr,
                ConstVolatileCharPtr, true);
    CheckCompat("volatile char ** -> char **", VolatileCharPtrPtr,
                CharPtrPtr, false);
    CheckCompat("char ** -> volatile char **", CharPtrPtr,
                VolatileCharPtrPtr, false);
    CheckCompat("volatile char ** -> volatile char **", VolatileCharPtrPtr,
                VolatileCharPtrPtr, true);
    CheckCompat("char ** -> char *volatile *", CharPtrPtr,
                CharPtrVolatilePtr, true);
    CheckCompat("char ** -> volatile char *const *", CharPtrPtr,
                Ctx.getPointerType(
                    Ctx.getPointerType(VolatileChar).withConst()),
                false);
  }

  llvm::errs() << "cast-array-type-test: " << Passed << " checks passed\n";
  return 0;
}
