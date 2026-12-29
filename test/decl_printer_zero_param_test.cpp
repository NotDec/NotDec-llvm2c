// 回归测试（S18-C1-6a）：DeclPrinter::VisitFunctionDecl 对纯 C 零参数
// 有原型函数应输出 `(void)`，与 TypePrinter::printFunctionProtoAfter 的
// `UseVoidForZeroParams` 规则保持一致：
//   - 非可变参、FunctionProtoType、0 参的声明与定义 -> `(void)`；
//   - 可变参零固定参数（IR `declare i64 @f(...)` 的合成类型）-> `()`；
//   - FunctionNoProtoType（真正无原型声明）-> `()`；
//   - 非 C（关闭 UseVoidForZeroParams、adjustForCPlusPlus、真实 C++ 模式）
//     -> 保持 `()`；
//   - K&R 无原型定义（`hasWrittenPrototype=false`）-> 保持 `()`。

#include "notdec-llvm2c/ASTManager.h"
#include "notdec-llvm2c/ASTPrinter/DeclPrinter.h"
#include "notdec-llvm2c/Utils.h"

#include <cstdlib>
#include <memory>
#include <optional>
#include <string>

#include <clang/AST/ASTContext.h>
#include <clang/AST/Decl.h>
#include <clang/AST/Stmt.h>
#include <clang/AST/Type.h>
#include <clang/Basic/SourceLocation.h>
#include <llvm/ADT/ArrayRef.h>
#include <llvm/ADT/SmallVector.h>
#include <llvm/Support/raw_ostream.h>

namespace {

namespace llvm2c = notdec::llvm2c;

int Failures = 0;
int Passed = 0;

void check(const char *What, bool Cond, const std::string &Output = "") {
  if (!Cond) {
    llvm::errs() << "FAIL: " << What << "\n";
    if (!Output.empty())
      llvm::errs() << "----- output -----\n" << Output << "\n------------------\n";
    ++Failures;
  } else {
    ++Passed;
  }
}

bool contains(const std::string &Haystack, llvm::StringRef Needle) {
  return Haystack.find(Needle.str()) != std::string::npos;
}

struct Fixture {
  std::error_code EC;
  llvm::raw_fd_ostream Dummy{"/dev/null", EC};
  std::shared_ptr<clang::ASTUnit> AST{
      llvm2c::buildAST("decl-printer-zero-param-test.c",
                       "x86_64-unknown-linux-gnu")
          .release()};
  std::shared_ptr<llvm2c::ASTManager> AM{
      std::make_shared<llvm2c::ASTManager>(Dummy, AST)};

  clang::ASTContext &Ctx() { return AM->getASTContext(); }
  clang::SourceLocation Loc() { return clang::SourceLocation(); }
  clang::IdentifierInfo *II(const char *Name) {
    return &Ctx().Idents.get(Name);
  }

  clang::FunctionDecl *makeFunction(
      clang::DeclContext *DC, const char *Name, clang::QualType RetTy,
      llvm::ArrayRef<clang::QualType> ParamTys,
      llvm::ArrayRef<const char *> ParamNames, clang::StorageClass SC,
      bool Variadic = false, bool NoProto = false, bool HasBody = false,
      std::optional<bool> WrittenPrototype = std::nullopt) {
    clang::QualType FTy;
    if (NoProto) {
      FTy = Ctx().getFunctionNoProtoType(RetTy,
                                         clang::FunctionType::ExtInfo());
    } else {
      clang::FunctionProtoType::ExtProtoInfo EPI;
      EPI.Variadic = Variadic;
      FTy = Ctx().getFunctionType(RetTy, ParamTys, EPI);
    }
    bool UseWrittenPrototype = WrittenPrototype.value_or(!NoProto);
    auto *FD = clang::FunctionDecl::Create(
        Ctx(), DC, Loc(), Loc(), clang::DeclarationName(II(Name)), FTy,
        /*TInfo=*/nullptr, SC, /*UsesFPIntrin=*/false,
        /*isInlineSpecified=*/false,
        /*hasWrittenPrototype=*/UseWrittenPrototype);
    llvm::SmallVector<clang::ParmVarDecl *, 4> Params;
    for (unsigned I = 0; I < ParamTys.size(); ++I) {
      Params.push_back(clang::ParmVarDecl::Create(
          Ctx(), FD, Loc(), Loc(), II(ParamNames[I]), ParamTys[I],
          /*TInfo=*/nullptr, clang::SC_None, nullptr));
    }
    FD->setParams(Params);
    if (HasBody) {
      FD->setBody(clang::CompoundStmt::Create(
          Ctx(), llvm::ArrayRef<clang::Stmt *>(),
          clang::FPOptionsOverride(), Loc(), Loc()));
    }
    DC->addDecl(FD);
    return FD;
  }

  std::string printWithPolicy(clang::FunctionDecl *FD,
                              const clang::PrintingPolicy &Policy) {
    std::string Str;
    llvm::raw_string_ostream OS(Str);
    llvm2c::DeclPrinter DP(OS, Policy, Ctx(), 0, llvm2c::MyPrintingPolicy(),
                           nullptr);
    DP.VisitFunctionDecl(FD);
    OS.flush();
    return Str;
  }

  std::string print(clang::FunctionDecl *FD, bool VoidForZeroParams = true) {
    clang::PrintingPolicy Policy = Ctx().getPrintingPolicy();
    Policy.UseVoidForZeroParams = VoidForZeroParams;
    return printWithPolicy(FD, Policy);
  }
};

struct ScopedEnvVar {
  std::string Name;
  bool HadValue;
  std::string OldValue;

  ScopedEnvVar(const char *Name, const char *Value) : Name(Name) {
    const char *Old = std::getenv(Name);
    HadValue = Old != nullptr;
    if (Old)
      OldValue = Old;
    setenv(Name, Value, 1);
  }

  ~ScopedEnvVar() {
    if (HadValue)
      setenv(Name.c_str(), OldValue.c_str(), 1);
    else
      unsetenv(Name.c_str());
  }
};

void testPrototypeZeroParamExternDecl() {
  Fixture F;
  auto *Abort = F.makeFunction(F.AM->getFunctionDeclarations(), "abort",
                               F.Ctx().VoidTy, {}, {}, clang::SC_Extern);
  std::string Out = F.print(Abort);
  check("extern void abort(void)", contains(Out, "extern void abort(void)"),
        Out);
  check("abort declaration is not unprototyped",
        !contains(Out, "abort()"), Out);

  auto *ErrnoLoc = F.makeFunction(
      F.AM->getFunctionDeclarations(), "__errno_location",
      F.Ctx().getPointerType(F.Ctx().IntTy), {}, {}, clang::SC_Extern);
  Out = F.print(ErrnoLoc);
  check("extern int *__errno_location(void)",
        contains(Out, "extern int *__errno_location(void)"), Out);
  check("__errno_location is not unprototyped",
        !contains(Out, "__errno_location()"), Out);
}

void testPrototypeZeroParamDefinition() {
  Fixture F;
  auto *Foo = F.makeFunction(F.AM->getFunctionDefinitions(), "foo",
                             F.Ctx().VoidTy, {}, {}, clang::SC_Static,
                             /*Variadic=*/false, /*NoProto=*/false,
                             /*HasBody=*/true);
  std::string Out = F.print(Foo);
  check("static void foo(void) definition",
        contains(Out, "static void foo(void)"), Out);
  check("static foo definition is not unprototyped",
        !contains(Out, "foo()"), Out);

  auto *Main = F.makeFunction(F.AM->getFunctionDefinitions(), "main",
                              F.Ctx().IntTy, {}, {}, clang::SC_None,
                              /*Variadic=*/false, /*NoProto=*/false,
                              /*HasBody=*/true);
  Out = F.print(Main);
  check("int main(void) definition", contains(Out, "int main(void)"), Out);
  check("main definition is not unprototyped",
        !contains(Out, "main()"), Out);
}

void testVariadicZeroFixedParamsStaysEmptyParens() {
  Fixture F;
  auto *VarFn = F.makeFunction(F.AM->getFunctionDeclarations(), "varfn",
                               F.Ctx().LongLongTy, {}, {}, clang::SC_Extern,
                               /*Variadic=*/true);
  auto *FPT = VarFn->getType()->getAs<clang::FunctionProtoType>();
  check("varfn is FunctionProtoType", FPT != nullptr);
  check("varfn is variadic", FPT != nullptr && FPT->isVariadic());
  check("varfn has zero fixed params",
        FPT != nullptr && FPT->getNumParams() == 0);
  std::string Out = F.print(VarFn);
  check("variadic zero fixed params prints ()",
        contains(Out, "extern long long varfn()"), Out);
  check("variadic zero fixed params never prints (void)",
        !contains(Out, "varfn(void)"), Out);

  auto *Printf = F.makeFunction(
      F.AM->getFunctionDeclarations(), "printf", F.Ctx().IntTy,
      {F.Ctx().IntTy}, {"arg0"}, clang::SC_Extern, /*Variadic=*/true);
  Out = F.print(Printf);
  check("variadic with fixed param keeps named param and ...",
        contains(Out, "extern int printf(int arg0, ...)"), Out);
}

void testNoProtoStaysEmptyParens() {
  Fixture F;
  auto *NoProto = F.makeFunction(
      F.AM->getFunctionDeclarations(), "noproto", F.Ctx().VoidTy, {}, {},
      clang::SC_Extern, /*Variadic=*/false, /*NoProto=*/true);
  auto *NoProtoTy = NoProto->getType()->getAs<clang::FunctionNoProtoType>();
  check("noproto is FunctionNoProtoType", NoProtoTy != nullptr);
  check("noproto has no written prototype", !NoProto->hasWrittenPrototype());
  std::string Out = F.print(NoProto);
  check("FunctionNoProtoType prints ()", contains(Out, "extern void noproto()"),
        Out);
  check("FunctionNoProtoType never prints (void)",
        !contains(Out, "noproto(void)"), Out);
}

void testParamAndCxxPolicyUnchanged() {
  Fixture F;
  auto *OneParam = F.makeFunction(
      F.AM->getFunctionDeclarations(), "one_param", F.Ctx().IntTy,
      {F.Ctx().IntTy}, {"value"}, clang::SC_Extern);
  std::string Out = F.print(OneParam);
  check("one-parameter prototype unchanged",
        contains(Out, "extern int one_param(int value)"), Out);
  check("one-parameter prototype does not print void",
        !contains(Out, "one_param(void)"), Out);

  auto *ZeroProto = F.makeFunction(F.AM->getFunctionDeclarations(),
                                   "cpp_zero", F.Ctx().VoidTy, {}, {},
                                   clang::SC_Extern);
  Out = F.print(ZeroProto, /*VoidForZeroParams=*/false);
  check("C++ policy keeps () for zero-param prototype",
        contains(Out, "extern void cpp_zero()"), Out);
  check("C++ policy does not emit (void)",
        !contains(Out, "cpp_zero(void)"), Out);
}

void testAdjustForCPlusPlusPolicy() {
  Fixture F;
  clang::PrintingPolicy CppPolicy = F.Ctx().getPrintingPolicy();
  CppPolicy.adjustForCPlusPlus();
  check("adjustForCPlusPlus disables UseVoidForZeroParams",
        !CppPolicy.UseVoidForZeroParams);
  auto *ZeroProto = F.makeFunction(
      F.AM->getFunctionDeclarations(), "cpp_adjusted", F.Ctx().VoidTy, {}, {},
      clang::SC_Extern);
  std::string Out = F.printWithPolicy(ZeroProto, CppPolicy);
  check("adjustForCPlusPlus keeps () for zero-param function",
        contains(Out, "extern void cpp_adjusted()"), Out);
  check("adjustForCPlusPlus never emits (void)",
        !contains(Out, "cpp_adjusted(void)"), Out);
}

void testCxxModeZeroParamFunction() {
  ScopedEnvVar EnableCxx("NOTDEC_LLVM2C_DUAL_PTR_TEMPLATE", "1");
  Fixture F;
  check("C++ mode AST uses C++ LangOptions",
        F.Ctx().getLangOpts().CPlusPlus);
  clang::PrintingPolicy CxxPolicy = F.Ctx().getPrintingPolicy();
  check("C++ mode policy disables UseVoidForZeroParams",
        !CxxPolicy.UseVoidForZeroParams);
  auto *CppZero = F.makeFunction(
      F.AM->getFunctionDeclarations(), "cpp_mode_zero", F.Ctx().VoidTy, {},
      {}, clang::SC_Extern);
  std::string Out = F.printWithPolicy(CppZero, CxxPolicy);
  check("C++ mode zero-param function prints ()",
        contains(Out, "extern void cpp_mode_zero()"), Out);
  check("C++ mode zero-param function never prints (void)",
        !contains(Out, "cpp_mode_zero(void)"), Out);
}

void testKAndRNoPrototypeDefinitions() {
  Fixture F;
  auto *KrZero = F.makeFunction(
      F.AM->getFunctionDefinitions(), "kr_zero", F.Ctx().VoidTy, {}, {},
      clang::SC_None, /*Variadic=*/false, /*NoProto=*/true,
      /*HasBody=*/true, /*WrittenPrototype=*/false);
  check("kr_zero is FunctionNoProtoType",
        KrZero->getType()->getAs<clang::FunctionNoProtoType>() != nullptr);
  check("kr_zero has no written prototype", !KrZero->hasWrittenPrototype());
  std::string Out = F.print(KrZero);
  check("K&R zero-param definition prints ()",
        contains(Out, "void kr_zero()"), Out);
  check("K&R zero-param definition never prints (void)",
        !contains(Out, "kr_zero(void)"), Out);

  auto *KrOne = F.makeFunction(
      F.AM->getFunctionDefinitions(), "kr_one", F.Ctx().IntTy,
      {F.Ctx().IntTy}, {"value"}, clang::SC_None,
      /*Variadic=*/false, /*NoProto=*/false, /*HasBody=*/true,
      /*WrittenPrototype=*/false);
  check("kr_one has no written prototype", !KrOne->hasWrittenPrototype());
  Out = F.print(KrOne);
  check("K&R one-param definition prints identifier list",
        contains(Out, "int kr_one(value)"), Out);
  check("K&R one-param definition never prints (void)",
        !contains(Out, "kr_one(void)"), Out);
}

} // namespace

int main() {
  testPrototypeZeroParamExternDecl();
  testPrototypeZeroParamDefinition();
  testVariadicZeroFixedParamsStaysEmptyParens();
  testNoProtoStaysEmptyParens();
  testParamAndCxxPolicyUnchanged();
  testAdjustForCPlusPlusPolicy();
  testCxxModeZeroParamFunction();
  testKAndRNoPrototypeDefinitions();
  llvm::errs() << "decl-printer-zero-param-test: " << Passed
               << " checks passed, " << Failures << " failed\n";
  return Failures == 0 ? 0 : 1;
}
