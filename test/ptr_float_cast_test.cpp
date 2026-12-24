// 回归测试：StmtPrinter::VisitCStyleCastExpr 不得直接打印非法的
// 「指针/数组/函数 -> 浮点」或「浮点 -> 指针」强转。
//
// coreutils/wc 的 out.c 中出现 `(double)ptr`，Clang 报
// `error: pointer cannot be cast to type 'double'`。修复后双向转换都应
// 通过 Context->getIntPtrType()（x86_64 上为 long）中转，例如
// `(double)(long)p`、`(void *)(long)d`；普通合法强转不得多插中间强转。
// 测试打印出的所有表达式还会拼入完整 C 函数，用仓库本地 LLVM 22
// clang -fsyntax-only 验证零语法错误。

#include "notdec-llvm2c/Interface.h"
#include "notdec-llvm2c/ASTPrinter/StmtPrinter.h"
#include "notdec-llvm2c/Utils.h"

#include <cassert>
#include <cstdio>
#include <cstdlib>
#include <fstream>
#include <iterator>
#include <memory>
#include <optional>
#include <string>
#include <vector>

#include <clang/AST/ASTContext.h>
#include <clang/AST/Decl.h>
#include <clang/AST/Expr.h>
#include <clang/AST/RecursiveASTVisitor.h>
#include <clang/AST/Stmt.h>
#include <clang/AST/Type.h>
#include <clang/Frontend/ASTUnit.h>
#include <clang/Frontend/PCHContainerOperations.h>
#include <clang/Tooling/Tooling.h>
#include <llvm/Analysis/CGSCCPassManager.h>
#include <llvm/Analysis/LoopAnalysisManager.h>
#include <llvm/AsmParser/Parser.h>
#include <llvm/ADT/StringMap.h>
#include <llvm/IR/LLVMContext.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/PassManager.h>
#include <llvm/IR/Verifier.h>
#include <llvm/Passes/PassBuilder.h>
#include <llvm/Support/FileSystem.h>
#include <llvm/Support/MemoryBuffer.h>
#include <llvm/Support/Program.h>
#include <llvm/Support/SourceMgr.h>
#include <llvm/Support/raw_ostream.h>
#include <llvm/TargetParser/Triple.h>

namespace {

namespace llvm2c = notdec::llvm2c;

int Passed = 0;

void expect(const char *What, bool Cond) {
  if (!Cond) {
    llvm::errs() << "FAIL: " << What << "\n";
  }
  assert(Cond && What);
}

void check(const char *What, bool Cond) {
  expect(What, Cond);
  ++Passed;
}

bool contains(const std::string &Haystack, llvm::StringRef Needle) {
  return Haystack.find(Needle.str()) != std::string::npos;
}

void checkContains(const char *What, const std::string &Text,
                   llvm::StringRef Needle) {
  if (!contains(Text, Needle)) {
    llvm::errs() << "FAIL: " << What << "\n  expected: " << Needle
                 << "\n  actual:   " << Text << "\n";
  }
  check(What, contains(Text, Needle));
}

void checkNotContains(const char *What, const std::string &Text,
                      llvm::StringRef Needle) {
  if (contains(Text, Needle)) {
    llvm::errs() << "FAIL: " << What << "\n  forbidden: " << Needle
                 << "\n  actual:    " << Text << "\n";
  }
  check(What, !contains(Text, Needle));
}

constexpr const char *SourcePrefix = R"(
struct S { int x; };
struct S *call_returning_ptr(void);
char arr16[16];
double use_decls(struct S *p, void *vp, char *cp, double d, float f,
                 long l, int *ip, int i) {
  return d + i;
}
)";

struct DeclCollector : clang::RecursiveASTVisitor<DeclCollector> {
  llvm::StringMap<clang::ValueDecl *> Vars;
  llvm::StringMap<clang::FunctionDecl *> Funcs;

  bool VisitVarDecl(clang::VarDecl *D) {
    if (!D->getName().empty())
      Vars[D->getName()] = D;
    return true;
  }

  bool VisitFunctionDecl(clang::FunctionDecl *D) {
    if (!D->getName().empty())
      Funcs[D->getName()] = D;
    return true;
  }
};

clang::DeclRefExpr *makeRef(clang::ASTContext &Ctx, clang::ValueDecl *D) {
  return clang::DeclRefExpr::Create(
      Ctx, clang::NestedNameSpecifierLoc(), clang::SourceLocation(), D,
      /*RefersToEnclosingVariableOrCapture=*/false, clang::SourceLocation(),
      D->getType().getNonReferenceType(), clang::VK_LValue);
}

clang::Expr *makeCast(clang::ASTContext &Ctx, clang::QualType To,
                      clang::Expr *From) {
  return llvm2c::createCStyleCastExpr(Ctx, To, clang::VK_PRValue,
                                      clang::CK_BitCast, From);
}

std::string printExpr(clang::Expr *E, const clang::ASTContext *Ctx,
                      const clang::PrintingPolicy &Policy) {
  std::string Str;
  llvm::raw_string_ostream OS(Str);
  llvm2c::StmtPrinter P(OS, nullptr, Policy, 0, "", Ctx);
  P.PrintExpr(E);
  OS.flush();
  return Str;
}

std::string printStmt(clang::Stmt *S, const clang::ASTContext *Ctx,
                      const clang::PrintingPolicy &Policy) {
  std::string Str;
  llvm::raw_string_ostream OS(Str);
  llvm2c::StmtPrinter P(OS, nullptr, Policy, 0, "", Ctx);
  P.PrintStmt(S);
  OS.flush();
  return Str;
}

bool runClangSyntaxOnly(const std::string &Code, std::string &Diags) {
  static const char *ClangPath =
      "/sn640/NotDec/llvm-22.1.0.obj/bin/clang";
  if (!llvm::sys::fs::exists(ClangPath)) {
    Diags = std::string("missing clang: ") + ClangPath;
    return false;
  }

  llvm::SmallString<128> CPath;
  if (auto EC = llvm::sys::fs::createTemporaryFile(
          "ptr-float-cast-test", ".c", CPath)) {
    Diags = "create temp C failed: " + EC.message();
    return false;
  }
  llvm::SmallString<128> LogPath;
  if (auto EC = llvm::sys::fs::createTemporaryFile(
          "ptr-float-cast-test", ".log", LogPath)) {
    llvm::sys::fs::remove(CPath);
    Diags = "create temp log failed: " + EC.message();
    return false;
  }

  {
    std::error_code EC;
    llvm::raw_fd_ostream Out(CPath, EC);
    if (EC) {
      llvm::sys::fs::remove(CPath);
      llvm::sys::fs::remove(LogPath);
      Diags = "open temp C failed: " + EC.message();
      return false;
    }
    Out << Code;
  }

  std::string CPathStr = CPath.str().str();
  std::string LogPathStr = LogPath.str().str();
  std::string Argv0 = ClangPath;
  std::string Argv1 = "-fsyntax-only";
  std::string Argv2 = CPathStr;
  std::vector<llvm::StringRef> Args{Argv0, Argv1, Argv2};
  std::optional<llvm::StringRef> LogRef(LogPathStr);
  std::optional<llvm::StringRef> Redirects[3] = {
      std::nullopt, LogRef, LogRef};
  std::string ErrMsg;
  int RC = llvm::sys::ExecuteAndWait(
      ClangPath, Args, std::nullopt,
      llvm::ArrayRef<std::optional<llvm::StringRef>>(Redirects, 3), 60, 0,
      &ErrMsg);

  if (auto Buf = llvm::MemoryBuffer::getFile(LogPathStr)) {
    Diags = (*Buf)->getBuffer().str();
  }
  if (RC != 0 && Diags.empty() && !ErrMsg.empty())
    Diags = ErrMsg;

  llvm::sys::fs::remove(CPath);
  llvm::sys::fs::remove(LogPath);
  return RC == 0 && !contains(Diags, "error:");
}

bool decompileIRToC(const std::string &IR, std::string &OutC) {
  llvm::LLVMContext Ctx;
  llvm::SMDiagnostic Err;
  std::unique_ptr<llvm::MemoryBuffer> Buf =
      llvm::MemoryBuffer::getMemBuffer(IR, "undef-wide-test.ll");
  std::unique_ptr<llvm::Module> M = llvm::parseAssembly(*Buf, Err, Ctx);
  if (!M) {
    Err.print("ptr-float-cast-test", llvm::errs());
    return false;
  }
  M->setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M->setDataLayout("e-p:64:64");

  llvm::LoopAnalysisManager LAM;
  llvm::FunctionAnalysisManager FAM;
  llvm::CGSCCAnalysisManager CGAM;
  llvm::ModuleAnalysisManager MAM;
  llvm::PassBuilder PB;
  PB.registerModuleAnalyses(MAM);
  PB.registerCGSCCAnalyses(CGAM);
  PB.registerFunctionAnalyses(FAM);
  PB.registerLoopAnalyses(LAM);
  PB.crossRegisterProxies(LAM, FAM, CGAM, MAM);
  if (llvm::verifyModule(*M, &llvm::errs())) {
    llvm::errs() << "input undef IR does not verify\n";
    return false;
  }

  llvm::SmallString<128> CPath;
  if (auto EC = llvm::sys::fs::createTemporaryFile(
          "undef-wide-test", ".c", CPath)) {
    llvm::errs() << "create temp C failed: " << EC.message() << "\n";
    return false;
  }
  {
    std::error_code EC;
    llvm::raw_fd_ostream Out(CPath, EC);
    if (EC) {
      llvm::errs() << "open temp C failed: " << EC.message() << "\n";
      llvm::sys::fs::remove(CPath);
      return false;
    }
    llvm2c::Options Opts;
    Opts.structurer = "structured-phoenix";
    llvm2c::decompileModule(*M, MAM, Out, std::move(Opts), nullptr);
    Out.flush();
  }
  std::ifstream In(CPath.str().str());
  OutC.assign((std::istreambuf_iterator<char>(In)),
              std::istreambuf_iterator<char>());
  llvm::sys::fs::remove(CPath);
  return true;
}

} // namespace

int main() {
  std::unique_ptr<clang::ASTUnit> AST =
      clang::tooling::buildASTFromCodeWithArgs(
          SourcePrefix, {"-target", "x86_64-unknown-linux-gnu"},
          "ptr-float-cast-test.c");
  check("parsed fixture AST", AST != nullptr);
  if (AST == nullptr)
    return 1;
  check("fixture has no parse errors",
        !AST->getDiagnostics().hasErrorOccurred());

  clang::ASTContext &Ctx = AST->getASTContext();
  DeclCollector Collector;
  Collector.TraverseDecl(Ctx.getTranslationUnitDecl());
  const clang::PrintingPolicy Policy = Ctx.getPrintingPolicy();

  clang::VarDecl *P = llvm::dyn_cast_or_null<clang::VarDecl>(
      Collector.Vars.lookup("p"));
  clang::VarDecl *VP = llvm::dyn_cast_or_null<clang::VarDecl>(
      Collector.Vars.lookup("vp"));
  clang::VarDecl *CP = llvm::dyn_cast_or_null<clang::VarDecl>(
      Collector.Vars.lookup("cp"));
  clang::VarDecl *ARR16 = llvm::dyn_cast_or_null<clang::VarDecl>(
      Collector.Vars.lookup("arr16"));
  clang::VarDecl *D = llvm::dyn_cast_or_null<clang::VarDecl>(
      Collector.Vars.lookup("d"));
  clang::VarDecl *F = llvm::dyn_cast_or_null<clang::VarDecl>(
      Collector.Vars.lookup("f"));
  clang::VarDecl *L = llvm::dyn_cast_or_null<clang::VarDecl>(
      Collector.Vars.lookup("l"));
  clang::VarDecl *IP = llvm::dyn_cast_or_null<clang::VarDecl>(
      Collector.Vars.lookup("ip"));
  clang::VarDecl *I = llvm::dyn_cast_or_null<clang::VarDecl>(
      Collector.Vars.lookup("i"));
  clang::FunctionDecl *CallFn =
      llvm::dyn_cast_or_null<clang::FunctionDecl>(
          Collector.Funcs.lookup("call_returning_ptr"));

  check("found struct S * param p", P && P->getType()->isPointerType());
  check("found void * param vp",
        VP && VP->getType()->isVoidPointerType());
  check("found char * param cp",
        CP && CP->getType()->isPointerType());
  check("found char[16] global arr16",
        ARR16 && ARR16->getType()->isArrayType() &&
            ARR16->getType()->canDecayToPointerType());
  check("found double param d", D && D->getType()->isFloatingType());
  check("found float param f", F && F->getType()->isFloatingType());
  check("found long param l", L && L->getType()->isIntegerType());
  check("found int * param ip", IP && IP->getType()->isPointerType());
  check("found int param i", I && I->getType()->isIntegerType());
  check("found call_returning_ptr decl",
        CallFn && CallFn->getReturnType()->isPointerType());
  if (!P || !VP || !CP || !ARR16 || !D || !F || !L || !IP || !I || !CallFn)
    return 1;

  // a) struct S * -> double：return 与赋值两种上下文。
  auto *PtrCast = llvm::cast<clang::CStyleCastExpr>(
      makeCast(Ctx, Ctx.DoubleTy, makeRef(Ctx, P)));
  auto *Ret = clang::ReturnStmt::Create(Ctx, clang::SourceLocation(), PtrCast,
                                        nullptr);
  std::string RetText = printStmt(Ret, &Ctx, Policy);
  checkContains("a1: return struct S * -> double via intptr",
                RetText, "return (double)(long)p;");
  checkNotContains("a1: no direct (double)p", RetText, "(double)p");

  auto *PtrCallRef = makeRef(Ctx, CallFn);
  auto *PtrCall = clang::CallExpr::Create(
      Ctx, PtrCallRef, {}, CallFn->getReturnType(), clang::VK_PRValue,
      clang::SourceLocation(), clang::FPOptionsOverride());
  auto *CallCast = llvm::cast<clang::CStyleCastExpr>(
      makeCast(Ctx, Ctx.DoubleTy, PtrCall));
  auto *Assign = clang::BinaryOperator::Create(
      Ctx, makeRef(Ctx, D), CallCast, clang::BO_Assign, Ctx.DoubleTy,
      clang::VK_PRValue, clang::OK_Ordinary, clang::SourceLocation(),
      clang::FPOptionsOverride());
  std::string AssignText = printExpr(Assign, &Ctx, Policy);
  checkContains("a2: assignment call_returning_ptr() -> double via intptr",
                AssignText, "d = (double)(long)call_returning_ptr()");
  checkNotContains("a2: no direct (double)call", AssignText,
                   "(double)call_returning_ptr()");

  // b) void * / char * -> float。
  std::string VoidToFloat = printExpr(
      makeCast(Ctx, Ctx.FloatTy, makeRef(Ctx, VP)), &Ctx, Policy);
  checkContains("b1: void * -> float via intptr", VoidToFloat,
                "(float)(long)vp");
  checkNotContains("b1: no direct (float)vp", VoidToFloat, "(float)vp");

  std::string CharToFloat = printExpr(
      makeCast(Ctx, Ctx.FloatTy, makeRef(Ctx, CP)), &Ctx, Policy);
  checkContains("b2: char * -> float via intptr", CharToFloat,
                "(float)(long)cp");
  checkNotContains("b2: no direct (float)cp", CharToFloat, "(float)cp");

  // c) 数组 char[16] -> double（canDecayToPointerType）。
  auto *ArrExpr = makeRef(Ctx, ARR16);
  check("c: array expression keeps array type",
        ArrExpr->getType()->isArrayType());
  std::string ArrToDouble =
      printExpr(makeCast(Ctx, Ctx.DoubleTy, ArrExpr), &Ctx, Policy);
  checkContains("c: char[16] -> double via intptr", ArrToDouble,
                "(double)(long)arr16");
  checkNotContains("c: no direct (double)arr16", ArrToDouble,
                   "(double)arr16");

  // d) 对称方向：double -> void *、float -> int *。
  auto *DoubleToVoidPtr = makeCast(Ctx, Ctx.VoidPtrTy, makeRef(Ctx, D));
  std::string DToVP = printExpr(DoubleToVoidPtr, &Ctx, Policy);
  checkContains("d1: double -> void * via intptr", DToVP, "(long)d");
  checkNotContains("d1: no direct double -> void *", DToVP, "(void *)d");
  checkNotContains("d1: no direct double -> void * compact", DToVP,
                   "(void*)d");

  auto *FloatToIntPtr = makeCast(
      Ctx, Ctx.getPointerType(Ctx.IntTy), makeRef(Ctx, F));
  std::string FToIP = printExpr(FloatToIntPtr, &Ctx, Policy);
  checkContains("d2: float -> int * via intptr", FToIP, "(long)f");
  checkNotContains("d2: no direct float -> int *", FToIP, "(int *)f");
  checkNotContains("d2: no direct float -> int * compact", FToIP,
                   "(int*)f");

  // e) 非回归对照：long -> double、void * -> long 不得插多余中间强转。
  std::string LongToDouble = printExpr(
      makeCast(Ctx, Ctx.DoubleTy, makeRef(Ctx, L)), &Ctx, Policy);
  check("e1: long -> double stays (double)l",
        LongToDouble == "(double)l");
  checkNotContains("e1: no extra (long) for long -> double", LongToDouble,
                   "(double)(long)l");

  std::string VoidPtrToLong = printExpr(
      makeCast(Ctx, Ctx.LongTy, makeRef(Ctx, VP)), &Ctx, Policy);
  check("e2: void * -> long stays (long)vp",
        VoidPtrToLong == "(long)vp");
  checkNotContains("e2: no extra intptr cast for void * -> long",
                   VoidPtrToLong, "(long)(long)vp");

  // 额外非回归对照：ptr -> ptr、int -> double、double -> int、ptr -> _Bool。
  std::string VoidToCharPtr = printExpr(
      makeCast(Ctx, Ctx.getPointerType(Ctx.CharTy), makeRef(Ctx, VP)),
      &Ctx, Policy);
  checkContains("ptr -> ptr prints source unchanged", VoidToCharPtr, "vp");
  checkNotContains("ptr -> ptr adds no intermediate cast", VoidToCharPtr,
                   "(long)vp");

  std::string IntToDouble = printExpr(
      makeCast(Ctx, Ctx.DoubleTy, makeRef(Ctx, I)), &Ctx, Policy);
  check("int -> double stays (double)i", IntToDouble == "(double)i");
  checkNotContains("int -> double adds no intermediate cast", IntToDouble,
                   "(long)i");

  std::string DoubleToInt = printExpr(
      makeCast(Ctx, Ctx.IntTy, makeRef(Ctx, D)), &Ctx, Policy);
  check("double -> int stays (int)d", DoubleToInt == "(int)d");
  checkNotContains("double -> int adds no intermediate cast", DoubleToInt,
                   "(long)d");

  std::string VoidToBool = printExpr(
      makeCast(Ctx, Ctx.BoolTy, makeRef(Ctx, VP)), &Ctx, Policy);
  checkContains("void * -> _Bool keeps vp", VoidToBool, "vp");
  checkNotContains("void * -> _Bool adds no intermediate cast", VoidToBool,
                   "(long)vp");

  // Context == nullptr：防御性回退打印 long，不得空指针解引用。
  std::string NullCtxFloatToPtr =
      printExpr(DoubleToVoidPtr, nullptr, Policy);
  checkContains("nullptr Context fallback prints long (float -> ptr)",
                NullCtxFloatToPtr, "(long)d");
  std::string NullCtxPtrToFloat = printExpr(PtrCast, nullptr, Policy);
  check("nullptr Context fallback prints (double)(long)p",
        NullCtxPtrToFloat == "(double)(long)p");

  // 拼成完整可编译 C 函数，调用本地 LLVM 22 clang -fsyntax-only 验证。
  std::string GeneratedC = SourcePrefix;
  GeneratedC += R"(
double __ptr_float_cast_check(struct S *p, void *vp, char *cp, double d,
                              float f, long l, int *ip, int i) {
  double r_a1 = )";
  GeneratedC += printExpr(PtrCast, &Ctx, Policy);
  GeneratedC += ";\n  d = ";
  GeneratedC += printExpr(CallCast, &Ctx, Policy);
  GeneratedC += ";\n  float r_b1 = ";
  GeneratedC += printExpr(makeCast(Ctx, Ctx.FloatTy, makeRef(Ctx, VP)), &Ctx,
                          Policy);
  GeneratedC += ";\n  float r_b2 = ";
  GeneratedC += printExpr(makeCast(Ctx, Ctx.FloatTy, makeRef(Ctx, CP)), &Ctx,
                          Policy);
  GeneratedC += ";\n  double r_c = ";
  GeneratedC += printExpr(makeCast(Ctx, Ctx.DoubleTy, makeRef(Ctx, ARR16)),
                          &Ctx, Policy);
  GeneratedC += ";\n  void *r_d1 = ";
  GeneratedC += printExpr(DoubleToVoidPtr, &Ctx, Policy);
  GeneratedC += ";\n  int *r_d2 = ";
  GeneratedC += printExpr(FloatToIntPtr, &Ctx, Policy);
  GeneratedC += ";\n  double r_e1 = ";
  GeneratedC += printExpr(makeCast(Ctx, Ctx.DoubleTy, makeRef(Ctx, L)), &Ctx,
                          Policy);
  GeneratedC += ";\n  long r_e2 = ";
  GeneratedC += printExpr(makeCast(Ctx, Ctx.LongTy, makeRef(Ctx, VP)), &Ctx,
                          Policy);
  GeneratedC += ";\n  char *r_ptrptr = ";
  GeneratedC += printExpr(
      makeCast(Ctx, Ctx.getPointerType(Ctx.CharTy), makeRef(Ctx, VP)), &Ctx,
      Policy);
  GeneratedC += ";\n  double r_i2d = ";
  GeneratedC += printExpr(makeCast(Ctx, Ctx.DoubleTy, makeRef(Ctx, I)), &Ctx,
                          Policy);
  GeneratedC += ";\n  int r_d2i = ";
  GeneratedC += printExpr(makeCast(Ctx, Ctx.IntTy, makeRef(Ctx, D)), &Ctx,
                          Policy);
  GeneratedC += ";\n  _Bool r_vp_bool = ";
  GeneratedC += printExpr(makeCast(Ctx, Ctx.BoolTy, makeRef(Ctx, VP)), &Ctx,
                          Policy);
  GeneratedC += R"(;
  return r_a1 + r_b1 + r_b2 + r_c + r_e1 + r_i2d + r_d2i +
         (r_d1 != 0) + (r_d2 != 0) + (r_e2 != 0) + (r_ptrptr != 0) +
         r_vp_bool;
}
)";

  std::string ClangDiags;
  bool SyntaxOK = runClangSyntaxOnly(GeneratedC, ClangDiags);
  if (!SyntaxOK) {
    llvm::errs() << "Generated C:\n" << GeneratedC << "\nClang diagnostics:\n"
                 << ClangDiags << "\n";
  }
  check("clang -fsyntax-only accepts generated C with zero errors",
        SyntaxOK);
  checkNotContains("clang diagnostics contain no errors", ClangDiags,
                   "error:");

  // f) undef 宽整数/扩展浮点：i1/i80/i128/x86_fp80 不得触发
  // "unsupported type name!" 断言崩溃，且生成对应 llvm_undef_* 调用。
  {
    const char *UndefIR = R"(
define i80 @undef_i80() {
entry:
  %v = freeze i80 undef
  ret i80 %v
}

define i128 @undef_i128() {
entry:
  ret i128 undef
}

define i1 @undef_i1() {
entry:
  ret i1 undef
}

define x86_fp80 @undef_f80() {
entry:
  ret x86_fp80 undef
}
)";
    std::string UndefC;
    bool DecompileOK = decompileIRToC(UndefIR, UndefC);
    check("f0: undef wide IR lowers without crash", DecompileOK);
    if (DecompileOK) {
      checkContains("f1: i80 undef uses llvm_undef_i80", UndefC,
                    "llvm_undef_i80");
      checkContains("f2: i128 undef uses llvm_undef_i128", UndefC,
                    "llvm_undef_i128");
      checkContains("f3: i1 undef uses llvm_undef_i1", UndefC,
                    "llvm_undef_i1");
      checkContains("f4: x86_fp80 undef uses llvm_undef_f128", UndefC,
                    "llvm_undef_f128");
    }
  }

  llvm::errs() << "ptr-float-cast-test: " << Passed << " checks passed\n";
  return 0;
}
