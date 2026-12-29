// Regression tests for three zero-algorithm-change C lowering fixes:
//   C1-1: pointer <-> narrower/wider integer conversions must use two-step
//         casts through a pointer-width integer and keep both CStyleCastExpr
//         nodes (no stripping), avoiding clang pointer/integer cast warnings.
//   C1-2: pointer comparisons with incompatible pointer types must be cast to
//         a safe common type (const [volatile] void * for ==/!=, const
//         [volatile] char * for relational comparisons, or pointer-width
//         integers for function pointers), avoiding
//         -Wcompare-distinct-pointer-types and qualifier warnings.
//   C1-5: minimum signed integer literals printed as a bare decimal literal
//         trigger -Wimplicitly-unsigned-literal. Print them as
//         (-<signed max><suffix> - 1<suffix>) instead.
//
// Every generated C fragment is checked with the repository-local LLVM 22
// clang using -fsyntax-only and warning-as-error flags.

#include "notdec-llvm2c/ASTPrinter/StmtPrinter.h"
#include "notdec-llvm2c/Interface.h"
#include "notdec-llvm2c/StructuralAnalysis.h"
#include "notdec-llvm2c/TypeManager.h"
#include "notdec-llvm2c/Utils.h"

#include <cstdio>
#include <cstdlib>
#include <fstream>
#include <iterator>
#include <memory>
#include <string>
#include <vector>

#include <unistd.h>

#include <clang/AST/ASTContext.h>
#include <clang/AST/Decl.h>
#include <clang/AST/Expr.h>
#include <clang/AST/PrettyPrinter.h>
#include <clang/AST/RecursiveASTVisitor.h>
#include <clang/AST/Type.h>
#include <clang/Frontend/ASTUnit.h>
#include <clang/Frontend/PCHContainerOperations.h>
#include <clang/Tooling/Tooling.h>
#include <llvm/ADT/APInt.h>
#include <llvm/ADT/StringMap.h>
#include <llvm/Analysis/CGSCCPassManager.h>
#include <llvm/Analysis/LoopAnalysisManager.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/LLVMContext.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/PassManager.h>
#include <llvm/IR/Verifier.h>
#include <llvm/Passes/PassBuilder.h>
#include <llvm/Support/raw_ostream.h>
#include <llvm/TargetParser/Triple.h>

namespace {

namespace llvm2c = notdec::llvm2c;
using notdec::ast::HType;

constexpr const char *ClangPath = "/sn640/NotDec/llvm-22.1.0.obj/bin/clang";

int Passed = 0;
int Failed = 0;

void check(const char *What, bool Cond) {
  if (Cond) {
    ++Passed;
  } else {
    ++Failed;
    llvm::errs() << "FAIL: " << What << "\n";
  }
}

bool contains(const std::string &Hay, llvm::StringRef Needle) {
  return Hay.find(Needle.str()) != std::string::npos;
}

void checkContains(const char *What, const std::string &Text,
                   llvm::StringRef Needle) {
  const bool Ok = contains(Text, Needle);
  if (!Ok) {
    llvm::errs() << "FAIL: " << What << "\n  expected: " << Needle
                 << "\n  actual:   " << Text << "\n";
  }
  check(What, Ok);
}

void checkNotContains(const char *What, const std::string &Text,
                      llvm::StringRef Needle) {
  const bool Ok = !contains(Text, Needle);
  if (!Ok) {
    llvm::errs() << "FAIL: " << What << "\n  forbidden: " << Needle
                 << "\n  actual:    " << Text << "\n";
  }
  check(What, Ok);
}

std::size_t countOccurrences(const std::string &Hay, const char *Needle) {
  const std::string N(Needle);
  std::size_t Count = 0;
  for (std::size_t Pos = Hay.find(N); Pos != std::string::npos;
       Pos = Hay.find(N, Pos + N.size())) {
    ++Count;
  }
  return Count;
}

std::string tempPath(const char *Suffix) {
  static int Counter = 0;
  return "/tmp/notdec-cast-cmp-intmin-" + std::to_string(::getpid()) + "-" +
         std::to_string(Counter++) + Suffix;
}

struct ClangResult {
  int Rc = -1;
  std::string Diags;
};

ClangResult compileWithClang(const std::string &Code,
                             const std::string &ExtraFlags) {
  const std::string CPath = tempPath(".c");
  const std::string LogPath = tempPath(".clang.log");
  {
    std::ofstream Out(CPath);
    Out << Code;
  }
  const std::string Cmd = std::string(ClangPath) + " -fsyntax-only -x c " +
                          ExtraFlags + " " + CPath + " 2> " + LogPath;
  ClangResult Res;
  Res.Rc = std::system(Cmd.c_str());
  {
    std::ifstream In(LogPath);
    Res.Diags.assign((std::istreambuf_iterator<char>(In)),
                     std::istreambuf_iterator<char>());
  }
  std::remove(CPath.c_str());
  std::remove(LogPath.c_str());
  return Res;
}

// ---------------------------------------------------------------------------
// Direct AST fixture for C1-1 createCCast and C1-5 StmtPrinter.
// ---------------------------------------------------------------------------

constexpr const char *FixtureSource = R"(
struct S { int x; };
struct S *sp;
void *vp;
unsigned int ui;
int si;
int *ip;
char arr[8];
int target_fn(int);
int (*fn1)(int);
)";

struct DeclCollector : clang::RecursiveASTVisitor<DeclCollector> {
  llvm::StringMap<clang::VarDecl *> Vars;
  llvm::StringMap<clang::FunctionDecl *> Funcs;

  bool VisitVarDecl(clang::VarDecl *D) {
    if (!D->getName().empty()) {
      Vars[D->getName()] = D;
    }
    return true;
  }
  bool VisitFunctionDecl(clang::FunctionDecl *D) {
    if (!D->getName().empty()) {
      Funcs[D->getName()] = D;
    }
    return true;
  }
};

struct Fixture {
  std::error_code EC;
  llvm::raw_fd_ostream OS{"/dev/null", EC};
  std::shared_ptr<clang::ASTUnit> AST;
  std::shared_ptr<llvm2c::ASTManager> AM;
  std::shared_ptr<llvm2c::HTypeResult> Result{
      std::make_shared<llvm2c::HTypeResult>()};
  std::shared_ptr<notdec::ast::HTypeContext> HTCtx{
      std::make_shared<notdec::ast::HTypeContext>()};

  llvm::LLVMContext LLVMCtx;
  llvm::Module Module{"cast-cmp-intmin-test", LLVMCtx};
  llvm::ModuleAnalysisManager MAM;
  llvm2c::CodegenDiagnostics Diags;
  std::shared_ptr<llvm2c::ClangTypeResult> CTR;
  std::unique_ptr<llvm2c::SAContext> SCtx;
  std::unique_ptr<llvm2c::ExprBuilder> EB;
  llvm::Function *Func = nullptr;

  Fixture() {
    AST.reset(clang::tooling::buildASTFromCodeWithArgs(
                  FixtureSource,
                  {"-target", "x86_64-unknown-linux-gnu", "-std=c11"},
                  "cast-cmp-intmin-test.c")
                  .release());
    AM = std::make_shared<llvm2c::ASTManager>(OS, AST);
    Module.setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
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
    EB = std::make_unique<llvm2c::ExprBuilder>(*SCtx, clangCtx(),
                                               SCtx->getTypeBuilder());
  }

  clang::ASTContext &clangCtx() { return AM->getASTContext(); }
  llvm2c::TypeBuilder &TB() { return SCtx->getTypeBuilder(); }
};

clang::DeclRefExpr *makeRef(clang::ASTContext &Ctx, clang::ValueDecl *D) {
  return clang::DeclRefExpr::Create(
      Ctx, clang::NestedNameSpecifierLoc(), clang::SourceLocation(), D,
      /*RefersToEnclosingVariableOrCapture=*/false, clang::SourceLocation(),
      D->getType().getNonReferenceType(), clang::VK_LValue);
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

int countCStyleCasts(const clang::Expr *E) {
  if (E == nullptr) {
    return 0;
  }
  int Count = llvm::isa<clang::CStyleCastExpr>(E) ? 1 : 0;
  for (const clang::Stmt *Child : E->children()) {
    if (const auto *CE = llvm::dyn_cast_or_null<clang::Expr>(Child)) {
      Count += countCStyleCasts(CE);
    }
  }
  return Count;
}

clang::Expr *createCast(Fixture &F, llvm::Instruction::CastOps OpCode,
                        clang::QualType Dest, clang::Expr *Val) {
  return llvm2c::createCCast(F.clangCtx(), *F.EB, F.TB(), OpCode, nullptr, Dest,
                             Val);
}

// Build a single-step CStyleCastExpr directly, bypassing createCCast, to
// exercise StmtPrinter's printing-time pointer<->integer fallback.
clang::Expr *makeSingleCStyleCast(clang::ASTContext &Ctx,
                                  clang::QualType Dest, clang::Expr *Sub) {
  return clang::CStyleCastExpr::Create(
      Ctx, Dest, clang::VK_PRValue, clang::CK_BitCast, Sub, nullptr,
      clang::FPOptionsOverride(), Ctx.getTrivialTypeSourceInfo(Dest),
      clang::SourceLocation(), clang::SourceLocation());
}

// ---------------------------------------------------------------------------
// C1-1 tests.
// ---------------------------------------------------------------------------

void testC11TwoStepCasts(Fixture &F) {
  clang::ASTContext &Ctx = F.clangCtx();
  const clang::PrintingPolicy Policy = Ctx.getPrintingPolicy();

  DeclCollector Collector;
  Collector.TraverseDecl(Ctx.getTranslationUnitDecl());
  clang::VarDecl *VP =
      llvm::dyn_cast_or_null<clang::VarDecl>(Collector.Vars.lookup("vp"));
  clang::VarDecl *SP =
      llvm::dyn_cast_or_null<clang::VarDecl>(Collector.Vars.lookup("sp"));
  clang::VarDecl *UI =
      llvm::dyn_cast_or_null<clang::VarDecl>(Collector.Vars.lookup("ui"));
  clang::VarDecl *SI =
      llvm::dyn_cast_or_null<clang::VarDecl>(Collector.Vars.lookup("si"));
  check("C1-1 fixture parsed void *", VP != nullptr);
  check("C1-1 fixture parsed struct S *", SP != nullptr);
  check("C1-1 fixture parsed unsigned int", UI != nullptr);
  check("C1-1 fixture parsed int", SI != nullptr);
  if (VP == nullptr || SP == nullptr || UI == nullptr || SI == nullptr) {
    return;
  }

  clang::Expr *VoidToInt = createCast(F, llvm::Instruction::PtrToInt,
                                      Ctx.IntTy, makeRef(Ctx, VP));
  std::string VoidToIntText = printExpr(VoidToInt, &Ctx, Policy);
  check("C1-1 void * -> int has nested CStyleCastExpr",
        countCStyleCasts(VoidToInt) == 2);
  check("C1-1 void * -> int prints (int)(long)vp",
        VoidToIntText == "(int)(long)vp");

  clang::Expr *PtrToShort = createCast(F, llvm::Instruction::PtrToInt,
                                       Ctx.ShortTy, makeRef(Ctx, SP));
  std::string PtrToShortText = printExpr(PtrToShort, &Ctx, Policy);
  check("C1-1 struct S * -> short has nested CStyleCastExpr",
        countCStyleCasts(PtrToShort) == 2);
  check("C1-1 struct S * -> short prints (short)(long)sp",
        PtrToShortText == "(short)(long)sp");

  clang::Expr *PtrToChar = createCast(F, llvm::Instruction::PtrToInt,
                                      Ctx.CharTy, makeRef(Ctx, SP));
  std::string PtrToCharText = printExpr(PtrToChar, &Ctx, Policy);
  check("C1-1 struct S * -> char has nested CStyleCastExpr",
        countCStyleCasts(PtrToChar) == 2);
  check("C1-1 struct S * -> char prints (char)(long)sp",
        PtrToCharText == "(char)(long)sp");

  clang::Expr *PtrToUInt = createCast(F, llvm::Instruction::PtrToInt,
                                      Ctx.UnsignedIntTy, makeRef(Ctx, VP));
  std::string PtrToUIntText = printExpr(PtrToUInt, &Ctx, Policy);
  check("C1-1 void * -> unsigned int has nested CStyleCastExpr",
        countCStyleCasts(PtrToUInt) == 2);
  check("C1-1 void * -> unsigned int prints (unsigned int)(unsigned long)vp",
        PtrToUIntText == "(unsigned int)(unsigned long)vp");

  const clang::QualType IntPtrTy = Ctx.getPointerType(Ctx.IntTy);

  clang::Expr *UIntToPtr = createCast(F, llvm::Instruction::IntToPtr,
                                      IntPtrTy, makeRef(Ctx, UI));
  std::string UIntToPtrText = printExpr(UIntToPtr, &Ctx, Policy);
  check("C1-1 unsigned int -> int * has nested CStyleCastExpr",
        countCStyleCasts(UIntToPtr) == 2);
  check("C1-1 unsigned int -> int * prints (int *)(unsigned long)ui",
        UIntToPtrText == "(int *)(unsigned long)ui");

  clang::Expr *SIntToPtrIntToPtr = createCast(
      F, llvm::Instruction::IntToPtr, IntPtrTy, makeRef(Ctx, SI));
  std::string SIntToPtrText = printExpr(SIntToPtrIntToPtr, &Ctx, Policy);
  check("C1-1 signed int -> int * (IntToPtr) has 3 casts",
        countCStyleCasts(SIntToPtrIntToPtr) == 3);
  check("C1-1 signed int -> int * (IntToPtr) zero-extends via unsigned int",
        SIntToPtrText == "(int *)(unsigned long)(unsigned int)si");

  clang::Expr *SIntToPtrZExt = createCast(
      F, llvm::Instruction::ZExt, IntPtrTy, makeRef(Ctx, SI));
  std::string SIntToPtrZExtText = printExpr(SIntToPtrZExt, &Ctx, Policy);
  check("C1-1 signed int -> int * (ZExt) has 3 casts",
        countCStyleCasts(SIntToPtrZExt) == 3);
  check("C1-1 signed int -> int * (ZExt) zero-extends via unsigned int",
        SIntToPtrZExtText == "(int *)(unsigned long)(unsigned int)si");

  clang::Expr *SIntToPtrSExt = createCast(
      F, llvm::Instruction::SExt, IntPtrTy, makeRef(Ctx, SI));
  std::string SIntToPtrSExtText = printExpr(SIntToPtrSExt, &Ctx, Policy);
  check("C1-1 signed int -> int * (SExt) has 2 casts",
        countCStyleCasts(SIntToPtrSExt) == 2);
  check("C1-1 signed int -> int * (SExt) sign-extends via long",
        SIntToPtrSExtText == "(int *)(long)si");

  clang::Expr *UIntToPtrSExt = createCast(
      F, llvm::Instruction::SExt, IntPtrTy, makeRef(Ctx, UI));
  std::string UIntToPtrSExtText = printExpr(UIntToPtrSExt, &Ctx, Policy);
  check("C1-1 unsigned int -> int * (SExt) has 3 casts",
        countCStyleCasts(UIntToPtrSExt) == 3);
  check("C1-1 unsigned int -> int * (SExt) sign-extends via signed int",
        UIntToPtrSExtText == "(int *)(long)(int)ui");

  auto *Zero = clang::IntegerLiteral::Create(
      Ctx, llvm::APInt(32, 0), Ctx.IntTy, clang::SourceLocation());
  clang::Expr *ZeroToPtr =
      createCast(F, llvm::Instruction::IntToPtr, IntPtrTy, Zero);
  std::string ZeroToPtrText = printExpr(ZeroToPtr, &Ctx, Policy);
  check("C1-1 literal 0 -> int * keeps single cast",
        countCStyleCasts(ZeroToPtr) == 1);
  check("C1-1 literal 0 -> int * prints (int *)0",
        ZeroToPtrText == "(int *)0");
  checkNotContains("C1-1 literal 0 -> ptr avoids (unsigned long)0",
                   ZeroToPtrText, "(unsigned long)0");

  clang::Expr *PtrToBool = createCast(F, llvm::Instruction::PtrToInt,
                                      Ctx.BoolTy, makeRef(Ctx, VP));
  std::string PtrToBoolText = printExpr(PtrToBool, &Ctx, Policy);
  check("C1-1 void * -> _Bool keeps single cast",
        countCStyleCasts(PtrToBool) == 1);
  check("C1-1 void * -> _Bool prints (_Bool)vp",
        PtrToBoolText == "(_Bool)vp");
  checkNotContains("C1-1 void * -> _Bool avoids (long) intermediate",
                   PtrToBoolText, "(long)");

  clang::Expr *PtrToLong = createCast(F, llvm::Instruction::PtrToInt,
                                      Ctx.LongTy, makeRef(Ctx, VP));
  std::string PtrToLongText = printExpr(PtrToLong, &Ctx, Policy);
  check("C1-1 same-width void * -> long stays single (long)vp",
        PtrToLongText == "(long)vp");

  std::string Code = FixtureSource;
  Code += R"(
void __check_c1_1(void) {
  int r0 = )";
  Code += VoidToIntText;
  Code += R"(;
  short r1 = )";
  Code += PtrToShortText;
  Code += R"(;
  char r2 = )";
  Code += PtrToCharText;
  Code += R"(;
  unsigned int r3 = )";
  Code += PtrToUIntText;
  Code += R"(;
  int *r4 = )";
  Code += UIntToPtrText;
  Code += R"(;
  int *r5 = )";
  Code += SIntToPtrText;
  Code += R"(;
  int *r6 = )";
  Code += SIntToPtrZExtText;
  Code += R"(;
  int *r7 = )";
  Code += SIntToPtrSExtText;
  Code += R"(;
  int *r8 = )";
  Code += UIntToPtrSExtText;
  Code += R"(;
  int *r9 = )";
  Code += ZeroToPtrText;
  Code += R"(;
  _Bool r10 = )";
  Code += PtrToBoolText;
  Code += R"(;
  long r11 = )";
  Code += PtrToLongText;
  Code += R"(;
  (void)r0; (void)r1; (void)r2; (void)r3; (void)r4; (void)r5;
  (void)r6; (void)r7; (void)r8; (void)r9; (void)r10; (void)r11;
}
)";

  ClangResult Res = compileWithClang(
      Code,
      "-std=c11 -Werror=void-pointer-to-int-cast "
      "-Werror=pointer-to-int-cast -Werror=int-to-pointer-cast");
  if (Res.Rc != 0 || contains(Res.Diags, "error:") ||
      contains(Res.Diags, "-Wvoid-pointer-to-int-cast") ||
      contains(Res.Diags, "-Wpointer-to-int-cast") ||
      contains(Res.Diags, "-Wint-to-pointer-cast")) {
    llvm::errs() << "C1-1 clang rc=" << Res.Rc << "\nDiagnostics:\n"
                 << Res.Diags << "\n----- generated C -----\n"
                 << Code << "\n----------------------\n";
  }
  check("C1-1 clang accepts generated C with 0 errors",
        Res.Rc == 0 && !contains(Res.Diags, "error:"));
  checkNotContains("C1-1 clang has 0 -Wvoid-pointer-to-int-cast warnings",
                   Res.Diags, "-Wvoid-pointer-to-int-cast");
  checkNotContains("C1-1 clang has 0 -Wpointer-to-int-cast warnings",
                   Res.Diags, "-Wpointer-to-int-cast");
  checkNotContains("C1-1 clang has 0 -Wint-to-pointer-cast warnings",
                   Res.Diags, "-Wint-to-pointer-cast");
}

void testC11PrintFallbackCasts(Fixture &F) {
  clang::ASTContext &Ctx = F.clangCtx();
  const clang::PrintingPolicy Policy = Ctx.getPrintingPolicy();

  DeclCollector Collector;
  Collector.TraverseDecl(Ctx.getTranslationUnitDecl());
  clang::VarDecl *VP =
      llvm::dyn_cast_or_null<clang::VarDecl>(Collector.Vars.lookup("vp"));
  clang::VarDecl *SP =
      llvm::dyn_cast_or_null<clang::VarDecl>(Collector.Vars.lookup("sp"));
  clang::VarDecl *UI =
      llvm::dyn_cast_or_null<clang::VarDecl>(Collector.Vars.lookup("ui"));
  clang::VarDecl *SI =
      llvm::dyn_cast_or_null<clang::VarDecl>(Collector.Vars.lookup("si"));
  check("C1-1 fallback fixture has required vars",
        VP != nullptr && SP != nullptr && UI != nullptr && SI != nullptr);
  if (VP == nullptr || SP == nullptr || UI == nullptr || SI == nullptr) {
    return;
  }

  const clang::QualType IntPtrTy = Ctx.getPointerType(Ctx.IntTy);

  clang::Expr *VoidToInt =
      makeSingleCStyleCast(Ctx, Ctx.IntTy, makeRef(Ctx, VP));
  std::string VoidToIntText = printExpr(VoidToInt, &Ctx, Policy);
  check("C1-1 fallback void * -> int stays single AST cast",
        countCStyleCasts(VoidToInt) == 1);
  check("C1-1 fallback (int)vp prints (int)(long)vp",
        VoidToIntText == "(int)(long)vp");

  clang::Expr *PtrToShort =
      makeSingleCStyleCast(Ctx, Ctx.ShortTy, makeRef(Ctx, SP));
  std::string PtrToShortText = printExpr(PtrToShort, &Ctx, Policy);
  check("C1-1 fallback (short)sp prints (short)(long)sp",
        PtrToShortText == "(short)(long)sp");

  clang::Expr *UIntToPtr =
      makeSingleCStyleCast(Ctx, IntPtrTy, makeRef(Ctx, UI));
  std::string UIntToPtrText = printExpr(UIntToPtr, &Ctx, Policy);
  check("C1-1 fallback (int *)ui prints (int *)(unsigned long)ui",
        UIntToPtrText == "(int *)(unsigned long)ui");

  clang::Expr *SIntToPtr =
      makeSingleCStyleCast(Ctx, IntPtrTy, makeRef(Ctx, SI));
  std::string SIntToPtrText = printExpr(SIntToPtr, &Ctx, Policy);
  check("C1-1 fallback (int *)si prints (int *)(long)si",
        SIntToPtrText == "(int *)(long)si");

  clang::Expr *PtrToUInt =
      makeSingleCStyleCast(Ctx, Ctx.UnsignedIntTy, makeRef(Ctx, VP));
  std::string PtrToUIntText = printExpr(PtrToUInt, &Ctx, Policy);
  check("C1-1 fallback (unsigned int)vp prints (unsigned int)(unsigned long)vp",
        PtrToUIntText == "(unsigned int)(unsigned long)vp");

  clang::Expr *PtrToUShort =
      makeSingleCStyleCast(Ctx, Ctx.UnsignedShortTy, makeRef(Ctx, VP));
  std::string PtrToUShortText = printExpr(PtrToUShort, &Ctx, Policy);
  check("C1-1 fallback (unsigned short)vp prints "
        "(unsigned short)(unsigned long)vp",
        PtrToUShortText == "(unsigned short)(unsigned long)vp");

  auto *Zero = clang::IntegerLiteral::Create(
      Ctx, llvm::APInt(32, 0), Ctx.IntTy, clang::SourceLocation());
  clang::Expr *ZeroToPtr = makeSingleCStyleCast(Ctx, IntPtrTy, Zero);
  std::string ZeroToPtrText = printExpr(ZeroToPtr, &Ctx, Policy);
  check("C1-1 fallback (int *)0 prints (int *)0",
        ZeroToPtrText == "(int *)0");
  checkNotContains("C1-1 fallback (int *)0 avoids (unsigned long)0",
                   ZeroToPtrText, "(unsigned long)0");

  clang::Expr *PtrToBool =
      makeSingleCStyleCast(Ctx, Ctx.BoolTy, makeRef(Ctx, VP));
  std::string PtrToBoolText = printExpr(PtrToBool, &Ctx, Policy);
  check("C1-1 fallback (_Bool)vp prints (_Bool)vp",
        PtrToBoolText == "(_Bool)vp");
  checkNotContains("C1-1 fallback (_Bool)vp avoids intermediate cast",
                   PtrToBoolText, "(long)");

  clang::Expr *InnerLong =
      makeSingleCStyleCast(Ctx, Ctx.LongTy, makeRef(Ctx, UI));
  clang::Expr *SameWidth = makeSingleCStyleCast(Ctx, IntPtrTy, InnerLong);
  std::string SameWidthText = printExpr(SameWidth, &Ctx, Policy);
  check("C1-1 fallback (int *)(long)ui stays two casts",
        countCStyleCasts(SameWidth) == 2);
  check("C1-1 fallback same-width (int *)(long)ui adds no intermediate",
        SameWidthText == "(int *)(long)ui");
  checkNotContains("C1-1 fallback same-width avoids extra (unsigned long)",
                   SameWidthText, "(unsigned long)");

  std::string Code = FixtureSource;
  Code += R"(
void __check_c1_1_print_fallback(void) {
  int r0 = )";
  Code += VoidToIntText;
  Code += R"(;
  short r1 = )";
  Code += PtrToShortText;
  Code += R"(;
  int *r2 = )";
  Code += UIntToPtrText;
  Code += R"(;
  int *r3 = )";
  Code += SIntToPtrText;
  Code += R"(;
  unsigned int r4 = )";
  Code += PtrToUIntText;
  Code += R"(;
  unsigned short r5 = )";
  Code += PtrToUShortText;
  Code += R"(;
  int *r6 = )";
  Code += ZeroToPtrText;
  Code += R"(;
  _Bool r7 = )";
  Code += PtrToBoolText;
  Code += R"(;
  int *r8 = )";
  Code += SameWidthText;
  Code += R"(;
  (void)r0; (void)r1; (void)r2; (void)r3; (void)r4; (void)r5;
  (void)r6; (void)r7; (void)r8;
}
)";

  ClangResult Res = compileWithClang(
      Code,
      "-std=c11 -Werror=void-pointer-to-int-cast "
      "-Werror=pointer-to-int-cast -Werror=int-to-pointer-cast");
  if (Res.Rc != 0 || contains(Res.Diags, "error:") ||
      contains(Res.Diags, "-Wvoid-pointer-to-int-cast") ||
      contains(Res.Diags, "-Wpointer-to-int-cast") ||
      contains(Res.Diags, "-Wint-to-pointer-cast")) {
    llvm::errs() << "C1-1 fallback clang rc=" << Res.Rc
                 << "\nDiagnostics:\n" << Res.Diags
                 << "\n----- generated C -----\n" << Code
                 << "\n----------------------\n";
  }
  check("C1-1 fallback clang accepts generated C with 0 errors",
        Res.Rc == 0 && !contains(Res.Diags, "error:"));
  checkNotContains("C1-1 fallback clang has 0 -Wvoid-pointer-to-int-cast",
                   Res.Diags, "-Wvoid-pointer-to-int-cast");
  checkNotContains("C1-1 fallback clang has 0 -Wpointer-to-int-cast",
                   Res.Diags, "-Wpointer-to-int-cast");
  checkNotContains("C1-1 fallback clang has 0 -Wint-to-pointer-cast",
                   Res.Diags, "-Wint-to-pointer-cast");
}

// ---------------------------------------------------------------------------
// C1-5 tests.
// ---------------------------------------------------------------------------

void testC15MinSignedLiterals(Fixture &F) {
  clang::ASTContext &Ctx = F.clangCtx();
  const clang::PrintingPolicy Policy = Ctx.getPrintingPolicy();

  auto *MinLong = clang::IntegerLiteral::Create(
      Ctx, llvm::APInt::getSignedMinValue(64), Ctx.LongTy,
      clang::SourceLocation());
  auto *MinLongLong = clang::IntegerLiteral::Create(
      Ctx, llvm::APInt::getSignedMinValue(64), Ctx.LongLongTy,
      clang::SourceLocation());
  auto *MinInt = clang::IntegerLiteral::Create(
      Ctx, llvm::APInt::getSignedMinValue(32), Ctx.IntTy,
      clang::SourceLocation());

  const std::string LongText = printExpr(MinLong, &Ctx, Policy);
  const std::string LongLongText = printExpr(MinLongLong, &Ctx, Policy);
  const std::string IntText = printExpr(MinInt, &Ctx, Policy);

  check("C1-5 long min prints (-9223372036854775807L - 1L)",
        LongText == "(-9223372036854775807L - 1L)");
  check("C1-5 long long min prints (-9223372036854775807LL - 1LL)",
        LongLongText == "(-9223372036854775807LL - 1LL)");
  check("C1-5 int min prints (-2147483647 - 1)",
        IntText == "(-2147483647 - 1)");
  checkNotContains("C1-5 no bare -9223372036854775808L",
                   LongText, "-9223372036854775808L");
  checkNotContains("C1-5 no bare -9223372036854775808LL",
                   LongLongText, "-9223372036854775808LL");

  const std::string Code = "long a = " + LongText + ";\nlong long b = " +
                           LongLongText + ";\nint c = " + IntText + ";\n";
  ClangResult Res = compileWithClang(
      Code, "-std=c11 -Werror=implicitly-unsigned-literal");
  if (Res.Rc != 0 || contains(Res.Diags, "error:")) {
    llvm::errs() << "C1-5 clang rc=" << Res.Rc << "\nDiagnostics:\n"
                 << Res.Diags << "\n----- generated C -----\n"
                 << Code << "\n----------------------\n";
  }
  check("C1-5 clang accepts rewritten min literals",
        Res.Rc == 0 && !contains(Res.Diags, "error:"));
  checkNotContains("C1-5 clang has 0 -Wimplicitly-unsigned-literal warnings",
                   Res.Diags, "-Wimplicitly-unsigned-literal");

  ClangResult OldRes = compileWithClang(
      "long a = -9223372036854775808L;\n",
      "-std=c11 -Werror=implicitly-unsigned-literal");
  check("C1-5 old bare min literal is rejected by clang",
        OldRes.Rc != 0 &&
            contains(OldRes.Diags, "-Wimplicitly-unsigned-literal"));
}

// ---------------------------------------------------------------------------
// C1-2 helpers and tests (end-to-end decompilation).
// ---------------------------------------------------------------------------

std::unique_ptr<llvm2c::HTypeResult> makeHT() {
  auto HT = std::make_unique<llvm2c::HTypeResult>();
  HT->HTCtx = std::make_shared<notdec::ast::HTypeContext>();
  return HT;
}

struct HTTypes {
  HType *Char;
  HType *ConstChar;
  HType *CharPtr;
  HType *ConstCharPtr;
  HType *VoidPtr;
  HType *Int32;
  HType *UnsignedLong;
  HType *StructTy;
  HType *StructPtr;
  HType *StructPtrPtr;
  HType *FnPtr;

  explicit HTTypes(notdec::ast::HTypeContext *Ctx) {
    Char = Ctx->getChar();
    ConstChar = Ctx->getIntegerType(/*IsConst=*/true, 8, false);
    CharPtr = Ctx->getPointerType(false, 64, Char);
    ConstCharPtr = Ctx->getPointerType(false, 64, ConstChar);
    VoidPtr = Ctx->getPointerType(false, 64, nullptr);
    Int32 = Ctx->getIntegerType(false, 32, false);
    UnsignedLong = Ctx->getIntegerType(false, 64, /*IsUnsigned=*/true);
    auto *Record = notdec::ast::RecordDecl::Create(*Ctx, "S");
    StructTy = Ctx->getRecordType(false, Record);
    StructPtr = Ctx->getPointerType(false, 64, StructTy);
    StructPtrPtr = Ctx->getPointerType(false, 64, StructPtr);
    auto *FnTy = Ctx->getFunctionType(false, {Int32}, {Int32});
    FnPtr = Ctx->getPointerType(false, 64, FnTy);
  }
};

void setType(llvm2c::HTypeResult &HT, llvm::Value *V, HType *Ty) {
  HT.ValueTypesLower[V] = Ty;
  HT.ValueTypesUpper[V] = Ty;
}

void initModule(llvm::Module &M) {
  M.setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M.setDataLayout("e-p:64:64");
}

llvm::Function *addCmpFn(llvm::Module &M, const char *Name,
                         llvm::CmpInst::Predicate Pred, llvm::Value *&A,
                         llvm::Value *&B) {
  auto *I1 = llvm::Type::getInt1Ty(M.getContext());
  auto *PtrTy = llvm::PointerType::getUnqual(M.getContext());
  auto *FTy = llvm::FunctionType::get(I1, {PtrTy, PtrTy}, false);
  auto *F = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                   Name, M);
  A = F->getArg(0);
  B = F->getArg(1);
  auto *Entry = llvm::BasicBlock::Create(M.getContext(), "entry", F);
  llvm::IRBuilder<> Builder(Entry);
  auto *Cmp = Builder.CreateICmp(Pred, A, B, "cmp");
  Builder.CreateRet(Cmp);
  return F;
}

struct DecompileResult {
  std::string C;
  std::string ClangDiags;
  int ClangRc = -1;
};

DecompileResult decompileAndCheck(llvm::Module &M,
                                  std::unique_ptr<llvm2c::HTypeResult> HT,
                                  const char *Label,
                                  const std::string &Flags) {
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

  check("input module verifies", !llvm::verifyModule(M, &llvm::errs()));

  std::string CPath = tempPath(".c");
  {
    std::error_code EC;
    llvm::raw_fd_ostream Out(CPath, EC);
    check("output C file opens", !EC);
    if (EC) {
      return {};
    }
    llvm2c::Options Opts;
    Opts.structurer = "structured-phoenix";
    llvm2c::decompileModule(M, MAM, Out, std::move(Opts), std::move(HT));
    Out.flush();
  }

  DecompileResult Result;
  {
    std::ifstream In(CPath);
    Result.C.assign((std::istreambuf_iterator<char>(In)),
                    std::istreambuf_iterator<char>());
  }
  check("generated C is non-empty", !Result.C.empty());

  std::string LogPath = tempPath(".clang.log");
  std::string Cmd = std::string(ClangPath) +
                    " -fsyntax-only -x c " + Flags + " " + CPath + " 2> " +
                    LogPath;
  Result.ClangRc = std::system(Cmd.c_str());
  {
    std::ifstream In(LogPath);
    Result.ClangDiags.assign((std::istreambuf_iterator<char>(In)),
                             std::istreambuf_iterator<char>());
  }
  std::remove(LogPath.c_str());
  std::remove(CPath.c_str());

  const bool HasErrorDiag = contains(Result.ClangDiags, "error:");
  if (Result.ClangRc != 0 || HasErrorDiag) {
    llvm::errs() << "[" << Label << "] clang rc=" << Result.ClangRc
                 << " diagnostics:\n"
                 << Result.ClangDiags << "\n----- generated C -----\n"
                 << Result.C << "\n----------------------\n";
  }
  check("clang -fsyntax-only accepts generated C with 0 errors",
        Result.ClangRc == 0 && !HasErrorDiag);
  return Result;
}

void testC12Comparisons() {
  const std::string CommonFlags =
      "-std=c11 -Werror=compare-distinct-pointer-types "
      "-Werror=cast-qual -Werror=discarded-qualifiers "
      "-Werror=pointer-arith -Werror=implicitly-unsigned-literal";

  // char * == / != struct S * -> both sides cast to const void *.
  {
    llvm::LLVMContext Ctx;
    llvm::Module M("cast-cmp-char-struct", Ctx);
    initModule(M);
    llvm::Value *A = nullptr;
    llvm::Value *B = nullptr;
    addCmpFn(M, "cmp_eq_char_struct", llvm::CmpInst::ICMP_EQ, A, B);
    llvm::Value *C = nullptr;
    llvm::Value *D = nullptr;
    addCmpFn(M, "cmp_ne_char_struct", llvm::CmpInst::ICMP_NE, C, D);

    auto HT = makeHT();
    HTTypes Ty(HT->HTCtx.get());
    setType(*HT, A, Ty.CharPtr);
    setType(*HT, B, Ty.StructPtr);
    setType(*HT, C, Ty.CharPtr);
    setType(*HT, D, Ty.StructPtr);

    DecompileResult R =
        decompileAndCheck(M, std::move(HT), "char-struct", CommonFlags);
    checkContains("C1-2 char * == struct S * casts both to const void",
                  R.C, "(const void *)arg0 == (const void *)arg1");
    checkContains("C1-2 char * != struct S * casts both to const void",
                  R.C, "(const void *)arg0 != (const void *)arg1");
    checkNotContains("C1-2 no compare-distinct warning",
                     R.ClangDiags, "-Wcompare-distinct-pointer-types");
    checkNotContains("C1-2 no cast-qual warning",
                     R.ClangDiags, "-Wcast-qual");
    checkNotContains("C1-2 no discarded-qualifiers warning",
                     R.ClangDiags, "-Wdiscarded-qualifiers");
  }

  // const char * == struct S * -> cast keeps const, no qualifier warnings.
  {
    llvm::LLVMContext Ctx;
    llvm::Module M("cast-cmp-constchar-struct", Ctx);
    initModule(M);
    llvm::Value *A = nullptr;
    llvm::Value *B = nullptr;
    addCmpFn(M, "cmp_eq_constchar_struct", llvm::CmpInst::ICMP_EQ, A, B);

    auto HT = makeHT();
    HTTypes Ty(HT->HTCtx.get());
    setType(*HT, A, Ty.ConstCharPtr);
    setType(*HT, B, Ty.StructPtr);

    DecompileResult R =
        decompileAndCheck(M, std::move(HT), "constchar-struct", CommonFlags);
    checkContains("C1-2 const char * == struct S * casts to const void",
                  R.C, "(const void *)arg0 == (const void *)arg1");
    checkNotContains("C1-2 const char * cast preserves const",
                     R.C, "(void *)arg0");
    checkContains("C1-2 const char * parameter keeps const",
                  R.C, "const char *arg0");
    checkNotContains("C1-2 const char * has 0 discarded-qualifiers",
                     R.ClangDiags, "-Wdiscarded-qualifiers");
    checkNotContains("C1-2 const char * has 0 cast-qual",
                     R.ClangDiags, "-Wcast-qual");
  }

  // struct S ** < void * -> both sides cast to const char *.
  {
    llvm::LLVMContext Ctx;
    llvm::Module M("cast-cmp-structpp-voidp", Ctx);
    initModule(M);
    llvm::Value *A = nullptr;
    llvm::Value *B = nullptr;
    addCmpFn(M, "cmp_lt_structpp_voidp", llvm::CmpInst::ICMP_ULT, A, B);

    auto HT = makeHT();
    HTTypes Ty(HT->HTCtx.get());
    setType(*HT, A, Ty.StructPtrPtr);
    setType(*HT, B, Ty.VoidPtr);

    DecompileResult R =
        decompileAndCheck(M, std::move(HT), "structpp-voidp", CommonFlags);
    checkContains("C1-2 struct S ** < void * casts both to const char",
                  R.C, "(const char *)arg0 < (const char *)arg1");
    checkNotContains("C1-2 struct S ** < void * has 0 compare-distinct",
                     R.ClangDiags, "-Wcompare-distinct-pointer-types");
    checkNotContains("C1-2 struct S ** < void * has 0 pointer-arith",
                     R.ClangDiags, "-Wpointer-arith");
    checkNotContains("C1-2 struct S ** < void * has 0 cast-qual",
                     R.ClangDiags, "-Wcast-qual");
  }

  // function pointer == / < data pointer -> both sides to pointer-width int.
  {
    llvm::LLVMContext Ctx;
    llvm::Module M("cast-cmp-funcptr", Ctx);
    initModule(M);
    llvm::Value *A = nullptr;
    llvm::Value *B = nullptr;
    addCmpFn(M, "cmp_eq_funcptr_char", llvm::CmpInst::ICMP_EQ, A, B);
    llvm::Value *C = nullptr;
    llvm::Value *D = nullptr;
    addCmpFn(M, "cmp_lt_funcptr_char", llvm::CmpInst::ICMP_ULT, C, D);

    auto HT = makeHT();
    HTTypes Ty(HT->HTCtx.get());
    setType(*HT, A, Ty.FnPtr);
    setType(*HT, B, Ty.CharPtr);
    setType(*HT, C, Ty.FnPtr);
    setType(*HT, D, Ty.CharPtr);

    DecompileResult R = decompileAndCheck(
        M, std::move(HT), "funcptr",
        CommonFlags + " -Wpedantic -Werror=pedantic");
    checkContains("C1-2 funcptr == data pointer casts both to unsigned long",
                  R.C, "(unsigned long)arg0 == (unsigned long)arg1");
    checkContains("C1-2 funcptr < data pointer casts both to unsigned long",
                  R.C, "(unsigned long)arg0 < (unsigned long)arg1");
    checkNotContains("C1-2 funcptr compare has 0 compare-distinct",
                     R.ClangDiags, "-Wcompare-distinct-pointer-types");
    checkNotContains("C1-2 funcptr compare avoids pedantic function pointer warning",
                     R.ClangDiags, "function pointer");
  }

  // void * == struct S * stays uncast (clang does not warn).
  {
    llvm::LLVMContext Ctx;
    llvm::Module M("cast-cmp-void-struct", Ctx);
    initModule(M);
    llvm::Value *A = nullptr;
    llvm::Value *B = nullptr;
    addCmpFn(M, "cmp_eq_void_struct", llvm::CmpInst::ICMP_EQ, A, B);

    auto HT = makeHT();
    HTTypes Ty(HT->HTCtx.get());
    setType(*HT, A, Ty.VoidPtr);
    setType(*HT, B, Ty.StructPtr);

    DecompileResult R =
        decompileAndCheck(M, std::move(HT), "void-struct", CommonFlags);
    checkContains("C1-2 void * == struct S * stays uncast",
                  R.C, "return arg0 == arg1;");
    check("C1-2 void * == struct S * adds no const void cast",
          countOccurrences(R.C, "(const void *)") == 0);
    checkNotContains("C1-2 void * == struct S * has 0 compare-distinct",
                     R.ClangDiags, "-Wcompare-distinct-pointer-types");
  }
}

} // namespace

int main() {
  Fixture F;
  check("fixture AST has no parse errors",
        F.AST != nullptr && !F.AST->getDiagnostics().hasErrorOccurred());
  if (F.AST == nullptr || F.AST->getDiagnostics().hasErrorOccurred()) {
    llvm::errs() << "cast-cmp-intmin-test: fixture parse failed\n";
    return 1;
  }

  testC11TwoStepCasts(F);
  testC11PrintFallbackCasts(F);
  testC15MinSignedLiterals(F);
  testC12Comparisons();

  llvm::errs() << "cast-cmp-intmin-test: " << Passed << " passed, " << Failed
               << " failed\n";
  return Failed == 0 ? 0 : 1;
}
