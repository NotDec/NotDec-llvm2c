// Regression tests for S20-C1-1:
//   1) SAContext::getIntrinsic lowers scalar C99 math intrinsics
//      (sqrt/round/floor/ceil/trunc/rint/fabs) to sqrtf/sqrt/sqrtl style
//      standard declarations, reuses compatible declarations, and falls back
//      to escaped generic declarations for vectors/half/bfloat/fp128,
//      x86_fp80 on non-x87 long-double targets, or conflicting existing
//      declarations without unhandled-intrinsic warnings.
//   2) ucmp/scmp/va_start/va_end/va_copy declarations are generated through
//      the generic escaped-name path, while TypeBuilder lowering diagnostics
//      and array-return/bit-width downgrade warnings remain visible.
//   3) StmtPrinter::VisitMemberExpr drops redundant parentheses only around
//      atomic/postfix bases (DeclRefExpr/MemberExpr/ArraySubscriptExpr/
//      CallExpr, optionally through ImplicitCastExpr), preserving parentheses
//      around casts/unary/binary/conditional expressions and anonymous
//      struct/union member chains.
//
// Printed fragments and generated declarations are checked with the local
// LLVM 22 clang injected through NOTDEC_TEST_CLANG_PATH.

#include "notdec-llvm2c/ASTManager.h"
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

#include <unistd.h>

#include <clang/AST/ASTContext.h>
#include <clang/AST/Decl.h>
#include <clang/AST/Expr.h>
#include <clang/AST/PrettyPrinter.h>
#include <clang/AST/RecursiveASTVisitor.h>
#include <clang/AST/Stmt.h>
#include <clang/AST/Type.h>
#include <clang/Frontend/ASTUnit.h>
#include <clang/Tooling/Tooling.h>
#include <llvm/ADT/APInt.h>
#include <llvm/ADT/StringMap.h>
#include <llvm/AsmParser/Parser.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/Intrinsics.h>
#include <llvm/IR/LLVMContext.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/PassManager.h>
#include <llvm/Support/SourceMgr.h>
#include <llvm/Support/raw_ostream.h>

namespace {

namespace llvm2c = notdec::llvm2c;

#ifndef NOTDEC_TEST_CLANG_PATH
#error "NOTDEC_TEST_CLANG_PATH must be injected by CMake (local LLVM 22 clang)"
#endif

constexpr const char *ClangPath = NOTDEC_TEST_CLANG_PATH;

int Passed = 0;
int Failed = 0;

void check(const char *What, bool Cond, const std::string &Dump = "") {
  if (Cond) {
    ++Passed;
  } else {
    ++Failed;
    llvm::errs() << "FAIL: " << What << "\n";
    if (!Dump.empty()) {
      llvm::errs() << "----- output -----\n" << Dump << "\n------------------\n";
    }
  }
}

bool contains(const std::string &Haystack, llvm::StringRef Needle) {
  return Haystack.find(Needle.str()) != std::string::npos;
}

std::string tempPath(const char *Suffix) {
  static int Counter = 0;
  return "/tmp/notdec-s20-c1-1-intrinsics-" + std::to_string(::getpid()) +
         "-" + std::to_string(Counter++) + Suffix;
}

class ScopedTempFile {
public:
  explicit ScopedTempFile(const char *Suffix) : Path(tempPath(Suffix)) {}
  ScopedTempFile(const ScopedTempFile &) = delete;
  ScopedTempFile &operator=(const ScopedTempFile &) = delete;
  ~ScopedTempFile() { std::remove(Path.c_str()); }
  const std::string &path() const { return Path; }

private:
  std::string Path;
};

bool validateLocalClang() {
  ScopedTempFile VersionLog(".clang-version.log");
  const std::string Cmd = std::string(ClangPath) + " --version > " +
                          VersionLog.path() + " 2>&1";
  const int Rc = std::system(Cmd.c_str());
  std::ifstream In(VersionLog.path());
  const std::string Output((std::istreambuf_iterator<char>(In)),
                           std::istreambuf_iterator<char>());
  if (Rc != 0 || !contains(Output, "clang version 22.1.")) {
    llvm::errs() << "s20-c1-1-intrinsics-test: expected local LLVM 22.1 "
                    "clang at "
                 << ClangPath << " (from NOTDEC_TEST_CLANG_PATH), got rc="
                 << Rc << "\n"
                 << Output << "\n";
    return false;
  }
  return true;
}

void checkClangClean(const char *What, const std::string &Code) {
  ScopedTempFile CFile(".c");
  ScopedTempFile LogFile(".clang.log");
  {
    std::ofstream Out(CFile.path());
    Out << Code;
  }
  const std::string Cmd = std::string(ClangPath) +
                          " -std=c11 -fsyntax-only -Wall -Wextra " +
                          CFile.path() + " > " + LogFile.path() + " 2>&1";
  const int Rc = std::system(Cmd.c_str());
  std::ifstream In(LogFile.path());
  const std::string Diags((std::istreambuf_iterator<char>(In)),
                          std::istreambuf_iterator<char>());
  const bool Clean =
      Rc == 0 && !contains(Diags, " error:") &&
      !contains(Diags, " warning:") &&
      !contains(Diags, "discarded-qualifiers");
  check(What, Clean, Diags);
}

// ---------------------------------------------------------------------------
// StmtPrinter member-parenthesis tests.
// ---------------------------------------------------------------------------

constexpr const char *StmtFixtureSource = R"(
struct S { int f; struct S *next; };
struct S *p;
struct S *q;
struct S *ptrs[4];
int c;
struct S *getp(void);
)";

struct StmtDeclCollector : clang::RecursiveASTVisitor<StmtDeclCollector> {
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

struct StmtFixture {
  std::error_code EC;
  llvm::raw_fd_ostream Dummy{"/dev/null", EC};
  std::shared_ptr<clang::ASTUnit> AST;
  std::shared_ptr<llvm2c::ASTManager> AM;
  clang::VarDecl *P = nullptr;
  clang::VarDecl *Q = nullptr;
  clang::VarDecl *Ptrs = nullptr;
  clang::VarDecl *Cond = nullptr;
  clang::FunctionDecl *GetP = nullptr;
  clang::RecordDecl *StructDef = nullptr;
  clang::FieldDecl *F = nullptr;
  clang::FieldDecl *Next = nullptr;
  clang::QualType StructTy;
  clang::QualType StructPtrTy;

  StmtFixture() {
    AST.reset(clang::tooling::buildASTFromCodeWithArgs(
                  StmtFixtureSource,
                  {"-target", "x86_64-unknown-linux-gnu", "-std=c11"},
                  "s20-c1-1-stmt-fixture.c")
                  .release());
    AM = std::make_shared<llvm2c::ASTManager>(Dummy, AST);
    StmtDeclCollector Collector;
    Collector.TraverseDecl(AST->getASTContext().getTranslationUnitDecl());
    P = Collector.Vars.lookup("p");
    Q = Collector.Vars.lookup("q");
    Ptrs = Collector.Vars.lookup("ptrs");
    Cond = Collector.Vars.lookup("c");
    GetP = Collector.Funcs.lookup("getp");
    if (P != nullptr) {
      StructPtrTy = P->getType();
      StructTy = StructPtrTy->getPointeeType();
    }
    for (clang::Decl *D : AST->getASTContext().getTranslationUnitDecl()->decls()) {
      auto *RD = llvm::dyn_cast<clang::RecordDecl>(D);
      if (RD != nullptr && RD->getName() == "S" && RD->getDefinition() != nullptr) {
        StructDef = RD->getDefinition();
        break;
      }
    }
    if (StructDef != nullptr) {
      for (clang::FieldDecl *FD : StructDef->fields()) {
        if (FD->getName() == "f") {
          F = FD;
        } else if (FD->getName() == "next") {
          Next = FD;
        }
      }
    }
  }

  clang::ASTContext &Ctx() { return AM->getASTContext(); }
  clang::SourceLocation Loc() { return clang::SourceLocation(); }

  clang::DeclRefExpr *ref(clang::ValueDecl *D) {
    return clang::DeclRefExpr::Create(
        Ctx(), clang::NestedNameSpecifierLoc(), Loc(), D,
        /*RefersToEnclosingVariableOrCapture=*/false, Loc(),
        D->getType().getNonReferenceType(), clang::VK_LValue);
  }

  clang::IntegerLiteral *intLit(clang::QualType Ty, uint64_t Value) {
    return clang::IntegerLiteral::Create(
        Ctx(), llvm::APInt(Ctx().getIntWidth(Ty), Value), Ty, Loc());
  }

  clang::ParenExpr *paren(clang::Expr *E) {
    return new (Ctx()) clang::ParenExpr(Loc(), Loc(), E);
  }

  clang::ImplicitCastExpr *implicitCast(clang::QualType Ty, clang::Expr *Sub,
                                        clang::CastKind CK) {
    return clang::ImplicitCastExpr::Create(
        Ctx(), Ty, CK, Sub, nullptr, clang::VK_PRValue,
        clang::FPOptionsOverride());
  }

  clang::CStyleCastExpr *cast(clang::QualType To, clang::Expr *Sub) {
    return clang::CStyleCastExpr::Create(
        Ctx(), To, clang::VK_PRValue, clang::CK_BitCast, Sub, nullptr,
        clang::FPOptionsOverride(), Ctx().getTrivialTypeSourceInfo(To), Loc(),
        Loc());
  }

  clang::MemberExpr *member(clang::Expr *Base, clang::FieldDecl *FD,
                            bool IsArrow) {
    return clang::MemberExpr::Create(
        Ctx(), Base, IsArrow, Loc(), clang::NestedNameSpecifierLoc(), Loc(),
        FD, clang::DeclAccessPair::make(FD, FD->getAccess()),
        clang::DeclarationNameInfo(FD->getDeclName(), Loc()), nullptr,
        FD->getType(), clang::VK_LValue, clang::OK_Ordinary, clang::NOUR_None);
  }

  clang::UnaryOperator *addrOf(clang::Expr *E) {
    return clang::UnaryOperator::Create(
        Ctx(), E, clang::UO_AddrOf, Ctx().getPointerType(Ctx().IntTy),
        clang::VK_PRValue, clang::OK_Ordinary, Loc(), /*CanOverflow=*/false,
        clang::FPOptionsOverride());
  }

  std::string printExpr(clang::Expr *E) {
    std::string Str;
    llvm::raw_string_ostream OS(Str);
    llvm2c::StmtPrinter P(OS, nullptr, Ctx().getPrintingPolicy(), 0, "",
                          &Ctx());
    P.PrintExpr(E);
    OS.flush();
    return Str;
  }
};

void testMemberParens() {
  StmtFixture F;
  check("stmt fixture collected declarations",
        F.P != nullptr && F.Q != nullptr && F.Ptrs != nullptr &&
            F.Cond != nullptr && F.GetP != nullptr && F.F != nullptr &&
            F.Next != nullptr && !F.StructTy.isNull());
  if (F.P == nullptr || F.Q == nullptr || F.Ptrs == nullptr ||
      F.Cond == nullptr || F.GetP == nullptr || F.F == nullptr ||
      F.Next == nullptr || F.StructTy.isNull()) {
    return;
  }
  clang::ASTContext &Ctx = F.Ctx();

  auto *PlainRef = F.ref(F.P);
  // Positive: (p)->f -> p->f
  auto *ParenDeclRef = F.member(F.paren(PlainRef), F.F, /*IsArrow=*/true);
  const std::string ParenDeclRefText = F.printExpr(ParenDeclRef);
  check("(p)->f printed as p->f", ParenDeclRefText == "p->f",
        ParenDeclRefText);

  // Positive: &(p)->f -> &p->f
  auto *AddrParen = F.addrOf(ParenDeclRef);
  const std::string AddrParenText = F.printExpr(AddrParen);
  check("&(p)->f printed as &p->f", AddrParenText == "&p->f", AddrParenText);

  // Positive: ((p))->f -> p->f
  auto *DoubleParen = F.member(F.paren(F.paren(F.ref(F.P))), F.F,
                               /*IsArrow=*/true);
  const std::string DoubleParenText = F.printExpr(DoubleParen);
  check("((p))->f printed as p->f", DoubleParenText == "p->f",
        DoubleParenText);

  // Positive: ParenExpr(ImplicitCastExpr(DeclRefExpr)) -> p->f
  auto *ImplicitParen = F.member(
      F.paren(F.implicitCast(F.StructPtrTy, F.ref(F.P),
                             clang::CK_LValueToRValue)),
      F.F, /*IsArrow=*/true);
  const std::string ImplicitParenText = F.printExpr(ImplicitParen);
  check("ParenExpr(ImplicitCastExpr(DeclRefExpr)) -> p->f",
        ImplicitParenText == "p->f", ImplicitParenText);

  // Positive: ParenExpr(MemberExpr) -> p->next->f
  auto *InnerMember = F.member(F.ref(F.P), F.Next, /*IsArrow=*/true);
  auto *ParenMember = F.member(F.paren(InnerMember), F.F, /*IsArrow=*/true);
  const std::string ParenMemberText = F.printExpr(ParenMember);
  check("(p->next)->f printed as p->next->f",
        ParenMemberText == "p->next->f", ParenMemberText);

  // Positive: ParenExpr(ArraySubscriptExpr) -> ptrs[0]->f
  auto *Index = F.intLit(Ctx.IntTy, 0);
  auto *Subscript = new (Ctx) clang::ArraySubscriptExpr(
      F.ref(F.Ptrs), Index, F.StructPtrTy, clang::VK_LValue,
      clang::OK_Ordinary, F.Loc());
  auto *ParenSubscript = F.member(F.paren(Subscript), F.F, /*IsArrow=*/true);
  const std::string ParenSubscriptText = F.printExpr(ParenSubscript);
  check("(ptrs[0])->f printed as ptrs[0]->f",
        ParenSubscriptText == "ptrs[0]->f", ParenSubscriptText);

  // Positive: ParenExpr(CallExpr) -> getp()->f
  auto *Call = clang::CallExpr::Create(
      Ctx, F.ref(F.GetP), {}, F.GetP->getReturnType(), clang::VK_PRValue,
      F.Loc(), clang::FPOptionsOverride());
  auto *ParenCall = F.member(F.paren(Call), F.F, /*IsArrow=*/true);
  const std::string ParenCallText = F.printExpr(ParenCall);
  check("(getp())->f printed as getp()->f",
        ParenCallText == "getp()->f", ParenCallText);

  // Negative: ((struct S *)p)->f keeps its parentheses.
  auto *CastBase = F.member(F.paren(F.cast(F.StructPtrTy, F.ref(F.P))), F.F,
                            /*IsArrow=*/true);
  const std::string CastBaseText = F.printExpr(CastBase);
  check("((struct S *)p)->f keeps cast parens",
        CastBaseText == "((struct S *)p)->f", CastBaseText);

  // Negative: (*p).f keeps its parentheses.
  auto *Deref = llvm2c::createUnaryOperator(
      Ctx, F.ref(F.P), clang::UO_Deref, F.StructTy, clang::VK_LValue);
  auto *DerefBase = F.member(F.paren(Deref), F.F, /*IsArrow=*/false);
  const std::string DerefBaseText = F.printExpr(DerefBase);
  check("(*p).f keeps deref parens", DerefBaseText == "(*p).f",
        DerefBaseText);

  // Negative: (p + 1)->f keeps binary operator parentheses.
  auto *PtrArith = llvm2c::createBinaryOperator(
      Ctx, F.ref(F.P), F.intLit(Ctx.IntTy, 1), clang::BO_Add, F.StructPtrTy,
      clang::VK_PRValue);
  auto *BinaryBase = F.member(F.paren(PtrArith), F.F, /*IsArrow=*/true);
  const std::string BinaryBaseText = F.printExpr(BinaryBase);
  check("(p + 1)->f keeps binary parens",
        BinaryBaseText == "(p + 1)->f", BinaryBaseText);

  // Negative: (c ? p : q)->f keeps conditional parentheses.
  auto *Cond = llvm2c::createConditionalOperator(
      Ctx, F.ref(F.Cond), F.ref(F.P), F.ref(F.Q), F.StructPtrTy,
      clang::VK_PRValue);
  auto *CondBase = F.member(F.paren(Cond), F.F, /*IsArrow=*/true);
  const std::string CondBaseText = F.printExpr(CondBase);
  check("(c ? p : q)->f keeps conditional parens",
        CondBaseText == "(c ? p : q)->f", CondBaseText);

  // Negative: GNU binary conditional keeps its parentheses too.
  auto *Common = F.ref(F.P);
  auto *Opaque = new (Ctx) clang::OpaqueValueExpr(
      F.Loc(), F.StructPtrTy, clang::VK_PRValue, clang::OK_Ordinary, Common);
  auto *BinaryCond = new (Ctx) clang::BinaryConditionalOperator(
      Common, Opaque, F.ref(F.Cond), F.ref(F.P), F.ref(F.Q), F.Loc(),
      F.Loc(), F.StructPtrTy, clang::VK_PRValue, clang::OK_Ordinary);
  auto *BinaryCondBase = F.member(F.paren(BinaryCond), F.F, /*IsArrow=*/true);
  const std::string BinaryCondBaseText = F.printExpr(BinaryCondBase);
  check("(p ?: q)->f keeps binary-conditional parens",
        BinaryCondBaseText.size() >= 2 && BinaryCondBaseText.front() == '(' &&
            BinaryCondBaseText.find(")->f") != std::string::npos,
        BinaryCondBaseText);

  // Negative: literal base keeps parentheses (print-only; not type-valid C).
  auto *LiteralBase = F.member(F.paren(F.intLit(Ctx.IntTy, 1)), F.F,
                               /*IsArrow=*/true);
  const std::string LiteralBaseText = F.printExpr(LiteralBase);
  check("(1)->f keeps literal parens", LiteralBaseText == "(1)->f",
        LiteralBaseText);

  // All type-valid positive and negative expressions compile cleanly.
  std::string Code =
      "struct S { int f; struct S *next; };\n"
      "struct S *p;\n"
      "struct S *q;\n"
      "struct S *ptrs[4];\n"
      "int c;\n"
      "struct S *getp(void);\n"
      "int test_positive(void) {\n"
      "  int r = 0;\n"
      "  r += " + ParenDeclRefText + ";\n"
      "  r += *" + AddrParenText + ";\n"
      "  r += " + DoubleParenText + ";\n"
      "  r += " + ImplicitParenText + ";\n"
      "  r += " + ParenMemberText + ";\n"
      "  r += " + ParenSubscriptText + ";\n"
      "  r += " + ParenCallText + ";\n"
      "  return r;\n"
      "}\n"
      "int test_negative(void) {\n"
      "  int r = 0;\n"
      "  r += " + CastBaseText + ";\n"
      "  r += " + DerefBaseText + ";\n"
      "  r += " + BinaryBaseText + ";\n"
      "  r += " + CondBaseText + ";\n"
      "  return r;\n"
      "}\n";
  checkClangClean("printed member expressions pass clang -Wall -Wextra", Code);
}

constexpr const char *AnonSource = R"(
struct Anon {
  union {
    struct { int x; };
    int y;
  };
};
struct Anon *ap;
int test_anon(void) { return ap->x; }
)";

struct AnonCollector : clang::RecursiveASTVisitor<AnonCollector> {
  clang::MemberExpr *XMember = nullptr;
  bool VisitMemberExpr(clang::MemberExpr *E) {
    if (XMember == nullptr &&
        E->getMemberNameInfo().getName().getAsString() == "x") {
      XMember = E;
    }
    return true;
  }
};

void testAnonymousMemberChain() {
  std::error_code EC;
  llvm::raw_fd_ostream Dummy{"/dev/null", EC};
  std::shared_ptr<clang::ASTUnit> AST(
      clang::tooling::buildASTFromCodeWithArgs(
          AnonSource,
          {"-target", "x86_64-unknown-linux-gnu", "-std=c11"},
          "s20-c1-1-anon-fixture.c")
          .release());
  check("anon fixture parsed", AST != nullptr);
  if (!AST) {
    return;
  }
  AnonCollector Collector;
  Collector.TraverseDecl(AST->getASTContext().getTranslationUnitDecl());
  check("anon fixture collected x member chain",
        Collector.XMember != nullptr &&
            Collector.XMember->getBase() != nullptr);
  if (Collector.XMember == nullptr) {
    return;
  }
  clang::ASTContext &Ctx = AST->getASTContext();
  auto Print = [&](clang::Expr *E) {
    std::string Str;
    llvm::raw_string_ostream OS(Str);
    llvm2c::StmtPrinter P(OS, nullptr, Ctx.getPrintingPolicy(), 0, "", &Ctx);
    P.PrintExpr(E);
    OS.flush();
    return Str;
  };

  const std::string RealText = Print(Collector.XMember);
  check("anonymous struct/union chain prints ap->x",
        RealText == "ap->x", RealText);
  check("anonymous chain has no doubled member separators",
        !contains(RealText, "..") && !contains(RealText, "->->") &&
            !contains(RealText, "(ap->)"),
        RealText);

  // Wrap an anonymous parent member in ParenExpr: unwrapping must still see
  // the anonymous FieldDecl so no extra `.`/`->` is emitted.
  auto *ParenBase = new (Ctx)
      clang::ParenExpr(clang::SourceLocation(), clang::SourceLocation(),
                       Collector.XMember->getBase());
  auto *ParenChain = clang::MemberExpr::Create(
      Ctx, ParenBase, Collector.XMember->isArrow(),
      clang::SourceLocation(), clang::NestedNameSpecifierLoc(),
      clang::SourceLocation(),
      llvm::cast<clang::FieldDecl>(Collector.XMember->getMemberDecl()),
      clang::DeclAccessPair::make(
          llvm::cast<clang::FieldDecl>(Collector.XMember->getMemberDecl()),
          llvm::cast<clang::FieldDecl>(Collector.XMember->getMemberDecl())
              ->getAccess()),
      clang::DeclarationNameInfo(
          llvm::cast<clang::FieldDecl>(Collector.XMember->getMemberDecl())
              ->getDeclName(),
                                 clang::SourceLocation()),
      nullptr, Collector.XMember->getType(), clang::VK_LValue,
      clang::OK_Ordinary, clang::NOUR_None);
  const std::string ParenChainText = Print(ParenChain);
  check("parenthesized anonymous chain prints ap->x",
        ParenChainText == "ap->x", ParenChainText);

  std::string Code =
      "struct Anon {\n"
      "  union {\n"
      "    struct { int x; };\n"
      "    int y;\n"
      "  };\n"
      "};\n"
      "struct Anon *ap;\n"
      "int test_anon(void) {\n"
      "  return " + RealText + " + " + ParenChainText + ";\n"
      "}\n";
  checkClangClean("anonymous struct/union member chain passes clang",
                  Code);
}

// ---------------------------------------------------------------------------
// SAContext::getIntrinsic direct tests.
// ---------------------------------------------------------------------------

constexpr const char *IRPrefix = R"(
target datalayout = "e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-f80:128-n8:16:32:64-S128"
target triple = "x86_64-unknown-linux-gnu"
)";

struct IntrinsicFixture {
  std::error_code EC;
  llvm::raw_fd_ostream Dummy{"/dev/null", EC};
  std::shared_ptr<clang::ASTUnit> AST;
  std::shared_ptr<llvm2c::ASTManager> AM;
  llvm::LLVMContext Ctx;
  std::unique_ptr<llvm::Module> M;
  llvm::ModuleAnalysisManager MAM;
  llvm2c::CodegenDiagnostics Diags;
  llvm2c::Options Opts;
  std::unique_ptr<llvm2c::SAContext> SCtx;

  IntrinsicFixture(const std::string &IR, const char *Name,
                   llvm::StringRef TargetTriple = "x86_64-unknown-linux-gnu") {
    AST.reset(llvm2c::buildAST((std::string(Name) + ".c").c_str(),
                               TargetTriple)
                  .release());
    AM = std::make_shared<llvm2c::ASTManager>(Dummy, AST);
    llvm::SMDiagnostic Err;
    M = llvm::parseAssemblyString(IR, Err, Ctx);
    if (!M) {
      std::string Msg;
      llvm::raw_string_ostream OS(Msg);
      Err.print(Name, OS);
      OS.flush();
      llvm::errs() << "Failed to parse IR fixture " << Name << ":\n" << Msg;
      return;
    }
    SCtx = std::make_unique<llvm2c::SAContext>(*M, MAM, AM, Opts, nullptr,
                                               Diags);
  }

  bool ok() const { return M != nullptr && SCtx != nullptr; }
  llvm::Function *func(llvm::StringRef Name) {
    return M ? M->getFunction(Name) : nullptr;
  }
  clang::ASTContext &ClangCtx() { return AM->getASTContext(); }

  clang::FunctionDecl *addDecl(const char *Name, clang::QualType RetTy,
                               llvm::ArrayRef<clang::QualType> ParamTys,
                               bool Variadic = false) {
    llvm::SmallVector<const char *, 4> ParamNames;
    for (unsigned I = 0; I < ParamTys.size(); ++I) {
      ParamNames.push_back(I == 0 ? "x" : "y");
    }
    auto *TUD = AM->getFunctionDeclarations();
    clang::FunctionDecl *FD = SCtx->createFunctionDecl(
        TUD, Name, ParamNames, ParamTys, RetTy, Variadic);
    TUD->addDecl(FD);
    return FD;
  }

  unsigned declCount(const char *Name) {
    unsigned Count = 0;
    for (clang::Decl *D : AM->getFunctionDeclarations()->decls()) {
      if (auto *FD = llvm::dyn_cast<clang::FunctionDecl>(D)) {
        if (FD->getName() == Name) {
          ++Count;
        }
      }
    }
    return Count;
  }

  unsigned warningCount() {
    return static_cast<unsigned>(
        Diags.count(llvm2c::CodegenDiagnostics::Severity::Warning));
  }

  bool hasDiagnostic(llvm::StringRef MessageNeedle,
                     llvm::StringRef ExampleNeedle = "") {
    for (const auto &Entry : Diags.entries()) {
      if (Entry.Message.find(MessageNeedle.str()) == std::string::npos) {
        continue;
      }
      if (ExampleNeedle.empty() ||
          Entry.Example.find(ExampleNeedle.str()) != std::string::npos) {
        return true;
      }
    }
    return false;
  }

  bool hasUnhandledOrError() {
    if (Diags.hasErrors()) {
      return true;
    }
    for (const auto &Entry : Diags.entries()) {
      if (Entry.Message.find("unhandled intrinsic") != std::string::npos) {
        return true;
      }
    }
    return false;
  }
};

void testScalarMathIntrinsics() {
  const char *Ops[] = {"sqrt", "fabs", "round", "floor",
                       "ceil", "trunc", "rint"};
  const char *CBase[] = {"sqrt", "fabs", "round", "floor",
                         "ceil", "trunc", "rint"};
  const char *Suffixes[] = {"f32", "f64", "f80"};
  const char *IRTypes[] = {"float", "double", "x86_fp80"};
  const char *CSuffix[] = {"f", "", "l"};
  std::string IR = IRPrefix;
  for (unsigned Op = 0; Op < 7; ++Op) {
    for (unsigned Ty = 0; Ty < 3; ++Ty) {
      IR += "declare " + std::string(IRTypes[Ty]) + " @llvm." +
            Ops[Op] + "." + Suffixes[Ty] + "(" + IRTypes[Ty] + ")\n";
    }
  }
  IntrinsicFixture F(IR, "s20-math");
  check("math intrinsic fixture parsed", F.ok());
  if (!F.ok()) {
    return;
  }
  auto &Ctx = F.ClangCtx();
  clang::QualType ExpectedTys[] = {Ctx.FloatTy, Ctx.DoubleTy,
                                   Ctx.LongDoubleTy};
  for (unsigned Op = 0; Op < 7; ++Op) {
    for (unsigned Ty = 0; Ty < 3; ++Ty) {
      const std::string IntrinsicName =
          std::string("llvm.") + Ops[Op] + "." + Suffixes[Ty];
      const std::string CName =
          std::string(CBase[Op]) + CSuffix[Ty];
      llvm::Function *Fn = F.func(IntrinsicName);
      check((IntrinsicName + " exists").c_str(), Fn != nullptr);
      if (Fn == nullptr) {
        continue;
      }
      clang::FunctionDecl *FD = F.SCtx->getIntrinsic(*Fn);
      check((CName + " decl non-null").c_str(), FD != nullptr);
      if (FD == nullptr) {
        continue;
      }
      const std::string Label = IntrinsicName + " -> " + CName;
      check((Label + ": name").c_str(), FD->getName() == CName,
            FD->getNameAsString());
      check((Label + ": one non-variadic param").c_str(),
            !FD->isVariadic() && FD->getNumParams() == 1);
      check((Label + ": return type").c_str(),
            Ctx.hasSameUnqualifiedType(FD->getReturnType(),
                                       ExpectedTys[Ty]));
      if (FD->getNumParams() == 1) {
        check((Label + ": param type").c_str(),
              Ctx.hasSameUnqualifiedType(FD->getParamDecl(0)->getType(),
                                         ExpectedTys[Ty]));
      }
      check((Label + ": registered in TUD").c_str(),
            F.AM->getFuncDeclaration(CName.c_str()) == FD);
      check((Label + ": idempotent").c_str(),
            F.SCtx->getIntrinsic(*Fn) == FD);
      check((Label + ": single declaration").c_str(),
            F.declCount(CName.c_str()) == 1);
    }
  }
  check("fabs f32 uses fabsf not fabs", F.declCount("fabsf") == 1);
  check("fabs f64 uses fabs", F.declCount("fabs") == 1);
  check("fabs f80 uses fabsl", F.declCount("fabsl") == 1);
  check("math scalar fixture has no escaped llvm_ names",
        F.declCount("llvm_sqrt_f32") == 0 &&
            F.declCount("llvm_sqrt_f64") == 0 &&
            F.declCount("llvm_sqrt_f80") == 0 &&
            F.declCount("llvm_fabs_f32") == 0 &&
            F.declCount("llvm_round_f64") == 0);
  check("math scalar fixture emits zero diagnostics warnings",
        F.warningCount() == 0 && !F.hasUnhandledOrError());
}

void testFallbackIntrinsics() {
  std::string IR = std::string(IRPrefix) +
      R"(
declare <4 x float> @llvm.sqrt.v4f32(<4 x float>)
declare <4 x float> @llvm.fabs.v4f32(<4 x float>)
declare <2 x double> @llvm.round.v2f64(<2 x double>)
declare half @llvm.sqrt.f16(half)
declare bfloat @llvm.fabs.bf16(bfloat)
declare fp128 @llvm.sqrt.f128(fp128)
)";
  IntrinsicFixture F(IR, "s20-fallback");
  check("fallback intrinsic fixture parsed", F.ok());
  if (!F.ok()) {
    return;
  }
  struct Case {
    const char *Intrinsic;
    const char *Expected;
    unsigned Params;
  };
  const Case Cases[] = {
      {"llvm.sqrt.v4f32", "llvm_sqrt_v4f32", 1},
      {"llvm.fabs.v4f32", "llvm_fabs_v4f32", 1},
      {"llvm.round.v2f64", "llvm_round_v2f64", 1},
      {"llvm.sqrt.f16", "llvm_sqrt_f16", 1},
      {"llvm.fabs.bf16", "llvm_fabs_bf16", 1},
      {"llvm.sqrt.f128", "llvm_sqrt_f128", 1},
  };
  for (const Case &C : Cases) {
    llvm::Function *Fn = F.func(C.Intrinsic);
    check((std::string(C.Intrinsic) + " exists").c_str(), Fn != nullptr);
    if (Fn == nullptr) {
      continue;
    }
    clang::FunctionDecl *FD = F.SCtx->getIntrinsic(*Fn);
    check((std::string(C.Expected) + " decl non-null").c_str(),
          FD != nullptr);
    if (FD == nullptr) {
      continue;
    }
    const std::string Label = std::string(C.Intrinsic) + " -> " + C.Expected;
    check((Label + ": escaped name").c_str(), FD->getName() == C.Expected,
          FD->getNameAsString());
    check((Label + ": param count").c_str(),
          !FD->isVariadic() && FD->getNumParams() == C.Params);
    check((Label + ": idempotent").c_str(),
          F.SCtx->getIntrinsic(*Fn) == FD);
    check((Label + ": single declaration").c_str(),
          F.declCount(C.Expected) == 1);
  }
  check("vector/half/bf16/fp128 did not create standard math decls",
        F.declCount("sqrtf") == 0 && F.declCount("sqrt") == 0 &&
            F.declCount("sqrtl") == 0 && F.declCount("fabsf") == 0 &&
            F.declCount("fabs") == 0 && F.declCount("fabsl") == 0 &&
            F.declCount("roundf") == 0 && F.declCount("round") == 0 &&
            F.declCount("roundl") == 0);
  check("fallback fixture reports TypeBuilder byte-blob degradation",
        F.hasDiagnostic("unsupported IR type lowered to an opaque byte blob"));
  check("fallback fixture reports array-return downgrade",
        F.hasDiagnostic(
            "function return type cannot be expressed in C; using void*"));
  check("fallback fixture has no unhandled intrinsic diagnostics",
        !F.hasDiagnostic("unhandled intrinsic declared from its IR signature") &&
            !F.hasUnhandledOrError());
}

void testGeneralIntrinsicDeclarations() {
  std::string IR = std::string(IRPrefix) +
      R"(
declare i32 @llvm.ucmp.i32.i64(i64, i64)
declare i32 @llvm.scmp.i32.i64(i64, i64)
declare void @llvm.va_start.p0(ptr)
declare void @llvm.va_end.p0(ptr)
declare void @llvm.va_copy.p0(ptr, ptr)
)";
  IntrinsicFixture F(IR, "s20-general");
  check("general intrinsic fixture parsed", F.ok());
  if (!F.ok()) {
    return;
  }
  struct Case {
    const char *Intrinsic;
    const char *Expected;
    unsigned Params;
    bool ReturnsVoid;
  };
  const Case Cases[] = {
      {"llvm.ucmp.i32.i64", "llvm_ucmp_i32_i64", 2, false},
      {"llvm.scmp.i32.i64", "llvm_scmp_i32_i64", 2, false},
      {"llvm.va_start.p0", "llvm_va_start_p0", 1, true},
      {"llvm.va_end.p0", "llvm_va_end_p0", 1, true},
      {"llvm.va_copy.p0", "llvm_va_copy_p0", 2, true},
  };
  for (const Case &C : Cases) {
    llvm::Function *Fn = F.func(C.Intrinsic);
    check((std::string(C.Intrinsic) + " exists").c_str(), Fn != nullptr);
    if (Fn == nullptr) {
      continue;
    }
    clang::FunctionDecl *FD = F.SCtx->getIntrinsic(*Fn);
    check((std::string(C.Expected) + " decl non-null").c_str(),
          FD != nullptr);
    if (FD == nullptr) {
      continue;
    }
    const std::string Label = std::string(C.Intrinsic) + " -> " + C.Expected;
    check((Label + ": escaped name").c_str(), FD->getName() == C.Expected,
          FD->getNameAsString());
    check((Label + ": params").c_str(),
          !FD->isVariadic() && FD->getNumParams() == C.Params);
    check((Label + ": return kind").c_str(),
          C.ReturnsVoid
              ? FD->getReturnType()->isVoidType()
              : F.ClangCtx().hasSameUnqualifiedType(FD->getReturnType(),
                                                    F.ClangCtx().IntTy));
    check((Label + ": idempotent").c_str(),
          F.SCtx->getIntrinsic(*Fn) == FD);
    check((Label + ": single declaration").c_str(),
          F.declCount(C.Expected) == 1);
  }
  check("general intrinsic fixture emits zero diagnostics warnings",
        F.warningCount() == 0 && !F.hasUnhandledOrError());
  check("general intrinsic fixture has no unhandled intrinsic diagnostics",
        !F.hasDiagnostic("unhandled intrinsic declared from its IR signature"));
}

void testNonX87Fp80MathFallback() {
  struct TargetCase {
    const char *Triple;
    const char *DataLayout;
  };
  const TargetCase Targets[] = {
      {"wasm32-unknown-wasi",
       "e-m:e-p:32:32-p10:8:8-p20:8:8-i64:64-i128:128-n32:64-S128-ni:1:10:20"},
      {"aarch64-unknown-linux-gnu",
       "e-m:e-p270:32:32-p271:32:32-p272:64:64-i8:8:32-i16:16:32-i64:64-"
       "i128:128-n32:64-S128-Fn32"},
      {"x86_64-pc-windows-msvc",
       "e-m:w-p270:32:32-p271:32:32-p272:64:64-i64:64-i128:128-f80:128-"
       "n8:16:32:64-S128"},
  };
  for (const TargetCase &TC : Targets) {
    std::string IR = "target datalayout = \"";
    IR += TC.DataLayout;
    IR += "\"\ntarget triple = \"";
    IR += TC.Triple;
    IR += "\"\ndeclare x86_fp80 @llvm.sqrt.f80(x86_fp80)\n";
    const std::string Name = std::string("s20-non-x87-") + TC.Triple;
    IntrinsicFixture F(IR, Name.c_str(), TC.Triple);
    check((Name + " fixture parsed").c_str(), F.ok());
    if (!F.ok()) {
      continue;
    }
    llvm::Function *Fn = F.func("llvm.sqrt.f80");
    check((Name + " intrinsic exists").c_str(), Fn != nullptr);
    if (Fn == nullptr) {
      continue;
    }
    clang::FunctionDecl *FD = F.SCtx->getIntrinsic(*Fn);
    check((Name + " escaped decl non-null").c_str(), FD != nullptr);
    if (FD == nullptr) {
      continue;
    }
    check((Name + " uses escaped llvm_sqrt_f80").c_str(),
          FD->getName() == "llvm_sqrt_f80", FD->getNameAsString());
    check((Name + " has one non-variadic param").c_str(),
          !FD->isVariadic() && FD->getNumParams() == 1);
    check((Name + " registers escaped declaration").c_str(),
          F.AM->getFuncDeclaration("llvm_sqrt_f80") == FD);
    check((Name + " does not declare sqrtl").c_str(),
          F.declCount("sqrtl") == 0);
    check((Name + " does not declare sqrtf or sqrt").c_str(),
          F.declCount("sqrtf") == 0 && F.declCount("sqrt") == 0);
    check((Name + " idempotent").c_str(),
          F.SCtx->getIntrinsic(*Fn) == FD);
    check((Name + " single escaped declaration").c_str(),
          F.declCount("llvm_sqrt_f80") == 1);
    check((Name + " has no unhandled intrinsic diagnostics").c_str(),
          !F.hasDiagnostic(
              "unhandled intrinsic declared from its IR signature") &&
              !F.hasUnhandledOrError());
  }
}

void testI100UcmpFallback() {
  std::string IR = std::string(IRPrefix) +
      R"(
declare i100 @llvm.ucmp.i100.i64(i64, i64)
)";
  IntrinsicFixture F(IR, "s20-i100");
  check("i100 fixture parsed", F.ok());
  if (!F.ok()) {
    return;
  }
  llvm::Function *Fn = F.func("llvm.ucmp.i100.i64");
  check("i100 intrinsic exists", Fn != nullptr);
  if (Fn == nullptr) {
    return;
  }
  clang::FunctionDecl *FD = F.SCtx->getIntrinsic(*Fn);
  check("i100 escaped decl non-null", FD != nullptr);
  if (FD == nullptr) {
    return;
  }
  check("i100 uses escaped llvm_ucmp_i100_i64",
        FD->getName() == "llvm_ucmp_i100_i64", FD->getNameAsString());
  check("i100 has two non-variadic params",
        !FD->isVariadic() && FD->getNumParams() == 2);
  check("i100 registers escaped declaration",
        F.AM->getFuncDeclaration("llvm_ucmp_i100_i64") == FD);
  check("i100 keeps TypeBuilder bit-width diagnostic",
        F.hasDiagnostic("no exact integer type for this bit width", "i100"));
  check("i100 has no unhandled intrinsic diagnostics",
        !F.hasDiagnostic("unhandled intrinsic declared from its IR signature") &&
            !F.hasUnhandledOrError());
  check("i100 idempotent", F.SCtx->getIntrinsic(*Fn) == FD);
  check("i100 single escaped declaration",
        F.declCount("llvm_ucmp_i100_i64") == 1);
}

void testCompatibleMathReuse() {
  std::string IR = std::string(IRPrefix) +
      R"(
declare float @sqrtf(float)
declare float @llvm.sqrt.f32(float)
)";
  IntrinsicFixture F(IR, "s20-reuse");
  check("compatible reuse fixture parsed", F.ok());
  if (!F.ok()) {
    return;
  }
  auto &Ctx = F.ClangCtx();
  clang::QualType FloatTy = Ctx.FloatTy;
  clang::QualType Params[] = {FloatTy};
  clang::FunctionDecl *Existing =
      F.addDecl("sqrtf", FloatTy, Params, /*Variadic=*/false);
  llvm::Function *Fn = F.func("llvm.sqrt.f32");
  check("compatible reuse intrinsic exists", Fn != nullptr);
  if (Fn == nullptr) {
    return;
  }
  clang::FunctionDecl *FD = F.SCtx->getIntrinsic(*Fn);
  check("compatible sqrtf declaration reused", FD == Existing);
  check("compatible reuse adds no escaped declaration",
        F.declCount("llvm_sqrt_f32") == 0);
  check("compatible reuse keeps one sqrtf declaration",
        F.declCount("sqrtf") == 1);
  check("compatible reuse emits zero diagnostics warnings",
        F.warningCount() == 0 && !F.hasUnhandledOrError());
}

void testConflictingMathFallback() {
  const std::string BaseIR = std::string(IRPrefix) +
      R"(
declare float @llvm.sqrt.f32(float)
)";
  // Wrong return/param type.
  {
    IntrinsicFixture F(BaseIR, "s20-conflict-type");
    check("conflict-type fixture parsed", F.ok());
    if (F.ok()) {
      auto &Ctx = F.ClangCtx();
      clang::QualType Params[] = {Ctx.IntTy};
      clang::FunctionDecl *Existing =
          F.addDecl("sqrtf", Ctx.IntTy, Params, /*Variadic=*/false);
      llvm::Function *Fn = F.func("llvm.sqrt.f32");
      clang::FunctionDecl *FD =
          Fn != nullptr ? F.SCtx->getIntrinsic(*Fn) : nullptr;
      check("conflict type: escaped fallback decl",
            FD != nullptr && FD->getName() == "llvm_sqrt_f32" && FD != Existing,
            FD != nullptr ? FD->getNameAsString() : "");
      check("conflict type: fallback signature",
            FD != nullptr && !FD->isVariadic() && FD->getNumParams() == 1 &&
                Ctx.hasSameUnqualifiedType(FD->getReturnType(), Ctx.FloatTy) &&
                Ctx.hasSameUnqualifiedType(
                    FD->getParamDecl(0)->getType(), Ctx.FloatTy));
      check("conflict type: idempotent",
            Fn != nullptr && FD != nullptr &&
                F.SCtx->getIntrinsic(*Fn) == FD);
      check("conflict type: zero warnings",
            F.warningCount() == 0 && !F.hasUnhandledOrError());
      check("conflict type: single escaped decl",
            F.declCount("llvm_sqrt_f32") == 1);
    }
  }
  // Wrong arity.
  {
    IntrinsicFixture F(BaseIR, "s20-conflict-arity");
    check("conflict-arity fixture parsed", F.ok());
    if (F.ok()) {
      auto &Ctx = F.ClangCtx();
      clang::QualType Params[] = {Ctx.FloatTy, Ctx.FloatTy};
      F.addDecl("sqrtf", Ctx.FloatTy, Params, /*Variadic=*/false);
      llvm::Function *Fn = F.func("llvm.sqrt.f32");
      clang::FunctionDecl *FD =
          Fn != nullptr ? F.SCtx->getIntrinsic(*Fn) : nullptr;
      check("conflict arity: escaped fallback decl",
            FD != nullptr && FD->getName() == "llvm_sqrt_f32");
      check("conflict arity: zero warnings",
            F.warningCount() == 0 && !F.hasUnhandledOrError());
    }
  }
  // Variadic existing declaration.
  {
    IntrinsicFixture F(BaseIR, "s20-conflict-vararg");
    check("conflict-vararg fixture parsed", F.ok());
    if (F.ok()) {
      auto &Ctx = F.ClangCtx();
      clang::QualType Params[] = {Ctx.FloatTy};
      F.addDecl("sqrtf", Ctx.FloatTy, Params, /*Variadic=*/true);
      llvm::Function *Fn = F.func("llvm.sqrt.f32");
      clang::FunctionDecl *FD =
          Fn != nullptr ? F.SCtx->getIntrinsic(*Fn) : nullptr;
      check("conflict vararg: escaped fallback decl",
            FD != nullptr && FD->getName() == "llvm_sqrt_f32");
      check("conflict vararg: zero warnings",
            F.warningCount() == 0 && !F.hasUnhandledOrError());
    }
  }
  // Existing escaped name is also occupied incompatibly -> `_1` suffix.
  {
    IntrinsicFixture F(BaseIR, "s20-conflict-suffix");
    check("conflict-suffix fixture parsed", F.ok());
    if (F.ok()) {
      auto &Ctx = F.ClangCtx();
      clang::QualType IntParams[] = {Ctx.IntTy};
      F.addDecl("sqrtf", Ctx.IntTy, IntParams, /*Variadic=*/false);
      F.addDecl("llvm_sqrt_f32", Ctx.IntTy, IntParams, /*Variadic=*/false);
      llvm::Function *Fn = F.func("llvm.sqrt.f32");
      clang::FunctionDecl *FD =
          Fn != nullptr ? F.SCtx->getIntrinsic(*Fn) : nullptr;
      check("conflict suffix: uses llvm_sqrt_f32_1",
            FD != nullptr && FD->getName() == "llvm_sqrt_f32_1",
            FD != nullptr ? FD->getNameAsString() : "");
      check("conflict suffix: fallback signature",
            FD != nullptr &&
                Ctx.hasSameUnqualifiedType(FD->getReturnType(), Ctx.FloatTy) &&
                FD->getNumParams() == 1 &&
                Ctx.hasSameUnqualifiedType(
                    FD->getParamDecl(0)->getType(), Ctx.FloatTy));
      check("conflict suffix: idempotent",
            Fn != nullptr && FD != nullptr &&
                F.SCtx->getIntrinsic(*Fn) == FD);
      check("conflict suffix: zero warnings",
            F.warningCount() == 0 && !F.hasUnhandledOrError());
      check("conflict suffix: single suffixed declaration",
            F.declCount("llvm_sqrt_f32_1") == 1);
    }
  }
}

void testVariadicMathFallback() {
  std::string IR = std::string(IRPrefix) +
      R"(
declare float @llvm.sqrt.f32(float, ...)
)";
  IntrinsicFixture F(IR, "s20-vararg-math-fallback");
  check("vararg math fixture parsed", F.ok());
  if (!F.ok()) {
    return;
  }
  auto &Ctx = F.ClangCtx();
  llvm::Function *Fn = F.func("llvm.sqrt.f32");
  check("vararg math intrinsic exists", Fn != nullptr);
  if (Fn == nullptr) {
    return;
  }
  check("vararg math intrinsic is variadic", Fn->isVarArg());
  check("vararg math intrinsic keeps sqrt intrinsic ID",
        Fn->getIntrinsicID() == llvm::Intrinsic::sqrt);
  clang::FunctionDecl *FD = F.SCtx->getIntrinsic(*Fn);
  check("vararg math: escaped fallback decl",
        FD != nullptr && FD->getName() == "llvm_sqrt_f32",
        FD != nullptr ? FD->getNameAsString() : "");
  check("vararg math: no sqrtf declaration", F.declCount("sqrtf") == 0);
  check("vararg math: variadic generic signature",
        FD != nullptr && FD->isVariadic() && FD->getNumParams() == 1 &&
            Ctx.hasSameUnqualifiedType(FD->getReturnType(), Ctx.FloatTy) &&
            Ctx.hasSameUnqualifiedType(FD->getParamDecl(0)->getType(),
                                       Ctx.FloatTy));
  check("vararg math: idempotent",
        FD != nullptr && F.SCtx->getIntrinsic(*Fn) == FD);
  check("vararg math: single escaped decl",
        F.declCount("llvm_sqrt_f32") == 1);
  check("vararg math: zero warnings",
        F.warningCount() == 0 && !F.hasUnhandledOrError());
}

} // namespace

int main() {
  if (!validateLocalClang()) {
    return 2;
  }
  testMemberParens();
  testAnonymousMemberChain();
  testScalarMathIntrinsics();
  testFallbackIntrinsics();
  testGeneralIntrinsicDeclarations();
  testCompatibleMathReuse();
  testConflictingMathFallback();
  testVariadicMathFallback();
  testNonX87Fp80MathFallback();
  testI100UcmpFallback();
  if (Failed != 0) {
    llvm::errs() << "s20-c1-1-intrinsics-and-member-paren-test: " << Failed
                 << " failed, " << Passed << " passed\n";
    return 1;
  }
  llvm::errs() << "s20-c1-1-intrinsics-and-member-paren-test: " << Passed
               << " checks passed\n";
  return 0;
}
