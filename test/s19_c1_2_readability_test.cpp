// Regression tests for S19-C1-2 readability fixes:
//   1) StmtPrinter simplifies pointer ==/!= comparisons against a C-style
//      zero-pointer cast (`(T *)0L` / `(void *)0L`) to `0` while preserving
//      casts in ternaries, call arguments (including variadic), assignments,
//      returns, nonzero address comparisons and integer comparisons.
//   2) DeclPrinter prints declaration comments without a redundant trailing
//      space (`field /* at offset: N */;`), including initialized globals
//      (`global = value /* at offset: N */;`).
//
// Printed fragments and generated declarations are checked with the local
// LLVM 22 clang injected through NOTDEC_TEST_CLANG_PATH.

#include "notdec-llvm2c/ASTManager.h"
#include "notdec-llvm2c/ASTPrinter/DeclPrinter.h"
#include "notdec-llvm2c/ASTPrinter/StmtPrinter.h"
#include "notdec-llvm2c/Interface.h"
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
#include <clang/Frontend/PCHContainerOperations.h>
#include <clang/Tooling/Tooling.h>
#include <llvm/ADT/APInt.h>
#include <llvm/ADT/StringMap.h>
#include <llvm/Support/raw_ostream.h>

namespace {

namespace llvm2c = notdec::llvm2c;
using notdec::ast::FieldDecl;
using notdec::ast::HType;
using notdec::ast::HTypeContext;
using notdec::ast::RecordDecl;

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
  return "/tmp/notdec-s19-c1-2-readability-" + std::to_string(::getpid()) +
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
    llvm::errs() << "s19-c1-2-readability-test: expected local LLVM 22.1 "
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

constexpr const char *FixtureSource = R"(
struct S { int x; };
struct S *sp;
void *vp;
int si;
int cond;
int foo(void *);
int vlog(int, ...);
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

struct ExprFixture {
  std::error_code EC;
  llvm::raw_fd_ostream Dummy{"/dev/null", EC};
  std::shared_ptr<clang::ASTUnit> AST;
  std::shared_ptr<llvm2c::ASTManager> AM;
  clang::VarDecl *SP = nullptr;
  clang::VarDecl *VP = nullptr;
  clang::VarDecl *SI = nullptr;
  clang::VarDecl *Cond = nullptr;
  clang::FunctionDecl *Foo = nullptr;
  clang::FunctionDecl *Vlog = nullptr;
  clang::QualType StructTy;
  clang::QualType StructPtrTy;

  ExprFixture() {
    AST.reset(clang::tooling::buildASTFromCodeWithArgs(
                  FixtureSource,
                  {"-target", "x86_64-unknown-linux-gnu", "-std=c11"},
                  "s19-c1-2-readability-expr.c")
                  .release());
    AM = std::make_shared<llvm2c::ASTManager>(Dummy, AST);
    DeclCollector Collector;
    Collector.TraverseDecl(AST->getASTContext().getTranslationUnitDecl());
    SP = Collector.Vars.lookup("sp");
    VP = Collector.Vars.lookup("vp");
    SI = Collector.Vars.lookup("si");
    Cond = Collector.Vars.lookup("cond");
    Foo = Collector.Funcs.lookup("foo");
    Vlog = Collector.Funcs.lookup("vlog");
    if (SP != nullptr) {
      StructPtrTy = SP->getType();
      StructTy = StructPtrTy->getPointeeType();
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

  clang::CStyleCastExpr *cast(clang::QualType To, clang::Expr *Sub,
                              clang::CastKind CK = clang::CK_BitCast) {
    return clang::CStyleCastExpr::Create(
        Ctx(), To, clang::VK_PRValue, CK, Sub, nullptr,
        clang::FPOptionsOverride(), Ctx().getTrivialTypeSourceInfo(To), Loc(),
        Loc());
  }

  clang::BinaryOperator *binop(clang::BinaryOperatorKind Op,
                               clang::Expr *LHS, clang::Expr *RHS,
                               clang::QualType ResultTy) {
    return clang::BinaryOperator::Create(
        Ctx(), LHS, RHS, Op, ResultTy, clang::VK_PRValue,
        clang::OK_Ordinary, Loc(), clang::FPOptionsOverride());
  }

  clang::Expr *nullCast(clang::QualType PtrTy, bool LongZero = true,
                        clang::CastKind CK = clang::CK_BitCast) {
    clang::QualType ZeroTy = LongZero ? Ctx().LongTy : Ctx().IntTy;
    return cast(PtrTy, intLit(ZeroTy, 0), CK);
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

  std::string printStmt(clang::Stmt *S) {
    std::string Str;
    llvm::raw_string_ostream OS(Str);
    llvm2c::StmtPrinter P(OS, nullptr, Ctx().getPrintingPolicy(), 0, "",
                          &Ctx());
    P.Visit(S);
    OS.flush();
    return Str;
  }
};

void testPointerNullComparisonSimplification() {
  ExprFixture F;
  check("fixture collected declarations",
        F.SP != nullptr && F.VP != nullptr && F.SI != nullptr &&
            F.Cond != nullptr && F.Foo != nullptr && F.Vlog != nullptr &&
            !F.StructTy.isNull());
  if (F.SP == nullptr || F.VP == nullptr || F.SI == nullptr ||
      F.Cond == nullptr || F.Foo == nullptr || F.Vlog == nullptr ||
      F.StructTy.isNull()) {
    return;
  }
  clang::ASTContext &Ctx = F.Ctx();

  // Positive: pointer ==/!= null-pointer cast simplifies to 0.
  auto *EqStruct = F.binop(
      clang::BO_EQ, F.ref(F.SP), F.nullCast(F.StructPtrTy), Ctx.IntTy);
  const std::string EqStructText = F.printExpr(EqStruct);
  check("p == (struct S *)0L -> p == 0", EqStructText == "sp == 0",
        EqStructText);

  auto *NeVoid = F.binop(
      clang::BO_NE, F.ref(F.SP), F.nullCast(Ctx.VoidPtrTy), Ctx.IntTy);
  const std::string NeVoidText = F.printExpr(NeVoid);
  check("p != (void *)0L -> p != 0", NeVoidText == "sp != 0", NeVoidText);

  auto *ParenCast = new (Ctx)
      clang::ParenExpr(F.Loc(), F.Loc(), F.nullCast(F.StructPtrTy));
  auto *EqNullLhs =
      F.binop(clang::BO_EQ, ParenCast, F.ref(F.SP), Ctx.IntTy);
  const std::string EqNullLhsText = F.printExpr(EqNullLhs);
  check("((struct S *)0L) == p -> 0 == p", EqNullLhsText == "0 == sp",
        EqNullLhsText);

  auto *InnerParenZero =
      new (Ctx) clang::ParenExpr(F.Loc(), F.Loc(),
                                 F.intLit(Ctx.LongTy, 0));
  auto *NeInnerParen = F.binop(
      clang::BO_NE, F.ref(F.SP),
      F.cast(F.StructPtrTy, InnerParenZero), Ctx.IntTy);
  const std::string NeInnerParenText = F.printExpr(NeInnerParen);
  check("p != (struct S *)(0L) -> p != 0", NeInnerParenText == "sp != 0",
        NeInnerParenText);

  auto *EqNullToPointer = F.binop(
      clang::BO_EQ, F.ref(F.SP),
      F.cast(F.StructPtrTy, F.intLit(Ctx.IntTy, 0),
             clang::CK_NullToPointer),
      Ctx.IntTy);
  const std::string EqNullToPointerText = F.printExpr(EqNullToPointer);
  check("p == (struct S *)0 -> p == 0",
        EqNullToPointerText == "sp == 0", EqNullToPointerText);

  // Both sides are null-pointer casts: must not rewrite either side.
  auto *BothNull = F.binop(
      clang::BO_EQ, F.nullCast(F.StructPtrTy), F.nullCast(Ctx.VoidPtrTy),
      Ctx.IntTy);
  const std::string BothNullText = F.printExpr(BothNull);
  check("both null-pointer casts stay intact",
        BothNullText == "(struct S *)0L == (void *)0L", BothNullText);

  // Negative: ternary keeps cast.
  auto *Ternary = llvm2c::createConditionalOperator(
      Ctx, F.ref(F.Cond), F.ref(F.SP), F.nullCast(F.StructPtrTy),
      F.StructPtrTy, clang::VK_PRValue);
  const std::string TernaryText = F.printExpr(Ternary);
  check("ternary keeps (struct S *)0L",
        contains(TernaryText, "(struct S *)0L"), TernaryText);

  // Negative: call arguments (ordinary and variadic) keep casts.
  clang::Expr *FooArgs[] = {F.nullCast(F.StructPtrTy)};
  auto *FooCall = clang::CallExpr::Create(
      Ctx, F.ref(F.Foo), FooArgs, F.Foo->getReturnType(),
      clang::VK_PRValue, F.Loc(), clang::FPOptionsOverride());
  const std::string FooCallText = F.printExpr(FooCall);
  check("non-variadic call keeps (struct S *)0L",
        FooCallText == "foo((struct S *)0L)", FooCallText);

  clang::Expr *FooVoidArgs[] = {F.nullCast(Ctx.VoidPtrTy)};
  auto *FooVoidCall = clang::CallExpr::Create(
      Ctx, F.ref(F.Foo), FooVoidArgs, F.Foo->getReturnType(),
      clang::VK_PRValue, F.Loc(), clang::FPOptionsOverride());
  const std::string FooVoidCallText = F.printExpr(FooVoidCall);
  check("call argument keeps (void *)0L",
        FooVoidCallText == "foo((void *)0L)", FooVoidCallText);

  clang::Expr *VlogArgs[] = {F.intLit(Ctx.IntTy, 0),
                             F.nullCast(Ctx.VoidPtrTy)};
  auto *VlogCall = clang::CallExpr::Create(
      Ctx, F.ref(F.Vlog), VlogArgs, F.Vlog->getReturnType(),
      clang::VK_PRValue, F.Loc(), clang::FPOptionsOverride());
  const std::string VlogCallText = F.printExpr(VlogCall);
  check("variadic call keeps (void *)0L",
        VlogCallText == "vlog(0, (void *)0L)", VlogCallText);

  // Negative: assignment keeps cast.
  auto *Assign = F.binop(clang::BO_Assign, F.ref(F.SP),
                         F.nullCast(F.StructPtrTy), F.StructPtrTy);
  const std::string AssignText = F.printExpr(Assign);
  check("assignment keeps (struct S *)0L",
        AssignText == "sp = (struct S *)0L", AssignText);

  // Negative: return keeps cast.
  auto *Ret = clang::ReturnStmt::Create(
      Ctx, F.Loc(), F.nullCast(F.StructPtrTy), nullptr);
  const std::string RetText = F.printStmt(Ret);
  check("return keeps (struct S *)0L",
        contains(RetText, "return (struct S *)0L;"), RetText);

  // Negative: nonzero address cast keeps cast.
  auto *NonZero = F.binop(
      clang::BO_EQ, F.ref(F.SP),
      F.cast(F.StructPtrTy, F.intLit(Ctx.LongTy, 4096)), Ctx.IntTy);
  const std::string NonZeroText = F.printExpr(NonZero);
  check("nonzero address cast stays",
        NonZeroText == "sp == (struct S *)4096L", NonZeroText);

  // Negative: integer comparison keeps cast.
  auto *IntCmp = F.binop(
      clang::BO_EQ, F.ref(F.SI),
      F.cast(Ctx.IntTy, F.intLit(Ctx.LongTy, 0)), Ctx.IntTy);
  const std::string IntCmpText = F.printExpr(IntCmp);
  check("integer comparison keeps cast", IntCmpText == "si == (int)0L",
        IntCmpText);

  // Every positive and negative printed expression must compile cleanly.
  std::string Code =
      "struct S { int x; };\n"
      "struct S *sp;\n"
      "void *vp;\n"
      "int si;\n"
      "int cond;\n"
      "int foo(void *);\n"
      "int vlog(int, ...);\n"
      "int test_positive(void) {\n"
      "  int r = 0;\n"
      "  r += (" + EqStructText + ");\n"
      "  r += (" + NeVoidText + ");\n"
      "  r += (" + EqNullLhsText + ");\n"
      "  r += (" + NeInnerParenText + ");\n"
      "  r += (" + EqNullToPointerText + ");\n"
      "  r += (" + BothNullText + ");\n"
      "  r += (" + NonZeroText + ");\n"
      "  r += (" + IntCmpText + ");\n"
      "  return r;\n"
      "}\n"
      "struct S *test_negative(void) {\n"
      "  sp = (struct S *)0L;\n"
      "  foo((struct S *)0L);\n"
      "  foo((void *)0L);\n"
      "  vlog(0, (void *)0L);\n"
      "  return cond ? sp : (struct S *)0L;\n"
      "}\n";
  checkClangClean("printed comparison expressions pass clang -Wall",
                  Code);
}

void addField(RecordDecl *Decl, int64_t Start, int64_t Size, HType *Ty,
              const char *Name, const char *Comment) {
  FieldDecl F;
  F.R.Start = Start;
  F.R.Size = Size;
  F.Type = Ty;
  F.Name = Name;
  F.Comment = Comment;
  Decl->addField(F);
}

void testDeclCommentSpacing() {
  std::error_code EC;
  llvm::raw_fd_ostream Dummy{"/dev/null", EC};
  std::shared_ptr<clang::ASTUnit> AST{
      llvm2c::buildAST("s19-c1-2-readability-decl.c",
                       "x86_64-unknown-linux-gnu")
          .release()};
  auto AM = std::make_shared<llvm2c::ASTManager>(Dummy, AST);
  auto Result = std::make_shared<llvm2c::HTypeResult>();
  Result->HTCtx = std::make_shared<HTypeContext>();
  auto *HTCtx = Result->HTCtx.get();
  auto *I32 = HTCtx->getIntegerType(false, 32, false);
  auto *U32 = HTCtx->getIntegerType(false, 32, true);

  // A normal struct field with an offset comment.
  auto *RD = RecordDecl::Create(*HTCtx, "struct_comment");
  addField(RD, 4, 4, I32, "field_x", "at offset: 4");

  // MemoryDecl fields with comments and initializer bytes so
  // createMemoryDecls emits initialized global VarDecls with comments.
  auto *MemRD = RecordDecl::Create(*HTCtx, "memory_comment");
  addField(MemRD, 0, 4, U32, "field_0", "at offset: 0");
  addField(MemRD, 4, 4, U32, "field_1", "at offset: 4");
  MemRD->setBytesManager(notdec::BytesManager::fromOneString(
      std::string("\x01\x00\x00\x00\x02\x00\x00\x00", 8)));
  Result->MemoryType =
      HTCtx->getPointerType(false, 64, HTCtx->getRecordType(false, MemRD));
  Result->MemoryDecl = MemRD;

  auto CTR = std::make_shared<llvm2c::ClangTypeResult>(Result, AM);
  CTR->defineDecls();

  auto &Ctx = AM->getASTContext();
  std::string Out;
  llvm::raw_string_ostream OS(Out);
  llvm2c::DeclPrinter DP(OS, Ctx.getPrintingPolicy(), Ctx, 0,
                         llvm2c::MyPrintingPolicy(), CTR);
  AM->print(DP, /*FilterUnusedDefinitions=*/false);
  OS.flush();

  check("field comment has no space before semicolon",
        contains(Out, "field_x /* at offset: 4 */;"), Out);
  check("no `*/ ;` pattern anywhere", !contains(Out, "*/ ;"), Out);
  check("global_0 comment has no space before semicolon",
        contains(Out, "global_0") &&
            contains(Out, "/* at offset: 0 */;"),
        Out);
  check("global_1 comment has no space before semicolon",
        contains(Out, "global_1") &&
            contains(Out, "/* at offset: 4 */;"),
        Out);

  bool Global0HasInitializer = false;
  bool Global1HasInitializer = false;
  std::size_t Pos = 0;
  while (Pos < Out.size()) {
    std::size_t End = Out.find('\n', Pos);
    if (End == std::string::npos) {
      End = Out.size();
    }
    const std::string Line = Out.substr(Pos, End - Pos);
    if (contains(Line, "global_0") && contains(Line, " = ") &&
        contains(Line, "/* at offset: 0 */;") &&
        !contains(Line, "*/ ;")) {
      Global0HasInitializer = true;
    }
    if (contains(Line, "global_1") && contains(Line, " = ") &&
        contains(Line, "/* at offset: 4 */;") &&
        !contains(Line, "*/ ;")) {
      Global1HasInitializer = true;
    }
    Pos = End + 1;
  }
  check("initialized global_0 keeps `= ...` spacing and comment trailing",
        Global0HasInitializer, Out);
  check("initialized global_1 keeps `= ...` spacing and comment trailing",
        Global1HasInitializer, Out);

  checkClangClean("printed declaration comments pass clang -Wall", Out);
}

} // namespace

int main() {
  if (!validateLocalClang()) {
    return 2;
  }
  testPointerNullComparisonSimplification();
  testDeclCommentSpacing();
  if (Failed != 0) {
    llvm::errs() << "s19-c1-2-readability-test: " << Failed
                 << " failed, " << Passed << " passed\n";
    return 1;
  }
  llvm::errs() << "s19-c1-2-readability-test: " << Passed
               << " checks passed\n";
  return 0;
}
