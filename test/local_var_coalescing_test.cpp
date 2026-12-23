// 回归测试：AST 级局部临时变量 coalescing、move/copy 清理与 soundness 边界。
//
// 覆盖：
//   - 同类型不重叠生命周期临时变量复用；
//   - `t = x; y = t;` 冗余 copy 消除；
//   - 循环/分支/switch/goto 下活跃区间重叠禁止误合并（负向 soundness）；
//   - 被取地址 `&v` 与聚合数组缓冲区禁止合并；
//   - `int` vs `unsigned int`、`int*` vs `long*` 等不同类型禁止合并；
//   - 自赋值、未引用死声明、死赋值（保留右侧副作用）清理；
//   - ProtectedVarNames 中的语义/locals[] 覆盖名保持可打印且不被合并删除。

#include "notdec-llvm2c/CBackendHelpers.h"
#include "notdec-llvm2c/StructuralAnalysis.h"
#include "notdec-llvm2c/ASTPrinter/StmtPrinter.h"

#include <cassert>
#include <cstdlib>
#include <fstream>
#include <memory>
#include <regex>
#include <string>
#include <vector>

#include <clang/AST/ASTContext.h>
#include <clang/AST/Decl.h>
#include <clang/AST/Expr.h>
#include <clang/AST/Type.h>
#include <clang/Basic/SourceManager.h>
#include <clang/Frontend/ASTUnit.h>
#include <clang/Frontend/PCHContainerOperations.h>
#include <clang/Tooling/Tooling.h>
#include <llvm/Support/raw_ostream.h>

#include <unistd.h>

namespace {

constexpr const char *ClangPath = "/sn640/NotDec/llvm-22.1.0.obj/bin/clang";
int Passed = 0;

void check(const char *What, bool Cond, const std::string &Out = {}) {
  if (!Cond) {
    llvm::errs() << "FAIL: " << What << "\n";
    if (!Out.empty()) {
      llvm::errs() << "--- generated C ---\n" << Out << "\n";
    }
  }
  assert(Cond && What);
  ++Passed;
}

std::string tempPath(const char *Suffix) {
  static int Counter = 0;
  return "/tmp/notdec-local-coalesce-" + std::to_string(::getpid()) + "-" +
         std::to_string(Counter++) + Suffix;
}

bool clangSyntaxOk(const std::string &Path, const char *Label) {
  std::string Cmd = std::string(ClangPath) + " -fsyntax-only -x c " + Path;
  int Rc = std::system(Cmd.c_str());
  if (Rc != 0) {
    llvm::errs() << "FAIL: " << Label
                 << ": clang -fsyntax-only failed (rc=" << Rc << ")\n";
  }
  return Rc == 0;
}

struct ParsedFunction {
  std::unique_ptr<clang::ASTUnit> AST;
  clang::FunctionDecl *FD = nullptr;
  std::string Source;
  unsigned BodyOffset = 0;

  clang::ASTContext &Ctx() { return AST->getASTContext(); }
};

ParsedFunction parseFunction(const std::string &Source,
                             const char *FunctionName = "f") {
  ParsedFunction Out;
  Out.Source = Source;
  Out.AST = clang::tooling::buildASTFromCodeWithArgs(
      Source, {"-target", "x86_64-unknown-linux-gnu"}, "coalesce-test.c");
  assert(Out.AST != nullptr);
  for (clang::Decl *D : Out.Ctx().getTranslationUnitDecl()->decls()) {
    if (auto *FD = llvm::dyn_cast<clang::FunctionDecl>(D);
        FD != nullptr && FD->getName() == FunctionName &&
        FD->doesThisDeclarationHaveABody()) {
      Out.FD = FD;
      break;
    }
  }
  assert(Out.FD != nullptr);
  clang::SourceManager &SM = Out.Ctx().getSourceManager();
  Out.BodyOffset = SM.getFileOffset(Out.FD->getBody()->getBeginLoc());
  return Out;
}

std::string renderFunction(ParsedFunction &P) {
  std::string Body;
  llvm::raw_string_ostream OS(Body);
  clang::PrintingPolicy Policy = P.Ctx().getPrintingPolicy();
  notdec::llvm2c::StmtPrinter Printer(OS, nullptr, Policy, 0, "\n", &P.Ctx(),
                                      notdec::llvm2c::MyPrintingPolicy());
  Printer.PrintStmt(P.FD->getBody());
  OS.flush();
  assert(P.BodyOffset <= P.Source.size());
  return P.Source.substr(0, P.BodyOffset) + Body + "\n";
}

struct Optimized {
  std::string C;
  std::string Path;
};

Optimized optimize(const std::string &Source,
                   notdec::llvm2c::LocalVarCoalescingOptions Opts = {},
                   const char *FunctionName = "f") {
  ParsedFunction P = parseFunction(Source, FunctionName);
  notdec::llvm2c::coalesceLocalVariables(P.Ctx(), P.FD, Opts);
  Optimized Out;
  Out.C = renderFunction(P);
  Out.Path = tempPath(".c");
  std::ofstream File(Out.Path);
  File << Out.C;
  return Out;
}

Optimized optimizeParsed(ParsedFunction &P,
                         notdec::llvm2c::LocalVarCoalescingOptions Opts = {}) {
  notdec::llvm2c::coalesceLocalVariables(P.Ctx(), P.FD, Opts);
  Optimized Out;
  Out.C = renderFunction(P);
  Out.Path = tempPath(".c");
  std::ofstream File(Out.Path);
  File << Out.C;
  return Out;
}

clang::InitListExpr *findInitListExpr(clang::Stmt *S) {
  if (S == nullptr) {
    return nullptr;
  }
  if (auto *ILE = llvm::dyn_cast<clang::InitListExpr>(S)) {
    return ILE;
  }
  for (clang::Stmt *Child : S->children()) {
    if (auto *Found = findInitListExpr(Child)) {
      return Found;
    }
  }
  return nullptr;
}

void checkSyntaxAndCleanup(Optimized &Out, const char *Label) {
  check((std::string(Label) + ": clang syntax ok").c_str(),
        clangSyntaxOk(Out.Path, Label), Out.C);
  std::remove(Out.Path.c_str());
}

std::size_t countMatches(const std::string &Text, const std::string &Pattern) {
  std::regex Re(Pattern);
  std::size_t Count = 0;
  std::size_t Start = 0;
  while (Start <= Text.size()) {
    std::size_t End = Text.find('\n', Start);
    if (End == std::string::npos) {
      End = Text.size();
    }
    std::string Line = Text.substr(Start, End - Start);
    if (std::regex_search(Line, Re)) {
      ++Count;
    }
    if (End == Text.size()) {
      break;
    }
    Start = End + 1;
  }
  return Count;
}

notdec::llvm2c::LocalVarCoalescingOptions allowAllTemps() {
  notdec::llvm2c::LocalVarCoalescingOptions Opts;
  Opts.AllowAllScalarTemps = true;
  return Opts;
}

void testSameTypeNonOverlappingReuse() {
  const std::string Disjoint = R"(
int helper(int);
int f(int *p) {
  int v0;
  int v1;
  v0 = *p;
  *p = v0 + 1;
  v1 = *p;
  *p = v1 + 2;
  if (*p == 0) {
    return 0;
  }
  return 1;
}
)";
  Optimized Out = optimize(Disjoint, allowAllTemps());
  check("[same-type overlap/non-overlap] clang syntax ok",
        clangSyntaxOk(Out.Path, "same-type reuse"), Out.C);
  // v0 is dead after `*p = v0 + 1;` and v1 is defined later, so they can
  // share one `int` slot; at most one of the original declarations remains.
  std::size_t DeclCount = countMatches(Out.C, R"(^\s*int\s+v[0-9]+\s*;$)");
  check("[same-type reuse] non-overlapping temps merged to <= 1 decl",
        DeclCount <= 1, Out.C);
  check("[same-type reuse] output still stores through p",
        Out.C.find("*p =") != std::string::npos, Out.C);
  std::remove(Out.Path.c_str());
}

void testMoveCopyElimination() {
  const std::string Src = R"(
int f(int x, int y2) {
  int t;
  int y;
  t = x;
  y = t;
  if (y2 > 0) {
    return y;
  }
  return y + y2;
}
)";
  Optimized Out = optimize(Src, allowAllTemps());
  check("[move copy] temp declaration t removed",
        countMatches(Out.C, R"(^\s*int\s+t\s*;$)") == 0, Out.C);
  check("[move copy] `t = x;` removed",
        Out.C.find("t = x;") == std::string::npos, Out.C);
  check("[move copy] `y = t;` removed",
        Out.C.find("y = t;") == std::string::npos, Out.C);
  check("[move copy] value source preserved in output",
        Out.C.find("x") != std::string::npos, Out.C);
  checkSyntaxAndCleanup(Out, "move copy");
}

void testAdjacentExpressionCopyInline() {
  const std::string Src = R"(
int f(int *p) {
  int t;
  int y;
  t = *p + 1;
  y = t;
  return y + 1;
}
)";
  // Keep `y` protected so this test isolates the adjacent-copy inliner
  // instead of letting copy propagation fold `y = t` into `y`'s uses first.
  notdec::llvm2c::LocalVarCoalescingOptions Opts = allowAllTemps();
  Opts.ProtectedVarNames.insert("y");
  Optimized Out = optimize(Src, Opts);
  check("[adjacent inline] temp t declaration removed",
        countMatches(Out.C, R"(^\s*int\s+t\s*;$)") == 0, Out.C);
  check("[adjacent inline] safe expression preserved",
        Out.C.find("*p + 1") != std::string::npos, Out.C);
  check("[adjacent inline] copy assignment removed",
        Out.C.find("= t;") == std::string::npos, Out.C);
  checkSyntaxAndCleanup(Out, "adjacent inline");
}

void testAdjacentInlineRejectsUnsafeRhs() {
  {
    const std::string Src = R"(
int f(int a) {
  int t;
  int y;
  y = a;
  t = y++;
  y = t;
  return y;
}
)";
    notdec::llvm2c::LocalVarCoalescingOptions Opts = allowAllTemps();
    Opts.ProtectedVarNames.insert("y");
    Optimized Out = optimize(Src, Opts);
    check("[adjacent inline inc] pair kept",
          Out.C.find("t = y++;") != std::string::npos &&
              Out.C.find("y = t;") != std::string::npos,
          Out.C);
    check("[adjacent inline inc] not turned into y = y++",
          Out.C.find("y = y++") == std::string::npos, Out.C);
    checkSyntaxAndCleanup(Out, "adjacent inline inc");
  }
  {
    const std::string Src = R"(
int f(void) {
  int t;
  int y;
  t = (y = 5);
  y = t;
  return y;
}
)";
    notdec::llvm2c::LocalVarCoalescingOptions Opts = allowAllTemps();
    Opts.ProtectedVarNames.insert("y");
    Optimized Out = optimize(Src, Opts);
    check("[adjacent inline assign] pair kept",
          Out.C.find("= t;") != std::string::npos &&
              Out.C.find("y = 5") != std::string::npos,
          Out.C);
    check("[adjacent inline assign] not turned into y = (y = 5)",
          Out.C.find("y = (y = 5)") == std::string::npos &&
              Out.C.find("y = y = 5") == std::string::npos,
          Out.C);
    checkSyntaxAndCleanup(Out, "adjacent inline assign");
  }
  {
    const std::string Src = R"(
int f(int *p) {
  int t;
  int y;
  t = (*p = 5);
  y = t;
  return y + *p;
}
)";
    notdec::llvm2c::LocalVarCoalescingOptions Opts = allowAllTemps();
    Opts.ProtectedVarNames.insert("y");
    Optimized Out = optimize(Src, Opts);
    check("[adjacent inline deref assign] pair kept",
          Out.C.find("= t;") != std::string::npos, Out.C);
    checkSyntaxAndCleanup(Out, "adjacent inline deref assign");
  }
  {
    const std::string Src = R"(
int helper(int);
int f(int *p) {
  int t;
  int y;
  t = helper(*p);
  y = t;
  return y + 1;
}
)";
    notdec::llvm2c::LocalVarCoalescingOptions Opts = allowAllTemps();
    Opts.ProtectedVarNames.insert("y");
    Optimized Out = optimize(Src, Opts);
    check("[adjacent inline call] pair kept",
          Out.C.find("= t;") != std::string::npos &&
              Out.C.find("helper(") != std::string::npos,
          Out.C);
    checkSyntaxAndCleanup(Out, "adjacent inline call");
  }
}

void testLocalCopyPropagationAcrossStore() {
  const std::string Src = R"(
int f(int *p) {
  int x;
  int t;
  int y;
  x = *p;
  *p = 4;
  t = x;
  *p = 5;
  y = t + 1;
  return y;
}
)";
  // Protect x to isolate copy propagation of the temp `t` from coalescing.
  notdec::llvm2c::LocalVarCoalescingOptions Opts = allowAllTemps();
  Opts.ProtectedVarNames.insert("x");
  Optimized Out = optimize(Src, Opts);
  check("[copy prop] local source copy temp removed",
        countMatches(Out.C, R"(^\s*int\s+t\s*;)") == 0, Out.C);
  check("[copy prop] `t = x;` removed",
        Out.C.find("t = x;") == std::string::npos, Out.C);
  check("[copy prop] store between copy and use preserved",
        Out.C.find("*p = 5;") != std::string::npos, Out.C);
  check("[copy prop] use rewritten to source local",
        Out.C.find("x + 1") != std::string::npos, Out.C);
  checkSyntaxAndCleanup(Out, "copy prop");
}

void testAdjacentCastedCopyInline() {
  const std::string Src = R"(
int f(int *p) {
  long t;
  int y;
  t = *p + 1;
  y = (int)t;
  return y + 1;
}
)";
  notdec::llvm2c::LocalVarCoalescingOptions Opts = allowAllTemps();
  Opts.ProtectedVarNames.insert("y");
  Optimized Out = optimize(Src, Opts);
  check("[adjacent cast inline] temp t declaration removed",
        countMatches(Out.C, R"(^\s*long\s+t\s*;)") == 0, Out.C);
  check("[adjacent cast inline] cast and expression preserved",
        Out.C.find("(int)") != std::string::npos &&
            Out.C.find("*p + 1") != std::string::npos,
        Out.C);
  check("[adjacent cast inline] copy assignment removed",
        Out.C.find("= t;") == std::string::npos, Out.C);
  checkSyntaxAndCleanup(Out, "adjacent cast inline");
}

void testAdjacentInlineCastParens() {
  {
    const std::string Src = R"(
float f(int v0) {
  long v6;
  float f3;
  v6 = (long)((unsigned long)v0 >> 1L) | v0 & 1L;
  f3 = (float)v6;
  return f3;
}
)";
    notdec::llvm2c::LocalVarCoalescingOptions Opts = allowAllTemps();
    Opts.ProtectedVarNames.insert("f3");
    Optimized Out = optimize(Src, Opts);
    check("[inline cast paren] temp v6 declaration removed",
          countMatches(Out.C, R"(^\s*long\s+v6\s*;$)") == 0, Out.C);
    check("[inline cast paren] float cast wraps compound RHS",
          std::regex_search(
              Out.C, std::regex(R"(f3\s*=\s*\(float\)\([^;]*\|[^;]*\);)")) &&
              countMatches(Out.C, R"(f3\s*=\s*\(float\)\(long\))") == 0,
          Out.C);
    checkSyntaxAndCleanup(Out, "inline cast paren");
  }
  {
    const std::string Src = R"(
int f(int v0) {
  long v6;
  int *p;
  v6 = ((long)v0 << 1L) | (v0 & 1L);
  p = (int *)v6;
  return p != 0;
}
)";
    notdec::llvm2c::LocalVarCoalescingOptions Opts = allowAllTemps();
    Opts.ProtectedVarNames.insert("p");
    Optimized Out = optimize(Src, Opts);
    check("[inline cast paren] pointer cast wraps compound RHS",
          std::regex_search(
              Out.C, std::regex(R"(p\s*=\s*\(int\s*\*\)\([^;]*\|[^;]*\);)")) &&
              countMatches(Out.C, R"(p\s*=\s*\(int\s*\*\)\(long\))") == 0,
          Out.C);
    checkSyntaxAndCleanup(Out, "inline pointer cast paren");
  }
  {
    const std::string Src = R"(
float f(int v0) {
  long v6;
  float f3;
  v6 = -(long)v0;
  f3 = (float)v6;
  return f3;
}
)";
    notdec::llvm2c::LocalVarCoalescingOptions Opts = allowAllTemps();
    Opts.ProtectedVarNames.insert("f3");
    Optimized Out = optimize(Src, Opts);
    check("[inline cast paren] unary RHS wrapped under cast",
          std::regex_search(
              Out.C, std::regex(R"(f3\s*=\s*\(float\)\(-\(long\)v0\);)")) &&
              countMatches(Out.C, R"(f3\s*=\s*\(float\)-)") == 0,
          Out.C);
    checkSyntaxAndCleanup(Out, "inline unary cast paren");
  }
  {
    const std::string Src = R"(
float f(int v0) {
  long v6;
  float f3;
  v6 = (long)v0 * 2L;
  f3 = (float)v6;
  return f3;
}
)";
    notdec::llvm2c::LocalVarCoalescingOptions Opts = allowAllTemps();
    Opts.ProtectedVarNames.insert("f3");
    Optimized Out = optimize(Src, Opts);
    check("[inline cast paren] high-precedence binary RHS wrapped",
          std::regex_search(
              Out.C,
              std::regex(R"(f3\s*=\s*\(float\)\(\(long\)v0 \* 2L\);)")) &&
              countMatches(Out.C, R"(f3\s*=\s*\(float\)\(long\)v0)") == 0,
          Out.C);
    checkSyntaxAndCleanup(Out, "inline binary cast paren");
  }
}

void testDesignatedInitExprRewrite() {
  const std::string Src = R"(
struct S { int a; int b; };
int f(int *p) {
  int x;
  int t;
  struct S s;
  x = *p;
  t = x;
  s = (struct S){ t, 0 };
  return s.a + t;
}
)";
  ParsedFunction P = parseFunction(Src);
  clang::InitListExpr *ILE = findInitListExpr(P.FD->getBody());
  check("[designated init] init list found", ILE != nullptr);
  clang::RecordDecl *RD = ILE->getType()->getAsRecordDecl();
  check("[designated init] record decl found", RD != nullptr);
  clang::FieldDecl *Field = nullptr;
  if (RD != nullptr) {
    for (clang::FieldDecl *F : RD->fields()) {
      Field = F;
      break;
    }
  }
  check("[designated init] field found", Field != nullptr);
  clang::Expr *OldInit = ILE->getInit(0);
  check("[designated init] first initializer found", OldInit != nullptr);
  std::vector<clang::DesignatedInitExpr::Designator> Designators;
  Designators.push_back(
      clang::DesignatedInitExpr::Designator::CreateFieldDesignator(
          Field->getIdentifier(), clang::SourceLocation(),
          clang::SourceLocation()));
  std::vector<clang::Expr *> IndexExprs;
  auto *DIE = clang::DesignatedInitExpr::Create(
      P.Ctx(), Designators, IndexExprs, clang::SourceLocation(), false,
      OldInit);
  ILE->setInit(0, DIE);
  notdec::llvm2c::LocalVarCoalescingOptions Opts = allowAllTemps();
  Opts.ProtectedVarNames.insert("x");
  Optimized Out = optimizeParsed(P, Opts);
  check("[designated init] internal reference rewritten to x",
        Out.C.find(".a = x") != std::string::npos, Out.C);
  check("[designated init] temp t removed",
        countMatches(Out.C, R"(^\s*int\s+t\s*;$)") == 0, Out.C);
  checkSyntaxAndCleanup(Out, "designated init");
}

void testVlaSizeExpressionPreservesVars() {
  {
    const std::string Src = R"(
int f(int n) {
  int v0;
  v0 = n;
  int arr[v0];
  int v1;
  v1 = 1;
  arr[0] = v1;
  return arr[0];
}
)";
    Optimized Out = optimize(Src, allowAllTemps());
    check("[vla] v0 declaration kept",
          countMatches(Out.C, R"(^\s*int\s+v0\s*;$)") == 1, Out.C);
    check("[vla] v0 assignment kept",
          Out.C.find("v0 = n;") != std::string::npos, Out.C);
    check("[vla] VLA declaration kept",
          Out.C.find("int arr[v0];") != std::string::npos, Out.C);
    checkSyntaxAndCleanup(Out, "vla");
  }
  {
    const std::string Src = R"(
int f(int n) {
  int v0;
  v0 = n;
  typedef int T[v0];
  T arr;
  int v1;
  v1 = 2;
  arr[0] = v1;
  return arr[0];
}
)";
    Optimized Out = optimize(Src, allowAllTemps());
    check("[vla typedef] v0 declaration kept",
          countMatches(Out.C, R"(^\s*int\s+v0\s*;$)") == 1, Out.C);
    check("[vla typedef] v0 assignment kept",
          Out.C.find("v0 = n;") != std::string::npos, Out.C);
    checkSyntaxAndCleanup(Out, "vla typedef");
  }
}

void testUnsupportedNodesBailOut() {
  {
    const std::string Src = R"(
int f(int *p) {
  int v0;
  int v1;
  v0 = *p;
  v1 = ({ int z = v0; z + 1; });
  *p = v1;
  return *p;
}
)";
    Optimized Out = optimize(Src, allowAllTemps());
    check("[stmt-expr bailout] v0 declaration kept",
          countMatches(Out.C, R"(^\s*int\s+v0\s*;$)") == 1, Out.C);
    check("[stmt-expr bailout] v0 assignment kept",
          Out.C.find("v0 = *p;") != std::string::npos, Out.C);
    check("[stmt-expr bailout] v1 declaration kept",
          countMatches(Out.C, R"(^\s*int\s+v1\s*;$)") == 1, Out.C);
    checkSyntaxAndCleanup(Out, "stmt-expr bailout");
  }
  {
    const std::string Src = R"(
int f(int *p) {
  int v0;
  v0 = *p;
  asm volatile("" : "+r"(v0));
  return v0;
}
)";
    Optimized Out = optimize(Src, allowAllTemps());
    check("[asm bailout] v0 declaration kept",
          countMatches(Out.C, R"(^\s*int\s+v0\s*;$)") == 1, Out.C);
    check("[asm bailout] v0 assignment kept",
          Out.C.find("v0 = *p;") != std::string::npos, Out.C);
    checkSyntaxAndCleanup(Out, "asm bailout");
  }
}

void testNegativeLoopLiveness() {
  const std::string Src = R"(
int f(int n) {
  int v0;
  int v1;
  v0 = n;
  v1 = 1;
  while (n > 0) {
    v0 = v0 + v1;
    n = n - 1;
  }
  return v0 + v1;
}
)";
  Optimized Out = optimize(Src, allowAllTemps());
  check("[loop overlap] both loop-carried declarations kept",
        countMatches(Out.C, R"(^\s*int\s+v[0-9]+\s*;$)") == 2, Out.C);
  check("[loop overlap] v0 use kept",
        Out.C.find("v0 = v0 + v1;") != std::string::npos, Out.C);
  check("[loop overlap] v1 result kept",
        Out.C.find("return v0 + v1;") != std::string::npos, Out.C);
  checkSyntaxAndCleanup(Out, "loop overlap");
}

void testNegativeBranchMergeLiveness() {
  const std::string Src = R"(
int f(int c) {
  int v0;
  int v1;
  if (c) {
    v0 = 1;
    v1 = 2;
  } else {
    v0 = 3;
    v1 = 4;
  }
  return v0 * 10 + v1;
}
)";
  Optimized Out = optimize(Src, allowAllTemps());
  check("[branch merge] two live-at-merge declarations kept",
        countMatches(Out.C, R"(^\s*int\s+v[0-9]+\s*;$)") == 2, Out.C);
  check("[branch merge] both values used after merge",
        Out.C.find("return v0 * 10 + v1;") != std::string::npos, Out.C);
  checkSyntaxAndCleanup(Out, "branch merge");
}

void testNegativeSwitchContinueLiveness() {
  const std::string Src = R"(
int f(int c) {
  int v0;
  int v1;
  v0 = c;
  v1 = 0;
  while (v0 > 0) {
    switch (v0) {
    case 1:
      v1 = v1 + 2;
      break;
    case 2:
      v1 = v1 + 3;
      continue;
    default:
      v1 = v1 + 1;
      break;
    }
    v0 = v0 - 1;
  }
  return v0 + v1;
}
)";
  Optimized Out = optimize(Src, allowAllTemps());
  check("[switch/continue] overlapping declarations kept",
        countMatches(Out.C, R"(^\s*int\s+v[0-9]+\s*;$)") == 2, Out.C);
  check("[switch/continue] v1 update kept",
        Out.C.find("v1 = v1 + 2;") != std::string::npos, Out.C);
  checkSyntaxAndCleanup(Out, "switch/continue");
}

void testNegativeGotoLabelLiveness() {
  const std::string Src = R"(
int f(int c) {
  int v0;
  int v1;
  v0 = c;
  v1 = 5;
  goto L2;
L1:
  v1 = v1 + v0;
  return v1;
L2:
  v0 = v0 + 1;
  if (c) {
    goto L1;
  }
  return v1;
}
)";
  Optimized Out = optimize(Src, allowAllTemps());
  check("[goto/label] overlapping live ranges kept separate",
        countMatches(Out.C, R"(^\s*int\s+v[0-9]+\s*;$)") == 2, Out.C);
  check("[goto/label] jumps preserved",
        Out.C.find("goto L1;") != std::string::npos &&
            Out.C.find("goto L2;") != std::string::npos,
        Out.C);
  checkSyntaxAndCleanup(Out, "goto/label");
}

void testAddressTakenAndArrayBufferProtected() {
  const std::string Src = R"(
int f(long *p) {
  char buf0[8];
  int v0;
  int v1;
  v0 = 1;
  p[0] = v0;
  buf0[0] = 'a';
  v1 = 2;
  p[1] = (long)&v1;
  return (int)buf0[0];
}
)";
  Optimized Out = optimize(Src, allowAllTemps());
  check("[address-taken] v1 declaration kept",
        countMatches(Out.C, R"(^\s*int\s+v1\s*;)") == 1, Out.C);
  check("[address-taken] &v1 not rewritten to another variable",
        Out.C.find("&v1") != std::string::npos, Out.C);
  check("[array buffer] buf0 declaration kept",
        countMatches(Out.C, R"(^\s*char\s+buf0\[8\]\s*;)") == 1, Out.C);
  check("[array buffer] buf0 accesses kept",
        Out.C.find("buf0[0]") != std::string::npos, Out.C);
  checkSyntaxAndCleanup(Out, "address-taken/array");
}

void testDifferentTypesNotCoalesced() {
  const std::string Src = R"(
extern int *gip;
extern long *glp;
int f(int *ip, long *lp) {
  int v0;
  unsigned int v1;
  int *v2;
  long *v3;
  v0 = 1;
  *ip = v0;
  v1 = 2U;
  if (*ip == 0) {
    return 0;
  }
  *lp = (long)v1;
  v2 = gip;
  if (*v2 == 0) {
    return 1;
  }
  v3 = glp;
  return (int)(*v3 != 0L);
}
)";
  Optimized Out = optimize(Src, allowAllTemps());
  check("[type mismatch] int kept separate",
        countMatches(Out.C, R"(^\s*int\s+v0\s*;)") == 1, Out.C);
  check("[type mismatch] unsigned int kept separate",
        countMatches(Out.C, R"(^\s*unsigned int\s+v1\s*;)") == 1, Out.C);
  check("[pointer mismatch] int* kept separate",
        countMatches(Out.C, R"(^\s*int\s*\*\s*v2\s*;)") == 1, Out.C);
  check("[pointer mismatch] long* kept separate",
        countMatches(Out.C, R"(^\s*long\s*\*\s*v3\s*;)") == 1, Out.C);
  checkSyntaxAndCleanup(Out, "different types");
}

void testSelfAssignAndDeadDeclCleanup() {
  const std::string Src = R"(
int helper(int);
int f(int a) {
  int v0;
  int v1;
  int v2;
  v0 = a;
  v0 = v0;
  v1 = 3;
  v2 = helper(a);
  return v0;
}
)";
  Optimized Out = optimize(Src, allowAllTemps());
  check("[cleanup] self assignment removed",
        Out.C.find("v0 = v0;") == std::string::npos, Out.C);
  check("[cleanup] unused pure dead declaration v1 removed",
        countMatches(Out.C, R"(^\s*int\s+v1\s*;)") == 0, Out.C);
  check("[cleanup] unused pure dead assignment removed",
        Out.C.find("v1 = 3;") == std::string::npos, Out.C);
  check("[cleanup] dead declaration v2 removed",
        countMatches(Out.C, R"(^\s*int\s+v2\s*;)") == 0, Out.C);
  check("[cleanup] dead assignment call side effect preserved",
        Out.C.find("helper(a);") != std::string::npos, Out.C);
  checkSyntaxAndCleanup(Out, "cleanup");
}

void testSelfAssignOnlyCleanup() {
  const std::string Src = R"(
int f(int a) {
  int v0;
  v0 = a;
  v0 = v0;
  return v0;
}
)";
  Optimized Out = optimize(Src, allowAllTemps());
  check("[self-assign only] self assignment removed",
        Out.C.find("v0 = v0;") == std::string::npos, Out.C);
  check("[self-assign only] real assignment kept",
        Out.C.find("v0 = a;") != std::string::npos, Out.C);
  checkSyntaxAndCleanup(Out, "self-assign only");
}

void testProtectedNamesPreserved() {
  const std::string Src = R"(
int f(int *p) {
  int cur;
  int v0;
  cur = *p;
  *p = cur + 1;
  v0 = *p;
  *p = v0 + 2;
  return cur;
}
)";
  notdec::llvm2c::LocalVarCoalescingOptions Opts = allowAllTemps();
  Opts.ProtectedVarNames.insert("cur");
  Optimized Out = optimize(Src, Opts);
  check("[protected names] protected cur declaration kept",
        countMatches(Out.C, R"(^\s*int\s+cur\s*;)") == 1, Out.C);
  check("[protected names] protected cur references kept",
        Out.C.find("return cur;") != std::string::npos, Out.C);
  checkSyntaxAndCleanup(Out, "protected names");
}

} // namespace

int main() {
  testSameTypeNonOverlappingReuse();
  testMoveCopyElimination();
  testAdjacentExpressionCopyInline();
  testAdjacentInlineRejectsUnsafeRhs();
  testLocalCopyPropagationAcrossStore();
  testAdjacentCastedCopyInline();
  testAdjacentInlineCastParens();
  testDesignatedInitExprRewrite();
  testVlaSizeExpressionPreservesVars();
  testUnsupportedNodesBailOut();
  testNegativeLoopLiveness();
  testNegativeBranchMergeLiveness();
  testNegativeSwitchContinueLiveness();
  testNegativeGotoLabelLiveness();
  testAddressTakenAndArrayBufferProtected();
  testDifferentTypesNotCoalesced();
  testSelfAssignAndDeadDeclCleanup();
  testSelfAssignOnlyCleanup();
  testProtectedNamesPreserved();
  llvm::errs() << "local-var-coalescing-test: " << Passed << " checks passed\n";
  return 0;
}
