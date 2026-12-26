// WP-18 回归测试：
// 1. 运算符优先级映射与 clang -Wparentheses 括号补齐：
//    - BO_LAnd 必须映射到 LogicalAnd（严格高于 BO_LOr / LogicalOr）；
//    - bitwise 包比较/相等、不同 bitwise 互嵌、|| 包 &&、shift 包 additive
//      必须补括号；普通无歧义组合不得多补括号。
//    - 同优先级关系/三路比较（如 (a < b) < c）左右都必须补括号，避免
//      Clang 22 chained comparison 报错；真实 IR→C→Clang 集成验证
//      -Wparentheses / -Wbitwise-op-parentheses /
//      -Wlogical-op-parentheses / -Wshift-op-parentheses 均为 0。
// 2. 未初始化局部 const 变量声明：
//    - alloca/load/store/PHI/跨 block 暂存等局部槽位创建前剥离顶层 const；
//    - const unsigned long -> unsigned long；
//    - struct S *const -> struct S *；
//    - const char * 保留 pointee const，不得退化成 char *。
//    - stripTopLevelObjectConst 对 const 数组、typedef 隐藏 const、多维数组
//      递归剥离，同时保留非 const typedef 名与 pointee const。
// 3. AngrSharedDephication PHI 槽位在 visitPHINode 创建前即时剥离顶层 const，
//    VarDecl 与缓存 DeclRefExpr/ExprMap 类型一致，后续运算使用无陈旧类型。

#include "notdec-llvm2c/Interface.h"
#include "notdec-llvm2c/StructuralAnalysis.h"
#include "notdec-llvm2c/TypeManager.h"
#include "notdec-llvm2c/Utils.h"

#include <cassert>
#include <cstdio>
#include <cstdlib>
#include <fstream>
#include <iterator>
#include <memory>
#include <string>
#include <tuple>

#include <unistd.h>

#include <clang/AST/ASTContext.h>
#include <clang/AST/Decl.h>
#include <clang/AST/Expr.h>
#include <clang/AST/PrettyPrinter.h>
#include <clang/AST/RecursiveASTVisitor.h>
#include <clang/AST/Type.h>
#include <clang/Tooling/Tooling.h>
#include <llvm/Analysis/CGSCCPassManager.h>
#include <llvm/Analysis/LoopAnalysisManager.h>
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

constexpr const char *ClangPath = "/sn640/NotDec/llvm-22.1.0.obj/bin/clang";

int Passed = 0;

void check(const char *What, bool Cond) {
  if (!Cond) {
    llvm::errs() << "FAIL: " << What << "\n";
  }
  assert(Cond && What);
  ++Passed;
}

std::string tempPath(const char *Suffix) {
  static int Counter = 0;
  return "/tmp/notdec-wp18-cgen-" + std::to_string(::getpid()) + "-" +
         std::to_string(Counter++) + Suffix;
}

std::string lineContaining(const std::string &Text, const char *Needle) {
  std::size_t Pos = 0;
  while (Pos < Text.size()) {
    std::size_t End = Text.find('\n', Pos);
    if (End == std::string::npos) {
      End = Text.size();
    }
    std::string Line = Text.substr(Pos, End - Pos);
    if (Line.find(Needle) != std::string::npos) {
      return Line;
    }
    Pos = End + 1;
  }
  return {};
}

bool clangSyntaxOnly(const std::string &Path, std::string &Diags) {
  std::string LogPath = tempPath(".clang.log");
  std::string Cmd =
      std::string(ClangPath) +
      " -fsyntax-only -x c -Wparentheses -Wbitwise-op-parentheses "
      "-Wlogical-op-parentheses -Wshift-op-parentheses "
      "-Wdefault-const-init-var-unsafe " +
      Path + " 2> " + LogPath;
  int Rc = std::system(Cmd.c_str());
  std::ifstream In(LogPath);
  Diags.assign((std::istreambuf_iterator<char>(In)),
               std::istreambuf_iterator<char>());
  std::remove(LogPath.c_str());
  return Rc == 0;
}

void checkNoClangErrors(const std::string &Diags) {
  check("clang diagnostics have 0 errors",
        Diags.find("error:") == std::string::npos);
}

struct DecompileResult {
  std::string C;
  std::string ClangDiags;
};

DecompileResult decompileAndCheck(llvm::Module &M,
                                  std::unique_ptr<llvm2c::HTypeResult> HT,
                                  const char *Label,
                                  llvm2c::SAILRDephicationMode Mode =
                                      llvm2c::SAILRDephicationMode::
                                          LegacyDemoteSSA,
                                  bool PreserveIRNames = false) {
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
    Opts.sailrDephicationMode = Mode;
    Opts.preserve_ir_names = PreserveIRNames;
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
  check("generated C clang -fsyntax-only -x c succeeds",
        clangSyntaxOnly(CPath, Result.ClangDiags));
  checkNoClangErrors(Result.ClangDiags);
  check("clang diagnostics have 0 -Wparentheses",
        Result.ClangDiags.find("-Wparentheses") == std::string::npos);
  check("clang diagnostics have 0 -Wbitwise-op-parentheses",
        Result.ClangDiags.find("-Wbitwise-op-parentheses") ==
            std::string::npos);
  check("clang diagnostics have 0 -Wlogical-op-parentheses",
        Result.ClangDiags.find("-Wlogical-op-parentheses") ==
            std::string::npos);
  check("clang diagnostics have 0 -Wshift-op-parentheses",
        Result.ClangDiags.find("-Wshift-op-parentheses") ==
            std::string::npos);
  check("clang diagnostics have 0 -Wdefault-const-init-var-unsafe",
        Result.ClangDiags.find("default-const-init-var-unsafe") ==
            std::string::npos);
  if (!Result.ClangDiags.empty()) {
    llvm::errs() << "[" << Label << "] clang diagnostics:\n"
                 << Result.ClangDiags << "\n";
  }
  std::remove(CPath.c_str());
  return Result;
}

void testPrecedenceMappingAndNeedParen() {
  using namespace notdec::llvm2c;
  check("BO_LAnd maps to LogicalAnd",
        getOperatorPrecedence(clang::BO_LAnd) == LogicalAnd);
  check("BO_LOr maps to LogicalOr",
        getOperatorPrecedence(clang::BO_LOr) == LogicalOr);
  check("LogicalAnd binds tighter than LogicalOr",
        getOperatorPrecedence(clang::BO_LAnd) >
            getOperatorPrecedence(clang::BO_LOr));

  // bitwise 父 + 比较/相等子：clang -Wparentheses 告警组合。
  check("(a > b) ^ c needs paren",
        needParen(ExclusiveOr, Relational, true));
  check("c ^ (a > b) needs paren",
        needParen(ExclusiveOr, Relational, false));
  check("(a == b) & c needs paren", needParen(And, Equality, true));
  check("c & (a == b) needs paren", needParen(And, Equality, false));
  check("(a != b) | c needs paren",
        needParen(InclusiveOr, Equality, true));

  // 不同 bitwise 互嵌：clang -Wbitwise-op-parentheses 告警组合。
  check("(a & b) | c needs paren", needParen(InclusiveOr, And, true));
  check("c | (a & b) needs paren", needParen(InclusiveOr, And, false));
  check("(a ^ b) | c needs paren",
        needParen(InclusiveOr, ExclusiveOr, true));
  check("c | (a ^ b) needs paren",
        needParen(InclusiveOr, ExclusiveOr, false));
  check("(a & b) ^ c needs paren", needParen(ExclusiveOr, And, true));
  check("c ^ (a & b) needs paren", needParen(ExclusiveOr, And, false));

  // clang -Wlogical-op-parentheses。
  check("(a && b) || c needs paren",
        needParen(LogicalOr, LogicalAnd, true));
  check("a || (b && c) needs paren",
        needParen(LogicalOr, LogicalAnd, false));

  // clang -Wshift-op-parentheses 与既有结合律补括号。
  check("(a + b) << c needs paren", needParen(Shift, Additive, true));
  check("a << (b + c) needs paren", needParen(Shift, Additive, false));
  check("(a << b) + c needs paren", needParen(Additive, Shift, true));
  check("a + (b << c) needs paren", needParen(Additive, Shift, false));

  // 普通无歧义组合不得多补括号。
  check("atom child of + no paren", !needParen(Additive, Unknown, true));
  check("multiplicative child of + left no paren",
        !needParen(Additive, Multiplicative, true));
  check("multiplicative child of + right no paren",
        !needParen(Additive, Multiplicative, false));
  check("additive child of == left no paren",
        !needParen(Equality, Additive, true));
  check("additive child of == right no paren",
        !needParen(Equality, Additive, false));
  check("same additive left no paren", !needParen(Additive, Additive, true));
  check("same additive right needs paren",
        needParen(Additive, Additive, false));

  // 同优先级关系/三路比较左右都必须补括号（Clang 22 chained comparison）。
  check("(a < b) < c left relational needs paren",
        needParen(Relational, Relational, true));
  check("a < (b < c) right relational needs paren",
        needParen(Relational, Relational, false));
  check("(a <=> b) <=> c left spaceship needs paren",
        needParen(Spaceship, Spaceship, true));
  check("a <=> (b <=> c) right spaceship needs paren",
        needParen(Spaceship, Spaceship, false));
}

void testPrecedenceIntegration() {
  llvm::LLVMContext Ctx;
  llvm::Module M("wp18-precedence-integration", Ctx);
  M.setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M.setDataLayout("e-p:64:64");

  auto *I1 = llvm::Type::getInt1Ty(Ctx);
  auto *I32 = llvm::Type::getInt32Ty(Ctx);
  auto *I32FnTy =
      llvm::FunctionType::get(I32, {I32, I32, I32}, /*isVarArg=*/false);

  auto MakeFunction = [&](const char *Name, llvm::FunctionType *FTy) {
    auto *F = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                     Name, M);
    auto It = F->arg_begin();
    llvm::Argument *A = &*It++;
    llvm::Argument *B = &*It++;
    llvm::Argument *C = &*It++;
    auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
    return std::make_tuple(F, A, B, C, Entry);
  };

  // 链式关系比较： (a < b) < c
  {
    auto [F, A, B, C, Entry] = MakeFunction("chain", I32FnTy);
    llvm::IRBuilder<> Builder(Entry);
    auto *Cmp1 = Builder.CreateICmpSLT(A, B, "cmp1");
    auto *Z = Builder.CreateZExt(Cmp1, I32, "z");
    auto *Cmp2 = Builder.CreateICmpSLT(Z, C, "cmp2");
    auto *R = Builder.CreateZExt(Cmp2, I32, "r");
    Builder.CreateRet(R);
  }

  // 位运算包比较： (a > b) ^ c
  {
    auto [F, A, B, C, Entry] = MakeFunction("bitcmp", I32FnTy);
    llvm::IRBuilder<> Builder(Entry);
    auto *Cmp = Builder.CreateICmpSGT(A, B, "cmp");
    auto *Z = Builder.CreateZExt(Cmp, I32, "z");
    auto *X = Builder.CreateXor(Z, C, "x");
    Builder.CreateRet(X);
  }

  // 混用位运算： (a & b) | c 与 a | (b & c)
  {
    auto [F, A, B, C, Entry] = MakeFunction("mixed_left", I32FnTy);
    llvm::IRBuilder<> Builder(Entry);
    auto *AndV = Builder.CreateAnd(A, B, "andv");
    auto *OrV = Builder.CreateOr(AndV, C, "orv");
    Builder.CreateRet(OrV);
  }
  {
    auto [F, A, B, C, Entry] = MakeFunction("mixed_right", I32FnTy);
    llvm::IRBuilder<> Builder(Entry);
    auto *AndV = Builder.CreateAnd(B, C, "andv");
    auto *OrV = Builder.CreateOr(A, AndV, "orv");
    Builder.CreateRet(OrV);
  }

  // 逻辑与包逻辑或： (a == 0 && b == 0) || c == 0
  {
    auto *I1FnTy =
        llvm::FunctionType::get(I1, {I32, I32, I32}, /*isVarArg=*/false);
    auto [F, A, B, C, Entry] = MakeFunction("logic", I1FnTy);
    llvm::IRBuilder<> Builder(Entry);
    auto *P = Builder.CreateICmpEQ(A, llvm::ConstantInt::get(I32, 0), "p");
    auto *Q = Builder.CreateICmpEQ(B, llvm::ConstantInt::get(I32, 0), "q");
    auto *R = Builder.CreateICmpEQ(C, llvm::ConstantInt::get(I32, 0), "r");
    auto *AndV = Builder.CreateAnd(P, Q, "andv");
    auto *OrV = Builder.CreateOr(AndV, R, "orv");
    Builder.CreateRet(OrV);
  }

  // 移位包加减： (a + b) << c 与 a << (b + c)，以及 (a - b) << c
  {
    auto [F, A, B, C, Entry] = MakeFunction("shift_add_left", I32FnTy);
    llvm::IRBuilder<> Builder(Entry);
    auto *AddV = Builder.CreateAdd(A, B, "addv");
    auto *Shl = Builder.CreateShl(AddV, C, "shl");
    Builder.CreateRet(Shl);
  }
  {
    auto [F, A, B, C, Entry] = MakeFunction("shift_add_right", I32FnTy);
    llvm::IRBuilder<> Builder(Entry);
    auto *AddV = Builder.CreateAdd(B, C, "addv");
    auto *Shl = Builder.CreateShl(A, AddV, "shl");
    Builder.CreateRet(Shl);
  }
  {
    auto [F, A, B, C, Entry] = MakeFunction("shift_sub_left", I32FnTy);
    llvm::IRBuilder<> Builder(Entry);
    auto *SubV = Builder.CreateSub(A, B, "subv");
    auto *Shl = Builder.CreateShl(SubV, C, "shl");
    Builder.CreateRet(Shl);
  }

  DecompileResult Result = decompileAndCheck(
      M, nullptr, "precedence_integration",
      llvm2c::SAILRDephicationMode::LegacyDemoteSSA,
      /*PreserveIRNames=*/true);

  auto Has = [&](const char *Needle) {
    return Result.C.find(Needle) != std::string::npos;
  };
  check("chain comparison C keeps (a < b) < c",
        Has("(arg_0 < arg_1) < arg_2"));
  check("bitwise-over-comparison C keeps (a > b) ^ c",
        Has("(arg_0 > arg_1) ^ arg_2"));
  check("mixed bitwise left C keeps (a & b) | c",
        Has("(arg_0 & arg_1) | arg_2"));
  check("mixed bitwise right C keeps a | (b & c)",
        Has("arg_0 | (arg_1 & arg_2)"));
  check("logical and inside or C keeps (a == 0 && b == 0) || c == 0",
        Has("(arg_0 == 0 && arg_1 == 0) || arg_2 == 0"));
  check("shift over add left C keeps (a + b) << c",
        Has("(arg_0 + arg_1) << arg_2"));
  check("shift over add right C keeps a << (b + c)",
        Has("arg_0 << (arg_1 + arg_2)"));
  check("shift over sub C keeps (a - b) << c",
        Has("(arg_0 - arg_1) << arg_2"));
}

std::string printType(clang::ASTContext &Ctx, clang::QualType Ty) {
  std::string Str;
  llvm::raw_string_ostream OS(Str);
  clang::PrintingPolicy Policy(Ctx.getLangOpts());
  Ty.print(OS, Policy);
  OS.flush();
  return Str;
}

void testStripTopLevelObjectConst() {
  const char *Source = R"(
typedef const int CI;
typedef const char CA[4];
typedef int MyInt;
typedef const char *CStr;
typedef struct _FILE FILE;
struct S { int x; };
CI ci;
CA ca;
MyInt mi;
const char arr4[4];
const char arr23[2][3];
const char *p;
const char *const cp = 0;
struct S *const sp = 0;
FILE *fp;
CStr cs;
)";
  std::unique_ptr<clang::ASTUnit> AST = clang::tooling::buildASTFromCodeWithArgs(
      Source, {"-target", "x86_64-unknown-linux-gnu"}, "wp18-strip-type.c");
  check("stripTopLevelObjectConst AST built", AST != nullptr);
  if (AST == nullptr) {
    return;
  }
  clang::ASTContext &Ctx = AST->getASTContext();
  auto VarType = [&](const char *Name) -> clang::QualType {
    for (clang::Decl *D : Ctx.getTranslationUnitDecl()->decls()) {
      if (auto *VD = llvm::dyn_cast<clang::VarDecl>(D)) {
        if (VD->getName() == Name) {
          return VD->getType();
        }
      }
    }
    return {};
  };

  clang::QualType Arr4 = VarType("arr4");
  clang::QualType StrippedArr4 =
      llvm2c::stripTopLevelObjectConst(Ctx, Arr4);
  auto *Arr4Cat = Ctx.getAsConstantArrayType(StrippedArr4);
  check("const char[4] -> char[4]",
        !Arr4.isNull() && Arr4Cat != nullptr &&
            Arr4Cat->getZExtSize() == 4 &&
            Arr4Cat->getElementType() == Ctx.CharTy &&
            printType(Ctx, StrippedArr4) == "char[4]");

  clang::QualType Arr23 = VarType("arr23");
  clang::QualType StrippedArr23 =
      llvm2c::stripTopLevelObjectConst(Ctx, Arr23);
  auto *Outer = Ctx.getAsConstantArrayType(StrippedArr23);
  auto *Inner =
      Outer ? Ctx.getAsConstantArrayType(Outer->getElementType()) : nullptr;
  check("const char[2][3] -> char[2][3]",
        !Arr23.isNull() && Outer != nullptr && Inner != nullptr &&
            Outer->getZExtSize() == 2 && Inner->getZExtSize() == 3 &&
            Inner->getElementType() == Ctx.CharTy &&
            printType(Ctx, StrippedArr23) == "char[2][3]");

  clang::QualType CI = VarType("ci");
  clang::QualType StrippedCI =
      llvm2c::stripTopLevelObjectConst(Ctx, CI);
  check("typedef const int CI -> int",
        !CI.isNull() && StrippedCI == Ctx.IntTy &&
            !StrippedCI.isConstQualified() &&
            printType(Ctx, StrippedCI) == "int");

  clang::QualType CA = VarType("ca");
  clang::QualType StrippedCA =
      llvm2c::stripTopLevelObjectConst(Ctx, CA);
  auto *CaCat = Ctx.getAsConstantArrayType(StrippedCA);
  check("typedef const char CA[4] -> char[4]",
        !CA.isNull() && CaCat != nullptr &&
            CaCat->getZExtSize() == 4 &&
            CaCat->getElementType() == Ctx.CharTy &&
            printType(Ctx, StrippedCA) == "char[4]");

  clang::QualType MyInt = VarType("mi");
  clang::QualType StrippedMyInt =
      llvm2c::stripTopLevelObjectConst(Ctx, MyInt);
  check("typedef int MyInt keeps original TypedefType",
        !MyInt.isNull() &&
            llvm::isa<clang::TypedefType>(MyInt) &&
            StrippedMyInt.getTypePtr() == MyInt.getTypePtr() &&
            printType(Ctx, StrippedMyInt) == "MyInt");

  clang::QualType ConstCharPtr = VarType("p");
  clang::QualType StrippedConstCharPtr =
      llvm2c::stripTopLevelObjectConst(Ctx, ConstCharPtr);
  check("const char * keeps pointee const",
        !ConstCharPtr.isNull() && StrippedConstCharPtr == ConstCharPtr &&
            StrippedConstCharPtr->isPointerType() &&
            StrippedConstCharPtr->getPointeeType().isConstQualified() &&
            printType(Ctx, StrippedConstCharPtr) == "const char *");

  clang::QualType ConstCharPtrConst = VarType("cp");
  clang::QualType StrippedConstCharPtrConst =
      llvm2c::stripTopLevelObjectConst(Ctx, ConstCharPtrConst);
  check("const char *const strips top-level pointer const only",
        !ConstCharPtrConst.isNull() &&
            !StrippedConstCharPtrConst.isConstQualified() &&
            StrippedConstCharPtrConst->isPointerType() &&
            StrippedConstCharPtrConst->getPointeeType().isConstQualified() &&
            printType(Ctx, StrippedConstCharPtrConst) == "const char *");

  clang::QualType StructPtrConst = VarType("sp");
  clang::QualType StrippedStructPtrConst =
      llvm2c::stripTopLevelObjectConst(Ctx, StructPtrConst);
  check("struct S *const -> struct S *",
        !StructPtrConst.isNull() &&
            !StrippedStructPtrConst.isConstQualified() &&
            StrippedStructPtrConst->isPointerType() &&
            !StrippedStructPtrConst->getPointeeType().isConstQualified());

  clang::QualType FilePtr = VarType("fp");
  clang::QualType StrippedFilePtr =
      llvm2c::stripTopLevelObjectConst(Ctx, FilePtr);
  check("FILE * preserves typedef pointee name",
        !FilePtr.isNull() && StrippedFilePtr == FilePtr &&
            StrippedFilePtr->isPointerType() &&
            llvm::isa<clang::TypedefType>(
                StrippedFilePtr->getPointeeType().getTypePtr()) &&
            printType(Ctx, StrippedFilePtr) == "FILE *");

  clang::QualType CStrAlias = VarType("cs");
  clang::QualType StrippedCStrAlias =
      llvm2c::stripTopLevelObjectConst(Ctx, CStrAlias);
  check("typedef const char *CStr keeps alias and pointee const",
        !CStrAlias.isNull() &&
            StrippedCStrAlias.getTypePtr() == CStrAlias.getTypePtr() &&
            StrippedCStrAlias->getPointeeType().isConstQualified() &&
            printType(Ctx, StrippedCStrAlias) == "CStr");
}

void testUninitializedConstLocalDeclsStripped() {
  llvm::LLVMContext Ctx;
  llvm::Module M("wp18-const-local", Ctx);
  M.setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M.setDataLayout("e-p:64:64");

  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *PtrTy = llvm::PointerType::getUnqual(Ctx);
  auto *FTy = llvm::FunctionType::get(
      llvm::Type::getVoidTy(Ctx), {I64, I64, PtrTy}, /*isVarArg=*/false);
  auto *F = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                   "const_local_decls", M);
  auto ArgIt = F->arg_begin();
  llvm::Argument *Arg0 = &*ArgIt++;
  llvm::Argument *Cond = &*ArgIt++;
  llvm::Argument *Out = &*ArgIt++;

  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  auto *Then = llvm::BasicBlock::Create(Ctx, "then", F);
  auto *Else = llvm::BasicBlock::Create(Ctx, "else", F);
  auto *Merge = llvm::BasicBlock::Create(Ctx, "merge", F);
  llvm::IRBuilder<> Builder(Entry);
  auto *USlot = Builder.CreateAlloca(I64, nullptr, "u_slot");
  auto *PSlot = Builder.CreateAlloca(I64, nullptr, "p_slot");
  auto *CPSlot = Builder.CreateAlloca(I64, nullptr, "cp_slot");
  Builder.CreateStore(Arg0, USlot);
  Builder.CreateStore(llvm::ConstantInt::get(I64, 0), PSlot);
  Builder.CreateStore(llvm::ConstantInt::get(I64, 0), CPSlot);
  // 两个分支块使用同一值：addExprOrStmt 无法折叠，必须落到 cacheExpr 的局部
  // 暂存变量（单分支无条件块会被简化合并）。
  auto *TempConst =
      Builder.CreateAdd(Arg0, llvm::ConstantInt::get(I64, 1), "temp_wide");
  auto *IsZero =
      Builder.CreateICmpEQ(Cond, llvm::ConstantInt::get(I64, 0), "is_zero");
  Builder.CreateCondBr(IsZero, Then, Else);

  Builder.SetInsertPoint(Then);
  auto *ThenVal =
      Builder.CreateAdd(TempConst, llvm::ConstantInt::get(I64, 2), "then_val");
  Builder.CreateStore(ThenVal, Out);
  Builder.CreateBr(Merge);

  Builder.SetInsertPoint(Else);
  auto *Loaded = Builder.CreateLoad(I64, USlot, "loaded");
  auto *ElseVal = Builder.CreateAdd(TempConst, Loaded, "else_val");
  Builder.CreateStore(ElseVal, Out);
  Builder.CreateBr(Merge);

  Builder.SetInsertPoint(Merge);
  Builder.CreateRetVoid();

  auto HT = std::make_unique<llvm2c::HTypeResult>();
  HT->HTCtx = std::make_shared<notdec::ast::HTypeContext>();
  auto *HTCtx = HT->HTCtx.get();

  auto *ConstULong = HTCtx->getIntegerType(true, 64, /*IsUnsigned=*/true);
  auto *ULong = HTCtx->getIntegerType(false, 64, /*IsUnsigned=*/true);
  auto *Record = notdec::ast::RecordDecl::Create(*HTCtx, "wp18_s");
  Record->addField(notdec::ast::FieldDecl{
      .R = {.Start = 0, .Size = 8},
      .Type = ULong,
      .Name = "value",
      .ExplicitName = true,
  });
  auto *RecordTy = HTCtx->getRecordType(false, Record);
  auto *ConstStructPtr = HTCtx->getPointerType(true, 64, RecordTy);
  auto *ConstChar = HTCtx->getIntegerType(true, 8, /*IsUnsigned=*/false);
  auto *ConstCharPtr = HTCtx->getPointerType(false, 64, ConstChar);

  auto SetBoth = [&](llvm::Value *V, notdec::ast::HType *Ty) {
    HT->ValueTypesLower[V] = Ty;
    HT->ValueTypesUpper[V] = Ty;
  };
  SetBoth(USlot, HTCtx->getPointerType(false, 64, ConstULong));
  SetBoth(PSlot, HTCtx->getPointerType(false, 64, ConstStructPtr));
  SetBoth(CPSlot, HTCtx->getPointerType(false, 64, ConstCharPtr));
  SetBoth(TempConst, ConstULong);
  SetBoth(IsZero, HTCtx->getBool());
  SetBoth(ThenVal, ULong);
  SetBoth(Loaded, ULong);
  SetBoth(ElseVal, ULong);

  DecompileResult Result =
      decompileAndCheck(M, std::move(HT), "const_local_decls");

  check("clang syntax has no errors", Result.ClangDiags.find("error:") ==
                                          std::string::npos);
  check("no -Wdefault-const-init-var-unsafe warnings",
        Result.ClangDiags.find("default-const-init-var-unsafe") ==
            std::string::npos);
  check("no read-only assignment diagnostics",
        Result.ClangDiags.find("read-only") == std::string::npos);

  std::string USlotLine = lineContaining(Result.C, "u_slot;");
  std::string PSlotLine = lineContaining(Result.C, "p_slot;");
  std::string CPSlotLine = lineContaining(Result.C, "cp_slot;");
  std::string TempLine = lineContaining(Result.C, "temp_wide;");

  if (USlotLine.empty() || PSlotLine.empty() || CPSlotLine.empty() ||
      TempLine.empty()) {
    llvm::errs() << "----- generated C -----\n" << Result.C
                 << "\n----------------------\n";
  }
  check("u_slot local declaration emitted", !USlotLine.empty());
  check("u_slot strips top-level const from const unsigned long",
        !USlotLine.empty() && USlotLine.find("const") == std::string::npos &&
            USlotLine.find("unsigned long") != std::string::npos);
  check("p_slot local declaration emitted", !PSlotLine.empty());
  check("p_slot strips top-level const from struct S *const",
        !PSlotLine.empty() && PSlotLine.find("const") == std::string::npos &&
            PSlotLine.find("*p_slot;") != std::string::npos);
  check("cp_slot local declaration emitted", !CPSlotLine.empty());
  check("cp_slot keeps pointee const for const char *",
        !CPSlotLine.empty() &&
            CPSlotLine.find("const char *cp_slot;") != std::string::npos);
  check("temp_wide local declaration emitted", !TempLine.empty());
  check("temp_wide strips top-level const from const unsigned long",
        !TempLine.empty() && TempLine.find("const") == std::string::npos &&
            TempLine.find("unsigned long") != std::string::npos);
}

void buildAngrPhiUsedModule(llvm::LLVMContext &Ctx, llvm::Module &M,
                            llvm::PHINode *&OutPhi) {
  M.setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M.setDataLayout("e-p:64:64");

  auto *I1 = llvm::Type::getInt1Ty(Ctx);
  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *FTy = llvm::FunctionType::get(I64, {I1, I64, I64}, false);
  auto *F = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                   "angr_phi_const", M);
  auto ArgIt = F->arg_begin();
  llvm::Argument *Cond = &*ArgIt++;
  llvm::Argument *A = &*ArgIt++;
  llvm::Argument *B = &*ArgIt++;

  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  auto *Then = llvm::BasicBlock::Create(Ctx, "then", F);
  auto *Else = llvm::BasicBlock::Create(Ctx, "else", F);
  auto *Merge = llvm::BasicBlock::Create(Ctx, "merge", F);
  llvm::IRBuilder<> Builder(Entry);
  Builder.CreateCondBr(Cond, Then, Else);
  Builder.SetInsertPoint(Then);
  Builder.CreateBr(Merge);
  Builder.SetInsertPoint(Else);
  Builder.CreateBr(Merge);
  Builder.SetInsertPoint(Merge);
  auto *Phi = Builder.CreatePHI(I64, 2, "phi_wide");
  Phi->addIncoming(A, Then);
  Phi->addIncoming(B, Else);
  // The PHI value is used by a later operation so the cached DeclRefExpr from
  // visitPHINode is consumed after materializePhiRewrites().
  auto *Used = Builder.CreateAdd(Phi, llvm::ConstantInt::get(I64, 1),
                                 "phi_used");
  Builder.CreateRet(Used);
  OutPhi = Phi;
}

void testAngrPhiDemoteConstSlotStripped() {
  llvm::LLVMContext Ctx;
  llvm::Module M("wp18-angr-phi-const", Ctx);
  llvm::PHINode *Phi = nullptr;
  buildAngrPhiUsedModule(Ctx, M, Phi);
  auto HT = std::make_unique<llvm2c::HTypeResult>();
  HT->HTCtx = std::make_shared<notdec::ast::HTypeContext>();
  auto *HTCtx = HT->HTCtx.get();
  auto *ConstULong = HTCtx->getIntegerType(true, 64, /*IsUnsigned=*/true);
  auto *ULong = HTCtx->getIntegerType(false, 64, /*IsUnsigned=*/true);
  HT->ValueTypesLower[Phi] = ConstULong;
  HT->ValueTypesUpper[Phi] = ConstULong;
  llvm::Instruction *Used = nullptr;
  for (llvm::User *U : Phi->users()) {
    if (auto *I = llvm::dyn_cast<llvm::Instruction>(U)) {
      Used = I;
      break;
    }
  }
  check("angr PHI has a later use", Used != nullptr);
  if (Used != nullptr) {
    HT->ValueTypesLower[Used] = ULong;
    HT->ValueTypesUpper[Used] = ULong;
  }

  DecompileResult Result = decompileAndCheck(
      M, std::move(HT), "angr_phi_const",
      llvm2c::SAILRDephicationMode::AngrSharedDephication);
  check("angr PHI clang syntax has no errors",
        Result.ClangDiags.find("error:") == std::string::npos);
  check("angr PHI has no -Wdefault-const-init-var-unsafe warnings",
        Result.ClangDiags.find("default-const-init-var-unsafe") ==
            std::string::npos);
  std::string PhiLine = lineContaining(Result.C, "phi_wide;");
  if (PhiLine.empty() || PhiLine.find("const") != std::string::npos) {
    llvm::errs() << "----- generated C -----\n" << Result.C
                 << "\n----------------------\n";
  }
  check("angr PHI slot declaration emitted", !PhiLine.empty());
  check("angr PHI slot strips top-level const",
        !PhiLine.empty() && PhiLine.find("const") == std::string::npos &&
            PhiLine.find("unsigned long") != std::string::npos);
  check("angr PHI later use emitted without const",
        Result.C.find("phi_wide + 1") != std::string::npos ||
            Result.C.find("phi_wide + 1UL") != std::string::npos);
  std::string UsedLine = lineContaining(Result.C, "phi_used");
  check("angr PHI used local has no const",
        UsedLine.empty() || UsedLine.find("const") == std::string::npos);
}

void testAngrPhiCachedDeclRefTypeConsistent() {
  std::error_code EC;
  llvm::raw_fd_ostream OS("/dev/null", EC);
  std::shared_ptr<clang::ASTUnit> AST{
      llvm2c::buildAST("wp18-angr-phi-ast.c", "x86_64-unknown-linux-gnu")
          .release()};
  std::shared_ptr<llvm2c::ASTManager> AM{
      std::make_shared<llvm2c::ASTManager>(OS, AST)};
  auto Result = std::make_shared<llvm2c::HTypeResult>();
  Result->HTCtx = std::make_shared<notdec::ast::HTypeContext>();
  auto *HTCtx = Result->HTCtx.get();
  auto *ConstULong = HTCtx->getIntegerType(true, 64, /*IsUnsigned=*/true);
  auto *ULong = HTCtx->getIntegerType(false, 64, /*IsUnsigned=*/true);

  llvm::LLVMContext Ctx;
  llvm::Module M("wp18-angr-phi-ast", Ctx);
  llvm::PHINode *Phi = nullptr;
  buildAngrPhiUsedModule(Ctx, M, Phi);
  Result->ValueTypesLower[Phi] = ConstULong;
  Result->ValueTypesUpper[Phi] = ConstULong;
  for (llvm::User *U : Phi->users()) {
    if (auto *I = llvm::dyn_cast<llvm::Instruction>(U)) {
      Result->ValueTypesLower[I] = ULong;
      Result->ValueTypesUpper[I] = ULong;
      break;
    }
  }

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

  check("angr PHI AST input module verifies",
        !llvm::verifyModule(M, &llvm::errs()));
  auto CTR = std::make_shared<llvm2c::ClangTypeResult>(Result, AM);
  CTR->defineDecls();
  llvm2c::Options Opts;
  Opts.structurer = "structured-phoenix";
  Opts.sailrDephicationMode =
      llvm2c::SAILRDephicationMode::AngrSharedDephication;
  llvm2c::CodegenDiagnostics Diags;
  llvm2c::SAContext SCtx(M, MAM, AM, Opts, CTR, Diags);
  SCtx.createDecls();
  llvm::Function *F = M.getFunction("angr_phi_const");
  check("angr PHI AST function present", F != nullptr);
  if (F == nullptr) {
    return;
  }
  llvm2c::SAFuncContext &FCtx = SCtx.getFuncContext(*F);
  FCtx.run();

  auto *Ref =
      llvm::dyn_cast_or_null<clang::DeclRefExpr>(FCtx.getExpr(Phi));
  check("cached PHI DeclRefExpr exists", Ref != nullptr);
  auto *VD =
      Ref != nullptr ? llvm::dyn_cast_or_null<clang::VarDecl>(Ref->getDecl())
                     : nullptr;
  check("cached PHI DeclRefExpr refers to VarDecl", VD != nullptr);
  if (Ref != nullptr && VD != nullptr) {
    check("PHI VarDecl type has no top-level const",
          !VD->getType().isConstQualified());
    check("PHI cached DeclRefExpr type has no top-level const",
          !Ref->getType().isConstQualified());
    check("PHI cached DeclRefExpr type matches VarDecl",
          Ref->getType() == VD->getType());
  }

  class PhiRefCollector
      : public clang::RecursiveASTVisitor<PhiRefCollector> {
  public:
    clang::VarDecl *Target = nullptr;
    int Count = 0;
    bool SawConstOrStale = false;
    bool VisitDeclRefExpr(clang::DeclRefExpr *E) {
      if (E->getDecl() == Target) {
        ++Count;
        if (E->getType().isConstQualified() ||
            E->getType() != Target->getType()) {
          SawConstOrStale = true;
        }
      }
      return true;
    }
  };

  auto *FD = FCtx.getFunctionDecl();
  check("angr PHI AST function body exists",
        FD != nullptr && FD->getBody() != nullptr);
  if (VD != nullptr && FD != nullptr && FD->getBody() != nullptr) {
    PhiRefCollector Collector;
    Collector.Target = VD;
    Collector.TraverseStmt(FD->getBody());
    check("PHI slot is used by later AST statements", Collector.Count >= 1);
    check("all PHI DeclRefExprs have no const and match VarDecl",
          !Collector.SawConstOrStale);
  }
}

} // namespace

int main() {
  testPrecedenceMappingAndNeedParen();
  testPrecedenceIntegration();
  testStripTopLevelObjectConst();
  testUninitializedConstLocalDeclsStripped();
  testAngrPhiDemoteConstSlotStripped();
  testAngrPhiCachedDeclRefTypeConsistent();
  llvm::errs() << "cgen-wp18-regression-test: " << Passed << " checks passed\n";
  return 0;
}
