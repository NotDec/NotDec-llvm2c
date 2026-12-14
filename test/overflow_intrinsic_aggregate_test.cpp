// 回归测试：llvm.{sadd,uadd,ssub,usub,smul,umul}.with.overflow.* 存在非
// extractvalue 用户（典型是经 phi + demoteSSA 降成 aggregate store）时，
// 必须把 { T, i1 } 结果物化成 CompoundLiteralExpr，而不是返回空表达式并
// 在 TypeBuilder::checkCast 解引用空指针崩溃。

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

#include <fcntl.h>
#include <unistd.h>

#include <clang/AST/ASTContext.h>
#include <clang/AST/Expr.h>
#include <llvm/Analysis/CGSCCPassManager.h>
#include <llvm/Analysis/LoopAnalysisManager.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/Intrinsics.h>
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

std::string tempPath(const char *Suffix) {
  static int Counter = 0;
  return "/tmp/notdec-overflow-intrinsic-" + std::to_string(::getpid()) +
         "-" + std::to_string(Counter++) + Suffix;
}

size_t countOccurrences(const std::string &Haystack,
                        const std::string &Needle) {
  size_t Count = 0;
  size_t Pos = 0;
  while ((Pos = Haystack.find(Needle, Pos)) != std::string::npos) {
    ++Count;
    Pos += Needle.size();
  }
  return Count;
}

void configureModule(llvm::Module &M) {
  M.setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M.setDataLayout("e-p:64:64");
}

// 捕获 decompileModule 期间的 stderr/llvm::errs，用于断言没有
// "ExprBuilder: unhandled instruction" 等日志。
struct StderrCapture {
  int Saved = -1;
  int Fd = -1;
  std::string Path = tempPath(".log");

  StderrCapture() {
    llvm::errs().flush();
    std::fflush(stderr);
    Saved = ::dup(2);
    Fd = ::open(Path.c_str(), O_CREAT | O_WRONLY | O_TRUNC, 0600);
    if (Fd >= 0) {
      ::dup2(Fd, 2);
    }
  }

  std::string finish() {
    llvm::errs().flush();
    std::fflush(stderr);
    if (Saved >= 0) {
      ::dup2(Saved, 2);
      ::close(Saved);
      Saved = -1;
    }
    if (Fd >= 0) {
      ::close(Fd);
      Fd = -1;
    }
    std::ifstream In(Path);
    std::string Log((std::istreambuf_iterator<char>(In)),
                    std::istreambuf_iterator<char>());
    std::remove(Path.c_str());
    return Log;
  }

  ~StderrCapture() {
    if (Saved >= 0) {
      llvm::errs().flush();
      std::fflush(stderr);
      ::dup2(Saved, 2);
      ::close(Saved);
    }
    if (Fd >= 0) {
      ::close(Fd);
    }
  }
};

std::string decompileToFile(llvm::Module &M, llvm2c::Options Opts,
                            const std::string &Path) {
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

  if (llvm::verifyModule(M, &llvm::errs())) {
    llvm::errs() << "input module does not verify\n";
    return {};
  }

  std::error_code EC;
  llvm::raw_fd_ostream Out(Path, EC);
  if (EC) {
    llvm::errs() << "cannot open output C file: " << EC.message() << "\n";
    return {};
  }
  llvm2c::decompileModule(M, MAM, Out, std::move(Opts), nullptr);
  Out.flush();
  Out.close();

  std::ifstream In(Path);
  return std::string((std::istreambuf_iterator<char>(In)),
                     std::istreambuf_iterator<char>());
}

struct DecompileResult {
  std::string C;
  std::string Log;
};

DecompileResult decompileWithLog(llvm::Module &M, llvm2c::Options Opts,
                                 const std::string &Path) {
  StderrCapture Capture;
  std::string C = decompileToFile(M, std::move(Opts), Path);
  std::string Log = Capture.finish();
  return {std::move(C), std::move(Log)};
}

bool clangSyntaxOk(const std::string &Path, const char *Label) {
  std::string Cmd =
      std::string(ClangPath) + " -fsyntax-only -x c " + Path;
  int Rc = std::system(Cmd.c_str());
  if (Rc != 0) {
    llvm::errs() << "FAIL: " << Label
                 << ": clang -fsyntax-only failed (rc=" << Rc << ")\n";
  }
  return Rc == 0;
}

void addPhiOverflowFunction(llvm::Module &M, llvm::Intrinsic::ID ID,
                            const char *Name) {
  auto &Ctx = M.getContext();
  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *I1 = llvm::Type::getInt1Ty(Ctx);
  auto *Intrinsic = llvm::Intrinsic::getOrInsertDeclaration(&M, ID, {I64});
  auto *AggTy = Intrinsic->getReturnType();
  auto *FTy = llvm::FunctionType::get(I64, {I64, I64, I1}, false);
  auto *F =
      llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage, Name, M);
  auto ArgIt = F->arg_begin();
  auto *A = &*ArgIt++;
  auto *B = &*ArgIt++;
  auto *Cond = &*ArgIt++;

  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  auto *Then = llvm::BasicBlock::Create(Ctx, "then", F);
  auto *Else = llvm::BasicBlock::Create(Ctx, "else", F);
  auto *Merge = llvm::BasicBlock::Create(Ctx, "merge", F);

  llvm::IRBuilder<> Builder(Entry);
  Builder.CreateCondBr(Cond, Then, Else);
  Builder.SetInsertPoint(Then);
  auto *X0 = Builder.CreateCall(Intrinsic, {A, B}, "ov.then");
  Builder.CreateBr(Merge);
  Builder.SetInsertPoint(Else);
  auto *X1 = Builder.CreateCall(Intrinsic, {A, B}, "ov.else");
  Builder.CreateBr(Merge);
  Builder.SetInsertPoint(Merge);
  auto *Phi = Builder.CreatePHI(AggTy, 2, "ov.phi");
  Phi->addIncoming(X0, Then);
  Phi->addIncoming(X1, Else);
  auto *Val = Builder.CreateExtractValue(Phi, 0, "ov.value");
  auto *Flag = Builder.CreateExtractValue(Phi, 1, "ov.flag");
  auto *FlagExt = Builder.CreateZExt(Flag, I64, "ov.flag.ext");
  auto *Sum = Builder.CreateAdd(Val, FlagExt, "ov.sum");
  Builder.CreateRet(Sum);
}

void addDirectStoreOverflowFunction(llvm::Module &M, const char *Name) {
  auto &Ctx = M.getContext();
  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *PtrTy = llvm::PointerType::get(Ctx, 0);
  auto *Intrinsic = llvm::Intrinsic::getOrInsertDeclaration(
      &M, llvm::Intrinsic::uadd_with_overflow, {I64});
  auto *AggTy = Intrinsic->getReturnType();
  auto *FTy = llvm::FunctionType::get(I64, {I64, I64, PtrTy}, false);
  auto *F =
      llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage, Name, M);
  auto ArgIt = F->arg_begin();
  auto *A = &*ArgIt++;
  auto *B = &*ArgIt++;
  auto *Out = &*ArgIt++;

  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  llvm::IRBuilder<> Builder(Entry);
  auto *X = Builder.CreateCall(Intrinsic, {A, B}, "ov.direct");
  Builder.CreateStore(X, Out);
  auto *Loaded = Builder.CreateLoad(AggTy, Out, "ov.loaded");
  auto *Val = Builder.CreateExtractValue(Loaded, 0, "ov.value");
  auto *Flag = Builder.CreateExtractValue(Loaded, 1, "ov.flag");
  auto *FlagExt = Builder.CreateZExt(Flag, I64, "ov.flag.ext");
  auto *Sum = Builder.CreateAdd(Val, FlagExt, "ov.sum");
  Builder.CreateRet(Sum);
}

struct TypeBuilderFixture {
  std::error_code EC;
  llvm::raw_fd_ostream OS{"/dev/null", EC};
  std::shared_ptr<clang::ASTUnit> AST{
      llvm2c::buildAST("overflow-intrinsic-test.c", "x86_64-unknown-linux-gnu")
          .release()};
  std::shared_ptr<llvm2c::ASTManager> AM{
      std::make_shared<llvm2c::ASTManager>(OS, AST)};
  std::shared_ptr<llvm2c::HTypeResult> Result{
      std::make_shared<llvm2c::HTypeResult>()};
  std::shared_ptr<notdec::ast::HTypeContext> HTCtx{
      std::make_shared<notdec::ast::HTypeContext>()};

  llvm::LLVMContext LLVMCtx;
  llvm::Module Module{"overflow-intrinsic-test", LLVMCtx};
  llvm::ModuleAnalysisManager MAM;
  llvm2c::CodegenDiagnostics Diags;
  std::shared_ptr<llvm2c::ClangTypeResult> CTR;
  std::unique_ptr<llvm2c::SAContext> SCtx;

  TypeBuilderFixture() {
    Module.setDataLayout("e-p:64:64");
    Result->HTCtx = HTCtx;
    CTR = std::make_shared<llvm2c::ClangTypeResult>(Result, AM);
    CTR->defineDecls();
    llvm2c::Options Opts;
    SCtx = std::make_unique<llvm2c::SAContext>(Module, MAM, AM, Opts, CTR,
                                               Diags);
  }

  clang::ASTContext &clangCtx() { return AM->getASTContext(); }
  llvm2c::TypeBuilder &TB() { return SCtx->getTypeBuilder(); }
};

} // namespace

int main() {
  // 空指针防御：checkCast / getNoCast 不再对 nullptr 解引用。
  {
    TypeBuilderFixture F;
    check("TypeBuilder::checkCast(nullptr, int) returns nullptr",
          F.TB().checkCast(nullptr, F.clangCtx().IntTy) == nullptr);
    check("getNoCast(nullptr) returns nullptr",
          llvm2c::getNoCast(nullptr) == nullptr);
  }

  // 6 种 overflow intrinsic 经 phi { i64, i1 } + demoteSSA 变成 aggregate
  // store，在完整 decompileModule 下不能崩溃，且输出包含对应 helper 调用。
  {
    struct Case {
      llvm::Intrinsic::ID ID;
      const char *Name;
      const char *Helper;
    };
    const Case Cases[] = {
        {llvm::Intrinsic::sadd_with_overflow, "phi_sadd",
         "llvm_sadd_is_overflow_i64"},
        {llvm::Intrinsic::uadd_with_overflow, "phi_uadd",
         "llvm_uadd_is_overflow_i64"},
        {llvm::Intrinsic::ssub_with_overflow, "phi_ssub",
         "llvm_ssub_is_overflow_i64"},
        {llvm::Intrinsic::usub_with_overflow, "phi_usub",
         "llvm_usub_is_overflow_i64"},
        {llvm::Intrinsic::smul_with_overflow, "phi_smul",
         "llvm_smul_is_overflow_i64"},
        {llvm::Intrinsic::umul_with_overflow, "phi_umul",
         "llvm_umul_is_overflow_i64"},
    };

    llvm::LLVMContext Ctx;
    llvm::Module M("overflow-phi-aggregate", Ctx);
    configureModule(M);
    for (const Case &C : Cases) {
      addPhiOverflowFunction(M, C.ID, C.Name);
    }
    addDirectStoreOverflowFunction(M, "direct_store_uadd");

    llvm2c::Options Opts;
    Opts.structurer = "structured-phoenix";
    std::string Path = tempPath(".c");
    DecompileResult R = decompileWithLog(M, std::move(Opts), Path);
    check("phi/decompose generated C is non-empty", !R.C.empty());
    for (const Case &C : Cases) {
      std::string HelperCall = std::string(C.Helper) + "(";
      std::string What = std::string("phi output calls ") + C.Helper;
      check(What.c_str(), R.C.find(HelperCall) != std::string::npos);
    }
    check("phi output contains direct store uadd helper",
          R.C.find("llvm_uadd_is_overflow_i64(") != std::string::npos);
    check("phi decompile log has no unhandled instruction",
          R.Log.find("unhandled instruction") == std::string::npos);
    check("phi decompile log has no Cannot handle warning",
          R.Log.find("Cannot handle") == std::string::npos);
    check("phi generated C clang -fsyntax-only ok",
          clangSyntaxOk(Path, "phi-aggregate"));
    std::remove(Path.c_str());
  }

  // 直接 extractvalue 快路径：不构造 aggregate CompoundLiteralExpr，
  // value-only 函数不产生 overflow helper，flag-only 函数只产生一次调用。
  {
    llvm::LLVMContext Ctx;
    llvm::Module M("overflow-extractvalue-fastpath", Ctx);
    configureModule(M);
    auto *I64 = llvm::Type::getInt64Ty(Ctx);
    auto *Intrinsic = llvm::Intrinsic::getOrInsertDeclaration(
        &M, llvm::Intrinsic::sadd_with_overflow, {I64});
    auto *FTy = llvm::FunctionType::get(I64, {I64, I64}, false);

    {
      auto *F = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                       "fast_value_only", M);
      auto ArgIt = F->arg_begin();
      auto *A = &*ArgIt++;
      auto *B = &*ArgIt++;
      auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
      llvm::IRBuilder<> Builder(Entry);
      auto *S = Builder.CreateCall(Intrinsic, {A, B}, "s");
      auto *V = Builder.CreateExtractValue(S, 0, "v");
      Builder.CreateRet(V);
    }
    {
      auto *F = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                       "fast_both", M);
      auto ArgIt = F->arg_begin();
      auto *A = &*ArgIt++;
      auto *B = &*ArgIt++;
      auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
      llvm::IRBuilder<> Builder(Entry);
      auto *S = Builder.CreateCall(Intrinsic, {A, B}, "s");
      auto *V = Builder.CreateExtractValue(S, 0, "v");
      auto *O = Builder.CreateExtractValue(S, 1, "o");
      auto *OE = Builder.CreateZExt(O, I64, "oe");
      Builder.CreateRet(Builder.CreateAdd(V, OE, "r"));
    }

    llvm2c::Options Opts;
    Opts.structurer = "structured-phoenix";
    std::string Path = tempPath(".c");
    DecompileResult R = decompileWithLog(M, std::move(Opts), Path);
    check("fast path generated C is non-empty", !R.C.empty());
    check("fast path output has no unhandled instruction",
          R.Log.find("unhandled instruction") == std::string::npos);
    // 仅剩一次声明 + fast_both 里的一次 flag 调用：value-only 快路径没有
    // 触发 aggregate 物化（否则会多出 helper 调用和 struct 复合字面量）。
    check("fast path emits exactly declaration + one helper call",
          countOccurrences(R.C, "llvm_sadd_is_overflow_i64(") == 2);
    check("fast path has no aggregate compound literal struct",
          R.C.find("struct ") == std::string::npos);
    check("fast path generated C clang -fsyntax-only ok",
          clangSyntaxOk(Path, "extractvalue-fastpath"));
    std::remove(Path.c_str());
  }

  llvm::errs() << "overflow-intrinsic-aggregate-test: " << Passed
               << " checks passed\n";
  return 0;
}
