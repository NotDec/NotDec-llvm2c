// 回归测试：native_frame.keep 伪保活调用与死 alloca 的语句级清理。
//
// 1. notdec.register.native_frame.keep 调用不得生成 C 调用，也不得生成
//    extern 前置声明；
// 2. entry 非数组 alloca 若只被该类保活/元数据调用（含经由
//    bitcast/addrspacecast 中转）使用，不生成局部变量声明；
// 3. 有真实 load/store 使用的 alloca 仍保留声明。

#include "notdec-llvm2c/Interface.h"

#include <cassert>
#include <cstdio>
#include <cstdlib>
#include <fstream>
#include <iterator>
#include <memory>
#include <string>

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

#include <unistd.h>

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
  return "/tmp/notdec-stmt-cleanup-" + std::to_string(::getpid()) + "-" +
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

std::unique_ptr<llvm::Module> makeModule(llvm::LLVMContext &Ctx) {
  auto M = std::make_unique<llvm::Module>("stmt-cleanup", Ctx);
  M->setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M->setDataLayout("e-p:64:64");

  auto *VoidTy = llvm::Type::getVoidTy(Ctx);
  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *PtrTy = llvm::PointerType::getUnqual(Ctx);
  auto *PtrAS1Ty = llvm::PointerType::get(Ctx, 1);

  auto *Keep = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {PtrTy}, false),
      llvm::GlobalValue::ExternalLinkage, "notdec.register.native_frame.keep",
      *M);
  auto *NormalExtern = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {I64}, false),
      llvm::GlobalValue::ExternalLinkage, "normal_extern", *M);
  auto *LifetimeStartP0 = llvm::Intrinsic::getOrInsertDeclaration(
      M.get(), llvm::Intrinsic::lifetime_start, {PtrTy});
  auto *DbgKeepaliveP1 = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {PtrAS1Ty}, false),
      llvm::GlobalValue::ExternalLinkage, "llvm.dbg.keepalive.p1", *M);

  auto *F = llvm::Function::Create(
      llvm::FunctionType::get(I64, {I64}, false),
      llvm::GlobalValue::ExternalLinkage, "keep_cleanup", *M);
  llvm::Argument *X = F->getArg(0);
  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  llvm::IRBuilder<> Builder(Entry);

  auto *DeadStack =
      Builder.CreateAlloca(llvm::ArrayType::get(llvm::Type::getInt8Ty(Ctx), 8),
                           nullptr, "dead_stack_native_keep");
  DeadStack->setAlignment(llvm::Align(16));
  Builder.CreateCall(Keep, {DeadStack});

  auto *LifetimeSlot =
      Builder.CreateAlloca(I64, nullptr, "lifetime_only_slot");
  Builder.CreateCall(LifetimeStartP0, {LifetimeSlot});

  auto *CastSlot = Builder.CreateAlloca(I64, nullptr, "cast_chain_slot");
  auto *Cast = Builder.CreateAddrSpaceCast(
      CastSlot, PtrAS1Ty, "cast_chain_as1");
  Builder.CreateCall(DbgKeepaliveP1, {Cast});

  auto *UsedSlot = Builder.CreateAlloca(I64, nullptr, "used_slot");
  Builder.CreateStore(X, UsedSlot);
  llvm::Value *Loaded = Builder.CreateLoad(I64, UsedSlot, "used_slot_value");
  Builder.CreateCall(NormalExtern, {X});
  Builder.CreateRet(Loaded);

  return M;
}

std::string decompile(llvm::Module &M, bool FilterUnused,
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
  llvm2c::Options Opts;
  Opts.structurer = "structured-phoenix";
  Opts.filterUnusedDefinitions = FilterUnused;
  llvm2c::decompileModule(M, MAM, Out, std::move(Opts), nullptr);
  Out.flush();
  Out.close();

  std::ifstream In(Path);
  return std::string((std::istreambuf_iterator<char>(In)),
                     std::istreambuf_iterator<char>());
}

void testKeepaliveCleanup(bool FilterUnused) {
  llvm::LLVMContext Ctx;
  std::unique_ptr<llvm::Module> M = makeModule(Ctx);
  std::string Path = tempPath(".c");
  std::string C = decompile(*M, FilterUnused, Path);
  const char *Prefix = FilterUnused ? "[filter] " : "[all] ";
  std::string Label;

  Label = Prefix;
  Label += "output is non-empty";
  check(Label.c_str(), !C.empty());

  Label = Prefix;
  Label += "keep call is omitted";
  check(Label.c_str(), C.find("notdec_register_native_frame_keep") ==
                           std::string::npos);

  Label = Prefix;
  Label += "dead keep-only alloca is omitted";
  check(Label.c_str(), C.find("dead_stack_native_keep") == std::string::npos);

  Label = Prefix;
  Label += "lifetime-only alloca is omitted";
  check(Label.c_str(), C.find("lifetime_only_slot") == std::string::npos);

  Label = Prefix;
  Label += "cast-chain lifetime-only alloca is omitted";
  check(Label.c_str(), C.find("cast_chain_slot") == std::string::npos);

  Label = Prefix;
  Label += "used alloca is kept";
  check(Label.c_str(), C.find("used_slot") != std::string::npos);

  Label = Prefix;
  Label += "normal extern declaration is kept";
  check(Label.c_str(), C.find("normal_extern") != std::string::npos);

  Label = Prefix;
  Label += "generated C passes clang -fsyntax-only";
  bool SyntaxOk = clangSyntaxOk(Path, Label.c_str());
  check(Label.c_str(), SyntaxOk);
  std::remove(Path.c_str());
}

} // namespace

int main() {
  testKeepaliveCleanup(false);
  testKeepaliveCleanup(true);
  llvm::errs() << "stmt-cleanup-test: " << Passed << " checks passed\n";
  return 0;
}
