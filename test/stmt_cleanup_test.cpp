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
#include <sstream>
#include <string>
#include <vector>

#include <llvm/IR/Constants.h>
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

std::unique_ptr<llvm::Module>
makeLoadClobberModule(llvm::LLVMContext &Ctx, bool CrossBlock) {
  auto M = std::make_unique<llvm::Module>("load-clobber", Ctx);
  M->setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M->setDataLayout("e-p:64:64");

  auto *VoidTy = llvm::Type::getVoidTy(Ctx);
  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *PtrTy = llvm::PointerType::getUnqual(Ctx);
  auto *F = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {I64}, false),
      llvm::GlobalValue::ExternalLinkage,
      CrossBlock ? "cross_block_loop_clobber" : "same_block_slot_clobber",
      *M);
  llvm::Argument *Arg = F->getArg(0);
  Arg->setName("arg");

  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  llvm::IRBuilder<> B(Entry);
  auto *Slot = B.CreateAlloca(I64, nullptr, "slot");
  Slot->setAlignment(llvm::Align(8));
  B.CreateStore(Arg, Slot);

  if (!CrossBlock) {
    auto *Reload = B.CreateLoad(I64, Slot, "reload");
    auto *Offset = B.CreateAdd(Reload, llvm::ConstantInt::get(I64, 112),
                               "offset");
    auto *Addr = B.CreateIntToPtr(Offset, PtrTy, "addr");
    auto *Next = B.CreateLoad(I64, Addr, "next");
    auto *Cond =
        B.CreateICmpEQ(Next, llvm::ConstantInt::get(I64, 0), "cond");
    B.CreateStore(Next, Slot);
    auto *Zero = llvm::BasicBlock::Create(Ctx, "zero", F);
    auto *NonZero = llvm::BasicBlock::Create(Ctx, "nonzero", F);
    B.CreateCondBr(Cond, Zero, NonZero);
    B.SetInsertPoint(Zero);
    B.CreateRetVoid();
    B.SetInsertPoint(NonZero);
    B.CreateRetVoid();
    return M;
  }

  auto *Init = B.CreateLoad(I64, Slot, "init");
  auto *Skip = B.CreateICmpEQ(Init, llvm::ConstantInt::get(I64, 0), "skip");
  auto *Exit = llvm::BasicBlock::Create(Ctx, "exit", F);
  auto *Header = llvm::BasicBlock::Create(Ctx, "header", F);
  auto *Mid = llvm::BasicBlock::Create(Ctx, "mid", F);
  auto *Latch = llvm::BasicBlock::Create(Ctx, "latch", F);
  B.CreateCondBr(Skip, Exit, Header);

  B.SetInsertPoint(Header);
  auto *Reload = B.CreateLoad(I64, Slot, "reload");
  auto *Flag = B.CreateICmpEQ(Reload, llvm::ConstantInt::get(I64, 42),
                              "flag");
  B.CreateCondBr(Flag, Mid, Latch);

  B.SetInsertPoint(Mid);
  auto *MidVal =
      B.CreateAdd(Reload, llvm::ConstantInt::get(I64, 1), "midval");
  B.CreateBr(Latch);

  B.SetInsertPoint(Latch);
  auto *Offset =
      B.CreateAdd(Reload, llvm::ConstantInt::get(I64, 112), "offset");
  auto *Addr = B.CreateIntToPtr(Offset, PtrTy, "addr");
  auto *Next = B.CreateLoad(I64, Addr, "next");
  auto *Cond = B.CreateICmpEQ(Next, llvm::ConstantInt::get(I64, 0), "cond");
  B.CreateStore(Next, Slot);
  B.CreateCondBr(Cond, Exit, Header);

  B.SetInsertPoint(Exit);
  B.CreateRetVoid();
  (void)MidVal;
  return M;
}

std::unique_ptr<llvm::Module> makeDoWhileModule(llvm::LLVMContext &Ctx) {
  auto M = std::make_unique<llvm::Module>("dowhile", Ctx);
  M->setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M->setDataLayout("e-p:64:64");

  auto *VoidTy = llvm::Type::getVoidTy(Ctx);
  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *F = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {I64}, false),
      llvm::GlobalValue::ExternalLinkage, "dowhile_early_transfers", *M);
  llvm::Argument *Arg = F->getArg(0);
  Arg->setName("arg");

  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  auto *Header = llvm::BasicBlock::Create(Ctx, "header", F);
  auto *Body = llvm::BasicBlock::Create(Ctx, "body", F);
  auto *Latch = llvm::BasicBlock::Create(Ctx, "latch", F);
  auto *Exit = llvm::BasicBlock::Create(Ctx, "exit", F);

  llvm::IRBuilder<> B(Entry);
  auto *Slot = B.CreateAlloca(I64, nullptr, "slot");
  Slot->setAlignment(llvm::Align(8));
  B.CreateStore(Arg, Slot);
  B.CreateBr(Header);

  B.SetInsertPoint(Header);
  auto *Reload = B.CreateLoad(I64, Slot, "reload");
  auto *Early = B.CreateICmpEQ(Reload, llvm::ConstantInt::get(I64, 777),
                               "early");
  B.CreateCondBr(Early, Exit, Body);

  B.SetInsertPoint(Body);
  auto *Early2 = B.CreateICmpEQ(Reload, llvm::ConstantInt::get(I64, 888),
                                "early2");
  B.CreateCondBr(Early2, Header, Latch);

  B.SetInsertPoint(Latch);
  auto *Next = B.CreateAdd(Reload, llvm::ConstantInt::get(I64, 1), "next");
  B.CreateStore(Next, Slot);
  auto *Cond =
      B.CreateICmpEQ(Next, llvm::ConstantInt::get(I64, 0), "cond");
  B.CreateCondBr(Cond, Exit, Header);

  B.SetInsertPoint(Exit);
  B.CreateRetVoid();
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

std::vector<std::string> trimmedLines(const std::string &Text) {
  std::vector<std::string> Lines;
  std::istringstream In(Text);
  std::string Line;
  while (std::getline(In, Line)) {
    std::size_t Begin = Line.find_first_not_of(" \t\r");
    if (Begin == std::string::npos) {
      Lines.push_back("");
      continue;
    }
    std::size_t End = Line.find_last_not_of(" \t\r");
    Lines.push_back(Line.substr(Begin, End - Begin + 1));
  }
  return Lines;
}

bool hasRedundantLoopTailIf(const std::string &C) {
  std::vector<std::string> Lines = trimmedLines(C);
  for (std::size_t I = 0; I + 3 < Lines.size(); ++I) {
    const std::string &Cond = Lines[I];
    if (Cond.rfind("if (", 0) != 0 ||
        Cond.back() != '{') {
      continue;
    }
    bool ThenBreakElseContinue =
        Lines[I + 1] == "break;" && Lines[I + 2] == "} else {" &&
        Lines[I + 3] == "continue;";
    bool ThenContinueElseBreak =
        Lines[I + 1] == "continue;" && Lines[I + 2] == "} else {" &&
        Lines[I + 3] == "break;";
    if (ThenBreakElseContinue || ThenContinueElseBreak) {
      return true;
    }
  }
  return false;
}

// After an assignment that overwrites `slot`, the generated C must not
// dereference `slot + 112` again (that would read through the newly stored
// value instead of the pre-store slot value).
bool hasSlotDerefAfterClobber(const std::string &C) {
  bool AfterClobber = false;
  bool SawClobber = false;
  for (const std::string &Line : trimmedLines(C)) {
    bool HasSlot = Line.find("slot") != std::string::npos;
    bool HasOffset = Line.find("112") != std::string::npos;
    if (AfterClobber && HasSlot && HasOffset) {
      return true;
    }
    if (HasSlot && HasOffset && Line.find("slot =") != std::string::npos) {
      AfterClobber = true;
      SawClobber = true;
    }
  }
  return !SawClobber;
}

unsigned countOccurrences(const std::string &Text, const std::string &Needle) {
  unsigned Count = 0;
  std::size_t Pos = 0;
  while ((Pos = Text.find(Needle, Pos)) != std::string::npos) {
    ++Count;
    Pos += Needle.size();
  }
  return Count;
}

void testLoadExprCanCloneDependencies(bool CrossBlock) {
  llvm::LLVMContext Ctx;
  std::unique_ptr<llvm::Module> M = makeLoadClobberModule(Ctx, CrossBlock);
  std::string Path = tempPath(".c");
  std::string C = decompile(*M, true, Path);
  std::string Label =
      CrossBlock ? "[cross-block loop] " : "[same-block] ";

  check((Label + "output is non-empty").c_str(), !C.empty());
  check((Label + "cached load temp exists").c_str(),
        C.find("next =") != std::string::npos);
  check((Label + "no deref of slot+112 after slot overwrite").c_str(),
        !hasSlotDerefAfterClobber(C));
  if (CrossBlock) {
    check((Label + "do-while loop is rendered").c_str(),
          C.find("do {") != std::string::npos &&
              C.find("} while (") != std::string::npos);
    check((Label + "do-while condition uses cached load").c_str(),
          C.find("} while (next") != std::string::npos);
  } else {
    check((Label + "branch condition uses cached load").c_str(),
          C.find("if (next") != std::string::npos);
  }
  check((Label + "generated C passes clang -fsyntax-only").c_str(),
        clangSyntaxOk(Path, Label.c_str()));
  std::remove(Path.c_str());
}

void testDoWhileTailIfCleanup() {
  llvm::LLVMContext Ctx;
  std::unique_ptr<llvm::Module> M = makeDoWhileModule(Ctx);
  std::string Path = tempPath(".c");
  std::string C = decompile(*M, true, Path);
  const char *Prefix = "[dowhile] ";
  std::string Label;

  Label = Prefix;
  Label += "output is non-empty";
  check(Label.c_str(), !C.empty());

  Label = Prefix;
  Label += "do-while loop is rendered";
  check(Label.c_str(), C.find("do {") != std::string::npos &&
                           C.find("} while (") != std::string::npos);

  Label = Prefix;
  Label += "no redundant tail if/break/else/continue";
  check(Label.c_str(), !hasRedundantLoopTailIf(C));

  Label = Prefix;
  Label += "early break is preserved";
  check(Label.c_str(),
        countOccurrences(C, "break;") == 1 &&
            C.find("if (slot == 777L)") != std::string::npos);

  Label = Prefix;
  Label += "early continue is preserved";
  check(Label.c_str(),
        countOccurrences(C, "continue;") == 1 &&
            C.find("if (slot == 888L)") != std::string::npos);

  Label = Prefix;
  Label += "loop condition is unchanged";
  std::string WhileLine;
  for (const std::string &Line : trimmedLines(C)) {
    if (Line.find("while (") != std::string::npos) {
      WhileLine = Line;
      break;
    }
  }
  check(Label.c_str(), WhileLine.find("next") != std::string::npos &&
                           WhileLine.find("!= 0L") != std::string::npos);

  Label = Prefix;
  Label += "generated C passes clang -fsyntax-only";
  check(Label.c_str(), clangSyntaxOk(Path, Label.c_str()));
  std::remove(Path.c_str());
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
  testLoadExprCanCloneDependencies(false);
  testLoadExprCanCloneDependencies(true);
  testDoWhileTailIfCleanup();
  llvm::errs() << "stmt-cleanup-test: " << Passed << " checks passed\n";
  return 0;
}
