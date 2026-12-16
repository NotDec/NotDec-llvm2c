// 回归测试：demoteSSAFixHT 不得把 bottom HType 直接包成 PointerType(bottom)。
//
// fortune print_probabilities 的 cur_node（i64 PHI）恢复类型为
// lower=bottom:64, upper=struct fortune_node*。旧实现把 lower 包装成
// PointerType(bottom:64)，导致 HTypeResult::getDefaultValueType 的
// bottom->upper 回退失效：降级出的局部变量按 long 输出，字段访问无法折叠为
// `->`。本测试构造最小的同形 IR：i64 PHI 的 lower=bottom:64、upper=struct
// foo*，循环体里通过 add i64 %phi, 8 + inttoptr + load 访问字段，断言
// decompileModule 后局部变量声明为 struct foo* 且字段访问折叠为 `->`。

#include "notdec-llvm2c/Interface.h"

#include <cassert>
#include <cstdio>
#include <cstdlib>
#include <fstream>
#include <iterator>
#include <memory>
#include <string>

#include <llvm/Analysis/CGSCCPassManager.h>
#include <llvm/Analysis/LoopAnalysisManager.h>
#include <llvm/IR/BasicBlock.h>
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

bool startsWith(const std::string &Text, const char *Prefix) {
  return Text.compare(0, std::char_traits<char>::length(Prefix), Prefix) == 0;
}

bool endsWith(const std::string &Text, const char *Suffix) {
  std::size_t Len = std::char_traits<char>::length(Suffix);
  return Text.size() >= Len &&
         Text.compare(Text.size() - Len, Len, Suffix) == 0;
}

bool clangSyntaxOk(const std::string &Path) {
  std::string Cmd = std::string(ClangPath) + " -fsyntax-only -x c " + Path;
  int Rc = std::system(Cmd.c_str());
  if (Rc != 0) {
    llvm::errs() << "FAIL: clang -fsyntax-only failed (rc=" << Rc << ")\n";
  }
  return Rc == 0;
}

void testDemotePhiBottomLowerFallsBackToUpperStructPtr() {
  llvm::LLVMContext Ctx;
  llvm::Module M("phi-demote-bottom-htype-test", Ctx);
  M.setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M.setDataLayout("e-p:64:64");

  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *I32 = llvm::Type::getInt32Ty(Ctx);
  auto *FTy = llvm::FunctionType::get(llvm::Type::getVoidTy(Ctx), {I64},
                                      /*isVarArg=*/false);
  auto *F = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                   "phi_loop_walk", M);
  llvm::Value *Head = F->getArg(0);

  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  auto *Loop = llvm::BasicBlock::Create(Ctx, "loop", F);
  auto *Latch = llvm::BasicBlock::Create(Ctx, "latch", F);
  auto *Exit = llvm::BasicBlock::Create(Ctx, "exit", F);

  llvm::IRBuilder<> Builder(Entry);
  Builder.CreateCondBr(Builder.CreateICmpEQ(Head, Builder.getInt64(0)),
                       Exit, Loop);

  Builder.SetInsertPoint(Loop);
  auto *Cur = Builder.CreatePHI(I64, 2, "cur");
  Cur->addIncoming(Head, Entry);

  auto *Field0Addr = Builder.CreateIntToPtr(Cur, Builder.getPtrTy(), "f0.addr");
  auto *Field0 = Builder.CreateLoad(I32, Field0Addr, "f0");
  auto *NextOff = Builder.CreateAdd(Cur, Builder.getInt64(8), "next.off");
  auto *NextPtr =
      Builder.CreateIntToPtr(NextOff, Builder.getPtrTy(), "next.ptr");
  auto *Next = Builder.CreateLoad(I64, NextPtr, "next");
  auto *Done = Builder.CreateICmpEQ(Next, Builder.getInt64(0), "done");
  Builder.CreateCondBr(Done, Exit, Latch);

  Builder.SetInsertPoint(Latch);
  Cur->addIncoming(Next, Latch);
  Builder.CreateBr(Loop);

  Builder.SetInsertPoint(Exit);
  Builder.CreateRetVoid();

  assert(!llvm::verifyModule(M, &llvm::errs()));

  auto HT = std::make_unique<llvm2c::HTypeResult>();
  HT->HTCtx = std::make_shared<notdec::ast::HTypeContext>();
  auto *HTCtx = HT->HTCtx.get();

  auto *I32Ty = HTCtx->getIntegerType(false, 32, /*IsUnsigned=*/false);
  auto *BoolTy = HTCtx->getBool();
  auto *Record = notdec::ast::RecordDecl::Create(*HTCtx, "foo");
  auto *FooPtr = HTCtx->getPointerType(
      false, 64, HTCtx->getRecordType(false, Record));
  Record->addField(notdec::ast::FieldDecl{
      .R = {.Start = 0, .Size = 4},
      .Type = I32Ty,
      .Name = "value",
      .ExplicitName = true,
  });
  Record->addField(notdec::ast::FieldDecl{
      .R = {.Start = 8, .Size = 8},
      .Type = FooPtr,
      .Name = "next",
      .ExplicitName = true,
  });

  auto *Bottom64 = HTCtx->getBottomType(false, 64);
  auto *FooPtrSlot = HTCtx->getDualPointerType(false, 64, FooPtr, nullptr);
  auto SetBoth = [&](llvm::Value *V, notdec::ast::HType *Ty) {
    HT->ValueTypesLower[V] = Ty;
    HT->ValueTypesUpper[V] = Ty;
  };

  SetBoth(Head, FooPtr);
  // 核心形状：PHI lower 是 bottom:64，upper 是 struct foo*。
  HT->ValueTypesLower[Cur] = Bottom64;
  HT->ValueTypesUpper[Cur] = FooPtr;
  SetBoth(Field0Addr, FooPtr);
  HT->ValueTypesLower[Field0] = Bottom64;
  HT->ValueTypesUpper[Field0] = I32Ty;
  HT->ValueTypesLower[NextOff] = Bottom64;
  HT->ValueTypesUpper[NextOff] = FooPtrSlot;
  HT->ValueTypesLower[NextPtr] = Bottom64;
  HT->ValueTypesUpper[NextPtr] = FooPtrSlot;
  SetBoth(Next, FooPtr);
  SetBoth(Done, BoolTy);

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

  std::string Path = "/tmp/notdec-phi-demote-bottom-htype.c";
  std::error_code EC;
  llvm::raw_fd_ostream Out(Path, EC);
  assert(!EC && "cannot open output C file");

  llvm2c::Options Opts;
  Opts.structurer = "structured-phoenix";
  llvm2c::decompileModule(M, MAM, Out, std::move(Opts), std::move(HT));
  Out.flush();
  Out.close();

  std::ifstream In(Path);
  std::string C((std::istreambuf_iterator<char>(In)),
                std::istreambuf_iterator<char>());

  check("output is non-empty", !C.empty());

  // 只看函数定义体里的局部声明，避免把前置声明/形参或结构体定义里的
  // `struct foo *next;` 误当成局部变量。
  std::string Body;
  auto DefPos = C.rfind("phi_loop_walk(");
  if (DefPos != std::string::npos) {
    auto BracePos = C.find('{', DefPos);
    if (BracePos != std::string::npos) {
      Body = C.substr(BracePos);
    }
  }

  bool HasStructFooPtrLocal = false;
  bool HasLongLocal = false;
  bool HasArrowAccess = false;
  std::size_t Pos = 0;
  while (Pos < Body.size()) {
    std::size_t End = Body.find('\n', Pos);
    if (End == std::string::npos) {
      End = Body.size();
    }
    std::string Line = Body.substr(Pos, End - Pos);
    std::size_t First = Line.find_first_not_of(" \t");
    if (First != std::string::npos) {
      std::string Trimmed = Line.substr(First);
      if (Trimmed.find("struct foo *") != std::string::npos &&
          endsWith(Trimmed, ";") &&
          Trimmed.find("(*") == std::string::npos) {
        HasStructFooPtrLocal = true;
      }
      if ((startsWith(Trimmed, "long ") ||
           startsWith(Trimmed, "unsigned long ")) &&
          endsWith(Trimmed, ";")) {
        HasLongLocal = true;
      }
      if (Line.find("->") != std::string::npos) {
        HasArrowAccess = true;
      }
    }
    Pos = End + 1;
  }

  check("demoted phi local is declared as struct foo *",
        HasStructFooPtrLocal);
  check("demoted phi local is no longer long", !HasLongLocal);
  check("field access folds to ->", HasArrowAccess);
  check("generated C passes LLVM 22 clang -fsyntax-only", clangSyntaxOk(Path));

  if (!HasStructFooPtrLocal || HasLongLocal || !HasArrowAccess) {
    llvm::errs() << "----- generated C -----\n" << C << "\n----------------------\n";
  }
  std::remove(Path.c_str());
}

} // namespace

int main() {
  testDemotePhiBottomLowerFallsBackToUpperStructPtr();
  llvm::errs() << "phi-demote-bottom-htype-test: " << Passed
               << " checks passed\n";
  return 0;
}
