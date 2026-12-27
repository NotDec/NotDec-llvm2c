// Regression tests for pointer-difference code generation:
//   1a: `sub i64 %p, %q` with both operands recovered as pointers and an
//       integer expected result must subtract in pointer-width unsigned
//       arithmetic and then cast to the expected type, rather than casting
//       each pointer to a narrow integer.
//   1b: frozen-IR shape `sub iN (trunc iM %p), (trunc iM %q)` must also
//       rebuild the subtraction from the pointer-width sources, using the
//       real trunc use-site type keys.
//   B2: when the IR result is narrower than pointer width, the pointer-width
//       difference must be truncated to the IR width before the final cast.
//
// Every generated C file is checked with clang -fsyntax-only and must report
// 0 errors and no -Wpointer-to-int-cast / -Wint-to-pointer-cast warnings.

#include "notdec-llvm2c/Interface.h"
#include "notdec-llvm2c/StructuralAnalysis.h"
#include "notdec-llvm2c/TypeManager.h"

#include <notdec-backends/Core/ExtValuePtr.h>

#include <cstdio>
#include <cstdlib>
#include <fstream>
#include <iterator>
#include <memory>
#include <string>

#include <unistd.h>

#include <llvm/Analysis/CGSCCPassManager.h>
#include <llvm/Analysis/LoopAnalysisManager.h>
#include <llvm/IR/Attributes.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/GlobalVariable.h>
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

bool contains(const std::string &Hay, const char *Needle) {
  return Hay.find(Needle) != std::string::npos;
}

void checkContains(const char *What, const std::string &C, const char *Needle) {
  const bool Ok = contains(C, Needle);
  if (!Ok) {
    llvm::errs() << "missing \"" << Needle << "\" in generated C:\n"
                 << C << "\n";
  }
  check(What, Ok);
}

void checkNotContains(const char *What, const std::string &C,
                      const char *Needle) {
  const bool Ok = !contains(C, Needle);
  if (!Ok) {
    llvm::errs() << "unexpected \"" << Needle << "\" in generated C:\n"
                 << C << "\n";
  }
  check(What, Ok);
}

std::size_t countOccurrences(const std::string &Hay, const char *Needle) {
  std::size_t Count = 0;
  const std::string N(Needle);
  for (std::size_t Pos = Hay.find(N); Pos != std::string::npos;
       Pos = Hay.find(N, Pos + N.size())) {
    ++Count;
  }
  return Count;
}

std::string tempPath(const char *Suffix) {
  static int Counter = 0;
  return "/tmp/notdec-pointer-diff-" + std::to_string(::getpid()) + "-" +
         std::to_string(Counter++) + Suffix;
}

struct DecompileResult {
  std::string C;
  std::string ClangDiags;
  int ClangRc = -1;
};

DecompileResult decompileAndCheck(llvm::Module &M,
                                  std::unique_ptr<llvm2c::HTypeResult> HT,
                                  const char *Label) {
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
  std::string Cmd =
      std::string(ClangPath) +
      " -fsyntax-only -x c -Wpointer-to-int-cast -Wint-to-pointer-cast " +
      CPath + " 2> " + LogPath;
  Result.ClangRc = std::system(Cmd.c_str());
  {
    std::ifstream In(LogPath);
    Result.ClangDiags.assign((std::istreambuf_iterator<char>(In)),
                             std::istreambuf_iterator<char>());
  }
  std::remove(LogPath.c_str());
  std::remove(CPath.c_str());

  const bool HasErrorDiag = contains(Result.ClangDiags, "error:");
  const bool HasPtrToIntWarn =
      contains(Result.ClangDiags, "-Wpointer-to-int-cast");
  const bool HasIntToPtrWarn =
      contains(Result.ClangDiags, "-Wint-to-pointer-cast");
  if (Result.ClangRc != 0 || HasErrorDiag || HasPtrToIntWarn ||
      HasIntToPtrWarn) {
    llvm::errs() << "[" << Label << "] clang rc=" << Result.ClangRc
                 << " diagnostics:\n"
                 << Result.ClangDiags << "\n----- generated C -----\n"
                 << Result.C << "\n----------------------\n";
  }
  check("clang -fsyntax-only -x c reports 0 errors",
        Result.ClangRc == 0 && !HasErrorDiag);
  check("clang diagnostics have 0 -Wpointer-to-int-cast warnings",
        !HasPtrToIntWarn);
  check("clang diagnostics have 0 -Wint-to-pointer-cast warnings",
        !HasIntToPtrWarn);
  return Result;
}

std::unique_ptr<llvm2c::HTypeResult> makeHT() {
  auto HT = std::make_unique<llvm2c::HTypeResult>();
  HT->HTCtx = std::make_shared<notdec::ast::HTypeContext>();
  return HT;
}

struct HTTypes {
  HType *CharPtr;
  HType *Int32;
  HType *Long;
  HType *Bool;

  explicit HTTypes(notdec::ast::HTypeContext *Ctx) {
    CharPtr = Ctx->getPointerType(false, 64, Ctx->getChar());
    Int32 = Ctx->getIntegerType(false, 32, /*IsUnsigned=*/false);
    Long = Ctx->getIntegerType(false, 64, /*IsUnsigned=*/false);
    Bool = Ctx->getBool();
  }
};

void setType(llvm2c::HTypeResult &HT, llvm::Value *V, HType *Ty) {
  HT.ValueTypesLower[V] = Ty;
  HT.ValueTypesUpper[V] = Ty;
}

void setTypeKey(llvm2c::HTypeResult &HT, const notdec::ExtValuePtr &Key,
                HType *Ty) {
  HT.ValueTypesLower[Key] = Ty;
  HT.ValueTypesUpper[Key] = Ty;
}

void initModule(llvm::Module &M) {
  M.setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M.setDataLayout("e-p:64:64");
}

void testSubPtrDiffCodegen() {
  llvm::LLVMContext Ctx;
  llvm::Module M("pointer-diff-1a", Ctx);
  initModule(M);

  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *I32 = llvm::Type::getInt32Ty(Ctx);
  auto *FTy = llvm::FunctionType::get(I32, {I64, I64}, false);
  auto *F = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                   "ptr_diff_sub", M);
  auto *P = F->getArg(0);
  auto *Q = F->getArg(1);
  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  llvm::IRBuilder<> Builder(Entry);
  auto *Diff = Builder.CreateSub(P, Q, "diff");
  auto *Narrow = Builder.CreateTrunc(Diff, I32, "narrow");
  Builder.CreateRet(Narrow);

  auto HT = makeHT();
  HTTypes Ty(HT->HTCtx.get());
  setType(*HT, P, Ty.CharPtr);
  setType(*HT, Q, Ty.CharPtr);
  setType(*HT, Diff, Ty.Int32);
  setType(*HT, Narrow, Ty.Int32);

  DecompileResult R =
      decompileAndCheck(M, std::move(HT), "ptr_diff_sub");
  checkContains("1a generated C has pointer-width subtraction",
                R.C, "(unsigned long)");
  checkContains("1a generated C subtracts arg0 in pointer width",
                R.C, "(unsigned long)arg0");
  checkContains("1a generated C subtracts arg1 in pointer width",
                R.C, "(unsigned long)arg1");
  checkNotContains("1a generated C does not cast arg0 directly to int",
                   R.C, "(int)arg0");
  checkNotContains("1a generated C does not cast arg1 directly to int",
                   R.C, "(int)arg1");
}

void testTruncatedPtrDiffCodegen() {
  llvm::LLVMContext Ctx;
  llvm::Module M("pointer-diff-1b", Ctx);
  initModule(M);

  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *I32 = llvm::Type::getInt32Ty(Ctx);
  auto *FTy = llvm::FunctionType::get(I32, {I64, I64}, false);
  auto *F = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                   "trunc_ptr_diff", M);
  auto *P = F->getArg(0);
  auto *Q = F->getArg(1);
  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  llvm::IRBuilder<> Builder(Entry);
  auto *L = Builder.CreateTrunc(P, I32, "l");
  auto *R = Builder.CreateTrunc(Q, I32, "r");
  auto *Diff = Builder.CreateSub(L, R, "d");
  Builder.CreateRet(Diff);

  auto HT = makeHT();
  HTTypes Ty(HT->HTCtx.get());
  setType(*HT, P, Ty.CharPtr);
  setType(*HT, Q, Ty.CharPtr);
  setType(*HT, L, Ty.Int32);
  setType(*HT, R, Ty.Int32);
  setType(*HT, Diff, Ty.Int32);

  DecompileResult Rst =
      decompileAndCheck(M, std::move(HT), "trunc_ptr_diff");
  checkContains("1b generated C has pointer-width subtraction",
                Rst.C, "(unsigned long)");
  checkContains("1b generated C subtracts arg0 in pointer width",
                Rst.C, "(unsigned long)arg0");
  checkContains("1b generated C subtracts arg1 in pointer width",
                Rst.C, "(unsigned long)arg1");
  checkNotContains("1b generated C does not cast arg0 directly to int",
                   Rst.C, "(int)arg0");
  checkNotContains("1b generated C does not cast arg1 directly to int",
                   Rst.C, "(int)arg1");
  checkContains("1b narrower result is truncated to unsigned int",
                Rst.C, "(unsigned int)");
}

void testTruncatedPtrDiffLongExpected() {
  llvm::LLVMContext Ctx;
  llvm::Module M("pointer-diff-1b-long", Ctx);
  initModule(M);

  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *I32 = llvm::Type::getInt32Ty(Ctx);
  auto *FTy = llvm::FunctionType::get(I64, {I64, I64}, false);
  auto *F = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                   "trunc_ptr_diff_long", M);
  auto *P = F->getArg(0);
  auto *Q = F->getArg(1);
  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  llvm::IRBuilder<> Builder(Entry);
  auto *L = Builder.CreateTrunc(P, I32, "l");
  auto *R = Builder.CreateTrunc(Q, I32, "r");
  auto *Diff = Builder.CreateSub(L, R, "d");
  auto *Z = Builder.CreateZExt(Diff, I64, "z");
  Builder.CreateRet(Z);

  auto HT = makeHT();
  HTTypes Ty(HT->HTCtx.get());
  setType(*HT, P, Ty.CharPtr);
  setType(*HT, Q, Ty.CharPtr);
  setType(*HT, L, Ty.Long);
  setType(*HT, R, Ty.Long);
  setType(*HT, Diff, Ty.Long);
  setType(*HT, Z, Ty.Long);

  DecompileResult Res =
      decompileAndCheck(M, std::move(HT), "trunc_ptr_diff_long");
  checkContains("1b long generated C has pointer-width subtraction",
                Res.C, "(unsigned long)");
  checkContains("1b long generated C truncates difference to unsigned int",
                Res.C, "(unsigned int)");
  checkContains("1b long generated C converts to long after truncation",
                Res.C, "(long)((unsigned int)");
  check("1b long generated C does not leak un-truncated pointer-width diff",
        Res.C.find("(long)((unsigned long)") == std::string::npos);
}

void testBoolPtrDiffCodegen() {
  llvm::LLVMContext Ctx;
  llvm::Module M("pointer-diff-1b-bool", Ctx);
  initModule(M);

  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *I8 = llvm::Type::getInt8Ty(Ctx);
  auto *FTy = llvm::FunctionType::get(I8, {I64, I64}, false);
  auto *F = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                   "trunc_ptr_diff_bool", M);
  auto *P = F->getArg(0);
  auto *Q = F->getArg(1);
  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  llvm::IRBuilder<> Builder(Entry);
  auto *L = Builder.CreateTrunc(P, I8, "l");
  auto *R = Builder.CreateTrunc(Q, I8, "r");
  auto *Diff = Builder.CreateSub(L, R, "d");
  Builder.CreateRet(Diff);

  auto HT = makeHT();
  HTTypes Ty(HT->HTCtx.get());
  setType(*HT, P, Ty.CharPtr);
  setType(*HT, Q, Ty.CharPtr);
  setType(*HT, L, Ty.Long);
  setType(*HT, R, Ty.Long);
  setType(*HT, Diff, Ty.Bool);
  notdec::ExtValuePtr RetKey = notdec::ReturnValue{F, 0};
  setTypeKey(*HT, RetKey, Ty.Bool);

  DecompileResult Res =
      decompileAndCheck(M, std::move(HT), "trunc_ptr_diff_bool");
  checkContains("1b bool generated C has pointer-width subtraction",
                Res.C, "(unsigned long)");
  checkContains("1b bool generated C truncates to unsigned char first",
                Res.C, "unsigned char");
  checkContains("1b bool generated C converts truncated value to _Bool",
                Res.C, "(_Bool)((unsigned char)");
  checkNotContains(
      "1b bool generated C does not apply truthiness to pointer-width diff",
      Res.C, "(_Bool)((unsigned long)");
}

void testNarrowSubPtrDiffMode1a() {
  llvm::LLVMContext Ctx;
  llvm::Module M("pointer-diff-1a-narrow", Ctx);
  initModule(M);

  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *I32 = llvm::Type::getInt32Ty(Ctx);
  auto *FTy = llvm::FunctionType::get(I64, {I32, I32}, false);
  auto *F = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                   "narrow_ptr_diff", M);
  auto *P = F->getArg(0);
  auto *Q = F->getArg(1);
  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  llvm::IRBuilder<> Builder(Entry);
  auto *Diff = Builder.CreateSub(P, Q, "d");
  auto *Z = Builder.CreateZExt(Diff, I64, "z");
  Builder.CreateRet(Z);

  auto HT = makeHT();
  HTTypes Ty(HT->HTCtx.get());
  setType(*HT, P, Ty.CharPtr);
  setType(*HT, Q, Ty.CharPtr);
  setType(*HT, Diff, Ty.Long);
  setType(*HT, Z, Ty.Long);

  DecompileResult R =
      decompileAndCheck(M, std::move(HT), "narrow_ptr_diff");
  checkContains("1a narrow generated C has pointer-width subtraction",
                R.C, "(unsigned long)");
  checkContains("1a narrow generated C truncates difference to unsigned int",
                R.C, "(unsigned int)");
  checkContains("1a narrow generated C converts to long after truncation",
                R.C, "(long)((unsigned int)");
  checkNotContains("1a narrow generated C does not cast pointer directly to int",
                   R.C, "(int)arg0");
  check("1a narrow generated C does not leak un-truncated pointer-width diff",
        R.C.find("(long)((unsigned long)") == std::string::npos);
}

void testMultiUseTruncRejected() {
  llvm::LLVMContext Ctx;
  llvm::Module M("pointer-diff-multi-use", Ctx);
  initModule(M);

  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *I32 = llvm::Type::getInt32Ty(Ctx);
  auto *FTy = llvm::FunctionType::get(I64, {I64, I64}, false);
  auto *F = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                   "multi_use_diff", M);
  auto *P = F->getArg(0);
  auto *Q = F->getArg(1);
  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  llvm::IRBuilder<> Builder(Entry);
  auto *L = Builder.CreateTrunc(P, I32, "l");
  auto *R = Builder.CreateTrunc(Q, I32, "r");
  auto *Diff = Builder.CreateSub(L, R, "d");
  auto *Extra = Builder.CreateAdd(Diff, L, "extra");
  auto *Z = Builder.CreateZExt(Extra, I64, "z");
  Builder.CreateRet(Z);

  auto HT = makeHT();
  HTTypes Ty(HT->HTCtx.get());
  setType(*HT, P, Ty.CharPtr);
  setType(*HT, Q, Ty.CharPtr);
  setType(*HT, L, Ty.Long);
  setType(*HT, R, Ty.Long);
  setType(*HT, Diff, Ty.Long);
  setType(*HT, Extra, Ty.Long);
  setType(*HT, Z, Ty.Long);

  DecompileResult Res =
      decompileAndCheck(M, std::move(HT), "multi_use_diff");
  checkNotContains("multi-use rejection does not rebuild pointer-width sub",
                   Res.C, "(unsigned long)");
  checkContains("multi-use rejection keeps fallback long cast",
                Res.C, "(long)arg0");
}

void testCallSourceRejected() {
  llvm::LLVMContext Ctx;
  llvm::Module M("pointer-diff-call", Ctx);
  initModule(M);

  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *I32 = llvm::Type::getInt32Ty(Ctx);
  auto *CalleeTy = llvm::FunctionType::get(I64, {}, false);
  auto *Callee = llvm::Function::Create(
      CalleeTy, llvm::GlobalValue::ExternalLinkage, "get_ptr", M);
  Callee->setDoesNotAccessMemory();
  Callee->setDoesNotThrow();

  auto *FTy = llvm::FunctionType::get(I64, {I64}, false);
  auto *F = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                   "call_source_diff", M);
  auto *Q = F->getArg(0);
  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  llvm::IRBuilder<> Builder(Entry);
  auto *P = Builder.CreateCall(Callee, llvm::ArrayRef<llvm::Value *>{}, "p");
  auto *L = Builder.CreateTrunc(P, I32, "l");
  auto *R = Builder.CreateTrunc(Q, I32, "r");
  auto *Diff = Builder.CreateSub(L, R, "d");
  auto *Z = Builder.CreateZExt(Diff, I64, "z");
  Builder.CreateRet(Z);

  auto HT = makeHT();
  HTTypes Ty(HT->HTCtx.get());
  setType(*HT, P, Ty.CharPtr);
  setType(*HT, Q, Ty.CharPtr);
  setType(*HT, L, Ty.Long);
  setType(*HT, R, Ty.Long);
  setType(*HT, Diff, Ty.Long);
  setType(*HT, Z, Ty.Long);

  DecompileResult Res =
      decompileAndCheck(M, std::move(HT), "call_source_diff");
  checkNotContains("call-source rejection does not rebuild pointer-width sub",
                   Res.C, "(unsigned long)");
  checkContains("call-source rejection keeps fallback long shape",
                Res.C, "(long)arg0");
  check("call-source rejection evaluates call once",
        countOccurrences(Res.C, "get_ptr(") == 2);
}

void testLoadSourceRejected() {
  llvm::LLVMContext Ctx;
  llvm::Module M("pointer-diff-load", Ctx);
  initModule(M);

  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *I32 = llvm::Type::getInt32Ty(Ctx);
  auto *SlotTy = llvm::PointerType::getUnqual(Ctx);
  auto *FTy = llvm::FunctionType::get(I64, {SlotTy, I64}, false);
  auto *F = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                   "load_source_diff", M);
  auto *Slot = F->getArg(0);
  auto *Q = F->getArg(1);
  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  llvm::IRBuilder<> Builder(Entry);
  auto *P = Builder.CreateLoad(I64, Slot, "p");
  auto *L = Builder.CreateTrunc(P, I32, "l");
  auto *R = Builder.CreateTrunc(Q, I32, "r");
  auto *Diff = Builder.CreateSub(L, R, "d");
  auto *Z = Builder.CreateZExt(Diff, I64, "z");
  Builder.CreateRet(Z);

  auto HT = makeHT();
  HTTypes Ty(HT->HTCtx.get());
  auto *LongPtr = HT->HTCtx->getPointerType(false, 64, Ty.Long);
  setType(*HT, Slot, LongPtr);
  setType(*HT, P, Ty.CharPtr);
  setType(*HT, Q, Ty.CharPtr);
  setType(*HT, L, Ty.Long);
  setType(*HT, R, Ty.Long);
  setType(*HT, Diff, Ty.Long);
  setType(*HT, Z, Ty.Long);

  DecompileResult Res =
      decompileAndCheck(M, std::move(HT), "load_source_diff");
  checkNotContains("load-source rejection does not rebuild pointer-width sub",
                   Res.C, "(unsigned long)");
}

void testConstantPointerOperands() {
  llvm::LLVMContext Ctx;
  llvm::Module M("pointer-diff-const-ptrs", Ctx);
  initModule(M);

  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *I32 = llvm::Type::getInt32Ty(Ctx);
  auto *I8 = llvm::Type::getInt8Ty(Ctx);
  auto *G1 = new llvm::GlobalVariable(
      M, I8, false, llvm::GlobalValue::ExternalLinkage,
      llvm::ConstantInt::get(I8, 0), "g1");
  auto *G2 = new llvm::GlobalVariable(
      M, I8, false, llvm::GlobalValue::ExternalLinkage,
      llvm::ConstantInt::get(I8, 0), "g2");

  auto *FTy = llvm::FunctionType::get(I32, {}, false);
  auto *F = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                   "const_ptr_diff", M);
  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  llvm::IRBuilder<> Builder(Entry);
  llvm::Constant *P = llvm::ConstantExpr::getPtrToInt(G1, I64);
  llvm::Constant *Q = llvm::ConstantExpr::getPtrToInt(G2, I64);
  auto *L = new llvm::TruncInst(P, I32, "l", Entry);
  auto *R = new llvm::TruncInst(Q, I32, "r", Entry);
  auto *Diff = Builder.CreateSub(L, R, "d");
  Builder.CreateRet(Diff);

  auto HT = makeHT();
  HTTypes Ty(HT->HTCtx.get());
  notdec::ExtValuePtr PKey = notdec::getExtValuePtr(P, L, 0);
  notdec::ExtValuePtr QKey = notdec::getExtValuePtr(Q, R, 0);
  setTypeKey(*HT, PKey, Ty.CharPtr);
  setTypeKey(*HT, QKey, Ty.CharPtr);
  setType(*HT, L, Ty.Int32);
  setType(*HT, R, Ty.Int32);
  setType(*HT, Diff, Ty.Int32);

  DecompileResult Res =
      decompileAndCheck(M, std::move(HT), "const_ptr_diff");
  checkContains("constant pointer Mode 1b rebuilds pointer-width subtraction",
                Res.C, "(unsigned long)");
  checkContains("constant pointer Mode 1b truncates to unsigned int",
                Res.C, "(unsigned int)");
  checkContains("constant pointer P resolves to g1 with use-site key",
                Res.C, "&g1");
  checkContains("constant pointer Q resolves to g2 with use-site key",
                Res.C, "&g2");
}

} // namespace

int main() {
  check("clang executable exists", ::access(ClangPath, X_OK) == 0);
  testSubPtrDiffCodegen();
  testTruncatedPtrDiffCodegen();
  testTruncatedPtrDiffLongExpected();
  testBoolPtrDiffCodegen();
  testNarrowSubPtrDiffMode1a();
  testMultiUseTruncRejected();
  testCallSourceRejected();
  testLoadSourceRejected();
  testConstantPointerOperands();
  llvm::errs() << "pointer-diff-codegen-test: " << Passed
               << " checks passed, " << Failed << " failed\n";
  return Failed == 0 ? 0 : 1;
}
