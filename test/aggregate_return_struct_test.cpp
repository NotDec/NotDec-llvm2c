// 回归测试：LLVM 聚合结构体返回值与通用字面量 StructType。
//
// 1. 函数返回聚合 `{ i64, i64 }`，即使 HTypeResult 中存在
//    ReturnValue{F, 0} / ReturnValue{F, 1} 两个标量槽，函数签名也必须保持
//    具名 struct；调用点临时变量类型为 struct，extractvalue 生成
//    temp.field_0/field_1，函数体 insertvalue 返回 struct 复合字面量。
// 2. 通用字面量结构体（`{ i64, i32, i64 }`）在函数返回、参数和局部
//    insertvalue 复合字面量多处复用时，必须分配统一 tag 名并输出文件作用域
//    前向声明 + 单一定义，不能出现 `struct (unnamed)` 或重定义。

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
  return "/tmp/notdec-aggregate-return-" + std::to_string(::getpid()) + "-" +
         std::to_string(Counter++) + Suffix;
}

void configureModule(llvm::Module &M) {
  M.setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M.setDataLayout("e-p:64:64");
}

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

struct DecompileResult {
  std::string C;
  std::string Log;
};

DecompileResult decompileWithLog(
    llvm::Module &M, llvm2c::Options Opts,
    std::unique_ptr<llvm2c::HTypeResult> HT, const std::string &Path) {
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

  StderrCapture Capture;
  llvm2c::decompileModule(M, MAM, Out, std::move(Opts), std::move(HT));
  Out.flush();
  Out.close();
  std::string Log = Capture.finish();

  std::ifstream In(Path);
  std::string C((std::istreambuf_iterator<char>(In)),
                std::istreambuf_iterator<char>());
  return {std::move(C), std::move(Log)};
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

bool hasLineContainingAll(const std::string &Text, const char *A,
                          const char *B) {
  size_t Pos = 0;
  while (Pos < Text.size()) {
    size_t End = Text.find('\n', Pos);
    if (End == std::string::npos) {
      End = Text.size();
    }
    std::string Line = Text.substr(Pos, End - Pos);
    if (Line.find(A) != std::string::npos &&
        Line.find(B) != std::string::npos) {
      return true;
    }
    Pos = End + 1;
  }
  return false;
}

int countStructDefinitions(const std::string &Text) {
  int Count = 0;
  size_t Pos = 0;
  while (Pos < Text.size()) {
    size_t End = Text.find('\n', Pos);
    if (End == std::string::npos) {
      End = Text.size();
    }
    std::string Line = Text.substr(Pos, End - Pos);
    size_t Start = Line.find_first_not_of(" \t");
    if (Start != std::string::npos &&
        Line.compare(Start, 13, "struct struct") == 0 &&
        Line.find('{') != std::string::npos &&
        Line.find('(') == std::string::npos) {
      ++Count;
    }
    Pos = End + 1;
  }
  return Count;
}

void testAggregateReturnWithScalarReturnSlots() {
  llvm::LLVMContext Ctx;
  llvm::Module M("aggregate-return", Ctx);
  configureModule(M);

  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *I1 = llvm::Type::getInt1Ty(Ctx);
  auto *Agg2 = llvm::StructType::get(Ctx, {I64, I64});

  // { i64, i64 } multi-return function built with an insertvalue chain.
  auto *RetFTy = llvm::FunctionType::get(Agg2, {I64, I64}, false);
  auto *RetF = llvm::Function::Create(RetFTy,
                                      llvm::GlobalValue::ExternalLinkage,
                                      "multi_ret", M);
  {
    auto ArgIt = RetF->arg_begin();
    auto *A = &*ArgIt++;
    auto *B = &*ArgIt++;
    auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", RetF);
    llvm::IRBuilder<> Builder(Entry);
    llvm::Value *V0 =
        Builder.CreateInsertValue(llvm::UndefValue::get(Agg2), A, {0});
    llvm::Value *V1 = Builder.CreateInsertValue(V0, B, {1});
    Builder.CreateRet(V1);
  }

  // Caller uses the call result across blocks so visitCallInst caches it in a
  // temp variable, then extracts both fields with extractvalue.
  auto *CallerFTy = llvm::FunctionType::get(I64, {I64, I64, I1}, false);
  auto *Caller = llvm::Function::Create(
      CallerFTy, llvm::GlobalValue::ExternalLinkage, "caller", M);
  llvm::CallInst *Call = nullptr;
  {
    auto ArgIt = Caller->arg_begin();
    auto *A = &*ArgIt++;
    auto *B = &*ArgIt++;
    auto *Cond = &*ArgIt++;
    auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", Caller);
    auto *Then = llvm::BasicBlock::Create(Ctx, "then", Caller);
    auto *Else = llvm::BasicBlock::Create(Ctx, "else", Caller);
    auto *Merge = llvm::BasicBlock::Create(Ctx, "merge", Caller);
    llvm::IRBuilder<> Builder(Entry);
    Call = Builder.CreateCall(RetF, {A, B}, "agg");
    Builder.CreateCondBr(Cond, Then, Else);
    Builder.SetInsertPoint(Then);
    auto *F0 = Builder.CreateExtractValue(Call, {0}, "f0");
    Builder.CreateBr(Merge);
    Builder.SetInsertPoint(Else);
    auto *F1 = Builder.CreateExtractValue(Call, {1}, "f1");
    Builder.CreateBr(Merge);
    Builder.SetInsertPoint(Merge);
    auto *P0 = Builder.CreatePHI(I64, 2, "p0");
    P0->addIncoming(F0, Then);
    P0->addIncoming(llvm::ConstantInt::get(I64, 0), Else);
    auto *P1 = Builder.CreatePHI(I64, 2, "p1");
    P1->addIncoming(llvm::ConstantInt::get(I64, 0), Then);
    P1->addIncoming(F1, Else);
    Builder.CreateRet(Builder.CreateAdd(P0, P1, "sum"));
  }

  auto HT = std::make_unique<llvm2c::HTypeResult>();
  HT->HTCtx = std::make_shared<notdec::ast::HTypeContext>();
  auto *U64 =
      HT->HTCtx->getIntegerType(false, 64, /*IsUnsigned=*/true);
  for (int Index : {0, 1}) {
    notdec::ReturnValue RV{RetF, Index};
    HT->ValueTypesLower[RV] = U64;
    HT->ValueTypesUpper[RV] = U64;
  }
  // Simulate a scalar recovered type on the aggregate call value itself; the
  // call lowering must not cast the whole aggregate result to u64.
  HT->ValueTypesLower[Call] = U64;
  HT->ValueTypesUpper[Call] = U64;

  llvm2c::Options Opts;
  Opts.structurer = "structured-phoenix";
  std::string Path = tempPath(".c");
  DecompileResult R = decompileWithLog(M, std::move(Opts), std::move(HT), Path);
  check("aggregate return output is non-empty", !R.C.empty());
  check("aggregate return output has no struct (unnamed)",
        R.C.find("struct (unnamed)") == std::string::npos);
  check("aggregate return declaration returns named struct",
        hasLineContainingAll(R.C, "multi_ret(", "struct struct_"));
  check("aggregate return output accesses field_0",
        R.C.find(".field_0") != std::string::npos);
  check("aggregate return output accesses field_1",
        R.C.find(".field_1") != std::string::npos);
  check("aggregate return log has no unhandled instruction",
        R.Log.find("unhandled instruction") == std::string::npos);
  check("aggregate return generated C clang -fsyntax-only ok",
        clangSyntaxOk(Path, "aggregate-return"));
  if (R.C.empty() || R.C.find("struct (unnamed)") != std::string::npos) {
    llvm::errs() << "----- output -----\n" << R.C << "\n------------------\n";
  }
  std::remove(Path.c_str());
}

void testGenericLiteralStructReuse() {
  llvm::LLVMContext Ctx;
  llvm::Module M("generic-literal-struct", Ctx);
  configureModule(M);

  auto *I32 = llvm::Type::getInt32Ty(Ctx);
  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *Agg3 = llvm::StructType::get(Ctx, {I64, I32, I64});

  // Return position: compound literal from insertvalue chain.
  auto *RetF = llvm::Function::Create(
      llvm::FunctionType::get(Agg3, {I64, I32, I64}, false),
      llvm::GlobalValue::ExternalLinkage, "triple_ret", M);
  {
    auto ArgIt = RetF->arg_begin();
    auto *A = &*ArgIt++;
    auto *B = &*ArgIt++;
    auto *C = &*ArgIt++;
    auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", RetF);
    llvm::IRBuilder<> Builder(Entry);
    llvm::Value *V0 =
        Builder.CreateInsertValue(llvm::UndefValue::get(Agg3), A, {0});
    llvm::Value *V1 = Builder.CreateInsertValue(V0, B, {1});
    llvm::Value *V2 = Builder.CreateInsertValue(V1, C, {2});
    Builder.CreateRet(V2);
  }

  // Parameter position + return position.
  auto *IdentityF = llvm::Function::Create(
      llvm::FunctionType::get(Agg3, {Agg3}, false),
      llvm::GlobalValue::ExternalLinkage, "triple_identity", M);
  {
    auto *V = &*IdentityF->arg_begin();
    auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", IdentityF);
    llvm::IRBuilder<> Builder(Entry);
    Builder.CreateRet(V);
  }

  // Local compound literal from insertvalue chain stored into a local slot.
  auto *LocalF = llvm::Function::Create(
      llvm::FunctionType::get(I64, {I64, I32, I64}, false),
      llvm::GlobalValue::ExternalLinkage, "triple_local", M);
  {
    auto ArgIt = LocalF->arg_begin();
    auto *A = &*ArgIt++;
    auto *B = &*ArgIt++;
    auto *C = &*ArgIt++;
    auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", LocalF);
    llvm::IRBuilder<> Builder(Entry);
    auto *Slot = Builder.CreateAlloca(Agg3, nullptr, "slot");
    llvm::Value *V0 =
        Builder.CreateInsertValue(llvm::UndefValue::get(Agg3), A, {0});
    llvm::Value *V1 = Builder.CreateInsertValue(V0, B, {1});
    llvm::Value *V2 = Builder.CreateInsertValue(V1, C, {2});
    Builder.CreateStore(V2, Slot);
    llvm::Value *Loaded = Builder.CreateLoad(Agg3, Slot, "loaded");
    llvm::Value *F2 = Builder.CreateExtractValue(Loaded, {2}, "f2");
    Builder.CreateRet(F2);
  }

  // Caller reuses the same literal struct type across call arg/return and
  // extractvalue uses, ensuring it cannot be anonymous-inlined.
  auto *Caller = llvm::Function::Create(
      llvm::FunctionType::get(I64, {I64, I32, I64}, false),
      llvm::GlobalValue::ExternalLinkage, "triple_caller", M);
  {
    auto ArgIt = Caller->arg_begin();
    auto *A = &*ArgIt++;
    auto *B = &*ArgIt++;
    auto *C = &*ArgIt++;
    auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", Caller);
    llvm::IRBuilder<> Builder(Entry);
    llvm::Value *R = Builder.CreateCall(RetF, {A, B, C}, "r");
    llvm::Value *R2 = Builder.CreateCall(IdentityF, {R}, "r2");
    llvm::Value *F0 = Builder.CreateExtractValue(R2, {0}, "f0");
    llvm::Value *F2 = Builder.CreateExtractValue(R2, {2}, "f2");
    Builder.CreateRet(Builder.CreateAdd(F0, F2, "sum"));
  }

  llvm2c::Options Opts;
  Opts.structurer = "structured-phoenix";
  std::string Path = tempPath(".c");
  DecompileResult R =
      decompileWithLog(M, std::move(Opts), nullptr, Path);
  check("literal struct output is non-empty", !R.C.empty());
  check("literal struct output has no struct (unnamed)",
        R.C.find("struct (unnamed)") == std::string::npos);
  check("literal struct output has named tag reference",
        R.C.find("struct struct_") != std::string::npos);
  check("literal struct has exactly one definition",
        countStructDefinitions(R.C) == 1);
  check("literal struct return signature is named",
        hasLineContainingAll(R.C, "triple_ret(", "struct struct_"));
  check("literal struct parameter signature is named",
        hasLineContainingAll(R.C, "triple_identity(", "struct struct_"));
  check("literal struct log has no unhandled instruction",
        R.Log.find("unhandled instruction") == std::string::npos);
  check("literal struct generated C clang -fsyntax-only ok",
        clangSyntaxOk(Path, "generic-literal-struct"));
  if (R.C.empty() || R.C.find("struct (unnamed)") != std::string::npos ||
      countStructDefinitions(R.C) != 1) {
    llvm::errs() << "----- output -----\n" << R.C << "\n------------------\n";
  }
  std::remove(Path.c_str());
}

void testAggregateSelectKeepsStructType() {
  llvm::LLVMContext Ctx;
  llvm::Module M("select-aggregate-struct", Ctx);
  configureModule(M);

  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *I1 = llvm::Type::getInt1Ty(Ctx);
  auto *AggTy = llvm::StructType::get(Ctx, {I64, I1});
  auto *FTy = llvm::FunctionType::get(I1, {I1, I64, I64}, false);
  auto *F = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                   "select_aggregate", M);
  auto ArgIt = F->arg_begin();
  auto *Cond = &*ArgIt++;
  auto *A = &*ArgIt++;
  auto *B = &*ArgIt++;
  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  llvm::IRBuilder<> Builder(Entry);
  auto *T0 = Builder.CreateInsertValue(llvm::UndefValue::get(AggTy), A, {0});
  auto *T1 = Builder.CreateInsertValue(T0, Builder.getTrue(), {1});
  auto *F0 = Builder.CreateInsertValue(llvm::UndefValue::get(AggTy), B, {0});
  auto *F1 = Builder.CreateInsertValue(F0, Builder.getFalse(), {1});
  auto *Sel = Builder.CreateSelect(Cond, T1, F1, "sel");
  auto *Flag = Builder.CreateExtractValue(Sel, {1}, "flag");
  Builder.CreateRet(Flag);

  auto HT = std::make_unique<llvm2c::HTypeResult>();
  HT->HTCtx = std::make_shared<notdec::ast::HTypeContext>();
  // 与 coreutils/date 的 overflow select 同形：恢复类型是 65-bit 的
  // bottom/top，旧代码会把它降级成 char[8] 指针再强转聚合字面量。
  HT->ValueTypesLower[Sel] = HT->HTCtx->getBottomType(false, 65);
  HT->ValueTypesUpper[Sel] = HT->HTCtx->getTopType(false, 65);

  llvm2c::Options Opts;
  Opts.structurer = "structured-phoenix";
  std::string Path = tempPath(".c");
  DecompileResult R =
      decompileWithLog(M, std::move(Opts), std::move(HT), Path);
  check("aggregate select output is non-empty", !R.C.empty());
  check("aggregate select does not cast struct to char*",
        R.C.find("(char *)(struct") == std::string::npos);
  check("aggregate select keeps struct conditional",
        R.C.find("select_aggregate(") != std::string::npos);
  check("aggregate select generated C clang -fsyntax-only ok",
        clangSyntaxOk(Path, "aggregate-select"));
  if (R.C.empty() || R.C.find("(char *)(struct") != std::string::npos) {
    llvm::errs() << "----- output -----\n" << R.C << "\n------------------\n";
  }
  std::remove(Path.c_str());
}

void testPointerAddIndexCoercedToInteger() {
  llvm::LLVMContext Ctx;
  llvm::Module M("gep-pointer-index", Ctx);
  configureModule(M);

  auto *I8 = llvm::Type::getInt8Ty(Ctx);
  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  llvm::PointerType *PtrTy = llvm::PointerType::getUnqual(Ctx);

  // 字节 GEP：base 恢复为 char*，索引被 TR 误恢复为 int*。
  auto *ByteF = llvm::Function::Create(
      llvm::FunctionType::get(I8, {PtrTy, I64}, false),
      llvm::GlobalValue::ExternalLinkage, "gep_ptr_index_byte", M);
  llvm::Value *ByteBase = ByteF->getArg(0);
  llvm::Value *ByteIndex = ByteF->getArg(1);
  {
    auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", ByteF);
    llvm::IRBuilder<> Builder(Entry);
    auto *GEP = Builder.CreateGEP(I8, ByteBase, ByteIndex, "byte.gep");
    Builder.CreateRet(Builder.CreateLoad(I8, GEP, "byte.load"));
  }

  // 结构化 GEP：base 恢复为 long*，索引同样被误恢复成 int*。
  auto *StructF = llvm::Function::Create(
      llvm::FunctionType::get(I64, {PtrTy, I64}, false),
      llvm::GlobalValue::ExternalLinkage, "gep_ptr_index_struct", M);
  llvm::Value *StructBase = StructF->getArg(0);
  llvm::Value *StructIndex = StructF->getArg(1);
  {
    auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", StructF);
    llvm::IRBuilder<> Builder(Entry);
    auto *GEP = Builder.CreateGEP(I64, StructBase, StructIndex, "struct.gep");
    Builder.CreateRet(Builder.CreateLoad(I64, GEP, "struct.load"));
  }

  auto HT = std::make_unique<llvm2c::HTypeResult>();
  HT->HTCtx = std::make_shared<notdec::ast::HTypeContext>();
  auto *CharPtr = HT->HTCtx->getPointerType(false, 64, HT->HTCtx->getChar());
  auto *Int32 = HT->HTCtx->getIntegerType(false, 32, /*IsUnsigned=*/false);
  auto *Int32Ptr = HT->HTCtx->getPointerType(false, 64, Int32);
  auto *LongTy = HT->HTCtx->getIntegerType(false, 64, /*IsUnsigned=*/false);
  auto *LongPtr = HT->HTCtx->getPointerType(false, 64, LongTy);
  auto SetType = [&](llvm::Value *V, notdec::ast::HType *Ty) {
    HT->ValueTypesLower[V] = Ty;
    HT->ValueTypesUpper[V] = Ty;
  };
  SetType(ByteBase, CharPtr);
  SetType(ByteIndex, Int32Ptr);
  SetType(StructBase, LongPtr);
  SetType(StructIndex, Int32Ptr);

  llvm2c::Options Opts;
  Opts.structurer = "structured-phoenix";
  std::string Path = tempPath(".c");
  DecompileResult R =
      decompileWithLog(M, std::move(Opts), std::move(HT), Path);
  check("pointer-index GEP output is non-empty", !R.C.empty());
  check("pointer-index GEP adds pointer after cast",
        R.C.find(" + arg") == std::string::npos);
  check("pointer-index GEP generated C clang -fsyntax-only ok",
        clangSyntaxOk(Path, "pointer-index-gep"));
  if (R.C.empty()) {
    llvm::errs() << "----- output -----\n" << R.C << "\n------------------\n";
  }
  std::remove(Path.c_str());
}

void testCmpReconcilesFloatAndPointer() {
  llvm::LLVMContext Ctx;
  llvm::Module M("cmp-mixed-types", Ctx);
  configureModule(M);

  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *I1 = llvm::Type::getInt1Ty(Ctx);
  auto *MixedF = llvm::Function::Create(
      llvm::FunctionType::get(I1, {I64, I64}, false),
      llvm::GlobalValue::ExternalLinkage, "cmp_double_pointer_ge", M);
  {
    auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", MixedF);
    llvm::IRBuilder<> Builder(Entry);
    auto *Cmp = Builder.CreateICmpSGE(MixedF->getArg(0), MixedF->getArg(1),
                                      "mixed.cmp");
    Builder.CreateRet(Cmp);
  }

  auto *UnsignedF = llvm::Function::Create(
      llvm::FunctionType::get(I1, {I64, I64}, false),
      llvm::GlobalValue::ExternalLinkage, "cmp_unsigned_rhs", M);
  {
    auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", UnsignedF);
    llvm::IRBuilder<> Builder(Entry);
    auto *Cmp = Builder.CreateICmpUGT(UnsignedF->getArg(0),
                                      UnsignedF->getArg(1), "unsigned.cmp");
    Builder.CreateRet(Cmp);
  }

  auto HT = std::make_unique<llvm2c::HTypeResult>();
  HT->HTCtx = std::make_shared<notdec::ast::HTypeContext>();
  auto *DoubleTy = HT->HTCtx->getFloatType(false, 64);
  auto *CharPtr = HT->HTCtx->getPointerType(false, 64, HT->HTCtx->getChar());
  auto *SignedLong = HT->HTCtx->getIntegerType(false, 64, false);
  auto SetType = [&](llvm::Value *V, notdec::ast::HType *Ty) {
    HT->ValueTypesLower[V] = Ty;
    HT->ValueTypesUpper[V] = Ty;
  };
  SetType(MixedF->getArg(0), DoubleTy);
  SetType(MixedF->getArg(1), CharPtr);
  SetType(UnsignedF->getArg(0), SignedLong);
  SetType(UnsignedF->getArg(1), SignedLong);

  llvm2c::Options Opts;
  Opts.structurer = "structured-phoenix";
  std::string Path = tempPath(".c");
  DecompileResult R =
      decompileWithLog(M, std::move(Opts), std::move(HT), Path);
  check("cmp mixed output is non-empty", !R.C.empty());
  check("cmp mixed casts unsigned comparison rhs",
        R.C.find("> (unsigned long)") != std::string::npos);
  check("cmp mixed generated C clang -fsyntax-only ok",
        clangSyntaxOk(Path, "cmp-mixed"));
  if (R.C.empty()) {
    llvm::errs() << "----- output -----\n" << R.C << "\n------------------\n";
  }
  std::remove(Path.c_str());
}

} // namespace

int main() {
  testAggregateReturnWithScalarReturnSlots();
  testGenericLiteralStructReuse();
  testAggregateSelectKeepsStructType();
  testPointerAddIndexCoercedToInteger();
  testCmpReconcilesFloatAndPointer();
  llvm::errs() << "aggregate-return-struct-test: " << Passed
               << " checks passed\n";
  return 0;
}
