// 回归测试：原生模式 MemoryType = PointerType(RecordType) 时 MemoryDecl 的
// 全局变量展开。
//
// 1) createMemoryDecls 跳过 padding 字段，对 2B/4B 的未细分 void* 字段按
//    Field.R.Size 调 fitFieldType 生成等宽全局变量（而不是 8B void* 或
//    8KB padding 大数组）；
// 2) getGlobal(offset) 能解析非 padding 字段偏移，对 padding 偏移与
//    MemoryDecl 覆盖范围外的 .rodata 地址安全返回 nullptr；
// 3) decompileModule 将 inttoptr (i64 offset to ptr) 折叠为具名 global_*
//    全局变量，且生成 C 通过 LLVM 22 clang -fsyntax-only；
// 4) 已知 callee 的指针形参收到 i64 常量实参时，MemoryDecl 命中的偏移解析为
//    &global_*（含 int* -> char* 的指针强转），未命中偏移仍安全回退整数强转。

#include "notdec-llvm2c/Interface.h"
#include "notdec-llvm2c/StructuralAnalysis.h"
#include "notdec-llvm2c/TypeManager.h"
#include "notdec-llvm2c/Utils.h"

#include <cassert>
#include <cstdio>
#include <cstdlib>
#include <fstream>
#include <iterator>
#include <map>
#include <memory>
#include <stdexcept>
#include <string>
#include <variant>

#include <unistd.h>

#include <clang/AST/ASTContext.h>
#include <clang/AST/Attr.h>
#include <clang/AST/Decl.h>
#include <clang/AST/Expr.h>
#include <clang/AST/PrettyPrinter.h>
#include <clang/AST/Stmt.h>
#include <clang/AST/Type.h>
#include <clang/Frontend/ASTUnit.h>
#include <llvm/ADT/ArrayRef.h>
#include <llvm/ADT/SmallVector.h>
#include <llvm/Analysis/CGSCCPassManager.h>
#include <llvm/Analysis/LoopAnalysisManager.h>
#include <llvm/IR/BasicBlock.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/LLVMContext.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/Operator.h>
#include <llvm/IR/PassManager.h>
#include <llvm/IR/Verifier.h>
#include <llvm/Passes/PassBuilder.h>
#include <llvm/Support/raw_ostream.h>
#include <llvm/TargetParser/Triple.h>

namespace notdec::llvm2c {
clang::Expr *tryStructuralGEP(clang::ASTContext &Ctx, TypeBuilder &TB,
                              clang::Expr *Val, llvm::GEPOperator &I,
                              llvm::ArrayRef<clang::Expr *> Indexes,
                              std::string &Why);
}

namespace {

namespace llvm2c = notdec::llvm2c;
using notdec::ast::FieldDecl;
using notdec::ast::HType;
using notdec::ast::HTypeContext;
using notdec::ast::RecordDecl;

struct TestExprBuilder : llvm2c::ExprBuilder {
  using llvm2c::ExprBuilder::ExprBuilder;
  using llvm2c::ExprBuilder::getUndef;
  using llvm2c::ExprBuilder::visitConstant;
};

constexpr const char *ClangPath = "/sn640/NotDec/llvm-22.1.0.obj/bin/clang";

int Passed = 0;

void check(const char *What, bool Cond, const std::string &Dump = "") {
  if (!Cond) {
    llvm::errs() << "FAIL: " << What << "\n";
    if (!Dump.empty()) {
      llvm::errs() << "----- output -----\n" << Dump << "\n------------------\n";
    }
    throw std::runtime_error(std::string("check failed: ") + What);
  }
  ++Passed;
}

// RAII 清理临时 C 文件；配合 check 抛异常，在断言失败栈展开时也会删除文件。
struct ScopedTempFile {
  std::string Path;
  explicit ScopedTempFile(std::string P) : Path(std::move(P)) {}
  ~ScopedTempFile() {
    if (!Path.empty()) {
      std::remove(Path.c_str());
    }
  }
  ScopedTempFile(const ScopedTempFile &) = delete;
  ScopedTempFile &operator=(const ScopedTempFile &) = delete;
};

bool contains(const std::string &Haystack, const char *Needle) {
  return Haystack.find(Needle) != std::string::npos;
}

bool clangSyntaxOk(const std::string &Path) {
  std::string Cmd = std::string(ClangPath) + " -fsyntax-only -x c " + Path;
  int Rc = std::system(Cmd.c_str());
  if (Rc != 0) {
    llvm::errs() << "FAIL: clang -fsyntax-only failed (rc=" << Rc << ")\n";
  }
  return Rc == 0;
}

void addField(RecordDecl *Decl, int64_t Start, int64_t Size, HType *Ty,
              const char *Name, bool IsPadding = false) {
  FieldDecl F;
  F.R.Start = Start;
  F.R.Size = Size;
  F.Type = Ty;
  F.Name = Name;
  F.isPadding = IsPadding;
  Decl->addField(F);
}

// 布局模仿 fortune 原生内存记录：
//   41024 +0  2B 未细分 void*  -> 等宽 short
//   41026 +2  6B padding       -> 跳过
//   41032 +8  4B 未细分 void*  -> 等宽 int
//   41036 +12 4B padding       -> 跳过
//   41040 +16 8B void*         -> 8B void*
std::unique_ptr<llvm2c::HTypeResult> makeMemoryResult() {
  auto HT = std::make_unique<llvm2c::HTypeResult>();
  HT->HTCtx = std::make_shared<HTypeContext>();
  auto *Ctx = HT->HTCtx.get();
  auto *VoidPtr = Ctx->getPointerType(false, 64, nullptr);
  auto *I8 = Ctx->getIntegerType(false, 8, false);
  auto *Mem = RecordDecl::Create(*Ctx, "memory_layout");
  addField(Mem, 41024, 2, VoidPtr, "field_0");
  addField(Mem, 41026, 6, I8, "padding_0", /*IsPadding=*/true);
  addField(Mem, 41032, 4, VoidPtr, "field_1");
  addField(Mem, 41036, 4, I8, "padding_1", /*IsPadding=*/true);
  addField(Mem, 41040, 8, VoidPtr, "field_2");
  HT->MemoryType = Ctx->getPointerType(false, 64, Ctx->getRecordType(false, Mem));
  HT->MemoryDecl = Mem;
  return HT;
}

std::string printExpr(clang::ASTContext &Ctx, clang::Expr *E) {
  std::string Str;
  llvm::raw_string_ostream OS(Str);
  clang::PrintingPolicy Policy(Ctx.getLangOpts());
  E->printPretty(OS, nullptr, Policy);
  OS.flush();
  return Str;
}

void testCreateMemoryDeclsAndGetGlobal() {
  std::error_code EC;
  llvm::raw_fd_ostream Dummy{"/dev/null", EC};
  std::shared_ptr<clang::ASTUnit> AST{
      llvm2c::buildAST("memory-decl-globals-test.c",
                       "x86_64-unknown-linux-gnu")
          .release()};
  auto AM = std::make_shared<llvm2c::ASTManager>(Dummy, AST);
  std::shared_ptr<llvm2c::HTypeResult> Result = makeMemoryResult();
  auto *Mem = Result->MemoryDecl;
  auto CTR = std::make_shared<llvm2c::ClangTypeResult>(Result, AM);

  CTR->defineDecls();

  std::map<std::string, const clang::VarDecl *> Globals;
  for (const clang::Decl *D : AM->getGlobalDefinitions()->decls()) {
    if (const auto *VD = llvm::dyn_cast<clang::VarDecl>(D)) {
      Globals[VD->getNameAsString()] = VD;
    }
  }
  check("exactly 3 non-padding global vars emitted", Globals.size() == 3);
  check("global_0 emitted", Globals.count("global_0") != 0);
  check("global_1 emitted", Globals.count("global_1") != 0);
  check("global_2 emitted", Globals.count("global_2") != 0);
  check("no padding global emitted",
        Globals.count("global_padding_0") == 0 &&
            Globals.count("padding_0") == 0);

  auto &Ctx = AM->getASTContext();
  check("global_0 is width-preserving 2-byte type",
        Globals["global_0"] != nullptr &&
            Ctx.getTypeSize(Globals["global_0"]->getType()) == 16);
  check("global_1 is width-preserving 4-byte type",
        Globals["global_1"] != nullptr &&
            Ctx.getTypeSize(Globals["global_1"]->getType()) == 32);
  check("global_2 stays 8-byte pointer",
        Globals["global_2"] != nullptr &&
            Ctx.getTypeSize(Globals["global_2"]->getType()) == 64);

  auto &Fields = Mem->getFields();
  check("non-padding fields have ASTDecl",
        Fields[0].ASTDecl != nullptr && Fields[2].ASTDecl != nullptr &&
            Fields[4].ASTDecl != nullptr);
  check("padding fields have no ASTDecl",
        Fields[1].ASTDecl == nullptr && Fields[3].ASTDecl == nullptr);

  clang::Expr *E0 = CTR->getGlobal(41024);
  check("getGlobal resolves field_0", E0 != nullptr);
  check("getGlobal(field_0) refers to global_0",
        E0 != nullptr && contains(printExpr(Ctx, E0), "global_0"));
  clang::Expr *E0Inner = CTR->getGlobal(41025);
  check("getGlobal(field_0 + 1) resolves non-padding interior offset",
        E0Inner != nullptr &&
            contains(printExpr(Ctx, E0Inner), "global_0") &&
            contains(printExpr(Ctx, E0Inner), "+ 1"));
  clang::Expr *E2Inner = CTR->getGlobal(41041);
  check("getGlobal(field_2 + 1) resolves non-padding interior offset",
        E2Inner != nullptr &&
            contains(printExpr(Ctx, E2Inner), "global_2") &&
            contains(printExpr(Ctx, E2Inner), "+ 1"));
  check("getGlobal resolves field_2", CTR->getGlobal(41040) != nullptr);
  check("getGlobal(padding offset) safely returns nullptr",
        CTR->getGlobal(41027) == nullptr && CTR->getGlobal(41038) == nullptr);
  check("getGlobal(.rodata below first field) safely returns nullptr",
        CTR->getGlobal(1000) == nullptr);
}

void testDecompileIntToPtrFoldsToGlobals() {
  std::error_code EC;
  llvm::LLVMContext Ctx;
  llvm::Module M("memory-decl-globals-test", Ctx);
  M.setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M.setDataLayout("e-p:64:64");

  auto *I16 = llvm::Type::getInt16Ty(Ctx);
  auto *I32 = llvm::Type::getInt32Ty(Ctx);
  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *FTy = llvm::FunctionType::get(I64, {}, /*isVarArg=*/false);
  auto *F = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                   "read_globals", M);
  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  llvm::IRBuilder<> Builder(Entry);

  auto *Addr0 =
      Builder.CreateIntToPtr(Builder.getInt64(41024), Builder.getPtrTy());
  auto *V0 = Builder.CreateLoad(I16, Addr0, "v0");
  Builder.CreateStore(V0, Addr0);

  auto *Addr1 =
      Builder.CreateIntToPtr(Builder.getInt64(41032), Builder.getPtrTy());
  auto *V1 = Builder.CreateLoad(I32, Addr1, "v1");
  Builder.CreateStore(V1, Addr1);

  auto *Addr2 =
      Builder.CreateIntToPtr(Builder.getInt64(41040), Builder.getPtrTy());
  auto *V2 = Builder.CreateLoad(I64, Addr2, "v2");

  // .rodata 地址不在 MemoryDecl 覆盖范围：应走干净回退而不是报错崩溃。
  auto *Rodata =
      Builder.CreateIntToPtr(Builder.getInt64(1000), Builder.getPtrTy());
  auto *V3 = Builder.CreateLoad(I16, Rodata, "rodata");
  // 让 global_0/global_1 的 load 真正参与返回值，避免被 local-var
  // coalescing 的 dead self-assignment 清理折叠成无引用死变量。
  auto *V0Ext = Builder.CreateZExt(V0, I64, "v0_ext");
  auto *V1Ext = Builder.CreateZExt(V1, I64, "v1_ext");
  auto *Sum02 = Builder.CreateAdd(V2, V0Ext, "sum02");
  auto *Sum12 = Builder.CreateAdd(V1Ext, Builder.CreateZExt(V3, I64), "sum12");
  auto *Sum = Builder.CreateAdd(Sum02, Sum12, "sum");
  Builder.CreateRet(Sum);

  assert(!llvm::verifyModule(M, &llvm::errs()));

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

  ScopedTempFile Temp("/tmp/notdec-memory-decl-globals-test-" +
                      std::to_string(::getpid()) + ".c");
  const std::string &Path = Temp.Path;
  llvm::raw_fd_ostream Out(Path, EC);
  assert(!EC && "cannot open output C file");

  llvm2c::Options Opts;
  Opts.structurer = "structured-phoenix";
  Opts.filterUnusedDefinitions = true;
  llvm2c::decompileModule(M, MAM, Out, std::move(Opts), makeMemoryResult());
  Out.flush();
  Out.close();

  std::ifstream In(Path);
  std::string C((std::istreambuf_iterator<char>(In)),
                std::istreambuf_iterator<char>());
  check("decompiled output is non-empty", !C.empty());
  const std::string FunctionMarker = "// ====== Function Definitions ======";
  std::size_t FunctionPos = C.find(FunctionMarker);
  check("decompiled output has function definitions section",
        FunctionPos != std::string::npos);
  std::string FunctionBody =
      FunctionPos == std::string::npos ? std::string() : C.substr(FunctionPos);
  check("function body folded to global_0", contains(FunctionBody, "global_0"));
  check("function body folded to global_1", contains(FunctionBody, "global_1"));
  check("function body folded to global_2", contains(FunctionBody, "global_2"));
  check("no raw 41024/41032/41040 integer casts",
        !contains(C, "41024L") && !contains(C, "41032L") &&
            !contains(C, "41040L"));
  check("generated C passes LLVM 22 clang -fsyntax-only",
        clangSyntaxOk(Path));
}

void testCallConstantIntPointerArgResolvesGlobals() {
  std::error_code EC;
  llvm::LLVMContext Ctx;
  llvm::Module M("memory-decl-call-globals-test", Ctx);
  M.setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M.setDataLayout("e-p:64:64");

  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  // 与 fortune 的冻结 stage-A IR 一致：原生提升后参数暂为 i64，指针形参
  // 由 HType 恢复结果（Argument 的 CharPtr 类型）在声明侧恢复。
  auto *ReadTy = llvm::FunctionType::get(I64, {I64, I64, I64},
                                         /*isVarArg=*/false);
  auto *Read = llvm::Function::Create(
      ReadTy, llvm::GlobalValue::ExternalLinkage, "read_globals", M);
  auto *CallerTy = llvm::FunctionType::get(I64, {}, /*isVarArg=*/false);
  auto *Caller = llvm::Function::Create(
      CallerTy, llvm::GlobalValue::ExternalLinkage, "call_read_globals", M);
  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", Caller);
  llvm::IRBuilder<> Builder(Entry);
  auto MakeCall = [&](uint64_t Offset) {
    return Builder.CreateCall(
        Read, {Builder.getInt64(0), Builder.getInt64(Offset),
               Builder.getInt64(4)});
  };
  auto *Call0 = MakeCall(41024);
  auto *Call1 = MakeCall(41032);
  auto *Call2 = MakeCall(41040);
  auto *Call3 = MakeCall(1000);
  auto *Sum01 = Builder.CreateAdd(Call0, Call1);
  auto *Sum23 = Builder.CreateAdd(Call2, Call3);
  Builder.CreateRet(Builder.CreateAdd(Sum01, Sum23));

  std::unique_ptr<llvm2c::HTypeResult> Result = makeMemoryResult();
  auto *HTCtx = Result->HTCtx.get();
  auto *CharPtr = HTCtx->getPointerType(false, 64, HTCtx->getChar());
  auto *IntTy = HTCtx->getIntegerType(false, 32, /*IsUnsigned=*/false);
  auto *UIntTy = HTCtx->getIntegerType(false, 32, /*IsUnsigned=*/true);
  auto SetBoth = [&](llvm::Value *V, notdec::ast::HType *Ty) {
    Result->ValueTypesLower[V] = Ty;
    Result->ValueTypesUpper[V] = Ty;
  };
  SetBoth(Read->getArg(0), IntTy);
  SetBoth(Read->getArg(1), CharPtr);
  SetBoth(Read->getArg(2), UIntTy);

  assert(!llvm::verifyModule(M, &llvm::errs()));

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

  ScopedTempFile Temp("/tmp/notdec-memory-decl-call-globals-test-" +
                      std::to_string(::getpid()) + ".c");
  const std::string &Path = Temp.Path;
  llvm::raw_fd_ostream Out(Path, EC);
  assert(!EC && "cannot open output C file");

  llvm2c::Options Opts;
  Opts.structurer = "structured-phoenix";
  Opts.filterUnusedDefinitions = true;
  llvm2c::decompileModule(M, MAM, Out, std::move(Opts), std::move(Result));
  Out.flush();
  Out.close();

  std::ifstream In(Path);
  std::string C((std::istreambuf_iterator<char>(In)),
                std::istreambuf_iterator<char>());
  check("call-globals decompiled output is non-empty", !C.empty());
  const std::string FunctionMarker = "// ====== Function Definitions ======";
  std::size_t FunctionPos = C.find(FunctionMarker);
  check("call-globals output has function definitions section",
        FunctionPos != std::string::npos);
  std::string FunctionBody =
      FunctionPos == std::string::npos ? std::string() : C.substr(FunctionPos);
  check("read_globals keeps char * pointer parameter",
        contains(C, "read_globals(int arg0, char *arg1, unsigned int arg2)"));
  check("constant pointer arg 41024 resolves to global_0",
        contains(FunctionBody, "(char *)&global_0"));
  check("constant pointer arg 41032 resolves to global_1 with cast",
        contains(FunctionBody, "(char *)&global_1"));
  check("constant pointer arg 41040 resolves to global_2",
        contains(FunctionBody, "(char *)&global_2"));
  check("non-MemoryDecl offset 1000 safely falls back to integer cast",
        contains(FunctionBody, "(char *)1000L"));
  check("MemoryDecl offsets are not emitted as raw integer casts",
        !contains(FunctionBody, "41024L") &&
            !contains(FunctionBody, "41032L") &&
            !contains(FunctionBody, "41040L"));
  check("call-globals generated C passes LLVM 22 clang -fsyntax-only",
        clangSyntaxOk(Path));
}

void testGlobalVariableDeclUnwrapsStoragePointer() {
  std::error_code EC;
  llvm::LLVMContext Ctx;
  llvm::Module M("memory-decl-external-globals-test", Ctx);
  M.setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M.setDataLayout("e-p:64:64");

  auto *I8 = llvm::Type::getInt8Ty(Ctx);
  auto *I32 = llvm::Type::getInt32Ty(Ctx);
  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *PtrTy = llvm::PointerType::getUnqual(Ctx);

  // 与 fortune 的冻结 stage-A IR 一致：外部全局在提升 IR 里都是 external
  // global i64，恢复类型则描述"对象地址"（指向真实存储类型的指针）。
  auto *GVStderr = new llvm::GlobalVariable(
      M, I64, /*isConstant=*/false, llvm::GlobalValue::ExternalLinkage,
      nullptr, "stderr");
  auto *GVOptind = new llvm::GlobalVariable(
      M, I64, /*isConstant=*/false, llvm::GlobalValue::ExternalLinkage,
      nullptr, "optind");

  auto *StrTy = llvm::ArrayType::get(I8, 4);
  auto *StrInit = llvm::ConstantDataArray::getString(Ctx, "dat");
  auto *GVStr = new llvm::GlobalVariable(
      M, StrTy, /*isConstant=*/true, llvm::GlobalValue::PrivateLinkage,
      StrInit, ".str");

  auto *GVG = new llvm::GlobalVariable(
      M, I32, /*isConstant=*/false, llvm::GlobalValue::ExternalLinkage,
      llvm::ConstantInt::get(I32, 42), "g");

  auto *ReadOptindFnTy =
      llvm::FunctionType::get(I32, {}, /*isVarArg=*/false);
  auto *ReadOptind = llvm::Function::Create(
      ReadOptindFnTy, llvm::GlobalValue::ExternalLinkage, "read_optind", M);
  auto *ReadOptindEntry =
      llvm::BasicBlock::Create(Ctx, "entry", ReadOptind);
  {
    llvm::IRBuilder<> Builder(ReadOptindEntry);
    auto *V = Builder.CreateLoad(I32, GVOptind, "v");
    Builder.CreateRet(V);
  }

  auto *ReadStderrFnTy =
      llvm::FunctionType::get(PtrTy, {}, /*isVarArg=*/false);
  auto *ReadStderr = llvm::Function::Create(
      ReadStderrFnTy, llvm::GlobalValue::ExternalLinkage, "read_stderr", M);
  auto *ReadStderrEntry =
      llvm::BasicBlock::Create(Ctx, "entry", ReadStderr);
  {
    llvm::IRBuilder<> Builder(ReadStderrEntry);
    auto *V = Builder.CreateLoad(I64, GVStderr, "v");
    auto *P = Builder.CreateIntToPtr(V, PtrTy, "p");
    Builder.CreateRet(P);
  }

  std::unique_ptr<llvm2c::HTypeResult> Result = makeMemoryResult();
  auto *HTCtx = Result->HTCtx.get();
  auto *VoidPtr = HTCtx->getPointerType(false, 64, nullptr);
  auto *VoidPtrPtr = HTCtx->getPointerType(false, 64, VoidPtr);
  auto *IntTy = HTCtx->getIntegerType(false, 32, /*IsUnsigned=*/false);
  auto *IntPtr = HTCtx->getPointerType(false, 64, IntTy);
  auto *CharPtr = HTCtx->getPointerType(false, 64, HTCtx->getChar());
  auto SetBoth = [&](llvm::Value *V, notdec::ast::HType *Ty) {
    Result->ValueTypesLower[V] = Ty;
    Result->ValueTypesUpper[V] = Ty;
  };
  SetBoth(GVStderr, VoidPtrPtr);
  SetBoth(GVOptind, IntPtr);
  SetBoth(GVStr, CharPtr);
  SetBoth(GVG, IntPtr);

  assert(!llvm::verifyModule(M, &llvm::errs()));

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

  ScopedTempFile Temp("/tmp/notdec-memory-decl-external-globals-test-" +
                      std::to_string(::getpid()) + ".c");
  const std::string &Path = Temp.Path;
  llvm::raw_fd_ostream Out(Path, EC);
  assert(!EC && "cannot open output C file");

  llvm2c::Options Opts;
  Opts.structurer = "structured-phoenix";
  Opts.filterUnusedDefinitions = true;
  llvm2c::decompileModule(M, MAM, Out, std::move(Opts), std::move(Result));
  Out.flush();
  Out.close();

  std::ifstream In(Path);
  std::string C((std::istreambuf_iterator<char>(In)),
                std::istreambuf_iterator<char>());
  check("external-globals decompiled output is non-empty", !C.empty());
  check("void** recovered type declares void *stderr",
        contains(C, "extern void *stderr;") &&
            !contains(C, "extern void **stderr;"));
  check("int* recovered type declares int optind",
        contains(C, "extern int optind;") &&
            !contains(C, "extern int *optind;"));
  check("load i64 from @stderr folds to stderr",
        contains(C, "return stderr;") && !contains(C, "(void *)stderr"));
  check("load i32 from @optind folds to optind",
        contains(C, "return optind;") &&
            !contains(C, "(int *)&optind") &&
            !contains(C, "*(int *)&optind"));
  check("constant string array keeps array storage declaration",
        contains(C, "const char _str[4] = \"dat\\000\";") &&
            !contains(C, "const char *_str"));
  check("initialized i32 global unwraps to int g = 42",
        contains(C, "int g = 42;") && !contains(C, "int *g = 42"));
  check("external-globals generated C passes LLVM 22 clang -fsyntax-only",
        clangSyntaxOk(Path));
}

void testLayoutPaddingAndUnionWrappers() {
  std::error_code EC;
  llvm::raw_fd_ostream Dummy{"/dev/null", EC};
  std::shared_ptr<clang::ASTUnit> AST{
      llvm2c::buildAST("layout-padding-union-test.c",
                       "x86_64-unknown-linux-gnu")
          .release()};
  auto AM = std::make_shared<llvm2c::ASTManager>(Dummy, AST);
  auto Result = std::make_shared<llvm2c::HTypeResult>();
  Result->HTCtx = std::make_shared<HTypeContext>();
  auto *HTCtx = Result->HTCtx.get();
  auto *I8 = HTCtx->getIntegerType(false, 8, false);
  auto *I32 = HTCtx->getIntegerType(false, 32, false);
  auto *U64 = HTCtx->getIntegerType(false, 64, true);
  auto *VoidPtr = HTCtx->getPointerType(false, 64, nullptr);

  auto AddCommentedField = [](RecordDecl *Decl, int64_t Start, int64_t Size,
                              HType *Ty, const char *Name) {
    FieldDecl F;
    F.R.Start = Start;
    F.R.Size = Size;
    F.Type = Ty;
    F.Name = Name;
    F.Comment = "at offset: " + std::to_string(Start);
    Decl->addField(F);
  };

  // 非零起始偏移 struct：8200..8240。
  auto *AlignedRD = RecordDecl::Create(*HTCtx, "struct_8200");
  AddCommentedField(AlignedRD, 8200, 8, VoidPtr, "field_a");
  AddCommentedField(AlignedRD, 8208, 8, U64, "field_b");

  // 与已有字段名冲突时，前导 padding 名需要递增避让。
  auto *CollisionRD = RecordDecl::Create(*HTCtx, "struct_collision");
  AddCommentedField(CollisionRD, 8200, 8, VoidPtr, "leading_padding_0");
  AddCommentedField(CollisionRD, 8208, 8, U64, "field_b");

  // 负起始偏移不做无符号溢出：不插入前导 padding。
  auto *NegativeRD = RecordDecl::Create(*HTCtx, "struct_negative");
  AddCommentedField(NegativeRD, -1, 4, I32, "field_neg");

  // MinStart=8204 且字段是 8B 指针对齐不足：需要 packed 才能保持 offset 8204。
  auto *PackedRD = RecordDecl::Create(*HTCtx, "struct_packed");
  AddCommentedField(PackedRD, 8204, 8, VoidPtr, "field_ptr");

  // union：0/1/4 多个非零偏移成员；已有成员名 padding_0 必须避让，
  // 且 offset=4 的 8 字节指针成员需要 packed 才能保持 offsetof == 4。
  auto *UD = notdec::ast::UnionDecl::Create(*HTCtx, "union_layout");
  auto AddMember = [&](int64_t Start, int64_t Size, HType *Ty,
                       const char *Name) {
    FieldDecl M;
    M.R.Start = Start;
    M.R.Size = Size;
    M.Type = Ty;
    M.Name = Name;
    M.Comment = "at offset: " + std::to_string(Start);
    UD->addMember(M);
  };
  AddMember(0, 4, I32, "padding_0");
  AddMember(0, 4, I32, "field_zero");
  AddMember(1, 1, I8, "field_one");
  AddMember(4, 4, I32, "field_four");
  AddMember(4, 8, VoidPtr, "field_ptr4");

  auto CTR = std::make_shared<llvm2c::ClangTypeResult>(Result, AM);
  CTR->defineDecls();

  auto *AlignedCDecl = static_cast<clang::RecordDecl *>(
      HTCtx->getDecl("struct_8200")->getASTDecl());
  check("struct with min offset 8200 gets leading padding field first",
        AlignedCDecl->getNumFields() == 3 &&
            (*AlignedCDecl->field_begin())->getNameAsString() ==
                "leading_padding_0");
  auto PadTy = (*AlignedCDecl->field_begin())->getType();
  auto *PadArray = llvm::dyn_cast<clang::ConstantArrayType>(
      PadTy->getAsArrayTypeUnsafe());
  check("leading padding is char[8200]",
        PadArray != nullptr &&
            PadArray->getElementType() == AM->getASTContext().CharTy &&
            PadArray->getSize().getZExtValue() == 8200);
  check("aligned struct does not need packed attribute",
        !AlignedCDecl->hasAttr<clang::PackedAttr>());

  auto *PackedCDecl = static_cast<clang::RecordDecl *>(
      HTCtx->getDecl("struct_packed")->getASTDecl());
  check("misaligned struct with min offset 8204 gets packed attribute",
        PackedCDecl->hasAttr<clang::PackedAttr>());

  auto *NegativeCDecl = static_cast<clang::RecordDecl *>(
      HTCtx->getDecl("struct_negative")->getASTDecl());
  check("negative min offset does not insert leading padding",
        NegativeCDecl->getNumFields() == 1 &&
            (*NegativeCDecl->field_begin())->getNameAsString() == "field_neg");

  std::string Out;
  llvm::raw_string_ostream OS(Out);
  llvm2c::DeclPrinter DP(OS, AM->getASTContext().getPrintingPolicy(),
                         AM->getASTContext(), 0, llvm2c::MyPrintingPolicy(),
                         CTR);
  AM->print(DP, false);
  OS.flush();

  check("struct_8200 prints char leading_padding_0[8200]",
        contains(Out, "char leading_padding_0[8200]"), Out);
  check("struct_collision avoids existing field name",
        contains(Out, "char leading_padding_1[8200]"), Out);
  check("packed struct prints packed attribute before tag name",
        contains(Out, "struct __attribute__((packed)) struct_packed {"), Out);
  const std::string NegativeDeclHeader = " struct_negative {";
  const std::size_t NegativePos = Out.find(NegativeDeclHeader);
  const std::size_t NegativeEnd =
      NegativePos == std::string::npos ? std::string::npos
                                       : Out.find("};", NegativePos);
  check("struct_negative has no leading padding",
        NegativePos != std::string::npos &&
            NegativeEnd != std::string::npos &&
            Out.substr(NegativePos, NegativeEnd - NegativePos)
                    .find("leading_padding") == std::string::npos,
        Out);

  check("union prints unique padding names across anonymous structs",
        contains(Out, "char padding_1[1]") &&
            contains(Out, "char padding_2[4]") &&
            contains(Out, "char padding_3[4]"),
        Out);
  check("union wrapper preserves member comments",
        contains(Out, "field_four /* at offset: 4 */") &&
            contains(Out, "field_ptr4 /* at offset: 4 */"),
        Out);
  check("misaligned pointer wrapper gets packed attribute",
        contains(Out, "struct __attribute__((packed)) {"), Out);

  ScopedTempFile Temp("/tmp/notdec-layout-padding-union-test-" +
                      std::to_string(::getpid()) + ".c");
  const std::string &Path = Temp.Path;
  {
    std::ofstream File(Path);
    File << Out;
    File << "\n_Static_assert(__builtin_offsetof(union union_layout, padding_0) == 0, \"padding_0\");\n";
    File << "_Static_assert(__builtin_offsetof(union union_layout, field_zero) == 0, \"field_zero\");\n";
    File << "_Static_assert(__builtin_offsetof(union union_layout, field_one) == 1, \"field_one\");\n";
    File << "_Static_assert(__builtin_offsetof(union union_layout, field_four) == 4, \"field_four\");\n";
    File << "_Static_assert(__builtin_offsetof(union union_layout, field_ptr4) == 4, \"field_ptr4\");\n";
    File << "_Static_assert(__builtin_offsetof(struct struct_8200, field_a) == 8200, \"field_a\");\n";
    File << "_Static_assert(__builtin_offsetof(struct struct_8200, field_b) == 8208, \"field_b\");\n";
    File << "_Static_assert(__builtin_offsetof(struct struct_packed, field_ptr) == 8204, \"field_ptr\");\n";
  }
  check("layout padding/union output passes LLVM 22 clang -fsyntax-only",
        clangSyntaxOk(Path));

  // isMemory=true 不插入前导 padding。
  {
    std::error_code EC2;
    llvm::raw_fd_ostream Dummy2{"/dev/null", EC2};
    std::shared_ptr<clang::ASTUnit> AST2{
        llvm2c::buildAST("layout-padding-memory-test.c",
                         "x86_64-unknown-linux-gnu")
            .release()};
    auto AM2 = std::make_shared<llvm2c::ASTManager>(Dummy2, AST2);
    auto Result2 = std::make_shared<llvm2c::HTypeResult>();
    Result2->HTCtx = std::make_shared<HTypeContext>();
    auto *HTCtx2 = Result2->HTCtx.get();
    auto *I32Mem = HTCtx2->getIntegerType(false, 32, false);
    auto *MemRD = RecordDecl::Create(*HTCtx2, "mem_layout");
    AddCommentedField(MemRD, 8200, 4, I32Mem, "field_mem");
    auto CTR2 = std::make_shared<llvm2c::ClangTypeResult>(Result2, AM2);
    auto *MemCDecl = CTR2->convertStruct(MemRD, /*isMemory=*/true);
    check("isMemory=true keeps original fields without leading padding",
          MemCDecl->getNumFields() == 1 &&
              (*MemCDecl->field_begin())->getNameAsString() == "field_mem");
  }
}

void testUnionOffsetAccessSemantics() {
  std::error_code EC;
  llvm::raw_fd_ostream Dummy{"/dev/null", EC};
  std::shared_ptr<clang::ASTUnit> AST{
      llvm2c::buildAST("union-offset-access-test.c",
                       "x86_64-unknown-linux-gnu")
          .release()};
  auto AM = std::make_shared<llvm2c::ASTManager>(Dummy, AST);
  auto Result = std::make_shared<llvm2c::HTypeResult>();
  Result->HTCtx = std::make_shared<HTypeContext>();
  auto *HTCtx = Result->HTCtx.get();
  auto *I32 = HTCtx->getIntegerType(false, 32, false);

  auto AddMember = [](notdec::ast::UnionDecl *UD, int64_t Start, int64_t Size,
                      HType *Ty, const char *Name) {
    FieldDecl M;
    M.R.Start = Start;
    M.R.Size = Size;
    M.Type = Ty;
    M.Name = Name;
    M.Comment = "at offset: " + std::to_string(Start);
    UD->addMember(M);
  };

  // 只有非零偏移成员；以及首个成员 Start=4、次成员 Start=0（panel 排序
  // 会把 Start=4 成员排在前面，正是 Blocker 1/2/3 的触发条件）。
  auto *HiOnly = notdec::ast::UnionDecl::Create(*HTCtx, "union_hi_only");
  AddMember(HiOnly, 4, 4, I32, "field_hi");
  auto *LateZero = notdec::ast::UnionDecl::Create(*HTCtx, "union_late_zero");
  AddMember(LateZero, 4, 4, I32, "field_hi");
  AddMember(LateZero, 0, 4, I32, "field_lo");

  auto CTR = std::make_shared<llvm2c::ClangTypeResult>(Result, AM);
  CTR->defineDecls();
  auto &Ctx = AM->getASTContext();

  auto UnionType = [&](const char *Name) -> clang::QualType {
    auto *TD = static_cast<const clang::TypeDecl *>(
        HTCtx->getDecl(Name)->getASTDecl());
    return Ctx.getTypeDeclType(TD);
  };
  auto MakeVar = [&](const char *Name, clang::QualType Ty) -> clang::VarDecl * {
    auto *VD = clang::VarDecl::Create(
        Ctx, AM->getGlobalDefinitions(), clang::SourceLocation(),
        clang::SourceLocation(), &Ctx.Idents.get(Name), Ty, nullptr,
        clang::SC_None);
    AM->getGlobalDefinitions()->addDecl(VD);
    return VD;
  };

  clang::QualType HiTy = UnionType("union_hi_only");
  clang::QualType LateTy = UnionType("union_late_zero");
  auto *PHiVar = MakeVar("p_hi", Ctx.getPointerType(HiTy));
  auto *PLateVar = MakeVar("p_late", Ctx.getPointerType(LateTy));
  clang::Expr *PHi = llvm2c::makeDeclRefExpr(PHiVar);
  clang::Expr *PLate = llvm2c::makeDeclRefExpr(PLateVar);
  clang::QualType IntPtrTy = Ctx.getPointerType(Ctx.IntTy);
  auto *Offset4 = clang::IntegerLiteral::Create(
      Ctx, llvm::APInt(32, 4, false), Ctx.IntTy, clang::SourceLocation());

  // union_hi_only：所有可访问成员 Start=4，任何零偏移视图都必须被拒绝。
  check("union with only Start>0 members yields no tryAddZero views",
        CTR->tryAddZero(PHi).empty());
  check("gepCast pointer branch skips Start>0 union members",
        CTR->gepCast(PHi, IntPtrTy) == nullptr);
  check("gepCast record branch skips Start>0 union members",
        CTR->gepCast(llvm2c::deref(Ctx, PHi), Ctx.IntTy) == nullptr);
  check("tryHandlePtrAdd skips Start>0 union members",
        CTR->tryHandlePtrAdd(PHi, Offset4) == nullptr);
  clang::Expr *HiAdd = CTR->handlePtrAdd(PHi, Offset4);
  std::string HiAddText = HiAdd ? printExpr(Ctx, HiAdd) : std::string();
  check("handlePtrAdd falls back to char* byte offset for all-nonzero union",
        HiAdd != nullptr && contains(HiAddText, "(char *)") &&
            contains(HiAddText, "+ 4") && !contains(HiAddText, "field_hi"),
        HiAddText);

  // union_late_zero：首个可访问成员是 Start=4，仍必须选 Start=0 的 field_lo。
  auto LateZeros = CTR->tryAddZero(PLate);
  std::string LateZeroText;
  for (clang::Expr *E : LateZeros) {
    if (!LateZeroText.empty())
      LateZeroText += "; ";
    LateZeroText += printExpr(Ctx, E);
  }
  check("tryAddZero selects only Start==0 member of union_late_zero",
        !LateZeros.empty() && contains(LateZeroText, "field_lo") &&
            !contains(LateZeroText, "field_hi"),
        LateZeroText);
  clang::Expr *LatePtrCast = CTR->gepCast(PLate, IntPtrTy);
  std::string LatePtrCastText =
      LatePtrCast ? printExpr(Ctx, LatePtrCast) : std::string();
  check("gepCast pointer branch selects Start==0 member",
        LatePtrCast != nullptr && contains(LatePtrCastText, "field_lo") &&
            !contains(LatePtrCastText, "field_hi"),
        LatePtrCastText);
  clang::Expr *LateRecordCast =
      CTR->gepCast(llvm2c::deref(Ctx, PLate), Ctx.IntTy);
  std::string LateRecordCastText =
      LateRecordCast ? printExpr(Ctx, LateRecordCast) : std::string();
  check("gepCast record branch selects Start==0 member",
        LateRecordCast != nullptr &&
            contains(LateRecordCastText, "field_lo") &&
            !contains(LateRecordCastText, "field_hi"),
        LateRecordCastText);
  clang::Expr *LatePtrAdd = CTR->tryHandlePtrAdd(PLate, Offset4);
  std::string LatePtrAddText =
      LatePtrAdd ? printExpr(Ctx, LatePtrAdd) : std::string();
  check("tryHandlePtrAdd selects Start==0 member without double offset",
        LatePtrAdd != nullptr && contains(LatePtrAddText, "field_lo") &&
            !contains(LatePtrAddText, "field_hi"),
        LatePtrAddText);

  std::unique_ptr<notdec::BytesManager> Bytes =
      notdec::BytesManager::fromOneString(
          std::string("\x01\x00\x00\x00\xaa\xbb\xcc\xdd", 8));
  std::variant<clang::QualType, clang::ValueDecl *> HiInput = HiTy;
  clang::Expr *HiInit = CTR->decodeInitializer(HiInput, *Bytes);
  std::string HiInitText = HiInit ? printExpr(Ctx, HiInit) : std::string();
  check("decodeInitializer does not write offset-0 bytes into Start>0 member",
        (HiInit == nullptr ||
         llvm::isa<clang::ImplicitValueInitExpr>(HiInit)) &&
            !contains(HiInitText, "field_hi"),
        HiInitText);
  std::variant<clang::QualType, clang::ValueDecl *> LateInput = LateTy;
  clang::Expr *LateInit = CTR->decodeInitializer(LateInput, *Bytes);
  std::string LateInitText = LateInit ? printExpr(Ctx, LateInit) : std::string();
  check("decodeInitializer selects Start==0 member of union_late_zero",
        LateInit != nullptr && contains(LateInitText, "field_lo") &&
            !contains(LateInitText, "field_hi"),
        LateInitText);
}

void testFilterUnusedUnionWrapperRecursive() {
  std::error_code EC;
  llvm::raw_fd_ostream Dummy{"/dev/null", EC};
  std::shared_ptr<clang::ASTUnit> AST{
      llvm2c::buildAST("filter-unused-union-wrapper-test.c",
                       "x86_64-unknown-linux-gnu")
          .release()};
  auto AM = std::make_shared<llvm2c::ASTManager>(Dummy, AST);
  auto Result = std::make_shared<llvm2c::HTypeResult>();
  Result->HTCtx = std::make_shared<HTypeContext>();
  auto *HTCtx = Result->HTCtx.get();
  auto *I32 = HTCtx->getIntegerType(false, 32, false);

  auto *InnerRD = RecordDecl::Create(*HTCtx, "inner_struct");
  addField(InnerRD, 0, 4, I32, "field_inner");
  auto *OuterUD = notdec::ast::UnionDecl::Create(*HTCtx, "outer_union");
  FieldDecl M;
  M.R.Start = 4;
  M.R.Size = 4;
  M.Type = HTCtx->getRecordType(false, InnerRD);
  M.Name = "inner_member";
  M.Comment = "at offset: 4";
  OuterUD->addMember(M);

  auto CTR = std::make_shared<llvm2c::ClangTypeResult>(Result, AM);
  CTR->defineDecls();
  auto &Ctx = AM->getASTContext();

  auto *OuterC = static_cast<const clang::TypeDecl *>(
      HTCtx->getDecl("outer_union")->getASTDecl());
  clang::QualType OuterTy = Ctx.getTypeDeclType(OuterC);
  auto *GV = clang::VarDecl::Create(
      Ctx, AM->getGlobalDefinitions(), clang::SourceLocation(),
      clang::SourceLocation(), &Ctx.Idents.get("g_outer"), OuterTy, nullptr,
      clang::SC_None);
  AM->getGlobalDefinitions()->addDecl(GV);

  std::string Out;
  llvm::raw_string_ostream OS(Out);
  llvm2c::DeclPrinter DP(OS, Ctx.getPrintingPolicy(), Ctx, 0,
                         llvm2c::MyPrintingPolicy(), CTR);
  AM->print(DP, /*FilterUnusedDefinitions=*/true);
  OS.flush();

  check("filtered print retains union/struct reached through wrapper",
        contains(Out, "union outer_union {") &&
            contains(Out, "struct inner_struct {") &&
            contains(Out, "inner_member /* at offset: 4 */"),
        Out);
  check("filtered union wrapper keeps padding layout",
        contains(Out, "char padding_0[4]"), Out);

  ScopedTempFile Temp("/tmp/notdec-filter-unused-union-wrapper-test-" +
                      std::to_string(::getpid()) + ".c");
  {
    std::ofstream File(Temp.Path);
    File << Out;
  }
  check("filtered union wrapper output passes clang -fsyntax-only",
        clangSyntaxOk(Temp.Path));
}

void testIncompleteCyclicAlignmentGuards() {
  std::error_code EC;
  llvm::raw_fd_ostream Dummy{"/dev/null", EC};
  std::shared_ptr<clang::ASTUnit> AST{
      llvm2c::buildAST("incomplete-cyclic-alignment-test.c",
                       "x86_64-unknown-linux-gnu")
          .release()};
  auto AM = std::make_shared<llvm2c::ASTManager>(Dummy, AST);
  auto Result = std::make_shared<llvm2c::HTypeResult>();
  Result->HTCtx = std::make_shared<HTypeContext>();
  auto *HTCtx = Result->HTCtx.get();
  auto *I32 = HTCtx->getIntegerType(false, 32, false);

  // 自引用 by-value 字段：未物化前是 incomplete，且位于非零偏移。
  auto *CycleRD = RecordDecl::Create(*HTCtx, "struct_cycle");
  addField(CycleRD, 4, 8, HTCtx->getRecordType(false, CycleRD), "self_field");

  // 仅前向声明、未定义的内联成员：对齐检查与 fitFieldType 都不能断言。
  auto *FwdRD = RecordDecl::Create(*HTCtx, "fwd_incomplete");
  auto *FwdUnion = notdec::ast::UnionDecl::Create(*HTCtx, "union_incomplete");
  FieldDecl M;
  M.R.Start = 4;
  M.R.Size = 4;
  M.Type = HTCtx->getRecordType(false, FwdRD);
  M.Name = "fwd_member";
  FwdUnion->addMember(M);
  auto *PlainRD = RecordDecl::Create(*HTCtx, "struct_incomplete");
  addField(PlainRD, 4, 4, I32, "field_plain");

  auto CTR = std::make_shared<llvm2c::ClangTypeResult>(Result, AM);
  CTR->declareDecls();
  auto *CycleC = CTR->convertStruct(CycleRD);
  check("cyclic by-value field conversion does not assert",
        CycleC != nullptr && CycleC->getNumFields() == 2);
  auto SelfIt = CycleC->field_begin();
  std::advance(SelfIt, 1);
  check("cyclic by-value field is lowered to pointer in Clang AST",
        SelfIt != CycleC->field_end() &&
            (*SelfIt)->getType()->isPointerType());

  auto *FwdUnionC = CTR->convertUnion(FwdUnion);
  check("incomplete union member conversion does not assert",
        FwdUnionC != nullptr);
  auto *PlainC = CTR->convertStruct(PlainRD);
  check("normal non-zero struct conversion still succeeds after guards",
        PlainC != nullptr && PlainC->hasAttr<clang::PackedAttr>() == false &&
            PlainC->getNumFields() == 2);
}

void testSyntheticFieldConsumers() {
  std::error_code EC;
  llvm::raw_fd_ostream Dummy{"/dev/null", EC};
  std::shared_ptr<clang::ASTUnit> AST{
      llvm2c::buildAST("synthetic-field-consumers-test.c",
                       "x86_64-unknown-linux-gnu")
          .release()};
  auto AM = std::make_shared<llvm2c::ASTManager>(Dummy, AST);
  auto Result = std::make_shared<llvm2c::HTypeResult>();
  Result->HTCtx = std::make_shared<HTypeContext>();
  auto *HTCtx = Result->HTCtx.get();
  auto *I32 = HTCtx->getIntegerType(false, 32, false);

  auto *PaddedRD = RecordDecl::Create(*HTCtx, "struct_padded_consumer");
  addField(PaddedRD, 4, 4, I32, "field_a");
  addField(PaddedRD, 8, 4, I32, "field_b");

  auto *ConsumerUnion =
      notdec::ast::UnionDecl::Create(*HTCtx, "union_consumer");
  FieldDecl Member;
  Member.R.Start = 4;
  Member.R.Size = 4;
  Member.Type = I32;
  Member.Name = "field_hi";
  ConsumerUnion->addMember(Member);
  Member.R.Start = 0;
  Member.Name = "field_lo";
  ConsumerUnion->addMember(Member);

  auto CTR = std::make_shared<llvm2c::ClangTypeResult>(Result, AM);
  CTR->defineDecls();
  auto &Ctx = AM->getASTContext();
  auto RecordType = [&](const char *Name) -> clang::QualType {
    auto *TD = static_cast<const clang::TypeDecl *>(
        HTCtx->getDecl(Name)->getASTDecl());
    return Ctx.getTypeDeclType(TD);
  };
  clang::QualType PaddedTy = RecordType("struct_padded_consumer");
  clang::QualType UnionTy = RecordType("union_consumer");

  llvm::LLVMContext LLVMCtx;
  llvm::Module M("synthetic-field-consumers-test", LLVMCtx);
  M.setDataLayout("e-p:64:64");
  llvm::ModuleAnalysisManager MAM;
  llvm2c::CodegenDiagnostics Diags;
  llvm2c::Options Opts;
  auto SCtx =
      std::make_unique<llvm2c::SAContext>(M, MAM, AM, Opts, CTR, Diags);
  TestExprBuilder EB(*SCtx, Ctx, SCtx->getTypeBuilder());

  clang::Expr *PaddedUndef = EB.getUndef(PaddedTy);
  std::string PaddedUndefText =
      PaddedUndef ? printExpr(Ctx, PaddedUndef) : std::string();
  check("getUndef skips synthetic leading padding with designated inits",
        PaddedUndef != nullptr &&
            contains(PaddedUndefText, "field_a") &&
            contains(PaddedUndefText, "field_b") &&
            !contains(PaddedUndefText, "leading_padding"),
        PaddedUndefText);

  clang::Expr *UnionUndef = EB.getUndef(UnionTy);
  std::string UnionUndefText =
      UnionUndef ? printExpr(Ctx, UnionUndef) : std::string();
  check("getUndef skips implicit union wrapper carrier field",
        UnionUndef != nullptr &&
            contains(UnionUndefText, "field_lo") &&
            !contains(UnionUndefText, "field_hi") &&
            !contains(UnionUndefText, "padding"),
        UnionUndefText);

  auto *IRStructTy = llvm::StructType::get(
      LLVMCtx,
      {llvm::Type::getInt32Ty(LLVMCtx), llvm::Type::getInt32Ty(LLVMCtx)});
  auto *CS = llvm::ConstantStruct::get(
      IRStructTy,
      {llvm::ConstantInt::get(IRStructTy->getElementType(0), 7),
       llvm::ConstantInt::get(IRStructTy->getElementType(1), 9)});
  auto *FTy = llvm::FunctionType::get(llvm::Type::getInt32Ty(LLVMCtx), {},
                                      false);
  auto *Fn = llvm::Function::Create(
      FTy, llvm::GlobalValue::ExternalLinkage, "dummy", M);
  auto *BB = llvm::BasicBlock::Create(LLVMCtx, "entry", Fn);
  auto *Use = llvm::ExtractValueInst::Create(CS, {0}, "use");
  clang::Expr *ConstInit = EB.visitConstant(*CS, Use, 0, PaddedTy);
  std::string ConstInitText =
      ConstInit ? printExpr(Ctx, ConstInit) : std::string();
  check("visitConstant maps IR operands to real fields, not padding",
        ConstInit != nullptr && contains(ConstInitText, "field_a") &&
            contains(ConstInitText, "field_b") &&
            !contains(ConstInitText, "leading_padding") &&
            contains(ConstInitText, "7") && contains(ConstInitText, "9"),
        ConstInitText);

  llvm2c::IdentifierNamer Namer;
  llvm::StringSet<> Names;
  llvm::DataLayout DL("e-p:64:64");
  llvm2c::TypeBuilder TB(Ctx, Namer, Names, AM, CTR, DL);

  auto MakePtrExpr = [&](clang::QualType Pointee, const char *Name) {
    auto *VD = clang::VarDecl::Create(
        Ctx, AM->getGlobalDefinitions(), clang::SourceLocation(),
        clang::SourceLocation(), &Ctx.Idents.get(Name),
        Ctx.getPointerType(Pointee), nullptr, clang::SC_None);
    AM->getGlobalDefinitions()->addDecl(VD);
    return llvm2c::makeDeclRefExpr(VD);
  };

  {
    // Padded struct CT size = 4(leading) + 4(field_a at 4) + 4(field_b at 8)
    // = 12；leading_padding char[4] 与 IR i32 元素同宽，旧代码会误命中它。
    auto *GEPStructTy = llvm::StructType::get(
        LLVMCtx, {llvm::Type::getInt32Ty(LLVMCtx),
                  llvm::Type::getInt32Ty(LLVMCtx),
                  llvm::Type::getInt32Ty(LLVMCtx)});
    auto *GV = new llvm::GlobalVariable(
        M, GEPStructTy, false, llvm::GlobalValue::ExternalLinkage, nullptr,
        "g_struct_ir");
    auto *Zero64 = llvm::ConstantInt::get(llvm::Type::getInt64Ty(LLVMCtx), 0);
    auto *Zero32 = llvm::ConstantInt::get(llvm::Type::getInt32Ty(LLVMCtx), 0);
    auto *GEPInst = llvm::GetElementPtrInst::Create(
        GEPStructTy, GV, {Zero64, Zero32}, "gep_struct", BB);
    auto &GEP = *llvm::cast<llvm::GEPOperator>(GEPInst);
    clang::Expr *Idxs[2] = {
        clang::IntegerLiteral::Create(Ctx, llvm::APInt(32, 0), Ctx.IntTy, {}),
        clang::IntegerLiteral::Create(Ctx, llvm::APInt(32, 0), Ctx.IntTy, {})};
    std::string Why;
    clang::Expr *StructGEP = llvm2c::tryStructuralGEP(
        Ctx, TB, MakePtrExpr(PaddedTy, "p_padded"), GEP, Idxs, Why);
    check("tryStructuralGEP rejects synthetic leading padding struct",
          StructGEP == nullptr && Why.find("synthetic") != std::string::npos,
          Why);
  }
  {
    // Union CT size = 8 (members at 0/4)；IR struct {i32, i32} size 8。
    auto *GEPUnionTy = llvm::StructType::get(
        LLVMCtx,
        {llvm::Type::getInt32Ty(LLVMCtx), llvm::Type::getInt32Ty(LLVMCtx)});
    auto *GV = new llvm::GlobalVariable(
        M, GEPUnionTy, false, llvm::GlobalValue::ExternalLinkage, nullptr,
        "g_union_ir");
    auto *Zero64 = llvm::ConstantInt::get(llvm::Type::getInt64Ty(LLVMCtx), 0);
    auto *Zero32 = llvm::ConstantInt::get(llvm::Type::getInt32Ty(LLVMCtx), 0);
    auto *GEPInst = llvm::GetElementPtrInst::Create(
        GEPUnionTy, GV, {Zero64, Zero32}, "gep_union", BB);
    auto &GEP = *llvm::cast<llvm::GEPOperator>(GEPInst);
    clang::Expr *Idxs[2] = {
        clang::IntegerLiteral::Create(Ctx, llvm::APInt(32, 0), Ctx.IntTy, {}),
        clang::IntegerLiteral::Create(Ctx, llvm::APInt(32, 0), Ctx.IntTy, {})};
    std::string Why;
    clang::Expr *UnionGEP = llvm2c::tryStructuralGEP(
        Ctx, TB, MakePtrExpr(UnionTy, "p_union_gep"), GEP, Idxs, Why);
    check("tryStructuralGEP rejects union records",
          UnionGEP == nullptr && Why.find("union") != std::string::npos, Why);
  }
}

void testGlobalVariableDeclRecoveredTypeBoundaryGuards() {
  std::error_code EC;
  llvm::LLVMContext Ctx;
  llvm::Module M("memory-decl-global-type-guards-test", Ctx);
  M.setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M.setDataLayout("e-p:64:64");

  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *GVFnPtr = new llvm::GlobalVariable(
      M, I64, /*isConstant=*/false, llvm::GlobalValue::ExternalLinkage,
      nullptr, "gv_fnptr");
  auto *GVVoidPtr = new llvm::GlobalVariable(
      M, I64, /*isConstant=*/false, llvm::GlobalValue::ExternalLinkage,
      nullptr, "gv_voidptr");
  auto *GVFwdPtr = new llvm::GlobalVariable(
      M, I64, /*isConstant=*/false, llvm::GlobalValue::ExternalLinkage,
      nullptr, "gv_fwdptr");

  std::shared_ptr<llvm2c::HTypeResult> Result = makeMemoryResult();
  auto *HTCtx = Result->HTCtx.get();
  // 直接函数指针 void (*)()：pointee 是函数类型，不能解包成函数原型。
  auto *FnTy = HTCtx->getFunctionType(false, {}, {});
  auto *FnPtr = HTCtx->getPointerType(false, 64, FnTy);
  // void *：pointee 为 void，不能解包成 void 变量。
  auto *VoidPtr = HTCtx->getPointerType(false, 64, nullptr);
  // struct fwd *：fwd 只有前向声明，没有完整定义，不能解包成结构体变量。
  auto *FwdDecl = RecordDecl::Create(*HTCtx, "fwd");
  auto *FwdPtr =
      HTCtx->getPointerType(false, 64, HTCtx->getRecordType(false, FwdDecl));

  auto SetBoth = [&](llvm::Value *V, notdec::ast::HType *Ty) {
    Result->ValueTypesLower[V] = Ty;
    Result->ValueTypesUpper[V] = Ty;
  };
  SetBoth(GVFnPtr, FnPtr);
  SetBoth(GVVoidPtr, VoidPtr);
  SetBoth(GVFwdPtr, FwdPtr);

  assert(!llvm::verifyModule(M, &llvm::errs()));

  std::shared_ptr<clang::ASTUnit> AST{
      llvm2c::buildAST("memory-decl-global-type-guards-test.c",
                       "x86_64-unknown-linux-gnu")
          .release()};
  llvm::raw_fd_ostream Dummy{"/dev/null", EC};
  auto AM = std::make_shared<llvm2c::ASTManager>(Dummy, AST);
  auto CTR = std::make_shared<llvm2c::ClangTypeResult>(Result, AM);

  // 只声明 fwd 的前向标签、不调用 defineDecls，使 recovered pointee 保持
  // clang 意义上的不完整结构体类型，覆盖 isIncompleteType() 边界。
  CTR->declareDecls();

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

  ScopedTempFile Temp("/tmp/notdec-memory-decl-global-type-guards-test-" +
                      std::to_string(::getpid()) + ".c");
  const std::string &Path = Temp.Path;
  llvm::raw_fd_ostream Out(Path, EC);
  assert(!EC && "cannot open output C file");

  llvm2c::Options Opts;
  Opts.structurer = "structured-phoenix";
  Opts.filterUnusedDefinitions = true;
  llvm2c::CodegenDiagnostics Diags;
  llvm2c::SAContext SCtx(M, MAM, AM, Opts, CTR, Diags);
  SCtx.createDecls();

  llvm2c::DeclPrinter DP(Out, AM->getASTContext().getPrintingPolicy(),
                         AM->getASTContext(), 0, llvm2c::MyPrintingPolicy(),
                         CTR);
  AM->print(DP, /*FilterUnusedDefinitions=*/true);
  Out.flush();
  Out.close();

  std::map<std::string, const clang::VarDecl *> Globals;
  for (const clang::Decl *D : AM->getGlobalDefinitions()->decls()) {
    if (const auto *VD = llvm::dyn_cast<clang::VarDecl>(D)) {
      Globals[VD->getNameAsString()] = VD;
    }
  }
  check("boundary-guards: function pointer global emitted",
        Globals.count("gv_fnptr") != 0);
  check("boundary-guards: function pointer stays pointer-to-function",
        Globals["gv_fnptr"] != nullptr &&
            Globals["gv_fnptr"]->getType()->isFunctionPointerType() &&
            !Globals["gv_fnptr"]->getType()->isFunctionType());
  check("boundary-guards: void pointer global emitted",
        Globals.count("gv_voidptr") != 0);
  check("boundary-guards: void pointer stays void *",
        Globals["gv_voidptr"] != nullptr &&
            Globals["gv_voidptr"]->getType()->isVoidPointerType());
  check("boundary-guards: forward-struct pointer global emitted",
        Globals.count("gv_fwdptr") != 0);
  check("boundary-guards: forward-struct pointer stays pointer to incomplete "
        "struct",
        Globals["gv_fwdptr"] != nullptr &&
            Globals["gv_fwdptr"]->getType()->isPointerType() &&
            Globals["gv_fwdptr"]->getType()->getPointeeType()
                ->isIncompleteType());

  std::ifstream In(Path);
  std::string C((std::istreambuf_iterator<char>(In)),
                std::istreambuf_iterator<char>());
  check("boundary-guards generated C is non-empty", !C.empty());
  check("function pointer declares pointer variable, not function prototype",
        contains(C, "void (*gv_fnptr)(") &&
            !contains(C, "void gv_fnptr("));
  check("void * does not become illegal void variable",
        contains(C, "extern void *gv_voidptr;") &&
            !contains(C, "void gv_voidptr;"));
  check("incomplete struct pointer does not unpack into incomplete variable",
        contains(C, "struct fwd *gv_fwdptr;") &&
            !contains(C, "struct fwd gv_fwdptr;"));
  check("boundary-guards generated C passes LLVM 22 clang -fsyntax-only",
        clangSyntaxOk(Path));
}

// 回归：局部栈 alloca 的恢复 pointee 是前向不完整 typedef（DIR ->
// struct _notdec_opaque_DIR）时，不能直接声明 `DIR buf0;`（clang: variable
// has incomplete type 'DIR'）。应退回 IR 分配类型 char[136]，同时保留到外部
// 函数 closedir(DIR *) 调用点的 `(DIR *)&buf0` 强转。
void testAllocaIncompleteTypedefPointeeFallsBackToAllocatedArray() {
  std::error_code EC;
  llvm::LLVMContext Ctx;
  llvm::Module M("memory-decl-alloca-incomplete-pointee-test", Ctx);
  M.setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M.setDataLayout("e-p:64:64");

  auto *I8 = llvm::Type::getInt8Ty(Ctx);
  auto *I32 = llvm::Type::getInt32Ty(Ctx);
  auto *PtrTy = llvm::PointerType::getUnqual(Ctx);
  auto *BufTy = llvm::ArrayType::get(I8, 136);
  auto *ClosedirTy =
      llvm::FunctionType::get(I32, {PtrTy}, /*isVarArg=*/false);
  auto *Closedir = llvm::Function::Create(
      ClosedirTy, llvm::GlobalValue::ExternalLinkage, "closedir", M);

  auto *UseTy = llvm::FunctionType::get(I32, {}, /*isVarArg=*/false);
  auto *Use = llvm::Function::Create(
      UseTy, llvm::GlobalValue::ExternalLinkage, "use_dir", M);
  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", Use);
  llvm::IRBuilder<> Builder(Entry);
  // 入口块 alloca [136 x i8]（非动态数组分配），有真实调用使用，避免死栈槽清理。
  auto *Buf = Builder.CreateAlloca(BufTy);
  auto *Rc = Builder.CreateCall(Closedir, {Buf});
  Builder.CreateRet(Rc);

  std::unique_ptr<llvm2c::HTypeResult> Result = makeMemoryResult();
  auto *HTCtx = Result->HTCtx.get();
  auto *DirRec = RecordDecl::Create(*HTCtx, "_notdec_opaque_DIR");
  auto *DirTD = notdec::ast::TypedefDecl::Create(
      *HTCtx, "DIR", HTCtx->getRecordType(false, DirRec));
  auto *DirTy = HTCtx->getTypedefType(false, DirTD);
  auto *DirPtr = HTCtx->getPointerType(false, 64, DirTy);
  auto SetBoth = [&](llvm::Value *V, notdec::ast::HType *Ty) {
    Result->ValueTypesLower[V] = Ty;
    Result->ValueTypesUpper[V] = Ty;
  };
  SetBoth(Buf, DirPtr);
  SetBoth(Closedir->getArg(0), DirPtr);

  assert(!llvm::verifyModule(M, &llvm::errs()));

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

  ScopedTempFile Temp("/tmp/notdec-alloca-incomplete-pointee-test-" +
                      std::to_string(::getpid()) + ".c");
  const std::string &Path = Temp.Path;
  llvm::raw_fd_ostream Out(Path, EC);
  assert(!EC && "cannot open output C file");

  llvm2c::Options Opts;
  Opts.structurer = "structured-phoenix";
  Opts.filterUnusedDefinitions = true;
  llvm2c::CodegenRequest Req{M, MAM, std::move(Result), std::move(Opts)};
  llvm2c::CodegenDiagnostics Diags =
      llvm2c::decompileModule(std::move(Req), Out);
  Out.flush();
  Out.close();

  std::ifstream In(Path);
  std::string C((std::istreambuf_iterator<char>(In)),
                std::istreambuf_iterator<char>());
  check("alloca-incomplete: decompiled output is non-empty", !C.empty(), C);
  const std::string FunctionMarker = "// ====== Function Definitions ======";
  std::size_t FunctionPos = C.find(FunctionMarker);
  check("alloca-incomplete: output has function definitions section",
        FunctionPos != std::string::npos, C);
  std::string FunctionBody =
      FunctionPos == std::string::npos ? std::string() : C.substr(FunctionPos);
  check("alloca-incomplete: stack slot lowered to byte array, not incomplete "
        "typedef declaration",
        contains(FunctionBody, "char buf0[136];") &&
            !contains(C, "DIR buf0;") && !contains(C, "DIR buf"),
        C);
  check("alloca-incomplete: call site casts stack slot to DIR *",
        contains(FunctionBody, "(DIR *)&buf0"), C);
  check("alloca-incomplete: opaque DIR forward decl and typedef kept",
        contains(C, "struct _notdec_opaque_DIR;") &&
            contains(C, "typedef struct _notdec_opaque_DIR DIR;"),
        C);
  bool HasNote = false;
  for (const auto &E : Diags.entries()) {
    if (E.Level == llvm2c::CodegenDiagnostics::Severity::Note &&
        contains(E.Message, "incomplete/non-instantiable pointee") &&
        contains(E.Message, "stack buffer")) {
      HasNote = true;
    }
  }
  check("alloca-incomplete: diagnostics note records incomplete pointee "
        "fallback",
        HasNote);
  check("alloca-incomplete: generated C passes LLVM 22 clang -fsyntax-only",
        clangSyntaxOk(Path));
}

struct AnonInlineFixture {
  std::error_code EC;
  llvm::raw_fd_ostream Dummy{"/dev/null", EC};
  std::shared_ptr<clang::ASTUnit> AST{
      llvm2c::buildAST("anon-struct-stack-frame-test.c",
                       "x86_64-unknown-linux-gnu")
          .release()};
  std::shared_ptr<llvm2c::ASTManager> AM{
      std::make_shared<llvm2c::ASTManager>(Dummy, AST)};

  clang::ASTContext &Ctx() { return AM->getASTContext(); }
  clang::SourceLocation Loc() { return clang::SourceLocation(); }
  clang::IdentifierInfo *II(const char *Name) {
    return &Ctx().Idents.get(Name);
  }
  clang::QualType TagTy(clang::RecordDecl *RD) {
    return Ctx().getTypeDeclType(static_cast<const clang::TypeDecl *>(RD));
  }

  clang::RecordDecl *makeRecord(clang::TranslationUnitDecl *TU,
                                clang::TagTypeKind Kind, const char *Name,
                                llvm::ArrayRef<clang::QualType> FieldTys,
                                llvm::ArrayRef<const char *> FieldNames) {
    auto *RD = clang::RecordDecl::Create(Ctx(), Kind, TU, Loc(), Loc(),
                                         II(Name), nullptr);
    RD->startDefinition();
    for (unsigned I = 0; I < FieldTys.size(); ++I) {
      auto *FD = clang::FieldDecl::Create(
          Ctx(), RD, Loc(), Loc(), II(FieldNames[I]), FieldTys[I], nullptr,
          nullptr, false, clang::ICIS_NoInit);
      RD->addDecl(FD);
    }
    RD->completeDefinition();
    TU->addDecl(RD);
    return RD;
  }

  clang::FunctionDecl *
  makeFunction(clang::TranslationUnitDecl *TU, const char *Name,
               clang::QualType RetTy, llvm::ArrayRef<clang::QualType> ParamTys,
               llvm::ArrayRef<const char *> ParamNames,
               clang::StorageClass SC) {
    clang::FunctionProtoType::ExtProtoInfo EPI;
    auto FTy = Ctx().getFunctionType(RetTy, ParamTys, EPI);
    auto *FD = clang::FunctionDecl::Create(
        Ctx(), TU, Loc(), Loc(), II(Name), FTy, /*TInfo=*/nullptr, SC);
    llvm::SmallVector<clang::ParmVarDecl *, 4> Params;
    for (unsigned I = 0; I < ParamTys.size(); ++I) {
      auto *PV = clang::ParmVarDecl::Create(
          Ctx(), FD, Loc(), Loc(), II(ParamNames[I]), ParamTys[I],
          /*TInfo=*/nullptr, clang::SC_None, nullptr);
      Params.push_back(PV);
    }
    FD->setParams(Params);
    TU->addDecl(FD);
    return FD;
  }

  clang::VarDecl *makeLocalVar(clang::FunctionDecl *FD, const char *Name,
                               clang::QualType Ty) {
    auto *VD = clang::VarDecl::Create(
        Ctx(), FD, Loc(), Loc(), II(Name), Ty, /*TInfo=*/nullptr,
        clang::SC_None);
    FD->addDecl(VD);
    return VD;
  }

  clang::VarDecl *makeGlobalVar(clang::TranslationUnitDecl *TU,
                                const char *Name, clang::QualType Ty) {
    auto *VD = clang::VarDecl::Create(
        Ctx(), TU, Loc(), Loc(), II(Name), Ty, /*TInfo=*/nullptr,
        clang::SC_None);
    TU->addDecl(VD);
    return VD;
  }

  clang::DeclStmt *makeDeclStmt(clang::VarDecl *VD) {
    return new (Ctx()) clang::DeclStmt(clang::DeclGroupRef(VD), Loc(), Loc());
  }

  void setBody(clang::FunctionDecl *FD, llvm::ArrayRef<clang::Stmt *> Stmts) {
    FD->setBody(clang::CompoundStmt::Create(
        Ctx(), Stmts, clang::FPOptionsOverride(), Loc(), Loc()));
  }

  clang::ReturnStmt *makeZeroReturn() {
    auto *Zero = clang::IntegerLiteral::Create(
        Ctx(), llvm::APInt(32, 0), Ctx().IntTy, Loc());
    return clang::ReturnStmt::Create(Ctx(), Loc(), Zero, nullptr);
  }

  std::string print(bool Filter) {
    std::string Str;
    llvm::raw_string_ostream OS(Str);
    llvm2c::DeclPrinter DP(OS, Ctx().getPrintingPolicy(), Ctx(), 0,
                           llvm2c::MyPrintingPolicy(), nullptr);
    AM->print(DP, Filter);
    OS.flush();
    return Str;
  }
};

// ASTManager's section comments go to its own stream, while DeclPrinter
// writes declarations to the stream passed to its constructor. Top-level
// definitions therefore start at column 0; function-local inline bodies are
// indented.
bool containsTopLevel(const std::string &Text, const char *Needle) {
  if (Text.rfind(Needle, 0) == 0)
    return true;
  return Text.find(std::string("\n") + Needle) != std::string::npos;
}

void testNamedStackFrameInlinesWithNestedAnon() {
  for (bool Filter : {false, true}) {
    AnonInlineFixture F;
    auto *TUDefs = F.AM->getTypeDefinitions();
    auto *Inner = F.makeRecord(TUDefs, clang::TagTypeKind::Struct,
                               "struct_11", {F.Ctx().IntTy}, {"field_11"});
    auto *Mid = F.makeRecord(TUDefs, clang::TagTypeKind::Union, "union_10",
                             {F.TagTy(Inner)}, {"field_10"});
    auto *Outer = F.makeRecord(
        TUDefs, clang::TagTypeKind::Struct, "main_stack_frame",
        {F.Ctx().IntTy, F.TagTy(Mid)}, {"field_0", "field_1"});
    // Real defineDecls() leaves a forward declaration in TypeDeclarations;
    // the inline selector must suppress that too.
    auto *Fwd = clang::RecordDecl::Create(
        F.Ctx(), clang::TagTypeKind::Struct, F.AM->getTypeDeclarations(),
        F.Loc(), F.Loc(), F.II("main_stack_frame"), nullptr);
    F.AM->getTypeDeclarations()->addDecl(Fwd);

    auto *Fn = F.makeFunction(F.AM->getFunctionDefinitions(), "main",
                              F.Ctx().IntTy, {}, {}, clang::SC_None);
    auto *Local = F.makeLocalVar(Fn, "stack", F.TagTy(Outer));
    clang::Stmt *Body[] = {F.makeDeclStmt(Local), F.makeZeroReturn()};
    F.setBody(Fn, Body);

    std::string Out = F.print(Filter);
    const char *Tag = Filter ? "named-stack-frame/filter=true"
                             : "named-stack-frame/filter=false";
    check((std::string(Tag) +
           ": top-level Type Definitions omits main_stack_frame")
              .c_str(),
          !containsTopLevel(Out, "struct main_stack_frame {"), Out);
    check((std::string(Tag) +
           ": top-level Type Definitions omits nested union_10/struct_11")
              .c_str(),
          !containsTopLevel(Out, "union union_10 {") &&
              !containsTopLevel(Out, "struct struct_11 {"),
          Out);
    check((std::string(Tag) + ": inline body keeps semantic tag name").c_str(),
          contains(Out, "struct main_stack_frame {"), Out);
    check((std::string(Tag) +
           ": nested auto union stays anonymous inline")
              .c_str(),
          contains(Out, "union {") &&
              !contains(Out, "union union_10"),
          Out);
    check((std::string(Tag) +
           ": nested auto struct stays anonymous inline")
              .c_str(),
          contains(Out, "struct {") &&
              !contains(Out, "struct struct_11"),
          Out);
    check((std::string(Tag) + ": host variable follows inline body").c_str(),
          contains(Out, "} stack;"), Out);

    ScopedTempFile Temp("/tmp/notdec-named-stack-frame-test-" +
                        std::to_string(::getpid()) + ".c");
    {
      std::ofstream File(Temp.Path);
      File << Out;
    }
    check((std::string(Tag) +
           ": generated C passes LLVM 22 clang -fsyntax-only")
              .c_str(),
          clangSyntaxOk(Temp.Path));

    const char *PrevEnv = std::getenv("NOTDEC_DISABLE_ANON_INLINE_STRUCT");
    const std::string PrevVal = PrevEnv ? PrevEnv : "";
    setenv("NOTDEC_DISABLE_ANON_INLINE_STRUCT", "1", 1);
    std::string Disabled = F.print(Filter);
    if (PrevEnv != nullptr)
      setenv("NOTDEC_DISABLE_ANON_INLINE_STRUCT", PrevVal.c_str(), 1);
    else
      unsetenv("NOTDEC_DISABLE_ANON_INLINE_STRUCT");
    check((std::string(Tag) +
           ": env toggle restores top-level named definitions")
              .c_str(),
          containsTopLevel(Disabled, "struct main_stack_frame {") &&
              containsTopLevel(Disabled, "union union_10 {") &&
              containsTopLevel(Disabled, "struct struct_11 {"),
          Disabled);
    check((std::string(Tag) +
           ": env toggle restores named local declaration")
              .c_str(),
          contains(Disabled, "struct main_stack_frame stack;") &&
              !contains(Disabled, "} stack;"),
          Disabled);
  }
}

void testNamedOrdinaryRecordsStayTopLevel() {
  for (bool Filter : {false, true}) {
    AnonInlineFixture F;
    auto *TUDefs = F.AM->getTypeDefinitions();
    auto *Filedesc = F.makeRecord(TUDefs, clang::TagTypeKind::Struct,
                                  "FILEDESC", {F.Ctx().IntTy}, {"field_0"});
    auto *FiledescPtr = F.makeRecord(TUDefs, clang::TagTypeKind::Struct,
                                     "FILEDESC_PTR", {F.Ctx().IntTy},
                                     {"field_0"});
    auto *FiledescGlobal = F.makeRecord(
        TUDefs, clang::TagTypeKind::Struct, "FILEDESC_GLOBAL",
        {F.Ctx().IntTy}, {"field_0"});
    for (const char *Name : {"FILEDESC", "FILEDESC_PTR", "FILEDESC_GLOBAL"}) {
      auto *Fwd = clang::RecordDecl::Create(
          F.Ctx(), clang::TagTypeKind::Struct, F.AM->getTypeDeclarations(),
          F.Loc(), F.Loc(), F.II(Name), nullptr);
      F.AM->getTypeDeclarations()->addDecl(Fwd);
    }

    // Multiple uses: direct local value var + pointer parameter declaration.
    auto *UseFn = F.makeFunction(
        F.AM->getFunctionDefinitions(), "use_filedesc", F.Ctx().IntTy, {}, {},
        clang::SC_None);
    auto *Local = F.makeLocalVar(UseFn, "file_desc", F.TagTy(Filedesc));
    clang::Stmt *UseBody[] = {F.makeDeclStmt(Local), F.makeZeroReturn()};
    F.setBody(UseFn, UseBody);
    auto PtrParamTy = F.Ctx().getPointerType(F.TagTy(Filedesc));
    F.makeFunction(F.AM->getFunctionDeclarations(), "ext_filedesc",
                   F.Ctx().VoidTy, {PtrParamTy}, {"arg_0"}, clang::SC_Extern);

    // Pointer-only use: count 1 but Host is Other, not a direct value var.
    auto *PtrFn = F.makeFunction(
        F.AM->getFunctionDefinitions(), "use_filedesc_ptr", F.Ctx().IntTy,
        {}, {}, clang::SC_None);
    auto *PtrLocal =
        F.makeLocalVar(PtrFn, "desc_ptr",
                       F.Ctx().getPointerType(F.TagTy(FiledescPtr)));
    clang::Stmt *PtrBody[] = {F.makeDeclStmt(PtrLocal), F.makeZeroReturn()};
    F.setBody(PtrFn, PtrBody);

    // Global variable host: TU-level var must not inline a named record.
    F.makeGlobalVar(F.AM->getGlobalDefinitions(), "g_file",
                    F.TagTy(FiledescGlobal));

    std::string Out = F.print(Filter);
    const char *Tag = Filter ? "ordinary-named/filter=true"
                             : "ordinary-named/filter=false";
    check((std::string(Tag) +
           ": FILEDESC keeps top-level definition (multi-use)")
              .c_str(),
          containsTopLevel(Out, "struct FILEDESC {"), Out);
    check((std::string(Tag) +
           ": pointer-only named record keeps top-level definition")
              .c_str(),
          containsTopLevel(Out, "struct FILEDESC_PTR {"), Out);
    check((std::string(Tag) +
           ": global named record keeps top-level definition")
              .c_str(),
          containsTopLevel(Out, "struct FILEDESC_GLOBAL {"), Out);
    check((std::string(Tag) +
           ": local declarations stay named, not inline bodies")
              .c_str(),
          contains(Out, "struct FILEDESC file_desc;") &&
              contains(Out, "struct FILEDESC_PTR *desc_ptr;") &&
              !contains(Out, "} file_desc;") &&
              !contains(Out, "} desc_ptr;"),
          Out);

    ScopedTempFile Temp("/tmp/notdec-ordinary-named-record-test-" +
                        std::to_string(::getpid()) + ".c");
    {
      std::ofstream File(Temp.Path);
      File << Out;
    }
    check((std::string(Tag) +
           ": generated C passes LLVM 22 clang -fsyntax-only")
              .c_str(),
          clangSyntaxOk(Temp.Path));
  }
}

// M1 regression: an LLVM stack-frame alloca (%notdec_stack.native) whose local
// VarDecl ended up with the default name `buf0` and whose record was renamed
// to a semantic name without any stack/frame marker (`alloc_buffer_frame`)
// must still inline via the explicit StackFrameVarDecls provenance.
void testMarkedStackFrameDefaultNamesInline() {
  for (bool Filter : {false, true}) {
    AnonInlineFixture F;
    auto *TUDefs = F.AM->getTypeDefinitions();
    auto *Inner = F.makeRecord(TUDefs, clang::TagTypeKind::Struct,
                               "struct_11", {F.Ctx().IntTy}, {"field_11"});
    auto *Mid = F.makeRecord(TUDefs, clang::TagTypeKind::Union, "union_10",
                             {F.TagTy(Inner)}, {"field_10"});
    auto *Outer = F.makeRecord(
        TUDefs, clang::TagTypeKind::Struct, "alloc_buffer_frame",
        {F.Ctx().IntTy, F.TagTy(Mid)}, {"field_0", "field_1"});
    auto *Fwd = clang::RecordDecl::Create(
        F.Ctx(), clang::TagTypeKind::Struct, F.AM->getTypeDeclarations(),
        F.Loc(), F.Loc(), F.II("alloc_buffer_frame"), nullptr);
    F.AM->getTypeDeclarations()->addDecl(Fwd);

    auto *Fn = F.makeFunction(F.AM->getFunctionDefinitions(), "main",
                              F.Ctx().IntTy, {}, {}, clang::SC_None);
    auto *Local = F.makeLocalVar(Fn, "buf0", F.TagTy(Outer));
    F.AM->markStackFrameVarDecl(Local);
    clang::Stmt *Body[] = {F.makeDeclStmt(Local), F.makeZeroReturn()};
    F.setBody(Fn, Body);

    std::string Out = F.print(Filter);
    const char *Tag = Filter ? "marked-stack-frame/default-names/filter=true"
                             : "marked-stack-frame/default-names/filter=false";
    check((std::string(Tag) +
           ": top-level Type Definitions omits alloc_buffer_frame")
              .c_str(),
          !containsTopLevel(Out, "struct alloc_buffer_frame {"),
          Out);
    check((std::string(Tag) +
           ": top-level Type Definitions omits nested anon records")
              .c_str(),
          !containsTopLevel(Out, "union union_10 {") &&
              !containsTopLevel(Out, "struct struct_11 {"),
          Out);
    check((std::string(Tag) + ": inline body keeps semantic tag name").c_str(),
          contains(Out, "struct alloc_buffer_frame {"), Out);
    check((std::string(Tag) + ": default variable name follows inline body")
              .c_str(),
          contains(Out, "} buf0;") &&
              !contains(Out, "struct alloc_buffer_frame buf0;"),
          Out);
    check((std::string(Tag) +
           ": nested auto union/struct stay anonymous inline")
              .c_str(),
          contains(Out, "union {") && contains(Out, "struct {") &&
              !contains(Out, "union union_10") &&
              !contains(Out, "struct struct_11"),
          Out);

    ScopedTempFile Temp("/tmp/notdec-marked-stack-frame-default-names-test-" +
                        std::to_string(::getpid()) + ".c");
    {
      std::ofstream File(Temp.Path);
      File << Out;
    }
    check((std::string(Tag) +
           ": generated C passes LLVM 22 clang -fsyntax-only")
              .c_str(),
          clangSyntaxOk(Temp.Path));
  }
}

// M2 regression: an ordinary named business record hosted by a local variable
// named `frame` must not be treated as a stack frame unless its VarDecl comes
// from a stack-frame alloca or the record carries an explicit stack_frame tag.
void testOrdinaryNamedFrameVarStaysTopLevel() {
  for (bool Filter : {false, true}) {
    AnonInlineFixture F;
    auto *TUDefs = F.AM->getTypeDefinitions();
    auto *Filedesc = F.makeRecord(TUDefs, clang::TagTypeKind::Struct,
                                  "FILEDESC", {F.Ctx().IntTy}, {"field_0"});
    auto *Fwd = clang::RecordDecl::Create(
        F.Ctx(), clang::TagTypeKind::Struct, F.AM->getTypeDeclarations(),
        F.Loc(), F.Loc(), F.II("FILEDESC"), nullptr);
    F.AM->getTypeDeclarations()->addDecl(Fwd);

    auto *Fn = F.makeFunction(F.AM->getFunctionDefinitions(), "main",
                              F.Ctx().IntTy, {}, {}, clang::SC_None);
    auto *Local = F.makeLocalVar(Fn, "frame", F.TagTy(Filedesc));
    clang::Stmt *Body[] = {F.makeDeclStmt(Local), F.makeZeroReturn()};
    F.setBody(Fn, Body);

    std::string Out = F.print(Filter);
    const char *Tag = Filter ? "ordinary-frame-var/filter=true"
                             : "ordinary-frame-var/filter=false";
    check((std::string(Tag) +
           ": single-use FILEDESC keeps top-level definition")
              .c_str(),
          containsTopLevel(Out, "struct FILEDESC {"), Out);
    check((std::string(Tag) +
           ": local variable named frame stays a named declaration")
              .c_str(),
          contains(Out, "struct FILEDESC frame;") &&
              !contains(Out, "} frame;"),
          Out);

    ScopedTempFile Temp("/tmp/notdec-ordinary-frame-var-test-" +
                        std::to_string(::getpid()) + ".c");
    {
      std::ofstream File(Temp.Path);
      File << Out;
    }
    check((std::string(Tag) +
           ": generated C passes LLVM 22 clang -fsyntax-only")
              .c_str(),
          clangSyntaxOk(Temp.Path));
  }
}

// m1 boundary: packed attribute must survive on the named inline stack frame.
void testPackedNamedStackFrameInline() {
  for (bool Filter : {false, true}) {
    AnonInlineFixture F;
    auto *TUDefs = F.AM->getTypeDefinitions();
    auto *Outer = F.makeRecord(
        TUDefs, clang::TagTypeKind::Struct, "main_stack_frame",
        {F.Ctx().IntTy, F.Ctx().CharTy}, {"field_0", "field_1"});
    Outer->addAttr(clang::PackedAttr::Create(F.Ctx()));
    auto *Fwd = clang::RecordDecl::Create(
        F.Ctx(), clang::TagTypeKind::Struct, F.AM->getTypeDeclarations(),
        F.Loc(), F.Loc(), F.II("main_stack_frame"), nullptr);
    F.AM->getTypeDeclarations()->addDecl(Fwd);

    auto *Fn = F.makeFunction(F.AM->getFunctionDefinitions(), "main",
                              F.Ctx().IntTy, {}, {}, clang::SC_None);
    auto *Local = F.makeLocalVar(Fn, "stack", F.TagTy(Outer));
    F.AM->markStackFrameVarDecl(Local);
    clang::Stmt *Body[] = {F.makeDeclStmt(Local), F.makeZeroReturn()};
    F.setBody(Fn, Body);

    std::string Out = F.print(Filter);
    const char *Tag = Filter ? "packed-named-stack-frame/filter=true"
                             : "packed-named-stack-frame/filter=false";
    check((std::string(Tag) +
           ": top-level Type Definitions omits packed main_stack_frame")
              .c_str(),
          !containsTopLevel(
              Out, "struct __attribute__((packed)) main_stack_frame {") &&
              !containsTopLevel(Out, "struct main_stack_frame {"),
          Out);
    check((std::string(Tag) +
           ": inline body keeps packed attribute and semantic tag name")
              .c_str(),
          contains(Out,
                   "struct __attribute__((packed)) main_stack_frame {") &&
              contains(Out, "} stack;"),
          Out);

    ScopedTempFile Temp("/tmp/notdec-packed-named-stack-frame-test-" +
                        std::to_string(::getpid()) + ".c");
    {
      std::ofstream File(Temp.Path);
      File << Out;
    }
    check((std::string(Tag) +
           ": generated C passes LLVM 22 clang -fsyntax-only")
              .c_str(),
          clangSyntaxOk(Temp.Path));
  }
}

std::string extractSection(const std::string &Text, const char *BeginMarker,
                           const char *EndMarker) {
  std::size_t Begin = Text.find(BeginMarker);
  if (Begin == std::string::npos)
    return std::string();
  Begin += std::string(BeginMarker).size();
  std::size_t End = Text.find(EndMarker, Begin);
  if (End == std::string::npos)
    return std::string();
  return Text.substr(Begin, End - Begin);
}

std::size_t countOccurrences(const std::string &Haystack, const char *Needle) {
  const std::string N(Needle);
  std::size_t Count = 0;
  std::size_t Pos = 0;
  while ((Pos = Haystack.find(N, Pos)) != std::string::npos) {
    ++Count;
    Pos += N.size();
  }
  return Count;
}

// 校验 clang -fsyntax-only 0 error / 0 warning：同时检查退出码与 stderr 为空，
// 并用 -Werror 将 warning 升级为错误，避免只检查返回码漏掉诊断。
// Target 非空时追加 `-target <Target>`，用于 32-bit 等非宿主目标校验。
bool clangSyntaxClean(const std::string &Path, std::string &DiagOut,
                      const char *Target = nullptr) {
  static int DiagCounter = 0;
  ScopedTempFile Err("/tmp/notdec-clang-diag-" + std::to_string(::getpid()) +
                     "-" + std::to_string(++DiagCounter) + ".txt");
  std::string Cmd = std::string(ClangPath) + " -fsyntax-only -Werror";
  if (Target != nullptr && *Target != '\0') {
    Cmd += std::string(" -target ") + Target;
  }
  Cmd += " -x c " + Path + " 2> " + Err.Path;
  int Rc = std::system(Cmd.c_str());
  std::ifstream In(Err.Path);
  DiagOut.assign((std::istreambuf_iterator<char>(In)),
                 std::istreambuf_iterator<char>());
  if (Rc != 0 || !DiagOut.empty()) {
    llvm::errs() << "FAIL: clang -fsyntax-only -Werror reported diagnostics "
                    "(rc="
                 << Rc << ")\n"
                 << DiagOut << "\n";
    return false;
  }
  return true;
}

// 回归：llvm.memmove intrinsic 应映射为 C 的 memmove 调用与标准声明
// `void *memmove(void *destination, const void *source, size_t num);`，
// 且不把原始 llvm.memmove intrinsic 名称带进 C 产物。
void testMemmoveIntrinsicDeclaration() {
  std::error_code EC;
  llvm::LLVMContext Ctx;
  llvm::Module M("memory-decl-memmove-intrinsic-test", Ctx);
  M.setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M.setDataLayout("e-p:64:64");

  auto *VoidTy = llvm::Type::getVoidTy(Ctx);
  auto *PtrTy = llvm::PointerType::getUnqual(Ctx);
  auto *CopyTy = llvm::FunctionType::get(VoidTy, {PtrTy, PtrTy},
                                         /*isVarArg=*/false);
  auto *Copy = llvm::Function::Create(
      CopyTy, llvm::GlobalValue::ExternalLinkage, "copy_range", M);
  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", Copy);
  llvm::IRBuilder<> Builder(Entry);
  Builder.CreateMemMove(Copy->getArg(0), llvm::MaybeAlign(1), Copy->getArg(1),
                        llvm::MaybeAlign(1), Builder.getInt64(8),
                        /*isVolatile=*/false);
  Builder.CreateRetVoid();

  assert(!llvm::verifyModule(M, &llvm::errs()));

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

  ScopedTempFile Temp("/tmp/notdec-memmove-intrinsic-test-" +
                      std::to_string(::getpid()) + ".c");
  const std::string &Path = Temp.Path;
  llvm::raw_fd_ostream Out(Path, EC);
  assert(!EC && "cannot open output C file");

  llvm2c::Options Opts;
  Opts.structurer = "structured-phoenix";
  Opts.filterUnusedDefinitions = true;
  llvm2c::decompileModule(M, MAM, Out, std::move(Opts), makeMemoryResult());
  Out.flush();
  Out.close();

  std::ifstream In(Path);
  std::string C((std::istreambuf_iterator<char>(In)),
                std::istreambuf_iterator<char>());
  check("memmove-intrinsic: decompiled output is non-empty", !C.empty(), C);
  const std::string FunctionMarker = "// ====== Function Definitions ======";
  std::size_t FunctionPos = C.find(FunctionMarker);
  check("memmove-intrinsic: output has function definitions section",
        FunctionPos != std::string::npos, C);
  std::string FunctionBody =
      FunctionPos == std::string::npos ? std::string() : C.substr(FunctionPos);
  std::string Decls = extractSection(
      C, "// ====== Function Declarations ======",
      "// ====== End of Function Declarations ======");
  check("memmove-intrinsic: lowered to memmove call",
        contains(FunctionBody, "memmove("), C);
  check("memmove-intrinsic: standard memmove declaration emitted",
        contains(Decls,
                 "void *memmove(void *destination, const void *source, "
                 "unsigned long num)"),
        Decls);
  check("memmove-intrinsic: raw llvm.memmove name absent",
        !contains(C, "llvm.memmove"), C);
  std::string ClangDiag;
  check("memmove-intrinsic: generated C passes clang -fsyntax-only with 0 "
        "error / 0 warning",
        clangSyntaxClean(Path, ClangDiag), ClangDiag);
}

// 回归：模块里已存在非 intrinsic 的 `memmove` 声明时，llvm.memmove intrinsic
// 应复用该声明，不重复生成第二个 memmove 声明。
void testMemmoveIntrinsicReusesExistingDeclaration() {
  std::error_code EC;
  llvm::LLVMContext Ctx;
  llvm::Module M("memory-decl-memmove-reuse-test", Ctx);
  M.setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M.setDataLayout("e-p:64:64");

  auto *VoidTy = llvm::Type::getVoidTy(Ctx);
  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *PtrTy = llvm::PointerType::getUnqual(Ctx);
  auto *ExistingMemmoveTy =
      llvm::FunctionType::get(PtrTy, {PtrTy, PtrTy, I64},
                              /*isVarArg=*/false);
  auto *ExistingMemmove = llvm::Function::Create(
      ExistingMemmoveTy, llvm::GlobalValue::ExternalLinkage, "memmove", M);

  auto *CopyTy = llvm::FunctionType::get(VoidTy, {PtrTy, PtrTy},
                                         /*isVarArg=*/false);
  auto *Copy = llvm::Function::Create(
      CopyTy, llvm::GlobalValue::ExternalLinkage, "copy_range", M);
  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", Copy);
  llvm::IRBuilder<> Builder(Entry);
  Builder.CreateMemMove(Copy->getArg(0), llvm::MaybeAlign(1), Copy->getArg(1),
                        llvm::MaybeAlign(1), Builder.getInt64(8),
                        /*isVolatile=*/false);
  Builder.CreateRetVoid();

  assert(!llvm::verifyModule(M, &llvm::errs()));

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

  ScopedTempFile Temp("/tmp/notdec-memmove-reuse-test-" +
                      std::to_string(::getpid()) + ".c");
  const std::string &Path = Temp.Path;
  llvm::raw_fd_ostream Out(Path, EC);
  assert(!EC && "cannot open output C file");

  llvm2c::Options Opts;
  Opts.structurer = "structured-phoenix";
  Opts.filterUnusedDefinitions = true;
  // 让既有外部声明 memmove 的恢复原型与 C 标准 memmove 一致，避免 clang
  // 对不兼容的库函数重声明告警；既有声明仍来自非 intrinsic 的 IR 函数，
  // intrinsic 调用应复用它而不是新建 destination/source/num 声明。
  std::unique_ptr<llvm2c::HTypeResult> Result = makeMemoryResult();
  auto *HTCtx = Result->HTCtx.get();
  auto *VoidPtr = HTCtx->getPointerType(false, 64, nullptr);
  auto *ConstVoidPtr =
      HTCtx->getPointerType(false, 64, nullptr, /*PointeeConst=*/true);
  auto *U64 = HTCtx->getIntegerType(false, 64, /*IsUnsigned=*/true);
  llvm2c::ExternalDeclPrototypeOverride Override;
  Override.ParamTypeOverrides = {VoidPtr, ConstVoidPtr, U64};
  Result->ExternalDeclPrototypes[ExistingMemmove] = Override;
  llvm2c::decompileModule(M, MAM, Out, std::move(Opts), std::move(Result));
  Out.flush();
  Out.close();

  std::ifstream In(Path);
  std::string C((std::istreambuf_iterator<char>(In)),
                std::istreambuf_iterator<char>());
  check("memmove-reuse: decompiled output is non-empty", !C.empty(), C);
  const std::string FunctionMarker = "// ====== Function Definitions ======";
  std::size_t FunctionPos = C.find(FunctionMarker);
  check("memmove-reuse: output has function definitions section",
        FunctionPos != std::string::npos, C);
  std::string FunctionBody =
      FunctionPos == std::string::npos ? std::string() : C.substr(FunctionPos);
  std::string Decls = extractSection(
      C, "// ====== Function Declarations ======",
      "// ====== End of Function Declarations ======");
  check("memmove-reuse: lowered to memmove call",
        contains(FunctionBody, "memmove("), C);
  check("memmove-reuse: exactly one memmove declaration emitted",
        countOccurrences(Decls, "memmove(") == 1, Decls);
  check("memmove-reuse: existing non-intrinsic declaration reused",
        contains(Decls, "void *memmove(void *arg0, const void *arg1, "
                        "unsigned long arg2)") &&
            !contains(Decls, "destination"),
        Decls);
  check("memmove-reuse: raw llvm.memmove name absent",
        !contains(C, "llvm.memmove"), C);
  std::string ClangDiag;
  check("memmove-reuse: generated C passes clang -fsyntax-only with 0 "
        "error / 0 warning",
        clangSyntaxClean(Path, ClangDiag), ClangDiag);
}

// 回归：llvm.memcpy intrinsic 应映射为标准 C 声明
// `void *memcpy(void *destination, const void *source, size_t num);`，
// 第 2 参数必须是 pointee-const（`const void *`）而非 `void *const`，
// 且 length 参数随目标字长映射为 size_t（x86_64 -> unsigned long）。
void testMemcpyIntrinsicDeclaration() {
  std::error_code EC;
  llvm::LLVMContext Ctx;
  llvm::Module M("memory-decl-memcpy-intrinsic-test", Ctx);
  M.setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M.setDataLayout("e-p:64:64");

  auto *VoidTy = llvm::Type::getVoidTy(Ctx);
  auto *PtrTy = llvm::PointerType::getUnqual(Ctx);
  auto *CopyTy = llvm::FunctionType::get(VoidTy, {PtrTy, PtrTy},
                                         /*isVarArg=*/false);
  auto *Copy = llvm::Function::Create(
      CopyTy, llvm::GlobalValue::ExternalLinkage, "copy_range", M);
  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", Copy);
  llvm::IRBuilder<> Builder(Entry);
  Builder.CreateMemCpy(Copy->getArg(0), llvm::MaybeAlign(1), Copy->getArg(1),
                       llvm::MaybeAlign(1), Builder.getInt64(8),
                       /*isVolatile=*/false);
  Builder.CreateRetVoid();

  assert(!llvm::verifyModule(M, &llvm::errs()));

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

  ScopedTempFile Temp("/tmp/notdec-memcpy-intrinsic-test-" +
                      std::to_string(::getpid()) + ".c");
  const std::string &Path = Temp.Path;
  llvm::raw_fd_ostream Out(Path, EC);
  assert(!EC && "cannot open output C file");

  llvm2c::Options Opts;
  Opts.structurer = "structured-phoenix";
  Opts.filterUnusedDefinitions = true;
  llvm2c::decompileModule(M, MAM, Out, std::move(Opts), makeMemoryResult());
  Out.flush();
  Out.close();

  std::ifstream In(Path);
  std::string C((std::istreambuf_iterator<char>(In)),
                std::istreambuf_iterator<char>());
  check("memcpy-intrinsic: decompiled output is non-empty", !C.empty(), C);
  const std::string FunctionMarker = "// ====== Function Definitions ======";
  std::size_t FunctionPos = C.find(FunctionMarker);
  check("memcpy-intrinsic: output has function definitions section",
        FunctionPos != std::string::npos, C);
  std::string FunctionBody =
      FunctionPos == std::string::npos ? std::string() : C.substr(FunctionPos);
  std::string Decls = extractSection(
      C, "// ====== Function Declarations ======",
      "// ====== End of Function Declarations ======");
  check("memcpy-intrinsic: lowered to memcpy call",
        contains(FunctionBody, "memcpy("), C);
  check("memcpy-intrinsic: standard memcpy declaration emitted",
        contains(Decls,
                 "void *memcpy(void *destination, const void *source, "
                 "unsigned long num)"),
        Decls);
  check("memcpy-intrinsic: source is pointee-const, not void *const",
        !contains(C, "void *const source"), C);
  check("memcpy-intrinsic: raw llvm.memcpy name absent",
        !contains(C, "llvm.memcpy"), C);
  std::string ClangDiag;
  check("memcpy-intrinsic: generated C passes clang -fsyntax-only with 0 "
        "error / 0 warning",
        clangSyntaxClean(Path, ClangDiag), ClangDiag);
}

// 回归：32-bit 目标下 llvm.memmove.p0.p0.i32 的 length 参数是 size_t，
// 应映射为 unsigned int（而非固定 unsigned long），并且 C 能在 i386 clang
// 下 0 error / 0 warning 通过。
void testMemmoveIntrinsic32BitSizeType() {
  std::error_code EC;
  llvm::LLVMContext Ctx;
  llvm::Module M("memory-decl-memmove-i386-test", Ctx);
  M.setTargetTriple(llvm::Triple("i386-unknown-linux-gnu"));
  M.setDataLayout("e-p:32:32");

  auto *VoidTy = llvm::Type::getVoidTy(Ctx);
  auto *PtrTy = llvm::PointerType::getUnqual(Ctx);
  auto *CopyTy = llvm::FunctionType::get(VoidTy, {PtrTy, PtrTy},
                                         /*isVarArg=*/false);
  auto *Copy = llvm::Function::Create(
      CopyTy, llvm::GlobalValue::ExternalLinkage, "copy_range", M);
  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", Copy);
  llvm::IRBuilder<> Builder(Entry);
  Builder.CreateMemMove(Copy->getArg(0), llvm::MaybeAlign(1), Copy->getArg(1),
                        llvm::MaybeAlign(1), Builder.getInt32(8),
                        /*isVolatile=*/false);
  Builder.CreateRetVoid();

  assert(!llvm::verifyModule(M, &llvm::errs()));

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

  ScopedTempFile Temp("/tmp/notdec-memmove-i386-test-" +
                      std::to_string(::getpid()) + ".c");
  const std::string &Path = Temp.Path;
  llvm::raw_fd_ostream Out(Path, EC);
  assert(!EC && "cannot open output C file");

  llvm2c::Options Opts;
  Opts.structurer = "structured-phoenix";
  Opts.filterUnusedDefinitions = true;
  llvm2c::decompileModule(M, MAM, Out, std::move(Opts), makeMemoryResult());
  Out.flush();
  Out.close();

  std::ifstream In(Path);
  std::string C((std::istreambuf_iterator<char>(In)),
                std::istreambuf_iterator<char>());
  check("memmove-i386: decompiled output is non-empty", !C.empty(), C);
  const std::string FunctionMarker = "// ====== Function Definitions ======";
  std::size_t FunctionPos = C.find(FunctionMarker);
  check("memmove-i386: output has function definitions section",
        FunctionPos != std::string::npos, C);
  std::string FunctionBody =
      FunctionPos == std::string::npos ? std::string() : C.substr(FunctionPos);
  std::string Decls = extractSection(
      C, "// ====== Function Declarations ======",
      "// ====== End of Function Declarations ======");
  check("memmove-i386: lowered to memmove call",
        contains(FunctionBody, "memmove("), C);
  check("memmove-i386: 32-bit size_t in standard memmove declaration",
        contains(Decls,
                 "void *memmove(void *destination, const void *source, "
                 "unsigned int num)"),
        Decls);
  check("memmove-i386: raw llvm.memmove name absent",
        !contains(C, "llvm.memmove"), C);
  std::string ClangDiag;
  check("memmove-i386: generated C passes i386 clang -fsyntax-only with 0 "
        "error / 0 warning",
        clangSyntaxClean(Path, ClangDiag, "i386-unknown-linux-gnu"), ClangDiag);
}

// 回归：llvm.memmove 的常量全局地址实参（inttoptr i64 41040 -> global_2）
// 在参数强转阶段应解析为 &global_2，且裁剪 isvolatile 后参数不错位。
void testMemmoveIntrinsicConstantGlobalAddress() {
  std::error_code EC;
  llvm::LLVMContext Ctx;
  llvm::Module M("memory-decl-memmove-global-arg-test", Ctx);
  M.setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M.setDataLayout("e-p:64:64");

  auto *VoidTy = llvm::Type::getVoidTy(Ctx);
  auto *PtrTy = llvm::PointerType::getUnqual(Ctx);
  auto *CopyTy =
      llvm::FunctionType::get(VoidTy, {PtrTy}, /*isVarArg=*/false);
  auto *Copy = llvm::Function::Create(
      CopyTy, llvm::GlobalValue::ExternalLinkage, "copy_to_global", M);
  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", Copy);
  llvm::IRBuilder<> Builder(Entry);
  auto *Dst =
      Builder.CreateIntToPtr(Builder.getInt64(41040), Builder.getPtrTy());
  Builder.CreateMemMove(Dst, llvm::MaybeAlign(1), Copy->getArg(0),
                        llvm::MaybeAlign(1), Builder.getInt64(8),
                        /*isVolatile=*/false);
  Builder.CreateRetVoid();

  assert(!llvm::verifyModule(M, &llvm::errs()));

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

  ScopedTempFile Temp("/tmp/notdec-memmove-global-arg-test-" +
                      std::to_string(::getpid()) + ".c");
  const std::string &Path = Temp.Path;
  llvm::raw_fd_ostream Out(Path, EC);
  assert(!EC && "cannot open output C file");

  llvm2c::Options Opts;
  Opts.structurer = "structured-phoenix";
  Opts.filterUnusedDefinitions = true;
  llvm2c::decompileModule(M, MAM, Out, std::move(Opts), makeMemoryResult());
  Out.flush();
  Out.close();

  std::ifstream In(Path);
  std::string C((std::istreambuf_iterator<char>(In)),
                std::istreambuf_iterator<char>());
  check("memmove-global-arg: decompiled output is non-empty", !C.empty(), C);
  const std::string FunctionMarker = "// ====== Function Definitions ======";
  std::size_t FunctionPos = C.find(FunctionMarker);
  check("memmove-global-arg: output has function definitions section",
        FunctionPos != std::string::npos, C);
  std::string FunctionBody =
      FunctionPos == std::string::npos ? std::string() : C.substr(FunctionPos);
  check("memmove-global-arg: lowered to memmove call",
        contains(FunctionBody, "memmove("), C);
  check("memmove-global-arg: constant address 41040 resolves to &global_2",
        contains(FunctionBody, "&global_2"), C);
  check("memmove-global-arg: raw 41040L integer cast absent",
        !contains(FunctionBody, "41040L"), C);
  std::string ClangDiag;
  check("memmove-global-arg: generated C passes clang -fsyntax-only with 0 "
        "error / 0 warning",
        clangSyntaxClean(Path, ClangDiag), ClangDiag);
}

// 回归：间接调用 `%res = call i64 %fn(...)` 的 `%fn` 恢复类型为
// `(void (*)())*`（即 C 的 `void (*)(void)`）时，调用点会按结果类型强转为
// 返回整型的函数指针；CallExpr 的返回类型必须取强转后的函数类型，否则会
// 生成非法 `void v0;`（clang: variable has incomplete type 'void'）。
void testIndirectCallVoidFnPtrNonVoidResult() {
  std::error_code EC;
  llvm::LLVMContext Ctx;
  llvm::Module M("memory-decl-indirect-call-void-fnptr-test", Ctx);
  M.setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M.setDataLayout("e-p:64:64");

  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *PtrTy = llvm::PointerType::getUnqual(Ctx);
  auto *CallerTy =
      llvm::FunctionType::get(I64, {I64, I64, PtrTy}, /*isVarArg=*/false);
  auto *Caller = llvm::Function::Create(
      CallerTy, llvm::GlobalValue::ExternalLinkage, "call_through_void_fnptr",
      M);
  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", Caller);
  llvm::IRBuilder<> Builder(Entry);
  auto *FnArg = Caller->getArg(2);
  llvm::Value *CallArgs[] = {Caller->getArg(0), Caller->getArg(1)};
  auto *Res = Builder.CreateCall(
      llvm::FunctionType::get(I64, {I64, I64}, /*isVarArg=*/false), FnArg,
      CallArgs, "res");
  // 让结果有多个使用，强制落盘为局部临时变量以覆盖 cacheExpr 路径。
  auto *R1 = Builder.CreateAdd(Res, Builder.getInt64(1), "r1");
  auto *R2 = Builder.CreateMul(Res, Builder.getInt64(2), "r2");
  Builder.CreateRet(Builder.CreateAdd(R1, R2, "r3"));

  std::unique_ptr<llvm2c::HTypeResult> Result = makeMemoryResult();
  auto *HTCtx = Result->HTCtx.get();
  auto *VoidFnTy = HTCtx->getFunctionType(false, {}, {});
  auto *VoidFnPtr = HTCtx->getPointerType(false, 64, VoidFnTy);
  check("indirect-void-fnptr: callee HType formatting is (void (*)())*",
        VoidFnPtr->getAsString() == "(void (*)())*");
  auto SetBoth = [&](llvm::Value *V, notdec::ast::HType *Ty) {
    Result->ValueTypesLower[V] = Ty;
    Result->ValueTypesUpper[V] = Ty;
  };
  SetBoth(FnArg, VoidFnPtr);

  assert(!llvm::verifyModule(M, &llvm::errs()));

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

  ScopedTempFile Temp("/tmp/notdec-indirect-call-void-fnptr-test-" +
                      std::to_string(::getpid()) + ".c");
  const std::string &Path = Temp.Path;
  llvm::raw_fd_ostream Out(Path, EC);
  assert(!EC && "cannot open output C file");

  llvm2c::Options Opts;
  Opts.structurer = "structured-phoenix";
  Opts.filterUnusedDefinitions = true;
  llvm2c::decompileModule(M, MAM, Out, std::move(Opts), std::move(Result));
  Out.flush();
  Out.close();

  std::ifstream In(Path);
  std::string C((std::istreambuf_iterator<char>(In)),
                std::istreambuf_iterator<char>());
  check("indirect-void-fnptr: decompiled output is non-empty", !C.empty(), C);
  const std::string FunctionMarker = "// ====== Function Definitions ======";
  std::size_t FunctionPos = C.find(FunctionMarker);
  check("indirect-void-fnptr: output has function definitions section",
        FunctionPos != std::string::npos, C);
  std::string FunctionBody =
      FunctionPos == std::string::npos ? std::string() : C.substr(FunctionPos);
  check("indirect-void-fnptr: call casts callee to non-void function pointer",
        contains(FunctionBody, "long (*"), C);
  check("indirect-void-fnptr: no void temporary declaration",
        !contains(FunctionBody, "void v") &&
            !contains(FunctionBody, "void res;") &&
            !contains(FunctionBody, "void temp"),
        C);
  check("indirect-void-fnptr: call result cached as integer local",
        contains(FunctionBody, "\n    long res;\n"), C);
  check("indirect-void-fnptr: call result assigned from cast call",
        contains(FunctionBody, "res = ((long (*"), C);
  std::string ClangDiag;
  check("indirect-void-fnptr: generated C passes clang -fsyntax-only -Werror",
        clangSyntaxClean(Path, ClangDiag), ClangDiag);
}

// 负向/保持不变：真正的 `call void %fn()` 不应被强转为非 void 函数指针，
// 也不应为 0-use 调用结果创建临时变量。
void testIndirectVoidCallStaysVoid() {
  std::error_code EC;
  llvm::LLVMContext Ctx;
  llvm::Module M("memory-decl-indirect-void-call-test", Ctx);
  M.setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M.setDataLayout("e-p:64:64");

  auto *VoidTy = llvm::Type::getVoidTy(Ctx);
  auto *PtrTy = llvm::PointerType::getUnqual(Ctx);
  auto *CallerTy =
      llvm::FunctionType::get(VoidTy, {PtrTy}, /*isVarArg=*/false);
  auto *Caller = llvm::Function::Create(
      CallerTy, llvm::GlobalValue::ExternalLinkage,
      "call_through_void_fnptr_void", M);
  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", Caller);
  llvm::IRBuilder<> Builder(Entry);
  auto *FnArg = Caller->getArg(0);
  Builder.CreateCall(
      llvm::FunctionType::get(VoidTy, {}, /*isVarArg=*/false), FnArg);
  Builder.CreateRetVoid();

  std::unique_ptr<llvm2c::HTypeResult> Result = makeMemoryResult();
  auto *HTCtx = Result->HTCtx.get();
  auto *VoidFnTy = HTCtx->getFunctionType(false, {}, {});
  auto *VoidFnPtr = HTCtx->getPointerType(false, 64, VoidFnTy);
  auto SetBoth = [&](llvm::Value *V, notdec::ast::HType *Ty) {
    Result->ValueTypesLower[V] = Ty;
    Result->ValueTypesUpper[V] = Ty;
  };
  SetBoth(FnArg, VoidFnPtr);

  assert(!llvm::verifyModule(M, &llvm::errs()));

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

  ScopedTempFile Temp("/tmp/notdec-indirect-void-call-test-" +
                      std::to_string(::getpid()) + ".c");
  const std::string &Path = Temp.Path;
  llvm::raw_fd_ostream Out(Path, EC);
  assert(!EC && "cannot open output C file");

  llvm2c::Options Opts;
  Opts.structurer = "structured-phoenix";
  Opts.filterUnusedDefinitions = true;
  llvm2c::decompileModule(M, MAM, Out, std::move(Opts), std::move(Result));
  Out.flush();
  Out.close();

  std::ifstream In(Path);
  std::string C((std::istreambuf_iterator<char>(In)),
                std::istreambuf_iterator<char>());
  check("indirect-void-call: decompiled output is non-empty", !C.empty(), C);
  const std::string FunctionMarker = "// ====== Function Definitions ======";
  std::size_t FunctionPos = C.find(FunctionMarker);
  check("indirect-void-call: output has function definitions section",
        FunctionPos != std::string::npos, C);
  std::string FunctionBody =
      FunctionPos == std::string::npos ? std::string() : C.substr(FunctionPos);
  check("indirect-void-call: call expression preserved",
        contains(FunctionBody, "arg0();") ||
            contains(FunctionBody, "(arg0)();"),
        C);
  check("indirect-void-call: callee not cast to non-void function pointer",
        !contains(FunctionBody, "long (*") &&
            !contains(FunctionBody, "unsigned long (*"),
        C);
  check("indirect-void-call: no temporary variable created",
        !contains(FunctionBody, "void v") &&
            !contains(FunctionBody, "long v"),
        C);
  std::string ClangDiag;
  check("indirect-void-call: generated C passes clang -fsyntax-only -Werror",
        clangSyntaxClean(Path, ClangDiag), ClangDiag);
}

std::string decompileMemoryModuleToCFile(
    llvm::Module &M, std::unique_ptr<llvm2c::HTypeResult> Result,
    const std::string &Path) {
  std::error_code EC;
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

  llvm::raw_fd_ostream Out(Path, EC);
  assert(!EC && "cannot open output C file");
  llvm2c::Options Opts;
  Opts.structurer = "structured-phoenix";
  Opts.filterUnusedDefinitions = true;
  llvm2c::decompileModule(M, MAM, Out, std::move(Opts), std::move(Result));
  Out.flush();
  Out.close();

  std::ifstream In(Path);
  return std::string((std::istreambuf_iterator<char>(In)),
                     std::istreambuf_iterator<char>());
}

std::string functionDefinitionsOf(const std::string &C) {
  const std::string Marker = "// ====== Function Definitions ======";
  std::size_t FunctionPos = C.find(Marker);
  return FunctionPos == std::string::npos ? std::string()
                                          : C.substr(FunctionPos);
}

// 回归：CFGBuilder 间接调用的防御分支。`%fn` 恢复为 `void (*)()`，但调用点
// 结果 IR 类型为 i64。强转前恢复签名携带过期的 void 返回类型，防御分支必须
// 用 RetTy（i64 -> long）修复 CallExpr 返回类型，并保留结果赋值而非零值兜底。
void testIndirectCallDefenseBranchVoidCalleeLongResult() {
  llvm::LLVMContext Ctx;
  llvm::Module M("memory-decl-indirect-call-defense-i64-test", Ctx);
  M.setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M.setDataLayout("e-p:64:64");

  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *PtrTy = llvm::PointerType::getUnqual(Ctx);
  auto *CallerTy =
      llvm::FunctionType::get(I64, {PtrTy, I64}, /*isVarArg=*/false);
  auto *Caller = llvm::Function::Create(
      CallerTy, llvm::GlobalValue::ExternalLinkage, "call_through_void_fnptr2",
      M);
  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", Caller);
  llvm::IRBuilder<> Builder(Entry);
  auto *FnArg = Caller->getArg(0);
  auto *Res = Builder.CreateCall(
      llvm::FunctionType::get(I64, {I64}, /*isVarArg=*/false), FnArg,
      {Caller->getArg(1)}, "res");
  // 两个使用点强制 cacheExpr 落盘为局部临时变量。
  auto *R1 = Builder.CreateAdd(Res, Builder.getInt64(1), "r1");
  auto *R2 = Builder.CreateMul(Res, Builder.getInt64(2), "r2");
  Builder.CreateRet(Builder.CreateAdd(R1, R2, "r3"));

  std::unique_ptr<llvm2c::HTypeResult> Result = makeMemoryResult();
  auto *HTCtx = Result->HTCtx.get();
  auto *VoidFnTy = HTCtx->getFunctionType(false, {}, {});
  auto *VoidFnPtr = HTCtx->getPointerType(false, 64, VoidFnTy);
  Result->ValueTypesLower[FnArg] = VoidFnPtr;
  Result->ValueTypesUpper[FnArg] = VoidFnPtr;

  assert(!llvm::verifyModule(M, &llvm::errs()));

  ScopedTempFile Temp("/tmp/notdec-indirect-call-defense-i64-" +
                      std::to_string(::getpid()) + ".c");
  std::string C = decompileMemoryModuleToCFile(M, std::move(Result), Temp.Path);
  check("indirect-defense-i64: decompiled output is non-empty", !C.empty(), C);
  std::string FunctionBody = functionDefinitionsOf(C);
  check("indirect-defense-i64: output has function definitions section",
        !FunctionBody.empty(), C);
  check("indirect-defense-i64: call result cached as integer local",
        contains(FunctionBody, "\n    long res;\n"), C);
  check("indirect-defense-i64: call result assigned from cast call",
        contains(FunctionBody, "res = ((long (*"), C);
  check("indirect-defense-i64: no void temporary or zero fallback",
        !contains(FunctionBody, "void v") &&
            !contains(FunctionBody, "void res;") &&
            !contains(FunctionBody, "res = 0"),
        C);
  std::string ClangDiag;
  check("indirect-defense-i64: generated C passes clang -fsyntax-only -Werror",
        clangSyntaxClean(Temp.Path, ClangDiag), ClangDiag);
}

// 回归：CFGBuilder 防御分支对“IR 非 void、但 TypeBuilder 无法表达返回类型”
// 的间接调用：`spirv.Literal` 布局类型为 void，visitType 返回 void，防御分支
// 最终回退到 unsigned long，重建函数指针签名并重新 checkCast callee。
void testIndirectCallDefenseBranchUnsizedReturnType() {
  llvm::LLVMContext Ctx;
  llvm::Module M("memory-decl-indirect-call-defense-unsized-test", Ctx);
  M.setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M.setDataLayout("e-p:64:64");

  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *PtrTy = llvm::PointerType::getUnqual(Ctx);
  auto *VoidTy = llvm::Type::getVoidTy(Ctx);
  auto *TargetTy = llvm::TargetExtType::get(Ctx, "spirv.Literal", {}, {});
  auto *SinkTy = llvm::FunctionType::get(VoidTy, {PtrTy}, /*isVarArg=*/true);
  auto *Sink = llvm::Function::Create(
      SinkTy, llvm::GlobalValue::ExternalLinkage, "sink", M);
  auto *CallerTy =
      llvm::FunctionType::get(VoidTy, {PtrTy, PtrTy, I64}, /*isVarArg=*/false);
  auto *Caller = llvm::Function::Create(
      CallerTy, llvm::GlobalValue::ExternalLinkage,
      "call_through_unsized_fnptr", M);
  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", Caller);
  llvm::IRBuilder<> Builder(Entry);
  auto *OutArg = Caller->getArg(0);
  auto *FnArg = Caller->getArg(1);
  auto *Res = Builder.CreateCall(
      llvm::FunctionType::get(TargetTy, {I64}, /*isVarArg=*/false), FnArg,
      {Caller->getArg(2)}, "res");
  // 两个可变参数调用使用点强制 cacheExpr 落盘为局部临时变量。
  Builder.CreateCall(Sink, {OutArg, Res});
  Builder.CreateCall(Sink, {OutArg, Res});
  Builder.CreateRetVoid();

  std::unique_ptr<llvm2c::HTypeResult> Result = makeMemoryResult();
  auto *HTCtx = Result->HTCtx.get();
  auto *VoidFnTy = HTCtx->getFunctionType(false, {}, {});
  auto *VoidFnPtr = HTCtx->getPointerType(false, 64, VoidFnTy);
  Result->ValueTypesLower[FnArg] = VoidFnPtr;
  Result->ValueTypesUpper[FnArg] = VoidFnPtr;

  assert(!llvm::verifyModule(M, &llvm::errs()));

  ScopedTempFile Temp("/tmp/notdec-indirect-call-defense-unsized-" +
                      std::to_string(::getpid()) + ".c");
  std::string C = decompileMemoryModuleToCFile(M, std::move(Result), Temp.Path);
  check("indirect-defense-unsized: decompiled output is non-empty", !C.empty(),
        C);
  std::string FunctionBody = functionDefinitionsOf(C);
  check("indirect-defense-unsized: output has function definitions section",
        !FunctionBody.empty(), C);
  check("indirect-defense-unsized: result falls back to unsigned long local",
        contains(FunctionBody, "\n    unsigned long res;\n"), C);
  check("indirect-defense-unsized: callee re-cast to unsigned long fn pointer",
        contains(FunctionBody, "(unsigned long (*"), C);
  check("indirect-defense-unsized: result assigned from cast call",
        contains(FunctionBody, "res = ((unsigned long (*"), C);
  check("indirect-defense-unsized: no void declaration or zero fallback",
        !contains(FunctionBody, "void res;") &&
            !contains(FunctionBody, "res = 0"),
        C);
  std::string ClangDiag;
  check(
      "indirect-defense-unsized: generated C passes clang -fsyntax-only -Werror",
      clangSyntaxClean(Temp.Path, ClangDiag), ClangDiag);
}

// 回归：cacheExpr 的 void 源表达式安全路径。直接调用一个 C 声明返回 void
// （IR 返回 `spirv.Literal`，visitType 降级为 void）但结果有使用的外部函数：
// 旧实现会生成非法 `(unsigned long)ext_l(p)` 强转；修复后应把调用作为独立
// 语句保留副作用，再用合法零值写入临时变量。
void testCacheExprVoidSourceCallZeroFallback() {
  llvm::LLVMContext Ctx;
  llvm::Module M("memory-decl-cache-void-source-test", Ctx);
  M.setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M.setDataLayout("e-p:64:64");

  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *PtrTy = llvm::PointerType::getUnqual(Ctx);
  auto *VoidTy = llvm::Type::getVoidTy(Ctx);
  auto *TargetTy = llvm::TargetExtType::get(Ctx, "spirv.Literal", {}, {});
  auto *ExtTy =
      llvm::FunctionType::get(TargetTy, {PtrTy}, /*isVarArg=*/false);
  auto *Ext = llvm::Function::Create(
      ExtTy, llvm::GlobalValue::ExternalLinkage, "ext_l", M);
  auto *SinkTy = llvm::FunctionType::get(VoidTy, {PtrTy}, /*isVarArg=*/true);
  auto *Sink = llvm::Function::Create(
      SinkTy, llvm::GlobalValue::ExternalLinkage, "sink", M);
  auto *CallerTy =
      llvm::FunctionType::get(VoidTy, {PtrTy}, /*isVarArg=*/false);
  auto *Caller = llvm::Function::Create(
      CallerTy, llvm::GlobalValue::ExternalLinkage, "call_void_source", M);
  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", Caller);
  llvm::IRBuilder<> Builder(Entry);
  auto *OutArg = Caller->getArg(0);
  auto *Res = Builder.CreateCall(Ext, {OutArg}, "res");
  Builder.CreateCall(Sink, {OutArg, Res});
  Builder.CreateCall(Sink, {OutArg, Res});
  Builder.CreateRetVoid();
  (void)I64;
  (void)VoidTy;

  assert(!llvm::verifyModule(M, &llvm::errs()));

  ScopedTempFile Temp("/tmp/notdec-cache-void-source-" +
                      std::to_string(::getpid()) + ".c");
  std::string C = decompileMemoryModuleToCFile(M, makeMemoryResult(), Temp.Path);
  check("cache-void-source: decompiled output is non-empty", !C.empty(), C);
  std::string FunctionBody = functionDefinitionsOf(C);
  check("cache-void-source: output has function definitions section",
        !FunctionBody.empty(), C);
  check("cache-void-source: result cached as unsigned long local",
        contains(FunctionBody, "\n    unsigned long res;\n"), C);
  check("cache-void-source: void call emitted as standalone statement",
        contains(FunctionBody, "ext_l(arg0);") ||
            contains(FunctionBody, "ext_l(p);") ||
            contains(FunctionBody, "\n    ext_l("),
        C);
  check("cache-void-source: no invalid cast from void call",
        !contains(FunctionBody, "(unsigned long)ext_l") &&
            !contains(FunctionBody, "(long)ext_l"),
        C);
  check("cache-void-source: temp assigned legal zero value",
        contains(FunctionBody, "res = 0UL;"), C);
  std::string ClangDiag;
  check("cache-void-source: generated C passes clang -fsyntax-only -Werror",
        clangSyntaxClean(Temp.Path, ClangDiag), ClangDiag);
}

} // namespace
 
int main() {
  try {
    testCreateMemoryDeclsAndGetGlobal();
    testDecompileIntToPtrFoldsToGlobals();
    testCallConstantIntPointerArgResolvesGlobals();
    testGlobalVariableDeclUnwrapsStoragePointer();
    testLayoutPaddingAndUnionWrappers();
    testUnionOffsetAccessSemantics();
    testFilterUnusedUnionWrapperRecursive();
    testIncompleteCyclicAlignmentGuards();
    testSyntheticFieldConsumers();
    testGlobalVariableDeclRecoveredTypeBoundaryGuards();
    testAllocaIncompleteTypedefPointeeFallsBackToAllocatedArray();
    testNamedStackFrameInlinesWithNestedAnon();
    testNamedOrdinaryRecordsStayTopLevel();
    testMarkedStackFrameDefaultNamesInline();
    testOrdinaryNamedFrameVarStaysTopLevel();
    testPackedNamedStackFrameInline();
    testMemmoveIntrinsicDeclaration();
    testMemmoveIntrinsicReusesExistingDeclaration();
    testMemcpyIntrinsicDeclaration();
    testMemmoveIntrinsic32BitSizeType();
    testMemmoveIntrinsicConstantGlobalAddress();
    testIndirectCallVoidFnPtrNonVoidResult();
    testIndirectVoidCallStaysVoid();
    testIndirectCallDefenseBranchVoidCalleeLongResult();
    testIndirectCallDefenseBranchUnsizedReturnType();
    testCacheExprVoidSourceCallZeroFallback();
  } catch (const std::exception &E) {
    llvm::errs() << "memory-decl-globals-test: FAILED: " << E.what() << "\n";
    return 1;
  }
  llvm::errs() << "memory-decl-globals-test: " << Passed
               << " checks passed\n";
  return 0;
}
