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
#include "notdec-llvm2c/TypeManager.h"
#include "notdec-llvm2c/Utils.h"

#include <cassert>
#include <cstdio>
#include <cstdlib>
#include <fstream>
#include <iterator>
#include <map>
#include <memory>
#include <string>

#include <unistd.h>

#include <clang/AST/ASTContext.h>
#include <clang/AST/Decl.h>
#include <clang/AST/Expr.h>
#include <clang/AST/PrettyPrinter.h>
#include <clang/AST/Type.h>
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
using notdec::ast::FieldDecl;
using notdec::ast::HType;
using notdec::ast::HTypeContext;
using notdec::ast::RecordDecl;

constexpr const char *ClangPath = "/sn640/NotDec/llvm-22.1.0.obj/bin/clang";

int Passed = 0;

void check(const char *What, bool Cond, const std::string &Dump = "") {
  if (!Cond) {
    llvm::errs() << "FAIL: " << What << "\n";
    if (!Dump.empty()) {
      llvm::errs() << "----- output -----\n" << Dump << "\n------------------\n";
    }
  }
  assert(Cond && What);
  ++Passed;
}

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
  auto *Sum = Builder.CreateAdd(V2, Builder.CreateZExt(V3, I64), "sum");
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

  std::string Path = "/tmp/notdec-memory-decl-globals-test-" +
                     std::to_string(::getpid()) + ".c";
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
  std::remove(Path.c_str());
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

  std::string Path = "/tmp/notdec-memory-decl-call-globals-test-" +
                     std::to_string(::getpid()) + ".c";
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
  std::remove(Path.c_str());
}

} // namespace

int main() {
  testCreateMemoryDeclsAndGetGlobal();
  testDecompileIntToPtrFoldsToGlobals();
  testCallConstantIntPointerArgResolvesGlobals();
  llvm::errs() << "memory-decl-globals-test: " << Passed
               << " checks passed\n";
  return 0;
}
