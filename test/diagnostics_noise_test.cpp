// 回归测试：S18-C1-5 notdec.log 诊断噪声治理。
//
// 1) tryHandlePtrAdd 的 5 条 byte-wise fallback 路径不再打印 stderr/AST dump，
//    改为按 (level, function, message) 聚合到 CodegenDiagnostics note；
//    Quiet=true 不记录，Diag==nullptr 不崩溃且不输出 stderr，C 表达式仍回退到
//    `(char *)base + byte_offset`。
// 2) multi-return function type 降级不再打印 Warning，而是写 note。
// 3) decompileModule 的间接调用路径：合法函数指针 callee 不再打印
//    "Func ptr call does no arg casting"（也不产生 note）；非函数指针 callee
//    （void*）记录 note，stderr 不再出现旧的 indirect call Warning。

#include "notdec-llvm2c/Interface.h"
#include "notdec-llvm2c/StructuralAnalysis.h"
#include "notdec-llvm2c/TypeManager.h"
#include "notdec-llvm2c/Utils.h"

#include <cstdio>
#include <cstdlib>
#include <exception>
#include <fstream>
#include <iterator>
#include <memory>
#include <stdexcept>
#include <string>
#include <vector>

#include <fcntl.h>
#include <unistd.h>

#include <clang/AST/ASTContext.h>
#include <clang/AST/Decl.h>
#include <clang/AST/Expr.h>
#include <clang/AST/Type.h>
#include <clang/Frontend/ASTUnit.h>
#include <llvm/ADT/APInt.h>
#include <llvm/ADT/StringRef.h>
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
using notdec::ast::UnionDecl;

int Passed = 0;

void check(const char *What, bool Cond, const std::string &Dump = "") {
  if (!Cond) {
    llvm::errs() << "FAIL: " << What << "\n";
    if (!Dump.empty()) {
      llvm::errs() << "----- detail -----\n" << Dump << "\n------------------\n";
    }
    throw std::runtime_error(std::string("check failed: ") + What);
  }
  ++Passed;
}

bool contains(const std::string &Haystack, const char *Needle) {
  return Haystack.find(Needle) != std::string::npos;
}

std::string tempPath(const char *Suffix) {
  static int Counter = 0;
  return "/tmp/notdec-diagnostics-noise-" + std::to_string(::getpid()) + "-" +
         std::to_string(Counter++) + Suffix;
}

// RAII 重定向 stderr 到临时文件；异常展开时析构也会恢复原 fd。
struct StderrCapture {
  int Saved = -1;
  int Fd = -1;
  std::string Path = tempPath(".log");
  bool Finished = false;

  StderrCapture() {
    llvm::errs().flush();
    std::fflush(stderr);
    Saved = ::dup(STDERR_FILENO);
    Fd = ::open(Path.c_str(), O_CREAT | O_WRONLY | O_TRUNC, 0600);
    if (Saved < 0 || Fd < 0) {
      throw std::runtime_error("failed to redirect stderr");
    }
    if (::dup2(Fd, STDERR_FILENO) < 0) {
      throw std::runtime_error("failed to dup2 stderr");
    }
  }

  std::string finish() {
    llvm::errs().flush();
    std::fflush(stderr);
    if (Saved >= 0) {
      ::dup2(Saved, STDERR_FILENO);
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
    Finished = true;
    return Log;
  }

  ~StderrCapture() {
    if (Finished) {
      return;
    }
    llvm::errs().flush();
    std::fflush(stderr);
    if (Saved >= 0) {
      ::dup2(Saved, STDERR_FILENO);
      ::close(Saved);
    }
    if (Fd >= 0) {
      ::close(Fd);
    }
    if (!Path.empty()) {
      std::remove(Path.c_str());
    }
  }

  StderrCapture(const StderrCapture &) = delete;
  StderrCapture &operator=(const StderrCapture &) = delete;
};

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

std::string printExpr(clang::ASTContext &Ctx, clang::Expr *E) {
  std::string Str;
  llvm::raw_string_ostream OS(Str);
  clang::PrintingPolicy Policy(Ctx.getLangOpts());
  E->printPretty(OS, nullptr, Policy);
  OS.flush();
  return Str;
}

bool isByteOffsetFallback(clang::ASTContext &Ctx, clang::Expr *E) {
  if (E == nullptr) {
    return false;
  }
  clang::QualType Ty = E->getType();
  if (!Ty->isPointerType() || !Ty->getPointeeType()->isCharType()) {
    return false;
  }
  auto *Bin = llvm::dyn_cast<clang::BinaryOperator>(E);
  if (Bin == nullptr || Bin->getOpcode() != clang::BO_Add) {
    return false;
  }
  clang::Expr *LHS = Bin->getLHS();
  while (auto *Paren = llvm::dyn_cast<clang::ParenExpr>(LHS)) {
    LHS = Paren->getSubExpr();
  }
  auto *Cast = llvm::dyn_cast<clang::CStyleCastExpr>(LHS);
  if (Cast == nullptr || !Cast->getType()->isPointerType() ||
      !Cast->getType()->getPointeeType()->isCharType()) {
    return false;
  }
  std::string Text = printExpr(Ctx, E);
  return contains(Text, "(char *)") && contains(Text, "+");
}

void addField(RecordDecl *Decl, int64_t Start, int64_t Size, HType *Ty,
              const char *Name) {
  FieldDecl F;
  F.R.Start = Start;
  F.R.Size = Size;
  F.Type = Ty;
  F.Name = Name;
  Decl->addField(F);
}

void addMember(UnionDecl *Decl, int64_t Start, int64_t Size, HType *Ty,
               const char *Name) {
  FieldDecl M;
  M.R.Start = Start;
  M.R.Size = Size;
  M.Type = Ty;
  M.Name = Name;
  Decl->addMember(M);
}

constexpr const char *MsgNonConst =
    "struct/union pointer arithmetic with non-constant index; falling back to "
    "byte-wise pointer arithmetic";
constexpr const char *MsgFieldMissing =
    "failed to get field at offset; falling back to byte-wise pointer "
    "arithmetic";
constexpr const char *MsgUnion = "TODO how to handle ptradd for union?";
constexpr const char *MsgArray =
    "failed to create array subscript, cannot divide by element size; falling "
    "back to byte-wise pointer arithmetic";
constexpr const char *MsgUnsupported =
    "unsupported type for pointer arithmetic; falling back to byte-wise "
    "pointer arithmetic";
constexpr const char *MsgMultiReturn =
    "lowering multi-return function type by keeping the first return";
constexpr const char *MsgIndirect =
    "indirect call operand is not a function pointer; using inferred call "
    "type";

struct FallbackFixture {
  std::error_code EC;
  llvm::raw_fd_ostream OS{"/dev/null", EC};
  std::shared_ptr<clang::ASTUnit> AST{
      llvm2c::buildAST("diagnostics-noise-test.c",
                       "x86_64-unknown-linux-gnu")
          .release()};
  std::shared_ptr<llvm2c::ASTManager> AM{
      std::make_shared<llvm2c::ASTManager>(OS, AST)};
  std::shared_ptr<llvm2c::HTypeResult> Result{
      std::make_shared<llvm2c::HTypeResult>()};
  std::shared_ptr<HTypeContext> HTCtx{std::make_shared<HTypeContext>()};
  llvm::LLVMContext LLVMCtx;
  llvm::Module Module{"diagnostics-noise-test", LLVMCtx};
  llvm::Argument *DummyArg = nullptr;
  llvm2c::CodegenDiagnostics Diags;
  std::shared_ptr<llvm2c::ClangTypeResult> CTR;
  HType *I32 = nullptr;
  HType *U64 = nullptr;
  clang::VarDecl *PStruct = nullptr;
  clang::VarDecl *PUnion = nullptr;
  clang::VarDecl *PArray = nullptr;
  clang::VarDecl *PInt = nullptr;
  clang::VarDecl *IdxVar = nullptr;

  FallbackFixture() {
    Result->HTCtx = HTCtx;
    I32 = HTCtx->getIntegerType(false, 32, false);
    U64 = HTCtx->getIntegerType(false, 64, true);

    // struct 在 offset 4 故意留字段洞：字段范围 [0,4) 与 [8,12)。
    auto *SDecl = RecordDecl::Create(*HTCtx, "noise_struct");
    addField(SDecl, 0, 4, I32, "field_0");
    addField(SDecl, 8, 4, I32, "field_2");
    // union 只有非零偏移成员（Start=4），无 offset=0 可访问字段。
    auto *UDecl = UnionDecl::Create(*HTCtx, "noise_union");
    addMember(UDecl, 4, 4, I32, "member_hi");

    auto *I64 = llvm::Type::getInt64Ty(LLVMCtx);
    auto *FTy = llvm::FunctionType::get(I64, {I64}, /*isVarArg=*/false);
    auto *Dummy = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                         "dummy", Module);
    DummyArg = Dummy->getArg(0);

    CTR = std::make_shared<llvm2c::ClangTypeResult>(Result, AM);
    CTR->defineDecls();

    auto &Ctx = AM->getASTContext();
    auto DeclToType = [&](const char *Name) -> clang::QualType {
      const auto *TD = static_cast<const clang::TypeDecl *>(
          HTCtx->getDecl(Name)->getASTDecl());
      return Ctx.getTypeDeclType(TD);
    };
    clang::QualType STy = DeclToType("noise_struct");
    clang::QualType UTy = DeclToType("noise_union");
    clang::QualType Arr4Ty = Ctx.getConstantArrayType(
        Ctx.IntTy, llvm::APInt(32, 4), nullptr,
        clang::ArraySizeModifier::Normal, 0);
    PStruct = makeGlobalVar("p_noise_struct", Ctx.getPointerType(STy));
    PUnion = makeGlobalVar("p_noise_union", Ctx.getPointerType(UTy));
    PArray = makeGlobalVar("p_noise_array", Ctx.getPointerType(Arr4Ty));
    PInt = makeGlobalVar("p_int", Ctx.getPointerType(Ctx.IntTy));
    IdxVar = makeGlobalVar("idx_var", Ctx.IntTy);
  }

  clang::VarDecl *makeGlobalVar(const char *Name, clang::QualType Ty) {
    auto &Ctx = AM->getASTContext();
    auto *VD = clang::VarDecl::Create(
        Ctx, AM->getGlobalDefinitions(), clang::SourceLocation(),
        clang::SourceLocation(), &Ctx.Idents.get(Name), Ty, nullptr,
        clang::SC_None);
    AM->getGlobalDefinitions()->addDecl(VD);
    return VD;
  }

  clang::Expr *structBase() { return llvm2c::makeDeclRefExpr(PStruct); }
  clang::Expr *unionBase() { return llvm2c::makeDeclRefExpr(PUnion); }
  clang::Expr *arrayBase() { return llvm2c::makeDeclRefExpr(PArray); }
  clang::Expr *intBase() { return llvm2c::makeDeclRefExpr(PInt); }
  clang::Expr *nonConstIndex() { return llvm2c::makeDeclRefExpr(IdxVar); }
  clang::Expr *constIndex(int Value) {
    auto &Ctx = AM->getASTContext();
    return clang::IntegerLiteral::Create(
        Ctx, llvm::APInt(32, Value, false), Ctx.IntTy,
        clang::SourceLocation());
  }
};

// 依次触发 tryHandlePtrAdd 的 5 条 fallback 路径，全部应返回 nullptr。
void runFiveFallbackPaths(FallbackFixture &F, bool Quiet) {
  check("fallback: struct non-constant index returns nullptr",
        F.CTR->tryHandlePtrAdd(F.structBase(), F.nonConstIndex(), Quiet) ==
            nullptr);
  check("fallback: struct missing field offset returns nullptr",
        F.CTR->tryHandlePtrAdd(F.structBase(), F.constIndex(4), Quiet) ==
            nullptr);
  check("fallback: union non-zero offset returns nullptr",
        F.CTR->tryHandlePtrAdd(F.unionBase(), F.constIndex(4), Quiet) ==
            nullptr);
  check("fallback: pointer-to-array indivisible index returns nullptr",
        F.CTR->tryHandlePtrAdd(F.arrayBase(), F.constIndex(3), Quiet) ==
            nullptr);
  check("fallback: unsupported pointer arithmetic type returns nullptr",
        F.CTR->tryHandlePtrAdd(F.intBase(), F.constIndex(4), Quiet) ==
            nullptr);
}

const llvm2c::CodegenDiagnostics::Entry *
findEntry(const llvm2c::CodegenDiagnostics &D, llvm::StringRef Message) {
  for (const auto &E : D.entries()) {
    if (llvm::StringRef(E.Message) == Message) {
      return &E;
    }
  }
  return nullptr;
}

void checkNoStderrNoise(const char *Label, const std::string &Log) {
  check((std::string(Label) + ": stderr has no old Warning: prefix").c_str(),
        !contains(Log, "Warning:"), Log);
  check((std::string(Label) + ": stderr has no fallback warning text").c_str(),
        !contains(Log, "falling back to byte-wise"), Log);
  check((std::string(Label) + ": stderr has no AST dump").c_str(),
        !contains(Log, "PointerType") && !contains(Log, "RecordType") &&
            !contains(Log, "CStyleCastExpr") && !contains(Log, "RecordDecl") &&
            !contains(Log, "IntegerLiteral") && !contains(Log, "ArrayType"),
        Log);
}

void testFallbackDiagnosticsAggregationAndQuiet() {
  FallbackFixture F;
  F.CTR->setDiagnostics(&F.Diags);

  std::string Log;
  {
    StderrCapture Capture;
    // 非恒定索引路径调用两次，验证聚合 occurrences == 2。
    check("diag: struct non-constant index #1 returns nullptr",
          F.CTR->tryHandlePtrAdd(F.structBase(), F.nonConstIndex(), false) ==
              nullptr);
    check("diag: struct non-constant index #2 returns nullptr",
          F.CTR->tryHandlePtrAdd(F.structBase(), F.nonConstIndex(), false) ==
              nullptr);
    check("diag: struct missing field offset returns nullptr",
          F.CTR->tryHandlePtrAdd(F.structBase(), F.constIndex(4), false) ==
              nullptr);
    check("diag: union non-zero offset returns nullptr",
          F.CTR->tryHandlePtrAdd(F.unionBase(), F.constIndex(4), false) ==
              nullptr);
    check("diag: pointer-to-array indivisible index returns nullptr",
          F.CTR->tryHandlePtrAdd(F.arrayBase(), F.constIndex(3), false) ==
              nullptr);
    check("diag: unsupported pointer arithmetic type returns nullptr",
          F.CTR->tryHandlePtrAdd(F.intBase(), F.constIndex(4), false) ==
              nullptr);
    Log = Capture.finish();
  }
  checkNoStderrNoise("fallback diag", Log);

  check("diag: exactly 5 distinct fallback note entries",
        F.Diags.entries().size() == 5,
        std::to_string(F.Diags.entries().size()));
  check("diag: note severity total occurrences == 6",
        F.Diags.count(llvm2c::CodegenDiagnostics::Severity::Note) == 6,
        std::to_string(
            F.Diags.count(llvm2c::CodegenDiagnostics::Severity::Note)));

  const auto *NonConst = findEntry(F.Diags, MsgNonConst);
  check("diag: non-constant index note exists", NonConst != nullptr);
  if (NonConst != nullptr) {
    check("diag: non-constant index note is Note",
          NonConst->Level == llvm2c::CodegenDiagnostics::Severity::Note);
    check("diag: non-constant index note is module-level",
          NonConst->Function.empty(), NonConst->Function);
    check("diag: non-constant index occurrences aggregated to 2",
          NonConst->Occurrences == 2,
          std::to_string(NonConst->Occurrences));
    check("diag: non-constant index example mentions struct pointer",
          contains(NonConst->Example, "noise_struct"), NonConst->Example);
  }

  const auto *FieldMissing = findEntry(F.Diags, MsgFieldMissing);
  check("diag: missing field offset note exists", FieldMissing != nullptr);
  if (FieldMissing != nullptr) {
    check("diag: missing field note is Note",
          FieldMissing->Level == llvm2c::CodegenDiagnostics::Severity::Note);
    check("diag: missing field note is module-level",
          FieldMissing->Function.empty(), FieldMissing->Function);
    check("diag: missing field occurrences == 1",
          FieldMissing->Occurrences == 1,
          std::to_string(FieldMissing->Occurrences));
    check("diag: missing field example contains offset and type",
          contains(FieldMissing->Example, "offset 4") &&
              contains(FieldMissing->Example, "noise_struct"),
          FieldMissing->Example);
  }

  const auto *UnionNote = findEntry(F.Diags, MsgUnion);
  check("diag: union ptradd note exists", UnionNote != nullptr);
  if (UnionNote != nullptr) {
    check("diag: union note is Note",
          UnionNote->Level == llvm2c::CodegenDiagnostics::Severity::Note);
    check("diag: union note is module-level", UnionNote->Function.empty(),
          UnionNote->Function);
    check("diag: union note occurrences == 1", UnionNote->Occurrences == 1,
          std::to_string(UnionNote->Occurrences));
    check("diag: union note example mentions union pointer",
          contains(UnionNote->Example, "noise_union"), UnionNote->Example);
  }

  const auto *ArrayNote = findEntry(F.Diags, MsgArray);
  check("diag: array subscript note exists", ArrayNote != nullptr);
  if (ArrayNote != nullptr) {
    check("diag: array subscript note is Note",
          ArrayNote->Level == llvm2c::CodegenDiagnostics::Severity::Note);
    check("diag: array subscript note is module-level",
          ArrayNote->Function.empty(), ArrayNote->Function);
    check("diag: array subscript occurrences == 1",
          ArrayNote->Occurrences == 1,
          std::to_string(ArrayNote->Occurrences));
    check("diag: array subscript example contains element size and type",
          contains(ArrayNote->Example, "element size 4") &&
              contains(ArrayNote->Example, "int"),
          ArrayNote->Example);
  }

  const auto *UnsupportedNote = findEntry(F.Diags, MsgUnsupported);
  check("diag: unsupported pointer arithmetic note exists",
        UnsupportedNote != nullptr);
  if (UnsupportedNote != nullptr) {
    check("diag: unsupported note is Note",
          UnsupportedNote->Level ==
              llvm2c::CodegenDiagnostics::Severity::Note);
    check("diag: unsupported note is module-level",
          UnsupportedNote->Function.empty(), UnsupportedNote->Function);
    check("diag: unsupported occurrences == 1",
          UnsupportedNote->Occurrences == 1,
          std::to_string(UnsupportedNote->Occurrences));
    check("diag: unsupported example mentions int pointer",
          contains(UnsupportedNote->Example, "int"), UnsupportedNote->Example);
  }

  // Quiet=true 不得新增或累加任何 note。
  std::string QuietLog;
  {
    StderrCapture Capture;
    runFiveFallbackPaths(F, /*Quiet=*/true);
    QuietLog = Capture.finish();
  }
  checkNoStderrNoise("fallback quiet", QuietLog);
  check("quiet: entry count unchanged", F.Diags.entries().size() == 5,
        std::to_string(F.Diags.entries().size()));
  check("quiet: note occurrence total unchanged",
        F.Diags.count(llvm2c::CodegenDiagnostics::Severity::Note) == 6,
        std::to_string(
            F.Diags.count(llvm2c::CodegenDiagnostics::Severity::Note)));
  const auto *NonConstAfterQuiet = findEntry(F.Diags, MsgNonConst);
  check("quiet: non-constant index occurrences still 2",
        NonConstAfterQuiet != nullptr &&
            NonConstAfterQuiet->Occurrences == 2);
}

void testNullDiagSilentAndByteOffsetFallback() {
  FallbackFixture F;
  F.CTR->setDiagnostics(nullptr);

  std::string Log;
  {
    StderrCapture Capture;
    runFiveFallbackPaths(F, /*Quiet=*/false);

    clang::Expr *H1 = F.CTR->handlePtrAdd(F.structBase(), F.nonConstIndex());
    clang::Expr *H2 = F.CTR->handlePtrAdd(F.structBase(), F.constIndex(4));
    clang::Expr *H3 = F.CTR->handlePtrAdd(F.unionBase(), F.constIndex(4));
    clang::Expr *H4 = F.CTR->handlePtrAdd(F.arrayBase(), F.constIndex(3));
    clang::Expr *H5 = F.CTR->handlePtrAdd(F.intBase(), F.constIndex(4));

    auto &Ctx = F.AM->getASTContext();
    check("null diag: non-constant struct fallback is (char *) + index",
          isByteOffsetFallback(Ctx, H1),
          H1 != nullptr ? printExpr(Ctx, H1) : "nullptr");
    check("null diag: missing field fallback is (char *) + 4",
          isByteOffsetFallback(Ctx, H2) &&
              contains(printExpr(Ctx, H2), "+ 4"),
          H2 != nullptr ? printExpr(Ctx, H2) : "nullptr");
    check("null diag: union fallback is (char *) + 4",
          isByteOffsetFallback(Ctx, H3) &&
              contains(printExpr(Ctx, H3), "+ 4"),
          H3 != nullptr ? printExpr(Ctx, H3) : "nullptr");
    check("null diag: pointer-to-array fallback is (char *) + 3",
          isByteOffsetFallback(Ctx, H4) &&
              contains(printExpr(Ctx, H4), "+ 3"),
          H4 != nullptr ? printExpr(Ctx, H4) : "nullptr");
    check("null diag: unsupported type fallback is (char *) + 4",
          isByteOffsetFallback(Ctx, H5) &&
              contains(printExpr(Ctx, H5), "+ 4"),
          H5 != nullptr ? printExpr(Ctx, H5) : "nullptr");

    Log = Capture.finish();
  }
  check("null diag: stderr is empty", Log.empty(), Log);
}

void testMultiReturnFunctionDiagnostic() {
  FallbackFixture F;
  std::vector<HType *> Returns{F.U64, F.I32};
  std::vector<HType *> Params{F.U64};
  HType *MultiFnTy = F.HTCtx->getFunctionType(false, Returns, Params);
  F.Result->ValueTypesLower[F.DummyArg] = MultiFnTy;
  F.Result->ValueTypesUpper[F.DummyArg] = MultiFnTy;
  F.CTR->setDiagnostics(&F.Diags);

  clang::QualType Lowered;
  std::string Log;
  {
    StderrCapture Capture;
    Lowered = F.CTR->getType(F.DummyArg);
    Log = Capture.finish();
  }
  check("multi-return: stderr has no Warning", !contains(Log, "Warning:"), Log);
  check("multi-return: stderr has no old warning text",
        !contains(Log, "lowering multi-return"), Log);
  check("multi-return: lowered to a function type",
        !Lowered.isNull() && Lowered->isFunctionType());
  auto *FPT = Lowered.isNull()
                  ? nullptr
                  : Lowered->getAs<clang::FunctionProtoType>();
  check("multi-return: lowered to FunctionProtoType", FPT != nullptr);
  if (FPT != nullptr) {
    check("multi-return: keeps first return type",
          !FPT->getReturnType().isNull() &&
              !FPT->getReturnType()->isVoidType() &&
              FPT->getReturnType()->isUnsignedIntegerType());
  }

  const auto *Entry = findEntry(F.Diags, MsgMultiReturn);
  check("multi-return: note recorded", Entry != nullptr);
  if (Entry != nullptr) {
    check("multi-return: note level is Note",
          Entry->Level == llvm2c::CodegenDiagnostics::Severity::Note);
    check("multi-return: note is module-level", Entry->Function.empty(),
          Entry->Function);
    check("multi-return: note occurrences == 1", Entry->Occurrences == 1,
          std::to_string(Entry->Occurrences));
    check("multi-return: note example is HType string",
          Entry->Example == MultiFnTy->getAsString(), Entry->Example);
  }
}

void testDecompileIndirectCallDiagnostics() {
  llvm::LLVMContext Ctx;
  llvm::Module M("diagnostics-noise-indirect-call", Ctx);
  M.setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
  M.setDataLayout("e-p:64:64");

  auto *I64 = llvm::Type::getInt64Ty(Ctx);
  auto *PtrTy = llvm::PointerType::getUnqual(Ctx);
  auto *CallerTy = llvm::FunctionType::get(
      I64, {PtrTy, I64}, /*isVarArg=*/false);
  auto makeCaller = [&](const char *Name) -> llvm::Function * {
    auto *F = llvm::Function::Create(
        CallerTy, llvm::GlobalValue::ExternalLinkage, Name, M);
    auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
    llvm::IRBuilder<> Builder(Entry);
    auto *Res = Builder.CreateCall(
        llvm::FunctionType::get(I64, {I64}, /*isVarArg=*/false),
        F->getArg(0), {F->getArg(1)}, "res");
    Builder.CreateRet(Res);
    return F;
  };
  llvm::Function *Good = makeCaller("call_good_fnptr");
  llvm::Function *Bad = makeCaller("call_bad_fnptr");

  auto Result = std::make_unique<llvm2c::HTypeResult>();
  Result->HTCtx = std::make_shared<HTypeContext>();
  auto *HTCtx = Result->HTCtx.get();
  auto *U64 = HTCtx->getIntegerType(false, 64, true);
  auto *FnTy = HTCtx->getFunctionType(false, {U64}, {U64});
  auto *FnPtrTy = HTCtx->getPointerType(false, 64, FnTy);
  auto *VoidPtrTy = HTCtx->getPointerType(false, 64, nullptr);
  auto SetBoth = [&](llvm::Value *V, HType *Ty) {
    Result->ValueTypesLower[V] = Ty;
    Result->ValueTypesUpper[V] = Ty;
  };
  SetBoth(Good->getArg(0), FnPtrTy);
  SetBoth(Good->getArg(1), U64);
  SetBoth(Bad->getArg(0), VoidPtrTy);
  SetBoth(Bad->getArg(1), U64);

  check("indirect call: input module verifies",
        !llvm::verifyModule(M, &llvm::errs()));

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

  ScopedTempFile Temp(tempPath(".c"));
  std::error_code EC;
  llvm::raw_fd_ostream Out(Temp.Path, EC);
  check("indirect call: output file opens", !EC);

  llvm2c::CodegenDiagnostics Diags;
  std::string Log;
  {
    StderrCapture Capture;
    llvm2c::Options Opts;
    Opts.structurer = "structured-phoenix";
    Opts.filterUnusedDefinitions = true;
    llvm2c::CodegenRequest Req{M, MAM, std::move(Result), std::move(Opts)};
    Diags = llvm2c::decompileModule(std::move(Req), Out);
    Out.flush();
    Out.close();
    Log = Capture.finish();
  }

  std::ifstream In(Temp.Path);
  std::string C((std::istreambuf_iterator<char>(In)),
                std::istreambuf_iterator<char>());
  check("indirect call: decompiled C is non-empty", !C.empty(), C);
  check("indirect call: both caller functions emitted",
        contains(C, "call_good_fnptr") && contains(C, "call_bad_fnptr"), C);

  check("indirect call: old 883 warning absent from stderr",
        !contains(Log, "Func ptr call does no arg casting"), Log);
  check("indirect call: old 823 warning absent from stderr",
        !contains(Log, "Warning: indirect call operand is not a function"),
        Log);

  const auto *IndirectEntry = findEntry(Diags, MsgIndirect);
  check("indirect call: non-function-pointer note recorded",
        IndirectEntry != nullptr);
  if (IndirectEntry != nullptr) {
    check("indirect call: note level is Note",
          IndirectEntry->Level ==
              llvm2c::CodegenDiagnostics::Severity::Note);
    check("indirect call: note function is call_bad_fnptr",
          IndirectEntry->Function == "call_bad_fnptr",
          IndirectEntry->Function);
    check("indirect call: note occurrences == 1",
          IndirectEntry->Occurrences == 1,
          std::to_string(IndirectEntry->Occurrences));
    check("indirect call: note example contains call instruction",
          contains(IndirectEntry->Example, "call"),
          IndirectEntry->Example);
  }

  int IndirectEntries = 0;
  for (const auto &E : Diags.entries()) {
    if (llvm::StringRef(E.Message) == MsgIndirect) {
      ++IndirectEntries;
      check("indirect call: note belongs to non-function callee caller",
            E.Function == "call_bad_fnptr", E.Function);
    }
    check("indirect call: no 883 arg-casting note",
          !contains(E.Message, "Func ptr call does no arg casting") &&
              !contains(E.Message, "arg casting"),
          E.Message);
  }
  check("indirect call: exactly one indirect-call note entry",
        IndirectEntries == 1, std::to_string(IndirectEntries));
}

} // namespace

int main() {
  try {
    testFallbackDiagnosticsAggregationAndQuiet();
    testNullDiagSilentAndByteOffsetFallback();
    testMultiReturnFunctionDiagnostic();
    testDecompileIndirectCallDiagnostics();
  } catch (const std::exception &E) {
    llvm::errs() << "diagnostics-noise-test: FAILED: " << E.what() << "\n";
    return 1;
  }
  llvm::errs() << "diagnostics-noise-test: " << Passed << " checks passed\n";
  return 0;
}
