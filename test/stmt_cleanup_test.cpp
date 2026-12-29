// 回归测试：native_frame.keep 伪保活调用与死 alloca 的语句级清理。
//
// 1. notdec.register.native_frame.keep 调用不得生成 C 调用，也不得生成
//    extern 前置声明；
// 2. entry 非数组 alloca 若只被该类保活/元数据调用（含经由
//    bitcast/addrspacecast 中转）使用，不生成局部变量声明；
// 3. 有真实 load/store 使用的 alloca 仍保留声明。
// 4. 渲染后 AST 清理：goto-return 内联、死 label 清理、前向跳过 goto 反转，
//    以及 pwd / mv 同源的 structured_block_* 标签不遗漏、不重定义回归。

#include "notdec-llvm2c/Interface.h"
#include "notdec-llvm2c/ASTPrinter/StmtPrinter.h"
#include "notdec-llvm2c/StructuralAnalysis.h"
#include "notdec-llvm2c/Utils.h"

#include <cassert>
#include <cctype>
#include <cstdio>
#include <cstdlib>
#include <fstream>
#include <iterator>
#include <map>
#include <memory>
#include <sstream>
#include <string>
#include <vector>

#include <clang/AST/ASTContext.h>
#include <clang/AST/Decl.h>
#include <clang/AST/Expr.h>
#include <clang/AST/Stmt.h>
#include <clang/AST/Type.h>
#include <clang/Basic/SourceLocation.h>
#include <clang/Frontend/ASTUnit.h>
#include <clang/Frontend/PCHContainerOperations.h>
#include <clang/Tooling/Tooling.h>
#include <llvm/ADT/APInt.h>
#include <llvm/AsmParser/Parser.h>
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
#include <llvm/Support/SourceMgr.h>
#include <llvm/Support/raw_ostream.h>
#include <llvm/TargetParser/Triple.h>

#include <unistd.h>

namespace notdec::llvm2c {
void cleanupRenderedStatements(clang::ASTContext &Ctx,
                               std::vector<clang::Stmt *> &Stmts);
void normalizeTrailingLabels(clang::ASTContext &Ctx, clang::Stmt *&Root);
}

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

bool clangSyntaxOkWithFlags(const std::string &Path, const char *Label,
                            const std::string &Flags) {
  std::string Cmd = std::string(ClangPath) + " -fsyntax-only -x c " + Flags +
                    " " + Path;
  int Rc = std::system(Cmd.c_str());
  if (Rc != 0) {
    llvm::errs() << "FAIL: " << Label
                 << ": clang -fsyntax-only failed (flags=" << Flags
                 << ", rc=" << Rc << ")\n";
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
                      const std::string &Path,
                      const char *Structurer = "structured-phoenix",
                      bool PreserveIRNames = false,
                      const std::map<std::string,
                                     std::map<std::string, std::string>>
                          *LocalOverrides = nullptr,
                      std::vector<llvm2c::LocalNameOverrideEvent> *OutEvents =
                          nullptr) {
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
  Opts.structurer = Structurer;
  Opts.filterUnusedDefinitions = FilterUnused;
  Opts.preserve_ir_names = PreserveIRNames;
  std::shared_ptr<std::vector<llvm2c::LocalNameOverrideEvent>> Events;
  if (LocalOverrides != nullptr) {
    Opts.local_name_overrides = *LocalOverrides;
    if (OutEvents != nullptr) {
      Events =
          std::make_shared<std::vector<llvm2c::LocalNameOverrideEvent>>();
      Opts.local_name_override_events = Events;
    }
  }
  llvm2c::decompileModule(M, MAM, Out, std::move(Opts), nullptr);
  Out.flush();
  Out.close();
  if (Events != nullptr && OutEvents != nullptr) {
    *OutEvents = *Events;
  }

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

struct AstCleanupFixture {
  std::unique_ptr<clang::ASTUnit> AST{
      clang::tooling::buildASTFromCodeWithArgs(
          "int a; int b; int c;\n"
          "float fa; float fb; double da; double db;\n"
          "void f(void);\n",
          {"-target", "x86_64-unknown-linux-gnu"}, "stmt-cleanup-ast.c")};

  clang::ASTContext &Ctx() { return AST->getASTContext(); }
  clang::IdentifierInfo *II(const char *Name) {
    return &Ctx().Idents.get(Name);
  }
  clang::FunctionDecl *Func() {
    for (clang::Decl *Decl : Ctx().getTranslationUnitDecl()->decls()) {
      if (auto *FD = llvm::dyn_cast<clang::FunctionDecl>(Decl);
          FD != nullptr && FD->getName() == "f") {
        return FD;
      }
    }
    return nullptr;
  }
  clang::VarDecl *Var(const char *Name) {
    for (clang::Decl *Decl : Ctx().getTranslationUnitDecl()->decls()) {
      if (auto *VD = llvm::dyn_cast<clang::VarDecl>(Decl);
          VD != nullptr && VD->getName() == Name) {
        return VD;
      }
    }
    return nullptr;
  }
};

clang::Expr *makeVarRef(AstCleanupFixture &F, const char *Name) {
  clang::VarDecl *VD = F.Var(Name);
  assert(VD != nullptr);
  return clang::DeclRefExpr::Create(
      F.Ctx(), clang::NestedNameSpecifierLoc(), clang::SourceLocation(), VD,
      false, clang::SourceLocation(), VD->getType().getNonReferenceType(),
      clang::VK_LValue);
}

clang::Stmt *makeAssignStmt(AstCleanupFixture &F, const char *Lhs,
                            const char *Rhs) {
  return clang::BinaryOperator::Create(
      F.Ctx(), makeVarRef(F, Lhs), makeVarRef(F, Rhs), clang::BO_Assign,
      F.Ctx().IntTy, clang::VK_LValue, clang::OK_Ordinary,
      clang::SourceLocation(), clang::FPOptionsOverride());
}

clang::Expr *makeGEExpr(AstCleanupFixture &F, const char *Lhs,
                        const char *Rhs) {
  return clang::BinaryOperator::Create(
      F.Ctx(), makeVarRef(F, Lhs), makeVarRef(F, Rhs), clang::BO_GE,
      F.Ctx().IntTy, clang::VK_PRValue, clang::OK_Ordinary,
      clang::SourceLocation(), clang::FPOptionsOverride());
}

clang::Expr *makeIntLiteral(AstCleanupFixture &F, int Value) {
  return clang::IntegerLiteral::Create(
      F.Ctx(), llvm::APInt(32, static_cast<uint64_t>(Value)), F.Ctx().IntTy,
      clang::SourceLocation());
}

clang::Stmt *makeCompound(AstCleanupFixture &F,
                          std::vector<clang::Stmt *> Body) {
  return clang::CompoundStmt::Create(
      F.Ctx(), Body, clang::FPOptionsOverride(), clang::SourceLocation(),
      clang::SourceLocation());
}

clang::Stmt *makeIf(AstCleanupFixture &F, clang::Expr *Cond,
                    clang::Stmt *Then) {
  return clang::IfStmt::Create(
      F.Ctx(), clang::SourceLocation(), clang::IfStatementKind::Ordinary,
      nullptr, nullptr, Cond, clang::SourceLocation(),
      clang::SourceLocation(), Then, clang::SourceLocation(), nullptr);
}

clang::LabelDecl *makeLabel(AstCleanupFixture &F, const char *Name) {
  clang::FunctionDecl *FD = F.Func();
  assert(FD != nullptr);
  return clang::LabelDecl::Create(F.Ctx(), FD, clang::SourceLocation(),
                                  F.II(Name));
}

clang::Stmt *makeLabelStmt(AstCleanupFixture &F, clang::LabelDecl *Label) {
  return new (F.Ctx())
      clang::LabelStmt(clang::SourceLocation(), Label,
                       new (F.Ctx()) clang::NullStmt(clang::SourceLocation()));
}

clang::Stmt *makeGoto(AstCleanupFixture &F, clang::LabelDecl *Label) {
  return new (F.Ctx())
      clang::GotoStmt(Label, clang::SourceLocation(), clang::SourceLocation());
}

clang::Stmt *makeReturn(AstCleanupFixture &F, clang::Expr *Value = nullptr) {
  return clang::ReturnStmt::Create(F.Ctx(), clang::SourceLocation(), Value,
                                   nullptr);
}

clang::Expr *makeComparison(AstCleanupFixture &F, clang::BinaryOperatorKind Op,
                            const char *Lhs, int Rhs) {
  return clang::BinaryOperator::Create(
      F.Ctx(), makeVarRef(F, Lhs), makeIntLiteral(F, Rhs), Op, F.Ctx().IntTy,
      clang::VK_PRValue, clang::OK_Ordinary, clang::SourceLocation(),
      clang::FPOptionsOverride());
}

clang::Expr *makeVarComparison(AstCleanupFixture &F,
                               clang::BinaryOperatorKind Op,
                               const char *Lhs, const char *Rhs) {
  return clang::BinaryOperator::Create(
      F.Ctx(), makeVarRef(F, Lhs), makeVarRef(F, Rhs), Op, F.Ctx().IntTy,
      clang::VK_PRValue, clang::OK_Ordinary, clang::SourceLocation(),
      clang::FPOptionsOverride());
}

clang::Expr *makeLogicalAnd(AstCleanupFixture &F, clang::Expr *Lhs,
                            clang::Expr *Rhs) {
  return clang::BinaryOperator::Create(
      F.Ctx(), Lhs, Rhs, clang::BO_LAnd, F.Ctx().IntTy, clang::VK_PRValue,
      clang::OK_Ordinary, clang::SourceLocation(),
      clang::FPOptionsOverride());
}

clang::Expr *makeParenExpr(AstCleanupFixture &F, clang::Expr *Sub) {
  return new (F.Ctx()) clang::ParenExpr(clang::SourceLocation(),
                                        clang::SourceLocation(), Sub);
}

clang::Expr *makeNotExpr(AstCleanupFixture &F, clang::Expr *Sub) {
  return clang::UnaryOperator::Create(
      F.Ctx(), Sub, clang::UO_LNot, F.Ctx().IntTy, clang::VK_PRValue,
      clang::OK_Ordinary, clang::SourceLocation(), false,
      clang::FPOptionsOverride());
}

clang::Stmt *makeLabelReturnStmt(AstCleanupFixture &F,
                                 clang::LabelDecl *Label,
                                 clang::Expr *Value = nullptr) {
  return new (F.Ctx())
      clang::LabelStmt(clang::SourceLocation(), Label,
                       makeReturn(F, Value));
}

std::string printStmtList(AstCleanupFixture &F,
                          const std::vector<clang::Stmt *> &Stmts) {
  std::string Out;
  llvm::raw_string_ostream OS(Out);
  clang::PrintingPolicy Policy = F.Ctx().getPrintingPolicy();
  llvm2c::StmtPrinter Printer(OS, nullptr, Policy, 0, "\n", &F.Ctx());
  for (clang::Stmt *Stmt : Stmts) {
    Printer.PrintStmt(Stmt);
  }
  OS.flush();
  return Out;
}

bool astStmtListSyntaxOkWithParams(AstCleanupFixture &F,
                                   const std::vector<clang::Stmt *> &Stmts,
                                   const char *RetType, const char *Params,
                                   const char *Label) {
  std::string Code = std::string(RetType) + " f(" + Params + ") {\n" +
                     printStmtList(F, Stmts) + "}\n";
  std::string Path = tempPath(".c");
  {
    std::ofstream Out(Path);
    Out << Code;
  }
  bool Ok = clangSyntaxOk(Path, Label);
  if (!Ok) {
    llvm::errs() << "generated AST cleanup output:\n" << Code << "\n";
  }
  std::remove(Path.c_str());
  return Ok;
}

bool astStmtListSyntaxOk(AstCleanupFixture &F,
                         const std::vector<clang::Stmt *> &Stmts,
                         const char *RetType, const char *Label) {
  return astStmtListSyntaxOkWithParams(F, Stmts, RetType,
                                       "int c, int a, int b", Label);
}

bool astStmtListSyntaxOkWithFlags(AstCleanupFixture &F,
                                  const std::vector<clang::Stmt *> &Stmts,
                                  const char *RetType, const char *Params,
                                  const std::string &Flags,
                                  const char *Label) {
  std::string Code = std::string(RetType) + " f(" + Params + ") {\n" +
                     printStmtList(F, Stmts) + "}\n";
  std::string Path = tempPath(".c");
  {
    std::ofstream Out(Path);
    Out << Code;
  }
  bool Ok = clangSyntaxOkWithFlags(Path, Label, Flags);
  if (!Ok) {
    llvm::errs() << "generated AST cleanup output:\n" << Code << "\n";
  }
  std::remove(Path.c_str());
  return Ok;
}

bool checkStructuredLabelsUniqueAndDefined(const std::string &C) {
  std::map<std::string, int> Defs;
  std::map<std::string, int> Gotos;
  const std::string Prefix = "structured_block_";
  std::istringstream In(C);
  std::string Line;
  while (std::getline(In, Line)) {
    std::size_t Pos = 0;
    while ((Pos = Line.find(Prefix, Pos)) != std::string::npos) {
      std::size_t Begin = Pos + Prefix.size();
      std::size_t End = Begin;
      while (End < Line.size() &&
             std::isdigit(static_cast<unsigned char>(Line[End]))) {
        ++End;
      }
      if (End == Begin) {
        Pos = Begin;
        continue;
      }
      std::string Name = Line.substr(Pos, End - Pos);
      bool IsGoto = Pos >= 5 && Line.compare(Pos - 5, 5, "goto ") == 0;
      if (IsGoto) {
        ++Gotos[Name];
      } else if (End < Line.size() && Line[End] == ':') {
        ++Defs[Name];
      }
      Pos = End;
    }
  }
  for (const auto &[Name, Count] : Gotos) {
    if (Defs[Name] != 1) {
      return false;
    }
  }
  for (const auto &[Name, Count] : Defs) {
    if (Count != 1) {
      return false;
    }
  }
  return true;
}

std::unique_ptr<llvm::Module> parseIrString(llvm::StringRef Ir,
                                            llvm::LLVMContext &Ctx) {
  llvm::SMDiagnostic Err;
  std::unique_ptr<llvm::Module> M = llvm::parseAssemblyString(Ir, Err, Ctx);
  if (M == nullptr) {
    Err.print("stmt-cleanup-test", llvm::errs());
  }
  return M;
}

void testReturnGotoInlineCleanup() {
  AstCleanupFixture F;
  auto *Lret = makeLabel(F, "L_ret");
  std::vector<clang::Stmt *> Stmts = {
      makeIf(F, makeVarRef(F, "c"),
             makeCompound(F, {makeGoto(F, Lret)})),
      makeAssignStmt(F, "a", "b"),
      makeLabelStmt(F, Lret),
      makeReturn(F),
  };
  llvm2c::cleanupRenderedStatements(F.Ctx(), Stmts);
  std::string Out = printStmtList(F, Stmts);
  check("goto-return: goto removed", Out.find("goto") == std::string::npos);
  check("goto-return: L_ret label removed",
        Out.find("L_ret") == std::string::npos);
  check("goto-return: if (c) retained", Out.find("if (c)") != std::string::npos);
  check("goto-return: return inlined", Out.find("return;") != std::string::npos);
  check("goto-return: clang syntax ok",
        astStmtListSyntaxOk(F, Stmts, "void", "goto-return AST"));

  AstCleanupFixture G;
  auto *LretLit = makeLabel(G, "L_ret_lit");
  std::vector<clang::Stmt *> LiteralStmts = {
      makeIf(G, makeVarRef(G, "c"),
             makeCompound(G, {makeGoto(G, LretLit)})),
      makeAssignStmt(G, "a", "b"),
      makeLabelStmt(G, LretLit),
      makeReturn(G, makeIntLiteral(G, 0)),
  };
  llvm2c::cleanupRenderedStatements(G.Ctx(), LiteralStmts);
  std::string LiteralOut = printStmtList(G, LiteralStmts);
  check("literal-return: goto removed",
        LiteralOut.find("goto") == std::string::npos);
  check("literal-return: label removed",
        LiteralOut.find("L_ret_lit") == std::string::npos);
  check("literal-return: return 0 inlined",
        LiteralOut.find("return 0;") != std::string::npos);
  check("literal-return: clang syntax ok",
        astStmtListSyntaxOk(G, LiteralStmts, "int", "literal-return AST"));
}

void testForwardSkipGotoInversion() {
  AstCleanupFixture F;
  auto *L = makeLabel(F, "L");
  std::vector<clang::Stmt *> Stmts = {
      makeIf(F, makeGEExpr(F, "a", "b"),
             makeCompound(F, {makeGoto(F, L)})),
      makeAssignStmt(F, "a", "b"),
      makeLabelStmt(F, L),
  };
  llvm2c::cleanupRenderedStatements(F.Ctx(), Stmts);
  std::string Out = printStmtList(F, Stmts);
  check("forward-skip: goto removed", Out.find("goto") == std::string::npos);
  check("forward-skip: L label removed", Out.find("L:") == std::string::npos);
  check("forward-skip: condition inverted to a < b",
        Out.find("if (a < b)") != std::string::npos);
  check("forward-skip: skipped statement preserved",
        Out.find("a = b;") != std::string::npos);
  check("forward-skip: clang syntax ok",
        astStmtListSyntaxOk(F, Stmts, "void", "forward-skip AST"));
}

void testDoubleNegationInversionCleanup() {
  AstCleanupFixture F;
  clang::Expr *Conjunction =
      makeLogicalAnd(F, makeComparison(F, clang::BO_NE, "a", 100),
                     makeComparison(F, clang::BO_EQ, "b", 0));
  clang::Expr *Cond =
      makeParenExpr(F, makeNotExpr(F, makeParenExpr(F, Conjunction)));
  auto *L = makeLabel(F, "L_double_not");
  std::vector<clang::Stmt *> Stmts = {
      makeIf(F, Cond, makeCompound(F, {makeGoto(F, L)})),
      makeAssignStmt(F, "a", "b"),
      makeLabelStmt(F, L),
  };
  llvm2c::cleanupRenderedStatements(F.Ctx(), Stmts);
  std::string Out = printStmtList(F, Stmts);
  check("double-not: condition folds to a != 100 && b == 0",
        Out.find("if (a != 100 && b == 0)") != std::string::npos);
  check("double-not: double negation removed",
        Out.find("!!") == std::string::npos);
  check("double-not: clang syntax ok",
        astStmtListSyntaxOk(F, Stmts, "void", "double-not AST"));
}

void testRedundantReturnCleanup() {
  {
    AstCleanupFixture F;
    std::vector<clang::Stmt *> Stmts = {
        makeReturn(F),
        makeReturn(F),
    };
    llvm2c::cleanupRenderedStatements(F.Ctx(), Stmts);
    std::string Out = printStmtList(F, Stmts);
    check("dup-return: consecutive unlabeled return removed",
          countOccurrences(Out, "return;") == 1);
    check("dup-return: plain list clang syntax ok",
          astStmtListSyntaxOk(F, Stmts, "void", "dup-return plain AST"));
  }

  {
    AstCleanupFixture F;
    auto *L = makeLabel(F, "L_keep");
    auto *Case = clang::CaseStmt::Create(
        F.Ctx(), makeIntLiteral(F, 0), nullptr, clang::SourceLocation(),
        clang::SourceLocation(), clang::SourceLocation());
    Case->setSubStmt(makeLabelReturnStmt(F, L));
    auto *Switch = clang::SwitchStmt::Create(
        F.Ctx(), nullptr, nullptr, makeVarRef(F, "c"),
        clang::SourceLocation(), clang::SourceLocation());
    Switch->setBody(makeCompound(F, {Case}));
    std::vector<clang::Stmt *> Stmts = {
        Switch,
        makeReturn(F),
        makeReturn(F),
        makeGoto(F, L),
    };
    llvm2c::cleanupRenderedStatements(F.Ctx(), Stmts);
    std::string Out = printStmtList(F, Stmts);
    check("dup-return: next unlabeled return after return removed",
          countOccurrences(Out, "return;") == 2);
    check("dup-return: labeled return kept",
          Out.find("L_keep:") != std::string::npos &&
              Out.find("goto L_keep;") != std::string::npos);
    check("dup-return: no adjacent duplicate returns",
          Out.find("return;\nreturn;") == std::string::npos);
    check("dup-return: labeled list clang syntax ok",
          astStmtListSyntaxOk(F, Stmts, "void", "dup-return labeled AST"));
  }
}

void testSwitchCaseReturnCleanup() {
  AstCleanupFixture F;
  auto *Case0 = clang::CaseStmt::Create(
      F.Ctx(), makeIntLiteral(F, 0), nullptr, clang::SourceLocation(),
      clang::SourceLocation(), clang::SourceLocation());
  Case0->setSubStmt(makeAssignStmt(F, "a", "b"));
  auto *Case1 = clang::CaseStmt::Create(
      F.Ctx(), makeIntLiteral(F, 1), nullptr, clang::SourceLocation(),
      clang::SourceLocation(), clang::SourceLocation());
  Case1->setSubStmt(makeAssignStmt(F, "b", "a"));
  auto *Switch = clang::SwitchStmt::Create(
      F.Ctx(), nullptr, nullptr, makeVarRef(F, "c"),
      clang::SourceLocation(), clang::SourceLocation());
  Switch->setBody(makeCompound(
      F, {Case0,
          new (F.Ctx()) clang::BreakStmt(clang::SourceLocation()),
          Case1, makeReturn(F, makeIntLiteral(F, 1)),
          makeReturn(F, makeIntLiteral(F, 2))}));
  std::vector<clang::Stmt *> Stmts = {Switch};
  llvm2c::cleanupRenderedStatements(F.Ctx(), Stmts);
  std::string Out = printStmtList(F, Stmts);
  check("switch-case: reachable return after next case preserved",
        Out.find("return 1;") != std::string::npos);
  check("switch-case: unreachable return after return removed",
        Out.find("return 2;") == std::string::npos);
  check("switch-case: clang syntax ok",
        astStmtListSyntaxOk(F, Stmts, "int", "switch-case AST"));
}

void testFloatingPointConditionInversion() {
  {
    AstCleanupFixture F;
    auto *L = makeLabel(F, "L_fp_float");
    std::vector<clang::Stmt *> Stmts = {
        makeIf(F, makeVarComparison(F, clang::BO_LT, "fa", "fb"),
               makeCompound(F, {makeGoto(F, L)})),
        makeAssignStmt(F, "a", "b"),
        makeLabelStmt(F, L),
    };
    llvm2c::cleanupRenderedStatements(F.Ctx(), Stmts);
    std::string Out = printStmtList(F, Stmts);
    check("float-invert: !(fa < fb) preserved",
          Out.find("!(fa < fb)") != std::string::npos);
    check("float-invert: fa >= fb not emitted",
          Out.find("fa >= fb") == std::string::npos);
    check("float-invert: clang syntax ok",
          astStmtListSyntaxOkWithParams(
              F, Stmts, "void",
              "int c, int a, int b, float fa, float fb, double da, double db",
              "float-invert AST"));
  }
  {
    AstCleanupFixture F;
    auto *L = makeLabel(F, "L_fp_double");
    std::vector<clang::Stmt *> Stmts = {
        makeIf(F, makeVarComparison(F, clang::BO_LT, "da", "db"),
               makeCompound(F, {makeGoto(F, L)})),
        makeAssignStmt(F, "a", "b"),
        makeLabelStmt(F, L),
    };
    llvm2c::cleanupRenderedStatements(F.Ctx(), Stmts);
    std::string Out = printStmtList(F, Stmts);
    check("double-invert: !(da < db) preserved",
          Out.find("!(da < db)") != std::string::npos);
    check("double-invert: da >= db not emitted",
          Out.find("da >= db") == std::string::npos);
    check("double-invert: clang syntax ok",
          astStmtListSyntaxOkWithParams(
              F, Stmts, "void",
              "int c, int a, int b, float fa, float fb, double da, double db",
              "double-invert AST"));
  }
  {
    AstCleanupFixture F;
    auto *L = makeLabel(F, "L_int_invert");
    std::vector<clang::Stmt *> Stmts = {
        makeIf(F, makeVarComparison(F, clang::BO_LT, "a", "b"),
               makeCompound(F, {makeGoto(F, L)})),
        makeAssignStmt(F, "a", "b"),
        makeLabelStmt(F, L),
    };
    llvm2c::cleanupRenderedStatements(F.Ctx(), Stmts);
    std::string Out = printStmtList(F, Stmts);
    check("int-invert: a < b becomes a >= b",
          Out.find("if (a >= b)") != std::string::npos);
    check("int-invert: clang syntax ok",
          astStmtListSyntaxOk(F, Stmts, "void", "int-invert AST"));
  }
}

void testDeadLabelCleanupCountsGotos() {
  AstCleanupFixture F;
  auto *L = makeLabel(F, "L");
  std::vector<clang::Stmt *> Stmts = {
      makeIf(F, makeVarRef(F, "c"),
             makeCompound(F, {makeGoto(F, L)})),
      makeAssignStmt(F, "a", "b"),
      makeLabelStmt(F, L),
      makeAssignStmt(F, "b", "a"),
      makeReturn(F),
      makeGoto(F, L),
  };
  llvm2c::cleanupRenderedStatements(F.Ctx(), Stmts);
  std::string Out = printStmtList(F, Stmts);
  check("dead-label: referenced label kept",
        Out.find("L:") != std::string::npos);
  check("dead-label: both gotos kept",
        countOccurrences(Out, "goto L;") == 2);
  check("dead-label: clang syntax ok",
        astStmtListSyntaxOk(F, Stmts, "void", "dead-label AST"));
}

void testTrailingLabelNormalization() {
  // 1) A do-while body ending with a targeted LabelStmt(NullStmt), as
  // produced when renderDoWhile places a targeted condition-block label at
  // the end of the body. A visible `(void)0;` sibling is appended while the
  // LabelStmt keeps its NullStmt sub-stmt.
  {
    AstCleanupFixture F;
    auto *L = makeLabel(F, "structured_block_7");
    auto *Guard = clang::IfStmt::Create(
        F.Ctx(), clang::SourceLocation(),
        clang::IfStatementKind::Ordinary, nullptr, nullptr,
        makeComparison(F, clang::BO_EQ, "a", 0), clang::SourceLocation(),
        clang::SourceLocation(), makeGoto(F, L), clang::SourceLocation(),
        makeAssignStmt(F, "c", "b"));
    auto *Do = new (F.Ctx()) clang::DoStmt(
        makeCompound(F, {Guard, makeLabelStmt(F, L)}),
        makeVarRef(F, "c"), clang::SourceLocation(), clang::SourceLocation(),
        clang::SourceLocation());
    std::vector<clang::Stmt *> Stmts = {Do};
    llvm2c::cleanupRenderedStatements(F.Ctx(), Stmts);
    std::string Out = printStmtList(F, Stmts);
    std::size_t LabelPos = Out.find("structured_block_7:");
    std::size_t VoidPos = Out.find("(void)0;");
    check("trailing-label: do-while appends (void)0 after label",
          LabelPos != std::string::npos && VoidPos != std::string::npos &&
              LabelPos < VoidPos);
    auto *Body = llvm::dyn_cast<clang::CompoundStmt>(Do->getBody());
    bool LabelKeepsNullSub = false;
    if (Body != nullptr && Body->size() >= 2) {
      auto It = Body->body_end();
      --It; // (void)0;
      --It; // L:
      if (auto *LabelStmt = llvm::dyn_cast<clang::LabelStmt>(*It)) {
        LabelKeepsNullSub = llvm::isa<clang::NullStmt>(LabelStmt->getSubStmt());
      }
    }
    check("trailing-label: label sub-stmt remains NullStmt",
          LabelKeepsNullSub);
    check("trailing-label: do-while is c11 c23-extensions clean",
          astStmtListSyntaxOkWithFlags(
              F, Stmts, "void", "int c, int a, int b",
              "-std=c11 -Werror=c23-extensions",
              "trailing-label do-while AST"));
    check("trailing-label: do-while has no double (void)(void)0",
          Out.find("(void)(void)0") == std::string::npos);
  }

  // 2) A bare LabelStmt as a direct control-flow body is wrapped into a
  // CompoundStmt `{ label; (void)0; }`.
  {
    AstCleanupFixture F;
    auto *L = makeLabel(F, "L_bare");
    auto *Guard = clang::IfStmt::Create(
        F.Ctx(), clang::SourceLocation(),
        clang::IfStatementKind::Ordinary, nullptr, nullptr,
        makeComparison(F, clang::BO_EQ, "a", 0), clang::SourceLocation(),
        clang::SourceLocation(), makeGoto(F, L), clang::SourceLocation(),
        makeAssignStmt(F, "c", "b"));
    clang::Stmt *Loop = clang::WhileStmt::Create(
        F.Ctx(), nullptr, makeVarRef(F, "c"), makeLabelStmt(F, L),
        clang::SourceLocation(), clang::SourceLocation(),
        clang::SourceLocation());
    std::vector<clang::Stmt *> Stmts = {Guard, Loop};
    llvm2c::cleanupRenderedStatements(F.Ctx(), Stmts);
    std::string Out = printStmtList(F, Stmts);
    check("trailing-label: bare label body wrapped with (void)0;",
          Out.find("L_bare:") != std::string::npos &&
              Out.find("(void)0;") != std::string::npos &&
              Out.find("L_bare:") < Out.find("(void)0;"));
    auto *While = llvm::dyn_cast<clang::WhileStmt>(Stmts[1]);
    check("trailing-label: bare body became CompoundStmt",
          While != nullptr &&
              llvm::isa<clang::CompoundStmt>(While->getBody()));
    check("trailing-label: bare label is c11 c23-extensions clean",
          astStmtListSyntaxOkWithFlags(
              F, Stmts, "void", "int c, int a, int b",
              "-std=c11 -Werror=c23-extensions",
              "trailing-label bare body AST"));
  }

  // 3) Case sub-stmt ending in LabelStmt(NullStmt) is wrapped with (void)0.
  {
    AstCleanupFixture F;
    auto *L = makeLabel(F, "L_case");
    auto *Case = clang::CaseStmt::Create(
        F.Ctx(), makeIntLiteral(F, 0), nullptr, clang::SourceLocation(),
        clang::SourceLocation(), clang::SourceLocation());
    Case->setSubStmt(makeLabelStmt(F, L));
    auto *Switch = clang::SwitchStmt::Create(
        F.Ctx(), nullptr, nullptr, makeVarRef(F, "c"),
        clang::SourceLocation(), clang::SourceLocation());
    Switch->setBody(makeCompound(F, {Case}));
    std::vector<clang::Stmt *> Stmts = {Switch, makeGoto(F, L)};
    llvm2c::cleanupRenderedStatements(F.Ctx(), Stmts);
    std::string Out = printStmtList(F, Stmts);
    check("trailing-label: case label gets (void)0;",
          Out.find("L_case:") != std::string::npos &&
              Out.find("(void)0;") != std::string::npos);
    check("trailing-label: case label is c11 c23-extensions clean",
          astStmtListSyntaxOkWithFlags(
              F, Stmts, "void", "int c, int a, int b",
              "-std=c11 -Werror=c23-extensions",
              "trailing-label case AST"));
  }

  // 4) Consecutive trailing labels `L1: L2:` (a LabelStmt whose sub-stmt is
  // another trailing LabelStmt ending in NullStmt) get exactly one visible
  // `(void)0;` and are never double-wrapped into `(void)(void)0;`.
  {
    AstCleanupFixture F;
    auto *L1 = makeLabel(F, "L1");
    auto *L2 = makeLabel(F, "L2");
    clang::Stmt *Chain = new (F.Ctx())
        clang::LabelStmt(clang::SourceLocation(), L1, makeLabelStmt(F, L2));
    std::vector<clang::Stmt *> Stmts = {makeGoto(F, L1), makeGoto(F, L2),
                                        Chain};
    llvm2c::cleanupRenderedStatements(F.Ctx(), Stmts);
    std::string Out = printStmtList(F, Stmts);
    std::size_t L1Pos = Out.find("L1:");
    std::size_t L2Pos = Out.find("L2:");
    std::size_t VoidPos = Out.find("(void)0;");
    check("trailing-label: L1:L2 chain gets (void)0 after labels",
          L1Pos != std::string::npos && L2Pos != std::string::npos &&
              VoidPos != std::string::npos && L1Pos < L2Pos &&
              L2Pos < VoidPos);
    check("trailing-label: L1:L2 chain has single (void)0",
          countOccurrences(Out, "(void)0;") == 1 &&
              Out.find("(void)(void)0") == std::string::npos);
    check("trailing-label: L1:L2 chain is c11 c23-extensions clean",
          astStmtListSyntaxOkWithFlags(
              F, Stmts, "void", "int c, int a, int b",
              "-std=c11 -Werror=c23-extensions",
              "trailing-label chain AST"));
  }

  // 5) A bare LabelStmt as an `if` branch body is wrapped into a
  // CompoundStmt `{ label; (void)0; }`, keeping the else branch attached.
  {
    AstCleanupFixture F;
    auto *L = makeLabel(F, "L_if");
    auto *If = clang::IfStmt::Create(
        F.Ctx(), clang::SourceLocation(),
        clang::IfStatementKind::Ordinary, nullptr, nullptr,
        makeComparison(F, clang::BO_EQ, "a", 0), clang::SourceLocation(),
        clang::SourceLocation(), makeLabelStmt(F, L), clang::SourceLocation(),
        makeAssignStmt(F, "c", "b"));
    std::vector<clang::Stmt *> Stmts = {makeGoto(F, L), If};
    llvm2c::cleanupRenderedStatements(F.Ctx(), Stmts);
    std::string Out = printStmtList(F, Stmts);
    check("trailing-label: if bare label body wrapped with (void)0;",
          Out.find("L_if:") != std::string::npos &&
              Out.find("(void)0;") != std::string::npos &&
              Out.find("L_if:") < Out.find("(void)0;") &&
              Out.find("else") != std::string::npos);
    auto *IfStmt = llvm::dyn_cast<clang::IfStmt>(Stmts.back());
    check("trailing-label: if bare body became CompoundStmt",
          IfStmt != nullptr &&
              llvm::isa<clang::CompoundStmt>(IfStmt->getThen()) &&
              IfStmt->getElse() != nullptr);
    check("trailing-label: if bare label is c11 c23-extensions clean",
          astStmtListSyntaxOkWithFlags(
              F, Stmts, "void", "int c, int a, int b",
              "-std=c11 -Werror=c23-extensions",
              "trailing-label if bare body AST"));
  }

  // 6) A bare LabelStmt as a `for` body is wrapped the same way.
  {
    AstCleanupFixture F;
    auto *L = makeLabel(F, "L_for");
    auto *For = new (F.Ctx()) clang::ForStmt(
        F.Ctx(), nullptr, makeComparison(F, clang::BO_EQ, "a", 0), nullptr,
        nullptr, makeLabelStmt(F, L), clang::SourceLocation(),
        clang::SourceLocation(), clang::SourceLocation());
    std::vector<clang::Stmt *> Stmts = {makeGoto(F, L), For};
    llvm2c::cleanupRenderedStatements(F.Ctx(), Stmts);
    std::string Out = printStmtList(F, Stmts);
    check("trailing-label: for bare label body wrapped with (void)0;",
          Out.find("L_for:") != std::string::npos &&
              Out.find("(void)0;") != std::string::npos &&
              Out.find("L_for:") < Out.find("(void)0;"));
    auto *ForStmt = llvm::dyn_cast<clang::ForStmt>(Stmts.back());
    check("trailing-label: for bare body became CompoundStmt",
          ForStmt != nullptr &&
              llvm::isa<clang::CompoundStmt>(ForStmt->getBody()));
    check("trailing-label: for bare label is c11 c23-extensions clean",
          astStmtListSyntaxOkWithFlags(
              F, Stmts, "void", "int c, int a, int b",
              "-std=c11 -Werror=c23-extensions",
              "trailing-label for bare body AST"));
  }

  // 7) A trailing label exposed only after a later pass (for example local
  // variable coalescing) drops the statement that followed it must still be
  // normalized by the final AST pass.
  {
    AstCleanupFixture F;
    auto *L = makeLabel(F, "L_after_coalesce");
    auto *Switch = clang::SwitchStmt::Create(
        F.Ctx(), nullptr, nullptr, makeVarRef(F, "c"),
        clang::SourceLocation(), clang::SourceLocation());
    Switch->setBody(makeCompound(F, {makeAssignStmt(F, "a", "b")}));
    auto *If = clang::IfStmt::Create(
        F.Ctx(), clang::SourceLocation(),
        clang::IfStatementKind::Ordinary, nullptr, nullptr,
        makeComparison(F, clang::BO_EQ, "a", 0), clang::SourceLocation(),
        clang::SourceLocation(),
        makeCompound(F, {Switch, makeLabelStmt(F, L),
                         makeAssignStmt(F, "a", "b")}),
        clang::SourceLocation(), nullptr);
    std::vector<clang::Stmt *> Stmts = {If};
    llvm2c::cleanupRenderedStatements(F.Ctx(), Stmts);
    std::string Before = printStmtList(F, Stmts);
    check("trailing-label: pre-coalesce label not trailing",
          Before.find("(void)0;") == std::string::npos);
    // Simulate a later pass dropping the statement after the label.
    auto *IfStmt = llvm::dyn_cast<clang::IfStmt>(Stmts[0]);
    check("trailing-label: exposed-label if node present", IfStmt != nullptr);
    if (IfStmt != nullptr) {
      IfStmt->setThen(makeCompound(F, {Switch, makeLabelStmt(F, L)}));
    }
    clang::Stmt *Root = makeCompound(F, Stmts);
    llvm2c::normalizeTrailingLabels(F.Ctx(), Root);
    auto *Body = llvm::dyn_cast<clang::CompoundStmt>(Root);
    std::vector<clang::Stmt *> OutStmts;
    if (Body != nullptr) {
      OutStmts.assign(Body->body_begin(), Body->body_end());
    }
    std::string Out = printStmtList(F, OutStmts);
    check("trailing-label: final pass appends (void)0 after exposed label",
          Out.find("L_after_coalesce:") != std::string::npos &&
              Out.find("(void)0;") != std::string::npos &&
              Out.find("L_after_coalesce:") < Out.find("(void)0;"));
    // Idempotent: running the final pass twice must not double-wrap.
    llvm2c::normalizeTrailingLabels(F.Ctx(), Root);
    auto *Body2 = llvm::dyn_cast<clang::CompoundStmt>(Root);
    std::vector<clang::Stmt *> OutStmts2;
    if (Body2 != nullptr) {
      OutStmts2.assign(Body2->body_begin(), Body2->body_end());
    }
    std::string Out2 = printStmtList(F, OutStmts2);
    check("trailing-label: final pass is idempotent",
          Out2.find("(void)(void)0") == std::string::npos &&
              countOccurrences(Out2, "(void)0;") == 1);
    check("trailing-label: final pass c11 c23-extensions clean",
          astStmtListSyntaxOkWithFlags(
              F, OutStmts2, "void", "int c, int a, int b",
              "-std=c11 -Werror=c23-extensions",
              "trailing-label final pass AST"));
  }
}

constexpr const char *PwdLabelIr = R"IR(
target datalayout = "e-p:64:64"
target triple = "x86_64-unknown-linux-gnu"

define i64 @FUN_2db1() {
entry:
  br label %bb_2e06

bb_2e02:                                          ; preds = %bb_2e26, %bb_2e06
  %unique_4700_829 = add i64 0, 0
  br label %bb_2e06

bb_2e06:                                          ; preds = %bb_2e02, %entry
  switch i8 0, label %bb_2e02 [
    i8 0, label %bb_2ea0
    i8 47, label %bb_2ea0
    i8 46, label %bb_2e26
  ]

bb_2e26:                                          ; preds = %bb_2e06
  switch i8 0, label %bb_2e02 [
    i8 0, label %bb_2ea0
    i8 47, label %bb_2ea0
  ]

bb_2ea0:                                          ; preds = %bb_2e26, %bb_2e26, %bb_2e06, %bb_2e06
  ret i64 0
}
)IR";

constexpr const char *MvDupLabelIr = R"IR(
target datalayout = "e-p:64:64"
target triple = "x86_64-unknown-linux-gnu"

define i8 @FUN_10c50() {
entry:
  br label %bb_10d27

bb_10d27:                                         ; preds = %entry
  br i1 false, label %bb_10eb0, label %bb_10ee1

bb_10eb0:                                         ; preds = %bb_10d27
  br i1 false, label %bb_10ec0, label %bb_113a9

bb_10ec0:                                         ; preds = %bb_10eb0
  %unique_de00_4207 = load i32, ptr null, align 1
  unreachable

bb_10ee1:                                         ; preds = %bb_10d27
  br i1 false, label %bb_10ee1.common.ret_crit_edge, label %bb_113a9

bb_10ee1.common.ret_crit_edge:                    ; preds = %bb_10ee1
  ret i8 0

bb_113a9:                                         ; preds = %bb_10ee1, %bb_10eb0
  %0 = call i64 @llvm.fshl.i64(i64 0, i64 0, i64 0)
  ret i8 0
}

declare i64 @llvm.fshl.i64(i64, i64, i64)
)IR";

void testPwdLabelRegression() {
  llvm::LLVMContext Ctx;
  std::unique_ptr<llvm::Module> M = parseIrString(PwdLabelIr, Ctx);
  check("pwd regression: IR parses", M != nullptr);
  if (M == nullptr) {
    return;
  }
  std::string Path = tempPath(".c");
  std::string C = decompile(*M, true, Path, "structured-sailr");
  check("pwd regression: output non-empty", !C.empty());
  check("pwd regression: labels unique and defined",
        checkStructuredLabelsUniqueAndDefined(C));
  check("pwd regression: stale target not emitted",
        C.find("structured_block_5") == std::string::npos);
  // C1-6 omits the dead `%unique_4700_829 = add i64 0, 0` in bb_2e02; that
  // makes the block empty so CFGCleaner deletes/renumbers it and the
  // redirected label becomes structured_block_2 (was structured_block_7).
  check("pwd regression: redirected label emitted",
        C.find("structured_block_2:") != std::string::npos);
  check("pwd regression: clang syntax ok",
        clangSyntaxOk(Path, "pwd labeled regression"));
  std::remove(Path.c_str());
}

void testMvDuplicateLabelRegression() {
  llvm::LLVMContext Ctx;
  std::unique_ptr<llvm::Module> M = parseIrString(MvDupLabelIr, Ctx);
  check("mv regression: IR parses", M != nullptr);
  if (M == nullptr) {
    return;
  }
  std::string Path = tempPath(".c");
  std::string C = decompile(*M, true, Path, "structured-sailr");
  check("mv regression: output non-empty", !C.empty());
  check("mv regression: labels unique and defined",
        checkStructuredLabelsUniqueAndDefined(C));
  // The current structurer renders these false-branch diamonds directly as
  // structured if/else, so no goto/label pair may be required. If a label or
  // goto is emitted for that block, it must still come in a matched pair.
  bool HasTargetedLabel =
      C.find("structured_block_7:") != std::string::npos;
  bool HasTargetedGoto =
      C.find("goto structured_block_7;") != std::string::npos;
  check("mv regression: targeted label and goto paired",
        HasTargetedLabel == HasTargetedGoto);
  check("mv regression: structured returns preserved",
        C.find("return 0;") != std::string::npos);
  check("mv regression: clang syntax ok",
        clangSyntaxOk(Path, "mv duplicate label regression"));
  std::remove(Path.c_str());
}

constexpr const char *RewrittenSelfSwitchIr = R"IR(
target datalayout = "e-p:64:64"
target triple = "x86_64-unknown-linux-gnu"

define i8 @FUN_9c40() {
entry:
  br label %bb_9fac

bb_9fac:                                          ; preds = %bb_9fac, %entry
  switch i8 0, label %bb_9fac [
    i8 48, label %bb_9fac
    i8 -128, label %bb_9fac
  ]
}
)IR";

void testRewrittenSwitchWithoutSharedBlock() {
  llvm::LLVMContext Ctx;
  std::unique_ptr<llvm::Module> M = parseIrString(RewrittenSelfSwitchIr, Ctx);
  check("rewritten-switch: IR parses", M != nullptr);
  if (M == nullptr) {
    return;
  }
  std::string Path = tempPath(".c");
  std::string C = decompile(*M, true, Path, "structured-sailr");
  check("rewritten-switch: output is non-empty", !C.empty());
  check("rewritten-switch: clang syntax ok",
        clangSyntaxOk(Path, "rewritten-switch"));
  std::remove(Path.c_str());
}

void testIdentifierNamerShortNames() {
  AstCleanupFixture F;
  clang::ASTContext &Ctx = F.Ctx();
  clang::QualType CharPtrTy = Ctx.getPointerType(Ctx.CharTy);
  clang::QualType IntPtrTy = Ctx.getPointerType(Ctx.IntTy);
  clang::QualType ArrayTy = Ctx.getConstantArrayType(
      Ctx.CharTy, llvm::APInt(64, 24), nullptr,
      clang::ArraySizeModifier::Normal, 0);

  llvm::LLVMContext LC;
  llvm::Module M("namer-test", LC);
  auto *I64 = llvm::Type::getInt64Ty(LC);
  auto *FnTy = llvm::FunctionType::get(llvm::Type::getVoidTy(LC),
                                       {I64, I64, I64}, false);
  auto *Fn = llvm::Function::Create(FnTy, llvm::GlobalValue::ExternalLinkage,
                                    "namer_fn", M);
  llvm::Argument *Arg0 = Fn->getArg(0);
  llvm::Argument *Arg1 = Fn->getArg(1);
  llvm::Argument *Arg2 = Fn->getArg(2);
  Arg0->setName("RDI.arg");
  Arg1->setName("RSI.arg");

  auto *Entry = llvm::BasicBlock::Create(LC, "entry", Fn);
  llvm::IRBuilder<> B(Entry);
  llvm::Value *VCoal =
      B.CreateAdd(Arg0, llvm::ConstantInt::get(I64, 0), "RBP.coalesced_ssa");
  llvm::Value *VUnique =
      B.CreateAdd(Arg0, llvm::ConstantInt::get(I64, 1), "unique_df00_821");
  llvm::Value *VRange = B.CreateAdd(
      Arg0, llvm::ConstantInt::get(I64, 2), "RCX.range_summary_ssa1435");
  llvm::Value *VStack = B.CreateAlloca(
      llvm::ArrayType::get(llvm::Type::getInt8Ty(LC), 8), nullptr,
      "notdec_stack.native");
  llvm::Value *VRam =
      B.CreateAdd(Arg0, llvm::ConstantInt::get(I64, 3), "ram_a040_2");
  llvm::Value *VFloat =
      B.CreateAdd(Arg0, llvm::ConstantInt::get(I64, 4), "unique_de00_4");
  llvm::Value *VSemCount =
      B.CreateAdd(Arg0, llvm::ConstantInt::get(I64, 5), "count");
  llvm::Value *VSemFp =
      B.CreateAdd(Arg0, llvm::ConstantInt::get(I64, 6), "fp");
  llvm::Value *VSemP0 =
      B.CreateAdd(Arg0, llvm::ConstantInt::get(I64, 7), "p0");
  llvm::Value *VUnnamed = B.CreateAdd(Arg0, llvm::ConstantInt::get(I64, 8));
  B.CreateRetVoid();

  llvm2c::IdentifierNamer N;
  N.clearFuncCount();
  check("namer: RDI.arg -> arg0", N.getArgName(*Arg0) == "arg0");
  check("namer: RSI.arg -> arg1", N.getArgName(*Arg1) == "arg1");
  check("namer: unnamed arg index 2 -> arg2",
        N.getArgName(*Arg2) == "arg2");

  N.clearFuncCount();
  check("namer: RBP.coalesced_ssa pointer -> p0",
        N.getTempName(*VCoal, IntPtrTy) == "p0");
  check("namer: unique_df00_821 char* -> s0",
        N.getTempName(*VUnique, CharPtrTy) == "s0");
  check("namer: RCX.range_summary_ssa1435 int -> v0",
        N.getTempName(*VRange, Ctx.IntTy) == "v0");
  check("namer: notdec_stack.native array -> buf0",
        N.getTempName(*VStack, ArrayTy) == "buf0");
  check("namer: ram_a040_2 char* -> s1",
        N.getTempName(*VRam, CharPtrTy) == "s1");
  check("namer: unique_de00_4 float -> f0",
        N.getTempName(*VFloat, Ctx.FloatTy) == "f0");
  check("namer: unnamed char* -> s2",
        N.getTempName(*VUnnamed, CharPtrTy) == "s2");

  N.clearFuncCount();
  check("namer: semantic count kept",
        N.getTempName(*VSemCount, Ctx.IntTy) == "count");
  check("namer: semantic fp kept",
        N.getTempName(*VSemFp, IntPtrTy) == "fp");
  check("namer: semantic p0 kept",
        N.getTempName(*VSemP0, Ctx.IntTy) == "p0");
  check("namer: generated p1 avoids semantic p0",
        N.getTempName(*VCoal, IntPtrTy) == "p1");

  N.clearFuncCount();
  N.reserveFunctionNames(*Fn);
  check("namer: reservation avoids semantic p0 -> p1",
        N.getTempName(*VCoal, IntPtrTy) == "p1");
  check("namer: reserved semantic count kept",
        N.getTempName(*VSemCount, Ctx.IntTy) == "count");

  N.setPreserveIRNames(true);
  N.clearFuncCount();
  check("namer preserve: RDI.arg -> RDI_arg",
        N.getArgName(*Arg0) == "RDI_arg");
  check("namer preserve: unique_df00_821 kept",
        N.getTempName(*VUnique, CharPtrTy) == "unique_df00_821");
  check("namer preserve: RBP.coalesced_ssa kept",
        N.getTempName(*VCoal, IntPtrTy) == "RBP_coalesced_ssa");
  check("namer preserve: range_summary_ssa kept",
        N.getTempName(*VRange, Ctx.IntTy) == "RCX_range_summary_ssa1435");
  check("namer preserve: notdec_stack.native kept",
        N.getTempName(*VStack, ArrayTy) == "notdec_stack_native");
  N.setPreserveIRNames(false);
}

constexpr const char *ShortNamePipelineIr = R"IR(
target datalayout = "e-p:64:64"
target triple = "x86_64-unknown-linux-gnu"

define internal i64 @noise_func(i64 %RDI.arg, i64 %RSI.arg) {
entry:
  %notdec_stack.native = alloca [8 x i8], align 8
  %unique_df00_821 = alloca i64, align 8
  %RBP.coalesced_ssa = alloca i64, align 8
  %count = alloca i64, align 8
  %fp = alloca i64, align 8
  %p0 = alloca i64, align 8
  store i64 0, ptr %notdec_stack.native, align 8
  store i64 %RDI.arg, ptr %unique_df00_821, align 8
  store i64 %RSI.arg, ptr %RBP.coalesced_ssa, align 8
  %v1 = load i64, ptr %unique_df00_821, align 8
  %v2 = load i64, ptr %RBP.coalesced_ssa, align 8
  store i64 %v1, ptr %count, align 8
  store i64 %v2, ptr %fp, align 8
  store i64 %v1, ptr %p0, align 8
  %sum = add i64 %v1, %v2
  ret i64 %sum
}
)IR";

unsigned countSignatureWithNames(const std::string &C, const char *FuncName,
                                 const char *NameA, const char *NameB) {
  unsigned Count = 0;
  for (const std::string &Line : trimmedLines(C)) {
    if (Line.find(FuncName) == std::string::npos) {
      continue;
    }
    if (Line.find(';') == std::string::npos &&
        Line.find('{') == std::string::npos) {
      continue;
    }
    if (Line.find(NameA) != std::string::npos &&
        Line.find(NameB) != std::string::npos) {
      ++Count;
    }
  }
  return Count;
}

void testShortNamePipeline() {
  llvm::LLVMContext Ctx;
  std::unique_ptr<llvm::Module> M = parseIrString(ShortNamePipelineIr, Ctx);
  check("short pipeline: IR parses", M != nullptr);
  if (M == nullptr) {
    return;
  }
  std::string Path = tempPath(".c");
  std::string C = decompile(*M, false, Path, "structured-phoenix", false);
  check("short pipeline: output non-empty", !C.empty());
  check("short pipeline: decl and def share arg0/arg1",
        countSignatureWithNames(C, "noise_func", "arg0", "arg1") >= 2);
  check("short pipeline: IR noise names gone",
        C.find("RDI_arg") == std::string::npos &&
            C.find("RSI_arg") == std::string::npos &&
            C.find("unique_df00_821") == std::string::npos &&
            C.find("RBP_coalesced_ssa") == std::string::npos &&
            C.find("notdec_stack_native") == std::string::npos);
  check("short pipeline: semantic names kept",
        C.find("count;") != std::string::npos &&
            C.find("fp;") != std::string::npos &&
            C.find("p0;") != std::string::npos);
  check("short pipeline: generated short names present",
        C.find("buf0") != std::string::npos &&
            C.find("v0") != std::string::npos);
  check("short pipeline: clang syntax ok",
        clangSyntaxOk(Path, "short name pipeline"));
  std::remove(Path.c_str());
}

void testPreserveIRNamesPipeline() {
  llvm::LLVMContext Ctx;
  std::unique_ptr<llvm::Module> M = parseIrString(ShortNamePipelineIr, Ctx);
  check("preserve pipeline: IR parses", M != nullptr);
  if (M == nullptr) {
    return;
  }
  std::string Path = tempPath(".c");
  std::string C = decompile(*M, false, Path, "structured-phoenix", true);
  check("preserve pipeline: output non-empty", !C.empty());
  check("preserve pipeline: decl and def share RDI_arg/RSI_arg",
        countSignatureWithNames(C, "noise_func", "RDI_arg", "RSI_arg") >= 2);
  check("preserve pipeline: IR variable names kept",
        C.find("unique_df00_821") != std::string::npos &&
            C.find("RBP_coalesced_ssa") != std::string::npos &&
            C.find("notdec_stack_native") != std::string::npos);
  check("preserve pipeline: no short arg names",
        C.find("arg0") == std::string::npos &&
            C.find("arg1") == std::string::npos);
  check("preserve pipeline: clang syntax ok",
        clangSyntaxOk(Path, "preserve IR names pipeline"));
  std::remove(Path.c_str());
}

using LocalOverrideMap =
    std::map<std::string, std::map<std::string, std::string>>;

void testIdentifierNamerLocalOverrides() {
  AstCleanupFixture F;
  clang::ASTContext &Ctx = F.Ctx();
  clang::QualType IntPtrTy = Ctx.getPointerType(Ctx.IntTy);

  llvm::LLVMContext LC;
  llvm::Module M("namer-local-override", LC);
  auto *I64 = llvm::Type::getInt64Ty(LC);
  auto *FnTy = llvm::FunctionType::get(llvm::Type::getVoidTy(LC),
                                       {I64, I64}, false);
  auto *Fn = llvm::Function::Create(FnTy, llvm::GlobalValue::ExternalLinkage,
                                    "namer_fn", M);
  llvm::Argument *Arg0 = Fn->getArg(0);
  llvm::Argument *Arg1 = Fn->getArg(1);
  Arg0->setName("RDI.arg");
  Arg1->setName("RSI.arg");

  auto *Entry = llvm::BasicBlock::Create(LC, "entry", Fn);
  llvm::IRBuilder<> B(Entry);
  llvm::Value *VPtr =
      B.CreateAdd(Arg0, llvm::ConstantInt::get(I64, 0), "RBP.coalesced_ssa");
  llvm::Value *VScalar =
      B.CreateAdd(Arg0, llvm::ConstantInt::get(I64, 1), "unique_df00_1");
  llvm::Value *VSem =
      B.CreateAdd(Arg0, llvm::ConstantInt::get(I64, 2), "count");
  B.CreateRetVoid();
  (void)VSem;

  {
    auto Events =
        std::make_shared<std::vector<llvm2c::LocalNameOverrideEvent>>();
    LocalOverrideMap Overrides = {
        {"namer_fn",
         {{"arg0", "fp"}, {"arg1", "file"}, {"p0", "child"}, {"v0", "cur"}}}};
    llvm2c::IdentifierNamer N;
    N.setLocalNameOverrides(Overrides, Events);
    N.clearFuncCount();
    N.reserveFunctionNames(*Fn);
    check("namer override: arg0 -> fp", N.getArgName(*Arg0) == "fp");
    check("namer override: arg1 -> file", N.getArgName(*Arg1) == "file");
    check("namer override: p0 -> child",
          N.getTempName(*VPtr, IntPtrTy) == "child");
    check("namer override: v0 -> cur",
          N.getTempName(*VScalar, Ctx.IntTy) == "cur");
    check("namer override: events recorded", Events->size() == 4);
    bool AllApplied = true;
    for (const auto &Event : *Events) {
      AllApplied = AllApplied && Event.Applied;
    }
    check("namer override: all events applied", AllApplied);

    // 模拟函数定义阶段：重新 clear/reserve 后形参仍得到相同覆盖名，事件不重复。
    N.clearFuncCount();
    N.reserveFunctionNames(*Fn);
    check("namer override: definition arg0 stays fp",
          N.getArgName(*Arg0) == "fp");
    check("namer override: definition arg1 stays file",
          N.getArgName(*Arg1) == "file");
    check("namer override: decl/def events deduped", Events->size() == 4);
  }

  {
    auto Events =
        std::make_shared<std::vector<llvm2c::LocalNameOverrideEvent>>();
    LocalOverrideMap Overrides = {
        {"namer_fn", {{"arg0", "same"}, {"arg1", "same"}}}};
    llvm2c::IdentifierNamer N;
    N.setLocalNameOverrides(Overrides, Events);
    N.clearFuncCount();
    N.reserveFunctionNames(*Fn);
    check("namer override conflict: first arg gets target",
          N.getArgName(*Arg0) == "same");
    check("namer override conflict: second arg keeps default",
          N.getArgName(*Arg1) == "arg1");
    check("namer override conflict: two events", Events->size() == 2);
    bool SawRejected = false;
    for (const auto &Event : *Events) {
      if (Event.DefaultName == "arg1" && !Event.Applied &&
          Event.Reason.find("already targeted") != std::string::npos) {
        SawRejected = true;
      }
    }
    check("namer override conflict: rejection recorded", SawRejected);
  }

  {
    auto Events =
        std::make_shared<std::vector<llvm2c::LocalNameOverrideEvent>>();
    LocalOverrideMap Overrides = {{"namer_fn", {{"arg0", "count"}}}};
    llvm2c::IdentifierNamer N;
    N.setLocalNameOverrides(Overrides, Events);
    N.clearFuncCount();
    N.reserveFunctionNames(*Fn);
    check("namer override semantic conflict: arg0 keeps default",
          N.getArgName(*Arg0) == "arg0");
    check("namer override semantic conflict: event count", Events->size() == 1);
    check("namer override semantic conflict: reason mentions semantic",
          !Events->empty() && !(*Events)[0].Applied &&
              (*Events)[0].Reason.find("semantic") != std::string::npos);
  }

  {
    auto Events =
        std::make_shared<std::vector<llvm2c::LocalNameOverrideEvent>>();
    LocalOverrideMap Overrides = {
        {"namer_fn", {{"arg0", "p0"}, {"v0", "cur"}}}};
    llvm2c::IdentifierNamer N;
    N.setLocalNameOverrides(Overrides, Events);
    N.clearFuncCount();
    N.reserveFunctionNames(*Fn);
    check("namer override reservation: arg0 -> p0",
          N.getArgName(*Arg0) == "p0");
    check("namer override reservation: auto pointer avoids target p0",
          N.getTempName(*VPtr, IntPtrTy) == "p1");
    check("namer override reservation: v0 -> cur",
          N.getTempName(*VScalar, Ctx.IntTy) == "cur");
  }
}

constexpr const char *LocalOverridePipelineIr = R"IR(
target datalayout = "e-p:64:64"
target triple = "x86_64-unknown-linux-gnu"

define internal i64 @local_override_fn(i64 %RDI.arg, i64 %RSI.arg) {
entry:
  %unique_df00_821 = alloca i64, align 8
  %RBP.coalesced_ssa = alloca i64, align 8
  store i64 %RDI.arg, ptr %unique_df00_821, align 8
  store i64 %RSI.arg, ptr %RBP.coalesced_ssa, align 8
  %unique_de00_1 = load i64, ptr %unique_df00_821, align 8
  %unique_de00_2 = load i64, ptr %RBP.coalesced_ssa, align 8
  %unique_de00_3 = add i64 %unique_de00_1, %unique_de00_2
  ret i64 %unique_de00_3
}
)IR";

constexpr const char *SemanticLocalPipelineIr = R"IR(
target datalayout = "e-p:64:64"
target triple = "x86_64-unknown-linux-gnu"

define internal i64 @semantic_local_fn(i64 %RDI.arg) {
entry:
  %count = alloca i64, align 8
  %unique_df00_821 = alloca i64, align 8
  store i64 %RDI.arg, ptr %count, align 8
  store i64 %RDI.arg, ptr %unique_df00_821, align 8
  %unique_de00_1 = load i64, ptr %count, align 8
  %unique_de00_2 = load i64, ptr %unique_df00_821, align 8
  %unique_de00_3 = add i64 %unique_de00_1, %unique_de00_2
  ret i64 %unique_de00_3
}
)IR";

void testLocalNameOverridePipeline() {
  {
    llvm::LLVMContext Ctx;
    std::unique_ptr<llvm::Module> M =
        parseIrString(LocalOverridePipelineIr, Ctx);
    check("local override pipeline: IR parses", M != nullptr);
    if (M == nullptr) {
      return;
    }
    LocalOverrideMap Overrides = {
        {"local_override_fn",
         {{"arg0", "fp"},
          {"arg1", "file"},
          {"v0", "cur"},
          {"v1", "next"}}}};
    std::vector<llvm2c::LocalNameOverrideEvent> Events;
    std::string Path = tempPath(".c");
    std::string C = decompile(*M, false, Path, "structured-phoenix", false,
                              &Overrides, &Events);
    check("local override pipeline: output non-empty", !C.empty());
    check("local override pipeline: decl and def share fp/file",
          countSignatureWithNames(C, "local_override_fn", "fp", "file") >= 2);
    check("local override pipeline: old arg names gone",
          C.find("arg0") == std::string::npos &&
              C.find("arg1") == std::string::npos);
    check("local override pipeline: local names applied",
          C.find("long cur;") != std::string::npos &&
              C.find("long next;") != std::string::npos &&
              C.find("long v0;") == std::string::npos &&
              C.find("long v1;") == std::string::npos);
    bool AllApplied = Events.size() == 4;
    for (const auto &Event : Events) {
      AllApplied = AllApplied && Event.Applied;
    }
    check("local override pipeline: four applied events", AllApplied);
    check("local override pipeline: clang syntax ok",
          clangSyntaxOk(Path, "local override pipeline"));
    std::remove(Path.c_str());
  }

  {
    llvm::LLVMContext Ctx;
    std::unique_ptr<llvm::Module> M =
        parseIrString(LocalOverridePipelineIr, Ctx);
    if (M == nullptr) {
      check("local override conflict pipeline: IR parses", false);
      return;
    }
    LocalOverrideMap Overrides = {
        {"local_override_fn", {{"arg0", "shared"}, {"v0", "shared"}}}};
    std::vector<llvm2c::LocalNameOverrideEvent> Events;
    std::string Path = tempPath(".c");
    std::string C = decompile(*M, false, Path, "structured-phoenix", false,
                              &Overrides, &Events);
    check("local override conflict pipeline: first target wins",
          countSignatureWithNames(C, "local_override_fn", "shared", "arg1") >=
              2);
    check("local override conflict pipeline: rejected keeps default",
          C.find("long v0;") != std::string::npos &&
              C.find("long shared;") == std::string::npos);
    bool SawRejected = false;
    for (const auto &Event : Events) {
      if (Event.DefaultName == "v0" && !Event.Applied &&
          Event.Reason.find("already targeted") != std::string::npos) {
        SawRejected = true;
      }
    }
    check("local override conflict pipeline: rejection event", SawRejected);
    check("local override conflict pipeline: clang syntax ok",
          clangSyntaxOk(Path, "local override conflict pipeline"));
    std::remove(Path.c_str());
  }

  {
    llvm::LLVMContext Ctx;
    std::unique_ptr<llvm::Module> M =
        parseIrString(SemanticLocalPipelineIr, Ctx);
    if (M == nullptr) {
      check("local override semantic pipeline: IR parses", false);
      return;
    }
    LocalOverrideMap Overrides = {
        {"semantic_local_fn", {{"arg0", "count"}, {"v0", "cur"}}}};
    std::vector<llvm2c::LocalNameOverrideEvent> Events;
    std::string Path = tempPath(".c");
    std::string C = decompile(*M, false, Path, "structured-phoenix", false,
                              &Overrides, &Events);
    check("local override semantic pipeline: arg0 keeps default",
          countOccurrences(C, "semantic_local_fn(long arg0)") == 2);
    check("local override semantic pipeline: locals applied",
          C.find("long count;") != std::string::npos &&
              C.find("long cur;") != std::string::npos);
    bool SawSemanticReject = false;
    for (const auto &Event : Events) {
      if (Event.DefaultName == "arg0" && !Event.Applied &&
          Event.Reason.find("semantic") != std::string::npos) {
        SawSemanticReject = true;
      }
    }
    check("local override semantic pipeline: semantic conflict event",
          SawSemanticReject);
    check("local override semantic pipeline: clang syntax ok",
          clangSyntaxOk(Path, "local override semantic pipeline"));
    std::remove(Path.c_str());
  }

  {
    llvm::LLVMContext Ctx;
    std::unique_ptr<llvm::Module> M =
        parseIrString(LocalOverridePipelineIr, Ctx);
    if (M == nullptr) {
      check("local override reservation pipeline: IR parses", false);
      return;
    }
    LocalOverrideMap Overrides = {{"local_override_fn", {{"arg0", "v0"}}}};
    std::string Path = tempPath(".c");
    std::string C = decompile(*M, false, Path, "structured-phoenix", false,
                              &Overrides, nullptr);
    check("local override reservation pipeline: arg target wins",
          countOccurrences(C, "local_override_fn(long v0, long arg1)") >= 2);
    check("local override reservation pipeline: auto locals avoid target",
          C.find("long v0;") == std::string::npos &&
              C.find("long v1;") != std::string::npos &&
              C.find("long v2;") != std::string::npos);
    check("local override reservation pipeline: clang syntax ok",
          clangSyntaxOk(Path, "local override reservation pipeline"));
    std::remove(Path.c_str());
  }
}

} // namespace

int main() {
  testKeepaliveCleanup(false);
  testKeepaliveCleanup(true);
  testLoadExprCanCloneDependencies(false);
  testLoadExprCanCloneDependencies(true);
  testDoWhileTailIfCleanup();
  testReturnGotoInlineCleanup();
  testForwardSkipGotoInversion();
  testDoubleNegationInversionCleanup();
  testRedundantReturnCleanup();
  testSwitchCaseReturnCleanup();
  testFloatingPointConditionInversion();
  testDeadLabelCleanupCountsGotos();
  testTrailingLabelNormalization();
  testPwdLabelRegression();
  testMvDuplicateLabelRegression();
  testRewrittenSwitchWithoutSharedBlock();
  testIdentifierNamerShortNames();
  testShortNamePipeline();
  testPreserveIRNamesPipeline();
  testIdentifierNamerLocalOverrides();
  testLocalNameOverridePipeline();
  llvm::errs() << "stmt-cleanup-test: " << Passed << " checks passed\n";
  return 0;
}
