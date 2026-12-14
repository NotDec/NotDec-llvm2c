// 回归测试：LLVM va_arg 指令（llvm::VAArgInst）的 llvm2c 反编译。
//
// coreutils/fmt 与 coreutils/join 的 notdec.log 显示段错误链：
//   Warning: CFGBuilder: Cannot handle: %notdec.va_arg1298 = va_arg ptr ..., i64
//   ExprBuilder: unhandled instruction: ... va_arg
//   (segfault, exit -11)
// 根因：CFGBuilder 与 ExprBuilder 都没有 VAArgInst 入口，InstVisitor 缺省
// 实现返回 nullptr，ExprBuilder::visitValue 随后解引用空的 Ret。
//
// 修复后应满足：
//   - ExprBuilder::visitValue 对 va_arg 返回非空 clang::VAArgExpr，类型与
//     目标 QualType 一致（i64/ptr/double），WrittenTypeInfo 非空；
//   - RecursiveASTVisitor 遍历（含 --filter-unused-definitions 的
//     TypeRefCollector 路径）不因空 TypeSourceInfo 崩溃；
//   - StmtTransform（SimpleRewriter / LoadCloneRewriter）能重建 VAArgExpr；
//   - 完整流水线（CFGBuilder -> SAFuncContext::run -> ASTManager::print
//     带 filter）跑通，输出含 __builtin_va_arg。

#include "notdec-llvm2c/ASTPrinter/DeclPrinter.h"
#include "notdec-llvm2c/CCodeTransform.h"
#include "notdec-llvm2c/StructuralAnalysis.h"
#include "notdec-llvm2c/TypeManager.h"
#include "notdec-llvm2c/Utils.h"

#include <cassert>
#include <memory>
#include <string>

#include <clang/AST/ASTContext.h>
#include <clang/AST/Expr.h>
#include <clang/AST/RecursiveASTVisitor.h>
#include <clang/AST/Type.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/LLVMContext.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/PassManager.h>
#include <llvm/Passes/PassBuilder.h>
#include <llvm/Support/raw_ostream.h>

namespace {

namespace llvm2c = notdec::llvm2c;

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

clang::Expr *strip(clang::Expr *E) {
  clang::Expr *Cur = E;
  while (Cur != nullptr) {
    if (auto *Paren = llvm::dyn_cast<clang::ParenExpr>(Cur)) {
      Cur = Paren->getSubExpr();
    } else if (auto *Cast = llvm::dyn_cast<clang::CastExpr>(Cur)) {
      Cur = Cast->getSubExpr();
    } else {
      break;
    }
  }
  return Cur;
}

// 与 TypeRefCollector 相同的遍历入口：RecursiveASTVisitor 的
// TraverseVAArgExpr 会解引用 getWrittenTypeInfo()，这里同时断言它非空。
class VAArgCounter : public clang::RecursiveASTVisitor<VAArgCounter> {
public:
  int Count = 0;
  bool SawNullTypeInfo = false;

  bool VisitVAArgExpr(clang::VAArgExpr *E) {
    ++Count;
    if (E->getWrittenTypeInfo() == nullptr) {
      SawNullTypeInfo = true;
    }
    return true;
  }
};

struct Fixture {
  std::error_code EC;
  llvm::raw_fd_ostream OS{"/dev/null", EC};
  std::shared_ptr<clang::ASTUnit> AST{
      llvm2c::buildAST("va-arg-test.c", "x86_64-unknown-linux-gnu").release()};
  std::shared_ptr<llvm2c::ASTManager> AM{
      std::make_shared<llvm2c::ASTManager>(OS, AST)};
  std::shared_ptr<llvm2c::HTypeResult> Result{
      std::make_shared<llvm2c::HTypeResult>()};
  std::shared_ptr<notdec::ast::HTypeContext> HTCtx{
      std::make_shared<notdec::ast::HTypeContext>()};

  llvm::LLVMContext LLVMCtx;
  llvm::Module Module{"va-arg-test", LLVMCtx};
  llvm::LoopAnalysisManager LAM;
  llvm::FunctionAnalysisManager FAM;
  llvm::CGSCCAnalysisManager CGAM;
  llvm::ModuleAnalysisManager MAM;
  llvm2c::CodegenDiagnostics Diags;
  std::shared_ptr<llvm2c::ClangTypeResult> CTR;
  llvm2c::Options Opts;
  std::unique_ptr<llvm2c::SAContext> SCtx;
  std::unique_ptr<llvm2c::ExprBuilder> EB;
  llvm::Function *Func = nullptr;
  llvm::Argument *Arg = nullptr;
  llvm::BasicBlock *Entry = nullptr;

  Fixture() {
    Module.setDataLayout("e-p:64:64");
    Result->HTCtx = HTCtx;

    llvm::PassBuilder PB;
    PB.registerModuleAnalyses(MAM);
    PB.registerCGSCCAnalyses(CGAM);
    PB.registerFunctionAnalyses(FAM);
    PB.registerLoopAnalyses(LAM);
    PB.crossRegisterProxies(LAM, FAM, CGAM, MAM);

    auto *PtrTy = llvm::PointerType::get(LLVMCtx, 0);
    auto *FTy = llvm::FunctionType::get(llvm::Type::getInt64Ty(LLVMCtx),
                                        {PtrTy}, /*isVarArg=*/false);
    Func = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                  "dummy", Module);
    Arg = &*Func->arg_begin();
    Entry = llvm::BasicBlock::Create(LLVMCtx, "entry", Func);

    CTR = std::make_shared<llvm2c::ClangTypeResult>(Result, AM);
    CTR->defineDecls();

    Opts.structurer = "goto";
    SCtx = std::make_unique<llvm2c::SAContext>(Module, MAM, AM, Opts, CTR,
                                               Diags);
    EB = std::make_unique<llvm2c::ExprBuilder>(*SCtx, clangCtx(),
                                               SCtx->getTypeBuilder());
  }

  clang::ASTContext &clangCtx() { return AM->getASTContext(); }
  llvm2c::TypeBuilder &TB() { return SCtx->getTypeBuilder(); }

  llvm::VAArgInst *makeVAArg(llvm::Type *Ty, const char *Name) {
    llvm::IRBuilder<> Builder(Entry);
    return Builder.CreateVAArg(Arg, Ty, Name);
  }
};

void checkVAArgExpr(clang::Expr *E, const char *What,
                    clang::ASTContext &Ctx) {
  check(What, E != nullptr);
  auto *VA = llvm::dyn_cast_or_null<clang::VAArgExpr>(strip(E));
  check(What, VA != nullptr);
  check(What, VA->getSubExpr() != nullptr);
  if (VA->getSubExpr() != nullptr) {
    clang::QualType VaListTy = Ctx.getBuiltinVaListType();
    check(What, !VaListTy.isNull());
    check(What, Ctx.getCanonicalType(VA->getSubExpr()->getType()) ==
                    Ctx.getCanonicalType(VaListTy));
  }
  check(What, VA->getWrittenTypeInfo() != nullptr);
  if (VA->getWrittenTypeInfo() != nullptr) {
    check(What, VA->getWrittenTypeInfo()->getType() == VA->getType());
  }
  VAArgCounter Counter;
  Counter.TraverseStmt(E);
  check(What, Counter.Count >= 1);
  check(What, !Counter.SawNullTypeInfo);
}

} // namespace

int main() {
  Fixture F;
  auto *I64Ty = llvm::Type::getInt64Ty(F.LLVMCtx);
  auto *PtrTy = llvm::PointerType::get(F.LLVMCtx, 0);
  auto *F64Ty = llvm::Type::getDoubleTy(F.LLVMCtx);

  // i64：fmt/join 的实际形状。带显式目标类型时旧代码在 visitValue 中
  // 解引用 nullptr Ret 而崩溃；现在应得到与目标类型一致的 VAArgExpr。
  {
    auto *V = F.makeVAArg(I64Ty, "va_arg_i64");
    auto Ty64 = F.TB().getType(V);
    check("i64 va_arg target type is 64-bit integer",
          !Ty64.isNull() && F.clangCtx().getTypeSize(Ty64) == 64);
    clang::Expr *E = F.EB->visitValue(V, nullptr, -1, Ty64);
    checkVAArgExpr(E, "i64 va_arg with explicit target type", F.clangCtx());
    auto *VA = llvm::dyn_cast_or_null<clang::VAArgExpr>(strip(E));
    check("i64 va_arg type matches target QualType",
          VA != nullptr && VA->getType() == Ty64);

    // 不带显式类型时同样不能返回 nullptr。
    clang::Expr *E2 = F.EB->visitValue(V, nullptr, -1);
    checkVAArgExpr(E2, "i64 va_arg without target type", F.clangCtx());
    auto *VA2 = llvm::dyn_cast_or_null<clang::VAArgExpr>(strip(E2));
    check("i64 va_arg default type matches TypeBuilder type",
          VA2 != nullptr && VA2->getType() == Ty64);

    // 显式给出不同类型（unsigned long）：结果仍非空且含 VAArgExpr，
    // 这正是旧代码 Ret->getType() 解空的路径。
    clang::Expr *E3 =
        F.EB->visitValue(V, nullptr, -1, F.clangCtx().UnsignedLongTy);
    checkVAArgExpr(E3, "i64 va_arg with mismatched target type", F.clangCtx());

    // StmtTransform 重建路径（SimpleRewriter 总是重建）：不能再走未实现断言。
    llvm2c::SimpleRewriter SR(F.clangCtx());
    auto R = SR.TransformExpr(E2);
    check("SimpleRewriter rebuilds va_arg", !R.isInvalid() && R.get() != nullptr);
    if (!R.isInvalid() && R.get() != nullptr) {
      checkVAArgExpr(R.get(), "SimpleRewriter result is va_arg", F.clangCtx());
    }
  }

  // ptr 结果类型：回退到 IR 类型 void*，仍生成 VAArgExpr。
  {
    auto *V = F.makeVAArg(PtrTy, "va_arg_ptr");
    clang::Expr *E = F.EB->visitValue(V, nullptr, -1);
    checkVAArgExpr(E, "ptr va_arg", F.clangCtx());
    auto *VA = llvm::dyn_cast_or_null<clang::VAArgExpr>(strip(E));
    check("ptr va_arg type is pointer",
          VA != nullptr && VA->getType()->isPointerType());
  }

  // double 结果类型。
  {
    auto *V = F.makeVAArg(F64Ty, "va_arg_double");
    clang::Expr *E = F.EB->visitValue(V, nullptr, -1);
    checkVAArgExpr(E, "double va_arg", F.clangCtx());
    auto *VA = llvm::dyn_cast_or_null<clang::VAArgExpr>(strip(E));
    check("double va_arg type is double",
          VA != nullptr && VA->getType() == F.clangCtx().DoubleTy);
  }

  // 完整流水线：CFGBuilder::visitVAArgInst + SAFuncContext::run +
  // ASTManager::print(--filter-unused-definitions)，输出须含
  // __builtin_va_arg，任何一步都不能崩溃。
  {
    Fixture F2;
    llvm::IRBuilder<> Builder(F2.Entry);
    auto *StackTy = llvm::StructType::get(
        F2.LLVMCtx, {llvm::Type::getInt64Ty(F2.LLVMCtx),
                     llvm::Type::getInt64Ty(F2.LLVMCtx)});
    auto *Stack = Builder.CreateAlloca(StackTy, nullptr,
                                       "notdec_stack_native");
    auto *V = Builder.CreateVAArg(
        Stack, llvm::Type::getInt64Ty(F2.LLVMCtx), "va_arg_full");
    Builder.CreateRet(V);

    F2.SCtx->createDecls();
    auto &FuncCtx = F2.SCtx->getFuncContext(*F2.Func);
    FuncCtx.run();

    auto *FD = FuncCtx.getFunctionDecl();
    check("full pipeline produced a function body",
          FD != nullptr && FD->getBody() != nullptr);
    if (FD != nullptr && FD->getBody() != nullptr) {
      VAArgCounter Counter;
      Counter.TraverseStmt(FD->getBody());
      check("full pipeline body contains va_arg", Counter.Count == 1);
      check("full pipeline va_arg has TypeInfo", !Counter.SawNullTypeInfo);
    }

    std::string OutStr;
    llvm::raw_string_ostream OutOS(OutStr);
    llvm2c::DeclPrinter DP(OutOS, F2.clangCtx().getPrintingPolicy(),
                           F2.clangCtx(), 0, llvm2c::MyPrintingPolicy(), F2.CTR);
    F2.AM->print(DP, /*FilterUnusedDefinitions=*/true);
    OutOS.flush();
    check("filtered print contains __builtin_va_arg",
          OutStr.find("__builtin_va_arg") != std::string::npos);
    check("filtered print casts va_arg operand to __builtin_va_list *",
          OutStr.find("__builtin_va_arg(*(__builtin_va_list *)") !=
              std::string::npos);
    check("filtered print takes address of local struct alloca",
          OutStr.find("__builtin_va_arg(*(__builtin_va_list *)&notdec_stack_native") !=
              std::string::npos);
  }

  llvm::errs() << "va-arg-test: " << Passed << " checks passed\n";
  return 0;
}
