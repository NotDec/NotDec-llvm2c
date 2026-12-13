// 回归测试：恢复类型为指针/数组（char[N]）时，整数二元运算不得把操作数
// 强转成指针再运算（C 里 `char* & char*`、`char* >> char*` 等非法）。
//
// fortune 案例中 i24/i56 值的恢复类型经 lowerIntegerFallback 降级为
// char[3]/char[7]（数组），handleBinary 原先只对 isPointerType() 的
// ExpectedTy 改用整型运算，数组类型漏检后 checkCast 把操作数衰变到
// char*，于是生成 `(char *)x >> (char *)8 & (char *)255` 这类非法 C。
// 本测试直接走 handleBinary，断言所有整数运算的 BinaryOperator 操作数
// 都是整型、结果再转回 ExpectedTy（数组衰变到 char*）。

#include "notdec-llvm2c/StructuralAnalysis.h"
#include "notdec-llvm2c/TypeManager.h"
#include "notdec-llvm2c/Utils.h"

#include <cassert>
#include <memory>
#include <string>

#include <clang/AST/ASTContext.h>
#include <clang/AST/Expr.h>
#include <clang/AST/Type.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/LLVMContext.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/PassManager.h>
#include <llvm/Support/raw_ostream.h>

namespace {

using notdec::ast::HType;
namespace llvm2c = notdec::llvm2c;

void expect(const char *What, bool Cond) {
  if (!Cond) {
    llvm::errs() << "FAIL: " << What << "\n";
  }
  assert(Cond && What);
}

struct Fixture {
  std::error_code EC;
  llvm::raw_fd_ostream OS{"/dev/null", EC};
  std::shared_ptr<clang::ASTUnit> AST{
      llvm2c::buildAST("binary-pointer-arith-test.c",
                       "x86_64-unknown-linux-gnu")
          .release()};
  std::shared_ptr<llvm2c::ASTManager> AM{
      std::make_shared<llvm2c::ASTManager>(OS, AST)};
  std::shared_ptr<llvm2c::HTypeResult> Result{
      std::make_shared<llvm2c::HTypeResult>()};
  std::shared_ptr<notdec::ast::HTypeContext> HTCtx{
      std::make_shared<notdec::ast::HTypeContext>()};

  llvm::LLVMContext LLVMCtx;
  llvm::Module Module{"binary-pointer-arith-test", LLVMCtx};
  llvm::ModuleAnalysisManager MAM;
  llvm2c::CodegenDiagnostics Diags;
  std::shared_ptr<llvm2c::ClangTypeResult> CTR;
  // SAContext 必须在 CTR/defineDecls 之后构造；它内部持有引用型成员，
  // 用 unique_ptr 延后构造，避免 std::optional 的构造顺序问题。
  std::unique_ptr<llvm2c::SAContext> SCtx;
  std::unique_ptr<llvm2c::ExprBuilder> EB;
  llvm::Function *Func = nullptr;

  HType *Top56Ty = nullptr;  // -> char[7]
  HType *Top24Ty = nullptr;  // -> char[3]
  HType *CharPtrTy = nullptr; // -> char*
  HType *U64Ty = nullptr;    // -> unsigned long

  Fixture() {
    Module.setDataLayout("e-p:64:64");
    Result->HTCtx = HTCtx;
    Top56Ty = HTCtx->getTopType(false, 56);
    Top24Ty = HTCtx->getTopType(false, 24);
    CharPtrTy = HTCtx->getPointerType(false, 64, HTCtx->getChar());
    U64Ty = HTCtx->getIntegerType(false, 64, /*IsUnsigned=*/true);

    auto *I56 = llvm::Type::getIntNTy(LLVMCtx, 56);
    auto *FTy = llvm::FunctionType::get(I56, {I56}, /*isVarArg=*/false);
    Func = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                  "dummy", Module);
    (void)llvm::BasicBlock::Create(LLVMCtx, "entry", Func);

    CTR = std::make_shared<llvm2c::ClangTypeResult>(Result, AM);
    CTR->defineDecls();

    llvm2c::Options Opts;
    SCtx = std::make_unique<llvm2c::SAContext>(Module, MAM, AM, Opts, CTR,
                                               Diags);
    EB = std::make_unique<llvm2c::ExprBuilder>(*SCtx, clangCtx(),
                                               SCtx->getTypeBuilder());
  }

  clang::ASTContext &clangCtx() { return AM->getASTContext(); }
  llvm2c::TypeBuilder &TB() { return SCtx->getTypeBuilder(); }

  void setType(llvm::Value *V, HType *Ty) {
    Result->ValueTypesLower[V] = Ty;
    Result->ValueTypesUpper[V] = Ty;
  }

  // 在函数里造一条指定 opcode 的 IR 指令作为 handleBinary 的 Result，
  // 并把它的恢复类型设为 Ty。操作数用字面常量（真实场景里 fortune 的
  // 操作数也是 i24/i56 常量与已转成 char* 的中间结果）。
  llvm::BinaryOperator *makeInstr(llvm::Instruction::BinaryOps Op,
                                  unsigned BitWidth, HType *Ty) {
    auto *IntTy = llvm::Type::getIntNTy(LLVMCtx, BitWidth);
    auto *Entry = &Func->getEntryBlock();
    // 用 BinaryOperator::Create 而非 IRBuilder：后者会把两个常量操作数
    // 折叠成常量表达式，这里需要的恰恰是一个不折叠的 BinaryOperator
    // 作为 handleBinary 的 Result 用途对象。
    llvm::Value *LHS = llvm::ConstantInt::get(IntTy, 0x1234);
    llvm::Value *RHS = llvm::ConstantInt::get(IntTy, 8);
    if (Op == llvm::Instruction::LShr || Op == llvm::Instruction::Shl) {
      RHS = llvm::ConstantInt::get(IntTy, 24);
    }
    auto *BO = llvm::BinaryOperator::Create(Op, LHS, RHS, "dummy", Entry);
    setType(BO, Ty);
    return BO;
  }

  // 剥掉结果外层的 CStyleCast（转回 ExpectedTy 的那层），返回内层二元运算。
  clang::BinaryOperator *innerBinOp(clang::Expr *E) {
    clang::Expr *Cur = E;
    while (true) {
      if (auto *Paren = llvm::dyn_cast<clang::ParenExpr>(Cur)) {
        Cur = Paren->getSubExpr();
      } else if (auto *Cast = llvm::dyn_cast<clang::CastExpr>(Cur)) {
        Cur = Cast->getSubExpr();
      } else {
        break;
      }
    }
    return llvm::dyn_cast<clang::BinaryOperator>(Cur);
  }

  bool isIntegerTy(clang::QualType QT) {
    return !QT.isNull() &&
           (QT->isIntegralOrEnumerationType() || QT->isBooleanType());
  }
};

int Passed = 0;
void check(const char *What, bool Cond) {
  expect(What, Cond);
  ++Passed;
}

void checkOp(Fixture &F, const char *What, llvm::Instruction::BinaryOps Op,
             clang::BinaryOperatorKind ClangOp, unsigned BitWidth, HType *Ty,
             bool ResultShouldDecayToPtr) {
  auto *Inst = F.makeInstr(Op, BitWidth, Ty);
  auto *IntTy = llvm::Type::getIntNTy(F.LLVMCtx, BitWidth);
  llvm::Value *L = llvm::ConstantInt::get(IntTy, 0x1234);
  llvm::Value *R = llvm::ConstantInt::get(IntTy, 8);
  if (Op == llvm::Instruction::LShr || Op == llvm::Instruction::Shl) {
    R = llvm::ConstantInt::get(IntTy, 24);
  }
  clang::Expr *E = llvm2c::handleBinary(F.clangCtx(), *F.EB, F.TB(), Op, *Inst,
                                       L, R, nullptr);
  expect(What, E != nullptr);
  auto *Bin = F.innerBinOp(E);
  if (Bin == nullptr) {
    llvm::errs() << What << ": unexpected result expr type "
                 << E->getType().getAsString() << "\n";
    E->dump();
  }
  expect(What, Bin != nullptr);
  check(What, Bin->getOpcode() == ClangOp);
  // 核心断言：操作数必须是整型，绝不能是 char* / char[N]。
  check(What, F.isIntegerTy(Bin->getLHS()->getType()));
  check(What, F.isIntegerTy(Bin->getRHS()->getType()));
  check(What, Bin->getType()->isIntegralOrEnumerationType());
  if (ResultShouldDecayToPtr) {
    // 结果应转回 ExpectedTy：数组衰变到 char*、指针保持 char*。
    check(What, E->getType()->isPointerType());
  } else {
    check(What, F.isIntegerTy(E->getType()));
  }
}

} // namespace

int main() {
  Fixture F;

  // 先确认夹具的恢复类型确实降级成 fortune 里的问题形状。
  {
    auto *Probe = F.makeInstr(llvm::Instruction::And, 56, F.Top56Ty);
    auto QT = F.TB().getType(Probe);
    check("top:56 lowers to char[7] array", QT->isArrayType());
    auto *Probe24 = F.makeInstr(llvm::Instruction::And, 24, F.Top24Ty);
    check("top:24 lowers to char[3] array",
          F.TB().getType(Probe24)->isArrayType());
  }

  // 数组结果（char[7]）：位运算 / 移位 / 乘除 / 双操作数加法。
  checkOp(F, "char[7] & ", llvm::Instruction::And, clang::BO_And, 56,
          F.Top56Ty, /*ResultShouldDecayToPtr=*/true);
  checkOp(F, "char[7] | ", llvm::Instruction::Or, clang::BO_Or, 56,
          F.Top56Ty, true);
  checkOp(F, "char[7] ^ ", llvm::Instruction::Xor, clang::BO_Xor, 56,
          F.Top56Ty, true);
  checkOp(F, "char[7] >> (lshr)", llvm::Instruction::LShr, clang::BO_Shr, 56,
          F.Top56Ty, true);
  checkOp(F, "char[7] << ", llvm::Instruction::Shl, clang::BO_Shl, 56,
          F.Top56Ty, true);
  checkOp(F, "char[7] * ", llvm::Instruction::Mul, clang::BO_Mul, 56,
          F.Top56Ty, true);
  checkOp(F, "char[7] udiv", llvm::Instruction::UDiv, clang::BO_Div, 56,
          F.Top56Ty, true);
  checkOp(F, "char[7] urem", llvm::Instruction::URem, clang::BO_Rem, 56,
          F.Top56Ty, true);
  checkOp(F, "char[7] + char[7] operated as integers",
          llvm::Instruction::Add, clang::BO_Add, 56, F.Top56Ty, true);
  checkOp(F, "char[3] & ", llvm::Instruction::And, clang::BO_And, 24,
          F.Top24Ty, true);
  checkOp(F, "char[3] >> (lshr)", llvm::Instruction::LShr, clang::BO_Shr, 24,
          F.Top24Ty, true);

  // 指针结果（char*）：原有分支，保持整型运算 + 结果转回 char*。
  checkOp(F, "char* & ", llvm::Instruction::And, clang::BO_And, 56,
          F.CharPtrTy, true);
  checkOp(F, "char* >> (lshr)", llvm::Instruction::LShr, clang::BO_Shr, 56,
          F.CharPtrTy, true);

  // 整数结果（对照组）：不变，结果就是整型。
  checkOp(F, "u64 & ", llvm::Instruction::And, clang::BO_And, 64, F.U64Ty,
          false);

  llvm::errs() << "binary-pointer-arith-test: " << Passed << " checks passed\n";
  return 0;
}
