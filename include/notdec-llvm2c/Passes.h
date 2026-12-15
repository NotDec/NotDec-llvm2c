#ifndef NOTDEC_LLVMC_PASSES_H
#define NOTDEC_LLVMC_PASSES_H

// C 后端的 IR 预处理 pass：SSA 降级、CFG 清理、返回块复制、GEP 规范化。
//
// 从 Utils.h 拆出来的：这些是"改 IR"的 pass，和 Utils.h 里的表达式/优先级
// 工具没有关系。实现在 lib/notdec-llvm2c/Passes.cpp。

#include <functional>
#include <utility>

#include <llvm/IR/Function.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/PassManager.h>

namespace notdec::llvm2c {

// ===============
// Pass
// ===============

// merge into single predecessor
// eliminate empty block with only one successor.
struct AdjustCFGPass : llvm::PassInfoMixin<AdjustCFGPass> {
  // Main entry point, takes IR unit to run the pass on (&F) and the
  // corresponding  pass manager (to be queried if need be)
  llvm::PreservedAnalyses run(llvm::Function &F,
                              llvm::FunctionAnalysisManager &);

  // Without isRequired returning true, this pass will be skipped for functions
  // decorated with the optnone LLVM attribute. Note that clang -O0 decorates
  // all functions with optnone.
  static bool isRequired() { return true; }
};

// match phi ret pattern and duplicate return block.
struct RetDupPass : llvm::PassInfoMixin<RetDupPass> {
  llvm::PreservedAnalyses run(llvm::Function &F,
                              llvm::FunctionAnalysisManager &);

  static bool isRequired() { return true; }
};

// Duplicate small multi-predecessor cold exit blocks into each predecessor so
// the PHIs in those blocks disappear before SSA demotion.
struct ColdTailDupPass : llvm::PassInfoMixin<ColdTailDupPass> {
  llvm::PreservedAnalyses run(llvm::Function &F,
                              llvm::FunctionAnalysisManager &);

  static bool isRequired() { return true; }
};

using PhiCoalesceFn =
    std::function<bool(const llvm::PHINode *, const llvm::PHINode *)>;

// Demote phi to stack like Reg2mem pass. The difference is not demoting values
// that escape the basic block, but only demote phis.
struct DemotePhiPass : llvm::PassInfoMixin<DemotePhiPass> {
  PhiCoalesceFn CanCoalesce;

  explicit DemotePhiPass(PhiCoalesceFn CanCoalesce = nullptr)
      : CanCoalesce(std::move(CanCoalesce)) {}

  llvm::PreservedAnalyses run(llvm::Function &F,
                              llvm::FunctionAnalysisManager &);

  static bool isRequired() { return true; }
};

// 把"后端没法按结构形式解释"的 GEP 改写成 `gep i8, ptr %base, i64 %off`。
//
// 设计原因：C 后端有两种 GEP 表达——按结构/数组访问（p->field、p[i]）和按
// 字节偏移（(char*)p + off）。前者可读但要求恢复类型与 IR 类型形状一致，后者
// 永远正确但不可读。IR 层的 GEP 形态本身就分这两类：结构体字段访问、数组元素
// 访问可以保留；标量/向量/指针元素、多级混合索引在 IR 层就表达不了"可读访问"，
// 提前折叠成字节偏移可以让后端只剩三种情况，也避免恢复类型参与步长计算。
//
// 保留形式：`gep T, ptr %p, i64 0, i64 <const>`（T 为 struct）和
// `gep T, ptr %p, i64 0, i64 %i`（T 为数组）。
struct CanonicalizeGEPPass : llvm::PassInfoMixin<CanonicalizeGEPPass> {
  llvm::PreservedAnalyses run(llvm::Function &F,
                              llvm::FunctionAnalysisManager &);

  static bool isRequired() { return true; }
};

// Run the C backend's IR preparation passes: CFG cleanup, return/cold-tail
// duplication, PHI-web demotion and a final CFG cleanup.
void demoteSSA(llvm::Module &M, llvm::ModuleAnalysisManager &MAM,
               PhiCoalesceFn CanCoalesce);

// Keep a defaulted entry point without making two-argument calls ambiguous
// with Interface.h's legacy `demoteSSA(M, MAM)` declaration.
template <typename Fn = PhiCoalesceFn>
inline void demoteSSA(llvm::Module &M, llvm::ModuleAnalysisManager &MAM,
                      Fn &&CanCoalesce = nullptr) {
  demoteSSA(M, MAM, PhiCoalesceFn(std::forward<Fn>(CanCoalesce)));
}

} // namespace notdec::llvm2c

#endif
