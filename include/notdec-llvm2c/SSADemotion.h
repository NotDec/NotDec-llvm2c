#ifndef NOTDEC_LLVMC_SSADEMOTION_H
#define NOTDEC_LLVMC_SSADEMOTION_H

// 共享 SSA 降级单元：PHI 降级与高位类型结果迁移/回填。
// 独立于 clang AST / StructuralAnalysis，供 C 与 Solidity 后端共用。

#include <functional>
#include <utility>

#include <llvm/IR/Instructions.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/PassManager.h>

#include "notdec-backends/Core/HTypeResult.h"

namespace notdec::llvm2c {

using PhiCoalesceFn =
    std::function<bool(const llvm::PHINode *, const llvm::PHINode *)>;

// Run the C backend's IR preparation passes: CFG cleanup, return/cold-tail
// duplication, PHI-web demotion and a final CFG cleanup.
void demoteSSA(llvm::Module &M, llvm::ModuleAnalysisManager &MAM);
void demoteSSA(llvm::Module &M, llvm::ModuleAnalysisManager &MAM,
               PhiCoalesceFn CanCoalesce);

// Keep a defaulted entry point without making two-argument calls ambiguous
// with Interface.h's legacy `demoteSSA(M, MAM)` declaration.
template <typename Fn = PhiCoalesceFn>
inline void demoteSSA(llvm::Module &M, llvm::ModuleAnalysisManager &MAM,
                      Fn &&CanCoalesce = nullptr) {
  demoteSSA(M, MAM, PhiCoalesceFn(std::forward<Fn>(CanCoalesce)));
}

void demoteSSAFixHT(llvm::Module &M, llvm::ModuleAnalysisManager &MAM,
                    HTypeResult &HT, const char *DebugDir);

} // namespace notdec::llvm2c

#endif
