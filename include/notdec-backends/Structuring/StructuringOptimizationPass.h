#ifndef NOTDEC_BACKENDS_STRUCTURING_STRUCTURINGOPTIMIZATIONPASS_H
#define NOTDEC_BACKENDS_STRUCTURING_STRUCTURINGOPTIMIZATIONPASS_H

#include "notdec-backends/Structuring/StructuringEvaluator.h"

#include <cstddef>
#include <vector>

namespace notdec::backend::structuring {

// Angr-style wrapper for SAILR deoptimization passes. Concrete passes only
// rewrite a StructuredCFG candidate; this wrapper owns the expensive checks:
// initial structuring, goto guards, fixed-point retries, rollback, and relative
// quality comparison. It is shared by C and Solidity because it only depends on
// the common structuring graph/tree types.
struct StructuringOptimizationOptions {
  bool RequireStructurableGraph = true;
  bool PreventNewGotos = true;
  bool StrictlyLessGotos = false;
  bool RecoverStructureFails = true;
  bool MustImproveRelativeQuality = true;
  bool RequireGotos = true;
  // Disable only for cheap local passes that can decide "no change" without
  // looking at structuring output. Accepted rewrites still get both evaluations.
  bool EvaluateInputBeforeRun = true;
  std::size_t MaxOptIters = 1;
  // Some passes are only meant for small CFG cleanup. A zero value keeps the
  // pass enabled for every graph; a non-zero value skips before evaluation.
  std::size_t MaxInputBlocks = 0;
  std::vector<StructuringEdge> EdgesToRemove;
};

struct StructuringOptimizationResult {
  bool Succeeded = false;
  bool Changed = false;
  StructuredCFG Output;
  StructuringEvaluation Evaluation;
};

class StructuringOptimizationPass {
public:
  explicit StructuringOptimizationPass(StructuringOptimizationOptions Options =
                                           StructuringOptimizationOptions())
      : Options(Options) {}
  virtual ~StructuringOptimizationPass() = default;

  virtual const char *name() const = 0;

  StructuringOptimizationResult analyze(const StructuredCFG &Cfg,
                                        RegionStructurer &Structurer);

protected:
  virtual bool runOnGraph(StructuredCFG &Graph,
                          const StructuringEvaluation &Current) = 0;
  // Called once at the start of analyze() so a pass can reset per-function
  // clone budgets and rejected-candidate bookkeeping.
  virtual void beginAnalyze(const StructuredCFG &Cfg) { (void)Cfg; }
  // The active structurer lets a bounded pass evaluate a candidate CFG and
  // roll back a rewrite that does not strictly reduce the goto count.
  RegionStructurer *activeStructurer() const { return ActiveStructurer; }
  // Angr lets a pass override _get_new_gotos() after a successful trial. Future
  // SAILR deoptimization passes need this to ignore gotos they deliberately
  // leave for a later pass while still using the shared safety checks.
  virtual GotoManager getNewGotos(const StructuredCFG &Cfg,
                                  const StructuringEvaluation &Initial,
                                  const StructuringEvaluation &Current) const;

private:
  bool needsInitialEvaluation() const;
  bool acceptsFinalEvaluation(const StructuredCFG &Cfg,
                              const StructuringEvaluation &Initial,
                              const StructuringEvaluation &Current) const;

  StructuringOptimizationOptions Options;
  RegionStructurer *ActiveStructurer = nullptr;
};

} // namespace notdec::backend::structuring

#endif
