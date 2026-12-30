#ifndef NOTDEC_BACKENDS_STRUCTURING_SAILRDEOPTIMIZATION_H
#define NOTDEC_BACKENDS_STRUCTURING_SAILRDEOPTIMIZATION_H

#include "notdec-backends/Structuring/StructuringOptimizationPipeline.h"

#include <cstddef>
#include <set>

namespace notdec::backend::structuring {

// Shared SAILR deoptimization pass set. These passes operate only on
// StructuredCFG, so C and Solidity see the same copied/virtual block graph.
class DuplicationReverter : public StructuringOptimizationPass {
public:
  static StructuringOptimizationOptions defaultOptions();

  explicit DuplicationReverter(
      StructuringOptimizationOptions Options = defaultOptions())
      : StructuringOptimizationPass(Options) {}

  const char *name() const override { return "DuplicationReverter"; }

protected:
  bool runOnGraph(StructuredCFG &Graph,
                  const StructuringEvaluation &Current) override;
  GotoManager getNewGotos(const StructuredCFG &Cfg,
                          const StructuringEvaluation &Initial,
                          const StructuringEvaluation &Current) const override;
};

class ReturnDuplicatorLow : public StructuringOptimizationPass {
public:
  static StructuringOptimizationOptions defaultOptions();

  explicit ReturnDuplicatorLow(
      StructuringOptimizationOptions Options = defaultOptions(),
      std::size_t MaxFunctionBlocks = 1000000,
      std::size_t MaxDuplicatedStatements = 1000000,
      std::size_t MaxDuplicatedCalls = 2)
      : StructuringOptimizationPass(Options),
        MaxFunctionBlocks(MaxFunctionBlocks),
        MaxDuplicatedStatements(MaxDuplicatedStatements),
        MaxDuplicatedCalls(MaxDuplicatedCalls) {}

  const char *name() const override { return "ReturnDuplicatorLow"; }

protected:
  bool runOnGraph(StructuredCFG &Graph,
                  const StructuringEvaluation &Current) override;
  GotoManager getNewGotos(const StructuredCFG &Cfg,
                          const StructuringEvaluation &Initial,
                          const StructuringEvaluation &Current) const override;

private:
  std::size_t MaxFunctionBlocks;
  std::size_t MaxDuplicatedStatements;
  std::size_t MaxDuplicatedCalls;
};

// Narrow shared-CFG subset of Angr's return deduplication: when two private
// branch arms end with the same return payload, move that return back to a
// shared synthetic block and keep each arm's own prefix statements.
class ReturnDeduplicator : public StructuringOptimizationPass {
public:
  static StructuringOptimizationOptions defaultOptions();

  explicit ReturnDeduplicator(
      StructuringOptimizationOptions Options = defaultOptions())
      : StructuringOptimizationPass(Options) {}

  const char *name() const override { return "ReturnDeduplicator"; }

protected:
  bool runOnGraph(StructuredCFG &Graph,
                  const StructuringEvaluation &Current) override;
};

class SwitchDefaultCaseDuplicator : public StructuringOptimizationPass {
public:
  // Angr models a reused switch default as a synthetic goto block. The
  // forwarder mode keeps the older NotDec behavior available for comparison.
  enum class SharedDefaultRewriteMode {
    SyntheticGoto,
    SyntheticForwarder,
  };

  static StructuringOptimizationOptions defaultOptions();

  explicit SwitchDefaultCaseDuplicator(
      StructuringOptimizationOptions Options = defaultOptions(),
      SharedDefaultRewriteMode SharedDefaultMode =
          SharedDefaultRewriteMode::SyntheticGoto)
      : StructuringOptimizationPass(Options),
        SharedDefaultMode(SharedDefaultMode) {}

  const char *name() const override { return "SwitchDefaultCaseDuplicator"; }

protected:
  bool runOnGraph(StructuredCFG &Graph,
                  const StructuringEvaluation &Current) override;

private:
  SharedDefaultRewriteMode SharedDefaultMode;
};

class SwitchReusedEntryRewriter : public StructuringOptimizationPass {
public:
  static StructuringOptimizationOptions defaultOptions();

  explicit SwitchReusedEntryRewriter(
      StructuringOptimizationOptions Options = defaultOptions(),
      std::size_t MaxEntryReuseCount = 10,
      std::size_t MaxReusedEntries = 20)
      : StructuringOptimizationPass(Options),
        MaxEntryReuseCount(MaxEntryReuseCount),
        MaxReusedEntries(MaxReusedEntries) {}

  const char *name() const override { return "SwitchReusedEntryRewriter"; }

protected:
  bool runOnGraph(StructuredCFG &Graph,
                  const StructuringEvaluation &Current) override;

private:
  std::size_t MaxEntryReuseCount;
  std::size_t MaxReusedEntries;
};

class LoweredSwitchSimplifier : public StructuringOptimizationPass {
public:
  static StructuringOptimizationOptions defaultOptions();

  explicit LoweredSwitchSimplifier(
      StructuringOptimizationOptions Options = defaultOptions())
      : StructuringOptimizationPass(Options) {}

  const char *name() const override { return "LoweredSwitchSimplifier"; }

protected:
  bool runOnGraph(StructuredCFG &Graph,
                  const StructuringEvaluation &Current) override;
};

class CrossJumpReverter : public StructuringOptimizationPass {
public:
  static StructuringOptimizationOptions defaultOptions();

  explicit CrossJumpReverter(
      StructuringOptimizationOptions Options = defaultOptions(),
      std::size_t MaxDuplicatedStatements = 1000000,
      std::size_t MaxDuplicatedCalls = 1)
      : StructuringOptimizationPass(Options),
        MaxDuplicatedStatements(MaxDuplicatedStatements),
        MaxDuplicatedCalls(MaxDuplicatedCalls) {}

  const char *name() const override { return "CrossJumpReverter"; }

protected:
  bool runOnGraph(StructuredCFG &Graph,
                  const StructuringEvaluation &Current) override;

private:
  std::size_t MaxDuplicatedStatements;
  std::size_t MaxDuplicatedCalls;
};

// Bounded join duplication.  When a goto targets a small join block J with
// two predecessors, duplicate J for the goto predecessors (or all predecessors
// when GotoManager names an enclosing source block) so the jump edge
// disappears while the original J can still serve a fallthrough predecessor.
// J must be acyclic or a non-header join inside one innermost natural loop;
// self-loops, natural-loop headers, cross-loop joins, and joins carrying
// dephication/PHI state are rejected.  Per-function copy, statement and TODO
// budgets keep code growth bounded, and every candidate is evaluated with the
// active structurer and rolled back unless it strictly reduces the structured
// goto count.
class BoundedAcyclicJoinDuplication : public StructuringOptimizationPass {
public:
  static StructuringOptimizationOptions defaultOptions();
  // Exposed for focused negative tests: whether Join passes the structural
  // loop/dominance/dephication safety gate without running the full pass.
  static bool isJoinMergeStructurallySafe(const StructuredCFG &Cfg,
                                          BlockId Join);

  explicit BoundedAcyclicJoinDuplication(
      StructuringOptimizationOptions Options = defaultOptions(),
      std::size_t MaxFunctionBlocks = 200,
      std::size_t MaxJoinPreds = 2,
      std::size_t MaxJoinStatements = 8,
      std::size_t MaxSideEffectJoinStatements = 3,
      std::size_t MaxJoinCalls = 8,
      std::size_t MaxClonedBlocks = 8,
      std::size_t MaxClonedStatements = 40)
      : StructuringOptimizationPass(Options),
        MaxFunctionBlocks(MaxFunctionBlocks),
        MaxJoinPreds(MaxJoinPreds),
        MaxJoinStatements(MaxJoinStatements),
        MaxSideEffectJoinStatements(MaxSideEffectJoinStatements),
        MaxJoinCalls(MaxJoinCalls),
        MaxClonedBlocks(MaxClonedBlocks),
        MaxClonedStatements(MaxClonedStatements) {}

  const char *name() const override {
    return "BoundedAcyclicJoinDuplication";
  }

protected:
  bool runOnGraph(StructuredCFG &Graph,
                  const StructuringEvaluation &Current) override;
  void beginAnalyze(const StructuredCFG &Cfg) override;

private:
  std::size_t MaxFunctionBlocks;
  std::size_t MaxJoinPreds;
  std::size_t MaxJoinStatements;
  std::size_t MaxSideEffectJoinStatements;
  std::size_t MaxJoinCalls;
  std::size_t MaxClonedBlocks;
  std::size_t MaxClonedStatements;

  std::size_t ClonedBlocks = 0;
  std::size_t ClonedStatements = 0;
  std::set<BlockId> RejectedJoins;
};

struct SAILRDeoptimizationPipelineOptions {
  SwitchDefaultCaseDuplicator::SharedDefaultRewriteMode SharedDefaultMode =
      SwitchDefaultCaseDuplicator::SharedDefaultRewriteMode::SyntheticGoto;
  // Backend-specific bound for BoundedAcyclicJoinDuplication. The shared
  // default stays at 2 so C/Wasm structuring behavior is unchanged; the
  // Solidity backend opts into 3 when it constructs its SAILR structurer.
  std::size_t BoundedJoinMaxPreds = 2;
};

SAILRDeoptimizationPipelineOptions &
defaultSAILRDeoptimizationPipelineOptions();
void setDefaultSAILRDeoptimizationPipelineOptions(
    SAILRDeoptimizationPipelineOptions Options);

StructuringOptimizationPipeline buildSAILRDeoptimizationPipeline(
    SAILRDeoptimizationPipelineOptions Options =
        SAILRDeoptimizationPipelineOptions());

} // namespace notdec::backend::structuring

#endif
