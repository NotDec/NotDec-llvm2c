#ifndef NOTDEC_BACKENDS_STRUCTURING_STRUCTURALKEY_H
#define NOTDEC_BACKENDS_STRUCTURING_STRUCTURALKEY_H

#include <cstddef>
#include <cstdint>
#include <utility>

#include <llvm/ADT/DenseMap.h>
#include <llvm/ADT/SmallPtrSet.h>

namespace llvm {
class Value;
}

namespace notdec::backend::structuring {

// A structural key for a value's definition DAG: the same kind of equivalence
// the Angr deoptimization passes use when they compare decompiled IR.  SSA
// names do not participate (that is what makes two inlined copies of one
// computation compare equal), commutative integer operands are put in a
// canonical order, and operations on constants fold to their result.  The key
// is a hash, so equal keys are a strong hint rather than a proof.
class StructuralKeyCache {
public:
  std::uint64_t key(const llvm::Value *V);
  std::size_t size() const { return ExactKeys.size() + DepthKeys.size(); }

private:
  struct ExactEntry {
    std::uint64_t Hash;
    unsigned Height;
  };
  struct ComputeResult {
    std::uint64_t Hash;
    unsigned MaxRelativeDepth;
    bool HitCycle;
  };

  ComputeResult compute(const llvm::Value *V, unsigned Depth);
  bool isReachableSubgraphAcyclic(const llvm::Value *V);

  llvm::DenseMap<const llvm::Value *, ExactEntry> ExactKeys;
  llvm::DenseMap<std::pair<const llvm::Value *, unsigned>,
                 std::pair<std::uint64_t, unsigned>>
      DepthKeys;
  // 0 = unvisited, 1 = visiting, 2 = acyclic, 3 = has_cycle.
  llvm::DenseMap<const llvm::Value *, std::uint8_t> AcyclicState;
  llvm::SmallPtrSet<const llvm::Value *, 32> InProgress;
};

std::uint64_t structuralKey(const llvm::Value *V);

} // namespace notdec::backend::structuring

#endif
