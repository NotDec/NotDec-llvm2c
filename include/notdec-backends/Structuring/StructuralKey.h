#ifndef NOTDEC_BACKENDS_STRUCTURING_STRUCTURALKEY_H
#define NOTDEC_BACKENDS_STRUCTURING_STRUCTURALKEY_H

#include <cstdint>
#include <map>
#include <set>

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
  std::size_t size() const { return Keys.size(); }

private:
  std::uint64_t compute(const llvm::Value *V, unsigned Depth);

  std::map<const llvm::Value *, std::uint64_t> Keys;
  std::set<const llvm::Value *> InProgress;
};

std::uint64_t structuralKey(const llvm::Value *V);

} // namespace notdec::backend::structuring

#endif
