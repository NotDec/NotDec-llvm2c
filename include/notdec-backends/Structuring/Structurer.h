#ifndef NOTDEC_BACKENDS_STRUCTURING_STRUCTURER_H
#define NOTDEC_BACKENDS_STRUCTURING_STRUCTURER_H

#include "notdec-backends/Structuring/StructuredCFG.h"

namespace notdec::backend::structuring {

// Common interface for control-flow structuring algorithms. Implementations
// should return a StructuredTree even for irreducible CFGs; conservative
// algorithms can fall back to explicit labels and gotos.
class Structurer {
public:
  virtual ~Structurer() = default;
  virtual StructuredTree structure(const StructuredCFG &Cfg) = 0;
  // Structure Cfg and optionally report the exact CFG the implementation
  // actually structured.  Algorithms that rewrite the CFG before building the
  // tree (for example SAILR deoptimization) override this overload so callers
  // can verify against the post-pass graph instead of the original input.
  virtual StructuredTree structure(const StructuredCFG &Cfg,
                                   StructuredCFG *OutCfg) {
    if (OutCfg != nullptr) {
      *OutCfg = Cfg;
    }
    return structure(Cfg);
  }
};

} // namespace notdec::backend::structuring

#endif
