#ifndef NOTDEC_BACKENDS_STRUCTURING_REGIONSIMPLIFIER_H
#define NOTDEC_BACKENDS_STRUCTURING_REGIONSIMPLIFIER_H

#include "notdec-backends/Structuring/StructuredCFG.h"

namespace notdec::backend::structuring {

// Angr runs region_simplifiers after recursive structuring: they rewrite the
// structured tree itself and only consult the CFG for facts.  That is a
// different layer from the SAILR deoptimization passes
// (StructuringOptimizationPass), which rewrite a StructuredCFG candidate and
// re-structure it.
class RegionSimplifier {
public:
  virtual ~RegionSimplifier() = default;

  virtual const char *name() const = 0;

  // Rewrites the tree in place and reports whether anything changed.  The
  // runner owns the fixed-point loop and hands the pass a scratch copy, so a
  // rejected rewrite never reaches the committed tree.
  virtual bool simplify(StructuredCFG &Cfg, StructuredTree &Tree,
                        NodeId Root) = 0;

  // Control-flow rewrites have to prove they removed a goto before the runner
  // commits them (angr's strictly_less_gotos).  Passes that only clean the tree
  // up -- empty nodes, labels nothing jumps to -- are accepted as long as they
  // do not add a goto.
  virtual bool requiresFewerGotos() const { return true; }
};

// The chain follows angr's region_simplifier.py::_simplify() order
// (remove-empty -> goto -> if -> labels -> expr folding -> switch -> ifelse ->
// cascading ifs -> loop).  Only the passes implemented so far are registered.
// Returns true when at least one rewrite was committed.
bool runRegionSimplifiers(StructuredCFG &Cfg, StructuredTree &Tree, NodeId Root);

} // namespace notdec::backend::structuring

#endif
