#ifndef NOTDEC_BACKENDS_STRUCTURING_MUTABLEREGIONGRAPH_H
#define NOTDEC_BACKENDS_STRUCTURING_MUTABLEREGIONGRAPH_H

#include "notdec-backends/Structuring/RegionOverlay.h"
#include "notdec-backends/Structuring/Region.h"

#include <cstddef>
#include <cstdint>
#include <limits>
#include <map>
#include <set>
#include <vector>

namespace notdec::backend::structuring {

using GraphNodeId = std::uint32_t;

constexpr GraphNodeId InvalidGraphNodeId =
    std::numeric_limits<GraphNodeId>::max();

enum class VirtualEdgeKind {
  Goto,
  Break,
  Continue,
};

struct VirtualEdge {
  GraphNodeId From = InvalidGraphNodeId;
  GraphNodeId To = InvalidGraphNodeId;
  BlockId FromBlock = InvalidBlockId;
  BlockId ToBlock = InvalidBlockId;
  VirtualEdgeKind Kind = VirtualEdgeKind::Goto;
};

// Mutable graph used inside structuring algorithms. Nodes can start as basic
// blocks and later become structured subtrees. This keeps destructive reducers
// like Phoenix out of backend-specific CFGs.
struct MutableRegionNode {
  GraphNodeId Id = InvalidGraphNodeId;
  BlockId Block = InvalidBlockId;
  BlockId TailBlock = InvalidBlockId;
  std::vector<BlockId> Blocks;
  NodeId StructuredRoot = InvalidNodeId;
  // Overlay source nodes keep the reducer graph tied back to Angr-style
  // RegionOverlay nodes. Phoenix still reduces this mutable graph today; later
  // adapter code uses these keys to mirror each reduction into OverlayManager.
  std::vector<OverlayNodeKey> SourceNodes;
  // Child-region reducers still need to see successor shape that leaves the
  // current region. We model those exits as placeholder nodes in the mutable
  // graph, but they must never be rendered as region-local statements.
  bool ExternalPlaceholder = false;
  bool Active = true;
  std::vector<GraphNodeId> Preds;
  std::vector<GraphNodeId> Succs;
  std::vector<BlockId> ExternalSuccs;
  // Zero-copy acyclic short-circuit folding (Phoenix).  When set, the node
  // represents a branch whose condition is a composed StructuredCondition tree
  // and whose true/false successor entry blocks are recorded explicitly.  The
  // original CFG blocks stay untouched so CF-GKAT can verify the rewrite.
  StructuredConditionPtr BranchCondition;
  BlockId BranchTrueTarget = InvalidBlockId;
  BlockId BranchFalseTarget = InvalidBlockId;

  bool hasExternalSuccessor(BlockId Target) const;
};

struct MutableRegionGraphAnalysis {
  GraphNodeId Entry = InvalidGraphNodeId;
  GraphNodeId Exit = InvalidGraphNodeId;
  std::vector<VirtualEdge> AcyclicDroppedEdges;
  std::map<GraphNodeId, std::set<GraphNodeId>> Dominators;
  std::map<GraphNodeId, std::set<GraphNodeId>> PostDominators;
  std::map<GraphNodeId, GraphNodeId> ImmediateDominators;
  std::map<GraphNodeId, GraphNodeId> ImmediatePostDominators;
  std::map<GraphNodeId, unsigned> NodeOrder;

  bool dominates(GraphNodeId Dominator, GraphNodeId Node) const;
  bool postDominates(GraphNodeId Dominator, GraphNodeId Node) const;
  GraphNodeId immediateDominator(GraphNodeId Node) const;
  GraphNodeId immediatePostDominator(GraphNodeId Node) const;
};

class MutableRegionGraph {
public:
  static MutableRegionGraph build(const StructuredCFG &Cfg, const Region &R);
  static MutableRegionGraph build(const StructuredCFG &Cfg,
                                  const RegionOverlay &Overlay);

  const std::vector<MutableRegionNode> &nodes() const { return Nodes; }
  const MutableRegionNode *getNode(GraphNodeId Id) const;
  MutableRegionNode *getNode(GraphNodeId Id);

  std::vector<GraphNodeId> activeNodes() const;
  bool hasCycle() const;
  bool hasEdge(GraphNodeId From, GraphNodeId To) const;
  std::size_t checkpoint();
  void rollback(std::size_t Checkpoint);
  void commit(std::size_t Checkpoint);
  void addEdge(GraphNodeId From, GraphNodeId To);
  void removeEdge(GraphNodeId From, GraphNodeId To);
  void setStructuredRoot(GraphNodeId Id, NodeId StructuredRoot);
  void setSourceNodes(GraphNodeId Id, std::vector<OverlayNodeKey> SourceNodes);
  void virtualizeEdge(GraphNodeId From, GraphNodeId To, VirtualEdgeKind Kind);

  GraphNodeId collapseNodes(const std::vector<GraphNodeId> &Members,
                            BlockId RepresentativeBlock, NodeId StructuredRoot);

  GraphNodeId getNodeForBlock(BlockId Block) const;
  // Region graphs are entered at the region's head, which in a natural loop
  // still has the latch as a predecessor.  Without the hint the dominance
  // analysis has no node without predecessors and falls back to the lowest id,
  // which is not necessarily the head.
  void setEntryHint(GraphNodeId Id) { EntryHint = Id; }
  MutableRegionGraphAnalysis analyze() const;
  const std::vector<VirtualEdge> &virtualEdges() const {
    return VirtualizedEdges;
  }

private:
  struct CheckpointState {
    std::vector<MutableRegionNode> Nodes;
    std::vector<VirtualEdge> VirtualizedEdges;
    GraphNodeId EntryHint = InvalidGraphNodeId;
  };

  GraphNodeId addNode(BlockId Block, NodeId StructuredRoot = InvalidNodeId,
                      bool ExternalPlaceholder = false);
  bool isActive(GraphNodeId Id) const;

  GraphNodeId EntryHint = InvalidGraphNodeId;
  std::vector<MutableRegionNode> Nodes;
  std::vector<VirtualEdge> VirtualizedEdges;
  std::vector<CheckpointState> Checkpoints;
};

} // namespace notdec::backend::structuring

#endif
