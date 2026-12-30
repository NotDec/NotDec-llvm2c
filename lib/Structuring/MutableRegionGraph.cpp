#include "notdec-backends/Structuring/MutableRegionGraph.h"

#include <llvm/ADT/DenseSet.h>
#include <llvm/ADT/GraphTraits.h>
#include <llvm/Support/GenericDomTree.h>
#include <llvm/Support/GenericDomTreeConstruction.h>
#include <llvm/Support/raw_ostream.h>

#include <algorithm>
#include <functional>
#include <map>
#include <set>

namespace notdec::backend::structuring {
namespace detail {

struct DomOverlayGraph;

// LLVM's generic dominator tree works on pointer nodes with a parent graph.
// Keep this adapter local so MutableRegionGraph can stay ID-based.
struct DomOverlayNode {
  GraphNodeId Id = InvalidGraphNodeId;
  DomOverlayGraph *Parent = nullptr;
  std::vector<DomOverlayNode *> Preds;
  std::vector<DomOverlayNode *> Succs;

  DomOverlayGraph *getParent() const { return Parent; }
  bool isSyntheticRoot() const { return Id == InvalidGraphNodeId; }
  void printAsOperand(llvm::raw_ostream &OS, bool) const {
    if (isSyntheticRoot()) {
      OS << "synthetic-root";
      return;
    }
    OS << "node-" << Id;
  }
};

struct DomOverlayGraph {
  std::vector<DomOverlayNode> Nodes;
  std::vector<DomOverlayNode *> NodePtrs;
  std::map<GraphNodeId, DomOverlayNode *> ById;
  DomOverlayNode *Entry = nullptr;
  DomOverlayNode *Exit = nullptr;
  DomOverlayNode *SyntheticRoot = nullptr;

  size_t size() const { return NodePtrs.size(); }
};

} // namespace detail
} // namespace notdec::backend::structuring

namespace llvm {

template <>
struct GraphTraits<notdec::backend::structuring::detail::DomOverlayNode *> {
  using NodeRef = notdec::backend::structuring::detail::DomOverlayNode *;
  using ChildIteratorType = std::vector<NodeRef>::const_iterator;

  static NodeRef getEntryNode(NodeRef N) { return N; }
  static ChildIteratorType child_begin(NodeRef N) { return N->Succs.begin(); }
  static ChildIteratorType child_end(NodeRef N) { return N->Succs.end(); }
};

template <>
struct GraphTraits<
    Inverse<notdec::backend::structuring::detail::DomOverlayNode *>> {
  using NodeRef = notdec::backend::structuring::detail::DomOverlayNode *;
  using ChildIteratorType = std::vector<NodeRef>::const_iterator;

  static NodeRef getEntryNode(Inverse<NodeRef> G) { return G.Graph; }
  static ChildIteratorType child_begin(NodeRef N) { return N->Preds.begin(); }
  static ChildIteratorType child_end(NodeRef N) { return N->Preds.end(); }
};

template <>
struct GraphTraits<notdec::backend::structuring::detail::DomOverlayGraph *>
    : public GraphTraits<
          notdec::backend::structuring::detail::DomOverlayNode *> {
  using NodeRef = notdec::backend::structuring::detail::DomOverlayNode *;
  using nodes_iterator = std::vector<NodeRef>::const_iterator;

  static NodeRef
  getEntryNode(notdec::backend::structuring::detail::DomOverlayGraph *G) {
    return G->Entry;
  }
  static nodes_iterator
  nodes_begin(notdec::backend::structuring::detail::DomOverlayGraph *G) {
    return G->NodePtrs.begin();
  }
  static nodes_iterator
  nodes_end(notdec::backend::structuring::detail::DomOverlayGraph *G) {
    return G->NodePtrs.end();
  }
  static unsigned
  size(notdec::backend::structuring::detail::DomOverlayGraph *G) {
    return static_cast<unsigned>(G->size());
  }
};

template <>
struct GraphTraits<
    Inverse<notdec::backend::structuring::detail::DomOverlayGraph *>>
    : public GraphTraits<
          Inverse<notdec::backend::structuring::detail::DomOverlayNode *>> {
  using NodeRef = notdec::backend::structuring::detail::DomOverlayNode *;
  using nodes_iterator = std::vector<NodeRef>::const_iterator;

  static NodeRef getEntryNode(
      Inverse<notdec::backend::structuring::detail::DomOverlayGraph *> G) {
    return G.Graph->Exit;
  }
  static nodes_iterator nodes_begin(
      Inverse<notdec::backend::structuring::detail::DomOverlayGraph *> G) {
    return G.Graph->NodePtrs.begin();
  }
  static nodes_iterator nodes_end(
      Inverse<notdec::backend::structuring::detail::DomOverlayGraph *> G) {
    return G.Graph->NodePtrs.end();
  }
};

} // namespace llvm

namespace notdec::backend::structuring {

static bool contains(const std::vector<GraphNodeId> &Values, GraphNodeId Id) {
  return std::find(Values.begin(), Values.end(), Id) != Values.end();
}

static bool contains(const std::set<GraphNodeId> &Values, GraphNodeId Id) {
  return Values.find(Id) != Values.end();
}

static std::set<GraphNodeId> toSet(const std::vector<GraphNodeId> &Values) {
  return {Values.begin(), Values.end()};
}

static void appendUniqueBlock(std::vector<BlockId> &Values, BlockId Id) {
  if (std::find(Values.begin(), Values.end(), Id) == Values.end()) {
    Values.push_back(Id);
  }
}

static void appendUniqueNodeKey(std::vector<OverlayNodeKey> &Values,
                                const OverlayNodeKey &Id) {
  if (std::find(Values.begin(), Values.end(), Id) == Values.end()) {
    Values.push_back(Id);
  }
}

static bool containsBlock(const std::vector<BlockId> &Values, BlockId Id) {
  return std::find(Values.begin(), Values.end(), Id) != Values.end();
}

static void appendUniqueNode(std::vector<detail::DomOverlayNode *> &Values,
                             detail::DomOverlayNode *Node) {
  if (std::find(Values.begin(), Values.end(), Node) == Values.end()) {
    Values.push_back(Node);
  }
}

static GraphNodeId firstWithoutActivePred(const MutableRegionGraph &Graph,
                                          const std::vector<GraphNodeId> &Ids) {
  for (GraphNodeId Id : Ids) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    if (Node == nullptr || Node->ExternalPlaceholder) {
      continue;
    }
    bool HasActivePred = false;
    for (GraphNodeId Pred : Node->Preds) {
      if (contains(Ids, Pred)) {
        HasActivePred = true;
        break;
      }
    }
    if (!HasActivePred) {
      return Id;
    }
  }
  return InvalidGraphNodeId;
}

static GraphNodeId firstWithoutActiveSucc(const MutableRegionGraph &Graph,
                                          const std::vector<GraphNodeId> &Ids) {
  for (GraphNodeId Id : Ids) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    bool HasActiveSucc = false;
    for (GraphNodeId Succ : Node->Succs) {
      if (contains(Ids, Succ)) {
        HasActiveSucc = true;
        break;
      }
    }
    if (!HasActiveSucc) {
      return Id;
    }
  }
  return Ids.empty() ? InvalidGraphNodeId : Ids.back();
}

static void dfsOrder(const MutableRegionGraph &Graph,
                     const std::set<GraphNodeId> &Active, GraphNodeId Id,
                     std::set<GraphNodeId> &Visited,
                     std::set<GraphNodeId> &InStack,
                     std::vector<GraphNodeId> &Order,
                     std::vector<VirtualEdge> &DroppedEdges) {
  if (!contains(Active, Id) || !Visited.insert(Id).second) {
    return;
  }
  InStack.insert(Id);
  const MutableRegionNode *Node = Graph.getNode(Id);
  std::vector<GraphNodeId> Succs = Node->Succs;
  std::sort(Succs.begin(), Succs.end());
  for (GraphNodeId Succ : Succs) {
    if (!contains(Active, Succ)) {
      continue;
    }
    if (contains(InStack, Succ)) {
      const MutableRegionNode *SuccNode = Graph.getNode(Succ);
      BlockId FromBlock =
          Node->Blocks.empty() ? InvalidBlockId : Node->Blocks.back();
      BlockId ToBlock = (SuccNode == nullptr || SuccNode->Blocks.empty())
                            ? InvalidBlockId
                            : SuccNode->Blocks.front();
      DroppedEdges.push_back(
          {Id, Succ, FromBlock, ToBlock, VirtualEdgeKind::Goto});
      continue;
    }
    dfsOrder(Graph, Active, Succ, Visited, InStack, Order, DroppedEdges);
  }
  InStack.erase(Id);
  Order.push_back(Id);
}

static detail::DomOverlayGraph
buildDomOverlay(const MutableRegionGraph &Graph,
                const std::vector<GraphNodeId> &Ids, GraphNodeId Entry,
                GraphNodeId Exit) {
  detail::DomOverlayGraph Overlay;
  Overlay.Nodes.resize(Ids.size() + 1);
  Overlay.SyntheticRoot = &Overlay.Nodes.front();
  Overlay.SyntheticRoot->Parent = &Overlay;
  Overlay.NodePtrs.push_back(Overlay.SyntheticRoot);

  for (unsigned Index = 0; Index < Ids.size(); ++Index) {
    detail::DomOverlayNode *Node = &Overlay.Nodes[Index + 1];
    Node->Id = Ids[Index];
    Node->Parent = &Overlay;
    Overlay.ById[Node->Id] = Node;
    Overlay.NodePtrs.push_back(Node);
  }

  Overlay.Entry = Overlay.ById[Entry];
  Overlay.Exit = Overlay.ById[Exit];
  if (Overlay.Entry == nullptr) {
    Overlay.Entry = Overlay.SyntheticRoot;
  }
  if (Overlay.Exit == nullptr) {
    Overlay.Exit = Overlay.Entry;
  }

  std::set<GraphNodeId> Active = toSet(Ids);
  for (GraphNodeId Id : Ids) {
    const MutableRegionNode *GraphNode = Graph.getNode(Id);
    detail::DomOverlayNode *From = Overlay.ById[Id];
    if (GraphNode == nullptr || From == nullptr) {
      continue;
    }
    for (GraphNodeId SuccId : GraphNode->Succs) {
      if (!contains(Active, SuccId)) {
        continue;
      }
      detail::DomOverlayNode *To = Overlay.ById[SuccId];
      appendUniqueNode(From->Succs, To);
      appendUniqueNode(To->Preds, From);
    }
  }

  for (GraphNodeId Id : Ids) {
    detail::DomOverlayNode *Node = Overlay.ById[Id];
    const MutableRegionNode *GraphNode = Graph.getNode(Id);
    if (Node != nullptr && GraphNode != nullptr &&
        !GraphNode->ExternalPlaceholder && Node->Preds.empty()) {
      appendUniqueNode(Overlay.SyntheticRoot->Succs, Node);
      appendUniqueNode(Node->Preds, Overlay.SyntheticRoot);
    }
  }
  if (Overlay.Entry != nullptr && Overlay.Entry != Overlay.SyntheticRoot) {
    bool EntryLinkedToRoot = false;
    for (detail::DomOverlayNode *Pred : Overlay.Entry->Preds) {
      if (Pred == Overlay.SyntheticRoot) {
        EntryLinkedToRoot = true;
        break;
      }
    }
    if (!EntryLinkedToRoot) {
      appendUniqueNode(Overlay.SyntheticRoot->Succs, Overlay.Entry);
      appendUniqueNode(Overlay.Entry->Preds, Overlay.SyntheticRoot);
    }
  }
  Overlay.Entry = Overlay.SyntheticRoot;
  return Overlay;
}

using DomOverlayTree =
    llvm::DominatorTreeBase<detail::DomOverlayNode, /*IsPostDom=*/false>;
using PostDomOverlayTree =
    llvm::DominatorTreeBase<detail::DomOverlayNode, /*IsPostDom=*/true>;

template <bool IsPostDom>
static GraphNodeId immediateNodeId(
    const llvm::DominatorTreeBase<detail::DomOverlayNode, IsPostDom> &Tree,
    detail::DomOverlayNode *Node) {
  auto *TreeNode = Tree.getNode(Node);
  if (TreeNode == nullptr || TreeNode->getIDom() == nullptr) {
    return InvalidGraphNodeId;
  }

  detail::DomOverlayNode *IDom = TreeNode->getIDom()->getBlock();
  if (IDom == nullptr || IDom->isSyntheticRoot()) {
    return InvalidGraphNodeId;
  }
  return IDom->Id;
}

static void fillDomAnalysis(MutableRegionGraphAnalysis &Result,
                            detail::DomOverlayGraph &Overlay) {
  DomOverlayTree DomTree;
  PostDomOverlayTree PostDomTree;
  DomTree.recalculate(Overlay);
  PostDomTree.recalculate(Overlay);

  for (detail::DomOverlayNode *Node : Overlay.NodePtrs) {
    if (Node->isSyntheticRoot()) {
      continue;
    }
    Result.Dominators[Node->Id];
    Result.PostDominators[Node->Id];
    Result.ImmediateDominators[Node->Id] = immediateNodeId(DomTree, Node);
    Result.ImmediatePostDominators[Node->Id] =
        immediateNodeId(PostDomTree, Node);
  }

  for (detail::DomOverlayNode *Node : Overlay.NodePtrs) {
    if (Node->isSyntheticRoot()) {
      continue;
    }
    if (DomTree.isReachableFromEntry(Node)) {
      for (detail::DomOverlayNode *Candidate : Overlay.NodePtrs) {
        if (Candidate->isSyntheticRoot()) {
          continue;
        }
        if (DomTree.dominates(Candidate, Node)) {
          Result.Dominators[Node->Id].insert(Candidate->Id);
        }
      }
    }
    if (PostDomTree.isReachableFromEntry(PostDomTree.getNode(Node))) {
      for (detail::DomOverlayNode *Candidate : Overlay.NodePtrs) {
        if (Candidate->isSyntheticRoot()) {
          continue;
        }
        if (PostDomTree.dominates(Candidate, Node)) {
          Result.PostDominators[Node->Id].insert(Candidate->Id);
        }
      }
    }
  }
}

bool MutableRegionGraphAnalysis::dominates(GraphNodeId Dominator,
                                           GraphNodeId Node) const {
  auto It = Dominators.find(Node);
  return It != Dominators.end() && contains(It->second, Dominator);
}

bool MutableRegionGraphAnalysis::postDominates(GraphNodeId Dominator,
                                               GraphNodeId Node) const {
  auto It = PostDominators.find(Node);
  return It != PostDominators.end() && contains(It->second, Dominator);
}

GraphNodeId
MutableRegionGraphAnalysis::immediateDominator(GraphNodeId Node) const {
  auto It = ImmediateDominators.find(Node);
  return It == ImmediateDominators.end() ? InvalidGraphNodeId : It->second;
}

GraphNodeId
MutableRegionGraphAnalysis::immediatePostDominator(GraphNodeId Node) const {
  auto It = ImmediatePostDominators.find(Node);
  return It == ImmediatePostDominators.end() ? InvalidGraphNodeId : It->second;
}

bool MutableRegionNode::hasExternalSuccessor(BlockId Target) const {
  return std::find(ExternalSuccs.begin(), ExternalSuccs.end(), Target) !=
         ExternalSuccs.end();
}

GraphNodeId MutableRegionGraph::addNode(BlockId Block, NodeId StructuredRoot,
                                        bool ExternalPlaceholder) {
  MutableRegionNode Node;
  Node.Id = static_cast<GraphNodeId>(Nodes.size());
  Node.Block = Block;
  Node.TailBlock = Block;
  Node.ExternalPlaceholder = ExternalPlaceholder;
  if (Block != InvalidBlockId) {
    Node.Blocks.push_back(Block);
    Node.SourceNodes.push_back(OverlayNodeKey::block(Block));
  }
  Node.StructuredRoot = StructuredRoot;
  Nodes.push_back(std::move(Node));
  return Nodes.back().Id;
}

MutableRegionGraph MutableRegionGraph::build(const StructuredCFG &Cfg,
                                             const Region &R) {
  MutableRegionGraph Graph;
  std::map<BlockId, GraphNodeId> BlockToNode;

  for (BlockId Block : R.Blocks) {
    BlockToNode[Block] = Graph.addNode(Block);
  }

  for (BlockId Block : R.Blocks) {
    const CFGBlock *CfgBlock = Cfg.getBlock(Block);
    if (CfgBlock == nullptr) {
      continue;
    }

    GraphNodeId From = BlockToNode.at(Block);
    for (BlockId Succ : CfgBlock->Successors) {
      auto It = BlockToNode.find(Succ);
      if (It != BlockToNode.end()) {
        if (From != It->second || Succ == Block) {
          Graph.addEdge(From, It->second);
        }
      } else {
        MutableRegionNode *FromNode = Graph.getNode(From);
        if (FromNode != nullptr) {
          appendUniqueBlock(FromNode->ExternalSuccs, Succ);
        }
      }
    }
  }

  auto EntryIt = BlockToNode.find(R.Head);
  if (EntryIt != BlockToNode.end()) {
    Graph.setEntryHint(EntryIt->second);
  }
  return Graph;
}

MutableRegionGraph MutableRegionGraph::build(const StructuredCFG &Cfg,
                                             const RegionOverlay &Overlay) {
  const Region *R = Overlay.region();
  if (R == nullptr) {
    return {};
  }

  MutableRegionGraph Graph;
  std::map<BlockId, GraphNodeId> BlockToNode;
  std::map<BlockId, GraphNodeId> PlaceholderToNode;
  struct PendingSnapshotSuccessor {
    GraphNodeId From = InvalidGraphNodeId;
    BlockId Succ = InvalidBlockId;
  };
  std::vector<PendingSnapshotSuccessor> PendingSnapshotSuccs;

  auto getOrCreateExternalPlaceholder = [&](BlockId Block) {
    auto It = PlaceholderToNode.find(Block);
    if (It != PlaceholderToNode.end()) {
      return It->second;
    }
    GraphNodeId Id = Graph.addNode(Block, InvalidNodeId, true);
    PlaceholderToNode[Block] = Id;
    return Id;
  };
  OverlayManager *Manager = Overlay.manager();
  auto resolveNodeKeyBlock = [&](const OverlayNodeKey &Key) -> BlockId {
    if (Key.isBlock()) {
      return Key.Block;
    }
    if (Manager == nullptr) {
      return InvalidBlockId;
    }
    // Prefer the exact current-overlay member for structured/region keys.
    // Its representative block is not necessarily the owning region's head
    // once replaceNodes/collapseNodes produced a structured subset node.
    for (const OverlayMember &Member : Manager->members(Overlay.id())) {
      if (!(Manager->nodeKey(Member) == Key)) {
        continue;
      }
      BlockId MemberBlock = Manager->representativeBlock(Member);
      if (MemberBlock != InvalidBlockId) {
        return MemberBlock;
      }
      if (const Region *MemberRegion =
              Manager->getRegionData(Member.Region)) {
        if (!MemberRegion->Blocks.empty()) {
          return MemberRegion->Blocks.front();
        }
      }
    }
    // Stale structured keys for a collapsed region may no longer match a
    // current member; fall back to that region's head when it still exists.
    if (Key.Region != InvalidRegionId) {
      if (const Region *TargetRegion =
              Manager->getRegionData(Key.Region)) {
        return TargetRegion->Head;
      }
    }
    return InvalidBlockId;
  };

  struct StructuredSnapshotMember {
    GraphNodeId NodeId = InvalidGraphNodeId;
    const Region *ChildRegion = nullptr;
  };
  std::vector<StructuredSnapshotMember> StructuredSnapshots;
  for (const OverlayMember &Member : Manager->members(Overlay.id())) {
    if (Member.Kind == OverlayMemberKind::Block) {
      if (containsBlock(R->Blocks, Member.Block)) {
        BlockToNode[Member.Block] = Graph.addNode(Member.Block);
      }
      continue;
    }

    if (Member.Kind != OverlayMemberKind::Region &&
        Member.Kind != OverlayMemberKind::Structured) {
      continue;
    }

    const Region *ChildRegion = Manager->getRegionData(Member.Region);
    if (ChildRegion == nullptr) {
      continue;
    }

    // Parent overlay views see child regions as single members. If the child
    // was finalized, the same grouped node also carries its structured root.
    GraphNodeId NodeId = Graph.addNode(
        Manager->representativeBlock(Member),
        Member.Kind == OverlayMemberKind::Structured ? Member.StructuredRoot
                                                     : InvalidNodeId);
    MutableRegionNode *Node = Graph.getNode(NodeId);
    if (Node != nullptr) {
      Node->Blocks = ChildRegion->Blocks;
      Node->SourceNodes = {Manager->nodeKey(Member)};
      if (Member.Kind == OverlayMemberKind::Structured) {
        StructuredSnapshots.push_back({NodeId, ChildRegion});
      }
    }
    for (BlockId Block : ChildRegion->Blocks) {
      if (containsBlock(R->Blocks, Block)) {
        BlockToNode[Block] = NodeId;
      }
    }
  }

  // Snapshot successors are resolved only after every overlay member has been
  // mapped in BlockToNode, so sibling members are recognized as internal
  // targets regardless of member order.
  for (const StructuredSnapshotMember &SnapshotMember : StructuredSnapshots) {
    MutableRegionNode *Node = Graph.getNode(SnapshotMember.NodeId);
    if (Node == nullptr) {
      continue;
    }
    const Region *ChildRegion = SnapshotMember.ChildRegion;
    auto SnapshotIt = Manager->finalizedChildren(Overlay.id());
    for (const FinalizedChildRegion &Child : SnapshotIt) {
      if (Child.RegionData == nullptr ||
          Child.RegionData->Id != ChildRegion->Id) {
        continue;
      }
      std::vector<BlockId> SnapshotSuccs = Child.Snapshot.Successors;
      for (const OverlayNodeKey &SuccKey : Child.Snapshot.NodeSuccessors) {
        BlockId Resolved = resolveNodeKeyBlock(SuccKey);
        if (Resolved != InvalidBlockId) {
          appendUniqueBlock(SnapshotSuccs, Resolved);
        }
      }
      for (BlockId Succ : SnapshotSuccs) {
        if (containsBlock(ChildRegion->Blocks, Succ)) {
          continue;
        }
        // Angr's finalize() does not reconnect a child continue edge to the
        // enclosing loop head; exposing it here would add a fake parent edge.
        if (R->Kind == RegionKind::NaturalLoop && Succ == R->Head) {
          continue;
        }
        if (BlockToNode.find(Succ) == BlockToNode.end()) {
          appendUniqueBlock(Node->ExternalSuccs, Succ);
        }
        PendingSnapshotSuccs.push_back({SnapshotMember.NodeId, Succ});
      }
    }
  }

  for (BlockId Block : R->Blocks) {
    if (BlockToNode.find(Block) == BlockToNode.end()) {
      BlockToNode[Block] = Graph.addNode(Block);
    }
  }

  (void)Cfg;
  for (const OverlayViewEdge &Edge :
       Overlay.manager()->quotientEdges(Overlay.id(), /*IncludeSuccessors=*/true)) {
    GraphNodeId From = InvalidGraphNodeId;
    BlockId FromBlock = InvalidBlockId;
    if (Edge.sourcesMember()) {
      FromBlock = Overlay.manager()->representativeBlock(Edge.From);
      auto FromIt = BlockToNode.find(FromBlock);
      if (FromIt == BlockToNode.end()) {
        continue;
      }
      From = FromIt->second;
    } else {
      OverlayNodeKey SourceNode = Edge.sourceNode();
      if (!SourceNode.isBlock()) {
        continue;
      }
      FromBlock = SourceNode.Block;
      From = getOrCreateExternalPlaceholder(SourceNode.Block);
    }

    if (!Edge.targetsMember()) {
      OverlayNodeKey TargetNode = Edge.targetNode();
      BlockId TargetBlock = resolveNodeKeyBlock(TargetNode);
      if (TargetBlock == InvalidBlockId) {
        continue;
      }
      auto ToIt = BlockToNode.find(TargetBlock);
      GraphNodeId To = ToIt == BlockToNode.end()
                           ? getOrCreateExternalPlaceholder(TargetBlock)
                           : ToIt->second;
      if (Edge.sourcesMember() && ToIt == BlockToNode.end()) {
        MutableRegionNode *FromNode = Graph.getNode(From);
        if (FromNode != nullptr) {
          appendUniqueBlock(FromNode->ExternalSuccs, TargetBlock);
        }
      }
      if (From != To || TargetBlock == FromBlock) {
        Graph.addEdge(From, To);
      }
      continue;
    }

    BlockId ToBlock = Overlay.manager()->representativeBlock(Edge.To);
    auto ToIt = BlockToNode.find(ToBlock);
    if (ToIt == BlockToNode.end()) {
      continue;
    }
    if (From != ToIt->second || ToBlock == FromBlock) {
      Graph.addEdge(From, ToIt->second);
    }
  }

  for (const PendingSnapshotSuccessor &Pending : PendingSnapshotSuccs) {
    auto It = BlockToNode.find(Pending.Succ);
    GraphNodeId To = It == BlockToNode.end()
                         ? getOrCreateExternalPlaceholder(Pending.Succ)
                         : It->second;
    if (Pending.From != To) {
      Graph.addEdge(Pending.From, To);
    }
  }

  auto EntryIt = BlockToNode.find(R->Head);
  const MutableRegionNode *EntryNode =
      EntryIt == BlockToNode.end() ? nullptr : Graph.getNode(EntryIt->second);
  if (EntryNode != nullptr && !EntryNode->ExternalPlaceholder) {
    Graph.setEntryHint(EntryIt->second);
  }
  return Graph;
}

const MutableRegionNode *MutableRegionGraph::getNode(GraphNodeId Id) const {
  if (Id >= Nodes.size()) {
    return nullptr;
  }
  return &Nodes[Id];
}

MutableRegionNode *MutableRegionGraph::getNode(GraphNodeId Id) {
  if (Id >= Nodes.size()) {
    return nullptr;
  }
  return &Nodes[Id];
}

std::vector<GraphNodeId> MutableRegionGraph::activeNodes() const {
  std::vector<GraphNodeId> Result;
  for (const MutableRegionNode &Node : Nodes) {
    if (Node.Active) {
      Result.push_back(Node.Id);
    }
  }
  return Result;
}

bool MutableRegionGraph::hasCycle() const {
  std::set<GraphNodeId> Visited;
  std::set<GraphNodeId> InStack;

  std::function<bool(GraphNodeId)> Visit = [&](GraphNodeId Id) {
    if (!isActive(Id)) {
      return false;
    }
    if (contains(InStack, Id)) {
      return true;
    }
    if (!Visited.insert(Id).second) {
      return false;
    }

    InStack.insert(Id);
    const MutableRegionNode *Node = getNode(Id);
    if (Node != nullptr) {
      for (GraphNodeId Succ : Node->Succs) {
        if (Visit(Succ)) {
          return true;
        }
      }
    }
    InStack.erase(Id);
    return false;
  };

  for (GraphNodeId Id : activeNodes()) {
    if (Visit(Id)) {
      return true;
    }
  }
  return false;
}

bool MutableRegionGraph::isActive(GraphNodeId Id) const {
  const MutableRegionNode *Node = getNode(Id);
  return Node != nullptr && Node->Active;
}

bool MutableRegionGraph::hasEdge(GraphNodeId From, GraphNodeId To) const {
  const MutableRegionNode *FromNode = getNode(From);
  if (FromNode == nullptr || !FromNode->Active) {
    return false;
  }
  return contains(FromNode->Succs, To);
}

std::size_t MutableRegionGraph::checkpoint() {
  Checkpoints.push_back({Nodes, VirtualizedEdges, EntryHint});
  return Checkpoints.size() - 1;
}

void MutableRegionGraph::rollback(std::size_t Checkpoint) {
  if (Checkpoint >= Checkpoints.size()) {
    return;
  }
  const CheckpointState &State = Checkpoints[Checkpoint];
  Nodes = State.Nodes;
  VirtualizedEdges = State.VirtualizedEdges;
  EntryHint = State.EntryHint;
}

void MutableRegionGraph::commit(std::size_t Checkpoint) {
  if (Checkpoint >= Checkpoints.size()) {
    return;
  }
  Checkpoints.erase(Checkpoints.begin() + Checkpoint, Checkpoints.end());
}

void MutableRegionGraph::addEdge(GraphNodeId From, GraphNodeId To) {
  MutableRegionNode *FromNode = getNode(From);
  MutableRegionNode *ToNode = getNode(To);
  if (FromNode == nullptr || ToNode == nullptr || !FromNode->Active ||
      !ToNode->Active) {
    return;
  }

  if (!contains(FromNode->Succs, To)) {
    FromNode->Succs.push_back(To);
  }
  if (!contains(ToNode->Preds, From)) {
    ToNode->Preds.push_back(From);
  }
}

void MutableRegionGraph::removeEdge(GraphNodeId From, GraphNodeId To) {
  MutableRegionNode *FromNode = getNode(From);
  MutableRegionNode *ToNode = getNode(To);
  if (FromNode == nullptr || ToNode == nullptr) {
    return;
  }

  FromNode->Succs.erase(
      std::remove(FromNode->Succs.begin(), FromNode->Succs.end(), To),
      FromNode->Succs.end());
  ToNode->Preds.erase(
      std::remove(ToNode->Preds.begin(), ToNode->Preds.end(), From),
      ToNode->Preds.end());
}

void MutableRegionGraph::setStructuredRoot(GraphNodeId Id,
                                           NodeId StructuredRoot) {
  MutableRegionNode *Node = getNode(Id);
  if (Node != nullptr) {
    Node->StructuredRoot = StructuredRoot;
  }
}

void MutableRegionGraph::setSourceNodes(
    GraphNodeId Id, std::vector<OverlayNodeKey> SourceNodes) {
  MutableRegionNode *Node = getNode(Id);
  if (Node != nullptr) {
    Node->SourceNodes = std::move(SourceNodes);
  }
}

void MutableRegionGraph::virtualizeEdge(GraphNodeId From, GraphNodeId To,
                                        VirtualEdgeKind Kind) {
  if (!hasEdge(From, To)) {
    return;
  }
  const MutableRegionNode *FromNode = getNode(From);
  const MutableRegionNode *ToNode = getNode(To);
  BlockId FromBlock =
      (FromNode == nullptr) ? InvalidBlockId : FromNode->TailBlock;
  BlockId ToBlock = (ToNode == nullptr || ToNode->Blocks.empty())
                        ? InvalidBlockId
                        : ToNode->Blocks.front();
  removeEdge(From, To);
  VirtualizedEdges.push_back({From, To, FromBlock, ToBlock, Kind});
}

GraphNodeId
MutableRegionGraph::collapseNodes(const std::vector<GraphNodeId> &Members,
                                  BlockId RepresentativeBlock,
                                  NodeId StructuredRoot) {
  std::set<GraphNodeId> MemberSet;
  for (GraphNodeId Id : Members) {
    if (isActive(Id)) {
      MemberSet.insert(Id);
    }
  }
  if (MemberSet.empty()) {
    return InvalidGraphNodeId;
  }

  // Blocks is the collapsed node's layout order and Blocks.front() is treated
  // as its entry block by the reducers and by the final assembly.  Member ids
  // are creation order, so folding an early node into a node created later
  // (e.g. a folded terminal arm that then absorbs its continuation) would list
  // the successor's blocks first.  Put the member that nothing inside the set
  // leads to first; keep id order when that is ambiguous (self-loops,
  // diamonds, loop bodies entered from a member).
  GraphNodeId EntryMember = InvalidGraphNodeId;
  for (GraphNodeId Id : MemberSet) {
    const MutableRegionNode *Node = getNode(Id);
    if (Node == nullptr) {
      continue;
    }
    bool HasMemberPred = false;
    for (GraphNodeId Pred : Node->Preds) {
      if (MemberSet.count(Pred) != 0 && isActive(Pred)) {
        HasMemberPred = true;
        break;
      }
    }
    if (HasMemberPred) {
      continue;
    }
    if (EntryMember != InvalidGraphNodeId) {
      EntryMember = InvalidGraphNodeId;
      break;
    }
    EntryMember = Id;
  }

  std::set<GraphNodeId> Preds;
  std::set<GraphNodeId> Succs;
  std::vector<BlockId> ExternalSuccs;
  llvm::SmallDenseSet<BlockId> MergedExternalSuccSet;
  std::vector<BlockId> Blocks;
  std::vector<OverlayNodeKey> SourceNodes;
  BlockId TailBlock = InvalidBlockId;
  bool FoundOutgoingTail = false;
  bool FoundBackedgeTail = false;
  bool FoundTerminalTail = false;
  auto AppendMemberBlocks = [&](GraphNodeId Id) {
    const MutableRegionNode *Node = getNode(Id);
    if (Node != nullptr) {
      Blocks.insert(Blocks.end(), Node->Blocks.begin(), Node->Blocks.end());
    }
  };
  if (EntryMember != InvalidGraphNodeId) {
    AppendMemberBlocks(EntryMember);
  }
  for (GraphNodeId Id : MemberSet) {
    if (Id != EntryMember) {
      AppendMemberBlocks(Id);
    }
  }
  // A member can still list a successor block in ExternalSuccs after that
  // block has been absorbed into the merged node.  Decide liveness of those
  // entries against the complete merged block set rather than trusting the
  // stale per-member edge lists.
  llvm::SmallDenseSet<BlockId> BlockSet;
  for (BlockId Block : Blocks) {
    BlockSet.insert(Block);
  }
  for (GraphNodeId Id : MemberSet) {
    const MutableRegionNode *Node = getNode(Id);
    for (const OverlayNodeKey &Key : Node->SourceNodes) {
      appendUniqueNodeKey(SourceNodes, Key);
    }
    if (!FoundOutgoingTail && !FoundBackedgeTail && !FoundTerminalTail &&
        Node->TailBlock != InvalidBlockId) {
      TailBlock = Node->TailBlock;
    }
    for (GraphNodeId Pred : Node->Preds) {
      if (!MemberSet.count(Pred) && isActive(Pred)) {
        Preds.insert(Pred);
      }
    }
    bool HasBackedge = false;
    bool HasOutgoingSucc = false;
    for (GraphNodeId Succ : Node->Succs) {
      if (MemberSet.count(Succ) &&
          !Node->Blocks.empty() && Node->Blocks.front() != RepresentativeBlock &&
          Node->TailBlock != InvalidBlockId) {
        HasBackedge = true;
      }
      if (!MemberSet.count(Succ) && isActive(Succ)) {
        Succs.insert(Succ);
        HasOutgoingSucc = true;
      }
    }
    bool HasOutgoingExternalSucc = false;
    for (BlockId ExternalSucc : Node->ExternalSuccs) {
      if (BlockSet.count(ExternalSucc) != 0) {
        continue;
      }
      HasOutgoingExternalSucc = true;
      if (MergedExternalSuccSet.insert(ExternalSucc).second) {
        ExternalSuccs.push_back(ExternalSucc);
      }
    }
    if (HasBackedge && !FoundBackedgeTail && Node->TailBlock != InvalidBlockId) {
      TailBlock = Node->TailBlock;
      FoundBackedgeTail = true;
    }
    bool HasRealOutgoing = HasOutgoingSucc || HasOutgoingExternalSucc;
    if (HasRealOutgoing && !FoundBackedgeTail &&
        Node->TailBlock != InvalidBlockId) {
      TailBlock = Node->TailBlock;
      FoundOutgoingTail = true;
    }
    // Only a member that actually has no graph/external edges is a terminal
    // tail candidate.  An absorbed internal member (its successors all point
    // inside the merged node, or its stale ExternalSuccs were filtered) must
    // not overwrite a real outgoing or terminal tail.
    bool IsNoOutgoingMember =
        Node->Succs.empty() && Node->ExternalSuccs.empty();
    if (IsNoOutgoingMember && !FoundOutgoingTail && !FoundBackedgeTail &&
        Node->TailBlock != InvalidBlockId) {
      TailBlock = Node->TailBlock;
      FoundTerminalTail = true;
    }
  }

  for (GraphNodeId Id : MemberSet) {
    MutableRegionNode *Node = getNode(Id);
    Node->Active = false;
    Node->Preds.clear();
    Node->Succs.clear();
    Node->ExternalSuccs.clear();
  }

  GraphNodeId Collapsed = addNode(RepresentativeBlock, StructuredRoot);
  if (MemberSet.count(EntryHint) != 0) {
    EntryHint = Collapsed;
  }
  MutableRegionNode *CollapsedNode = getNode(Collapsed);
  CollapsedNode->Blocks = std::move(Blocks);
  CollapsedNode->SourceNodes = std::move(SourceNodes);
  CollapsedNode->TailBlock = TailBlock;
  CollapsedNode->ExternalSuccs = std::move(ExternalSuccs);
  for (GraphNodeId Pred : Preds) {
    MutableRegionNode *PredNode = getNode(Pred);
    PredNode->Succs.erase(
        std::remove_if(PredNode->Succs.begin(), PredNode->Succs.end(),
                       [&](GraphNodeId Succ) { return MemberSet.count(Succ); }),
        PredNode->Succs.end());
    addEdge(Pred, Collapsed);
  }
  for (GraphNodeId Succ : Succs) {
    MutableRegionNode *SuccNode = getNode(Succ);
    SuccNode->Preds.erase(
        std::remove_if(SuccNode->Preds.begin(), SuccNode->Preds.end(),
                       [&](GraphNodeId Pred) { return MemberSet.count(Pred); }),
        SuccNode->Preds.end());
    addEdge(Collapsed, Succ);
  }

  return Collapsed;
}

GraphNodeId MutableRegionGraph::getNodeForBlock(BlockId Block) const {
  for (const MutableRegionNode &Node : Nodes) {
    if (Node.Active && contains(Node.Blocks, Block)) {
      return Node.Id;
    }
  }
  return InvalidGraphNodeId;
}

MutableRegionGraphAnalysis MutableRegionGraph::analyze() const {
  MutableRegionGraphAnalysis Result;
  std::vector<GraphNodeId> Ids = activeNodes();
  std::sort(Ids.begin(), Ids.end());
  if (Ids.empty()) {
    return Result;
  }

  Result.Entry = firstWithoutActivePred(*this, Ids);
  if (Result.Entry == InvalidGraphNodeId) {
    // A natural loop has no node free of predecessors (the latch enters the
    // head), so the id-order fallback is arbitrary; use the region entry the
    // graph was built with.
    GraphNodeId FirstNonPlaceholder = InvalidGraphNodeId;
    for (GraphNodeId Id : Ids) {
      const MutableRegionNode *Node = getNode(Id);
      if (Node != nullptr && !Node->ExternalPlaceholder) {
        FirstNonPlaceholder = Id;
        break;
      }
    }
    if (FirstNonPlaceholder == InvalidGraphNodeId) {
      FirstNonPlaceholder = Ids.front();
    }
    Result.Entry = isActive(EntryHint) ? EntryHint : FirstNonPlaceholder;
  }
  Result.Exit = firstWithoutActiveSucc(*this, Ids);
  detail::DomOverlayGraph DomOverlay =
      buildDomOverlay(*this, Ids, Result.Entry, Result.Exit);
  fillDomAnalysis(Result, DomOverlay);

  std::set<GraphNodeId> Active = toSet(Ids);
  std::set<GraphNodeId> Visited;
  std::set<GraphNodeId> InStack;
  std::vector<GraphNodeId> PostOrder;
  dfsOrder(*this, Active, Result.Entry, Visited, InStack, PostOrder,
           Result.AcyclicDroppedEdges);
  for (GraphNodeId Id : Ids) {
    dfsOrder(*this, Active, Id, Visited, InStack, PostOrder,
             Result.AcyclicDroppedEdges);
  }
  std::reverse(PostOrder.begin(), PostOrder.end());
  for (unsigned Index = 0; Index < PostOrder.size(); ++Index) {
    Result.NodeOrder[PostOrder[Index]] = Index;
  }
  return Result;
}

} // namespace notdec::backend::structuring
