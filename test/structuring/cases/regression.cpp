// P0-T1 回归：Phoenix 结构化保留嵌套控制流与虚拟化出边显式转移，
// 以及 GotoStructurer overlay 路径补齐终结符发射。

#include "structuring_analysis_test_helpers.h"
#include "notdec-backends/Structuring/CFGKATVerifier.h"

#include <set>

namespace {

class PrestructuredHeaderStructurer : public PhoenixStructurer {
public:
  NodeId PrebuiltRoot = InvalidNodeId;

protected:
  bool analyzeAcyclic(const StructuredCFG &Cfg, const RegionTree &Regions,
                      const Region &R, MutableRegionGraph &Graph,
                      StructuredTree &Tree,
                      RegionOverlay *Overlay = nullptr) const override {
    if (!Seeded && PrebuiltRoot != InvalidNodeId) {
      Seeded = true;
      GraphNodeId Id = Graph.getNodeForBlock(0);
      assert(Id != InvalidGraphNodeId);
      Graph.setStructuredRoot(Id, PrebuiltRoot);
    }
    return PhoenixStructurer::analyzeAcyclic(Cfg, Regions, R, Graph, Tree,
                                             Overlay);
  }

private:
  mutable bool Seeded = false;
};

class PreVirtualizedEdgeStructurer : public PhoenixStructurer {
public:
  PreVirtualizedEdgeStructurer(BlockId FromBlock, BlockId ToBlock)
      : FromBlock(FromBlock), ToBlock(ToBlock) {}

protected:
  bool preprocessRegionGraph(const StructuredCFG &Cfg, const Region &R,
                             MutableRegionGraph &Graph) const override {
    (void)Cfg;
    (void)R;
    GraphNodeId FromId = Graph.getNodeForBlock(FromBlock);
    GraphNodeId ToId = Graph.getNodeForBlock(ToBlock);
    if (FromId != InvalidGraphNodeId && ToId != InvalidGraphNodeId &&
        Graph.hasEdge(FromId, ToId)) {
      Graph.virtualizeEdge(FromId, ToId, VirtualEdgeKind::Goto);
      return true;
    }
    return false;
  }

private:
  BlockId FromBlock;
  BlockId ToBlock;
};

NodeId makeLoopRoot(StructuredTree &Tree, BlockId Block = 0) {
  StructuredNode Body;
  Body.Kind = StructuredNodeKind::Sequence;
  StructuredNode Loop;
  Loop.Kind = StructuredNodeKind::InfiniteLoop;
  Loop.Block = Block;
  Loop.Body = Tree.addNode(std::move(Body));
  return Tree.addNode(std::move(Loop));
}

unsigned loopKindCount(const StructuredTree &Tree, NodeId Root) {
  return treeKindCount(Tree, Root, StructuredNodeKind::While) +
         treeKindCount(Tree, Root, StructuredNodeKind::DoWhile) +
         treeKindCount(Tree, Root, StructuredNodeKind::InfiniteLoop);
}

bool isLoopNode(const StructuredTree &Tree, NodeId Id) {
  const StructuredNode *Node = Tree.getNode(Id);
  return Node != nullptr &&
         (Node->Kind == StructuredNodeKind::While ||
          Node->Kind == StructuredNodeKind::DoWhile ||
          Node->Kind == StructuredNodeKind::InfiniteLoop);
}

bool hasSyntheticExitGotoAfterLoop(const StructuredTree &Tree, NodeId Root,
                                   BlockId Target) {
  const StructuredNode *Node = Tree.getNode(Root);
  if (Node == nullptr || Node->Kind != StructuredNodeKind::Sequence ||
      Node->Children.size() != 2) {
    return false;
  }
  const StructuredNode *Exit = Tree.getNode(Node->Children.back());
  return isLoopNode(Tree, Node->Children.front()) && Exit != nullptr &&
         Exit->Kind == StructuredNodeKind::Goto &&
         Exit->IsSyntheticExitTransfer && Exit->Target == Target;
}

unsigned treeLabelCount(const StructuredTree &Tree, NodeId Id, BlockId Block) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return 0;
  }
  unsigned Count =
      Node->Kind == StructuredNodeKind::Label && Node->Block == Block ? 1 : 0;
  for (NodeId Child : Node->Children) {
    Count += treeLabelCount(Tree, Child, Block);
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    Count += treeLabelCount(Tree, Case.Body, Block);
  }
  Count += treeLabelCount(Tree, Node->Then, Block);
  Count += treeLabelCount(Tree, Node->Else, Block);
  Count += treeLabelCount(Tree, Node->Body, Block);
  Count += treeLabelCount(Tree, Node->Default, Block);
  return Count;
}

unsigned treeGotoTargetCount(const StructuredTree &Tree, NodeId Id,
                             BlockId Target) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return 0;
  }
  unsigned Count =
      Node->Kind == StructuredNodeKind::Goto && Node->Target == Target ? 1 : 0;
  for (NodeId Child : Node->Children) {
    Count += treeGotoTargetCount(Tree, Child, Target);
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    Count += treeGotoTargetCount(Tree, Case.Body, Target);
  }
  Count += treeGotoTargetCount(Tree, Node->Then, Target);
  Count += treeGotoTargetCount(Tree, Node->Else, Target);
  Count += treeGotoTargetCount(Tree, Node->Body, Target);
  Count += treeGotoTargetCount(Tree, Node->Default, Target);
  return Count;
}

const StructuredNode *findFirstNodeOfKind(const StructuredTree &Tree, NodeId Id,
                                          StructuredNodeKind Kind) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return nullptr;
  }
  if (Node->Kind == Kind) {
    return Node;
  }
  for (NodeId Child : Node->Children) {
    if (const StructuredNode *Found =
            findFirstNodeOfKind(Tree, Child, Kind)) {
      return Found;
    }
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    if (const StructuredNode *Found =
            findFirstNodeOfKind(Tree, Case.Body, Kind)) {
      return Found;
    }
  }
  for (NodeId Child : {Node->Then, Node->Else, Node->Body, Node->Default}) {
    if (const StructuredNode *Found =
            findFirstNodeOfKind(Tree, Child, Kind)) {
      return Found;
    }
  }
  return nullptr;
}

void assertNoDuplicateLabels(const StructuredTree &Tree, NodeId Root,
                             BlockId First, BlockId LastInclusive) {
  for (BlockId Block = First; Block <= LastInclusive; ++Block) {
    assert(treeLabelCount(Tree, Root, Block) <= 1);
  }
}

void collectGotoTargetsForAssert(const StructuredTree &Tree, NodeId Id,
                                 std::set<BlockId> &Targets) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return;
  }
  if (Node->Kind == StructuredNodeKind::Goto) {
    assert(Node->Target != InvalidBlockId);
    Targets.insert(Node->Target);
  }
  for (NodeId Child : Node->Children) {
    collectGotoTargetsForAssert(Tree, Child, Targets);
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    collectGotoTargetsForAssert(Tree, Case.Body, Targets);
  }
  collectGotoTargetsForAssert(Tree, Node->Then, Targets);
  collectGotoTargetsForAssert(Tree, Node->Else, Targets);
  collectGotoTargetsForAssert(Tree, Node->Body, Targets);
  collectGotoTargetsForAssert(Tree, Node->Default, Targets);
}

void assertAllGotoTargetsHaveLabels(const StructuredTree &Tree, NodeId Root) {
  assert(Root != InvalidNodeId);
  std::set<BlockId> Targets;
  collectGotoTargetsForAssert(Tree, Root, Targets);
  for (BlockId Target : Targets) {
    assert(treeLabelCount(Tree, Root, Target) >= 1);
  }
}

class BreakExitHintStructurer : public PhoenixStructurer {
public:
  using PhoenixStructurer::virtualizeOneEdge;

  BreakExitHintStructurer(GraphNodeId From, GraphNodeId To)
      : From(From), To(To) {}

protected:
  std::vector<VirtualEdge> edgeVirtualizationHints(
      const StructuredCFG &Cfg, const MutableRegionGraph &Graph,
      const MutableRegionGraphAnalysis &Analysis) const override {
    (void)Cfg;
    (void)Analysis;
    const MutableRegionNode *FromNode = Graph.getNode(From);
    const MutableRegionNode *ToNode = Graph.getNode(To);
    assert(FromNode != nullptr && ToNode != nullptr);
    return {{From, To, FromNode->TailBlock, ToNode->Blocks.front(),
             VirtualEdgeKind::Break}};
  }

private:
  GraphNodeId From;
  GraphNodeId To;
};

class InjectedRootStructurer : public PhoenixStructurer {
public:
  NodeId InjectedRoot = InvalidNodeId;

protected:
  bool analyzeAcyclic(const StructuredCFG &Cfg, const RegionTree &Regions,
                      const Region &R, MutableRegionGraph &Graph,
                      StructuredTree &Tree,
                      RegionOverlay *Overlay = nullptr) const override {
    (void)Cfg;
    (void)Regions;
    (void)R;
    (void)Tree;
    (void)Overlay;
    if (!Seeded && InjectedRoot != InvalidNodeId) {
      Seeded = true;
      GraphNodeId Id = Graph.getNodeForBlock(0);
      assert(Id != InvalidGraphNodeId);
      Graph.setStructuredRoot(Id, InjectedRoot);
    }
    return false;
  }

private:
  mutable bool Seeded = false;
};

void addLatchMergeCfgBlocks(StructuredCFG &Cfg) {
  CFGBlock Entry = block(0, {});
  Entry.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Entry));
  for (BlockId Id : {20, 40}) {
    CFGBlock Terminal = block(Id, {});
    Terminal.Terminator = TerminatorKind::Return;
    Cfg.addBlock(std::move(Terminal));
  }
}

NodeId buildLatchMergeTree(StructuredTree &Tree, bool NonEmptyOuterPrefix,
                           bool ExternalGotoToTail) {
  auto AddLabel = [&](BlockId Block) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Label;
    Node.Block = Block;
    return Tree.addNode(std::move(Node));
  };
  auto AddBasicBlock = [&](BlockId Block, bool WithStatement) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::BasicBlock;
    Node.Block = Block;
    if (WithStatement) {
      Node.Statements.push_back({77});
    }
    return Tree.addNode(std::move(Node));
  };
  auto AddGoto = [&](BlockId Target) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Goto;
    Node.Target = Target;
    return Tree.addNode(std::move(Node));
  };
  auto AddSequence = [&](std::vector<NodeId> Children) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Sequence;
    Node.Children = std::move(Children);
    return Tree.addNode(std::move(Node));
  };

  NodeId InnerPrefixLabel = AddLabel(10);
  NodeId TerminalLabel = AddLabel(40);
  StructuredNode Switch;
  Switch.Kind = StructuredNodeKind::Switch;
  Switch.Block = 3;
  Switch.Condition = PayloadRef{1};
  Switch.DefaultTarget = 6;
  Switch.Default = AddGoto(6);
  Switch.StructuredCases.push_back({PayloadRef{2}, 4, AddGoto(4)});
  NodeId SwitchId = Tree.addNode(std::move(Switch));

  NodeId TailLabel = AddLabel(6);
  NodeId TailBody = AddBasicBlock(6, false);
  NodeId TailExit = AddGoto(40);
  StructuredNode TailIf;
  TailIf.Kind = StructuredNodeKind::If;
  TailIf.Block = 6;
  TailIf.Condition = PayloadRef{3};
  TailIf.Then = TailExit;
  NodeId TailIfId = Tree.addNode(std::move(TailIf));
  StructuredNode TailContinue;
  TailContinue.Kind = StructuredNodeKind::Continue;
  TailContinue.Target = 3;
  NodeId TailContinueId = Tree.addNode(std::move(TailContinue));
  NodeId InnerBody = AddSequence({InnerPrefixLabel, TerminalLabel, SwitchId,
                                  TailLabel, TailBody, TailIfId,
                                  TailContinueId});
  StructuredNode Inner;
  Inner.Kind = StructuredNodeKind::InfiniteLoop;
  Inner.Block = 3;
  Inner.Body = InnerBody;
  NodeId InnerId = Tree.addNode(std::move(Inner));

  NodeId OuterPrefixLabel = AddLabel(2);
  NodeId OuterPrefixBody = AddBasicBlock(2, NonEmptyOuterPrefix);
  NodeId OuterTailLabel = AddLabel(4);
  NodeId OuterTailBody = AddBasicBlock(4, false);
  NodeId OuterBody = AddSequence({OuterPrefixLabel, OuterPrefixBody, InnerId,
                                  OuterTailLabel, OuterTailBody});
  StructuredNode OuterLoop;
  OuterLoop.Kind = StructuredNodeKind::DoWhile;
  OuterLoop.Block = 4;
  OuterLoop.BreakTarget = 20;
  OuterLoop.Condition = PayloadRef{4};
  OuterLoop.Body = OuterBody;
  NodeId LoopId = Tree.addNode(std::move(OuterLoop));
  if (!ExternalGotoToTail) {
    return LoopId;
  }

  StructuredNode ExternalIf;
  ExternalIf.Kind = StructuredNodeKind::If;
  ExternalIf.Block = 30;
  ExternalIf.Condition = PayloadRef{5};
  ExternalIf.Then = AddGoto(6);
  NodeId ExternalIfId = Tree.addNode(std::move(ExternalIf));
  return AddSequence({ExternalIfId, LoopId});
}

NodeId finalizeInjectedRoot(StructuredCFG &Cfg, StructuredTree &Tree,
                            NodeId InjectedRoot) {
  Region RootRegion;
  RootRegion.Kind = RegionKind::Root;
  RootRegion.Head = 0;
  RootRegion.Blocks = {0};
  InjectedRootStructurer Structurer;
  Structurer.InjectedRoot = InjectedRoot;
  return Structurer.structureRegion(Cfg, RootRegion, Tree);
}

} // namespace

void testReduceIfPreservesStructuredHeaderRoot() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(branchBlock(1, {2, 4}));
  Cfg.addBlock(block(2, {1}));
  Cfg.addBlock(branchBlock(4, {5, 6}));
  Cfg.addBlock(block(5, {7}));
  Cfg.addBlock(block(6, {7}));
  CFGBlock Follow = block(7, {});
  Follow.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Follow));

  StructuredTree Tree = PhoenixStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  assert(loopKindCount(Tree, Tree.root()) >= 1);
  assert(treeContainsBlockKind(Tree, Tree.root(), StructuredNodeKind::If, 4));
}

void testReduceSwitchPreservesStructuredHeaderRoot() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(branchBlock(1, {2, 4}));
  Cfg.addBlock(block(2, {1}));
  Cfg.addBlock(switchBlock(4, {5, 6}));
  Cfg.addBlock(block(5, {8}));
  Cfg.addBlock(block(6, {8}));
  CFGBlock Follow = block(8, {});
  Follow.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Follow));

  StructuredTree Tree = PhoenixStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  assert(loopKindCount(Tree, Tree.root()) >= 1);
  assert(treeContainsBlockKind(Tree, Tree.root(), StructuredNodeKind::Switch,
                               4));
}

void testReduceIfSkipsAlreadyRenderedHeaderBranch() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  Cfg.addBlock(block(1, {3}));
  Cfg.addBlock(block(2, {3}));
  CFGBlock Join = block(3, {});
  Join.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Join));

  StructuredTree Tree;
  StructuredNode Marker;
  Marker.Kind = StructuredNodeKind::BasicBlock;
  Marker.Block = 99;
  NodeId MarkerId = Tree.addNode(std::move(Marker));
  StructuredNode IfNode;
  IfNode.Kind = StructuredNodeKind::If;
  IfNode.Block = 0;
  IfNode.Then = MarkerId;
  NodeId IfId = Tree.addNode(std::move(IfNode));
  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;
  Root.Children.push_back(IfId);
  NodeId PrebuiltRoot = Tree.addNode(std::move(Root));

  Region RootRegion;
  RootRegion.Kind = RegionKind::Root;
  RootRegion.Head = 0;
  RootRegion.Blocks = {0, 1, 2, 3};

  PrestructuredHeaderStructurer Structurer;
  Structurer.PrebuiltRoot = PrebuiltRoot;
  NodeId RootId = Structurer.structureRegion(Cfg, RootRegion, Tree);
  assert(RootId != InvalidNodeId);
  assert(treeKindCount(Tree, RootId, StructuredNodeKind::If) == 1);
  assert(treeBlockCount(Tree, RootId, 99) == 1);
}

void testLoopBranchVirtualizationKeepsExitTransfer() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 3}));
  CFGBlock Internal = block(1, {});
  Internal.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Internal));
  CFGBlock Exit = block(3, {});
  Exit.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Exit));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 3};

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  StructuredTree Tree;
  NodeId OriginalRoot = makeLoopRoot(Tree, 0);
  GraphNodeId Node0 = Graph.getNodeForBlock(0);
  GraphNodeId Node1 = Graph.getNodeForBlock(1);
  GraphNodeId Node3 = Graph.getNodeForBlock(3);
  assert(Node0 != InvalidGraphNodeId && Node1 != InvalidGraphNodeId &&
         Node3 != InvalidGraphNodeId);
  Graph.collapseNodes({Node0, Node1}, 0, OriginalRoot);
  GraphNodeId SourceId = Graph.getNodeForBlock(0);
  assert(SourceId != InvalidGraphNodeId);
  assert(Graph.hasEdge(SourceId, Node3));

  HintStructurer Structurer(SourceId, Node3);
  assert(Structurer.virtualizeOneEdge(Cfg, Root, Graph, Tree));
  const MutableRegionNode *Source = Graph.getNode(SourceId);
  assert(Source != nullptr);
  assert(Source->StructuredRoot != InvalidNodeId);
  assert(Source->StructuredRoot != OriginalRoot);
  assert(treeContainsKind(Tree, Source->StructuredRoot,
                          StructuredNodeKind::InfiniteLoop));
  assert(treeContainsGotoTarget(Tree, Source->StructuredRoot, 3));
  assert(treeKindCount(Tree, Source->StructuredRoot,
                       StructuredNodeKind::Goto) == 1);
  assert(hasSyntheticExitGotoAfterLoop(Tree, Source->StructuredRoot, 3));
  assert(!Graph.hasEdge(SourceId, Node3));
}

void testLoopFallthroughVirtualizationKeepsExitTransfer() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  Cfg.addBlock(block(1, {0}));
  CFGBlock Exit = block(2, {});
  Exit.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Exit));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2};

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  StructuredTree Tree;
  NodeId OriginalRoot = makeLoopRoot(Tree, 0);
  GraphNodeId Node0 = Graph.getNodeForBlock(0);
  GraphNodeId Node1 = Graph.getNodeForBlock(1);
  GraphNodeId Node2 = Graph.getNodeForBlock(2);
  assert(Node0 != InvalidGraphNodeId && Node1 != InvalidGraphNodeId &&
         Node2 != InvalidGraphNodeId);
  Graph.collapseNodes({Node0, Node1}, 0, OriginalRoot);
  GraphNodeId SourceId = Graph.getNodeForBlock(0);
  assert(SourceId != InvalidGraphNodeId);
  assert(Graph.hasEdge(SourceId, Node2));

  HintStructurer Structurer(SourceId, Node2);
  assert(Structurer.virtualizeOneEdge(Cfg, Root, Graph, Tree));
  const MutableRegionNode *Source = Graph.getNode(SourceId);
  assert(Source != nullptr);
  assert(Source->StructuredRoot != InvalidNodeId);
  assert(Source->StructuredRoot != OriginalRoot);
  assert(treeContainsKind(Tree, Source->StructuredRoot,
                          StructuredNodeKind::InfiniteLoop));
  assert(treeContainsGotoTarget(Tree, Source->StructuredRoot, 2));
  assert(treeKindCount(Tree, Source->StructuredRoot,
                       StructuredNodeKind::Goto) == 1);
  assert(hasSyntheticExitGotoAfterLoop(Tree, Source->StructuredRoot, 2));
  assert(!Graph.hasEdge(SourceId, Node2));
}

void testLoopSwitchVirtualizationKeepsExitTransfer() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {1, 2}));
  CFGBlock Default = block(1, {});
  Default.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Default));
  CFGBlock Exit = block(2, {});
  Exit.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Exit));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2};

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  StructuredTree Tree;
  NodeId OriginalRoot = makeLoopRoot(Tree, 0);
  GraphNodeId Node0 = Graph.getNodeForBlock(0);
  GraphNodeId Node1 = Graph.getNodeForBlock(1);
  GraphNodeId Node2 = Graph.getNodeForBlock(2);
  assert(Node0 != InvalidGraphNodeId && Node1 != InvalidGraphNodeId &&
         Node2 != InvalidGraphNodeId);
  Graph.collapseNodes({Node0, Node1}, 0, OriginalRoot);
  GraphNodeId SourceId = Graph.getNodeForBlock(0);
  assert(SourceId != InvalidGraphNodeId);
  assert(Graph.hasEdge(SourceId, Node2));

  HintStructurer Structurer(SourceId, Node2);
  assert(Structurer.virtualizeOneEdge(Cfg, Root, Graph, Tree));
  const MutableRegionNode *Source = Graph.getNode(SourceId);
  assert(Source != nullptr);
  assert(Source->StructuredRoot != InvalidNodeId);
  assert(Source->StructuredRoot != OriginalRoot);
  assert(treeContainsKind(Tree, Source->StructuredRoot,
                          StructuredNodeKind::InfiniteLoop));
  assert(treeContainsGotoTarget(Tree, Source->StructuredRoot, 2));
  assert(treeKindCount(Tree, Source->StructuredRoot,
                       StructuredNodeKind::Goto) == 1);
  assert(hasSyntheticExitGotoAfterLoop(Tree, Source->StructuredRoot, 2));
  assert(!Graph.hasEdge(SourceId, Node2));
}

void testUnsafeStructuredVirtualizationReturnsFalseWithoutDeletingEdge() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  Cfg.addBlock(branchBlock(1, {0, 3}));
  CFGBlock Exit2 = block(2, {});
  Exit2.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Exit2));
  CFGBlock Exit3 = block(3, {});
  Exit3.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Exit3));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3};

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  StructuredTree Tree;
  NodeId OriginalRoot = makeLoopRoot(Tree, 0);
  GraphNodeId Node0 = Graph.getNodeForBlock(0);
  GraphNodeId Node1 = Graph.getNodeForBlock(1);
  GraphNodeId Node3 = Graph.getNodeForBlock(3);
  assert(Node0 != InvalidGraphNodeId && Node1 != InvalidGraphNodeId &&
         Node3 != InvalidGraphNodeId);
  Graph.collapseNodes({Node0, Node1}, 0, OriginalRoot);
  GraphNodeId SourceId = Graph.getNodeForBlock(0);
  assert(SourceId != InvalidGraphNodeId);
  assert(Graph.hasEdge(SourceId, Node3));

  HintStructurer Structurer(SourceId, Node3);
  assert(!Structurer.virtualizeOneEdge(Cfg, Root, Graph, Tree));
  assert(Graph.hasEdge(SourceId, Node3));
  assert(Graph.virtualEdges().empty());
  const MutableRegionNode *Source = Graph.getNode(SourceId);
  assert(Source != nullptr);
  assert(Source->StructuredRoot == OriginalRoot);
}

void testStructuredSwitchVirtualizationDetachesRenderedTarget() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {1, 2}));
  CFGBlock Default = block(1, {});
  Default.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Default));
  CFGBlock Case = block(2, {});
  Case.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Case));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2};

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  StructuredTree Tree;
  StructuredNode CaseBody;
  CaseBody.Kind = StructuredNodeKind::Goto;
  CaseBody.Target = 1;
  NodeId CaseBodyId = Tree.addNode(std::move(CaseBody));
  StructuredNode DefaultBody;
  DefaultBody.Kind = StructuredNodeKind::Goto;
  DefaultBody.Target = 2;
  NodeId DefaultBodyId = Tree.addNode(std::move(DefaultBody));
  StructuredNode SwitchNode;
  SwitchNode.Kind = StructuredNodeKind::Switch;
  SwitchNode.Block = 0;
  SwitchNode.DefaultTarget = 2;
  SwitchNode.Default = DefaultBodyId;
  SwitchNode.StructuredCases.push_back({{}, 1, CaseBodyId});
  NodeId SwitchId = Tree.addNode(std::move(SwitchNode));
  StructuredNode PrebuiltRoot;
  PrebuiltRoot.Kind = StructuredNodeKind::Sequence;
  PrebuiltRoot.Children.push_back(SwitchId);
  NodeId PrebuiltRootId = Tree.addNode(std::move(PrebuiltRoot));

  GraphNodeId Node0 = Graph.getNodeForBlock(0);
  GraphNodeId Node1 = Graph.getNodeForBlock(1);
  GraphNodeId Node2 = Graph.getNodeForBlock(2);
  assert(Node0 != InvalidGraphNodeId && Node1 != InvalidGraphNodeId &&
         Node2 != InvalidGraphNodeId);
  Graph.setStructuredRoot(Node0, PrebuiltRootId);

  // The structured switch already renders case/default bodies targeting block
  // 1; virtualizing that edge must detach it without re-emitting the switch.
  HintStructurer RenderedStructurer(Node0, Node1);
  assert(RenderedStructurer.virtualizeOneEdge(Cfg, Root, Graph, Tree));
  assert(Graph.hasEdge(Node0, Node2));
  assert(!Graph.hasEdge(Node0, Node1));
  assert(Graph.virtualEdges().size() == 1);
  const MutableRegionNode *RenderedSource = Graph.getNode(Node0);
  assert(RenderedSource != nullptr);
  assert(RenderedSource->StructuredRoot == PrebuiltRootId);

  // A target the structured switch does not render must still fail safely
  // without deleting the graph edge.
  StructuredCFG UnrenderedCfg;
  UnrenderedCfg.addBlock(switchBlock(0, {1, 2, 3}));
  CFGBlock Ret1 = block(1, {});
  Ret1.Terminator = TerminatorKind::Return;
  UnrenderedCfg.addBlock(std::move(Ret1));
  CFGBlock Ret2 = block(2, {});
  Ret2.Terminator = TerminatorKind::Return;
  UnrenderedCfg.addBlock(std::move(Ret2));
  CFGBlock Ret3 = block(3, {});
  Ret3.Terminator = TerminatorKind::Return;
  UnrenderedCfg.addBlock(std::move(Ret3));

  Region UnrenderedRegion;
  UnrenderedRegion.Kind = RegionKind::Root;
  UnrenderedRegion.Head = 0;
  UnrenderedRegion.Blocks = {0, 1, 2, 3};
  MutableRegionGraph UnrenderedGraph =
      MutableRegionGraph::build(UnrenderedCfg, UnrenderedRegion);
  StructuredTree UnrenderedTree;
  StructuredNode RenderedCase;
  RenderedCase.Kind = StructuredNodeKind::Goto;
  RenderedCase.Target = 1;
  NodeId RenderedCaseId = UnrenderedTree.addNode(std::move(RenderedCase));
  StructuredNode UnrenderedSwitch;
  UnrenderedSwitch.Kind = StructuredNodeKind::Switch;
  UnrenderedSwitch.Block = 0;
  UnrenderedSwitch.DefaultTarget = 2;
  UnrenderedSwitch.StructuredCases.push_back({{}, 1, RenderedCaseId});
  NodeId UnrenderedSwitchId =
      UnrenderedTree.addNode(std::move(UnrenderedSwitch));
  StructuredNode UnrenderedRoot;
  UnrenderedRoot.Kind = StructuredNodeKind::Sequence;
  UnrenderedRoot.Children.push_back(UnrenderedSwitchId);
  NodeId UnrenderedRootId = UnrenderedTree.addNode(std::move(UnrenderedRoot));
  GraphNodeId UNode0 = UnrenderedGraph.getNodeForBlock(0);
  GraphNodeId UNode1 = UnrenderedGraph.getNodeForBlock(1);
  GraphNodeId UNode3 = UnrenderedGraph.getNodeForBlock(3);
  assert(UNode0 != InvalidGraphNodeId && UNode1 != InvalidGraphNodeId &&
         UNode3 != InvalidGraphNodeId);
  UnrenderedGraph.setStructuredRoot(UNode0, UnrenderedRootId);
  HintStructurer UnrenderedStructurer(UNode0, UNode3);
  // The hint to the unrendered target is refused, but virtualizeOneEdge now
  // continues to the next candidate and safely detaches the edge whose target
  // the structured switch already renders.
  assert(UnrenderedStructurer.virtualizeOneEdge(
      UnrenderedCfg, UnrenderedRegion, UnrenderedGraph, UnrenderedTree));
  assert(UnrenderedGraph.hasEdge(UNode0, UNode3));
  assert(!UnrenderedGraph.hasEdge(UNode0, UNode1));
  assert(UnrenderedGraph.virtualEdges().size() == 1);
  assert(UnrenderedGraph.virtualEdges().front().ToBlock == 1);
  const MutableRegionNode *UnrenderedSource =
      UnrenderedGraph.getNode(UNode0);
  assert(UnrenderedSource != nullptr);
  assert(UnrenderedSource->StructuredRoot == UnrenderedRootId);
}

void testFallbackKeepsCollapsedTailBranchAfterNestedLoop() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 36}));
  Cfg.addBlock(branchBlock(1, {3, 2}));
  Cfg.addBlock(block(2, {34}));
  Cfg.addBlock(branchBlock(3, {4, 5}));
  Cfg.addBlock(branchBlock(4, {35, 5}));
  Cfg.addBlock(block(5, {6}));
  Cfg.addBlock(branchBlock(6, {7, 34}));
  Cfg.addBlock(branchBlock(7, {6, 8}));
  CFGBlock InnerReturn = block(8, {});
  InnerReturn.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(InnerReturn));
  Cfg.addBlock(branchBlock(34, {36, 1}));
  CFGBlock Unreachable = block(35, {});
  Unreachable.Terminator = TerminatorKind::Unreachable;
  Cfg.addBlock(std::move(Unreachable));
  CFGBlock Exit = block(36, {});
  Exit.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Exit));

  StructuredTree Tree = PhoenixStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  assert(loopKindCount(Tree, Tree.root()) >= 1);
  assert(treeContainsBlockKind(Tree, Tree.root(), StructuredNodeKind::DoWhile,
                               34) ||
         treeContainsBlockKind(Tree, Tree.root(), StructuredNodeKind::If,
                               34));
}

void testGotoStructurerOverlayEmitsTerminators() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  CFGBlock BranchReturn = block(1, {});
  BranchReturn.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(BranchReturn));
  Cfg.addBlock(switchBlock(2, {3, 4}));
  CFGBlock Case3 = block(3, {});
  Case3.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Case3));
  CFGBlock Case4 = block(4, {});
  Case4.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Case4));

  StructuredTree Tree = GotoStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  assert(treeContainsBlockKind(Tree, Tree.root(), StructuredNodeKind::If, 0));
  assert(
      treeContainsBlockKind(Tree, Tree.root(), StructuredNodeKind::Switch, 2));
  assert(treeContainsGotoTarget(Tree, Tree.root(), 1));
  assert(treeContainsGotoTarget(Tree, Tree.root(), 2));
  assert(treeContainsGotoTarget(Tree, Tree.root(), 3));
  assert(treeContainsGotoTarget(Tree, Tree.root(), 4));
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Return) == 3);
}

void testLoopExitCleanupHasExactBlocksAndUniqueLabels() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 3}));
  CFGBlock Header = branchBlock(1, {2, 3});
  Header.Statements.push_back({41});
  Cfg.addBlock(std::move(Header));
  CFGBlock Latch = branchBlock(2, {1, 3});
  Latch.Statements.push_back({42});
  Cfg.addBlock(std::move(Latch));
  CFGBlock Follow = block(3, {});
  Follow.Terminator = TerminatorKind::Return;
  Follow.Statements.push_back({43});
  Cfg.addBlock(std::move(Follow));

  StructuredTree Tree = PhoenixStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  assert(loopKindCount(Tree, Tree.root()) == 1);
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Goto) == 0);
  for (BlockId Id = 0; Id < 4; ++Id) {
    assert(treeBlockCount(Tree, Tree.root(), Id) == 1);
  }
  assertNoDuplicateLabels(Tree, Tree.root(), 0, 3);
}

void testLoopContinueNotDroppedBySyntheticCleanup() {
  StructuredCFG Cfg;
  CFGBlock Only = block(0, {});
  Only.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Only));
  Region RootRegion;
  RootRegion.Kind = RegionKind::Root;
  RootRegion.Head = 0;
  RootRegion.Blocks = {0};

  StructuredTree Tree;
  auto AddLabel = [&](BlockId Block) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Label;
    Node.Block = Block;
    return Tree.addNode(std::move(Node));
  };
  auto AddBasicBlock = [&](BlockId Block) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::BasicBlock;
    Node.Block = Block;
    return Tree.addNode(std::move(Node));
  };
  StructuredNode Continue;
  Continue.Kind = StructuredNodeKind::Continue;
  Continue.Target = 1;
  NodeId ContinueId = Tree.addNode(std::move(Continue));
  StructuredNode InnerSequence;
  InnerSequence.Kind = StructuredNodeKind::Sequence;
  InnerSequence.Children.push_back(ContinueId);
  NodeId InnerSequenceId = Tree.addNode(std::move(InnerSequence));
  StructuredNode LoopBody;
  LoopBody.Kind = StructuredNodeKind::Sequence;
  LoopBody.Children = {AddLabel(0), AddBasicBlock(0), InnerSequenceId,
                       AddLabel(1), AddBasicBlock(1)};
  NodeId LoopBodyId = Tree.addNode(std::move(LoopBody));
  StructuredNode Loop;
  Loop.Kind = StructuredNodeKind::InfiniteLoop;
  Loop.Block = 0;
  Loop.Body = LoopBodyId;
  NodeId LoopId = Tree.addNode(std::move(Loop));
  StructuredNode PrebuiltRoot;
  PrebuiltRoot.Kind = StructuredNodeKind::Sequence;
  PrebuiltRoot.Children.push_back(LoopId);
  NodeId PrebuiltRootId = Tree.addNode(std::move(PrebuiltRoot));

  InjectedRootStructurer Structurer;
  Structurer.InjectedRoot = PrebuiltRootId;
  NodeId RootId = Structurer.structureRegion(Cfg, RootRegion, Tree);
  assert(RootId != InvalidNodeId);
  assert(loopKindCount(Tree, RootId) == 1);
  assert(treeKindCount(Tree, RootId, StructuredNodeKind::Continue) == 1);
  assert(treeContainsBlockKind(Tree, RootId, StructuredNodeKind::BasicBlock,
                               0));
}

void testLatchMergeAcceptsEmptyOuterPrefixWithoutDanglingGotos() {
  StructuredCFG Cfg;
  addLatchMergeCfgBlocks(Cfg);
  StructuredTree Tree;
  NodeId PrebuiltRoot = buildLatchMergeTree(Tree, false, false);
  NodeId RootId = finalizeInjectedRoot(Cfg, Tree, PrebuiltRoot);
  assert(RootId != InvalidNodeId);
  assert(loopKindCount(Tree, RootId) == 1);
  assert(treeKindCount(Tree, RootId, StructuredNodeKind::DoWhile) == 0);
  assert(treeKindCount(Tree, RootId, StructuredNodeKind::Switch) == 1);
  assert(treeContainsBlockKind(Tree, RootId, StructuredNodeKind::InfiniteLoop,
                               3));
  assert(treeKindCount(Tree, RootId, StructuredNodeKind::Goto) == 0);
  assert(!treeContainsGotoTarget(Tree, RootId, 4));
  assert(!treeContainsGotoTarget(Tree, RootId, 6));
  assert(treeLabelCount(Tree, RootId, 4) == 0);
  assert(treeLabelCount(Tree, RootId, 6) == 0);
  assertNoDuplicateLabels(Tree, RootId, 0, 20);
  assertAllGotoTargetsHaveLabels(Tree, RootId);
}

void testLatchMergeRejectsNonEmptyOuterPrefix() {
  StructuredCFG Cfg;
  addLatchMergeCfgBlocks(Cfg);
  StructuredTree Tree;
  NodeId PrebuiltRoot = buildLatchMergeTree(Tree, true, false);
  NodeId RootId = finalizeInjectedRoot(Cfg, Tree, PrebuiltRoot);
  assert(RootId != InvalidNodeId);
  assert(treeKindCount(Tree, RootId, StructuredNodeKind::DoWhile) == 1);
  assert(treeContainsBlockKind(Tree, RootId, StructuredNodeKind::DoWhile, 4));
  assert(treeContainsBlockKind(Tree, RootId, StructuredNodeKind::InfiniteLoop,
                               3));
  assert(treeContainsBlockKind(Tree, RootId, StructuredNodeKind::BasicBlock,
                               2));
  assert(treeLabelCount(Tree, RootId, 4) == 1);
  assert(treeLabelCount(Tree, RootId, 6) == 1);
  assert(treeContainsGotoTarget(Tree, RootId, 6));
  assertNoDuplicateLabels(Tree, RootId, 0, 20);
  assertAllGotoTargetsHaveLabels(Tree, RootId);
}

void testLatchMergeRejectsExternalGotoToTailLabel() {
  StructuredCFG Cfg;
  addLatchMergeCfgBlocks(Cfg);
  StructuredTree Tree;
  NodeId PrebuiltRoot = buildLatchMergeTree(Tree, false, true);
  NodeId RootId = finalizeInjectedRoot(Cfg, Tree, PrebuiltRoot);
  assert(RootId != InvalidNodeId);
  assert(treeKindCount(Tree, RootId, StructuredNodeKind::DoWhile) == 1);
  assert(treeContainsBlockKind(Tree, RootId, StructuredNodeKind::DoWhile, 4));
  assert(treeLabelCount(Tree, RootId, 6) == 1);
  assert(treeGotoTargetCount(Tree, RootId, 6) == 2);
  assertNoDuplicateLabels(Tree, RootId, 0, 20);
  assertAllGotoTargetsHaveLabels(Tree, RootId);
}

void testLatchMergeMemoizesSharedRootNodes() {
  StructuredCFG Cfg;
  addLatchMergeCfgBlocks(Cfg);
  StructuredTree Tree;
  NodeId Shared = buildLatchMergeTree(Tree, false, false);
  StructuredNode Switch;
  Switch.Kind = StructuredNodeKind::Switch;
  Switch.Block = 50;
  Switch.Condition = PayloadRef{6};
  Switch.DefaultTarget = 6;
  Switch.Default = Shared;
  Switch.StructuredCases.push_back({PayloadRef{7}, 6, Shared});
  NodeId PrebuiltRoot = Tree.addNode(std::move(Switch));
  NodeId RootId = finalizeInjectedRoot(Cfg, Tree, PrebuiltRoot);
  assert(RootId != InvalidNodeId);
  const StructuredNode *RootNode = Tree.getNode(RootId);
  assert(RootNode != nullptr && RootNode->Kind == StructuredNodeKind::Switch);
  assert(RootNode->Default != InvalidNodeId);
  assert(RootNode->StructuredCases.size() == 1);
  assert(RootNode->Default == RootNode->StructuredCases[0].Body);
}

void testDropTrailingSyntheticExitThroughNestedSequenceIf() {
  StructuredCFG Cfg;
  CFGBlock Only = block(0, {});
  Only.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Only));

  StructuredTree Tree;
  auto AddLabel = [&](BlockId Block) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Label;
    Node.Block = Block;
    return Tree.addNode(std::move(Node));
  };
  auto AddBasicBlock = [&](BlockId Block) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::BasicBlock;
    Node.Block = Block;
    return Tree.addNode(std::move(Node));
  };
  auto AddSyntheticGoto = [&](BlockId Target) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Goto;
    Node.Target = Target;
    Node.IsSyntheticExitTransfer = true;
    return Tree.addNode(std::move(Node));
  };
  auto AddSequence = [&](std::vector<NodeId> Children) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Sequence;
    Node.Children = std::move(Children);
    return Tree.addNode(std::move(Node));
  };

  NodeId BB5 = AddBasicBlock(5);
  NodeId BB6 = AddBasicBlock(6);
  NodeId BB7 = AddBasicBlock(7);
  NodeId BB8 = AddBasicBlock(8);
  NodeId InnerSeq = AddSequence({BB8, AddSyntheticGoto(30)});
  NodeId ThenSeq = AddSequence({BB6, InnerSeq});
  NodeId ElseSeq = AddSequence({BB7, AddSyntheticGoto(30)});
  StructuredNode IfNode;
  IfNode.Kind = StructuredNodeKind::If;
  IfNode.Block = 5;
  IfNode.Condition = PayloadRef{7};
  IfNode.Then = ThenSeq;
  IfNode.Else = ElseSeq;
  NodeId IfId = Tree.addNode(std::move(IfNode));
  NodeId ChildSeq = AddSequence({BB5, IfId});
  NodeId Label30 = AddLabel(30);
  NodeId BB30 = AddBasicBlock(30);
  NodeId PrebuiltRoot = AddSequence({ChildSeq, Label30, BB30});

  // Pad the vector to its power-of-two capacity boundary so the recursive
  // addNode calls below force a reallocation.
  while (Tree.nodes().size() < 32) {
    StructuredNode Pad;
    Pad.Kind = StructuredNodeKind::BasicBlock;
    Pad.Block = 100 + static_cast<BlockId>(Tree.nodes().size());
    Tree.addNode(std::move(Pad));
  }

  Region RootRegion;
  RootRegion.Kind = RegionKind::Root;
  RootRegion.Head = 0;
  RootRegion.Blocks = {0};
  InjectedRootStructurer Structurer;
  Structurer.InjectedRoot = PrebuiltRoot;
  NodeId RootId = Structurer.structureRegion(Cfg, RootRegion, Tree);
  assert(RootId != InvalidNodeId);
  assert(treeKindCount(Tree, RootId, StructuredNodeKind::Goto) == 0);
  for (BlockId Block : {5, 6, 7, 8, 30}) {
    assert(treeBlockCount(Tree, RootId, Block) == 1);
  }
  assert(treeLabelCount(Tree, RootId, 30) == 1);
  const StructuredNode *RootNode = Tree.getNode(RootId);
  assert(RootNode != nullptr && RootNode->Kind == StructuredNodeKind::Sequence &&
         RootNode->Children.size() == 3);
  const StructuredNode *NewChild = Tree.getNode(RootNode->Children[0]);
  assert(NewChild != nullptr && NewChild->Kind == StructuredNodeKind::Sequence &&
         NewChild->Children.size() == 2);
  const StructuredNode *NewIf = Tree.getNode(NewChild->Children.back());
  assert(NewIf != nullptr && NewIf->Kind == StructuredNodeKind::If &&
         NewIf->Then != InvalidNodeId && NewIf->Else != InvalidNodeId);
  const StructuredNode *ThenSeqNode = Tree.getNode(NewIf->Then);
  assert(ThenSeqNode != nullptr &&
         ThenSeqNode->Kind == StructuredNodeKind::Sequence &&
         ThenSeqNode->Children.size() == 2);
  const StructuredNode *InnerSeqNode =
      Tree.getNode(ThenSeqNode->Children.back());
  assert(InnerSeqNode != nullptr &&
         InnerSeqNode->Kind == StructuredNodeKind::Sequence &&
         InnerSeqNode->Children.size() == 1);
  const StructuredNode *ElseSeqNode = Tree.getNode(NewIf->Else);
  assert(ElseSeqNode != nullptr &&
         ElseSeqNode->Kind == StructuredNodeKind::Sequence &&
         ElseSeqNode->Children.size() == 1);
  assertAllGotoTargetsHaveLabels(Tree, RootId);
}

void testSwitchLatchInlinedTerminalAndUniqueBreakExit() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {7, 8, 5}));
  for (BlockId Id : {7, 8, 5}) {
    CFGBlock ReturnBlock = block(Id, {});
    ReturnBlock.Terminator = TerminatorKind::Return;
    Cfg.addBlock(std::move(ReturnBlock));
  }
  Region RootRegion;
  RootRegion.Kind = RegionKind::Root;
  RootRegion.Head = 0;
  RootRegion.Blocks = {0, 7, 8, 5};
  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, RootRegion);
  StructuredTree Tree;

  auto MakeTerminalBody = [&](BlockId Block) {
    StructuredNode Body;
    Body.Kind = StructuredNodeKind::BasicBlock;
    Body.Block = Block;
    NodeId BodyId = Tree.addNode(std::move(Body));
    StructuredNode Ret;
    Ret.Kind = StructuredNodeKind::Return;
    NodeId RetId = Tree.addNode(std::move(Ret));
    StructuredNode Seq;
    Seq.Kind = StructuredNodeKind::Sequence;
    Seq.Children = {BodyId, RetId};
    return Tree.addNode(std::move(Seq));
  };
  NodeId DefaultBody = MakeTerminalBody(7);
  NodeId CaseBody = MakeTerminalBody(8);
  StructuredNode SwitchNode;
  SwitchNode.Kind = StructuredNodeKind::Switch;
  SwitchNode.Block = 0;
  SwitchNode.DefaultTarget = 7;
  SwitchNode.Default = DefaultBody;
  SwitchNode.StructuredCases.push_back({{}, 8, CaseBody});
  NodeId SwitchId = Tree.addNode(std::move(SwitchNode));
  StructuredNode LoopBody;
  LoopBody.Kind = StructuredNodeKind::Sequence;
  LoopBody.Children.push_back(SwitchId);
  NodeId LoopBodyId = Tree.addNode(std::move(LoopBody));
  StructuredNode Loop;
  Loop.Kind = StructuredNodeKind::InfiniteLoop;
  Loop.Block = 0;
  Loop.Body = LoopBodyId;
  NodeId PrebuiltRootId = Tree.addNode(std::move(Loop));

  GraphNodeId Node0 = Graph.getNodeForBlock(0);
  GraphNodeId Node7 = Graph.getNodeForBlock(7);
  GraphNodeId Node8 = Graph.getNodeForBlock(8);
  GraphNodeId Node5 = Graph.getNodeForBlock(5);
  assert(Node0 != InvalidGraphNodeId && Node7 != InvalidGraphNodeId &&
         Node8 != InvalidGraphNodeId && Node5 != InvalidGraphNodeId);
  Graph.setStructuredRoot(Node0, PrebuiltRootId);

  BreakExitHintStructurer Structurer(Node0, Node5);
  assert(Structurer.virtualizeOneEdge(Cfg, RootRegion, Graph, Tree));
  assert(!Graph.hasEdge(Node0, Node5));
  const MutableRegionNode *Source = Graph.getNode(Node0);
  assert(Source != nullptr && Source->StructuredRoot != PrebuiltRootId);
  assert(hasSyntheticExitGotoAfterLoop(Tree, Source->StructuredRoot, 5));
  assert(treeKindCount(Tree, Source->StructuredRoot,
                       StructuredNodeKind::Goto) == 1);
  assert(treeBlockCount(Tree, Source->StructuredRoot, 7) == 1);
  assert(treeBlockCount(Tree, Source->StructuredRoot, 8) == 1);
  assertNoDuplicateLabels(Tree, Source->StructuredRoot, 0, 8);

  // Edge to an already-inlined terminal block detaches without rebuilding.
  NodeId RootBefore = Source->StructuredRoot;
  BreakExitHintStructurer InlinedStructurer(Node0, Node7);
  assert(InlinedStructurer.virtualizeOneEdge(Cfg, RootRegion, Graph, Tree));
  assert(!Graph.hasEdge(Node0, Node7));
  Source = Graph.getNode(Node0);
  assert(Source != nullptr && Source->StructuredRoot == RootBefore);
  assert(treeKindCount(Tree, RootBefore, StructuredNodeKind::Goto) == 1);
}

void testLoopSwitchInlineContinueArmGotos() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(branchBlock(1, {2, 8}));
  Cfg.addBlock(switchBlock(2, {8, 3, 4, 5}));
  for (BlockId Id : {3, 4, 5}) {
    CFGBlock Arm = block(Id, {1});
    Arm.Statements.push_back({20 + Id});
    Cfg.addBlock(std::move(Arm));
  }
  CFGBlock Exit = block(8, {});
  Exit.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Exit));

  StructuredTree Tree = PhoenixStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Switch) == 1);
  for (BlockId Id : {3, 4, 5}) {
    assert(treeLabelCount(Tree, Tree.root(), Id) == 0);
    assert(treeGotoTargetCount(Tree, Tree.root(), Id) == 0);
    assert(treeBlockCount(Tree, Tree.root(), Id) == 1);
  }
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Continue) == 3);
  assertAllGotoTargetsHaveLabels(Tree, Tree.root());
}

void testLoopSwitchInlineRejectsSharedGotoTarget() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {2, 1, 1}));
  Cfg.addBlock(block(1, {0}));
  Cfg.addBlock(block(2, {0}));

  StructuredTree Tree;
  auto AddLabel = [&](BlockId Block) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Label;
    Node.Block = Block;
    return Tree.addNode(std::move(Node));
  };
  auto AddBasicBlock = [&](BlockId Block) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::BasicBlock;
    Node.Block = Block;
    return Tree.addNode(std::move(Node));
  };
  auto AddGoto = [&](BlockId Target) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Goto;
    Node.Target = Target;
    return Tree.addNode(std::move(Node));
  };
  auto AddContinue = [&](BlockId Target) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Continue;
    Node.Target = Target;
    return Tree.addNode(std::move(Node));
  };
  auto AddLabelBlockWrapper = [&](BlockId Block, NodeId Terminal) {
    StructuredNode Seq;
    Seq.Kind = StructuredNodeKind::Sequence;
    Seq.Children = {AddLabel(Block), AddBasicBlock(Block), Terminal};
    return Tree.addNode(std::move(Seq));
  };

  StructuredNode Switch;
  Switch.Kind = StructuredNodeKind::Switch;
  Switch.Block = 0;
  Switch.DefaultTarget = 2;
  Switch.Default = AddGoto(2);
  Switch.StructuredCases.push_back({PayloadRef{1}, 1, AddGoto(1)});
  Switch.StructuredCases.push_back({PayloadRef{2}, 1, AddGoto(1)});
  NodeId SwitchId = Tree.addNode(std::move(Switch));
  NodeId Wrapper1 =
      AddLabelBlockWrapper(1, AddContinue(0));
  NodeId Wrapper2 =
      AddLabelBlockWrapper(2, AddContinue(0));
  StructuredNode Body;
  Body.Kind = StructuredNodeKind::Sequence;
  Body.Children = {AddLabel(0), AddBasicBlock(0), SwitchId, Wrapper1,
                   Wrapper2};
  NodeId BodyId = Tree.addNode(std::move(Body));
  StructuredNode Loop;
  Loop.Kind = StructuredNodeKind::InfiniteLoop;
  Loop.Block = 0;
  Loop.Body = BodyId;
  NodeId LoopId = Tree.addNode(std::move(Loop));
  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;
  Root.Children = {LoopId};
  NodeId PrebuiltRoot = Tree.addNode(std::move(Root));

  NodeId RootId = finalizeInjectedRoot(Cfg, Tree, PrebuiltRoot);
  assert(RootId != InvalidNodeId);
  assert(treeGotoTargetCount(Tree, RootId, 1) == 2);
  assert(treeLabelCount(Tree, RootId, 1) == 1);
  assertAllGotoTargetsHaveLabels(Tree, RootId);
}

void testLoopSwitchInlineRejectsFallthroughLabel() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {2, 1}));
  Cfg.addBlock(block(1, {0}));
  Cfg.addBlock(block(2, {0}));

  StructuredTree Tree;
  auto AddLabel = [&](BlockId Block) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Label;
    Node.Block = Block;
    return Tree.addNode(std::move(Node));
  };
  auto AddBasicBlock = [&](BlockId Block) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::BasicBlock;
    Node.Block = Block;
    return Tree.addNode(std::move(Node));
  };
  auto AddGoto = [&](BlockId Target) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Goto;
    Node.Target = Target;
    return Tree.addNode(std::move(Node));
  };
  auto AddContinue = [&](BlockId Target) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Continue;
    Node.Target = Target;
    return Tree.addNode(std::move(Node));
  };
  auto AddLabelBlockWrapper = [&](BlockId Block, NodeId Terminal) {
    StructuredNode Seq;
    Seq.Kind = StructuredNodeKind::Sequence;
    Seq.Children = {AddLabel(Block), AddBasicBlock(Block), Terminal};
    return Tree.addNode(std::move(Seq));
  };

  StructuredNode Switch;
  Switch.Kind = StructuredNodeKind::Switch;
  Switch.Block = 0;
  Switch.DefaultTarget = 2;
  Switch.Default = AddGoto(2);
  Switch.StructuredCases.push_back({PayloadRef{1}, 1, AddGoto(1)});
  NodeId SwitchId = Tree.addNode(std::move(Switch));
  NodeId PrecedingBlock = AddBasicBlock(3);
  NodeId Wrapper1 = AddLabelBlockWrapper(1, AddContinue(0));
  NodeId Wrapper2 = AddLabelBlockWrapper(2, AddContinue(0));
  StructuredNode Body;
  Body.Kind = StructuredNodeKind::Sequence;
  Body.Children = {AddLabel(0), AddBasicBlock(0), SwitchId, PrecedingBlock,
                   Wrapper1, Wrapper2};
  NodeId BodyId = Tree.addNode(std::move(Body));
  StructuredNode Loop;
  Loop.Kind = StructuredNodeKind::InfiniteLoop;
  Loop.Block = 0;
  Loop.Body = BodyId;
  NodeId LoopId = Tree.addNode(std::move(Loop));
  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;
  Root.Children = {LoopId};
  NodeId PrebuiltRoot = Tree.addNode(std::move(Root));

  NodeId RootId = finalizeInjectedRoot(Cfg, Tree, PrebuiltRoot);
  assert(RootId != InvalidNodeId);
  assert(treeGotoTargetCount(Tree, RootId, 1) == 1);
  assert(treeLabelCount(Tree, RootId, 1) == 1);
  assertAllGotoTargetsHaveLabels(Tree, RootId);
}

void testLoopSwitchInlineRejectsOuterLoopBreak() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {2, 1}));
  Cfg.addBlock(block(1, {2}));
  CFGBlock ExitBlock = block(2, {});
  ExitBlock.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(ExitBlock));

  StructuredTree Tree;
  auto AddLabel = [&](BlockId Block) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Label;
    Node.Block = Block;
    return Tree.addNode(std::move(Node));
  };
  auto AddBasicBlock = [&](BlockId Block) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::BasicBlock;
    Node.Block = Block;
    return Tree.addNode(std::move(Node));
  };
  auto AddGoto = [&](BlockId Target) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Goto;
    Node.Target = Target;
    return Tree.addNode(std::move(Node));
  };
  StructuredNode Break;
  Break.Kind = StructuredNodeKind::Break;
  Break.Target = 2;
  NodeId BreakId = Tree.addNode(std::move(Break));

  StructuredNode Switch;
  Switch.Kind = StructuredNodeKind::Switch;
  Switch.Block = 0;
  Switch.DefaultTarget = 2;
  Switch.Default = AddGoto(2);
  Switch.StructuredCases.push_back({PayloadRef{1}, 1, AddGoto(1)});
  NodeId SwitchId = Tree.addNode(std::move(Switch));
  auto AddWrapper = [&](BlockId Block, NodeId Terminal) {
    StructuredNode Seq;
    Seq.Kind = StructuredNodeKind::Sequence;
    Seq.Children = {AddLabel(Block), AddBasicBlock(Block), Terminal};
    return Tree.addNode(std::move(Seq));
  };
  NodeId Wrapper1 = AddWrapper(1, BreakId);
  StructuredNode Seq2;
  Seq2.Kind = StructuredNodeKind::Sequence;
  Seq2.Children = {AddLabel(2), AddBasicBlock(2)};
  NodeId Wrapper2 = Tree.addNode(std::move(Seq2));
  StructuredNode Body;
  Body.Kind = StructuredNodeKind::Sequence;
  Body.Children = {AddLabel(0), AddBasicBlock(0), SwitchId, Wrapper1,
                   Wrapper2};
  NodeId BodyId = Tree.addNode(std::move(Body));
  StructuredNode Loop;
  Loop.Kind = StructuredNodeKind::InfiniteLoop;
  Loop.Block = 0;
  Loop.BreakTarget = 2;
  Loop.Body = BodyId;
  NodeId LoopId = Tree.addNode(std::move(Loop));
  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;
  Root.Children = {LoopId};
  NodeId PrebuiltRoot = Tree.addNode(std::move(Root));

  NodeId RootId = finalizeInjectedRoot(Cfg, Tree, PrebuiltRoot);
  assert(RootId != InvalidNodeId);
  assert(treeGotoTargetCount(Tree, RootId, 1) == 1);
  assert(treeLabelCount(Tree, RootId, 1) == 1);
  assert(treeKindCount(Tree, RootId, StructuredNodeKind::Break) == 1);
  assertAllGotoTargetsHaveLabels(Tree, RootId);
}

namespace {

NodeId addInlineNode(StructuredTree &Tree, StructuredNodeKind Kind,
                     BlockId Block = InvalidBlockId,
                     BlockId Target = InvalidBlockId) {
  StructuredNode Node;
  Node.Kind = Kind;
  Node.Block = Block;
  Node.Target = Target;
  return Tree.addNode(std::move(Node));
}

NodeId addInlineGoto(StructuredTree &Tree, BlockId Target) {
  return addInlineNode(Tree, StructuredNodeKind::Goto, InvalidBlockId, Target);
}

NodeId addInlineContinue(StructuredTree &Tree, BlockId Target) {
  return addInlineNode(Tree, StructuredNodeKind::Continue, InvalidBlockId,
                       Target);
}

NodeId addInlineBreak(StructuredTree &Tree) {
  return addInlineNode(Tree, StructuredNodeKind::Break);
}

NodeId addInlineLabelWrapper(StructuredTree &Tree, BlockId Block,
                             NodeId Terminal) {
  StructuredNode Wrapper;
  Wrapper.Kind = StructuredNodeKind::Sequence;
  Wrapper.Children = {
      addInlineNode(Tree, StructuredNodeKind::Label, Block),
      addInlineNode(Tree, StructuredNodeKind::BasicBlock, Block)};
  if (Terminal != InvalidNodeId) {
    Wrapper.Children.push_back(Terminal);
  }
  return Tree.addNode(std::move(Wrapper));
}

NodeId addInlineLoopRoot(StructuredTree &Tree, NodeId BodyId) {
  StructuredNode Loop;
  Loop.Kind = StructuredNodeKind::InfiniteLoop;
  Loop.Block = 0;
  Loop.Body = BodyId;
  NodeId LoopId = Tree.addNode(std::move(Loop));
  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;
  Root.Children = {LoopId};
  return Tree.addNode(std::move(Root));
}

} // namespace

void testLoopSwitchInlineRejectsLabelAfterAllBreakSwitch() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {2, 1}));
  Cfg.addBlock(block(1, {0}));
  Cfg.addBlock(block(2, {0}));
  Cfg.addBlock(switchBlock(3, {2}));

  StructuredTree Tree;
  StructuredNode Switch;
  Switch.Kind = StructuredNodeKind::Switch;
  Switch.Block = 0;
  Switch.DefaultTarget = 2;
  Switch.Default = addInlineBreak(Tree);
  Switch.StructuredCases.push_back(
      {PayloadRef{1}, 1, addInlineGoto(Tree, 1)});
  NodeId SwitchId = Tree.addNode(std::move(Switch));

  StructuredNode AllBreakSwitch;
  AllBreakSwitch.Kind = StructuredNodeKind::Switch;
  AllBreakSwitch.Block = 3;
  AllBreakSwitch.DefaultTarget = 2;
  AllBreakSwitch.Default = addInlineBreak(Tree);
  AllBreakSwitch.StructuredCases.push_back(
      {PayloadRef{1}, 1, addInlineBreak(Tree)});
  NodeId AllBreakSwitchId = Tree.addNode(std::move(AllBreakSwitch));

  NodeId WrapperId =
      addInlineLabelWrapper(Tree, 1, addInlineContinue(Tree, 0));
  StructuredNode Body;
  Body.Kind = StructuredNodeKind::Sequence;
  Body.Children = {addInlineNode(Tree, StructuredNodeKind::Label, 0),
                   addInlineNode(Tree, StructuredNodeKind::BasicBlock, 0),
                   SwitchId, AllBreakSwitchId, WrapperId};
  NodeId BodyId = Tree.addNode(std::move(Body));
  NodeId PrebuiltRoot = addInlineLoopRoot(Tree, BodyId);

  NodeId RootId = finalizeInjectedRoot(Cfg, Tree, PrebuiltRoot);
  assert(RootId != InvalidNodeId);
  // An all-break switch still falls through after the switch, so the label
  // block right after it must not be removed/inlined.
  assert(treeLabelCount(Tree, RootId, 1) == 1);
  assert(treeGotoTargetCount(Tree, RootId, 1) == 1);
  assert(treeBlockCount(Tree, RootId, 1) == 1);
  assert(treeKindCount(Tree, RootId, StructuredNodeKind::Continue) == 1);
  assertAllGotoTargetsHaveLabels(Tree, RootId);
}

void testLoopSwitchInlineRejectsExitBlockWithoutTerminal() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {2, 1}));
  CFGBlock Exit = block(1, {});
  Exit.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Exit));
  Cfg.addBlock(block(2, {0}));

  StructuredTree Tree;
  StructuredNode Switch;
  Switch.Kind = StructuredNodeKind::Switch;
  Switch.Block = 0;
  Switch.DefaultTarget = 2;
  Switch.Default = addInlineBreak(Tree);
  Switch.StructuredCases.push_back(
      {PayloadRef{1}, 1, addInlineGoto(Tree, 1)});
  NodeId SwitchId = Tree.addNode(std::move(Switch));
  NodeId PrecedingContinue = addInlineContinue(Tree, 0);
  // CFG block 1 has no successors (an exit block) and its tree wrapper has no
  // explicit terminal node; it must stay as a goto target.
  NodeId WrapperId = addInlineLabelWrapper(Tree, 1, InvalidNodeId);
  StructuredNode Body;
  Body.Kind = StructuredNodeKind::Sequence;
  Body.Children = {addInlineNode(Tree, StructuredNodeKind::Label, 0),
                   addInlineNode(Tree, StructuredNodeKind::BasicBlock, 0),
                   SwitchId, PrecedingContinue, WrapperId};
  NodeId BodyId = Tree.addNode(std::move(Body));
  NodeId PrebuiltRoot = addInlineLoopRoot(Tree, BodyId);

  NodeId RootId = finalizeInjectedRoot(Cfg, Tree, PrebuiltRoot);
  assert(RootId != InvalidNodeId);
  assert(treeLabelCount(Tree, RootId, 1) == 1);
  assert(treeGotoTargetCount(Tree, RootId, 1) == 1);
  assert(treeBlockCount(Tree, RootId, 1) == 1);
  assert(treeKindCount(Tree, RootId, StructuredNodeKind::Break) == 1);
  assertAllGotoTargetsHaveLabels(Tree, RootId);
}

void testLoopSwitchInlineReallocatesTreeNodesSafely() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {2, 1}));
  Cfg.addBlock(block(1, {0}));
  Cfg.addBlock(block(2, {0}));

  StructuredTree Tree;
  StructuredNode Switch;
  Switch.Kind = StructuredNodeKind::Switch;
  Switch.Block = 0;
  Switch.DefaultTarget = 2;
  Switch.Default = addInlineGoto(Tree, 2);
  Switch.StructuredCases.push_back(
      {PayloadRef{1}, 1, addInlineGoto(Tree, 1)});
  NodeId SwitchId = Tree.addNode(std::move(Switch));
  NodeId Wrapper1 =
      addInlineLabelWrapper(Tree, 1, addInlineContinue(Tree, 0));
  NodeId Wrapper2 =
      addInlineLabelWrapper(Tree, 2, addInlineContinue(Tree, 0));
  StructuredNode Body;
  Body.Kind = StructuredNodeKind::Sequence;
  Body.Children = {addInlineNode(Tree, StructuredNodeKind::Label, 0),
                   addInlineNode(Tree, StructuredNodeKind::BasicBlock, 0),
                   SwitchId, Wrapper1, Wrapper2};
  NodeId BodyId = Tree.addNode(std::move(Body));
  NodeId PrebuiltRoot = addInlineLoopRoot(Tree, BodyId);

  // Grow the node vector once, then leave a small slack so the nodes added
  // by cleanup/latch finalization fit without reallocating while the
  // inliner's own Tree.addNode() calls still cross the capacity boundary
  // mid-rewrite and would invalidate any raw pointer into Tree.Nodes kept
  // across the recursive calls.
  while (Tree.nodes().size() == Tree.nodes().capacity()) {
    StructuredNode Dummy;
    Dummy.Kind = StructuredNodeKind::BasicBlock;
    Dummy.Block = 99;
    Tree.addNode(std::move(Dummy));
  }
  constexpr std::size_t InlineSlack = 8;
  while (Tree.nodes().capacity() - Tree.nodes().size() > InlineSlack) {
    StructuredNode Dummy;
    Dummy.Kind = StructuredNodeKind::BasicBlock;
    Dummy.Block = 99;
    Tree.addNode(std::move(Dummy));
  }
  assert(Tree.nodes().capacity() - Tree.nodes().size() == InlineSlack);

  NodeId RootId = finalizeInjectedRoot(Cfg, Tree, PrebuiltRoot);
  assert(RootId != InvalidNodeId);
  for (BlockId Id : {1, 2}) {
    assert(treeLabelCount(Tree, RootId, Id) == 0);
    assert(treeGotoTargetCount(Tree, RootId, Id) == 0);
    assert(treeBlockCount(Tree, RootId, Id) == 1);
  }
  assert(treeKindCount(Tree, RootId, StructuredNodeKind::Switch) == 1);
  assert(treeKindCount(Tree, RootId, StructuredNodeKind::Continue) == 2);
  assertAllGotoTargetsHaveLabels(Tree, RootId);
}

void testCleanupGotoDiamondKeepsTargetedLabelInDroppedPrefix() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {}));
  Cfg.addBlock(block(50, {99}));
  Cfg.addBlock(block(98, {99}));
  Cfg.addBlock(block(99, {}));

  StructuredTree Tree;
  auto AddLabel = [&](BlockId Block) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Label;
    Node.Block = Block;
    return Tree.addNode(std::move(Node));
  };
  auto AddBasicBlock = [&](BlockId Block) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::BasicBlock;
    Node.Block = Block;
    return Tree.addNode(std::move(Node));
  };
  auto AddGoto = [&](BlockId Target) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Goto;
    Node.Target = Target;
    return Tree.addNode(std::move(Node));
  };

  StructuredNode IfNode;
  IfNode.Kind = StructuredNodeKind::If;
  IfNode.Then = AddGoto(98);
  IfNode.Else = AddGoto(50);
  NodeId IfId = Tree.addNode(std::move(IfNode));

  // The diamond If jumps to blocks 98/50 and folds into an If/Else sequence.
  // Between the If and its branch labels sits an unrelated label 30 that is
  // still targeted by the trailing goto 30. Folding must not drop label 30
  // (or its block) merely because the diamond's own targets are unique.
  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;
  Root.Children = {
      IfId,         AddLabel(30),      AddBasicBlock(30), AddLabel(50),
      AddBasicBlock(50), AddGoto(99),  AddLabel(98),      AddBasicBlock(98),
      AddLabel(99), AddBasicBlock(99), AddGoto(30)};
  NodeId PrebuiltRoot = Tree.addNode(std::move(Root));

  NodeId RootId = finalizeInjectedRoot(Cfg, Tree, PrebuiltRoot);
  assert(RootId != InvalidNodeId);
  assert(treeLabelCount(Tree, RootId, 30) == 1);
  assert(treeGotoTargetCount(Tree, RootId, 30) == 1);
  assertAllGotoTargetsHaveLabels(Tree, RootId);
}

void testCleanupGotoDiamondFoldsWithoutExternalTarget() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {}));
  Cfg.addBlock(block(50, {99}));
  Cfg.addBlock(block(98, {99}));
  Cfg.addBlock(block(99, {}));

  StructuredTree Tree;
  auto AddLabel = [&](BlockId Block) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Label;
    Node.Block = Block;
    return Tree.addNode(std::move(Node));
  };
  auto AddBasicBlock = [&](BlockId Block) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::BasicBlock;
    Node.Block = Block;
    return Tree.addNode(std::move(Node));
  };
  auto AddGoto = [&](BlockId Target) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Goto;
    Node.Target = Target;
    return Tree.addNode(std::move(Node));
  };

  StructuredNode IfNode;
  IfNode.Kind = StructuredNodeKind::If;
  IfNode.Then = AddGoto(98);
  IfNode.Else = AddGoto(50);
  NodeId IfId = Tree.addNode(std::move(IfNode));

  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;
  Root.Children = {IfId,          AddLabel(30),     AddBasicBlock(30),
                   AddLabel(50),  AddBasicBlock(50), AddGoto(99),
                   AddLabel(98),  AddBasicBlock(98), AddLabel(99),
                   AddBasicBlock(99)};
  NodeId PrebuiltRoot = Tree.addNode(std::move(Root));

  NodeId RootId = finalizeInjectedRoot(Cfg, Tree, PrebuiltRoot);
  assert(RootId != InvalidNodeId);
  assert(treeKindCount(Tree, RootId, StructuredNodeKind::Goto) == 0);
  assert(treeLabelCount(Tree, RootId, 30) == 0);
  assert(treeBlockCount(Tree, RootId, 30) == 0);
  assert(treeLabelCount(Tree, RootId, 50) == 0);
  assert(treeGotoTargetCount(Tree, RootId, 50) == 0);
  assert(treeLabelCount(Tree, RootId, 98) == 0);
  assert(treeGotoTargetCount(Tree, RootId, 98) == 0);
  assert(treeBlockCount(Tree, RootId, 50) == 1);
  assert(treeBlockCount(Tree, RootId, 98) == 1);
  assert(treeLabelCount(Tree, RootId, 99) == 1);
  assert(treeBlockCount(Tree, RootId, 99) == 1);

  const StructuredNode *FoldedIf =
      findFirstNodeOfKind(Tree, RootId, StructuredNodeKind::If);
  assert(FoldedIf != nullptr);
  const StructuredNode *ThenSeq = Tree.getNode(FoldedIf->Then);
  const StructuredNode *ElseSeq = Tree.getNode(FoldedIf->Else);
  assert(ThenSeq != nullptr && ThenSeq->Kind == StructuredNodeKind::Sequence &&
         ThenSeq->Children.size() == 1);
  assert(ElseSeq != nullptr && ElseSeq->Kind == StructuredNodeKind::Sequence &&
         ElseSeq->Children.size() == 1);
  const StructuredNode *ThenBody = Tree.getNode(ThenSeq->Children.front());
  const StructuredNode *ElseBody = Tree.getNode(ElseSeq->Children.front());
  assert(ThenBody != nullptr && ThenBody->Kind == StructuredNodeKind::BasicBlock &&
         ThenBody->Block == 98);
  assert(ElseBody != nullptr && ElseBody->Kind == StructuredNodeKind::BasicBlock &&
         ElseBody->Block == 50);
  assertAllGotoTargetsHaveLabels(Tree, RootId);
}

void testCleanupGotoDiamondKeepsTargetedSyntheticBasicBlockInDroppedPrefix() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {}));
  Cfg.addBlock(block(50, {99}));
  Cfg.addBlock(block(98, {99}));
  Cfg.addBlock(block(99, {}));

  StructuredTree Tree;
  auto AddLabel = [&](BlockId Block) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Label;
    Node.Block = Block;
    return Tree.addNode(std::move(Node));
  };
  auto AddBasicBlock = [&](BlockId Block) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::BasicBlock;
    Node.Block = Block;
    return Tree.addNode(std::move(Node));
  };
  auto AddGoto = [&](BlockId Target) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Goto;
    Node.Target = Target;
    return Tree.addNode(std::move(Node));
  };

  StructuredNode IfNode;
  IfNode.Kind = StructuredNodeKind::If;
  IfNode.Then = AddGoto(98);
  IfNode.Else = AddGoto(50);
  NodeId IfId = Tree.addNode(std::move(IfNode));

  // Same shape as above, but the dropped prefix only has BasicBlock(30) with
  // no explicit Label(30). The renderer still emits a synthetic label at that
  // basic block because Goto(30) targets block 30, so folding must keep it.
  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;
  Root.Children = {IfId,          AddBasicBlock(30), AddLabel(50),
                   AddBasicBlock(50), AddGoto(99),    AddLabel(98),
                   AddBasicBlock(98), AddLabel(99),   AddBasicBlock(99),
                   AddGoto(30)};
  NodeId PrebuiltRoot = Tree.addNode(std::move(Root));

  NodeId RootId = finalizeInjectedRoot(Cfg, Tree, PrebuiltRoot);
  assert(RootId != InvalidNodeId);
  assert(treeLabelCount(Tree, RootId, 30) == 0);
  assert(treeBlockCount(Tree, RootId, 30) == 1);
  assert(treeGotoTargetCount(Tree, RootId, 30) == 1);
  assert(treeLabelCount(Tree, RootId, 50) == 1);
  assert(treeLabelCount(Tree, RootId, 98) == 1);
}

void testCleanupGotoDiamondIgnoresOrphanAndCfgOnlyTargets() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {30, 50}));
  Cfg.addBlock(block(30, {99}));
  Cfg.addBlock(block(50, {99}));
  Cfg.addBlock(block(98, {99}));
  Cfg.addBlock(block(99, {}));

  StructuredTree Tree;
  auto AddLabel = [&](BlockId Block) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Label;
    Node.Block = Block;
    return Tree.addNode(std::move(Node));
  };
  auto AddBasicBlock = [&](BlockId Block) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::BasicBlock;
    Node.Block = Block;
    return Tree.addNode(std::move(Node));
  };
  auto AddGoto = [&](BlockId Target) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Goto;
    Node.Target = Target;
    return Tree.addNode(std::move(Node));
  };

  StructuredNode IfNode;
  IfNode.Kind = StructuredNodeKind::If;
  IfNode.Then = AddGoto(98);
  IfNode.Else = AddGoto(50);
  NodeId IfId = Tree.addNode(std::move(IfNode));

  // Neither the orphan Goto(30) nor the CFG-only Branch successor 30 is
  // reachable from RootId, so neither may block the fold.
  (void)AddGoto(30);
  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;
  Root.Children = {IfId,          AddLabel(30),     AddBasicBlock(30),
                   AddLabel(50),  AddBasicBlock(50), AddGoto(99),
                   AddLabel(98),  AddBasicBlock(98), AddLabel(99),
                   AddBasicBlock(99)};
  NodeId PrebuiltRoot = Tree.addNode(std::move(Root));

  NodeId RootId = finalizeInjectedRoot(Cfg, Tree, PrebuiltRoot);
  assert(RootId != InvalidNodeId);
  assert(treeKindCount(Tree, RootId, StructuredNodeKind::Goto) == 0);
  assert(treeLabelCount(Tree, RootId, 30) == 0);
  assert(treeBlockCount(Tree, RootId, 30) == 0);
  assert(treeLabelCount(Tree, RootId, 50) == 0);
  assert(treeLabelCount(Tree, RootId, 98) == 0);
  assert(treeBlockCount(Tree, RootId, 50) == 1);
  assert(treeBlockCount(Tree, RootId, 98) == 1);
}

void testCleanupGotoDiamondRejectsFallbackImplicitDroppedTarget() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {30, 99}));
  Cfg.addBlock(block(30, {99}));
  Cfg.addBlock(block(50, {99}));
  Cfg.addBlock(block(98, {99}));
  Cfg.addBlock(block(99, {}));

  StructuredTree Tree;
  auto AddLabel = [&](BlockId Block) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Label;
    Node.Block = Block;
    return Tree.addNode(std::move(Node));
  };
  auto AddBasicBlock = [&](BlockId Block) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::BasicBlock;
    Node.Block = Block;
    return Tree.addNode(std::move(Node));
  };
  auto AddGoto = [&](BlockId Target) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Goto;
    Node.Target = Target;
    return Tree.addNode(std::move(Node));
  };

  // A fallback If renders its implicit CFG successors as direct gotos. Its
  // first successor is 30, so dropping label 30 from the diamond prefix would
  // leave that rendered goto undeclared.
  StructuredNode FallbackIf;
  FallbackIf.Kind = StructuredNodeKind::If;
  FallbackIf.Block = 0;
  FallbackIf.Condition = PayloadRef{1};
  NodeId FallbackIfId = Tree.addNode(std::move(FallbackIf));

  StructuredNode IfNode;
  IfNode.Kind = StructuredNodeKind::If;
  IfNode.Then = AddGoto(98);
  IfNode.Else = AddGoto(50);
  NodeId IfId = Tree.addNode(std::move(IfNode));

  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;
  Root.Children = {FallbackIfId, IfId,          AddLabel(30),
                   AddBasicBlock(30), AddLabel(50), AddBasicBlock(50),
                   AddGoto(99),       AddLabel(98), AddBasicBlock(98),
                   AddLabel(99),      AddBasicBlock(99)};
  NodeId PrebuiltRoot = Tree.addNode(std::move(Root));

  NodeId RootId = finalizeInjectedRoot(Cfg, Tree, PrebuiltRoot);
  assert(RootId != InvalidNodeId);
  assert(treeLabelCount(Tree, RootId, 30) == 1);
  assert(treeBlockCount(Tree, RootId, 30) == 1);
  assert(treeLabelCount(Tree, RootId, 50) == 1);
  assert(treeGotoTargetCount(Tree, RootId, 50) == 1);
  assert(treeLabelCount(Tree, RootId, 98) == 1);
  assert(treeGotoTargetCount(Tree, RootId, 98) == 1);
}

void testCleanupGotoDiamondCountsSharedDagSubtreeReferences() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {}));
  Cfg.addBlock(block(50, {99}));
  Cfg.addBlock(block(98, {99}));
  Cfg.addBlock(block(99, {}));

  StructuredTree Tree;
  auto AddLabel = [&](BlockId Block) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Label;
    Node.Block = Block;
    return Tree.addNode(std::move(Node));
  };
  auto AddBasicBlock = [&](BlockId Block) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::BasicBlock;
    Node.Block = Block;
    return Tree.addNode(std::move(Node));
  };
  auto AddGoto = [&](BlockId Target) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Goto;
    Node.Target = Target;
    return Tree.addNode(std::move(Node));
  };

  StructuredNode IfNode;
  IfNode.Kind = StructuredNodeKind::If;
  IfNode.Then = AddGoto(98);
  IfNode.Else = AddGoto(50);
  NodeId IfId = Tree.addNode(std::move(IfNode));

  // The same If subtree is additionally shared by both branches of a trailing
  // If, so it is rendered three times from RootId. Every occurrence
  // contributes references to blocks 50/98, so the diamond must not fold.
  StructuredNode SharedIf;
  SharedIf.Kind = StructuredNodeKind::If;
  SharedIf.Then = IfId;
  SharedIf.Else = IfId;
  NodeId SharedIfId = Tree.addNode(std::move(SharedIf));

  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;
  Root.Children = {IfId,          AddLabel(30),     AddBasicBlock(30),
                   AddLabel(50),  AddBasicBlock(50), AddGoto(99),
                   AddLabel(98),  AddBasicBlock(98), AddLabel(99),
                   AddBasicBlock(99), SharedIfId};
  NodeId PrebuiltRoot = Tree.addNode(std::move(Root));

  NodeId RootId = finalizeInjectedRoot(Cfg, Tree, PrebuiltRoot);
  assert(RootId != InvalidNodeId);
  assert(treeKindCount(Tree, RootId, StructuredNodeKind::If) == 4);
  assert(treeGotoTargetCount(Tree, RootId, 50) == 3);
  assert(treeGotoTargetCount(Tree, RootId, 98) == 3);
  assert(treeLabelCount(Tree, RootId, 50) == 1);
  assert(treeLabelCount(Tree, RootId, 98) == 1);
}

void testGotoStructurerOverlayFallthroughSyntheticAndChildBlocks() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 3}));
  Cfg.addBlock(branchBlock(1, {2, 3}));
  Cfg.addBlock(branchBlock(2, {1, 3}));
  CFGBlock Fallthrough = block(3, {4});
  Fallthrough.Terminator = TerminatorKind::Fallthrough;
  Cfg.addBlock(std::move(Fallthrough));
  CFGBlock Synthetic = block(4, {5});
  Synthetic.Terminator = TerminatorKind::Fallthrough;
  Synthetic.Origin = CFGBlockOrigin::Synthetic;
  Synthetic.CopyKind = CFGBlockCopyKind::SyntheticGoto;
  Synthetic.SyntheticTarget = 3;
  Cfg.addBlock(std::move(Synthetic));
  CFGBlock ReturnBlock = block(5, {});
  ReturnBlock.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(ReturnBlock));

  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  const Region *RootRegion = Regions.getRegion(Regions.root());
  assert(RootRegion != nullptr && !RootRegion->Children.empty());

  StructuredTree Tree = GotoStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  for (BlockId Id = 0; Id < 6; ++Id) {
    assert(treeBlockCount(Tree, Tree.root(), Id) == 1);
    assert(treeLabelCount(Tree, Tree.root(), Id) == 1);
  }
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::If) == 3);
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Return) == 1);
  assert(treeGotoTargetCount(Tree, Tree.root(), 4) == 1);
  assert(treeContainsGotoTarget(Tree, Tree.root(), 3));
  assert(!treeContainsGotoTarget(Tree, Tree.root(), 5));
}

void testSAILRKeepsCollapsedTailBranchAfterNestedLoop() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(branchBlock(1, {12, 2}));
  Cfg.addBlock(branchBlock(2, {8, 3}));
  Cfg.addBlock(branchBlock(3, {6, 4}));
  Cfg.addBlock(branchBlock(4, {6, 5}));
  Cfg.addBlock(block(5, {6}));
  Cfg.addBlock(branchBlock(6, {7, 12}));
  Cfg.addBlock(branchBlock(7, {12, 8}));
  Cfg.addBlock(branchBlock(8, {9, 10}));
  Cfg.addBlock(block(9, {10}));
  Cfg.addBlock(branchBlock(10, {12, 11}));
  Cfg.addBlock(branchBlock(11, {12, 11}));
  Cfg.addBlock(branchBlock(12, {35, 13}));
  Cfg.addBlock(branchBlock(13, {20, 14}));
  Cfg.addBlock(branchBlock(14, {18, 15}));
  Cfg.addBlock(branchBlock(15, {16, 17}));
  Cfg.addBlock(branchBlock(16, {17, 20}));
  Cfg.addBlock(block(17, {16}));
  Cfg.addBlock(branchBlock(18, {20, 19}));
  Cfg.addBlock(branchBlock(19, {20, 19}));
  Cfg.addBlock(branchBlock(20, {34, 21}));
  Cfg.addBlock(branchBlock(21, {22, 23}));
  Cfg.addBlock(block(22, {23}));
  Cfg.addBlock(branchBlock(23, {26, 24}));
  Cfg.addBlock(branchBlock(24, {26, 36}));
  Cfg.addBlock(branchBlock(26, {33, 27}));
  Cfg.addBlock(branchBlock(27, {33, 28}));
  Cfg.addBlock(branchBlock(28, {30, 29}));
  Cfg.addBlock(branchBlock(29, {1, 30}));
  Cfg.addBlock(branchBlock(30, {32, 31}));
  Cfg.addBlock(branchBlock(31, {32, 1}));
  for (BlockId Id : {32, 33, 34, 35, 36}) {
    CFGBlock Exit = block(Id, {});
    Exit.Terminator = TerminatorKind::Return;
    Cfg.addBlock(std::move(Exit));
  }

  StructuredTree Tree = SAILRStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  for (BlockId Id = 0; Id <= 36; ++Id) {
    if (Id == 25) continue;
    assert(treeBlockCount(Tree, Tree.root(), Id) <= 1);
    assert(treeLabelCount(Tree, Tree.root(), Id) <= 1);
  }
  // Every block that is emitted as a basic block must appear exactly once;
  // a bare <=1 bound above would accept dropping the whole post-loop tail.
  for (BlockId Id : {0u, 1u, 2u, 3u, 4u, 5u, 6u, 7u, 8u, 9u, 10u, 11u, 12u,
                     13u, 14u, 15u, 17u, 18u, 19u, 20u, 21u, 22u, 23u, 24u,
                     26u, 27u, 28u, 29u, 30u, 31u, 32u, 33u}) {
    assert(treeBlockCount(Tree, Tree.root(), Id) == 1);
    assert(treeLabelCount(Tree, Tree.root(), Id) == 1);
  }
  assert(treeContainsBlockKind(Tree, Tree.root(), StructuredNodeKind::If, 12));
  assert(treeContainsBlockKind(Tree, Tree.root(), StructuredNodeKind::If, 20));
  assert(treeContainsBlockKind(Tree, Tree.root(), StructuredNodeKind::While,
                               16));
  assert(treeBlockCount(Tree, Tree.root(), 32) == 1);
  assert(treeLabelCount(Tree, Tree.root(), 32) == 1);
}

void testCollapseNodesFiltersStaleExternalSuccs() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  CFGBlock Return1 = block(1, {});
  Return1.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Return1));
  CFGBlock Return2 = block(2, {});
  Return2.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Return2));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2};

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  GraphNodeId BranchId = Graph.getNodeForBlock(0);
  GraphNodeId ReturnId = Graph.getNodeForBlock(1);
  assert(BranchId != InvalidGraphNodeId &&
         ReturnId != InvalidGraphNodeId);

  // Simulate a finalized child snapshot that still lists a block now absorbed
  // by this collapse, plus a duplicate entry for the real external target.
  MutableRegionNode *BranchNode = Graph.getNode(BranchId);
  assert(BranchNode != nullptr);
  BranchNode->ExternalSuccs = {1, 2, 2};

  GraphNodeId Collapsed =
      Graph.collapseNodes({BranchId, ReturnId}, 0, InvalidNodeId);
  const MutableRegionNode *Merged = Graph.getNode(Collapsed);
  assert(Merged != nullptr);
  assert((Merged->Blocks == std::vector<BlockId>{0, 1}));
  assert((Merged->ExternalSuccs == std::vector<BlockId>{2}));
  assert(Merged->TailBlock == 0);

  // When every stale ExternalSucc target is internal, the absorbed branch
  // member must not overwrite the later Return member's tail.
  StructuredCFG SingleSuccCfg;
  SingleSuccCfg.addBlock(branchBlock(0, {1}));
  CFGBlock Return = block(1, {});
  Return.Terminator = TerminatorKind::Return;
  SingleSuccCfg.addBlock(std::move(Return));

  Region SingleSuccRoot;
  SingleSuccRoot.Kind = RegionKind::Root;
  SingleSuccRoot.Head = 0;
  SingleSuccRoot.Blocks = {0, 1};

  MutableRegionGraph SingleSuccGraph =
      MutableRegionGraph::build(SingleSuccCfg, SingleSuccRoot);
  GraphNodeId SingleBranchId = SingleSuccGraph.getNodeForBlock(0);
  GraphNodeId SingleReturnId = SingleSuccGraph.getNodeForBlock(1);
  MutableRegionNode *SingleBranchNode = SingleSuccGraph.getNode(SingleBranchId);
  assert(SingleBranchId != InvalidGraphNodeId &&
         SingleReturnId != InvalidGraphNodeId && SingleBranchNode != nullptr);
  SingleBranchNode->ExternalSuccs = {1};

  GraphNodeId SingleCollapsed = SingleSuccGraph.collapseNodes(
      {SingleBranchId, SingleReturnId}, 0, InvalidNodeId);
  const MutableRegionNode *SingleMerged =
      SingleSuccGraph.getNode(SingleCollapsed);
  assert(SingleMerged != nullptr);
  assert(SingleMerged->ExternalSuccs.empty());
  assert(SingleMerged->TailBlock == 1);
}

void testCollapsePreservesReturnTailAfterVirtualizedBranchEdge() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  CFGBlock Return1 = block(1, {});
  Return1.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Return1));
  CFGBlock Return2 = block(2, {});
  Return2.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Return2));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2};

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  GraphNodeId BranchId = Graph.getNodeForBlock(0);
  GraphNodeId ReturnId = Graph.getNodeForBlock(1);
  GraphNodeId ExitId = Graph.getNodeForBlock(2);
  assert(BranchId != InvalidGraphNodeId && ReturnId != InvalidGraphNodeId &&
         ExitId != InvalidGraphNodeId);
  Graph.virtualizeEdge(BranchId, ExitId, VirtualEdgeKind::Goto);

  GraphNodeId Collapsed =
      Graph.collapseNodes({BranchId, ReturnId}, 0, InvalidNodeId);
  const MutableRegionNode *Merged = Graph.getNode(Collapsed);
  assert(Merged != nullptr);
  assert((Merged->Blocks == std::vector<BlockId>{0, 1}));
  assert(Merged->TailBlock == 1);

  StructuredTree Tree = PreVirtualizedEdgeStructurer(0, 2).structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  assert(treeBlockCount(Tree, Tree.root(), 0) == 1);
  assert(treeBlockCount(Tree, Tree.root(), 1) == 1);
  assert(treeBlockCount(Tree, Tree.root(), 2) == 1);
  assert(treeLabelCount(Tree, Tree.root(), 1) == 1);
  assert(!treeContainsBlockKind(Tree, Tree.root(), StructuredNodeKind::If, 0));
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Return) == 2);
}

void testVirtualizeEdgeClearsSourceExternalSuccs() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 3}));
  Cfg.addBlock(branchBlock(1, {2, 3}));
  Cfg.addBlock(block(2, {1}));
  CFGBlock Exit = block(3, {});
  Exit.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Exit));

  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  RegionId LoopId = InvalidRegionId;
  for (const Region &R : Regions.regions()) {
    if (R.Kind == RegionKind::NaturalLoop && R.Head == 1) {
      LoopId = R.Id;
      break;
    }
  }
  assert(LoopId != InvalidRegionId);
  OverlayManager Manager(std::move(Regions), Cfg);
  RegionOverlay *LoopOverlay = Manager.getRegion(LoopId);
  assert(LoopOverlay != nullptr && LoopOverlay->region() != nullptr);
  const Region &Loop = *LoopOverlay->region();

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, *LoopOverlay);
  GraphNodeId From = Graph.getNodeForBlock(1);
  GraphNodeId To = Graph.getNodeForBlock(3);
  assert(From != InvalidGraphNodeId && To != InvalidGraphNodeId);
  const MutableRegionNode *SourceBefore = Graph.getNode(From);
  assert(SourceBefore != nullptr);
  assert(SourceBefore->hasExternalSuccessor(3));
  assert(Graph.hasEdge(From, To));

  StructuredTree Tree;
  HintStructurer Structurer(From, To);
  assert(Structurer.virtualizeOneEdge(Cfg, Loop, Graph, Tree));
  const MutableRegionNode *SourceAfter = Graph.getNode(From);
  assert(SourceAfter != nullptr);
  assert(!SourceAfter->hasExternalSuccessor(3));
  assert(!Graph.hasEdge(From, To));
  assert(Graph.virtualEdges().size() == 1);
}

namespace {
class StaleTailFallbackStructurer : public PhoenixStructurer {
public:
  NodeId PrebuiltRoot = InvalidNodeId;

protected:
  bool analyzeAcyclic(const StructuredCFG &Cfg, const RegionTree &Regions,
                      const Region &R, MutableRegionGraph &Graph,
                      StructuredTree &Tree,
                      RegionOverlay *Overlay = nullptr) const override {
    (void)Cfg;
    (void)Regions;
    (void)R;
    (void)Overlay;
    if (!Seeded && PrebuiltRoot != InvalidNodeId) {
      Seeded = true;
      GraphNodeId Id1 = Graph.getNodeForBlock(1);
      GraphNodeId Id2 = Graph.getNodeForBlock(2);
      assert(Id1 != InvalidGraphNodeId && Id2 != InvalidGraphNodeId);
      GraphNodeId Merged = Graph.collapseNodes({Id1, Id2}, 1, PrebuiltRoot);
      MutableRegionNode *Node = Graph.getNode(Merged);
      assert(Node != nullptr);
      // Simulate a collapsed node whose TailBlock still points at an older
      // branch block already rendered in PrebuiltRoot while the real tail
      // block (2) has an unrendered Branch.
      Node->TailBlock = 1;
    }
    (void)Tree;
    return false;
  }

  bool lastResortRefinement(const StructuredCFG &Cfg, const Region &R,
                            MutableRegionGraph &Graph, StructuredTree &Tree,
                            RegionOverlay *Overlay = nullptr) const override {
    (void)Cfg;
    (void)R;
    (void)Graph;
    (void)Tree;
    (void)Overlay;
    // Exercise appendFallbackNode's stale TailBlock handling directly rather
    // than letting last-resort edge virtualization rewrite the source first.
    return false;
  }

private:
  mutable bool Seeded = false;
};
} // namespace

void testFallbackRendersBranchForStaleTailBlock() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(branchBlock(2, {3, 4}));
  CFGBlock Return3 = block(3, {});
  Return3.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Return3));
  CFGBlock Return4 = block(4, {});
  Return4.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Return4));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 1;
  Root.Blocks = {1, 2, 3, 4};

  StructuredTree Tree;
  StructuredNode ExistingIf;
  ExistingIf.Kind = StructuredNodeKind::If;
  ExistingIf.Block = 1;
  NodeId ExistingIfId = Tree.addNode(std::move(ExistingIf));
  StructuredNode Prebuilt;
  Prebuilt.Kind = StructuredNodeKind::Sequence;
  Prebuilt.Children.push_back(ExistingIfId);
  NodeId PrebuiltRoot = Tree.addNode(std::move(Prebuilt));

  StaleTailFallbackStructurer Structurer;
  Structurer.PrebuiltRoot = PrebuiltRoot;
  NodeId RootId = Structurer.structureRegion(Cfg, Root, Tree);
  assert(RootId != InvalidNodeId);
  // The fallback must render the real tail block's Branch as an If instead of
  // treating the stale already-rendered tail as sufficient and appending only
  // bare control transfers.
  assert(treeContainsBlockKind(Tree, RootId, StructuredNodeKind::If, 2));
}

void testNaturalLoopExternalBranchConditionsStayRendered() {
  // Natural loop with a chain of conditional revert guards whose shared
  // Unreachable terminals have an outside predecessor (entry block 0), so
  // H1-a cannot absorb them.  The loop head carries a statement and its
  // non-terminal external exit 80 has only a loop predecessor, which forces
  // lastResort edge virtualization instead of a direct while reduction.
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {1, 3, 5, 7, 81, 82}));
  CFGBlock Head = branchBlock(1, {2, 80});
  Head.Statements.push_back({1});
  Cfg.addBlock(std::move(Head));
  Cfg.addBlock(branchBlock(2, {3, 4}));
  CFGBlock Revert3 = block(3, {});
  Revert3.Terminator = TerminatorKind::Unreachable;
  Cfg.addBlock(std::move(Revert3));
  Cfg.addBlock(branchBlock(4, {5, 6}));
  CFGBlock Revert5 = block(5, {});
  Revert5.Terminator = TerminatorKind::Unreachable;
  Cfg.addBlock(std::move(Revert5));
  Cfg.addBlock(branchBlock(6, {7, 8}));
  CFGBlock Revert7 = block(7, {});
  Revert7.Terminator = TerminatorKind::Unreachable;
  Cfg.addBlock(std::move(Revert7));
  Cfg.addBlock(block(8, {1}));
  Cfg.addBlock(branchBlock(80, {81, 82}));
  CFGBlock Exit81 = block(81, {});
  Exit81.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Exit81));
  CFGBlock Exit82 = block(82, {});
  Exit82.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Exit82));

  StructuredTree Tree = PhoenixStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  assert(treeContainsBlockKind(Tree, Tree.root(), StructuredNodeKind::If, 2));
  assert(treeContainsBlockKind(Tree, Tree.root(), StructuredNodeKind::If, 4));
  assert(treeContainsBlockKind(Tree, Tree.root(), StructuredNodeKind::If, 6));
}

bool treeContainsBreakTarget(const StructuredTree &Tree, NodeId Id,
                            BlockId Target) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if ((Node->Kind == StructuredNodeKind::Break ||
       Node->Kind == StructuredNodeKind::Continue) &&
      Node->Target == Target) {
    return true;
  }
  for (NodeId Child : Node->Children) {
    if (treeContainsBreakTarget(Tree, Child, Target)) {
      return true;
    }
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    if (treeContainsBreakTarget(Tree, Case.Body, Target)) {
      return true;
    }
  }
  return treeContainsBreakTarget(Tree, Node->Then, Target) ||
         treeContainsBreakTarget(Tree, Node->Else, Target) ||
         treeContainsBreakTarget(Tree, Node->Body, Target) ||
         treeContainsBreakTarget(Tree, Node->Default, Target);
}

void testNaturalLoopFallbackKeepsPrivateTerminalMembersReachable() {
  // Natural loop with a getopt-like head branch, a range-check branch and a
  // switch, plus two loop-private Unreachable terminal members absorbed by
  // H1-a: block 5 has a single predecessor (switch case) and block 17 has
  // multiple predecessors (the range-check branch and the switch default).
  // The loop cannot be reduced to a single loop node because of the switch,
  // so it exercises the PhoenixStructurer fallback assembly.
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  CFGBlock Head1 = branchBlock(1, {18, 2});
  Head1.Condition = PayloadRef{1001};
  Head1.Statements.push_back({1});
  Cfg.addBlock(std::move(Head1));
  CFGBlock Range2 = branchBlock(2, {17, 3});
  Range2.Condition = PayloadRef{1002};
  Cfg.addBlock(std::move(Range2));
  CFGBlock Switch3 = switchBlock(
      3, {17, 16, 15, 14, 13, 12, 11, 10, 9, 8, 7, 6, 5, 4});
  Switch3.Condition = PayloadRef{1003};
  for (std::size_t I = 0; I < Switch3.Cases.size(); ++I) {
    Switch3.Cases[I].Value = PayloadRef{1100 + I};
  }
  Cfg.addBlock(std::move(Switch3));
  Cfg.addBlock(block(4, {1}));
  CFGBlock Terminal5 = block(5, {});
  Terminal5.Terminator = TerminatorKind::Unreachable;
  Terminal5.Statements.push_back({2});
  Cfg.addBlock(std::move(Terminal5));
  for (BlockId Id = 6; Id <= 16; ++Id) {
    Cfg.addBlock(block(Id, {1}));
  }
  CFGBlock Terminal17 = block(17, {});
  Terminal17.Terminator = TerminatorKind::Unreachable;
  Terminal17.Statements.push_back({3});
  Cfg.addBlock(std::move(Terminal17));
  CFGBlock Follow18 = branchBlock(18, {19, 20});
  Follow18.Condition = PayloadRef{1018};
  Cfg.addBlock(std::move(Follow18));
  // Use a multi-block follow region so block 18 is represented as a separate
  // acyclic follow region (as in fortune's main path) while the loop region
  // still contains the switch and H1-a-absorbed private terminals.
  Cfg.addBlock(block(19, {21}));
  CFGBlock Return20 = block(20, {});
  Return20.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Return20));
  for (BlockId Id = 21; Id < 40; ++Id) {
    Cfg.addBlock(block(Id, {Id + 1}));
  }
  CFGBlock Return40 = block(40, {});
  Return40.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Return40));

  PhoenixStructurer StructurerImpl;
  Structurer &StructurerBase = StructurerImpl;
  StructuredCFG PostCfg;
  StructuredTree Tree = StructurerBase.structure(Cfg, &PostCfg);
  assert(Tree.root() != InvalidNodeId);
  // The loop-exit guard on block 1 and the range-check guard on block 2 must
  // both keep their condition, and the switch must remain structured.
  assert(treeContainsBlockKind(Tree, Tree.root(), StructuredNodeKind::If, 1));
  assert(treeContainsBlockKind(Tree, Tree.root(), StructuredNodeKind::If, 2));
  assert(treeContainsBlockKind(Tree, Tree.root(), StructuredNodeKind::Switch,
                               3));
  // The external follow block must be rendered and the loop exit must target
  // it through an actual control-transfer node rather than dropping the
  // conditional branch; the verifier then checks whole-function equivalence.
  assert(treeBlockCount(Tree, Tree.root(), 18) == 1);
  assert(treeContainsGotoTarget(Tree, Tree.root(), 18) ||
         treeContainsBreakTarget(Tree, Tree.root(), 18));
  cfgkat::VerifyResult Verify = cfgkat::verifyStructuredTreeEquivalence(
      Cfg, 0, PostCfg, Tree, cfgkat::VerifyMode::WholeFunction);
  assert(Verify.Error.empty());
  assert(Verify.Equivalent);
  // Loop-private terminal members absorbed by H1-a must be rendered exactly
  // once (inside the loop's labelled terminal sections), not duplicated or
  // hoisted unconditionally between the loop and the external follow block.
  assert(treeBlockCount(Tree, Tree.root(), 5) == 1);
  assert(treeBlockCount(Tree, Tree.root(), 17) == 1);
}

void testCritical1EarlyRevertLoopPreservesReturn() {
  // Critical 1 reproduction: if (a == 0) { while (b == 0) { ... } return 7; }
  // with loop-private Unreachable revert guards.  The absorbed terminal leaves
  // must stay inside the loop body and must not become the collapsed loop
  // node's TailBlock or emit an extra unconditional Unreachable after the
  // loop, which used to hide the normal `return 7` exit.
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 7}));
  Cfg.addBlock(branchBlock(1, {2, 7}));
  Cfg.addBlock(branchBlock(2, {3, 8}));
  Cfg.addBlock(branchBlock(3, {4, 9}));
  Cfg.addBlock(block(4, {1}));
  CFGBlock Exit7 = block(7, {});
  Exit7.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Exit7));
  CFGBlock Revert8 = block(8, {});
  Revert8.Terminator = TerminatorKind::Unreachable;
  Cfg.addBlock(std::move(Revert8));
  CFGBlock Revert9 = block(9, {});
  Revert9.Terminator = TerminatorKind::Unreachable;
  Cfg.addBlock(std::move(Revert9));

  StructuredTree Tree = PhoenixStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  assert(treeContainsBlockKind(Tree, Tree.root(), StructuredNodeKind::While,
                               1));
  assert(treeBlockCount(Tree, Tree.root(), 7) == 1);
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Unreachable) ==
         2);
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Return) == 1);
}

void testFallbackRendersSwitchForStaleTailBlock() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(switchBlock(2, {3, 4}));
  CFGBlock Return3 = block(3, {});
  Return3.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Return3));
  CFGBlock Return4 = block(4, {});
  Return4.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Return4));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 1;
  Root.Blocks = {1, 2, 3, 4};

  StructuredTree Tree;
  StructuredNode ExistingIf;
  ExistingIf.Kind = StructuredNodeKind::If;
  ExistingIf.Block = 1;
  NodeId ExistingIfId = Tree.addNode(std::move(ExistingIf));
  StructuredNode Prebuilt;
  Prebuilt.Kind = StructuredNodeKind::Sequence;
  Prebuilt.Children.push_back(ExistingIfId);
  NodeId PrebuiltRoot = Tree.addNode(std::move(Prebuilt));

  StaleTailFallbackStructurer Structurer;
  Structurer.PrebuiltRoot = PrebuiltRoot;
  NodeId RootId = Structurer.structureRegion(Cfg, Root, Tree);
  assert(RootId != InvalidNodeId);
  // The stale TailBlock correction must also recognize the real Switch tail
  // and emit the Switch even though the prebuilt root already renders control
  // at the stale tail block.
  assert(treeContainsBlockKind(Tree, RootId, StructuredNodeKind::Switch, 2));
}
