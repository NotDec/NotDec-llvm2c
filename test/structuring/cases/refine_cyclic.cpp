// cyclic refinement（自然循环 -> do/while、break/continue）
//
// 用例来自原 structuring_analysis_test.cpp；夹具在
// structuring_analysis_test_helpers.h，调用顺序在 main 里保持原样。

#include "structuring_analysis_test_helpers.h"

void testNaturalLoopKeepsExternalFollow() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 3}));

  // The loop header carries statements (the real case loads and tests the
  // next value there), so the loop is a do/while whose body renders the
  // header block instead of folding it into the while condition.
  CFGBlock Header = branchBlock(1, {3, 2});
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
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Goto) == 0);

  // Exactly one rendering per block: the duplicate came from the loop region
  // absorbing the placeholder that models its exit.
  for (BlockId Id = 0; Id < 4; ++Id) {
    assert(treeBlockCount(Tree, Tree.root(), Id) == 1);
  }
}
void testMergedNaturalLoopKeepsAllLatchPaths() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 5}));
  Cfg.addBlock(branchBlock(1, {2, 3}));
  Cfg.addBlock(block(2, {0}));
  Cfg.addBlock(branchBlock(3, {5, 4}));
  Cfg.addBlock(block(4, {0}));
  Cfg.addBlock(block(5, {}));

  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  const Region *Root = Regions.getRegion(Regions.root());
  assert(Root != nullptr);
  assert(Root->Children.size() == 1);

  const Region *Loop = Regions.getRegion(Root->Children.front());
  assert(Loop != nullptr);
  assert(Loop->Kind == RegionKind::NaturalLoop);
  assert(Loop->Head == 0);
  assert(Loop->Blocks == std::vector<BlockId>({0, 1, 2, 3, 4}));
  assert(Loop->Successors == std::vector<BlockId>({5}));
  assert(Loop->Follow == 5);
}
void testRefineCyclicReducesGraphNaturalLoop() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(branchBlock(1, {2, 4}));
  Cfg.addBlock(branchBlock(2, {3, 4}));
  Cfg.addBlock(block(3, {1}));
  Cfg.addBlock(block(4, {}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3, 4};

  RegionTree Regions;
  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  StructuredTree Tree;
  TestPhoenixStructurer Structurer;

  assert(Structurer.refineCyclic(Cfg, Regions, Root, Graph, Tree));
  std::vector<GraphNodeId> Active = Graph.activeNodes();
  assert(Active.size() == 3);

  bool FoundLoop = false;
  for (GraphNodeId Id : Active) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    assert(Node != nullptr);
    if (Node->StructuredRoot == InvalidNodeId) {
      continue;
    }
    const StructuredNode *RootNode = Tree.getNode(Node->StructuredRoot);
    assert(RootNode != nullptr);
    if (RootNode->Kind == StructuredNodeKind::While) {
      FoundLoop = true;
      assert(RootNode->Block == 1);
      assert(Node->Succs.size() == 1);
      const MutableRegionNode *Follow = Graph.getNode(Node->Succs.front());
      assert(Follow != nullptr);
      assert(!Follow->Blocks.empty());
      assert(Follow->Blocks.front() == 4);
    }
  }
  assert(FoundLoop);
}
void testRefineCyclicMergesMultipleLatches() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(branchBlock(1, {2, 5}));
  Cfg.addBlock(branchBlock(2, {3, 4}));
  Cfg.addBlock(block(3, {1}));
  Cfg.addBlock(block(4, {1}));
  Cfg.addBlock(block(5, {}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3, 4, 5};

  RegionTree Regions;
  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  StructuredTree Tree;
  TestPhoenixStructurer Structurer;

  assert(Structurer.refineCyclic(Cfg, Regions, Root, Graph, Tree));

  bool FoundLoop = false;
  for (GraphNodeId Id : Graph.activeNodes()) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    assert(Node != nullptr);
    if (Node->StructuredRoot == InvalidNodeId) {
      continue;
    }
    const StructuredNode *RootNode = Tree.getNode(Node->StructuredRoot);
    assert(RootNode != nullptr);
    if (RootNode->Kind == StructuredNodeKind::While) {
      FoundLoop = true;
      assert(std::find(Node->Blocks.begin(), Node->Blocks.end(), 3) !=
             Node->Blocks.end());
      assert(std::find(Node->Blocks.begin(), Node->Blocks.end(), 4) !=
             Node->Blocks.end());
    }
  }
  assert(FoundLoop);
}
void testRefineCyclicVirtualizesExtraContinues() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(branchBlock(1, {2, 5}));
  Cfg.addBlock(branchBlock(2, {3, 4}));
  Cfg.addBlock(block(3, {1}));
  Cfg.addBlock(block(4, {1}));
  Cfg.addBlock(block(5, {}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3, 4, 5};

  RegionTree Regions;
  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  StructuredTree Tree;
  TestPhoenixStructurer Structurer;

  assert(Structurer.refineCyclic(Cfg, Regions, Root, Graph, Tree));
  assert(Graph.virtualEdges().size() == 1);
  assert(Graph.virtualEdges().front().Kind == VirtualEdgeKind::Continue);
  assert(Graph.virtualEdges().front().FromBlock == 4);
  assert(Graph.virtualEdges().front().ToBlock == 1);
}
void testRefineCyclicSkipsSwitchSourceContinueRewrite() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(branchBlock(1, {2, 5}));
  Cfg.addBlock(branchBlock(2, {3, 4}));
  Cfg.addBlock(block(3, {1}));
  Cfg.addBlock(block(4, {1}));
  Cfg.addBlock(block(5, {}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3, 4, 5};

  RegionTree Regions;
  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  StructuredTree Tree;
  StructuredNode SwitchRoot;
  SwitchRoot.Kind = StructuredNodeKind::Switch;
  SwitchRoot.Block = 4;
  NodeId SwitchRootId = Tree.addNode(std::move(SwitchRoot));
  Graph.setStructuredRoot(Graph.getNodeForBlock(4), SwitchRootId);

  TestPhoenixStructurer Structurer;

  assert(Structurer.refineCyclic(Cfg, Regions, Root, Graph, Tree));
  assert(Graph.virtualEdges().size() == 1);
  assert(Graph.virtualEdges().front().Kind == VirtualEdgeKind::Continue);
  assert(Graph.virtualEdges().front().FromBlock == 4);
  const MutableRegionNode *Source =
      Graph.getNode(Graph.virtualEdges().front().From);
  assert(Source != nullptr);
  assert(Source->StructuredRoot == SwitchRootId);
}
void testRefineCyclicBuildsDoWhileFromLatchCondition() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(branchBlock(2, {1, 3}));
  Cfg.addBlock(block(3, {}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3};

  RegionTree Regions;
  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  StructuredTree Tree;
  TestPhoenixStructurer Structurer;

  assert(Structurer.refineCyclic(Cfg, Regions, Root, Graph, Tree));

  bool FoundLoop = false;
  for (GraphNodeId Id : Graph.activeNodes()) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    assert(Node != nullptr);
    if (Node->StructuredRoot == InvalidNodeId) {
      continue;
    }
    const StructuredNode *RootNode = Tree.getNode(Node->StructuredRoot);
    assert(RootNode != nullptr);
    if (RootNode->Kind == StructuredNodeKind::DoWhile) {
      FoundLoop = true;
      assert(RootNode->Block == 2);
      assert(Node->Succs.size() == 1);
      const MutableRegionNode *Follow = Graph.getNode(Node->Succs.front());
      assert(Follow != nullptr);
      assert(!Follow->Blocks.empty());
      assert(Follow->Blocks.front() == 3);
    }
  }
  assert(FoundLoop);
}
void testRefineCyclicStructuresHeaderExitLoopAsWhile() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(branchBlock(1, {2, 4}));
  Cfg.addBlock(branchBlock(2, {1, 3}));
  Cfg.addBlock(block(3, {}));
  Cfg.addBlock(block(4, {}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3, 4};

  RegionTree Regions;
  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  StructuredTree Tree;
  TestPhoenixStructurer Structurer;

  assert(Structurer.refineCyclic(Cfg, Regions, Root, Graph, Tree));

  bool FoundLoop = false;
  for (GraphNodeId Id : Graph.activeNodes()) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    assert(Node != nullptr);
    if (Node->StructuredRoot == InvalidNodeId) {
      continue;
    }
    const StructuredNode *RootNode = Tree.getNode(Node->StructuredRoot);
    assert(RootNode != nullptr);
    if (RootNode->Kind != StructuredNodeKind::While) {
      continue;
    }
    FoundLoop = true;
    assert(RootNode->Block == 1);
    assert(RootNode->BreakTarget == 4);
    assert(Node->Succs.size() == 1);
    const MutableRegionNode *Follow = Graph.getNode(Node->Succs.front());
    assert(Follow != nullptr);
    assert(!Follow->Blocks.empty());
    assert(Follow->Blocks.front() == 4);
  }
  assert(FoundLoop);

  // The non-follow exit keeps its edge as a virtualized break instead of being
  // dropped, so the body still renders "if (cond2) goto block_3;".
  assert(Graph.virtualEdges().size() == 1);
  assert(Graph.virtualEdges().front().FromBlock == 2);
  assert(Graph.virtualEdges().front().ToBlock == 3);
}
void testRefineCyclicBuildsDoWhileAfterIfJoin() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  Cfg.addBlock(block(1, {3}));
  Cfg.addBlock(block(2, {3}));
  Cfg.addBlock(branchBlock(3, {0, 4}));
  Cfg.addBlock(block(4, {}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3, 4};

  RegionTree Regions;
  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  StructuredTree Tree;
  TestPhoenixStructurer Structurer;

  assert(Structurer.refineCyclic(Cfg, Regions, Root, Graph, Tree));

  bool FoundLoop = false;
  for (GraphNodeId Id : Graph.activeNodes()) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    assert(Node != nullptr);
    if (Node->StructuredRoot == InvalidNodeId) {
      continue;
    }
    const StructuredNode *RootNode = Tree.getNode(Node->StructuredRoot);
    assert(RootNode != nullptr);
    if (RootNode->Kind == StructuredNodeKind::DoWhile) {
      FoundLoop = true;
      assert(RootNode->Block == 3);
      const StructuredNode *Body = Tree.getNode(RootNode->Body);
      assert(Body != nullptr);
      bool HasIf = false;
      for (NodeId Child : Body->Children) {
        const StructuredNode *ChildNode = Tree.getNode(Child);
        HasIf |= ChildNode != nullptr && ChildNode->Kind == StructuredNodeKind::If;
      }
      assert(HasIf);
    }
  }
  assert(FoundLoop);
}
void testStructureNaturalLoopKeepsDoWhileAfterIfJoin() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  Cfg.addBlock(block(1, {3}));
  Cfg.addBlock(block(2, {3}));
  Cfg.addBlock(branchBlock(3, {0, 4}));
  Cfg.addBlock(block(4, {}));

  Region Loop;
  Loop.Kind = RegionKind::NaturalLoop;
  Loop.Head = 0;
  Loop.Latch = 3;
  Loop.Successors = {4};
  Loop.Blocks = {0, 1, 2, 3};

  StructuredTree Tree;
  PhoenixStructurer Structurer;
  NodeId Root = Structurer.structureRegion(Cfg, Loop, Tree);
  const StructuredNode *RootNode = Tree.getNode(Root);
  assert(RootNode != nullptr);
  if (RootNode->Kind == StructuredNodeKind::Sequence &&
      !RootNode->Children.empty()) {
    RootNode = Tree.getNode(RootNode->Children.front());
  }
  assert(RootNode != nullptr);
  assert(RootNode->Kind == StructuredNodeKind::DoWhile);
}
void testRefineCyclicVirtualizesNonFollowExits() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(branchBlock(1, {2, 5}));
  Cfg.addBlock(branchBlock(2, {3, 6}));
  Cfg.addBlock(block(3, {1}));
  Cfg.addBlock(block(5, {}));
  Cfg.addBlock(block(6, {}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3, 5, 6};

  RegionTree Regions;
  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  StructuredTree Tree;
  TestPhoenixStructurer Structurer;

  assert(Structurer.refineCyclic(Cfg, Regions, Root, Graph, Tree));
  assert(Graph.virtualEdges().size() == 1);
  assert(Graph.virtualEdges().front().ToBlock == 6);

  bool FoundLoop = false;
  for (GraphNodeId Id : Graph.activeNodes()) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    assert(Node != nullptr);
    if (Node->StructuredRoot == InvalidNodeId) {
      continue;
    }
    const StructuredNode *RootNode = Tree.getNode(Node->StructuredRoot);
    assert(RootNode != nullptr);
    if (RootNode->Kind == StructuredNodeKind::While) {
      FoundLoop = true;
      assert(Node->Succs.size() == 1);
      const MutableRegionNode *Follow = Graph.getNode(Node->Succs.front());
      assert(Follow != nullptr);
      assert(!Follow->Blocks.empty());
      assert(Follow->Blocks.front() == 5);
    }
  }
  assert(FoundLoop);
}
void testRefineCyclicKeepsDanglingNonFollowExit() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(branchBlock(2, {3, 5}));
  Cfg.addBlock(branchBlock(3, {1, 6}));
  Cfg.addBlock(block(5, {}));
  Cfg.addBlock(block(6, {7}));
  Cfg.addBlock(block(7, {}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3, 5, 6, 7};

  RegionTree Regions;
  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  StructuredTree Tree;
  TestPhoenixStructurer Structurer;

  assert(Structurer.refineCyclic(Cfg, Regions, Root, Graph, Tree));

  // The loop {1,2,3} is a DoWhile whose latch (block 3) leaves to block 6, and
  // that exit is the follow.  The latch region's other exit (2 -> 5) targets a
  // dangling block with no successors, so it is kept as a virtual goto instead
  // of being folded into the follow.
  bool FoundLoop = false;
  for (GraphNodeId Id : Graph.activeNodes()) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    assert(Node != nullptr);
    if (Node->StructuredRoot == InvalidNodeId) {
      continue;
    }
    const StructuredNode *RootNode = Tree.getNode(Node->StructuredRoot);
    assert(RootNode != nullptr);
    if (RootNode->Kind != StructuredNodeKind::DoWhile) {
      continue;
    }
    FoundLoop = true;
    assert(RootNode->Block == 3);
    assert(Node->Succs.size() == 1);
    const MutableRegionNode *Follow = Graph.getNode(Node->Succs.front());
    assert(Follow != nullptr);
    assert(!Follow->Blocks.empty());
    assert(Follow->Blocks.front() == 6);
  }
  assert(FoundLoop);

  assert(Graph.virtualEdges().size() == 1);
  assert(Graph.virtualEdges().front().FromBlock == 2);
  assert(Graph.virtualEdges().front().ToBlock == 5);
}
void testRefineCyclicStructuresChildRegionMultipleSuccessors() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(branchBlock(2, {3, 5}));
  Cfg.addBlock(branchBlock(3, {1, 6}));
  Cfg.addBlock(block(5, {}));
  Cfg.addBlock(block(6, {}));

  Region Loop;
  Loop.Kind = RegionKind::NaturalLoop;
  Loop.Head = 1;
  Loop.Blocks = {1, 2, 3, 5, 6};

  RegionTree Regions;
  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Loop);
  StructuredTree Tree;
  TestPhoenixStructurer Structurer;

  assert(Structurer.refineCyclic(Cfg, Regions, Loop, Graph, Tree));
  assert(!Graph.virtualEdges().empty());
}
void testRefineCyclicPrefersMostCommonExitAsFollow() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(branchBlock(2, {3, 6}));
  Cfg.addBlock(branchBlock(3, {4, 5}));
  Cfg.addBlock(branchBlock(4, {1, 6}));
  Cfg.addBlock(block(5, {}));
  Cfg.addBlock(block(6, {}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3, 4, 5, 6};

  RegionTree Regions;
  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  StructuredTree Tree;
  TestPhoenixStructurer Structurer;

  assert(Structurer.refineCyclic(Cfg, Regions, Root, Graph, Tree));

  bool FoundLoop = false;
  for (GraphNodeId Id : Graph.activeNodes()) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    assert(Node != nullptr);
    if (Node->StructuredRoot == InvalidNodeId) {
      continue;
    }
    const StructuredNode *RootNode = Tree.getNode(Node->StructuredRoot);
    assert(RootNode != nullptr);
    if (RootNode->Kind != StructuredNodeKind::DoWhile) {
      continue;
    }
    FoundLoop = true;
    assert(RootNode->Block == 4);
    assert(Node->Succs.size() == 1);
    const MutableRegionNode *Follow = Graph.getNode(Node->Succs.front());
    assert(Follow != nullptr);
    assert(!Follow->Blocks.empty());
    // Block 6 is reachable from both the inner branch (2 -> 6) and the latch
    // (4 -> 6), so it is the most common exit and wins over block 5.
    assert(Follow->Blocks.front() == 6);
  }
  assert(FoundLoop);

  // The losing exit (3 -> 5) is kept as a virtual goto.
  assert(Graph.virtualEdges().size() == 1);
  assert(Graph.virtualEdges().front().FromBlock == 3);
  assert(Graph.virtualEdges().front().ToBlock == 5);
}
