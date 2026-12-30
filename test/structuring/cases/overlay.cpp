// Overlay / 区域视图（RegionOverlay、finalized child、可见后继）
//
// 用例来自原 structuring_analysis_test.cpp；夹具在
// structuring_analysis_test_helpers.h，调用顺序在 main 里保持原样。

#include "structuring_analysis_test_helpers.h"

void testOverlayVirtualizationReplacesSourceNode() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  Cfg.addBlock(block(1, {}));
  Cfg.addBlock(block(2, {}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2};

  RegionTree Regions;
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);
  OverlayManager Manager(std::move(Regions), Cfg);
  RegionOverlay *RootOverlay = Manager.root();
  assert(RootOverlay != nullptr);

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, *RootOverlay);
  GraphNodeId From = Graph.getNodeForBlock(0);
  GraphNodeId To = Graph.getNodeForBlock(2);
  StructuredTree Tree;
  HintStructurer Structurer(From, To);

  assert(Structurer.virtualizeOneEdge(Cfg, Root, Graph, Tree, RootOverlay));
  const MutableRegionNode *Source = Graph.getNode(From);
  assert(Source != nullptr);
  assert(Source->StructuredRoot != InvalidNodeId);
  OverlayNodeKey Structured =
      OverlayNodeKey::structured(Source->StructuredRoot, RootId);
  assert(Source->SourceNodes == std::vector<OverlayNodeKey>({Structured}));

  const std::vector<OverlayMember> &Members = Manager.members(RootId);
  auto StructuredIt = std::find_if(
      Members.begin(), Members.end(), [&](const OverlayMember &Member) {
        return Member.Kind == OverlayMemberKind::Structured &&
               Manager.nodeKey(Member) == Structured;
      });
  assert(StructuredIt != Members.end());
  assert(std::find_if(Members.begin(), Members.end(),
                      [](const OverlayMember &Member) {
                        return Member.Kind == OverlayMemberKind::Block &&
                               Member.Block == 0;
                      }) == Members.end());

  std::vector<OverlayViewEdge> Edges =
      Manager.quotientEdges(RootId, /*IncludeSuccessors=*/true,
                            /*IncludeMarkedEdges=*/true);
  bool HasKeptEdge =
      std::find_if(Edges.begin(), Edges.end(), [&](const OverlayViewEdge &Edge) {
        return Edge.sourcesMember() && Manager.nodeKey(Edge.From) == Structured &&
               Edge.targetsMember() && Edge.To.Kind == OverlayMemberKind::Block &&
               Edge.To.Block == 1;
      }) != Edges.end();
  bool HasRemovedEdge =
      std::find_if(Edges.begin(), Edges.end(), [&](const OverlayViewEdge &Edge) {
        return Edge.sourcesMember() && Manager.nodeKey(Edge.From) == Structured &&
               Edge.targetsMember() && Edge.To.Kind == OverlayMemberKind::Block &&
               Edge.To.Block == 2;
      }) != Edges.end();
  assert(HasKeptEdge);
  assert(!HasRemovedEdge);
}
void testFinalizedChildKeepsPredecessorEdge() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));

  CFGBlock ReturnZero = block(1, {});
  ReturnZero.Terminator = TerminatorKind::Return;
  ReturnZero.Statements.push_back({41});
  Cfg.addBlock(std::move(ReturnZero));

  CFGBlock Header = branchBlock(2, {4, 3});
  Header.Statements.push_back({42});
  Cfg.addBlock(std::move(Header));

  CFGBlock Latch = branchBlock(3, {2, 4});
  Latch.Statements.push_back({43});
  Cfg.addBlock(std::move(Latch));

  CFGBlock LoopExit = block(4, {});
  LoopExit.Terminator = TerminatorKind::Return;
  LoopExit.Statements.push_back({44});
  Cfg.addBlock(std::move(LoopExit));

  StructuredTree Tree = PhoenixStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Goto) == 0);
  // The entry guard must stay an If; without the parent edge the loop child
  // vanished from its successor list and the terminal arm was folded flat.
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::If) >= 1);

  for (BlockId Id = 0; Id < 5; ++Id) {
    assert(treeBlockCount(Tree, Tree.root(), Id) == 1);
  }
}
void testRelativeQualityRejectsBackwardGotoTrade() {
  ControlFlowStructureCounter Initial;
  Initial.GotoTargets[20] = 1;
  Initial.OrderedLabels = {10, 20};

  ControlFlowStructureCounter Current;
  Current.GotoTargets[10] = 1;
  Current.OrderedLabels = {10, 20};

  assert(!improvesRelativeStructuringQuality(Initial, Current));
  assert(improvesRelativeStructuringQuality(Current, Initial));
}
void testRelativeQualityRejectsMoreGotoTargets() {
  ControlFlowStructureCounter Initial;
  Initial.GotoTargets[20] = 2;
  Initial.OrderedLabels = {10, 20};

  ControlFlowStructureCounter Current;
  Current.GotoTargets[10] = 1;
  Current.GotoTargets[20] = 1;
  Current.OrderedLabels = {10, 20};

  assert(!improvesRelativeStructuringQuality(Initial, Current));
}
void testRelativeQualityIgnoresInfiniteLoopsForAngrParity() {
  ControlFlowStructureCounter Initial;
  Initial.ForLoops = 1;

  ControlFlowStructureCounter Current;
  Current.InfiniteLoops = 1;

  assert(improvesRelativeStructuringQuality(Initial, Current));
}
void testVisibleRegionTreeOnlyIncludesFinalizedChildren() {
  RegionTree Regions;
  Region FirstChild;
  FirstChild.Kind = RegionKind::NaturalLoop;
  FirstChild.Head = 1;
  FirstChild.Blocks = {1};
  FirstChild.Successors = {3};
  RegionId FirstChildId = Regions.addRegion(FirstChild);
  Region SecondChild;
  SecondChild.Kind = RegionKind::NaturalLoop;
  SecondChild.Head = 2;
  SecondChild.Blocks = {2};
  RegionId SecondChildId = Regions.addRegion(SecondChild);
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2};
  Root.Children = {FirstChildId, SecondChildId};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions));
  RegionTree InitialVisible = Manager.visibleRegionTree();
  const Region *InitialRoot = InitialVisible.getRegion(RootId);
  assert(InitialRoot != nullptr);
  assert(InitialRoot->Children.empty());
  assert(Manager.finalizedChildren(RootId).empty());

  RegionOverlay *FirstChildOverlay = Manager.getRegion(FirstChildId);
  assert(FirstChildOverlay != nullptr);
  SuccessorSnapshot FirstChildSnapshot =
      FirstChildOverlay->snapshotSuccessors();
  assert(FirstChildSnapshot.Successors == std::vector<BlockId>({3}));
  assert(FirstChildSnapshot.NodeSuccessors ==
         std::vector<OverlayNodeKey>({OverlayNodeKey::block(3)}));
  FirstChildOverlay->finalize(42, FirstChildSnapshot);
  std::vector<FinalizedChildRegion> Finalized = Manager.finalizedChildren(RootId);
  assert(Finalized.size() == 1);
  assert(Finalized.front().RegionData != nullptr);
  assert(Finalized.front().RegionData->Id == FirstChildId);
  assert(Finalized.front().StructuredRoot == 42);
  assert(Finalized.front().Snapshot.Successors == std::vector<BlockId>({3}));
  assert(Finalized.front().Snapshot.NodeSuccessors ==
         std::vector<OverlayNodeKey>({OverlayNodeKey::block(3)}));

  RegionTree Visible = Manager.visibleRegionTree();
  const Region *VisibleRoot = Visible.getRegion(RootId);
  assert(VisibleRoot != nullptr);
  assert(VisibleRoot->Children == std::vector<RegionId>({FirstChildId}));

  FirstChildOverlay->dissolve();
  RegionTree DissolvedVisible = Manager.visibleRegionTree();
  const Region *DissolvedRoot = DissolvedVisible.getRegion(RootId);
  assert(DissolvedRoot != nullptr);
  assert(DissolvedRoot->Children.empty());
  assert(Manager.finalizedChildren(RootId).empty());

  std::size_t Checkpoint = Manager.checkpoint();
  FirstChildOverlay->finalize(42, FirstChildSnapshot);
  assert(!Manager.finalizedChildren(RootId).empty());
  Manager.rollback(Checkpoint);
  Manager.commit(Checkpoint);
  assert(Manager.finalizedChildren(RootId).empty());
}
void testOverlayManagerInitialMembersMatchRegionTree() {
  RegionTree Regions;
  Region Child;
  Child.Kind = RegionKind::NaturalLoop;
  Child.Head = 1;
  Child.Blocks = {1, 2};
  RegionId ChildId = Regions.addRegion(Child);
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3};
  Root.Children = {ChildId};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions));
  assert(Manager.parentOf(ChildId) == RootId);
  assert(Manager.ownerOf(0) == RootId);
  assert(Manager.ownerOf(1) == ChildId);
  assert(Manager.ownerOf(2) == ChildId);
  assert(Manager.ownerOf(3) == RootId);

  const std::vector<OverlayMember> &RootMembers = Manager.members(RootId);
  assert(RootMembers.size() == 3);
  assert(RootMembers[0].Kind == OverlayMemberKind::Region);
  assert(RootMembers[0].Region == ChildId);
  assert(RootMembers[1].Kind == OverlayMemberKind::Block);
  assert(RootMembers[1].Block == 0);
  assert(RootMembers[2].Kind == OverlayMemberKind::Block);
  assert(RootMembers[2].Block == 3);

  const std::vector<OverlayMember> &ChildMembers = Manager.members(ChildId);
  assert(ChildMembers.size() == 2);
  assert(ChildMembers[0].Kind == OverlayMemberKind::Block);
  assert(ChildMembers[0].Block == 1);
  assert(ChildMembers[1].Kind == OverlayMemberKind::Block);
  assert(ChildMembers[1].Block == 2);
}
void testOverlayManagerFinalizeAndDissolveUpdateMembers() {
  RegionTree Regions;
  Region Child;
  Child.Kind = RegionKind::NaturalLoop;
  Child.Head = 1;
  Child.Blocks = {1, 2};
  RegionId ChildId = Regions.addRegion(Child);
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3};
  Root.Children = {ChildId};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions));
  RegionOverlay *ChildOverlay = Manager.getRegion(ChildId);
  assert(ChildOverlay != nullptr);

  std::size_t Checkpoint = Manager.checkpoint();
  ChildOverlay->finalize(42, SuccessorSnapshot{{3}});
  const std::vector<OverlayMember> &FinalizedRootMembers =
      Manager.members(RootId);
  assert(FinalizedRootMembers.size() == 3);
  assert(FinalizedRootMembers[0].Kind == OverlayMemberKind::Structured);
  assert(FinalizedRootMembers[0].Region == ChildId);
  assert(FinalizedRootMembers[0].StructuredRoot == 42);
  Manager.rollback(Checkpoint);
  Manager.commit(Checkpoint);
  assert(Manager.members(RootId).front().Kind == OverlayMemberKind::Region);

  Checkpoint = Manager.checkpoint();
  ChildOverlay->dissolve();
  const std::vector<OverlayMember> &DissolvedRootMembers =
      Manager.members(RootId);
  assert(DissolvedRootMembers.size() == 4);
  assert(DissolvedRootMembers[0].Kind == OverlayMemberKind::Block);
  assert(DissolvedRootMembers[0].Block == 1);
  assert(DissolvedRootMembers[1].Kind == OverlayMemberKind::Block);
  assert(DissolvedRootMembers[1].Block == 2);
  assert(Manager.ownerOf(1) == RootId);
  assert(Manager.ownerOf(2) == RootId);
  Manager.rollback(Checkpoint);
  Manager.commit(Checkpoint);
  assert(Manager.ownerOf(1) == ChildId);
  assert(Manager.ownerOf(2) == ChildId);
  assert(Manager.members(RootId).front().Kind == OverlayMemberKind::Region);
}
void testOverlayManagerKeepsSharedCFGSuccessors() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1, 2}));
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(block(2, {}));

  OverlayManager Manager = RegionIdentifier::identifyOverlay(Cfg);
  assert(Manager.sharedSuccessors(0) == std::vector<BlockId>({1, 2}));
  assert(Manager.sharedSuccessors(1) == std::vector<BlockId>({2}));
  assert(Manager.sharedSuccessors(2).empty());
  assert(Manager.sharedSuccessors(99).empty());
}
void testOverlayManagerDerivesVisibleSuccessors() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {0, 1}));
  Cfg.addBlock(block(1, {}));

  OverlayManager Manager = RegionIdentifier::identifyOverlay(Cfg);
  RegionOverlay *Root = Manager.root();
  assert(Root != nullptr);
  assert(Root->children().size() == 1);
  RegionId LoopId = Root->children().front();

  assert(Manager.visibleSuccessors(Root->id()).empty());
  assert(Manager.visibleSuccessors(LoopId) == std::vector<BlockId>({1}));
}
void testOverlayVisibleSuccessorsMatchIdentifiedLoopSuccessors() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(branchBlock(1, {2, 4}));
  Cfg.addBlock(block(2, {3}));
  Cfg.addBlock(block(3, {1}));
  Cfg.addBlock(block(4, {}));

  OverlayManager Manager = RegionIdentifier::identifyOverlay(Cfg);
  RegionOverlay *Root = Manager.root();
  assert(Root != nullptr);
  assert(Root->children().size() == 1);
  RegionId LoopId = Root->children().front();
  const Region *Loop = Manager.getRegionData(LoopId);
  assert(Loop != nullptr);
  assert(Manager.visibleSuccessors(LoopId) == Loop->Successors);
}
void testSnapshotSuccessorsFallsBackWithoutSharedCFG() {
  RegionTree Regions;
  Region Child;
  Child.Kind = RegionKind::NaturalLoop;
  Child.Head = 1;
  Child.Blocks = {1};
  Child.Successors = {3};
  RegionId ChildId = Regions.addRegion(Child);
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 3};
  Root.Children = {ChildId};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions));
  RegionOverlay *ChildOverlay = Manager.getRegion(ChildId);
  assert(ChildOverlay != nullptr);
  assert(ChildOverlay->snapshotSuccessors().Successors ==
         std::vector<BlockId>({3}));
}
void testOverlayManagerDerivesQuotientEdges() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(block(2, {1, 3}));
  Cfg.addBlock(block(3, {}));

  RegionTree Regions;
  Region Child;
  Child.Kind = RegionKind::NaturalLoop;
  Child.Head = 1;
  Child.Blocks = {1, 2};
  RegionId ChildId = Regions.addRegion(Child);
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3};
  Root.Children = {ChildId};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions), Cfg);
  std::vector<OverlayViewEdge> MemberEdges =
      Manager.quotientEdges(RootId, /*IncludeSuccessors=*/false);
  assert(MemberEdges.size() == 2);
  auto HasRootToChild =
      std::find_if(MemberEdges.begin(), MemberEdges.end(),
                   [&](const OverlayViewEdge &Edge) {
                     return Edge.From.Kind == OverlayMemberKind::Block &&
                            Edge.From.Block == 0 &&
                            Edge.To.Kind == OverlayMemberKind::Region &&
                            Edge.To.Region == ChildId &&
                            Edge.targetsMember();
                   }) != MemberEdges.end();
  auto HasChildToFollow =
      std::find_if(MemberEdges.begin(), MemberEdges.end(),
                   [&](const OverlayViewEdge &Edge) {
                     return Edge.From.Kind == OverlayMemberKind::Region &&
                            Edge.From.Region == ChildId &&
                            Edge.To.Kind == OverlayMemberKind::Block &&
                            Edge.To.Block == 3 && Edge.targetsMember();
                   }) != MemberEdges.end();
  assert(HasRootToChild);
  assert(HasChildToFollow);

  std::vector<OverlayViewEdge> FullEdges =
      Manager.quotientEdges(ChildId, /*IncludeSuccessors=*/true);
  assert(FullEdges.size() == 3);
  auto HasExternalFollow =
      std::find_if(FullEdges.begin(), FullEdges.end(),
                   [](const OverlayViewEdge &Edge) {
                     return Edge.From.Kind == OverlayMemberKind::Block &&
                            Edge.From.Block == 2 && !Edge.targetsMember() &&
                            Edge.ExternalSuccessor == 3;
                   }) != FullEdges.end();
  assert(HasExternalFollow);
}
void testOverlayManagerQuotientKeepsBlockSelfLoop() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {0, 1}));
  Cfg.addBlock(block(1, {}));

  OverlayManager Manager = RegionIdentifier::identifyOverlay(Cfg);
  RegionOverlay *Root = Manager.root();
  assert(Root != nullptr);
  assert(Root->children().size() == 1);
  RegionId LoopId = Root->children().front();

  std::vector<OverlayViewEdge> Edges =
      Manager.quotientEdges(LoopId, /*IncludeSuccessors=*/true);
  assert(Edges.size() == 2);
  auto HasSelfLoop =
      std::find_if(Edges.begin(), Edges.end(), [](const OverlayViewEdge &Edge) {
        return Edge.From.Kind == OverlayMemberKind::Block &&
               Edge.From.Block == 0 &&
               Edge.To.Kind == OverlayMemberKind::Block && Edge.To.Block == 0 &&
               Edge.targetsMember();
      }) != Edges.end();
  auto HasExternalFollow =
      std::find_if(Edges.begin(), Edges.end(), [](const OverlayViewEdge &Edge) {
        return Edge.From.Kind == OverlayMemberKind::Block &&
               Edge.From.Block == 0 && !Edge.targetsMember() &&
               Edge.ExternalSuccessor == 1;
      }) != Edges.end();
  assert(HasSelfLoop);
  assert(HasExternalFollow);
}
void testOverlayGraphBuildKeepsQuotientSelfLoop() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  Cfg.addBlock(block(1, {}));
  Cfg.addBlock(block(2, {}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1};

  RegionTree Regions;
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);
  OverlayManager Manager(std::move(Regions), Cfg);
  RegionOverlay *RootOverlay = Manager.root();
  assert(RootOverlay != nullptr);
  RootOverlay->addExtraFullEdge(
      OverlayEdgeEndpoint::member(OverlayMember::block(0)),
      OverlayEdgeEndpoint::external(OverlayNodeKey::block(0)));

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, *RootOverlay);
  GraphNodeId Node0 = Graph.getNodeForBlock(0);
  assert(Node0 != InvalidGraphNodeId);
  // A quotient edge from a member back to its own representative block is a
  // real self-loop cycle and must not be dropped just because From == To.
  assert(Graph.hasEdge(Node0, Node0));
}
void testFinalizedChildSnapshotResolvesStructuredSibling() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1, 2}));
  Cfg.addBlock(block(1, {}));
  Cfg.addBlock(block(2, {}));

  Region ChildA;
  ChildA.Kind = RegionKind::Root;
  ChildA.Head = 1;
  ChildA.Blocks = {1};
  Region ChildB;
  ChildB.Kind = RegionKind::Root;
  ChildB.Head = 2;
  ChildB.Blocks = {2};
  RegionTree Regions;
  RegionId ChildAId = Regions.addRegion(ChildA);
  RegionId ChildBId = Regions.addRegion(ChildB);
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2};
  Root.Children = {ChildAId, ChildBId};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions), Cfg);
  SuccessorSnapshot SnapA;
  SnapA.Successors = {0};
  SnapA.NodeSuccessors = {OverlayNodeKey::block(0)};
  Manager.getRegion(ChildAId)->finalize(42, SnapA);
  SuccessorSnapshot SnapB;
  SnapB.NodeSuccessors = {OverlayNodeKey::structured(42, ChildAId)};
  Manager.getRegion(ChildBId)->finalize(77, SnapB);

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, *Manager.root());
  GraphNodeId ChildANode = Graph.getNodeForBlock(1);
  GraphNodeId ChildBNode = Graph.getNodeForBlock(2);
  assert(ChildANode != InvalidGraphNodeId && ChildBNode != InvalidGraphNodeId);
  const MutableRegionNode *ChildBRegion = Graph.getNode(ChildBNode);
  assert(ChildBRegion != nullptr);
  // The structured successor key resolves to the sibling structured member,
  // so it becomes an internal edge rather than an ExternalSuccs entry.
  assert(!ChildBRegion->hasExternalSuccessor(1));
  assert(Graph.hasEdge(ChildBNode, ChildANode));
}
void testOverlayAcyclicViewsFilterBackEdgesByOrder() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(block(2, {1}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2};
  RegionTree Regions;
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions), Cfg);
  std::map<OverlayNodeKey, unsigned> DerivedOrder =
      Manager.quasiTopologicalNodeOrder(RootId);
  assert(DerivedOrder[OverlayNodeKey::block(0)] == 0);
  assert(DerivedOrder[OverlayNodeKey::block(1)] == 1);
  assert(DerivedOrder[OverlayNodeKey::block(2)] == 2);

  std::vector<OverlayViewEdge> RawEdges =
      Manager.quotientEdges(RootId, /*IncludeSuccessors=*/false);
  std::vector<OverlayViewEdge> AcyclicEdges = Manager.quotientEdgesAcyclic(
      RootId, /*IncludeSuccessors=*/false, DerivedOrder);
  assert(RawEdges.size() == 3);
  assert(AcyclicEdges.size() == 2);
  auto HasBackEdge =
      std::find_if(AcyclicEdges.begin(), AcyclicEdges.end(),
                   [](const OverlayViewEdge &Edge) {
                     return Edge.From.Kind == OverlayMemberKind::Block &&
                            Edge.From.Block == 2 &&
                            Edge.To.Kind == OverlayMemberKind::Block &&
                            Edge.To.Block == 1;
                   }) != AcyclicEdges.end();
  assert(!HasBackEdge);

  std::vector<OverlayViewEdge> BlacklistedEdges =
      Manager.quotientEdgesBlacklisted(
          RootId, /*IncludeSuccessors=*/false,
          {{OverlayNodeKey::block(0), OverlayNodeKey::block(1)}});
  assert(BlacklistedEdges.size() == 2);
  auto HasBlacklistedEdge =
      std::find_if(BlacklistedEdges.begin(), BlacklistedEdges.end(),
                   [](const OverlayViewEdge &Edge) {
                     return Edge.From.Kind == OverlayMemberKind::Block &&
                            Edge.From.Block == 0 &&
                            Edge.To.Kind == OverlayMemberKind::Block &&
                            Edge.To.Block == 1;
                   }) != BlacklistedEdges.end();
  assert(!HasBlacklistedEdge);
  assert(Manager.quotientEdges(RootId, /*IncludeSuccessors=*/false).size() ==
         3);

  Region Child;
  Child.Kind = RegionKind::Root;
  Child.Head = 1;
  Child.Blocks = {1};
  RegionTree ChildRegions;
  RegionId ChildId = ChildRegions.addRegion(Child);
  Region Parent;
  Parent.Kind = RegionKind::Root;
  Parent.Head = 0;
  Parent.Blocks = {0, 1, 2};
  Parent.Children = {ChildId};
  RegionId ParentId = ChildRegions.addRegion(Parent);
  ChildRegions.setRoot(ParentId);

  OverlayManager ChildManager(std::move(ChildRegions), Cfg);
  assert(ChildManager.visibleSuccessors(ChildId) ==
         std::vector<BlockId>({2}));
  assert(ChildManager.visibleSuccessorsBlacklisted(
             ChildId, {{OverlayNodeKey::block(1), OverlayNodeKey::block(2)}})
             .empty());
  std::map<OverlayNodeKey, unsigned> ChildOrder = {
      {OverlayNodeKey::block(1), 1},
      {OverlayNodeKey::block(2), 0},
  };
  assert(ChildManager.visibleSuccessorsAcyclic(ChildId, ChildOrder).empty());
  std::map<OverlayNodeKey, unsigned> DerivedChildOrder =
      ChildManager.quasiTopologicalNodeOrder(ChildId);
  assert(DerivedChildOrder[OverlayNodeKey::block(1)] == 0);
  assert(DerivedChildOrder[OverlayNodeKey::block(2)] == 1);
}
void testPhoenixOverlayPathUsesOverlayNodeOrder() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(block(2, {}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2};

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  MutableRegionGraphAnalysis Analysis = Graph.analyze();
  assert(Analysis.NodeOrder[0] == 1);
  assert(Analysis.NodeOrder[1] == 0);
  assert(Analysis.NodeOrder[2] == 2);

  OrderCaptureStructurer Plain;
  StructuredTree PlainTree;
  assert(!Plain.virtualizeOneEdge(Cfg, Root, Graph, PlainTree));
  assert(Plain.CapturedOrder == Analysis.NodeOrder);

  RegionTree Regions;
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);
  OverlayManager Manager(std::move(Regions), Cfg);
  RegionOverlay *RootOverlay = Manager.root();
  assert(RootOverlay != nullptr);

  MutableRegionGraph OverlayGraph =
      MutableRegionGraph::build(Cfg, *RootOverlay);
  OrderCaptureStructurer OverlayPath;
  StructuredTree OverlayTree;
  assert(!OverlayPath.virtualizeOneEdge(Cfg, Root, OverlayGraph, OverlayTree,
                                        RootOverlay));
  assert(OverlayPath.CapturedOrder[0] == 0);
  assert(OverlayPath.CapturedOrder[1] == 1);
  assert(OverlayPath.CapturedOrder[2] == 2);
  assert(OverlayPath.CapturedOrder != Analysis.NodeOrder);
}
void testPhoenixOverlayLastResortUsesOverlayAcyclicCandidates() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {0, 2}));
  Cfg.addBlock(block(2, {}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2};

  RegionTree Regions;
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);
  OverlayManager Manager(std::move(Regions), Cfg);
  RegionOverlay *RootOverlay = Manager.root();
  assert(RootOverlay != nullptr);

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, *RootOverlay);
  OrderCaptureStructurer Structurer;
  StructuredTree Tree;
  assert(!Structurer.virtualizeOneEdge(Cfg, Root, Graph, Tree, RootOverlay));

  bool HasBackEdge =
      std::find_if(Structurer.CapturedEdges.begin(),
                   Structurer.CapturedEdges.end(), [](const VirtualEdge &Edge) {
                     return Edge.FromBlock == 1 && Edge.ToBlock == 0;
                   }) != Structurer.CapturedEdges.end();
  assert(!Structurer.CapturedEdges.empty());
  assert(!HasBackEdge);
}
void testOverlayGraphBuildsEdgesFromQuotientView() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(block(2, {1, 3}));
  Cfg.addBlock(block(3, {}));

  RegionTree Regions;
  Region Child;
  Child.Kind = RegionKind::NaturalLoop;
  Child.Head = 1;
  Child.Blocks = {1, 2};
  RegionId ChildId = Regions.addRegion(Child);
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3};
  Root.Children = {ChildId};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions), Cfg);
  RegionOverlay *RootOverlay = Manager.root();
  assert(RootOverlay != nullptr);
  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, *RootOverlay);

  GraphNodeId EntryId = Graph.getNodeForBlock(0);
  GraphNodeId ChildHeadId = Graph.getNodeForBlock(1);
  GraphNodeId FollowId = Graph.getNodeForBlock(3);
  GraphNodeId ChildTailId = Graph.getNodeForBlock(2);
  assert(EntryId != InvalidGraphNodeId);
  assert(ChildHeadId != InvalidGraphNodeId);
  assert(FollowId != InvalidGraphNodeId);
  assert(ChildTailId == ChildHeadId);
  assert(Graph.hasEdge(EntryId, ChildHeadId));
  assert(Graph.hasEdge(ChildHeadId, FollowId));
  assert(!Graph.hasEdge(ChildHeadId, ChildHeadId));
}
void testOverlayFullViewAddsLoopSuccessorEdges() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1, 2}));
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(block(2, {}));

  RegionTree Regions;
  Region Loop;
  Loop.Kind = RegionKind::NaturalLoop;
  Loop.Head = 0;
  Loop.Blocks = {0};
  RegionId LoopId = Regions.addRegion(Loop);
  Regions.setRoot(LoopId);

  OverlayManager Manager(std::move(Regions), Cfg);
  std::vector<OverlayViewEdge> Edges =
      Manager.quotientEdges(LoopId, /*IncludeSuccessors=*/true);
  auto HasSuccessorEdge =
      std::find_if(Edges.begin(), Edges.end(), [](const OverlayViewEdge &Edge) {
        return !Edge.sourcesMember() && Edge.ExternalSource == 1 &&
               !Edge.targetsMember() && Edge.ExternalSuccessor == 2;
      }) != Edges.end();
  assert(HasSuccessorEdge);

  RegionOverlay *LoopOverlay = Manager.root();
  assert(LoopOverlay != nullptr);
  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, *LoopOverlay);
  GraphNodeId FirstSuccId = Graph.getNodeForBlock(1);
  GraphNodeId SecondSuccId = Graph.getNodeForBlock(2);
  assert(FirstSuccId != InvalidGraphNodeId);
  assert(SecondSuccId != InvalidGraphNodeId);
  assert(Graph.hasEdge(FirstSuccId, SecondSuccId));
}
void testOverlayViewOnlyMutationsAffectQuotientEdges() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1, 2}));
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(block(2, {}));

  RegionTree Regions;
  Region Loop;
  Loop.Kind = RegionKind::NaturalLoop;
  Loop.Head = 0;
  Loop.Blocks = {0};
  RegionId LoopId = Regions.addRegion(Loop);
  Regions.setRoot(LoopId);

  OverlayManager Manager(std::move(Regions), Cfg);
  RegionOverlay *LoopOverlay = Manager.root();
  assert(LoopOverlay != nullptr);
  std::size_t Checkpoint = Manager.checkpoint();
  LoopOverlay->hideEdgeToSuccessor(1);
  assert(Manager.visibleSuccessors(LoopId) == std::vector<BlockId>({2}));

  OverlayEdgeEndpoint Head =
      OverlayEdgeEndpoint::member(OverlayMember::block(0));
  OverlayEdgeEndpoint SecondSucc = OverlayEdgeEndpoint::external(2);
  LoopOverlay->removeEdgeWithSuccessorsOnly(Head, SecondSucc);
  std::vector<OverlayViewEdge> MemberOnlyEdges =
      Manager.quotientEdges(LoopId, /*IncludeSuccessors=*/false);
  assert(MemberOnlyEdges.empty());
  std::vector<OverlayViewEdge> FullEdges =
      Manager.quotientEdges(LoopId, /*IncludeSuccessors=*/true);
  bool HasHeadToSecondSucc =
      std::find_if(FullEdges.begin(), FullEdges.end(),
                   [](const OverlayViewEdge &Edge) {
                     return Edge.sourcesMember() &&
                            Edge.From.Kind == OverlayMemberKind::Block &&
                            Edge.From.Block == 0 && !Edge.targetsMember() &&
                            Edge.ExternalSuccessor == 2;
                   }) != FullEdges.end();
  assert(!HasHeadToSecondSucc);

  OverlayEdgeEndpoint FirstSucc = OverlayEdgeEndpoint::external(1);
  LoopOverlay->addExtraFullEdge(FirstSucc, SecondSucc);
  FullEdges = Manager.quotientEdges(LoopId, /*IncludeSuccessors=*/true);
  bool HasExtraEdge =
      std::find_if(FullEdges.begin(), FullEdges.end(),
                   [](const OverlayViewEdge &Edge) {
                     return !Edge.sourcesMember() && Edge.ExternalSource == 1 &&
                            !Edge.targetsMember() &&
                            Edge.ExternalSuccessor == 2;
                   }) != FullEdges.end();
  assert(HasExtraEdge);

  OverlayNodeKey ExternalStructured = OverlayNodeKey::structured(99);
  OverlayEdgeEndpoint StructuredSucc =
      OverlayEdgeEndpoint::external(ExternalStructured);
  LoopOverlay->addExtraFullEdge(StructuredSucc, SecondSucc);
  LoopOverlay->addExtraFullEdge(FirstSucc, StructuredSucc);
  FullEdges = Manager.quotientEdges(LoopId, /*IncludeSuccessors=*/true);
  bool HasStructuredSourceEdge =
      std::find_if(FullEdges.begin(), FullEdges.end(),
                   [&](const OverlayViewEdge &Edge) {
                     return !Edge.sourcesMember() &&
                            Edge.sourceNode() == ExternalStructured &&
                            !Edge.targetsMember() &&
                            Edge.targetNode() == OverlayNodeKey::block(2);
                   }) != FullEdges.end();
  bool HasStructuredTargetEdge =
      std::find_if(FullEdges.begin(), FullEdges.end(),
                   [&](const OverlayViewEdge &Edge) {
                     return !Edge.sourcesMember() &&
                            Edge.sourceNode() == OverlayNodeKey::block(1) &&
                            !Edge.targetsMember() &&
                            Edge.targetNode() == ExternalStructured;
                   }) != FullEdges.end();
  assert(HasStructuredSourceEdge);
  assert(HasStructuredTargetEdge);

  LoopOverlay->removeEdgeWithSuccessorsOnly(StructuredSucc, SecondSucc);
  FullEdges = Manager.quotientEdges(LoopId, /*IncludeSuccessors=*/true);
  HasStructuredSourceEdge =
      std::find_if(FullEdges.begin(), FullEdges.end(),
                   [&](const OverlayViewEdge &Edge) {
                     return !Edge.sourcesMember() &&
                            Edge.sourceNode() == ExternalStructured &&
                            !Edge.targetsMember() &&
                            Edge.targetNode() == OverlayNodeKey::block(2);
                   }) != FullEdges.end();
  assert(!HasStructuredSourceEdge);

  Manager.rollback(Checkpoint);
  Manager.commit(Checkpoint);
  assert(Manager.visibleSuccessors(LoopId) == std::vector<BlockId>({1, 2}));
}
void testOverlaySharedEdgeMutationsUpdateViews() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {}));
  Cfg.addBlock(block(2, {}));

  RegionTree Regions;
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions), Cfg);
  RegionOverlay *RootOverlay = Manager.root();
  assert(RootOverlay != nullptr);
  std::size_t Checkpoint = Manager.checkpoint();

  RootOverlay->hideEdge(0, 1);
  assert(Manager.visibleSuccessors(RootId).empty());
  RootOverlay->addEdge(0, 1);
  assert(Manager.visibleSuccessors(RootId) == std::vector<BlockId>({1}));

  RootOverlay->addEdge(0, 2);
  assert(Manager.visibleSuccessors(RootId) ==
         std::vector<BlockId>({1, 2}));
  RootOverlay->detachEdge(0, 1);
  assert(Manager.visibleSuccessors(RootId) == std::vector<BlockId>({2}));

  Manager.rollback(Checkpoint);
  Manager.commit(Checkpoint);
  assert(Manager.visibleSuccessors(RootId) == std::vector<BlockId>({1}));
}
void testOverlaySharedNodeSuccessorsCanTargetStructuredResults() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {}));

  RegionTree Regions;
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions), Cfg);
  OverlayNodeKey Structured = OverlayNodeKey::structured(42, RootId);
  Manager.addNodeEdge(Structured, OverlayNodeKey::block(1));
  assert(Manager.sharedNodeSuccessors(Structured).size() == 1);
  assert(Manager.sharedNodeSuccessors(Structured).front().isBlock());
  assert(Manager.sharedNodeSuccessors(Structured).front().Block == 1);
  assert(Manager.sharedSuccessors(0) == std::vector<BlockId>({1}));

  std::size_t Checkpoint = Manager.checkpoint();
  Manager.detachNodeEdge(Structured, OverlayNodeKey::block(1));
  assert(Manager.sharedNodeSuccessors(Structured).empty());
  Manager.rollback(Checkpoint);
  Manager.commit(Checkpoint);
  assert(Manager.sharedNodeSuccessors(Structured).size() == 1);
}
void testOverlayCollapseRegionRewiresSharedGraph() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(block(2, {3}));
  Cfg.addBlock(block(3, {}));

  RegionTree Regions;
  Region Child;
  Child.Kind = RegionKind::Root;
  Child.Head = 1;
  Child.Blocks = {1, 2};
  RegionId ChildId = Regions.addRegion(Child);
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3};
  Root.Children = {ChildId};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions), Cfg);
  RegionOverlay *ChildOverlay = Manager.getRegion(ChildId);
  assert(ChildOverlay != nullptr);
  std::size_t Checkpoint = Manager.checkpoint();

  ChildOverlay->collapseTo(77);
  const std::vector<OverlayMember> &RootMembers = Manager.members(RootId);
  assert(!RootMembers.empty());
  assert(RootMembers.front().Kind == OverlayMemberKind::Structured);
  assert(RootMembers.front().StructuredRoot == 77);
  assert(Manager.members(ChildId).empty());
  assert(Manager.getStructuredRoot(ChildId) == 77);
  OverlayNodeKey Result = Manager.nodeKey(RootMembers.front());

  assert(Manager.sharedNodeSuccessors(OverlayNodeKey::block(0)) ==
         std::vector<OverlayNodeKey>({Result}));
  assert(Manager.sharedNodeSuccessors(Result) ==
         std::vector<OverlayNodeKey>({OverlayNodeKey::block(3)}));
  assert(Manager.sharedNodeSuccessors(OverlayNodeKey::block(1)).empty());
  assert(Manager.sharedNodeSuccessors(OverlayNodeKey::block(2)).empty());
  assert(Manager.ownerOf(1) == InvalidRegionId);
  assert(Manager.ownerOf(2) == InvalidRegionId);

  Manager.rollback(Checkpoint);
  Manager.commit(Checkpoint);
  assert(Manager.sharedNodeSuccessors(OverlayNodeKey::block(0)) ==
         std::vector<OverlayNodeKey>({OverlayNodeKey::block(1)}));
  assert(Manager.sharedNodeSuccessors(OverlayNodeKey::block(1)) ==
         std::vector<OverlayNodeKey>({OverlayNodeKey::block(2)}));
  assert(Manager.sharedNodeSuccessors(OverlayNodeKey::block(2)) ==
         std::vector<OverlayNodeKey>({OverlayNodeKey::block(3)}));
  assert(Manager.members(RootId).front().Kind == OverlayMemberKind::Region);
}
void testOverlayReplaceNodesRewiresSharedGraphAndBookkeeping() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(block(2, {}));
  Cfg.addBlock(block(3, {}));

  RegionTree Regions;
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions), Cfg);
  RegionOverlay *RootOverlay = Manager.root();
  assert(RootOverlay != nullptr);
  std::size_t Checkpoint = Manager.checkpoint();

  RootOverlay->hideEdge(1, 2);
  RootOverlay->addExtraFullEdge(OverlayEdgeEndpoint::external(3),
                                OverlayEdgeEndpoint::member(
                                    OverlayMember::block(1)));
  RootOverlay->replaceNodes({OverlayNodeKey::block(1)}, 88);

  const std::vector<OverlayMember> &RootMembers = Manager.members(RootId);
  auto StructuredIt = std::find_if(
      RootMembers.begin(), RootMembers.end(), [](const OverlayMember &Member) {
        return Member.Kind == OverlayMemberKind::Structured &&
               Member.StructuredRoot == 88;
      });
  assert(StructuredIt != RootMembers.end());
  OverlayNodeKey Result = Manager.nodeKey(*StructuredIt);
  assert(Manager.representativeBlock(*StructuredIt) == 1);
  assert(Manager.sharedNodeSuccessors(OverlayNodeKey::block(0)) ==
         std::vector<OverlayNodeKey>({Result}));
  assert(Manager.sharedNodeSuccessors(Result) ==
         std::vector<OverlayNodeKey>({OverlayNodeKey::block(2)}));
  assert(Manager.ownerOf(1) == InvalidRegionId);

  std::vector<OverlayViewEdge> MemberEdges =
      Manager.quotientEdges(RootId, /*IncludeSuccessors=*/false);
  bool HasHiddenStructuredEdge =
      std::find_if(MemberEdges.begin(), MemberEdges.end(),
                   [&](const OverlayViewEdge &Edge) {
                     return Edge.sourcesMember() &&
                            Manager.nodeKey(Edge.From) == Result &&
                            Edge.targetsMember() &&
                            Edge.To.Kind == OverlayMemberKind::Block &&
                            Edge.To.Block == 2;
                   }) != MemberEdges.end();
  assert(!HasHiddenStructuredEdge);

  std::vector<OverlayViewEdge> FullEdges =
      Manager.quotientEdges(RootId, /*IncludeSuccessors=*/true);
  bool HasRemappedExtraEdge =
      std::find_if(FullEdges.begin(), FullEdges.end(),
                   [&](const OverlayViewEdge &Edge) {
                     return !Edge.sourcesMember() &&
                            Edge.sourceNode() == OverlayNodeKey::block(3) &&
                            Edge.targetsMember() &&
                            Manager.nodeKey(Edge.To) == Result;
                   }) != FullEdges.end();
  assert(HasRemappedExtraEdge);

  Manager.rollback(Checkpoint);
  Manager.commit(Checkpoint);
  assert(Manager.sharedNodeSuccessors(OverlayNodeKey::block(0)) ==
         std::vector<OverlayNodeKey>({OverlayNodeKey::block(1)}));
  assert(Manager.sharedNodeSuccessors(OverlayNodeKey::block(1)) ==
         std::vector<OverlayNodeKey>({OverlayNodeKey::block(2)}));
  assert(Manager.ownerOf(1) == RootId);
}
void testOverlayAbsorbSuccessorIntoStructuredMember() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {}));
  Cfg.addBlock(block(2, {}));

  RegionTree Regions;
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions), Cfg);
  RegionOverlay *RootOverlay = Manager.root();
  assert(RootOverlay != nullptr);

  RootOverlay->replaceNodes({OverlayNodeKey::block(0)}, 88);
  const std::vector<OverlayMember> &RootMembers = Manager.members(RootId);
  assert(RootMembers.size() == 1);
  OverlayMember Structured = RootMembers.front();
  assert(Structured.Kind == OverlayMemberKind::Structured);

  OverlayEdgeEndpoint Succ = OverlayEdgeEndpoint::external(1);
  OverlayEdgeEndpoint SuccOut = OverlayEdgeEndpoint::external(2);
  OverlayEdgeEndpoint NewNode = OverlayEdgeEndpoint::member(Structured);
  RootOverlay->addExtraFullEdge(Succ, SuccOut);
  RootOverlay->absorbSuccessorInto(Succ, NewNode);

  std::vector<OverlayViewEdge> FullEdges =
      Manager.quotientEdges(RootId, /*IncludeSuccessors=*/true);
  bool HasAbsorbedEdge =
      std::find_if(FullEdges.begin(), FullEdges.end(),
                   [&](const OverlayViewEdge &Edge) {
                     return Edge.sourcesMember() &&
                            Manager.nodeKey(Edge.From) ==
                                Manager.nodeKey(Structured) &&
                            !Edge.targetsMember() &&
                            Edge.targetNode() == OverlayNodeKey::block(2);
                   }) != FullEdges.end();
  bool StillShowsOriginalSuccessor =
      std::find_if(FullEdges.begin(), FullEdges.end(),
                   [&](const OverlayViewEdge &Edge) {
                     return Edge.sourcesMember() &&
                            Manager.nodeKey(Edge.From) ==
                                Manager.nodeKey(Structured) &&
                            !Edge.targetsMember() &&
                            Edge.targetNode() == OverlayNodeKey::block(1);
                   }) != FullEdges.end();
  assert(HasAbsorbedEdge);
  assert(!StillShowsOriginalSuccessor);
}
void testOverlayReplaceNodesAbsorbsSuccessor() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {}));
  Cfg.addBlock(block(2, {}));

  RegionTree Regions;
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions), Cfg);
  RegionOverlay *RootOverlay = Manager.root();
  assert(RootOverlay != nullptr);

  OverlayEdgeEndpoint Succ = OverlayEdgeEndpoint::external(1);
  OverlayEdgeEndpoint SuccOut = OverlayEdgeEndpoint::external(2);
  RootOverlay->addExtraFullEdge(Succ, SuccOut);
  RootOverlay->replaceNodes({OverlayNodeKey::block(0)}, 88,
                            OverlayNodeKey::block(1));

  const std::vector<OverlayMember> &RootMembers = Manager.members(RootId);
  assert(RootMembers.size() == 1);
  OverlayMember Structured = RootMembers.front();
  assert(Structured.Kind == OverlayMemberKind::Structured);

  std::vector<OverlayViewEdge> FullEdges =
      Manager.quotientEdges(RootId, /*IncludeSuccessors=*/true);
  bool HasAbsorbedEdge =
      std::find_if(FullEdges.begin(), FullEdges.end(),
                   [&](const OverlayViewEdge &Edge) {
                     return Edge.sourcesMember() &&
                            Manager.nodeKey(Edge.From) ==
                                Manager.nodeKey(Structured) &&
                            !Edge.targetsMember() &&
                            Edge.targetNode() == OverlayNodeKey::block(2);
                   }) != FullEdges.end();
  bool StillShowsOriginalSuccessor =
      std::find_if(FullEdges.begin(), FullEdges.end(),
                   [&](const OverlayViewEdge &Edge) {
                     return Edge.sourcesMember() &&
                            Manager.nodeKey(Edge.From) ==
                                Manager.nodeKey(Structured) &&
                            !Edge.targetsMember() &&
                            Edge.targetNode() == OverlayNodeKey::block(1);
                   }) != FullEdges.end();
  assert(HasAbsorbedEdge);
  assert(!StillShowsOriginalSuccessor);
}
void testOverlayEdgeMarksFilterAndRemap() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(block(2, {}));

  RegionTree Regions;
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions), Cfg);
  RegionOverlay *RootOverlay = Manager.root();
  assert(RootOverlay != nullptr);
  std::size_t Checkpoint = Manager.checkpoint();

  RootOverlay->markEdge(OverlayEdgeEndpoint::member(OverlayMember::block(0)),
                        OverlayEdgeEndpoint::member(OverlayMember::block(1)),
                        "cyclic_refinement_outgoing");
  assert(Manager.visibleSuccessors(RootId).empty());
  assert(Manager.visibleSuccessors(RootId, /*IncludeMarkedEdges=*/true)
             .empty());
  std::vector<OverlayViewEdge> Edges =
      Manager.quotientEdges(RootId, /*IncludeSuccessors=*/false);
  bool HasMarkedEdge =
      std::find_if(Edges.begin(), Edges.end(), [](const OverlayViewEdge &Edge) {
        return Edge.sourcesMember() && Edge.From.Kind == OverlayMemberKind::Block &&
               Edge.From.Block == 0 && Edge.targetsMember() &&
               Edge.To.Kind == OverlayMemberKind::Block && Edge.To.Block == 1;
      }) != Edges.end();
  assert(!HasMarkedEdge);
  Edges = Manager.quotientEdges(RootId, /*IncludeSuccessors=*/false,
                                /*IncludeMarkedEdges=*/true);
  HasMarkedEdge =
      std::find_if(Edges.begin(), Edges.end(), [](const OverlayViewEdge &Edge) {
        return Edge.sourcesMember() && Edge.From.Kind == OverlayMemberKind::Block &&
               Edge.From.Block == 0 && Edge.targetsMember() &&
               Edge.To.Kind == OverlayMemberKind::Block && Edge.To.Block == 1;
      }) != Edges.end();
  assert(HasMarkedEdge);

  RootOverlay->dropEdgeMarksFrom(OverlayNodeKey::block(0),
                                 "cyclic_refinement_outgoing");
  Edges = Manager.quotientEdges(RootId, /*IncludeSuccessors=*/false);
  HasMarkedEdge =
      std::find_if(Edges.begin(), Edges.end(), [](const OverlayViewEdge &Edge) {
        return Edge.sourcesMember() && Edge.From.Kind == OverlayMemberKind::Block &&
               Edge.From.Block == 0 && Edge.targetsMember() &&
               Edge.To.Kind == OverlayMemberKind::Block && Edge.To.Block == 1;
      }) != Edges.end();
  assert(HasMarkedEdge);

  RootOverlay->markEdge(OverlayEdgeEndpoint::member(OverlayMember::block(1)),
                        OverlayEdgeEndpoint::member(OverlayMember::block(2)),
                        "cyclic_refinement_outgoing");
  std::vector<OverlayViewEdge> RawFullEdges = Manager.quotientEdges(
      RootId, /*IncludeSuccessors=*/true, /*IncludeMarkedEdges=*/true);
  bool RawFullHasMarkedEdge =
      std::find_if(RawFullEdges.begin(), RawFullEdges.end(),
                   [](const OverlayViewEdge &Edge) {
                     return Edge.sourcesMember() &&
                            Edge.From.Kind == OverlayMemberKind::Block &&
                            Edge.From.Block == 1 && Edge.targetsMember() &&
                            Edge.To.Kind == OverlayMemberKind::Block &&
                            Edge.To.Block == 2;
                   }) != RawFullEdges.end();
  assert(RawFullHasMarkedEdge);
  RootOverlay->replaceNodes({OverlayNodeKey::block(1)}, 88);
  const std::vector<OverlayMember> &RootMembers = Manager.members(RootId);
  auto StructuredIt = std::find_if(
      RootMembers.begin(), RootMembers.end(), [](const OverlayMember &Member) {
        return Member.Kind == OverlayMemberKind::Structured &&
               Member.StructuredRoot == 88;
      });
  assert(StructuredIt != RootMembers.end());
  OverlayNodeKey Structured = Manager.nodeKey(*StructuredIt);
  Edges = Manager.quotientEdges(RootId, /*IncludeSuccessors=*/false);
  bool HasRemappedMarkedEdge =
      std::find_if(Edges.begin(), Edges.end(),
                   [&](const OverlayViewEdge &Edge) {
                     return Edge.sourcesMember() &&
                            Manager.nodeKey(Edge.From) == Structured &&
                            Edge.targetsMember() &&
                            Edge.To.Kind == OverlayMemberKind::Block &&
                            Edge.To.Block == 2;
                   }) != Edges.end();
  assert(!HasRemappedMarkedEdge);
  Edges = Manager.quotientEdges(RootId, /*IncludeSuccessors=*/false,
                                /*IncludeMarkedEdges=*/true);
  HasRemappedMarkedEdge =
      std::find_if(Edges.begin(), Edges.end(),
                   [&](const OverlayViewEdge &Edge) {
                     return Edge.sourcesMember() &&
                            Manager.nodeKey(Edge.From) == Structured &&
                            Edge.targetsMember() &&
                            Edge.To.Kind == OverlayMemberKind::Block &&
                            Edge.To.Block == 2;
                   }) != Edges.end();
  assert(HasRemappedMarkedEdge);

  RootOverlay->dropEdgeMarksFrom(Structured, "cyclic_refinement_outgoing");
  Edges = Manager.quotientEdges(RootId, /*IncludeSuccessors=*/false);
  HasRemappedMarkedEdge =
      std::find_if(Edges.begin(), Edges.end(),
                   [&](const OverlayViewEdge &Edge) {
                     return Edge.sourcesMember() &&
                            Manager.nodeKey(Edge.From) == Structured &&
                            Edge.targetsMember() &&
                            Edge.To.Kind == OverlayMemberKind::Block &&
                            Edge.To.Block == 2;
                   }) != Edges.end();
  assert(HasRemappedMarkedEdge);

  Manager.rollback(Checkpoint);
  Manager.commit(Checkpoint);
  assert(Manager.members(RootId).size() == 3);
  assert(Manager.quotientEdges(RootId, /*IncludeSuccessors=*/false).size() ==
         2);
}
void testPhoenixOverlayPathSyncsReducerCollapseToOverlay() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {}));

  RegionTree Regions;
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions), Cfg);
  RegionOverlay *RootOverlay = Manager.root();
  assert(RootOverlay != nullptr);

  PhoenixStructurer Structurer;
  StructuredTree Tree;
  NodeId RootNode = Structurer.structureRegion(Cfg, *RootOverlay, Tree);
  assert(RootNode != InvalidNodeId);

  const std::vector<OverlayMember> &RootMembers = Manager.members(RootId);
  assert(RootMembers.size() == 1);
  assert(RootMembers.front().Kind == OverlayMemberKind::Structured);
  assert(RootMembers.front().StructuredRoot == RootNode);
  assert(Manager.representativeBlock(RootMembers.front()) == 0);
  OverlayNodeKey Result = Manager.nodeKey(RootMembers.front());
  assert(Manager.sharedNodeSuccessors(Result).empty());
  assert(Manager.sharedNodeSuccessors(OverlayNodeKey::block(0)).empty());
  assert(Manager.sharedNodeSuccessors(OverlayNodeKey::block(1)).empty());
}
void testPhoenixOverlayPathSyncsRepeatedReducerCollapses() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(block(2, {}));

  RegionTree Regions;
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions), Cfg);
  RegionOverlay *RootOverlay = Manager.root();
  assert(RootOverlay != nullptr);

  PhoenixStructurer Structurer;
  StructuredTree Tree;
  NodeId RootNode = Structurer.structureRegion(Cfg, *RootOverlay, Tree);
  assert(RootNode != InvalidNodeId);

  const std::vector<OverlayMember> &RootMembers = Manager.members(RootId);
  assert(RootMembers.size() == 1);
  assert(RootMembers.front().Kind == OverlayMemberKind::Structured);
  assert(RootMembers.front().StructuredRoot == RootNode);
  OverlayNodeKey Result = Manager.nodeKey(RootMembers.front());
  assert(Manager.sharedNodeSuccessors(Result).empty());
  assert(Manager.sharedNodeSuccessors(OverlayNodeKey::block(0)).empty());
  assert(Manager.sharedNodeSuccessors(OverlayNodeKey::block(1)).empty());
  assert(Manager.sharedNodeSuccessors(OverlayNodeKey::block(2)).empty());
}
class OverlayShortCircuitCaptureStructurer : public PhoenixStructurer {
public:
  mutable bool Captured = false;
  mutable std::vector<OverlayMember> CapturedMembers;
  mutable std::vector<OverlayNodeKey> CapturedSourceNodes;
  mutable std::vector<OverlayNodeKey> CapturedRepresentativeSuccessors;
  mutable std::vector<OverlayNodeKey> CapturedStaleSuccessors;
  mutable std::vector<OverlayViewEdge> CapturedEdges;

protected:
  bool lastResortRefinement(const StructuredCFG &, const Region &,
                            MutableRegionGraph &Graph, StructuredTree &,
                            RegionOverlay *Overlay) const override {
    if (!Captured && Overlay != nullptr && Overlay->manager() != nullptr) {
      Captured = true;
      CapturedMembers = Overlay->manager()->members(Overlay->id());
      for (const MutableRegionNode &Node : Graph.nodes()) {
        if (Node.Active && Node.BranchCondition != nullptr) {
          CapturedSourceNodes = Node.SourceNodes;
        }
      }
      CapturedRepresentativeSuccessors =
          Overlay->manager()->sharedNodeSuccessors(
              OverlayNodeKey::block(0));
      CapturedStaleSuccessors =
          Overlay->manager()->sharedNodeSuccessors(
              OverlayNodeKey::block(1));
      CapturedEdges = Overlay->manager()->quotientEdges(
          Overlay->id(), /*IncludeSuccessors=*/true);
    }
    return false;
  }
};
void testPhoenixOverlayShortCircuitFoldSyncsBlockMembers() {
  auto MakeBranch = [](BlockId Id, std::vector<BlockId> Successors,
                       PayloadId Condition, bool HasStatements) {
    CFGBlock Block = branchBlock(Id, std::move(Successors));
    Block.Condition = PayloadRef{Condition};
    if (HasStatements) {
      Block.Statements.push_back(
          PayloadRef{static_cast<PayloadId>(Id) + 1000});
    }
    return Block;
  };

  StructuredCFG Cfg;
  Cfg.addBlock(MakeBranch(0, {1, 2}, 4001, false));
  Cfg.addBlock(MakeBranch(1, {3, 2}, 4002, false));
  Cfg.addBlock(MakeBranch(2, {4, 5}, 4003, true));
  CFGBlock Return3 = block(3, {});
  Return3.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Return3));
  Cfg.addBlock(MakeBranch(4, {6, 7}, 4004, false));
  Cfg.addBlock(MakeBranch(5, {6, 7}, 4005, false));
  CFGBlock Return6 = block(6, {});
  Return6.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Return6));
  CFGBlock Return7 = block(7, {});
  Return7.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Return7));

  RegionTree Regions;
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3, 4, 5, 6, 7};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions), Cfg);
  RegionOverlay *RootOverlay = Manager.root();
  assert(RootOverlay != nullptr);

  OverlayShortCircuitCaptureStructurer Structurer;
  StructuredTree Tree;
  Structurer.structureRegion(Cfg, *RootOverlay, Tree);
  assert(Structurer.Captured);
  assert(Structurer.CapturedSourceNodes ==
         std::vector<OverlayNodeKey>({OverlayNodeKey::block(0)}));

  bool HasBlock0 = false;
  bool HasBlock1 = false;
  for (const OverlayMember &Member : Structurer.CapturedMembers) {
    if (Member.Kind == OverlayMemberKind::Block) {
      HasBlock0 |= Member.Block == 0;
      HasBlock1 |= Member.Block == 1;
    }
  }
  assert(HasBlock0);
  assert(!HasBlock1);
  assert(std::find(Structurer.CapturedRepresentativeSuccessors.begin(),
                   Structurer.CapturedRepresentativeSuccessors.end(),
                   OverlayNodeKey::block(2)) !=
         Structurer.CapturedRepresentativeSuccessors.end());
  assert(std::find(Structurer.CapturedRepresentativeSuccessors.begin(),
                   Structurer.CapturedRepresentativeSuccessors.end(),
                   OverlayNodeKey::block(3)) !=
         Structurer.CapturedRepresentativeSuccessors.end());
  assert(std::find(Structurer.CapturedRepresentativeSuccessors.begin(),
                   Structurer.CapturedRepresentativeSuccessors.end(),
                   OverlayNodeKey::block(1)) ==
         Structurer.CapturedRepresentativeSuccessors.end());
  assert(Structurer.CapturedStaleSuccessors.empty());
  bool HasMergedEdgeTo2 = false;
  bool HasMergedEdgeTo3 = false;
  bool HasStaleEdgeTo1 = false;
  for (const OverlayViewEdge &Edge : Structurer.CapturedEdges) {
    if (!Edge.sourcesMember() || !Edge.targetsMember()) {
      continue;
    }
    OverlayNodeKey From = Manager.nodeKey(Edge.From);
    OverlayNodeKey To = Manager.nodeKey(Edge.To);
    if (!(From == OverlayNodeKey::block(0))) {
      continue;
    }
    HasMergedEdgeTo2 |= To == OverlayNodeKey::block(2);
    HasMergedEdgeTo3 |= To == OverlayNodeKey::block(3);
    HasStaleEdgeTo1 |= To == OverlayNodeKey::block(1);
  }
  assert(HasMergedEdgeTo2);
  assert(HasMergedEdgeTo3);
  assert(!HasStaleEdgeTo1);
}
void testPhoenixOverlayLastResortDetachesVirtualizedEdge() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(block(2, {}));

  RegionTree Regions;
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions), Cfg);
  RegionOverlay *RootOverlay = Manager.root();
  assert(RootOverlay != nullptr);

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, *RootOverlay);
  GraphNodeId From = Graph.getNodeForBlock(0);
  GraphNodeId To = Graph.getNodeForBlock(1);
  assert(From != InvalidGraphNodeId);
  assert(To != InvalidGraphNodeId);
  assert(Graph.hasEdge(From, To));
  assert(Manager.sharedNodeSuccessors(OverlayNodeKey::block(0)).size() == 2);

  HintStructurer Structurer(From, To);
  StructuredTree Tree;
  assert(Structurer.lastResortRefinement(Cfg, Root, Graph, Tree, RootOverlay));

  assert(!Graph.hasEdge(From, To));
  const MutableRegionNode *Source = Graph.getNode(From);
  assert(Source != nullptr);
  assert(Source->StructuredRoot != InvalidNodeId);
  OverlayNodeKey Structured =
      OverlayNodeKey::structured(Source->StructuredRoot, RootId);
  std::vector<OverlayViewEdge> Edges =
      Manager.quotientEdges(RootId, /*IncludeSuccessors=*/true,
                            /*IncludeMarkedEdges=*/true);
  bool HasRemovedEdge =
      std::find_if(Edges.begin(), Edges.end(), [&](const OverlayViewEdge &Edge) {
        return Edge.sourcesMember() && Manager.nodeKey(Edge.From) == Structured &&
               Edge.targetsMember() && Edge.To.Kind == OverlayMemberKind::Block &&
               Edge.To.Block == 1;
      }) != Edges.end();
  bool HasKeptEdge =
      std::find_if(Edges.begin(), Edges.end(), [&](const OverlayViewEdge &Edge) {
        return Edge.sourcesMember() && Manager.nodeKey(Edge.From) == Structured &&
               Edge.targetsMember() && Edge.To.Kind == OverlayMemberKind::Block &&
               Edge.To.Block == 2;
      }) != Edges.end();
  assert(!HasRemovedEdge);
  assert(HasKeptEdge);
}
void testOverlayBlockMemberMutationsUpdateOwnersAndViews() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {}));

  RegionTree Regions;
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions), Cfg);
  RegionOverlay *RootOverlay = Manager.root();
  assert(RootOverlay != nullptr);
  std::size_t Checkpoint = Manager.checkpoint();

  RootOverlay->addBlockMember(3);
  assert(Manager.ownerOf(3) == RootId);
  assert(Manager.members(RootId).back().Kind == OverlayMemberKind::Block);
  assert(Manager.members(RootId).back().Block == 3);
  RootOverlay->addEdge(0, 3);
  assert(Manager.quotientEdges(RootId, /*IncludeSuccessors=*/false).size() ==
         1);

  RootOverlay->removeBlockMember(3);
  assert(Manager.ownerOf(3) == InvalidRegionId);
  assert(Manager.sharedSuccessors(0).empty());
  assert(Manager.quotientEdges(RootId, /*IncludeSuccessors=*/false).empty());

  Manager.rollback(Checkpoint);
  Manager.commit(Checkpoint);
  assert(Manager.ownerOf(3) == InvalidRegionId);
  assert(Manager.members(RootId).size() == 1);
}
void testChildOverlayGraphKeepsExternalFollowPlaceholder() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {0, 1}));
  Cfg.addBlock(block(1, {}));

  OverlayManager Manager = RegionIdentifier::identifyOverlay(Cfg);
  RegionOverlay *Root = Manager.root();
  assert(Root != nullptr);
  assert(Root->children().size() == 1);

  RegionOverlay *Loop = Manager.getRegion(Root->children().front());
  assert(Loop != nullptr);
  assert(Loop->kind() == RegionKind::NaturalLoop);

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, *Loop);
  GraphNodeId HeadId = Graph.getNodeForBlock(0);
  GraphNodeId FollowId = Graph.getNodeForBlock(1);
  const MutableRegionNode *Head = Graph.getNode(HeadId);
  const MutableRegionNode *Follow = Graph.getNode(FollowId);
  assert(Head != nullptr);
  assert(Follow != nullptr);
  assert(Follow->ExternalPlaceholder);
  assert(Head->Succs.size() == 2);
  assert(Graph.hasEdge(HeadId, HeadId));
  assert(Graph.hasEdge(HeadId, FollowId));
  assert(Head->hasExternalSuccessor(1));
}
void testFinalizedChildSnapshotAddsParentVisibleSuccessor() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {0}));
  Cfg.addBlock(block(1, {}));

  RegionTree Regions;
  Region Child;
  Child.Kind = RegionKind::NaturalLoop;
  Child.Head = 0;
  Child.Blocks = {0};
  RegionId ChildId = Regions.addRegion(Child);
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1};
  Root.Children = {ChildId};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions));
  RegionOverlay *ChildOverlay = Manager.getRegion(ChildId);
  assert(ChildOverlay != nullptr);
  ChildOverlay->finalize(42, SuccessorSnapshot{{1}});
  OverlayNodeKey ChildKey = Manager.nodeKey(Manager.members(RootId)[0]);
  assert(Manager.sharedNodeSuccessors(ChildKey) ==
         std::vector<OverlayNodeKey>({OverlayNodeKey::block(1)}));

  RegionOverlay *RootOverlay = Manager.root();
  assert(RootOverlay != nullptr);
  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, *RootOverlay);

  GraphNodeId ChildNodeId = Graph.getNodeForBlock(0);
  GraphNodeId FollowNodeId = Graph.getNodeForBlock(1);
  const MutableRegionNode *ChildNode = Graph.getNode(ChildNodeId);
  const MutableRegionNode *FollowNode = Graph.getNode(FollowNodeId);
  assert(ChildNode != nullptr);
  assert(FollowNode != nullptr);
  assert(!FollowNode->ExternalPlaceholder);
  // Block 1 is an internal sibling member of the parent overlay, so it must
  // be reachable through the graph edge rather than duplicated into
  // ExternalSuccs.
  assert(!ChildNode->hasExternalSuccessor(1));
  assert(Graph.hasEdge(ChildNodeId, FollowNodeId));
}
void testOverlayGraphUsesStructuredMemberSourceRegion() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(block(2, {}));

  RegionTree Regions;
  Region Child;
  Child.Kind = RegionKind::NaturalLoop;
  Child.Head = 1;
  Child.Blocks = {1};
  RegionId ChildId = Regions.addRegion(Child);
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2};
  Root.Children = {ChildId};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions));
  RegionOverlay *ChildOverlay = Manager.getRegion(ChildId);
  assert(ChildOverlay != nullptr);
  ChildOverlay->finalize(42, SuccessorSnapshot{{2}});
  assert(Manager.members(RootId)[0].Kind == OverlayMemberKind::Structured);
  assert(Manager.members(RootId)[0].Region == ChildId);
  OverlayNodeKey ChildKey = Manager.nodeKey(Manager.members(RootId)[0]);
  assert(ChildKey.isStructured());
  assert(ChildKey.StructuredRoot == 42);
  assert(ChildKey.Region == ChildId);
  assert(Manager.representativeBlock(Manager.members(RootId)[0]) == 1);
  assert(Manager.sharedNodeSuccessors(ChildKey) ==
         std::vector<OverlayNodeKey>({OverlayNodeKey::block(2)}));
  assert(Manager.visibleSuccessors(RootId).empty());
  Manager.addNodeEdge(ChildKey, OverlayNodeKey::block(3));
  assert(Manager.visibleSuccessors(RootId) == std::vector<BlockId>({3}));
  Manager.hideNodeEdge(RootId, ChildKey, OverlayNodeKey::block(3));
  assert(Manager.visibleSuccessors(RootId).empty());
  Manager.addNodeEdge(ChildKey, OverlayNodeKey::block(3));
  assert(Manager.visibleSuccessors(RootId) == std::vector<BlockId>({3}));
  OverlayNodeKey ExternalStructured = OverlayNodeKey::structured(77);
  Manager.addNodeEdge(ChildKey, ExternalStructured);
  std::vector<OverlayNodeKey> NodeSuccs = Manager.visibleNodeSuccessors(RootId);
  assert(std::find(NodeSuccs.begin(), NodeSuccs.end(),
                   OverlayNodeKey::block(3)) != NodeSuccs.end());
  assert(std::find(NodeSuccs.begin(), NodeSuccs.end(),
                   ExternalStructured) != NodeSuccs.end());
  assert(Manager.visibleSuccessors(RootId) == std::vector<BlockId>({3}));
  std::vector<OverlayViewEdge> FullEdges =
      Manager.quotientEdges(RootId, /*IncludeSuccessors=*/true);
  auto HasStructuredToFollow =
      std::find_if(FullEdges.begin(), FullEdges.end(),
                   [&](const OverlayViewEdge &Edge) {
                     return Edge.From.Kind == OverlayMemberKind::Structured &&
                            Edge.From.StructuredRoot == 42 &&
                            Edge.To.Kind == OverlayMemberKind::Block &&
                            Edge.To.Block == 2;
                   }) != FullEdges.end();
  assert(HasStructuredToFollow);

  RegionOverlay *RootOverlay = Manager.root();
  assert(RootOverlay != nullptr);
  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, *RootOverlay);
  GraphNodeId ChildNodeId = Graph.getNodeForBlock(1);
  const MutableRegionNode *ChildNode = Graph.getNode(ChildNodeId);
  assert(ChildNode != nullptr);
  assert(ChildNode->StructuredRoot == 42);
  assert(ChildNode->Blocks == std::vector<BlockId>({1}));
  assert(ChildNode->SourceNodes == std::vector<OverlayNodeKey>({ChildKey}));
  // Block 2 is a sibling parent member, so it is an internal graph edge, not
  // an ExternalSuccs entry.
  assert(!ChildNode->hasExternalSuccessor(2));
  GraphNodeId FollowNodeId = Graph.getNodeForBlock(2);
  assert(FollowNodeId != InvalidGraphNodeId);
  assert(Graph.hasEdge(ChildNodeId, FollowNodeId));
}
void testFinalizedChildSnapshotSkipsParentLoopHead() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(branchBlock(1, {1}));
  Cfg.addBlock(block(2, {}));

  RegionTree Regions;
  Region Child;
  Child.Kind = RegionKind::NaturalLoop;
  Child.Head = 1;
  Child.Blocks = {1};
  RegionId ChildId = Regions.addRegion(Child);
  Region ParentLoop;
  ParentLoop.Kind = RegionKind::NaturalLoop;
  ParentLoop.Head = 0;
  ParentLoop.Blocks = {0, 1, 2};
  ParentLoop.Children = {ChildId};
  RegionId ParentLoopId = Regions.addRegion(ParentLoop);
  Regions.setRoot(ParentLoopId);

  OverlayManager Manager(std::move(Regions));
  RegionOverlay *ChildOverlay = Manager.getRegion(ChildId);
  assert(ChildOverlay != nullptr);
  ChildOverlay->finalize(42, SuccessorSnapshot{{0, 2}});
  OverlayNodeKey ChildKey = Manager.nodeKey(Manager.members(ParentLoopId)[0]);
  assert(Manager.sharedNodeSuccessors(ChildKey) ==
         std::vector<OverlayNodeKey>({OverlayNodeKey::block(2)}));

  RegionOverlay *ParentOverlay = Manager.root();
  assert(ParentOverlay != nullptr);
  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, *ParentOverlay);

  GraphNodeId ChildNodeId = Graph.getNodeForBlock(1);
  GraphNodeId ParentHeadId = Graph.getNodeForBlock(0);
  GraphNodeId FollowNodeId = Graph.getNodeForBlock(2);
  const MutableRegionNode *ChildNode = Graph.getNode(ChildNodeId);
  assert(ChildNode != nullptr);
  assert(!ChildNode->hasExternalSuccessor(0));
  // Block 2 is a parent overlay sibling member; the snapshot exposes it as an
  // internal edge instead of an ExternalSuccs entry.
  assert(!ChildNode->hasExternalSuccessor(2));
  assert(!Graph.hasEdge(ChildNodeId, ParentHeadId));
  assert(Graph.hasEdge(ChildNodeId, FollowNodeId));
}
void testRefineCyclicOverlayMarksSuccessorBreakEdge() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(branchBlock(1, {2, 4}));
  Cfg.addBlock(branchBlock(2, {3, 4}));
  Cfg.addBlock(block(3, {1}));
  Cfg.addBlock(block(4, {}));

  RegionTree Regions;
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3, 4};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions), Cfg);
  RegionOverlay *RootOverlay = Manager.root();
  assert(RootOverlay != nullptr);

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, *RootOverlay);
  GraphNodeId BreakSourceId = Graph.getNodeForBlock(2);
  assert(BreakSourceId != InvalidGraphNodeId);

  StructuredTree Tree;
  TestPhoenixStructurer Structurer;
  assert(Structurer.refineCyclic(Cfg, Manager.regionTree(), *RootOverlay->region(),
                                 Graph, Tree, RootOverlay));

  const MutableRegionNode *BreakSource = Graph.getNode(BreakSourceId);
  assert(BreakSource != nullptr);
  assert(BreakSource->StructuredRoot != InvalidNodeId);
  assert(treeContainsKind(Tree, BreakSource->StructuredRoot,
                          StructuredNodeKind::Break));

  const std::vector<OverlayMember> &Members = Manager.members(RootId);
  auto LoopIt =
      std::find_if(Members.begin(), Members.end(), [](const OverlayMember &Member) {
        return Member.Kind == OverlayMemberKind::Structured;
      });
  assert(LoopIt != Members.end());
  OverlayNodeKey LoopNode = Manager.nodeKey(*LoopIt);

  std::vector<OverlayViewEdge> Edges =
      Manager.quotientEdges(RootId, /*IncludeSuccessors=*/true);
  bool HasFollowEdge =
      std::find_if(Edges.begin(), Edges.end(), [&](const OverlayViewEdge &Edge) {
        OverlayNodeKey Target =
            Edge.targetsMember() ? Manager.nodeKey(Edge.To) : Edge.targetNode();
        return Edge.sourcesMember() && Manager.nodeKey(Edge.From) == LoopNode &&
               Target == OverlayNodeKey::block(4);
      }) != Edges.end();
  assert(HasFollowEdge);
}
void testRefineCyclicDropsOverlayRefinementMarksAfterCollapse() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  Cfg.addBlock(block(1, {0}));
  Cfg.addBlock(block(2, {}));

  RegionTree Regions;
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions), Cfg);
  RegionOverlay *RootOverlay = Manager.root();
  assert(RootOverlay != nullptr);

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, *RootOverlay);
  RootOverlay->markEdge(OverlayEdgeEndpoint::member(OverlayMember::block(0)),
                        OverlayEdgeEndpoint::member(OverlayMember::block(2)),
                        "cyclic_refinement_outgoing");

  StructuredTree Tree;
  TestPhoenixStructurer Structurer;
  assert(Structurer.refineCyclic(Cfg, Manager.regionTree(), *RootOverlay->region(),
                                 Graph, Tree, RootOverlay));

  const std::vector<OverlayMember> &Members = Manager.members(RootId);
  auto StructuredIt =
      std::find_if(Members.begin(), Members.end(), [](const OverlayMember &Member) {
        return Member.Kind == OverlayMemberKind::Structured;
      });
  assert(StructuredIt != Members.end());
  OverlayNodeKey Structured = Manager.nodeKey(*StructuredIt);

  std::vector<OverlayViewEdge> Edges =
      Manager.quotientEdges(RootId, /*IncludeSuccessors=*/false);
  bool HasFollowEdge =
      std::find_if(Edges.begin(), Edges.end(),
                   [&](const OverlayViewEdge &Edge) {
                     return Edge.sourcesMember() &&
                            Manager.nodeKey(Edge.From) == Structured &&
                            Edge.targetsMember() &&
                            Edge.To.Kind == OverlayMemberKind::Block &&
                            Edge.To.Block == 2;
                   }) != Edges.end();
  assert(HasFollowEdge);
}
void testRefineCyclicOverlayVirtualizesExtraContinues() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(branchBlock(1, {2, 5}));
  Cfg.addBlock(branchBlock(2, {3, 4}));
  Cfg.addBlock(block(3, {1}));
  Cfg.addBlock(block(4, {1}));
  Cfg.addBlock(block(5, {}));

  RegionTree Regions;
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3, 4, 5};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions), Cfg);
  RegionOverlay *RootOverlay = Manager.root();
  assert(RootOverlay != nullptr);

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, *RootOverlay);
  StructuredTree Tree;
  TestPhoenixStructurer Structurer;

  assert(Structurer.refineCyclic(Cfg, Manager.regionTree(), *RootOverlay->region(),
                                 Graph, Tree, RootOverlay));
  assert(Graph.virtualEdges().size() == 1);
  assert(Graph.virtualEdges().front().Kind == VirtualEdgeKind::Continue);
  assert(Graph.virtualEdges().front().FromBlock == 4);
  assert(Graph.virtualEdges().front().ToBlock == 1);

  const std::vector<OverlayMember> &Members = Manager.members(RootId);
  auto LoopIt =
      std::find_if(Members.begin(), Members.end(), [](const OverlayMember &Member) {
        return Member.Kind == OverlayMemberKind::Structured;
      });
  assert(LoopIt != Members.end());
  OverlayNodeKey LoopNode = Manager.nodeKey(*LoopIt);

  std::vector<OverlayViewEdge> Edges =
      Manager.quotientEdges(RootId, /*IncludeSuccessors=*/true,
                            /*IncludeMarkedEdges=*/true);
  bool HasFollowEdge =
      std::find_if(Edges.begin(), Edges.end(), [&](const OverlayViewEdge &Edge) {
        OverlayNodeKey Target =
            Edge.targetsMember() ? Manager.nodeKey(Edge.To) : Edge.targetNode();
        return Edge.sourcesMember() && Manager.nodeKey(Edge.From) == LoopNode &&
               Target == OverlayNodeKey::block(5);
      }) != Edges.end();
  bool HasHeadEdge =
      std::find_if(Edges.begin(), Edges.end(), [&](const OverlayViewEdge &Edge) {
        OverlayNodeKey Target =
            Edge.targetsMember() ? Manager.nodeKey(Edge.To) : Edge.targetNode();
        return Edge.sourcesMember() && Manager.nodeKey(Edge.From) == LoopNode &&
               Target == OverlayNodeKey::block(1);
      }) != Edges.end();
  assert(HasFollowEdge);
  assert(!HasHeadEdge);
}
void testRefineCyclicOverlayVirtualizesNonFollowExits() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(branchBlock(1, {2, 5}));
  Cfg.addBlock(branchBlock(2, {3, 6}));
  Cfg.addBlock(block(3, {1}));
  Cfg.addBlock(block(5, {}));
  Cfg.addBlock(block(6, {}));

  RegionTree Regions;
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3, 5, 6};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions), Cfg);
  RegionOverlay *RootOverlay = Manager.root();
  assert(RootOverlay != nullptr);

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, *RootOverlay);
  StructuredTree Tree;
  TestPhoenixStructurer Structurer;

  assert(Structurer.refineCyclic(Cfg, Manager.regionTree(), *RootOverlay->region(),
                                 Graph, Tree, RootOverlay));
  assert(Graph.virtualEdges().size() == 1);
  assert(Graph.virtualEdges().front().ToBlock == 6);

  const std::vector<OverlayMember> &Members = Manager.members(RootId);
  auto LoopIt =
      std::find_if(Members.begin(), Members.end(), [](const OverlayMember &Member) {
        return Member.Kind == OverlayMemberKind::Structured;
      });
  assert(LoopIt != Members.end());
  OverlayNodeKey LoopNode = Manager.nodeKey(*LoopIt);

  std::vector<OverlayViewEdge> Edges =
      Manager.quotientEdges(RootId, /*IncludeSuccessors=*/true,
                            /*IncludeMarkedEdges=*/true);
  bool HasFollowEdge =
      std::find_if(Edges.begin(), Edges.end(), [&](const OverlayViewEdge &Edge) {
        OverlayNodeKey Target =
            Edge.targetsMember() ? Manager.nodeKey(Edge.To) : Edge.targetNode();
        return Edge.sourcesMember() && Manager.nodeKey(Edge.From) == LoopNode &&
               Target == OverlayNodeKey::block(5);
      }) != Edges.end();
  bool HasNonFollowEdge =
      std::find_if(Edges.begin(), Edges.end(), [&](const OverlayViewEdge &Edge) {
        OverlayNodeKey Target =
            Edge.targetsMember() ? Manager.nodeKey(Edge.To) : Edge.targetNode();
        return Edge.sourcesMember() && Manager.nodeKey(Edge.From) == LoopNode &&
               Target == OverlayNodeKey::block(6);
      }) != Edges.end();
  assert(HasFollowEdge);
  assert(!HasNonFollowEdge);
}
