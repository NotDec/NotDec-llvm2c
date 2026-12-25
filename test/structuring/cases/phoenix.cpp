// Phoenix structurer 的 last-resort / fallback 路径
//
// 用例来自原 structuring_analysis_test.cpp；夹具在
// structuring_analysis_test_helpers.h，调用顺序在 main 里保持原样。

#include "structuring_analysis_test_helpers.h"

void testPhoenixStructurerRendersElseIfScope() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  CFGBlock Then = block(1, {3});
  Then.Statements.push_back({41});
  Cfg.addBlock(std::move(Then));

  CFGBlock Else = block(2, {3});
  Else.Statements.push_back({42});
  Cfg.addBlock(std::move(Else));

  CFGBlock Merge = block(3, {});
  Merge.Terminator = TerminatorKind::Return;
  Merge.Statements.push_back({43});
  Cfg.addBlock(std::move(Merge));

  StructuredTree Tree = PhoenixStructurer().structure(Cfg);
  bool FoundIf = false;
  bool FoundThen = false;
  bool FoundElse = false;
  for (const StructuredNode &Node : Tree.nodes()) {
    if (Node.Kind == StructuredNodeKind::If) {
      FoundIf = true;
    } else if (Node.Kind == StructuredNodeKind::BasicBlock && Node.Block == 1) {
      FoundThen = hasSinglePayload(Node.Statements, 41);
    } else if (Node.Kind == StructuredNodeKind::BasicBlock && Node.Block == 2) {
      FoundElse = hasSinglePayload(Node.Statements, 42);
    }
  }

  assert(FoundIf);
  assert(FoundThen);
  assert(FoundElse);
}
void testPhoenixAcyclicChildFollowFallsThroughWithoutGoto() {
  // Nested if-chain with several shared tails and terminal exits.  Acyclic
  // child regions are structured bottom-up; each child's single structured
  // root must fall through to its follow block instead of emitting an explicit
  // goto to the external placeholder at every region boundary.
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {2, 1}));
  Cfg.addBlock(block(1, {}));
  Cfg.addBlock(branchBlock(2, {4, 18}));
  Cfg.addBlock(branchBlock(4, {13, 5}));
  Cfg.addBlock(branchBlock(5, {12, 6}));
  Cfg.addBlock(branchBlock(6, {7, 9}));
  Cfg.addBlock(branchBlock(7, {8, 9}));
  Cfg.addBlock(branchBlock(8, {10, 9}));
  Cfg.addBlock(block(9, {12}));
  Cfg.addBlock(branchBlock(10, {12, 11}));
  Cfg.addBlock(block(11, {12}));
  Cfg.addBlock(block(12, {14}));
  Cfg.addBlock(block(13, {14}));
  Cfg.addBlock(branchBlock(14, {18, 15}));
  Cfg.addBlock(branchBlock(15, {17, 16}));
  Cfg.addBlock(block(16, {}));
  Cfg.addBlock(block(17, {}));
  Cfg.addBlock(block(18, {}));

  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  bool HasAcyclicRegion = false;
  for (const Region &R : Regions.regions()) {
    HasAcyclicRegion |= R.Kind == RegionKind::Acyclic;
  }
  assert(HasAcyclicRegion);

  StructuredTree Tree = PhoenixStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  // Raw Phoenix may still virtualize internal shared tails (e.g. block 9), but
  // the child-region follow blocks (12, 14, 18) must be reached by fallthrough
  // rather than an explicit goto appended at each region boundary.
  assert(!treeContainsGotoTarget(Tree, Tree.root(), 12));
  assert(!treeContainsGotoTarget(Tree, Tree.root(), 14));
  assert(!treeContainsGotoTarget(Tree, Tree.root(), 18));
  for (BlockId Id : {0, 1, 2, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13,
                     14, 15, 16, 17, 18}) {
    assert(treeBlockCount(Tree, Tree.root(), Id) == 1);
  }
}
void testPhoenixFallbackSkipsInternalCollapsedSuccessor() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 4}));
  Cfg.addBlock(branchBlock(1, {2, 4}));
  Cfg.addBlock(branchBlock(2, {3, 4}));
  Cfg.addBlock(block(3, {4}));
  Cfg.addBlock(block(4, {5}));
  Cfg.addBlock(block(5, {5}));

  StructuredTree Tree = PhoenixStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  assert(treeContainsKind(Tree, Tree.root(), StructuredNodeKind::InfiniteLoop));
  assert(!treeContainsGotoBeforeLoop(Tree, Tree.root(), 4, 5));
}
void testPhoenixFallbackDropsUnreachableSiblingAfterGoto() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(block(2, {}));
  Cfg.addBlock(block(4, {}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 1;
  Root.Blocks = {1, 2, 4};

  StructuredTree Tree;
  UnreachableSiblingStructurer Structurer;
  NodeId RootNode = Structurer.structureRegion(Cfg, Root, Tree);
  assert(RootNode != InvalidNodeId);
  assert(!treeContainsBlockKind(Tree, RootNode, StructuredNodeKind::BasicBlock,
                                20));
  assert(treeContainsGotoTarget(Tree, RootNode, 4));
}
void testPhoenixFallbackDropsGotoToNestedSequenceEntry() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(1, {3}));
  Cfg.addBlock(block(3, {}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 1;
  Root.Blocks = {1, 3};

  StructuredTree Tree;
  NestedSequenceFallthroughStructurer Structurer;
  NodeId RootNode = Structurer.structureRegion(Cfg, Root, Tree);
  assert(RootNode != InvalidNodeId);
  assert(!treeContainsGotoTarget(Tree, RootNode, 3));
  assert(treeContainsBlockKind(Tree, RootNode, StructuredNodeKind::Label, 3));
}
void testAcyclicFallbackPreservesFollowGotoBeforeSibling() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {2, 1}));
  Cfg.addBlock(branchBlock(1, {2, 3}));
  Cfg.addBlock(branchBlock(2, {3, 4}));
  Cfg.addBlock(block(3, {4}));
  Cfg.addBlock(block(4, {}));

  StructuredTree Tree = PhoenixStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  // The 2->4 and 3->4 paths must keep an explicit transfer to block 4 before
  // the sibling block 1; otherwise control would fall through into block 1.
  assert(treeContainsGotoTarget(Tree, Tree.root(), 4));
  assert(treeBlockCount(Tree, Tree.root(), 1) == 1);
  assert(treeBlockCount(Tree, Tree.root(), 4) == 1);
}
void testNaturalLoopKeepsNonFollowExitToParentBlock() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(branchBlock(1, {2, 5}));
  Cfg.addBlock(branchBlock(2, {3, 4}));
  Cfg.addBlock(block(3, {5}));
  Cfg.addBlock(block(4, {1}));
  Cfg.addBlock(block(5, {}));

  StructuredTree Tree = PhoenixStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  // The loop head stays block 1: the non-follow exit 2 -> 3 targets a
  // parent-owned block, so reducing the loop must not be rejected as if it
  // detached a block inside the current region.
  assert(treeContainsBlockKind(Tree, Tree.root(),
                               StructuredNodeKind::While, 1));
  assert(!treeContainsBlockKind(Tree, Tree.root(),
                                StructuredNodeKind::While, 2));
  assert(!treeContainsGotoTarget(Tree, Tree.root(), 1));
  for (BlockId Id : {0, 2, 3, 4, 5}) {
    assert(treeBlockCount(Tree, Tree.root(), Id) == 1);
  }
}
void testGuardedSkipToLoopHeadFoldsGoto() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(branchBlock(1, {2, 8}));
  Cfg.addBlock(branchBlock(2, {3, 4}));
  Cfg.addBlock(block(3, {7}));
  Cfg.addBlock(branchBlock(4, {5, 7}));
  Cfg.addBlock(branchBlock(5, {9, 4}));
  Cfg.addBlock(block(7, {1}));
  Cfg.addBlock(block(8, {}));
  Cfg.addBlock(block(9, {}));

  StructuredTree Tree = PhoenixStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  // The guard in block 2 that skips block 3 to the nested loop head block 4 is
  // folded into the guard's conditional arm, so the loop head is entered
  // without an explicit goto while the nested loop remains structured.
  assert(!treeContainsGotoTarget(Tree, Tree.root(), 4));
  assert(treeContainsBlockKind(Tree, Tree.root(),
                               StructuredNodeKind::While, 4));
}

void testUntouchableGotoToTargetedLoopHeadKeepsLabel() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 10}));
  Cfg.addBlock(branchBlock(1, {2, 8}));
  Cfg.addBlock(branchBlock(2, {3, 4}));
  Cfg.addBlock(block(3, {7}));
  Cfg.addBlock(branchBlock(4, {5, 7}));
  Cfg.addBlock(branchBlock(5, {9, 4}));
  Cfg.addBlock(block(7, {1}));
  Cfg.addBlock(block(8, {}));
  Cfg.addBlock(block(9, {}));
  Cfg.addBlock(block(10, {3}));

  StructuredTree Tree = PhoenixStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  // Block 10 is an external CFG predecessor of the wrapped block 3, so the
  // guard in block 2 cannot be folded into the loop head.  The explicit goto
  // and loop-head label must both remain rendered.
  assert(treeContainsGotoTarget(Tree, Tree.root(), 4));
  assert(treeContainsBlockKind(Tree, Tree.root(),
                               StructuredNodeKind::While, 4));
  assert(treeContainsBlockKind(Tree, Tree.root(),
                               StructuredNodeKind::Label, 4));
}
namespace {
class InjectedDoWhileLatchGotoStructurer : public PhoenixStructurer {
public:
  NodeId structureRegion(const StructuredCFG &Cfg, RegionOverlay &Overlay,
                         StructuredTree &Tree) override {
    (void)Cfg;
    (void)Overlay;
    StructuredNode Body;
    Body.Kind = StructuredNodeKind::Sequence;
    StructuredNode BodyBlock;
    BodyBlock.Kind = StructuredNodeKind::BasicBlock;
    BodyBlock.Block = 0;
    Body.Children.push_back(Tree.addNode(std::move(BodyBlock)));
    NodeId BodyId = Tree.addNode(std::move(Body));

    StructuredNode Loop;
    Loop.Kind = StructuredNodeKind::DoWhile;
    Loop.Block = 1;
    Loop.Body = BodyId;
    NodeId LoopId = Tree.addNode(std::move(Loop));

    StructuredNode Goto;
    Goto.Kind = StructuredNodeKind::Goto;
    Goto.Target = 1;
    NodeId GotoId = Tree.addNode(std::move(Goto));

    StructuredNode Root;
    Root.Kind = StructuredNodeKind::Sequence;
    Root.Children = {GotoId, LoopId};
    return Tree.addNode(std::move(Root));
  }
};
} // namespace
void testDoWhileLatchGotoLabelPlacedInsideBodyEnd() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {}));

  InjectedDoWhileLatchGotoStructurer Structurer;
  StructuredTree Tree = Structurer.structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  const StructuredNode *Loop =
      findFirstNodeKind(Tree, Tree.root(), StructuredNodeKind::DoWhile);
  assert(Loop != nullptr);
  assert(Loop->Block == 1);
  const StructuredNode *Body = Tree.getNode(Loop->Body);
  assert(Body != nullptr);
  assert(Body->Kind == StructuredNodeKind::Sequence);
  assert(!Body->Children.empty());
  const StructuredNode *Last = Tree.getNode(Body->Children.back());
  assert(Last != nullptr);
  assert(Last->Kind == StructuredNodeKind::Label);
  assert(Last->Block == 1);
  // The label must not be wrapped before the loop: jumping to a do-while's
  // latch block has to evaluate the condition without re-running the body.
  const StructuredNode *Root = Tree.getNode(Tree.root());
  assert(Root != nullptr);
  assert(Root->Kind == StructuredNodeKind::Sequence);
  assert(Root->Children.size() == 2);
  const StructuredNode *LoopChild = Tree.getNode(Root->Children[1]);
  assert(LoopChild != nullptr);
  assert(LoopChild->Kind == StructuredNodeKind::DoWhile);
}
void testSAILRImprovePhoenixFlagFollowsConstructor() {
  TestSAILRStructurer Enabled;
  TestSAILRStructurer Disabled(/*ImprovePhoenix=*/false);
  assert(Enabled.useImprovedCyclicSchemas());
  assert(!Disabled.useImprovedCyclicSchemas());
}

namespace {

class ImprovedCyclicPhoenixStructurer : public PhoenixStructurer {
protected:
  bool useImprovedCyclicSchemas() const override { return true; }
};

class InjectedTreeStructurer : public PhoenixStructurer {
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
      if (Id != InvalidGraphNodeId) {
        Graph.setStructuredRoot(Id, InjectedRoot);
      }
    }
    return false;
  }

private:
  mutable bool Seeded = false;
};

NodeId finalizeInjectedTree(StructuredCFG &Cfg, StructuredTree &Tree,
                            NodeId RootNodeId) {
  Region RootRegion;
  RootRegion.Kind = RegionKind::Root;
  RootRegion.Head = 0;
  RootRegion.Blocks = {0};
  InjectedTreeStructurer Structurer;
  Structurer.InjectedRoot = RootNodeId;
  return Structurer.structureRegion(Cfg, RootRegion, Tree);
}

bool treeBlockHasPayload(const StructuredTree &Tree, NodeId Id, BlockId Block,
                         PayloadId Payload) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if (Node->Kind == StructuredNodeKind::BasicBlock && Node->Block == Block &&
      hasSinglePayload(Node->Statements, Payload)) {
    return true;
  }
  for (NodeId Child : Node->Children) {
    if (treeBlockHasPayload(Tree, Child, Block, Payload)) {
      return true;
    }
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    if (treeBlockHasPayload(Tree, Case.Body, Block, Payload)) {
      return true;
    }
  }
  return treeBlockHasPayload(Tree, Node->Then, Block, Payload) ||
         treeBlockHasPayload(Tree, Node->Else, Block, Payload) ||
         treeBlockHasPayload(Tree, Node->Body, Block, Payload) ||
         treeBlockHasPayload(Tree, Node->Default, Block, Payload);
}

bool treeBlockNestedInIf(const StructuredTree &Tree, NodeId Id,
                         BlockId Block) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if (Node->Kind == StructuredNodeKind::If) {
    if (treeBlockCount(Tree, Node->Then, Block) != 0 ||
        treeBlockCount(Tree, Node->Else, Block) != 0) {
      return true;
    }
  }
  for (NodeId Child : Node->Children) {
    if (treeBlockNestedInIf(Tree, Child, Block)) {
      return true;
    }
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    if (treeBlockNestedInIf(Tree, Case.Body, Block)) {
      return true;
    }
  }
  return treeBlockNestedInIf(Tree, Node->Then, Block) ||
         treeBlockNestedInIf(Tree, Node->Else, Block) ||
         treeBlockNestedInIf(Tree, Node->Body, Block) ||
         treeBlockNestedInIf(Tree, Node->Default, Block);
}

} // namespace

void testGuardedForwardSkipFoldsLoopGuardsKeepingLatch() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {5}));
  Cfg.addBlock(branchBlock(5, {8, 7}));
  Cfg.addBlock(branchBlock(8, {12, 9}));
  Cfg.addBlock(branchBlock(9, {12, 10}));
  Cfg.addBlock(branchBlock(10, {12, 11}));
  Cfg.addBlock(branchBlock(11, {12, 13}));
  CFGBlock Latch = block(12, {5});
  Latch.Statements.push_back({42});
  Cfg.addBlock(std::move(Latch));
  CFGBlock Follow = block(7, {});
  Follow.Terminator = TerminatorKind::Return;
  Follow.Statements.push_back({70});
  Cfg.addBlock(std::move(Follow));
  CFGBlock BreakExit = block(13, {});
  BreakExit.Terminator = TerminatorKind::Return;
  BreakExit.Statements.push_back({43});
  Cfg.addBlock(std::move(BreakExit));

  StructuredTree Tree = PhoenixStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Goto) == 0);
  assert(treeBlockCount(Tree, Tree.root(), 12) == 1);
  assert(treeBlockHasPayload(Tree, Tree.root(), 12, 42));
  assert(!treeBlockNestedInIf(Tree, Tree.root(), 12));
  const StructuredNode *While =
      findFirstNodeKind(Tree, Tree.root(), StructuredNodeKind::While);
  assert(While != nullptr && While->Block == 5);
  assert(treeBlockCount(Tree, While->Body, 12) == 1);
  assert(treeKindCount(Tree, While->Body, StructuredNodeKind::If) == 4);

  auto FindIfByBlock = [&](auto &&Self, NodeId Id,
                           BlockId Block) -> const StructuredNode * {
    const StructuredNode *Node = Tree.getNode(Id);
    if (Node == nullptr) {
      return nullptr;
    }
    if (Node->Kind == StructuredNodeKind::If && Node->Block == Block) {
      return Node;
    }
    for (NodeId Child : Node->Children) {
      if (const StructuredNode *Found = Self(Self, Child, Block)) {
        return Found;
      }
    }
    for (const StructuredSwitchCase &Case : Node->StructuredCases) {
      if (const StructuredNode *Found = Self(Self, Case.Body, Block)) {
        return Found;
      }
    }
    for (NodeId Child : {Node->Then, Node->Else, Node->Body, Node->Default}) {
      if (Child != InvalidNodeId) {
        if (const StructuredNode *Found = Self(Self, Child, Block)) {
          return Found;
        }
      }
    }
    return nullptr;
  };

  // Each folded guard keeps its condition direction: the skip condition is
  // negated and the wrapped continuation becomes the Then arm.
  const StructuredNode *Guard8 =
      FindIfByBlock(FindIfByBlock, While->Body, 8);
  const StructuredNode *Guard9 =
      FindIfByBlock(FindIfByBlock, While->Body, 9);
  const StructuredNode *Guard10 =
      FindIfByBlock(FindIfByBlock, While->Body, 10);
  const StructuredNode *Guard11 =
      FindIfByBlock(FindIfByBlock, While->Body, 11);
  assert(Guard8 != nullptr && Guard8->ConditionNegated);
  assert(Guard9 != nullptr && Guard9->ConditionNegated);
  assert(Guard10 != nullptr && Guard10->ConditionNegated);
  assert(Guard11 != nullptr && Guard11->ConditionNegated);

  // The wrapped range for each guard is exact: it includes only the blocks
  // between the guard and the latch label 12, never the latch itself.
  const std::vector<std::pair<const StructuredNode *, std::vector<BlockId>>>
      ExpectedWrapped = {
          {Guard8, {9, 10, 11, 13}},
          {Guard9, {10, 11, 13}},
          {Guard10, {11, 13}},
          {Guard11, {13}},
      };
  for (const auto &Entry : ExpectedWrapped) {
    for (BlockId Block : Entry.second) {
      assert(treeBlockCount(Tree, Entry.first->Then, Block) == 1);
    }
    assert(treeBlockCount(Tree, Entry.first->Then, 12) == 0);
    assert(treeBlockCount(Tree, Entry.first->Then, 5) == 0);
  }
  assert(treeBlockCount(Tree, Guard8->Then, 8) == 0);
  assert(treeBlockCount(Tree, Guard9->Then, 9) == 0);
  assert(treeBlockCount(Tree, Guard10->Then, 10) == 0);
  assert(treeBlockCount(Tree, Guard11->Then, 11) == 0);
}

void testGuardedForwardSkipRejectsExternalGotoIntoTail() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {}));
  Cfg.addBlock(branchBlock(1, {5, 2}));
  Cfg.addBlock(block(2, {3}));
  Cfg.addBlock(block(3, {5}));
  Cfg.addBlock(block(5, {}));
  Cfg.addBlock(branchBlock(9, {3, 5}));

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
  StructuredNode Guard;
  Guard.Kind = StructuredNodeKind::If;
  Guard.Block = 1;
  Guard.Condition = PayloadRef{7};
  Guard.Then = AddGoto(5);
  NodeId GuardId = Tree.addNode(std::move(Guard));

  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;
  Root.Children = {GuardId, AddLabel(2), AddBasicBlock(2), AddLabel(3),
                   AddBasicBlock(3), AddLabel(5), AddBasicBlock(5),
                   AddGoto(3)};
  NodeId PrebuiltRoot = Tree.addNode(std::move(Root));

  NodeId RootId = finalizeInjectedTree(Cfg, Tree, PrebuiltRoot);
  assert(RootId != InvalidNodeId);
  // The rendered external goto into the wrapped segment and the CFG
  // predecessor from block 9 must both keep the guard from folding.
  assert(treeContainsGotoTarget(Tree, RootId, 5));
  assert(treeContainsGotoTarget(Tree, RootId, 3));
  assert(treeContainsBlockKind(Tree, RootId, StructuredNodeKind::Label, 3));
  assert(treeBlockCount(Tree, RootId, 2) == 1);
  assert(treeBlockCount(Tree, RootId, 3) == 1);
  assert(treeBlockCount(Tree, RootId, 5) == 1);
  const StructuredNode *If =
      findFirstNodeKind(Tree, RootId, StructuredNodeKind::If);
  assert(If != nullptr && If->Block == 1);
  assert(!If->ConditionNegated);
}

void testGuardedForwardSkipRejectsExternalCfgPredecessor() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {}));
  Cfg.addBlock(branchBlock(1, {5, 2}));
  Cfg.addBlock(block(2, {3}));
  Cfg.addBlock(block(3, {5}));
  Cfg.addBlock(block(5, {}));
  Cfg.addBlock(branchBlock(9, {3, 5}));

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
  StructuredNode Guard;
  Guard.Kind = StructuredNodeKind::If;
  Guard.Block = 1;
  Guard.Condition = PayloadRef{7};
  Guard.Then = AddGoto(5);
  NodeId GuardId = Tree.addNode(std::move(Guard));

  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;
  Root.Children = {GuardId, AddLabel(2), AddBasicBlock(2), AddLabel(3),
                   AddBasicBlock(3), AddLabel(5), AddBasicBlock(5)};
  NodeId PrebuiltRoot = Tree.addNode(std::move(Root));

  NodeId RootId = finalizeInjectedTree(Cfg, Tree, PrebuiltRoot);
  assert(RootId != InvalidNodeId);
  // Block 3 has an external CFG predecessor (block 9) even though no rendered
  // goto references it yet, so folding must stay conservative.
  assert(treeContainsGotoTarget(Tree, RootId, 5));
  assert(treeContainsBlockKind(Tree, RootId, StructuredNodeKind::Label, 3));
  const StructuredNode *If =
      findFirstNodeKind(Tree, RootId, StructuredNodeKind::If);
  assert(If != nullptr && If->Block == 1);
  assert(!If->ConditionNegated);
}

void testImprovedPhoenixLoopEmitsMultipleBreakAndInlineTerminalExits() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(branchBlock(1, {2, 9}));
  Cfg.addBlock(branchBlock(2, {9, 3}));
  Cfg.addBlock(branchBlock(3, {10, 4}));
  CFGBlock ExitUnreachable = block(10, {});
  ExitUnreachable.Terminator = TerminatorKind::Unreachable;
  ExitUnreachable.Statements.push_back({1010});
  Cfg.addBlock(std::move(ExitUnreachable));
  Cfg.addBlock(branchBlock(4, {9, 5}));
  Cfg.addBlock(branchBlock(5, {11, 6}));
  CFGBlock ExitReturn = block(11, {});
  ExitReturn.Terminator = TerminatorKind::Return;
  ExitReturn.Statements.push_back({1111});
  Cfg.addBlock(std::move(ExitReturn));
  Cfg.addBlock(block(6, {1}));
  CFGBlock Follow = block(9, {});
  Follow.Terminator = TerminatorKind::Return;
  Follow.Statements.push_back({909});
  Cfg.addBlock(std::move(Follow));

  Region RootRegion;
  RootRegion.Kind = RegionKind::Root;
  RootRegion.Head = 0;
  RootRegion.Blocks = {0, 1, 2, 3, 4, 5, 6, 9, 10, 11};
  StructuredTree Tree;
  NodeId RootId =
      ImprovedCyclicPhoenixStructurer().structureRegion(Cfg, RootRegion, Tree);
  assert(RootId != InvalidNodeId);
  assert(treeKindCount(Tree, RootId, StructuredNodeKind::Goto) == 0);
  assert(treeKindCount(Tree, RootId, StructuredNodeKind::Break) == 2);
  const StructuredNode *While =
      findFirstNodeKind(Tree, RootId, StructuredNodeKind::While);
  assert(While != nullptr && While->Block == 1);
  assert(treeBlockCount(Tree, RootId, 10) == 1);
  assert(treeBlockCount(Tree, RootId, 11) == 1);
  assert(treeBlockCount(Tree, RootId, 9) == 1);
  assert(treeBlockCount(Tree, While->Body, 10) == 1);
  assert(treeBlockCount(Tree, While->Body, 11) == 1);
  assert(treeBlockCount(Tree, While->Body, 9) == 0);
  assert(treeBlockHasPayload(Tree, While->Body, 10, 1010));
  assert(treeBlockHasPayload(Tree, While->Body, 11, 1111));
  assert(treeKindCount(Tree, While->Body, StructuredNodeKind::Break) == 2);
  assert(treeKindCount(Tree, While->Body, StructuredNodeKind::Unreachable) >=
         1);
}

void testImprovedPhoenixLoopInlinesPlaceholderTerminalExits() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(branchBlock(1, {2, 8}));
  Cfg.addBlock(branchBlock(2, {3, 4}));
  CFGBlock ExitUnreachable = block(3, {});
  ExitUnreachable.Terminator = TerminatorKind::Unreachable;
  ExitUnreachable.Statements.push_back({303});
  Cfg.addBlock(std::move(ExitUnreachable));
  Cfg.addBlock(branchBlock(4, {5, 6}));
  CFGBlock ExitUnreachable2 = block(5, {});
  ExitUnreachable2.Terminator = TerminatorKind::Unreachable;
  ExitUnreachable2.Statements.push_back({505});
  Cfg.addBlock(std::move(ExitUnreachable2));
  Cfg.addBlock(block(6, {1}));
  CFGBlock Follow = block(8, {});
  Follow.Terminator = TerminatorKind::Return;
  Follow.Statements.push_back({808});
  Cfg.addBlock(std::move(Follow));

  StructuredTree Tree = ImprovedCyclicPhoenixStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  // Terminal exit placeholders owned by the outer region are moved into the
  // guard arms instead of becoming breaks that would exit to the loop follow.
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Break) == 0);
  assert(!treeContainsGotoTarget(Tree, Tree.root(), 3));
  assert(!treeContainsGotoTarget(Tree, Tree.root(), 5));
  const StructuredNode *While =
      findFirstNodeKind(Tree, Tree.root(), StructuredNodeKind::While);
  assert(While != nullptr && While->Block == 1);
  assert(treeBlockCount(Tree, Tree.root(), 3) == 1);
  assert(treeBlockCount(Tree, Tree.root(), 5) == 1);
  assert(treeBlockCount(Tree, Tree.root(), 8) == 1);
  assert(treeBlockCount(Tree, While->Body, 3) == 1);
  assert(treeBlockCount(Tree, While->Body, 5) == 1);
  assert(treeBlockCount(Tree, While->Body, 8) == 0);
  assert(treeBlockHasPayload(Tree, While->Body, 3, 303));
  assert(treeBlockHasPayload(Tree, While->Body, 5, 505));
  assert(treeBlockHasPayload(Tree, Tree.root(), 8, 808));
}

void testPlaceholderReturnExitWithDifferentBodyNotConvertedToBreak() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(branchBlock(1, {2, 8}));
  Cfg.addBlock(branchBlock(2, {3, 4}));
  CFGBlock ExitReturn1 = block(3, {});
  ExitReturn1.Terminator = TerminatorKind::Return;
  ExitReturn1.Statements.push_back({303});
  Cfg.addBlock(std::move(ExitReturn1));
  Cfg.addBlock(branchBlock(4, {5, 6}));
  CFGBlock ExitReturn2 = block(5, {});
  ExitReturn2.Terminator = TerminatorKind::Return;
  ExitReturn2.Statements.push_back({505});
  Cfg.addBlock(std::move(ExitReturn2));
  Cfg.addBlock(block(6, {1}));
  CFGBlock Follow = block(8, {});
  Follow.Terminator = TerminatorKind::Return;
  Follow.Statements.push_back({808});
  Cfg.addBlock(std::move(Follow));

  StructuredTree Tree = ImprovedCyclicPhoenixStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  // The placeholder Return exits carry payloads 303/505 that differ from the
  // loop follow return 808; they must stay as explicit exits rather than
  // collapsing into a bare `break;` that returns 808.
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Break) == 0);
  assert(treeBlockCount(Tree, Tree.root(), 3) == 1);
  assert(treeBlockCount(Tree, Tree.root(), 5) == 1);
  assert(treeBlockCount(Tree, Tree.root(), 8) == 1);
  assert(treeBlockHasPayload(Tree, Tree.root(), 3, 303));
  assert(treeBlockHasPayload(Tree, Tree.root(), 5, 505));
  assert(treeBlockHasPayload(Tree, Tree.root(), 8, 808));
}

void testNormalizeLoopBreakTargetsRespectsSwitchAndInnerLoopScope() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {}));
  CFGBlock Return3 = block(3, {});
  Return3.Terminator = TerminatorKind::Return;
  Return3.Statements.push_back({100});
  Cfg.addBlock(std::move(Return3));
  CFGBlock Return4 = block(4, {});
  Return4.Terminator = TerminatorKind::Return;
  Return4.Statements.push_back({100});
  Cfg.addBlock(std::move(Return4));
  CFGBlock Return8 = block(8, {});
  Return8.Terminator = TerminatorKind::Return;
  Return8.Statements.push_back({100});
  Cfg.addBlock(std::move(Return8));

  StructuredTree Tree;
  auto AddBreak = [&](BlockId Target) {
    StructuredNode BreakNode;
    BreakNode.Kind = StructuredNodeKind::Break;
    BreakNode.Target = Target;
    return Tree.addNode(std::move(BreakNode));
  };

  NodeId SwitchBreakId = AddBreak(3);
  StructuredNode Switch;
  Switch.Kind = StructuredNodeKind::Switch;
  Switch.Block = 2;
  Switch.StructuredCases.push_back(
      StructuredSwitchCase{PayloadRef{}, 3, SwitchBreakId});
  NodeId SwitchId = Tree.addNode(std::move(Switch));

  NodeId InnerBreakId = AddBreak(4);
  StructuredNode InnerBody;
  InnerBody.Kind = StructuredNodeKind::Sequence;
  InnerBody.Children.push_back(InnerBreakId);
  NodeId InnerBodyId = Tree.addNode(std::move(InnerBody));
  StructuredNode InnerLoop;
  InnerLoop.Kind = StructuredNodeKind::InfiniteLoop;
  InnerLoop.Block = 6;
  InnerLoop.BreakTarget = InvalidBlockId;
  InnerLoop.Body = InnerBodyId;
  NodeId InnerLoopId = Tree.addNode(std::move(InnerLoop));

  StructuredNode OuterBody;
  OuterBody.Kind = StructuredNodeKind::Sequence;
  OuterBody.Children = {SwitchId, InnerLoopId};
  NodeId OuterBodyId = Tree.addNode(std::move(OuterBody));

  StructuredNode OuterLoop;
  OuterLoop.Kind = StructuredNodeKind::While;
  OuterLoop.Block = 1;
  OuterLoop.BreakTarget = 8;
  OuterLoop.Body = OuterBodyId;
  NodeId OuterLoopId = Tree.addNode(std::move(OuterLoop));

  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;
  Root.Children = {OuterLoopId};
  NodeId PrebuiltRoot = Tree.addNode(std::move(Root));

  NodeId RootId = finalizeInjectedTree(Cfg, Tree, PrebuiltRoot);
  assert(RootId != InvalidNodeId);

  const StructuredNode *While =
      findFirstNodeKind(Tree, RootId, StructuredNodeKind::While);
  assert(While != nullptr && While->Block == 1);
  assert(While->BreakTarget == 8);

  std::vector<NodeId> Pending = {RootId};
  std::vector<BlockId> BreakTargets;
  while (!Pending.empty()) {
    NodeId Id = Pending.back();
    Pending.pop_back();
    const StructuredNode *Node = Tree.getNode(Id);
    if (Node == nullptr) {
      continue;
    }
    if (Node->Kind == StructuredNodeKind::Break) {
      BreakTargets.push_back(Node->Target);
    }
    for (NodeId Child : Node->Children) {
      Pending.push_back(Child);
    }
    for (const StructuredSwitchCase &Case : Node->StructuredCases) {
      Pending.push_back(Case.Body);
    }
    for (NodeId Child : {Node->Then, Node->Else, Node->Body, Node->Default}) {
      if (Child != InvalidNodeId) {
        Pending.push_back(Child);
      }
    }
  }
  assert(BreakTargets.size() == 2);
  bool SawSwitchBreak = false;
  bool SawInnerLoopBreak = false;
  for (BlockId Target : BreakTargets) {
    SawSwitchBreak |= Target == 3;
    SawInnerLoopBreak |= Target == 4;
    assert(Target != 8);
  }
  assert(SawSwitchBreak);
  assert(SawInnerLoopBreak);
}
