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
void testSAILRImprovePhoenixFlagFollowsConstructor() {
  TestSAILRStructurer Enabled;
  TestSAILRStructurer Disabled(/*ImprovePhoenix=*/false);
  assert(Enabled.useImprovedCyclicSchemas());
  assert(!Disabled.useImprovedCyclicSchemas());
}
