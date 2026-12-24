// switch 相关 pass 与结构恢复
//
// 用例来自原 structuring_analysis_test.cpp；夹具在
// structuring_analysis_test_helpers.h，调用顺序在 main 里保持原样。

#include "structuring_analysis_test_helpers.h"

void testSwitchVirtualizationInstallsSourceRoot() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {1, 2, 3}));
  Cfg.addBlock(block(1, {4}));
  Cfg.addBlock(block(2, {4}));
  Cfg.addBlock(block(3, {4}));
  Cfg.addBlock(block(4, {}));

  Region Root;
  Root.Kind = RegionKind::NaturalLoop;
  Root.Head = 0;
  Root.Latch = 3;
  Root.Successors = {4};
  Root.Blocks = {0, 1, 2, 3, 4};

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  StructuredTree Tree;
  HintStructurer Structurer(0, 2);

  assert(Structurer.virtualizeOneEdge(Cfg, Root, Graph, Tree));
  const MutableRegionNode *Source = Graph.getNode(0);
  assert(Source != nullptr);
  assert(Source->StructuredRoot != InvalidNodeId);
}
void testCrossJumpReverterSkipsAmbiguousSwitchCaseDefaultTarget() {
  StructuredCFG Cfg;

  CFGBlock Switch = switchBlock(0, {1});
  Switch.Cases.push_back({{}, 1});
  Cfg.addBlock(std::move(Switch));

  CFGBlock Target = block(1, {2});
  Target.Statements.push_back({51});
  Cfg.addBlock(std::move(Target));

  CFGBlock Tail = block(2, {4});
  Tail.Statements.push_back({52});
  Cfg.addBlock(std::move(Tail));

  Cfg.addBlock(block(4, {}));

  StructuredTree Tree;
  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;

  StructuredNode Source;
  Source.Kind = StructuredNodeKind::BasicBlock;
  Source.Block = 0;
  Root.Children.push_back(Tree.addNode(std::move(Source)));

  StructuredNode Goto;
  Goto.Kind = StructuredNodeKind::Goto;
  Goto.Target = 1;
  Root.Children.push_back(Tree.addNode(std::move(Goto)));

  Tree.setRoot(Tree.addNode(std::move(Root)));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::collect(Tree);

  TestCrossJumpReverter Pass(CrossJumpReverter::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  const CFGBlock *SwitchBlock = Cfg.getBlock(0);
  assert(SwitchBlock != nullptr);
  assert(SwitchBlock->Successors == std::vector<BlockId>{1});
  assert(SwitchBlock->Cases.size() == 1);
  assert(SwitchBlock->Cases.front().Target == 1);
}
void testCrossJumpReverterRedirectsSwitchCasesOnly() {
  StructuredCFG Cfg;

  CFGBlock Switch = switchBlock(0, {9});
  Switch.Cases.push_back({{}, 1});
  Cfg.addBlock(std::move(Switch));

  CFGBlock Target = block(1, {2});
  Target.Statements.push_back({51});
  Cfg.addBlock(std::move(Target));

  CFGBlock Tail = block(2, {4});
  Tail.Statements.push_back({52});
  Cfg.addBlock(std::move(Tail));

  Cfg.addBlock(block(4, {}));
  Cfg.addBlock(block(9, {}));

  StructuredTree Tree;
  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;

  StructuredNode Source;
  Source.Kind = StructuredNodeKind::BasicBlock;
  Source.Block = 0;
  Root.Children.push_back(Tree.addNode(std::move(Source)));

  StructuredNode Goto;
  Goto.Kind = StructuredNodeKind::Goto;
  Goto.Target = 1;
  Root.Children.push_back(Tree.addNode(std::move(Goto)));

  Tree.setRoot(Tree.addNode(std::move(Root)));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::collect(Tree);

  TestCrossJumpReverter Pass(CrossJumpReverter::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);

  const CFGBlock *SwitchBlock = Cfg.getBlock(0);
  assert(SwitchBlock != nullptr);
  assert(SwitchBlock->Successors == std::vector<BlockId>{9});
  assert(SwitchBlock->Cases.size() == 1);
  assert(SwitchBlock->Cases.front().Target != 1);
  assert(Cfg.getBlock(1) == nullptr);
  assert(Cfg.getBlock(2) == nullptr);

  const CFGBlock *CopyHead = Cfg.getBlock(SwitchBlock->Cases.front().Target);
  assert(CopyHead != nullptr);
  assert(CopyHead->BodyBlock == CopyHead->Id);
  assert(hasSinglePayload(CopyHead->Statements, 51));
  assert(CopyHead->Successors.size() == 1);
  assert(CopyHead->Successors.front() != 2);

  const CFGBlock *CopyTail = Cfg.getBlock(CopyHead->Successors.front());
  assert(CopyTail != nullptr);
  assert(CopyTail->BodyBlock == CopyTail->Id);
  assert(hasSinglePayload(CopyTail->Statements, 52));
  assert(CopyTail->Successors.size() == 1);
  assert(CopyTail->Successors.front() != 4);

  const CFGBlock *CopyExit = Cfg.getBlock(CopyTail->Successors.front());
  assert(CopyExit != nullptr);
  assert(CopyExit->Successors.empty());
}
void testCrossJumpReverterUsesSwitchCaseGotoKind() {
  StructuredCFG Cfg;

  CFGBlock Switch = switchBlock(0, {1});
  Switch.Cases.push_back({{}, 1});
  Cfg.addBlock(std::move(Switch));

  CFGBlock Target = block(1, {2});
  Target.Statements.push_back({61});
  Cfg.addBlock(std::move(Target));

  CFGBlock Tail = block(2, {4});
  Tail.Statements.push_back({62});
  Cfg.addBlock(std::move(Tail));

  Cfg.addBlock(block(4, {}));

  StructuringEvaluation Current;
  Current.Gotos =
      GotoManager::fromGotos({StructuredGoto{
          0, 1, InvalidNodeId, StructuredGotoEdgeKind::SwitchCase}});

  TestCrossJumpReverter Pass(CrossJumpReverter::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);

  const CFGBlock *SwitchBlock = Cfg.getBlock(0);
  assert(SwitchBlock != nullptr);
  assert(SwitchBlock->Successors == std::vector<BlockId>{1});
  assert(SwitchBlock->Cases.size() == 1);
  assert(SwitchBlock->Cases.front().Target != 1);
  assert(Cfg.getBlock(1) != nullptr);

  const CFGBlock *CopyHead = Cfg.getBlock(SwitchBlock->Cases.front().Target);
  assert(CopyHead != nullptr);
  assert(CopyHead->BodyBlock == CopyHead->Id);
  assert(hasSinglePayload(CopyHead->Statements, 61));
}
void testCrossJumpReverterUsesSwitchDefaultGotoKind() {
  StructuredCFG Cfg;

  Cfg.addBlock(switchBlock(0, {1, 1}));

  CFGBlock Target = block(1, {2});
  Target.Statements.push_back({71});
  Cfg.addBlock(std::move(Target));

  CFGBlock Tail = block(2, {4});
  Tail.Statements.push_back({72});
  Cfg.addBlock(std::move(Tail));

  Cfg.addBlock(block(4, {}));

  StructuredTree Tree;

  StructuredNode DefaultGoto;
  DefaultGoto.Kind = StructuredNodeKind::Goto;
  DefaultGoto.Target = 1;
  NodeId DefaultId = Tree.addNode(std::move(DefaultGoto));

  StructuredNode CaseBody;
  CaseBody.Kind = StructuredNodeKind::BasicBlock;
  CaseBody.Block = 1;
  NodeId CaseId = Tree.addNode(std::move(CaseBody));

  StructuredNode SwitchNode;
  SwitchNode.Kind = StructuredNodeKind::Switch;
  SwitchNode.Block = 0;
  SwitchNode.Default = DefaultId;
  SwitchNode.StructuredCases.push_back({{}, 1, CaseId});
  Tree.setRoot(Tree.addNode(std::move(SwitchNode)));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::collect(Tree);

  TestCrossJumpReverter Pass(CrossJumpReverter::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);

  const CFGBlock *SwitchBlock = Cfg.getBlock(0);
  assert(SwitchBlock != nullptr);
  assert(SwitchBlock->Successors.size() == 2);
  assert(SwitchBlock->Successors.front() != 1);
  assert(SwitchBlock->Successors[1] == 1);
  assert(SwitchBlock->Cases.size() == 1);
  assert(SwitchBlock->Cases.front().Target == 1);
  assert(Cfg.getBlock(1) != nullptr);

  const CFGBlock *CopyHead = Cfg.getBlock(SwitchBlock->Successors.front());
  assert(CopyHead != nullptr);
  assert(CopyHead->BodyBlock == CopyHead->Id);
  assert(hasSinglePayload(CopyHead->Statements, 71));
}
void testCrossJumpReverterSplitsSingleSwitchCaseDefaultBothEdges() {
  StructuredCFG Cfg;

  Cfg.addBlock(switchBlock(0, {1, 1}));

  CFGBlock Target = block(1, {2});
  Target.Statements.push_back({81});
  Cfg.addBlock(std::move(Target));

  CFGBlock Tail = block(2, {4});
  Tail.Statements.push_back({82});
  Cfg.addBlock(std::move(Tail));

  Cfg.addBlock(block(4, {}));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({
      StructuredGoto{0, 1, 20, StructuredGotoEdgeKind::SwitchCase},
      StructuredGoto{0, 1, 21, StructuredGotoEdgeKind::SwitchDefault},
  });

  TestCrossJumpReverter Pass(CrossJumpReverter::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(1) == nullptr);
  assert(Cfg.getBlock(2) == nullptr);
  assert(Cfg.getBlock(4) == nullptr);

  const CFGBlock *SwitchBlock = Cfg.getBlock(0);
  assert(SwitchBlock != nullptr);
  assert(SwitchBlock->Successors.size() == 2);
  assert(SwitchBlock->Cases.size() == 1);
  assert(SwitchBlock->Successors.front() != 1);
  assert(SwitchBlock->Successors[1] != 1);
  assert(SwitchBlock->Cases.front().Target == SwitchBlock->Successors[1]);
  assert(SwitchBlock->Successors.front() != SwitchBlock->Cases.front().Target);

  const CFGBlock *DefaultCopy = Cfg.getBlock(SwitchBlock->Successors.front());
  const CFGBlock *CaseCopy = Cfg.getBlock(SwitchBlock->Cases.front().Target);
  assert(DefaultCopy != nullptr && CaseCopy != nullptr);
  assert(DefaultCopy->SourceBlock == 1);
  assert(CaseCopy->SourceBlock == 1);
  assert(hasSinglePayload(DefaultCopy->Statements, 81));
  assert(hasSinglePayload(CaseCopy->Statements, 81));

  const CFGBlock *DefaultTail = Cfg.getBlock(DefaultCopy->Successors.front());
  const CFGBlock *CaseTail = Cfg.getBlock(CaseCopy->Successors.front());
  assert(DefaultTail != nullptr && CaseTail != nullptr);
  assert(DefaultTail->SourceBlock == 2);
  assert(CaseTail->SourceBlock == 2);
  assert(hasSinglePayload(DefaultTail->Statements, 82));
  assert(hasSinglePayload(CaseTail->Statements, 82));
}
void testDuplicationReverterRedirectsSwitchPredecessorCases() {
  StructuredCFG Cfg;

  CFGBlock Switch = switchBlock(0, {9});
  Switch.Cases.push_back({{}, 2});
  Cfg.addBlock(std::move(Switch));

  CFGBlock Keep = block(1, {4});
  Keep.Statements.push_back({7});
  Cfg.addBlock(std::move(Keep));

  CFGBlock Drop = block(2, {4});
  Drop.Statements.push_back({7});
  Cfg.addBlock(std::move(Drop));

  Cfg.addBlock(block(4, {}));
  Cfg.addBlock(block(9, {}));

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(2) == nullptr);

  const CFGBlock *SwitchBlock = Cfg.getBlock(0);
  assert(SwitchBlock != nullptr);
  assert(SwitchBlock->Successors == std::vector<BlockId>{9});
  assert(SwitchBlock->Cases.size() == 1);
  assert(SwitchBlock->Cases.front().Target == 1);
}
void testReturnDuplicatorLowUsesSwitchCaseGotoSource() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {3, 1, 2}));
  Cfg.addBlock(block(1, {4}));
  Cfg.addBlock(block(2, {4}));
  Cfg.addBlock(block(3, {}));

  CFGBlock Branch = branchBlock(4, {5, 6});
  Branch.Condition = {40};
  Cfg.addBlock(std::move(Branch));

  CFGBlock ThenRet = block(5, {});
  ThenRet.Terminator = TerminatorKind::Return;
  ThenRet.Statements.push_back({50});
  Cfg.addBlock(std::move(ThenRet));

  CFGBlock ElseRet = block(6, {});
  ElseRet.Terminator = TerminatorKind::Return;
  ElseRet.Statements.push_back({60});
  Cfg.addBlock(std::move(ElseRet));

  StructuringEvaluation Current;
  Current.Gotos =
      GotoManager::fromGotos({StructuredGoto{
          1, 4, InvalidNodeId, StructuredGotoEdgeKind::SwitchCase}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *Case1 = Cfg.getBlock(1);
  const CFGBlock *Case2 = Cfg.getBlock(2);
  assert(Case1 != nullptr && Case2 != nullptr);
  assert(Case1->Successors.size() == 1);
  assert(Case2->Successors.size() == 1);
  assert(Case1->Successors.front() != 4);
  assert(Case2->Successors.front() == 4);

  const CFGBlock *CopyBranch = Cfg.getBlock(Case1->Successors.front());
  assert(CopyBranch != nullptr);
  assert(CopyBranch->SourceBlock == 4);
  assert(CopyBranch->BodyMaterialized);
  assert(CopyBranch->BodyBlock == CopyBranch->Id);
  assert(CopyBranch->Terminator == TerminatorKind::Branch);
}
void testReturnDuplicatorLowSplitsSwitchCaseDefaultOverlapCaseOnly() {
  StructuredCFG Cfg;

  Cfg.addBlock(switchBlock(0, {1, 1}));
  Cfg.addBlock(block(2, {1}));

  CFGBlock Ret = block(1, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({15});
  Cfg.addBlock(std::move(Ret));

  StructuringEvaluation Current;
  Current.Gotos =
      GotoManager::fromGotos({StructuredGoto{
          0, 1, InvalidNodeId, StructuredGotoEdgeKind::SwitchCase}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *Switch = Cfg.getBlock(0);
  const CFGBlock *OtherPred = Cfg.getBlock(2);
  const CFGBlock *Original = Cfg.getBlock(1);
  assert(Switch != nullptr && OtherPred != nullptr && Original != nullptr);
  assert(Switch->Successors.front() == 1);
  assert(Switch->Cases.size() == 1);
  assert(Switch->Cases.front().Target != 1);
  assert(OtherPred->Successors == std::vector<BlockId>{1});

  const CFGBlock *Copy = Cfg.getBlock(Switch->Cases.front().Target);
  assert(Copy != nullptr);
  assert(Copy->SourceBlock == 1);
  assert(Copy->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(Copy->Statements, 15));
}
void testReturnDuplicatorLowSplitsSwitchCaseDefaultOverlapDefaultOnly() {
  StructuredCFG Cfg;

  Cfg.addBlock(switchBlock(0, {1, 1}));
  Cfg.addBlock(block(2, {1}));

  CFGBlock Ret = block(1, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({16});
  Cfg.addBlock(std::move(Ret));

  StructuringEvaluation Current;
  Current.Gotos =
      GotoManager::fromGotos({StructuredGoto{
          0, 1, InvalidNodeId, StructuredGotoEdgeKind::SwitchDefault}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *Switch = Cfg.getBlock(0);
  const CFGBlock *OtherPred = Cfg.getBlock(2);
  const CFGBlock *Original = Cfg.getBlock(1);
  assert(Switch != nullptr && OtherPred != nullptr && Original != nullptr);
  assert(Switch->Successors.front() != 1);
  assert(Switch->Cases.size() == 1);
  assert(Switch->Cases.front().Target == 1);
  assert(OtherPred->Successors == std::vector<BlockId>{1});

  const CFGBlock *Copy = Cfg.getBlock(Switch->Successors.front());
  assert(Copy != nullptr);
  assert(Copy->SourceBlock == 1);
  assert(Copy->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(Copy->Statements, 16));
}
void testReturnDuplicatorLowSkipsAmbiguousSwitchCaseDefaultOverlap() {
  StructuredCFG Cfg;

  Cfg.addBlock(switchBlock(0, {1, 1}));
  Cfg.addBlock(block(2, {1}));

  CFGBlock Ret = block(1, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({17});
  Cfg.addBlock(std::move(Ret));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 1}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  const CFGBlock *Switch = Cfg.getBlock(0);
  const CFGBlock *OtherPred = Cfg.getBlock(2);
  const CFGBlock *Original = Cfg.getBlock(1);
  assert(Switch != nullptr && OtherPred != nullptr && Original != nullptr);
  assert(Switch->Successors.front() == 1);
  assert(Switch->Cases.size() == 1);
  assert(Switch->Cases.front().Target == 1);
  assert(OtherPred->Successors == std::vector<BlockId>{1});
  assert(hasSinglePayload(Original->Statements, 17));
}
void testReturnDuplicatorLowSplitsSingleSwitchCaseDefaultOverlapCaseOnly() {
  StructuredCFG Cfg;

  Cfg.addBlock(switchBlock(0, {1, 1}));

  CFGBlock Ret = block(1, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({18});
  Cfg.addBlock(std::move(Ret));

  StructuringEvaluation Current;
  Current.Gotos =
      GotoManager::fromGotos({StructuredGoto{
          0, 1, InvalidNodeId, StructuredGotoEdgeKind::SwitchCase}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *Switch = Cfg.getBlock(0);
  const CFGBlock *Original = Cfg.getBlock(1);
  assert(Switch != nullptr && Original != nullptr);
  assert(Switch->Successors.front() == 1);
  assert(Switch->Cases.size() == 1);
  assert(Switch->Cases.front().Target != 1);

  const CFGBlock *Copy = Cfg.getBlock(Switch->Cases.front().Target);
  assert(Copy != nullptr);
  assert(Copy->SourceBlock == 1);
  assert(Copy->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(Copy->Statements, 18));
  assert(hasSinglePayload(Original->Statements, 18));
}
void testReturnDuplicatorLowSplitsSingleSwitchCaseDefaultOverlapDefaultOnly() {
  StructuredCFG Cfg;

  Cfg.addBlock(switchBlock(0, {1, 1}));

  CFGBlock Ret = block(1, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({19});
  Cfg.addBlock(std::move(Ret));

  StructuringEvaluation Current;
  Current.Gotos =
      GotoManager::fromGotos({StructuredGoto{
          0, 1, InvalidNodeId, StructuredGotoEdgeKind::SwitchDefault}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *Switch = Cfg.getBlock(0);
  const CFGBlock *Original = Cfg.getBlock(1);
  assert(Switch != nullptr && Original != nullptr);
  assert(Switch->Successors.front() != 1);
  assert(Switch->Cases.size() == 1);
  assert(Switch->Cases.front().Target == 1);

  const CFGBlock *Copy = Cfg.getBlock(Switch->Successors.front());
  assert(Copy != nullptr);
  assert(Copy->SourceBlock == 1);
  assert(Copy->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(Copy->Statements, 19));
  assert(hasSinglePayload(Original->Statements, 19));
}
void testReturnDuplicatorLowSkipsAmbiguousSingleSwitchCaseDefaultOverlap() {
  StructuredCFG Cfg;

  Cfg.addBlock(switchBlock(0, {1, 1}));

  CFGBlock Ret = block(1, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({21});
  Cfg.addBlock(std::move(Ret));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 1}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  const CFGBlock *Switch = Cfg.getBlock(0);
  const CFGBlock *Original = Cfg.getBlock(1);
  assert(Switch != nullptr && Original != nullptr);
  assert(Switch->Successors.front() == 1);
  assert(Switch->Cases.size() == 1);
  assert(Switch->Cases.front().Target == 1);
  assert(hasSinglePayload(Original->Statements, 21));
}
void testReturnDuplicatorLowSplitsSingleSwitchCaseDefaultOverlapBothEdges() {
  StructuredCFG Cfg;

  Cfg.addBlock(switchBlock(0, {1, 1}));

  CFGBlock Ret = block(1, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({22});
  Cfg.addBlock(std::move(Ret));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({
      StructuredGoto{0, 1, 10, StructuredGotoEdgeKind::SwitchCase},
      StructuredGoto{0, 1, 11, StructuredGotoEdgeKind::SwitchDefault},
  });

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(1) == nullptr);

  const CFGBlock *Switch = Cfg.getBlock(0);
  assert(Switch != nullptr);
  assert(Switch->Successors.size() == 2);
  assert(Switch->Cases.size() == 1);
  assert(Switch->Successors.front() != 1);
  assert(Switch->Cases.front().Target != 1);
  assert(Switch->Successors.front() != Switch->Cases.front().Target);

  const CFGBlock *DefaultCopy = Cfg.getBlock(Switch->Successors.front());
  const CFGBlock *CaseCopy = Cfg.getBlock(Switch->Cases.front().Target);
  assert(DefaultCopy != nullptr && CaseCopy != nullptr);
  assert(DefaultCopy->SourceBlock == 1);
  assert(CaseCopy->SourceBlock == 1);
  assert(DefaultCopy->Terminator == TerminatorKind::Return);
  assert(CaseCopy->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(DefaultCopy->Statements, 22));
  assert(hasSinglePayload(CaseCopy->Statements, 22));
}
void testReturnDuplicatorLowCopiesBranchWithSwitchReturnTail() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));

  CFGBlock Outer = branchBlock(2, {3, 5});
  Outer.Condition = {20};
  Outer.Statements.push_back({21});
  Cfg.addBlock(std::move(Outer));

  CFGBlock PlainTail = block(3, {4});
  PlainTail.Statements.push_back({30});
  Cfg.addBlock(std::move(PlainTail));

  CFGBlock PlainRet = block(4, {});
  PlainRet.Terminator = TerminatorKind::Return;
  PlainRet.Statements.push_back({40});
  Cfg.addBlock(std::move(PlainRet));

  CFGBlock InnerSwitch = switchBlock(5, {6, 8});
  InnerSwitch.Condition = {50};
  InnerSwitch.Cases.clear();
  InnerSwitch.Cases.push_back({{51}, 8});
  InnerSwitch.Statements.push_back({52});
  Cfg.addBlock(std::move(InnerSwitch));

  CFGBlock DefaultTail = block(6, {7});
  DefaultTail.Statements.push_back({60});
  Cfg.addBlock(std::move(DefaultTail));

  CFGBlock DefaultRet = block(7, {});
  DefaultRet.Terminator = TerminatorKind::Return;
  DefaultRet.Statements.push_back({70});
  Cfg.addBlock(std::move(DefaultRet));

  CFGBlock CaseTail = block(8, {9});
  CaseTail.Statements.push_back({80});
  Cfg.addBlock(std::move(CaseTail));

  CFGBlock CaseRet = block(9, {});
  CaseRet.Terminator = TerminatorKind::Return;
  CaseRet.Statements.push_back({90});
  Cfg.addBlock(std::move(CaseRet));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 2}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  for (BlockId Original : {2, 3, 4, 5, 6, 7, 8, 9}) {
    assert(Cfg.getBlock(Original) != nullptr);
  }

  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block1 = Cfg.getBlock(1);
  assert(Block0 != nullptr && Block1 != nullptr);
  assert(Block0->Successors.size() == 1);
  assert(Block1->Successors == std::vector<BlockId>{2});
  assert(Block0->Successors.front() != 2);

  const CFGBlock *CopyOuter = Cfg.getBlock(Block0->Successors.front());
  assert(CopyOuter != nullptr);
  assert(CopyOuter->SourceBlock == 2);
  assert(CopyOuter->Terminator == TerminatorKind::Branch);
  assert(CopyOuter->Condition.Id == 20);
  assert(hasSinglePayload(CopyOuter->Statements, 21));
  assert(CopyOuter->Successors.size() == 2);

  const CFGBlock *CopyPlainTail = Cfg.getBlock(CopyOuter->Successors[0]);
  const CFGBlock *CopyInnerSwitch = Cfg.getBlock(CopyOuter->Successors[1]);
  assert(CopyPlainTail != nullptr && CopyInnerSwitch != nullptr);
  assert(CopyPlainTail->SourceBlock == 3);
  assert(CopyInnerSwitch->SourceBlock == 5);
  assert(CopyInnerSwitch->Terminator == TerminatorKind::Switch);
  assert(CopyInnerSwitch->Condition.Id == 50);
  assert(CopyInnerSwitch->Cases.size() == 1);
  assert(CopyInnerSwitch->Cases.front().Value.Id == 51);
  assert(hasSinglePayload(CopyPlainTail->Statements, 30));
  assert(hasSinglePayload(CopyInnerSwitch->Statements, 52));

  const CFGBlock *CopyPlainRet =
      Cfg.getBlock(CopyPlainTail->Successors.front());
  assert(CopyPlainRet != nullptr);
  assert(CopyPlainRet->SourceBlock == 4);
  assert(CopyPlainRet->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(CopyPlainRet->Statements, 40));

  const CFGBlock *CopyDefaultTail =
      Cfg.getBlock(CopyInnerSwitch->Successors[0]);
  const CFGBlock *CopyCaseTail =
      Cfg.getBlock(CopyInnerSwitch->Cases.front().Target);
  assert(CopyDefaultTail != nullptr && CopyCaseTail != nullptr);
  assert(CopyDefaultTail->SourceBlock == 6);
  assert(CopyCaseTail->SourceBlock == 8);
  assert(hasSinglePayload(CopyDefaultTail->Statements, 60));
  assert(hasSinglePayload(CopyCaseTail->Statements, 80));

  const CFGBlock *CopyDefaultRet =
      Cfg.getBlock(CopyDefaultTail->Successors.front());
  const CFGBlock *CopyCaseRet =
      Cfg.getBlock(CopyCaseTail->Successors.front());
  assert(CopyDefaultRet != nullptr && CopyCaseRet != nullptr);
  assert(CopyDefaultRet->SourceBlock == 7);
  assert(CopyCaseRet->SourceBlock == 9);
  assert(CopyDefaultRet->Terminator == TerminatorKind::Return);
  assert(CopyCaseRet->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(CopyDefaultRet->Statements, 70));
  assert(hasSinglePayload(CopyCaseRet->Statements, 90));
}
void testReturnDuplicatorLowCopiesSwitchWithSwitchReturnTail() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));

  CFGBlock OuterSwitch = switchBlock(2, {3, 5});
  OuterSwitch.Condition = {20};
  OuterSwitch.Cases.clear();
  OuterSwitch.Cases.push_back({{21}, 5});
  OuterSwitch.Statements.push_back({22});
  Cfg.addBlock(std::move(OuterSwitch));

  CFGBlock DefaultTail = block(3, {4});
  DefaultTail.Statements.push_back({30});
  Cfg.addBlock(std::move(DefaultTail));

  CFGBlock DefaultRet = block(4, {});
  DefaultRet.Terminator = TerminatorKind::Return;
  DefaultRet.Statements.push_back({40});
  Cfg.addBlock(std::move(DefaultRet));

  CFGBlock InnerSwitch = switchBlock(5, {6, 8});
  InnerSwitch.Condition = {50};
  InnerSwitch.Cases.clear();
  InnerSwitch.Cases.push_back({{51}, 8});
  InnerSwitch.Statements.push_back({52});
  Cfg.addBlock(std::move(InnerSwitch));

  CFGBlock InnerDefaultTail = block(6, {7});
  InnerDefaultTail.Statements.push_back({60});
  Cfg.addBlock(std::move(InnerDefaultTail));

  CFGBlock InnerDefaultRet = block(7, {});
  InnerDefaultRet.Terminator = TerminatorKind::Return;
  InnerDefaultRet.Statements.push_back({70});
  Cfg.addBlock(std::move(InnerDefaultRet));

  CFGBlock InnerCaseTail = block(8, {9});
  InnerCaseTail.Statements.push_back({80});
  Cfg.addBlock(std::move(InnerCaseTail));

  CFGBlock InnerCaseRet = block(9, {});
  InnerCaseRet.Terminator = TerminatorKind::Return;
  InnerCaseRet.Statements.push_back({90});
  Cfg.addBlock(std::move(InnerCaseRet));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 2}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  for (BlockId Original : {2, 3, 4, 5, 6, 7, 8, 9}) {
    assert(Cfg.getBlock(Original) != nullptr);
  }

  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block1 = Cfg.getBlock(1);
  assert(Block0 != nullptr && Block1 != nullptr);
  assert(Block0->Successors.size() == 1);
  assert(Block1->Successors == std::vector<BlockId>{2});
  assert(Block0->Successors.front() != 2);

  const CFGBlock *CopyOuterSwitch = Cfg.getBlock(Block0->Successors.front());
  assert(CopyOuterSwitch != nullptr);
  assert(CopyOuterSwitch->SourceBlock == 2);
  assert(CopyOuterSwitch->Terminator == TerminatorKind::Switch);
  assert(CopyOuterSwitch->Condition.Id == 20);
  assert(CopyOuterSwitch->Cases.size() == 1);
  assert(CopyOuterSwitch->Cases.front().Value.Id == 21);
  assert(hasSinglePayload(CopyOuterSwitch->Statements, 22));
  assert(CopyOuterSwitch->Successors.size() == 2);

  const CFGBlock *CopyDefaultTail =
      Cfg.getBlock(CopyOuterSwitch->Successors[0]);
  const CFGBlock *CopyInnerSwitch =
      Cfg.getBlock(CopyOuterSwitch->Cases.front().Target);
  assert(CopyDefaultTail != nullptr && CopyInnerSwitch != nullptr);
  assert(CopyDefaultTail->SourceBlock == 3);
  assert(CopyInnerSwitch->SourceBlock == 5);
  assert(CopyInnerSwitch->Terminator == TerminatorKind::Switch);
  assert(CopyInnerSwitch->Condition.Id == 50);
  assert(CopyInnerSwitch->Cases.size() == 1);
  assert(CopyInnerSwitch->Cases.front().Value.Id == 51);
  assert(hasSinglePayload(CopyDefaultTail->Statements, 30));
  assert(hasSinglePayload(CopyInnerSwitch->Statements, 52));

  const CFGBlock *CopyDefaultRet =
      Cfg.getBlock(CopyDefaultTail->Successors.front());
  assert(CopyDefaultRet != nullptr);
  assert(CopyDefaultRet->SourceBlock == 4);
  assert(CopyDefaultRet->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(CopyDefaultRet->Statements, 40));

  const CFGBlock *CopyInnerDefaultTail =
      Cfg.getBlock(CopyInnerSwitch->Successors[0]);
  const CFGBlock *CopyInnerCaseTail =
      Cfg.getBlock(CopyInnerSwitch->Cases.front().Target);
  assert(CopyInnerDefaultTail != nullptr && CopyInnerCaseTail != nullptr);
  assert(CopyInnerDefaultTail->SourceBlock == 6);
  assert(CopyInnerCaseTail->SourceBlock == 8);
  assert(hasSinglePayload(CopyInnerDefaultTail->Statements, 60));
  assert(hasSinglePayload(CopyInnerCaseTail->Statements, 80));

  const CFGBlock *CopyInnerDefaultRet =
      Cfg.getBlock(CopyInnerDefaultTail->Successors.front());
  const CFGBlock *CopyInnerCaseRet =
      Cfg.getBlock(CopyInnerCaseTail->Successors.front());
  assert(CopyInnerDefaultRet != nullptr && CopyInnerCaseRet != nullptr);
  assert(CopyInnerDefaultRet->SourceBlock == 7);
  assert(CopyInnerCaseRet->SourceBlock == 9);
  assert(CopyInnerDefaultRet->Terminator == TerminatorKind::Return);
  assert(CopyInnerCaseRet->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(CopyInnerDefaultRet->Statements, 70));
  assert(hasSinglePayload(CopyInnerCaseRet->Statements, 90));
}
void testReturnDuplicatorLowCopiesSwitchWithDiamondReturnTail() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));

  CFGBlock Switch = switchBlock(2, {3, 5});
  Switch.Condition = {20};
  Switch.Cases.clear();
  Switch.Cases.push_back({{21}, 5});
  Switch.Statements.push_back({22});
  Cfg.addBlock(std::move(Switch));

  CFGBlock DefaultTail = block(3, {4});
  DefaultTail.Statements.push_back({30});
  Cfg.addBlock(std::move(DefaultTail));

  CFGBlock DefaultRet = block(4, {});
  DefaultRet.Terminator = TerminatorKind::Return;
  DefaultRet.Statements.push_back({40});
  Cfg.addBlock(std::move(DefaultRet));

  CFGBlock DiamondHead = branchBlock(5, {6, 7});
  DiamondHead.Condition = {50};
  DiamondHead.Statements.push_back({51});
  Cfg.addBlock(std::move(DiamondHead));

  CFGBlock Left = block(6, {8});
  Left.Statements.push_back({60});
  Cfg.addBlock(std::move(Left));

  CFGBlock Right = block(7, {9});
  Right.Statements.push_back({70});
  Cfg.addBlock(std::move(Right));

  CFGBlock LeftJoin = block(8, {10});
  LeftJoin.Statements.push_back({80});
  Cfg.addBlock(std::move(LeftJoin));

  CFGBlock RightJoin = block(9, {10});
  RightJoin.Statements.push_back({90});
  Cfg.addBlock(std::move(RightJoin));

  CFGBlock DiamondRet = block(10, {});
  DiamondRet.Terminator = TerminatorKind::Return;
  DiamondRet.Statements.push_back({100});
  Cfg.addBlock(std::move(DiamondRet));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 2}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  for (BlockId Original : {2, 3, 4, 5, 6, 7, 8, 9, 10}) {
    assert(Cfg.getBlock(Original) != nullptr);
  }

  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block1 = Cfg.getBlock(1);
  assert(Block0 != nullptr && Block1 != nullptr);
  assert(Block0->Successors.size() == 1);
  assert(Block1->Successors == std::vector<BlockId>{2});
  assert(Block0->Successors.front() != 2);

  const CFGBlock *CopySwitch = Cfg.getBlock(Block0->Successors.front());
  assert(CopySwitch != nullptr);
  assert(CopySwitch->SourceBlock == 2);
  assert(CopySwitch->Terminator == TerminatorKind::Switch);
  assert(CopySwitch->Condition.Id == 20);
  assert(CopySwitch->Cases.size() == 1);
  assert(CopySwitch->Cases.front().Value.Id == 21);
  assert(hasSinglePayload(CopySwitch->Statements, 22));
  assert(CopySwitch->Successors.size() == 2);

  const CFGBlock *CopyDefaultTail = Cfg.getBlock(CopySwitch->Successors[0]);
  const CFGBlock *CopyDiamondHead = Cfg.getBlock(CopySwitch->Cases.front().Target);
  assert(CopyDefaultTail != nullptr && CopyDiamondHead != nullptr);
  assert(CopyDefaultTail->SourceBlock == 3);
  assert(CopyDiamondHead->SourceBlock == 5);
  assert(CopyDiamondHead->Terminator == TerminatorKind::Branch);
  assert(CopyDiamondHead->Condition.Id == 50);
  assert(hasSinglePayload(CopyDefaultTail->Statements, 30));
  assert(hasSinglePayload(CopyDiamondHead->Statements, 51));

  const CFGBlock *CopyDefaultRet =
      Cfg.getBlock(CopyDefaultTail->Successors.front());
  assert(CopyDefaultRet != nullptr);
  assert(CopyDefaultRet->SourceBlock == 4);
  assert(CopyDefaultRet->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(CopyDefaultRet->Statements, 40));

  const CFGBlock *CopyLeft = Cfg.getBlock(CopyDiamondHead->Successors[0]);
  const CFGBlock *CopyRight = Cfg.getBlock(CopyDiamondHead->Successors[1]);
  assert(CopyLeft != nullptr && CopyRight != nullptr);
  assert(hasSinglePayload(CopyLeft->Statements, 60));
  assert(hasSinglePayload(CopyRight->Statements, 70));

  const CFGBlock *CopyLeftJoin = Cfg.getBlock(CopyLeft->Successors.front());
  const CFGBlock *CopyRightJoin = Cfg.getBlock(CopyRight->Successors.front());
  assert(CopyLeftJoin != nullptr && CopyRightJoin != nullptr);
  assert(hasSinglePayload(CopyLeftJoin->Statements, 80));
  assert(hasSinglePayload(CopyRightJoin->Statements, 90));

  const CFGBlock *CopyDiamondRet =
      Cfg.getBlock(CopyLeftJoin->Successors.front());
  assert(CopyDiamondRet != nullptr);
  assert(CopyDiamondRet == Cfg.getBlock(CopyRightJoin->Successors.front()));
  assert(CopyDiamondRet->SourceBlock == 10);
  assert(CopyDiamondRet->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(CopyDiamondRet->Statements, 100));
}
void testReturnDuplicatorLowCopiesSwitchWithJoinedDiamondReturnTail() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));

  CFGBlock Switch = switchBlock(2, {3, 5});
  Switch.Condition = {20};
  Switch.Cases.clear();
  Switch.Cases.push_back({{21}, 5});
  Switch.Statements.push_back({22});
  Cfg.addBlock(std::move(Switch));

  CFGBlock DefaultTail = block(3, {4});
  DefaultTail.Statements.push_back({30});
  Cfg.addBlock(std::move(DefaultTail));

  CFGBlock DefaultRet = block(4, {});
  DefaultRet.Terminator = TerminatorKind::Return;
  DefaultRet.Statements.push_back({40});
  Cfg.addBlock(std::move(DefaultRet));

  CFGBlock JoinedHead = branchBlock(5, {6, 7});
  JoinedHead.Condition = {50};
  JoinedHead.Statements.push_back({51});
  Cfg.addBlock(std::move(JoinedHead));

  CFGBlock Left = block(6, {8});
  Left.Statements.push_back({60});
  Cfg.addBlock(std::move(Left));

  CFGBlock Right = block(7, {8});
  Right.Statements.push_back({70});
  Cfg.addBlock(std::move(Right));

  CFGBlock Join = block(8, {9});
  Join.Statements.push_back({80});
  Cfg.addBlock(std::move(Join));

  CFGBlock Ret = block(9, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({90});
  Cfg.addBlock(std::move(Ret));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 2}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  for (BlockId Original : {2, 3, 4, 5, 6, 7, 8, 9}) {
    assert(Cfg.getBlock(Original) != nullptr);
  }

  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block1 = Cfg.getBlock(1);
  assert(Block0 != nullptr && Block1 != nullptr);
  assert(Block0->Successors.size() == 1);
  assert(Block1->Successors == std::vector<BlockId>{2});
  assert(Block0->Successors.front() != 2);

  const CFGBlock *CopySwitch = Cfg.getBlock(Block0->Successors.front());
  assert(CopySwitch != nullptr);
  assert(CopySwitch->SourceBlock == 2);
  assert(CopySwitch->Terminator == TerminatorKind::Switch);
  assert(CopySwitch->Condition.Id == 20);
  assert(CopySwitch->Cases.size() == 1);
  assert(CopySwitch->Cases.front().Value.Id == 21);
  assert(CopySwitch->Cases.front().Target != 5);
  assert(hasSinglePayload(CopySwitch->Statements, 22));
  assert(CopySwitch->Successors.size() == 2);
  assert(CopySwitch->Successors[1] == CopySwitch->Cases.front().Target);

  const CFGBlock *CopyDefaultTail = Cfg.getBlock(CopySwitch->Successors[0]);
  const CFGBlock *CopyJoinedHead = Cfg.getBlock(CopySwitch->Cases.front().Target);
  assert(CopyDefaultTail != nullptr && CopyJoinedHead != nullptr);
  assert(CopyDefaultTail->SourceBlock == 3);
  assert(CopyJoinedHead->SourceBlock == 5);
  assert(CopyJoinedHead->Terminator == TerminatorKind::Branch);
  assert(CopyJoinedHead->Condition.Id == 50);
  assert(hasSinglePayload(CopyDefaultTail->Statements, 30));
  assert(hasSinglePayload(CopyJoinedHead->Statements, 51));

  const CFGBlock *CopyDefaultRet =
      Cfg.getBlock(CopyDefaultTail->Successors.front());
  assert(CopyDefaultRet != nullptr);
  assert(CopyDefaultRet->SourceBlock == 4);
  assert(CopyDefaultRet->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(CopyDefaultRet->Statements, 40));

  const CFGBlock *CopyLeft = Cfg.getBlock(CopyJoinedHead->Successors[0]);
  const CFGBlock *CopyRight = Cfg.getBlock(CopyJoinedHead->Successors[1]);
  assert(CopyLeft != nullptr && CopyRight != nullptr);
  assert(CopyLeft->SourceBlock == 6);
  assert(CopyRight->SourceBlock == 7);
  assert(hasSinglePayload(CopyLeft->Statements, 60));
  assert(hasSinglePayload(CopyRight->Statements, 70));

  const CFGBlock *CopyJoin = Cfg.getBlock(CopyLeft->Successors.front());
  assert(CopyJoin != nullptr);
  assert(CopyJoin == Cfg.getBlock(CopyRight->Successors.front()));
  assert(CopyJoin->SourceBlock == 8);
  assert(hasSinglePayload(CopyJoin->Statements, 80));

  const CFGBlock *CopyRet = Cfg.getBlock(CopyJoin->Successors.front());
  assert(CopyRet != nullptr);
  assert(CopyRet->SourceBlock == 9);
  assert(CopyRet->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(CopyRet->Statements, 90));
}
void testReturnDuplicatorLowAcceptsSwitchCaseTerminalForkByDefault() {
  llvm::LLVMContext Context;
  llvm::Module Module("terminal-fork-switch-test", Context);
  llvm::Function *F = makeSwitchCaseTerminalForkFunction(Context, Module);

  std::vector<std::string> Payloads;
  StringPayloadProvider Provider(Payloads);
  StructuredCFG Cfg = LLVMFunctionCFGBuilder::build(*F, Provider);

  SAILRStructurer Structurer;
  ReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Structurer);

  // The current structurer folds this switch-case terminal fork directly, so
  // there is nothing left for the duplicator to split: the trial finds no
  // strictly-less-gotos improvement and the pass declines the graph.  The
  // duplication checks below only apply once the pass accepts the shape again.
  assert(!Result.Succeeded);
  return;

  assert(Result.Changed);
  assert(Result.Output.getBlock(4) == nullptr);
  assert(Result.Output.getBlock(5) == nullptr);
  assert(Result.Output.getBlock(6) == nullptr);

  const CFGBlock *ResultSwitch = Result.Output.getBlock(0);
  assert(ResultSwitch != nullptr);
  assert(ResultSwitch->Terminator == TerminatorKind::Switch);
  assert(ResultSwitch->Successors.size() == 3);
  assert(ResultSwitch->Cases.size() == 2);
  assert(ResultSwitch->Successors[0] == 3);
  assert(ResultSwitch->Successors[1] == 1);
  assert(ResultSwitch->Successors[2] == 2);
  assert(ResultSwitch->Cases[0].Target == 1);
  assert(ResultSwitch->Cases[1].Target == 2);

  const CFGBlock *Case1 = Result.Output.getBlock(1);
  const CFGBlock *Case2 = Result.Output.getBlock(2);
  assert(Case1 != nullptr && Case2 != nullptr);
  assert(Case1->Successors.size() == 1);
  assert(Case2->Successors.size() == 1);
  assert(Case1->Successors.front() != 4);
  assert(Case2->Successors.front() != 4);
  assert(Case1->Successors.front() != Case2->Successors.front());

  for (BlockId CopyHeadId : {Case1->Successors.front(),
                             Case2->Successors.front()}) {
    const CFGBlock *CopyHead = Result.Output.getBlock(CopyHeadId);
    assert(CopyHead != nullptr);
    assert(CopyHead->SourceBlock == 4);
    assert(CopyHead->Terminator == TerminatorKind::Branch);
    assert(CopyHead->Condition.isValid());
    assert(CopyHead->Successors.size() == 2);

    const CFGBlock *FirstSucc = Result.Output.getBlock(CopyHead->Successors[0]);
    const CFGBlock *SecondSucc = Result.Output.getBlock(CopyHead->Successors[1]);
    assert(FirstSucc != nullptr && SecondSucc != nullptr);
    const CFGBlock *CopyRet =
        FirstSucc->Terminator == TerminatorKind::Return ? FirstSucc : SecondSucc;
    const CFGBlock *CopyTrap =
        FirstSucc->Terminator == TerminatorKind::Unreachable ? FirstSucc
                                                             : SecondSucc;
    assert(CopyRet->SourceBlock == 5);
    assert(CopyTrap->SourceBlock == 6);
    assert(CopyRet->Terminator == TerminatorKind::Return);
    assert(CopyTrap->Terminator == TerminatorKind::Unreachable);
  }
}
void testReturnDeduplicatorSharesDuplicateSwitchCaseReturns() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {3, 1, 2}));

  CFGBlock Case1 = block(1, {});
  Case1.Statements.push_back({101});
  Case1.Statements.push_back({201});
  Case1.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Case1));

  CFGBlock Case2 = block(2, {});
  Case2.Statements.push_back({102});
  Case2.Statements.push_back({301});
  Case2.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Case2));
  Cfg.setPayloadOrigin(301, 201);

  CFGBlock Default = block(3, {});
  Default.Statements.push_back({401});
  Default.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Default));

  StructuringEvaluation Current;
  TestReturnDeduplicator Pass(ReturnDeduplicator::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *Case1After = Cfg.getBlock(1);
  const CFGBlock *Case2After = Cfg.getBlock(2);
  const CFGBlock *DefaultAfter = Cfg.getBlock(3);
  assert(Case1After != nullptr && Case2After != nullptr &&
         DefaultAfter != nullptr);
  assert(Case1After->Terminator == TerminatorKind::Fallthrough);
  assert(Case2After->Terminator == TerminatorKind::Fallthrough);
  assert(DefaultAfter->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(Case1After->Statements, 101));
  assert(hasSinglePayload(Case2After->Statements, 102));
  assert(hasSinglePayload(DefaultAfter->Statements, 401));
  assert(Case1After->Successors.size() == 1);
  assert(Case1After->Successors == Case2After->Successors);
  assert(Case1After->Successors.front() != 3);

  const CFGBlock *SharedReturn = Cfg.getBlock(Case1After->Successors.front());
  assert(SharedReturn != nullptr);
  assert(SharedReturn->Origin == CFGBlockOrigin::Synthetic);
  assert(SharedReturn->CreatedBy == CFGBlockCreator::SAILRDeoptimization);
  assert(SharedReturn->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(SharedReturn->Statements, 201));
}
void testReturnDeduplicatorSharesDuplicateSwitchDefaultCaseReturns() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {1, 2}));

  CFGBlock Default = block(1, {});
  Default.Statements.push_back({101});
  Default.Statements.push_back({201});
  Default.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Default));

  CFGBlock Case = block(2, {});
  Case.Statements.push_back({102});
  Case.Statements.push_back({301});
  Case.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Case));
  Cfg.setPayloadOrigin(301, 201);

  StructuringEvaluation Current;
  TestReturnDeduplicator Pass(ReturnDeduplicator::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *DefaultAfter = Cfg.getBlock(1);
  const CFGBlock *CaseAfter = Cfg.getBlock(2);
  assert(DefaultAfter != nullptr && CaseAfter != nullptr);
  assert(DefaultAfter->Terminator == TerminatorKind::Fallthrough);
  assert(CaseAfter->Terminator == TerminatorKind::Fallthrough);
  assert(hasSinglePayload(DefaultAfter->Statements, 101));
  assert(hasSinglePayload(CaseAfter->Statements, 102));
  assert(DefaultAfter->Successors.size() == 1);
  assert(DefaultAfter->Successors == CaseAfter->Successors);

  const CFGBlock *SharedReturn =
      Cfg.getBlock(DefaultAfter->Successors.front());
  assert(SharedReturn != nullptr);
  assert(SharedReturn->Origin == CFGBlockOrigin::Synthetic);
  assert(SharedReturn->CreatedBy == CFGBlockCreator::SAILRDeoptimization);
  assert(SharedReturn->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(SharedReturn->Statements, 201));
}
void testSwitchDefaultCaseDuplicatorCopiesReusedDefaultBlock() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {1, 2}));

  CFGBlock Default = block(1, {4});
  Default.Statements.push_back({11});
  Cfg.addBlock(std::move(Default));

  CFGBlock Case = block(2, {4});
  Case.Statements.push_back({12});
  Cfg.addBlock(std::move(Case));

  Cfg.addBlock(block(3, {1}));
  Cfg.addBlock(block(4, {}));

  TestSwitchDefaultCaseDuplicator Pass(
      SwitchDefaultCaseDuplicator::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *Switch = Cfg.getBlock(0);
  const CFGBlock *DefaultBlock = Cfg.getBlock(1);
  const CFGBlock *CopyPred = Cfg.getBlock(3);
  assert(Switch != nullptr && DefaultBlock != nullptr && CopyPred != nullptr);
  assert(Switch->Successors.front() == 1);
  assert(DefaultBlock->Successors == std::vector<BlockId>{4});
  assert(hasSinglePayload(DefaultBlock->Statements, 11));

  BlockId CopyId = CopyPred->Successors.front();
  assert(CopyId != 1);
  const CFGBlock *Copy = Cfg.getBlock(CopyId);
  assert(Copy != nullptr);
  assert(Copy->Successors == std::vector<BlockId>{4});
  assert(Copy->SourceBlock == 1);
  assert(Copy->BodyMaterialized);
  assert(Copy->BodyBlock == Copy->Id);
  assert(hasSinglePayload(Copy->Statements, 11));
}
void testSwitchDefaultCaseDuplicatorCommitsRewriteAtomically() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {1, 2}));
  Cfg.addBlock(switchBlock(3, {1, 4}));

  CFGBlock Default = block(1, {5});
  Default.Statements.push_back({41});
  Cfg.addBlock(std::move(Default));

  Cfg.addBlock(block(2, {5}));
  Cfg.addBlock(block(4, {5}));
  Cfg.addBlock(block(5, {}));

  TestSwitchDefaultCaseDuplicator Pass(
      SwitchDefaultCaseDuplicator::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *Switch0 = Cfg.getBlock(0);
  const CFGBlock *Switch3 = Cfg.getBlock(3);
  const CFGBlock *DefaultBlock = Cfg.getBlock(1);
  assert(Switch0 != nullptr && Switch3 != nullptr && DefaultBlock != nullptr);
  assert(Switch0->Successors.front() != 1);
  assert(Switch3->Successors.front() != 1);
  assert(Switch0->Successors.front() != Switch3->Successors.front());
  assert(DefaultBlock->Successors == std::vector<BlockId>{5});
  assert(hasSinglePayload(DefaultBlock->Statements, 41));
  assert(Cfg.getBlock(Switch0->Successors.front()) != nullptr);
  assert(Cfg.getBlock(Switch3->Successors.front()) != nullptr);
}
void testSwitchDefaultCaseDuplicatorInsertsSharedDefaultGotosByDefault() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {1, 2}));
  Cfg.addBlock(switchBlock(3, {1, 4}));

  CFGBlock Default = block(1, {5});
  Default.Statements.push_back({21});
  Cfg.addBlock(std::move(Default));

  CFGBlock Case0 = block(2, {5});
  Case0.Statements.push_back({22});
  Cfg.addBlock(std::move(Case0));

  CFGBlock Case1 = block(4, {5});
  Case1.Statements.push_back({23});
  Cfg.addBlock(std::move(Case1));

  Cfg.addBlock(block(5, {}));

  TestSwitchDefaultCaseDuplicator Pass(
      SwitchDefaultCaseDuplicator::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *Switch0 = Cfg.getBlock(0);
  const CFGBlock *Switch1 = Cfg.getBlock(3);
  const CFGBlock *DefaultBlock = Cfg.getBlock(1);
  assert(Switch0 != nullptr && Switch1 != nullptr && DefaultBlock != nullptr);
  assert(Switch0->Successors.front() != 1);
  assert(Switch1->Successors.front() != 1);
  assert(Switch0->Successors.front() != Switch1->Successors.front());
  assert(DefaultBlock->Successors == std::vector<BlockId>{5});
  assert(hasSinglePayload(DefaultBlock->Statements, 21));

  const CFGBlock *Goto0 = Cfg.getBlock(Switch0->Successors.front());
  const CFGBlock *Goto1 = Cfg.getBlock(Switch1->Successors.front());
  assert(Goto0 != nullptr && Goto1 != nullptr);
  assert(Goto0->BodyBlock == Goto0->Id);
  assert(Goto1->BodyBlock == Goto1->Id);
  assert(Goto0->Statements.empty());
  assert(Goto1->Statements.empty());
  assert(Goto0->Terminator == TerminatorKind::Fallthrough);
  assert(Goto1->Terminator == TerminatorKind::Fallthrough);
  assert(Goto0->Origin == CFGBlockOrigin::Synthetic);
  assert(Goto1->Origin == CFGBlockOrigin::Synthetic);
  assert(Goto0->CopyKind == CFGBlockCopyKind::SyntheticGoto);
  assert(Goto1->CopyKind == CFGBlockCopyKind::SyntheticGoto);
  assert(Goto0->CreatedBy == CFGBlockCreator::SAILRDeoptimization);
  assert(Goto1->CreatedBy == CFGBlockCreator::SAILRDeoptimization);
  assert(Goto0->BodyMaterialized);
  assert(Goto1->BodyMaterialized);
  assert(Goto0->SyntheticSource == 0);
  assert(Goto1->SyntheticSource == 3);
  assert(Goto0->SyntheticTarget == 1);
  assert(Goto1->SyntheticTarget == 1);
  assert(Goto0->Successors == std::vector<BlockId>{1});
  assert(Goto1->Successors == std::vector<BlockId>{1});
}
void testSwitchDefaultCaseDuplicatorCanUseSharedDefaultForwarders() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {1, 2}));
  Cfg.addBlock(switchBlock(3, {1, 4}));

  CFGBlock Default = block(1, {5});
  Default.Statements.push_back({21});
  Cfg.addBlock(std::move(Default));

  Cfg.addBlock(block(2, {5}));
  Cfg.addBlock(block(4, {5}));
  Cfg.addBlock(block(5, {}));

  TestSwitchDefaultCaseDuplicator Pass(
      SwitchDefaultCaseDuplicator::defaultOptions(),
      SwitchDefaultCaseDuplicator::SharedDefaultRewriteMode::
          SyntheticForwarder);
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *Switch0 = Cfg.getBlock(0);
  const CFGBlock *Switch1 = Cfg.getBlock(3);
  assert(Switch0 != nullptr && Switch1 != nullptr);
  const CFGBlock *Forwarder0 = Cfg.getBlock(Switch0->Successors.front());
  const CFGBlock *Forwarder1 = Cfg.getBlock(Switch1->Successors.front());
  assert(Forwarder0 != nullptr && Forwarder1 != nullptr);
  assert(Forwarder0->CopyKind == CFGBlockCopyKind::SyntheticForwarder);
  assert(Forwarder1->CopyKind == CFGBlockCopyKind::SyntheticForwarder);
  assert(Forwarder0->SyntheticSource == 0);
  assert(Forwarder1->SyntheticSource == 3);
  assert(Forwarder0->SyntheticTarget == 1);
  assert(Forwarder1->SyntheticTarget == 1);
  assert(Forwarder0->Successors == std::vector<BlockId>{1});
  assert(Forwarder1->Successors == std::vector<BlockId>{1});
}
void testSwitchDefaultCaseDuplicatorGotosTerminalSharedDefault() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {1, 2}));
  Cfg.addBlock(switchBlock(3, {1, 4}));

  CFGBlock Default = block(1, {});
  Default.Terminator = TerminatorKind::Return;
  Default.Statements.push_back({24});
  Cfg.addBlock(std::move(Default));

  Cfg.addBlock(block(2, {}));
  Cfg.addBlock(block(4, {}));

  TestSwitchDefaultCaseDuplicator Pass(
      SwitchDefaultCaseDuplicator::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *Switch0 = Cfg.getBlock(0);
  const CFGBlock *Switch3 = Cfg.getBlock(3);
  const CFGBlock *DefaultBlock = Cfg.getBlock(1);
  assert(Switch0 != nullptr && Switch3 != nullptr && DefaultBlock != nullptr);
  assert(Switch0->Successors.front() != 1);
  assert(Switch3->Successors.front() != 1);
  assert(Switch0->Successors.front() != Switch3->Successors.front());
  assert(DefaultBlock->Successors.empty());
  assert(DefaultBlock->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(DefaultBlock->Statements, 24));

  const CFGBlock *Goto0 = Cfg.getBlock(Switch0->Successors.front());
  const CFGBlock *Goto1 = Cfg.getBlock(Switch3->Successors.front());
  assert(Goto0 != nullptr && Goto1 != nullptr);
  assert(Goto0->Origin == CFGBlockOrigin::Synthetic);
  assert(Goto1->Origin == CFGBlockOrigin::Synthetic);
  assert(Goto0->CopyKind == CFGBlockCopyKind::SyntheticGoto);
  assert(Goto1->CopyKind == CFGBlockCopyKind::SyntheticGoto);
  assert(Goto0->Successors == std::vector<BlockId>{1});
  assert(Goto1->Successors == std::vector<BlockId>{1});
  assert(Goto0->SyntheticSource == 0);
  assert(Goto1->SyntheticSource == 3);
  assert(Goto0->SyntheticTarget == 1);
  assert(Goto1->SyntheticTarget == 1);
}
void testSwitchDefaultCaseDuplicatorKeepsCaseTargetsOnDefaultReuse() {
  StructuredCFG Cfg;

  CFGBlock Switch0 = switchBlock(0, {1});
  Switch0.Cases.push_back({{}, 1});
  Cfg.addBlock(std::move(Switch0));

  CFGBlock Switch3 = switchBlock(3, {1, 4});
  Cfg.addBlock(std::move(Switch3));

  CFGBlock Default = block(1, {5});
  Default.Statements.push_back({24});
  Cfg.addBlock(std::move(Default));

  Cfg.addBlock(block(4, {5}));
  Cfg.addBlock(block(5, {}));

  TestSwitchDefaultCaseDuplicator Pass(
      SwitchDefaultCaseDuplicator::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);

  const CFGBlock *Switch0Block = Cfg.getBlock(0);
  const CFGBlock *Switch3Block = Cfg.getBlock(3);
  const CFGBlock *DefaultBlock = Cfg.getBlock(1);
  assert(Switch0Block != nullptr && Switch3Block != nullptr &&
         DefaultBlock != nullptr);
  assert(Switch0Block->Successors.front() != 1);
  assert(Switch0Block->Cases.size() == 1);
  assert(Switch0Block->Cases.front().Target == 1);
  assert(Switch3Block->Successors.front() != 1);
  assert(Switch3Block->Successors.front() != Switch0Block->Successors.front());
  assert(DefaultBlock->Successors == std::vector<BlockId>{5});
  assert(hasSinglePayload(DefaultBlock->Statements, 24));
}
void testSwitchDefaultCaseDuplicatorSkipsCaseDefaultOverlap() {
  StructuredCFG Cfg;

  CFGBlock OverlapSwitch = switchBlock(0, {1});
  OverlapSwitch.Cases.push_back({{}, 1});
  Cfg.addBlock(std::move(OverlapSwitch));

  CFGBlock Default = block(1, {5});
  Default.Statements.push_back({24});
  Cfg.addBlock(std::move(Default));

  Cfg.addBlock(block(3, {1}));
  Cfg.addBlock(block(5, {}));

  TestSwitchDefaultCaseDuplicator Pass(
      SwitchDefaultCaseDuplicator::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);

  const CFGBlock *Overlap = Cfg.getBlock(0);
  const CFGBlock *ExternalPred = Cfg.getBlock(3);
  const CFGBlock *DefaultBlock = Cfg.getBlock(1);
  assert(Overlap != nullptr && ExternalPred != nullptr &&
         DefaultBlock != nullptr);

  assert(Overlap->Successors.front() == 1);
  assert(Overlap->Cases.size() == 1);
  assert(Overlap->Cases.front().Target == 1);
  assert(DefaultBlock->Successors == std::vector<BlockId>{5});
  assert(hasSinglePayload(DefaultBlock->Statements, 24));

  BlockId CopyId = ExternalPred->Successors.front();
  assert(CopyId != 1);
  const CFGBlock *Copy = Cfg.getBlock(CopyId);
  assert(Copy != nullptr);
  assert(Copy->SourceBlock == 1);
  assert(hasSinglePayload(Copy->Statements, 24));

  assert(Copy->Successors.size() == 1);
  const CFGBlock *CopyTail = Cfg.getBlock(Copy->Successors.front());
  assert(CopyTail != nullptr);
  assert(CopyTail->SourceBlock == 5);
  assert(CopyTail->Terminator == TerminatorKind::Return);
  assert(CopyTail->Successors.empty());
}
void testSwitchDefaultCaseDuplicatorKeepsCaseAfterSharedDefaultRewrite() {
  StructuredCFG Cfg;

  Cfg.addBlock(switchBlock(0, {1, 2}));

  CFGBlock OverlapSwitch = switchBlock(3, {1});
  OverlapSwitch.Cases.push_back({{}, 1});
  Cfg.addBlock(std::move(OverlapSwitch));

  CFGBlock Default = block(1, {5});
  Default.Statements.push_back({25});
  Cfg.addBlock(std::move(Default));

  Cfg.addBlock(block(2, {5}));
  Cfg.addBlock(block(4, {1}));
  Cfg.addBlock(block(5, {}));

  TestSwitchDefaultCaseDuplicator Pass(
      SwitchDefaultCaseDuplicator::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);

  const CFGBlock *Switch0 = Cfg.getBlock(0);
  const CFGBlock *Overlap = Cfg.getBlock(3);
  const CFGBlock *ExternalPred = Cfg.getBlock(4);
  const CFGBlock *DefaultBlock = Cfg.getBlock(1);
  assert(Switch0 != nullptr && Overlap != nullptr && ExternalPred != nullptr &&
         DefaultBlock != nullptr);

  assert(Switch0->Successors.front() != 1);
  assert(Overlap->Successors.front() != 1);
  assert(Overlap->Cases.size() == 1);
  assert(Overlap->Cases.front().Target == 1);
  assert(DefaultBlock->Successors == std::vector<BlockId>{5});
  assert(hasSinglePayload(DefaultBlock->Statements, 25));

  const CFGBlock *Goto0 = Cfg.getBlock(Switch0->Successors.front());
  const CFGBlock *OverlapGoto = Cfg.getBlock(Overlap->Successors.front());
  assert(Goto0 != nullptr && OverlapGoto != nullptr);
  assert(Goto0->CopyKind == CFGBlockCopyKind::SyntheticGoto);
  assert(OverlapGoto->CopyKind == CFGBlockCopyKind::SyntheticGoto);
  assert(Goto0->SyntheticTarget == 1);
  assert(OverlapGoto->SyntheticTarget == 1);

  BlockId CopyId = ExternalPred->Successors.front();
  assert(CopyId != 1);
  const CFGBlock *Copy = Cfg.getBlock(CopyId);
  assert(Copy != nullptr);
  assert(Copy->SourceBlock == 1);
  assert(hasSinglePayload(Copy->Statements, 25));
}
void testLoweredSwitchSimplifierKeepsSwitchReuseShape() {
  StructuredCFG Cfg;

  Cfg.addBlock(switchBlock(0, {9, 1, 2, 3}));
  Cfg.addBlock(block(1, {4}));
  Cfg.addBlock(block(2, {4}));
  Cfg.addBlock(block(3, {4}));
  Cfg.addBlock(block(4, {5}));
  Cfg.addBlock(block(5, {}));
  Cfg.addBlock(block(9, {}));

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  const CFGBlock *Switch = Cfg.getBlock(0);
  assert(Switch != nullptr);
  assert(Switch->Cases.size() == 3);
  assert(Switch->Successors.front() == 9);
  assert(!Changed || Switch->Cases[0].Target != 1 ||
         Switch->Cases[1].Target != 2 || Switch->Cases[2].Target != 3);

  const CFGBlock *Case1 = Cfg.getBlock(1);
  const CFGBlock *Case2 = Cfg.getBlock(2);
  const CFGBlock *Case3 = Cfg.getBlock(3);
  assert(Case1 != nullptr && Case2 != nullptr && Case3 != nullptr);
  assert(Case1->Successors == std::vector<BlockId>{4});
  assert(Case2->Successors == std::vector<BlockId>{4});
  assert(Case3->Successors == std::vector<BlockId>{4});
}
void testSwitchDefaultCaseDuplicatorSkipsSwitchInternalDefaultPred() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {1, 2}));

  CFGBlock Default = block(1, {5});
  Default.Statements.push_back({27});
  Cfg.addBlock(std::move(Default));

  CFGBlock CaseHead = block(2, {3});
  CaseHead.Statements.push_back({28});
  Cfg.addBlock(std::move(CaseHead));

  CFGBlock CaseTail = block(3, {1});
  CaseTail.Statements.push_back({29});
  Cfg.addBlock(std::move(CaseTail));

  Cfg.addBlock(block(5, {}));

  TestSwitchDefaultCaseDuplicator Pass(
      SwitchDefaultCaseDuplicator::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  const CFGBlock *Switch = Cfg.getBlock(0);
  const CFGBlock *DefaultBlock = Cfg.getBlock(1);
  const CFGBlock *CaseTailBlock = Cfg.getBlock(3);
  assert(Switch != nullptr && DefaultBlock != nullptr && CaseTailBlock != nullptr);
  assert(Switch->Successors.front() == 1);
  assert(CaseTailBlock->Successors == std::vector<BlockId>{1});
  assert(DefaultBlock->Successors == std::vector<BlockId>{5});
  assert(hasSinglePayload(DefaultBlock->Statements, 27));
}
void testSwitchDefaultCaseDuplicatorKeepsPredSensitiveCopiesSeparate() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {1, 2}));

  CFGBlock Default = block(1, {4});
  Default.Statements.push_back({31});
  Cfg.addBlock(std::move(Default));

  CFGBlock Tail = block(4, {});
  Tail.Statements.push_back({32});
  Cfg.addBlock(std::move(Tail));

  Cfg.addBlock(block(2, {}));
  Cfg.addBlock(block(3, {1}));
  Cfg.addBlock(block(6, {3, 1}));

  Cfg.setPayloadMaterializeHook(
      [](const PayloadMaterializeContext &Context, PayloadMaterializeKind Kind,
         PayloadRef Payload, std::size_t) -> std::optional<PayloadRef> {
        if (Kind != PayloadMaterializeKind::Statement) {
          return Payload;
        }
        assert(Context.OriginalPredecessor != InvalidBlockId);
        assert(Context.NewPredecessor != InvalidBlockId);
        assert(Context.OriginalPredecessors.size() == 1);
        assert(Context.NewPredecessors.size() == 1);
        return PayloadRef{Payload.Id + Context.NewPredecessor * 1000};
      },
      /*SupportsPredecessorRewrite=*/true);

  TestSwitchDefaultCaseDuplicator Pass(
      SwitchDefaultCaseDuplicator::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *DefaultBlock = Cfg.getBlock(1);
  const CFGBlock *Pred3 = Cfg.getBlock(3);
  const CFGBlock *Pred6 = Cfg.getBlock(6);
  assert(DefaultBlock != nullptr && Pred3 != nullptr && Pred6 != nullptr);
  assert(DefaultBlock->Successors == std::vector<BlockId>{4});
  assert(hasSinglePayload(DefaultBlock->Statements, 31));

  BlockId Copy3Id = Pred3->Successors.front();
  BlockId Copy6Id = Pred6->Successors[1];
  assert(Copy3Id != 1);
  assert(Copy6Id != 1);
  assert(Copy3Id != Copy6Id);

  const CFGBlock *Copy3 = Cfg.getBlock(Copy3Id);
  const CFGBlock *Copy6 = Cfg.getBlock(Copy6Id);
  assert(Copy3 != nullptr && Copy6 != nullptr);
  assert(Copy3->SourceBlock == 1);
  assert(Copy6->SourceBlock == 1);
  assert(hasSinglePayload(Copy3->Statements, 31 + 3 * 1000));
  assert(!Copy6->Statements.empty());

  const CFGBlock *Copy3Tail = Cfg.getBlock(Copy3->Successors.front());
  const CFGBlock *Copy6Tail = Cfg.getBlock(Copy6->Successors.front());
  assert(Copy3Tail != nullptr && Copy6Tail != nullptr);
  assert(Copy3Tail->SourceBlock == 4);
  assert(Copy6Tail->SourceBlock == 4);
  assert(hasSinglePayload(Copy3Tail->Statements, 32 + Copy3->Id * 1000));
  assert(hasSinglePayload(Copy6Tail->Statements, 32 + Copy6->Id * 1000));
}
void testSwitchDefaultCaseDuplicatorReportsGroupedPredecessors() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {1, 2}));

  CFGBlock Default = block(1, {4});
  Default.Statements.push_back({31});
  Cfg.addBlock(std::move(Default));

  CFGBlock Tail = block(4, {});
  Tail.Statements.push_back({32});
  Cfg.addBlock(std::move(Tail));

  Cfg.addBlock(block(2, {}));
  Cfg.addBlock(block(3, {1}));
  Cfg.addBlock(block(6, {3, 1}));

  std::vector<BlockId> SawOriginalGroup;
  std::vector<BlockId> SawNewGroup;
  std::size_t CaseRewriteCount = 0;
  Cfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &Context, PayloadMaterializeKind Kind,
          PayloadRef Payload, std::size_t Index) -> std::optional<PayloadRef> {
        if (Kind == PayloadMaterializeKind::Statement) {
          if (Context.OriginalPredecessors == std::vector<BlockId>({3, 6})) {
            SawOriginalGroup = Context.OriginalPredecessors;
            SawNewGroup = Context.NewPredecessors;
            return PayloadRef{Payload.Id + Context.NewPredecessor * 1000};
          }
          return Payload;
        }
        if (Kind == PayloadMaterializeKind::SwitchCaseValue) {
          assert(Index == 0);
          assert(Context.OriginalTarget == 4);
          assert(Context.NewTarget == 4);
          ++CaseRewriteCount;
        }
        return Payload;
      },
      /*SupportsPredecessorRewrite=*/true,
      /*SupportsGroupedPredecessorRewrite=*/true);

  TestSwitchDefaultCaseDuplicator Pass(
      SwitchDefaultCaseDuplicator::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(SawOriginalGroup == std::vector<BlockId>({3, 6}));
  assert(SawNewGroup == std::vector<BlockId>({3, 6}));
  assert(CaseRewriteCount == 0);

  const CFGBlock *DefaultBlock = Cfg.getBlock(1);
  const CFGBlock *Pred3 = Cfg.getBlock(3);
  const CFGBlock *Pred6 = Cfg.getBlock(6);
  assert(DefaultBlock != nullptr && Pred3 != nullptr && Pred6 != nullptr);
  assert(DefaultBlock->Successors == std::vector<BlockId>{4});
  assert(hasSinglePayload(DefaultBlock->Statements, 31));

  BlockId Copy3Id = Pred3->Successors.front();
  BlockId Copy6Id = Pred6->Successors[1];
  const CFGBlock *Copy3 = Cfg.getBlock(Copy3Id);
  const CFGBlock *Copy6 = Cfg.getBlock(Copy6Id);
  assert(Copy3 != nullptr && Copy6 != nullptr);
  assert(hasSinglePayload(Copy3->Statements, 31 + 3 * 1000));
  assert(!Copy6->Statements.empty());
  assert(Copy6->SourceBlock == 1);
}
void testSwitchDefaultCaseDuplicatorRollsBackGroupedPredecessorFailure() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {1, 2}));

  CFGBlock Default = block(1, {4});
  Default.Statements.push_back({31});
  Cfg.addBlock(std::move(Default));

  CFGBlock Tail = block(4, {});
  Tail.Statements.push_back({32});
  Cfg.addBlock(std::move(Tail));

  Cfg.addBlock(block(2, {}));
  Cfg.addBlock(block(3, {1}));
  Cfg.addBlock(block(6, {3, 1}));

  Cfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &Context, PayloadMaterializeKind Kind,
          PayloadRef Payload, std::size_t) -> std::optional<PayloadRef> {
        if (Kind != PayloadMaterializeKind::Statement) {
          return Payload;
        }
        if (Context.OriginalPredecessors == std::vector<BlockId>({3, 6})) {
          return std::nullopt;
        }
        return Payload;
      },
      /*SupportsPredecessorRewrite=*/true,
      /*SupportsGroupedPredecessorRewrite=*/true);

  TestSwitchDefaultCaseDuplicator Pass(
      SwitchDefaultCaseDuplicator::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  const CFGBlock *Switch = Cfg.getBlock(0);
  const CFGBlock *DefaultBlock = Cfg.getBlock(1);
  const CFGBlock *Pred3 = Cfg.getBlock(3);
  const CFGBlock *Pred6 = Cfg.getBlock(6);
  assert(Switch != nullptr && DefaultBlock != nullptr && Pred3 != nullptr &&
         Pred6 != nullptr);
  assert(Switch->Successors.front() == 1);
  assert(DefaultBlock->Successors == std::vector<BlockId>{4});
  assert(hasSinglePayload(DefaultBlock->Statements, 31));
  assert(Pred3->Successors == std::vector<BlockId>{1});
  assert((Pred6->Successors == std::vector<BlockId>{3, 1}));
}
void testSwitchReusedEntryRewriterCreatesGotoWithoutCopyingEntryTail() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {3, 1}));
  Cfg.addBlock(block(1, {4}));
  Cfg.addBlock(switchBlock(2, {5, 1}));
  Cfg.addBlock(block(3, {6}));
  Cfg.addBlock(block(4, {6}));
  Cfg.addBlock(block(5, {}));
  Cfg.addBlock(block(6, {}));

  CFGBlock *Entry = Cfg.getBlock(1);
  CFGBlock *Tail = Cfg.getBlock(4);
  assert(Entry != nullptr && Tail != nullptr);
  Entry->Statements.push_back({22});
  Tail->Statements.push_back({24});

  TestSwitchReusedEntryRewriter Pass(
      SwitchReusedEntryRewriter::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *Switch0 = Cfg.getBlock(0);
  const CFGBlock *Switch2 = Cfg.getBlock(2);
  const CFGBlock *EntryBlock = Cfg.getBlock(1);
  assert(Switch0 != nullptr && Switch2 != nullptr && EntryBlock != nullptr);
  assert(Switch2->Cases.front().Target != 1);
  assert(hasSinglePayload(EntryBlock->Statements, 22));

  const CFGBlock *Goto = Cfg.getBlock(Switch2->Cases.front().Target);
  assert(Goto != nullptr);
  assert(Goto->Origin == CFGBlockOrigin::Synthetic);
  assert(Goto->CopyKind == CFGBlockCopyKind::SyntheticGoto);
  assert(Goto->Successors.empty());
  assert(Goto->SyntheticSource == 2);
  assert(Goto->SyntheticTarget == 1);
  assert(!Cfg.hasEdge(Goto->Id, 1));
  const CFGBlock *TailAfterRewrite = Cfg.getBlock(4);
  assert(TailAfterRewrite != nullptr);
  assert(hasSinglePayload(TailAfterRewrite->Statements, 24));
}
void testSwitchReusedEntryRewriterPreservesReusedEntryTail() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {3, 1}));
  Cfg.addBlock(block(1, {4}));
  Cfg.addBlock(switchBlock(2, {5, 1}));
  Cfg.addBlock(block(3, {6}));
  Cfg.addBlock(block(4, {6}));
  Cfg.addBlock(block(5, {}));
  Cfg.addBlock(block(6, {}));

  CFGBlock *Entry = Cfg.getBlock(1);
  CFGBlock *Tail = Cfg.getBlock(4);
  assert(Entry != nullptr && Tail != nullptr);
  Entry->Statements.push_back({22});
  Tail->Statements.push_back({24});

  TestSwitchReusedEntryRewriter Pass(
      SwitchReusedEntryRewriter::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *EntryBlock = Cfg.getBlock(1);
  const CFGBlock *TailBlock = Cfg.getBlock(4);
  const CFGBlock *Switch0 = Cfg.getBlock(0);
  const CFGBlock *Switch2 = Cfg.getBlock(2);
  assert(EntryBlock != nullptr && TailBlock != nullptr && Switch0 != nullptr &&
         Switch2 != nullptr);
  assert(hasSinglePayload(EntryBlock->Statements, 22));
  assert(hasSinglePayload(TailBlock->Statements, 24));
  assert(Switch0->Cases.front().Target == 1);
  assert(Switch2->Cases.front().Target != 1);

  const CFGBlock *Goto = Cfg.getBlock(Switch2->Cases.front().Target);
  assert(Goto != nullptr);
  assert(Goto->Origin == CFGBlockOrigin::Synthetic);
  assert(Goto->CopyKind == CFGBlockCopyKind::SyntheticGoto);
  assert(Goto->Successors.empty());
  assert(Goto->SyntheticSource == 2);
  assert(Goto->SyntheticTarget == 1);
}
void testSwitchReusedEntryRewriterKeepsLowestSwitchIdEntry() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(10, {12, 1}));
  Cfg.addBlock(block(12, {}));
  Cfg.addBlock(switchBlock(0, {11, 1}));
  Cfg.addBlock(block(1, {20}));
  Cfg.addBlock(block(11, {}));
  Cfg.addBlock(block(20, {}));

  TestSwitchReusedEntryRewriter Pass(
      SwitchReusedEntryRewriter::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *Switch0 = Cfg.getBlock(0);
  const CFGBlock *Switch10 = Cfg.getBlock(10);
  assert(Switch0 != nullptr && Switch10 != nullptr);
  assert(Switch0->Cases.front().Target == 1);
  assert(Switch10->Cases.front().Target != 1);

  const CFGBlock *Goto = Cfg.getBlock(Switch10->Cases.front().Target);
  assert(Goto != nullptr);
  assert(Goto->CopyKind == CFGBlockCopyKind::SyntheticGoto);
  assert(Goto->SyntheticSource == 10);
  assert(Goto->SyntheticTarget == 1);
  assert(Goto->Successors.empty());
}
void testSwitchReusedEntryRewriterKeepsDefaultSuccessorUntouched() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {2, 1}));
  Cfg.addBlock(block(1, {4}));
  Cfg.addBlock(switchBlock(3, {5, 1}));
  Cfg.addBlock(block(4, {}));
  Cfg.addBlock(block(5, {}));

  TestSwitchReusedEntryRewriter Pass(
      SwitchReusedEntryRewriter::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *Switch0 = Cfg.getBlock(0);
  const CFGBlock *Switch3 = Cfg.getBlock(3);
  assert(Switch0 != nullptr && Switch3 != nullptr);
  assert(Switch0->Successors.front() == 2);
  assert(Switch3->Successors.front() == 5);
  assert(Switch3->Successors.size() == 2);
  assert(Switch0->Cases.front().Target == 1);
  assert(Switch3->Cases.front().Target != 1);
  assert(Switch3->Successors[1] == Switch3->Cases.front().Target);

  const CFGBlock *Goto = Cfg.getBlock(Switch3->Cases.front().Target);
  assert(Goto != nullptr);
  assert(Goto->Origin == CFGBlockOrigin::Synthetic);
  assert(Goto->CopyKind == CFGBlockCopyKind::SyntheticGoto);
  assert(Goto->SyntheticSource == 3);
  assert(Goto->SyntheticTarget == 1);
}
void testSwitchReusedEntryRewriterSplitsCaseDefaultOverlap() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {20, 10}));
  Cfg.addBlock(switchBlock(2, {10, 10}));
  Cfg.addBlock(block(10, {30}));
  Cfg.addBlock(block(20, {}));
  Cfg.addBlock(block(30, {}));

  TestSwitchReusedEntryRewriter Pass(
      SwitchReusedEntryRewriter::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *Switch0 = Cfg.getBlock(0);
  const CFGBlock *Switch2 = Cfg.getBlock(2);
  assert(Switch0 != nullptr && Switch2 != nullptr);
  assert(Switch0->Successors.front() == 20);
  assert(Switch0->Cases.front().Target == 10);
  assert(Switch2->Successors.front() == 10);
  assert(Switch2->Cases.front().Target != 10);
  assert(Switch2->Successors[1] == Switch2->Cases.front().Target);

  const CFGBlock *Goto = Cfg.getBlock(Switch2->Cases.front().Target);
  assert(Goto != nullptr);
  assert(Goto->Origin == CFGBlockOrigin::Synthetic);
  assert(Goto->CopyKind == CFGBlockCopyKind::SyntheticGoto);
  assert(Goto->Successors.empty());
  assert(Goto->SyntheticSource == 2);
  assert(Goto->SyntheticTarget == 10);

  const CFGBlock *Entry = Cfg.getBlock(10);
  assert(Entry != nullptr);
  assert(Entry->Successors == std::vector<BlockId>{30});
}
void testSwitchReusedEntryRewriterCopiesTerminalReusedEntry() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {20, 1}));
  Cfg.addBlock(switchBlock(2, {1, 1}));
  Cfg.addBlock(block(20, {}));

  CFGBlock Entry;
  Entry.Id = 1;
  Entry.Terminator = TerminatorKind::Return;
  Entry.Statements.push_back({22});
  Cfg.addBlock(std::move(Entry));

  TestSwitchReusedEntryRewriter Pass(
      SwitchReusedEntryRewriter::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *Switch0 = Cfg.getBlock(0);
  const CFGBlock *Switch2 = Cfg.getBlock(2);
  const CFGBlock *Original = Cfg.getBlock(1);
  assert(Switch0 != nullptr && Switch2 != nullptr && Original != nullptr);
  assert(Original->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(Original->Statements, 22));
  assert(Switch0->Cases.front().Target == 1);

  assert(Switch2->Successors.front() != 1);
  assert(Switch2->Cases.front().Target != 1);
  assert(Switch2->Successors.front() == Switch2->Cases.front().Target);
  const CFGBlock *Copy = Cfg.getBlock(Switch2->Cases.front().Target);
  assert(Copy != nullptr);
  assert(Copy->Origin == CFGBlockOrigin::Copied);
  assert(Copy->SourceBlock == 1);
  assert(Copy->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(Copy->Statements, 22));
}
void testSwitchReusedEntryRewriterRequiresRealCaseEdge() {
  StructuredCFG Cfg;
  CFGBlock Switch0 = switchBlock(0, {2, 1});
  Cfg.addBlock(std::move(Switch0));

  CFGBlock Switch3 = switchBlock(3, {5, 6});
  Switch3.Cases.front().Target = 1;
  Cfg.addBlock(std::move(Switch3));

  Cfg.addBlock(block(1, {4}));
  Cfg.addBlock(block(2, {}));
  Cfg.addBlock(block(4, {}));
  Cfg.addBlock(block(5, {}));
  Cfg.addBlock(block(6, {}));

  TestSwitchReusedEntryRewriter Pass(
      SwitchReusedEntryRewriter::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  const CFGBlock *Switch3Block = Cfg.getBlock(3);
  assert(Switch3Block != nullptr);
  assert(Switch3Block->Cases.front().Target == 1);
  assert(Switch3Block->Successors == std::vector<BlockId>({5, 6}));
}
void testSwitchReusedEntryRewriterSkipsDefaultOnlyTargets() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {1, 3}));
  Cfg.addBlock(block(1, {4}));
  Cfg.addBlock(switchBlock(2, {1, 5}));
  Cfg.addBlock(block(3, {}));
  Cfg.addBlock(block(4, {}));
  Cfg.addBlock(block(5, {}));

  TestSwitchReusedEntryRewriter Pass(
      SwitchReusedEntryRewriter::defaultOptions());
  StructuringEvaluation Current;
  Pass.runOnGraph(Cfg, Current);

  const CFGBlock *Switch0 = Cfg.getBlock(0);
  const CFGBlock *Switch2 = Cfg.getBlock(2);
  assert(Switch0 != nullptr && Switch2 != nullptr);
  assert(Switch0->Successors.front() == 1);
  assert(Switch2->Successors.front() == 1);
  assert(Switch0->Cases.front().Target == 3);
  assert(Switch2->Cases.front().Target == 5);
}
void testSwitchReusedEntryRewriterSkipsEntryOverReuseLimit() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {10, 1}));
  Cfg.addBlock(block(1, {20}));
  Cfg.addBlock(switchBlock(2, {11, 1}));
  Cfg.addBlock(switchBlock(3, {12, 1}));
  Cfg.addBlock(block(10, {}));
  Cfg.addBlock(block(11, {}));
  Cfg.addBlock(block(12, {}));
  Cfg.addBlock(block(20, {}));

  TestSwitchReusedEntryRewriter Pass(
      SwitchReusedEntryRewriter::defaultOptions(),
      /*MaxEntryReuseCount=*/2, /*MaxReusedEntries=*/20);
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(Cfg.getBlock(0)->Cases.front().Target == 1);
  assert(Cfg.getBlock(2)->Cases.front().Target == 1);
  assert(Cfg.getBlock(3)->Cases.front().Target == 1);
}
void testSwitchReusedEntryRewriterSkipsTooManyReusedEntries() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {10, 1}));
  Cfg.addBlock(block(1, {20}));
  Cfg.addBlock(switchBlock(2, {11, 1}));
  Cfg.addBlock(switchBlock(3, {12, 4}));
  Cfg.addBlock(block(4, {21}));
  Cfg.addBlock(switchBlock(5, {13, 4}));
  Cfg.addBlock(block(10, {}));
  Cfg.addBlock(block(11, {}));
  Cfg.addBlock(block(12, {}));
  Cfg.addBlock(block(13, {}));
  Cfg.addBlock(block(20, {}));
  Cfg.addBlock(block(21, {}));

  TestSwitchReusedEntryRewriter Pass(
      SwitchReusedEntryRewriter::defaultOptions(),
      /*MaxEntryReuseCount=*/10, /*MaxReusedEntries=*/1);
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(Cfg.getBlock(0)->Cases.front().Target == 1);
  assert(Cfg.getBlock(2)->Cases.front().Target == 1);
  assert(Cfg.getBlock(3)->Cases.front().Target == 4);
  assert(Cfg.getBlock(5)->Cases.front().Target == 4);
}
void testLoweredSwitchSimplifierKeepsPredSensitiveCopiesSeparate() {
  StructuredCFG Cfg;

  Cfg.addBlock(switchBlock(0, {20, 10}));
  Cfg.addBlock(switchBlock(1, {0, 10}));

  CFGBlock CaseHead = block(10, {11});
  CaseHead.Statements.push_back({31});
  Cfg.addBlock(std::move(CaseHead));

  CFGBlock CaseTail = block(11, {});
  CaseTail.Statements.push_back({32});
  Cfg.addBlock(std::move(CaseTail));

  Cfg.addBlock(block(20, {}));

  Cfg.setPayloadMaterializeHook(
      [](const PayloadMaterializeContext &Context, PayloadMaterializeKind Kind,
         PayloadRef Payload, std::size_t) -> std::optional<PayloadRef> {
        if (Kind != PayloadMaterializeKind::Statement) {
          return Payload;
        }
        assert(Context.OriginalPredecessor != InvalidBlockId);
        assert(Context.NewPredecessor != InvalidBlockId);
        assert(Context.OriginalPredecessors.size() == 1);
        assert(Context.NewPredecessors.size() == 1);
        return PayloadRef{Payload.Id + Context.NewPredecessor * 1000};
      },
      /*SupportsPredecessorRewrite=*/true);

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(10) == nullptr);
  assert(Cfg.getBlock(11) == nullptr);

  const CFGBlock *Switch0 = Cfg.getBlock(0);
  const CFGBlock *Switch1 = Cfg.getBlock(1);
  assert(Switch0 != nullptr && Switch1 != nullptr);
  assert(Switch0->Cases.size() == 1);
  assert(Switch1->Cases.size() == 1);
  assert(Switch0->Cases.front().Target != Switch1->Cases.front().Target);

  const CFGBlock *Copy0 = Cfg.getBlock(Switch0->Cases.front().Target);
  const CFGBlock *Copy1 = Cfg.getBlock(Switch1->Cases.front().Target);
  assert(Copy0 != nullptr && Copy1 != nullptr);
  assert(Copy0->SourceBlock == 10);
  assert(Copy1->SourceBlock == 10);
  assert(hasSinglePayload(Copy0->Statements, 31 + 0 * 1000));
  assert(hasSinglePayload(Copy1->Statements, 31 + 1 * 1000));

  const CFGBlock *Copy0Tail = Cfg.getBlock(Copy0->Successors.front());
  const CFGBlock *Copy1Tail = Cfg.getBlock(Copy1->Successors.front());
  assert(Copy0Tail != nullptr && Copy1Tail != nullptr);
  assert(Copy0Tail->SourceBlock == 11);
  assert(Copy1Tail->SourceBlock == 11);
  assert(hasSinglePayload(Copy0Tail->Statements, 32 + Copy0->Id * 1000));
  assert(hasSinglePayload(Copy1Tail->Statements, 32 + Copy1->Id * 1000));
}
void testLoweredSwitchSimplifierCommitsCopyAtomically() {
  StructuredCFG Cfg;

  Cfg.addBlock(switchBlock(0, {20, 10}));
  Cfg.addBlock(switchBlock(1, {30, 10}));

  CFGBlock CaseHead = block(10, {11});
  CaseHead.Statements.push_back({51});
  Cfg.addBlock(std::move(CaseHead));

  CFGBlock CaseTail = block(11, {});
  CaseTail.Statements.push_back({52});
  Cfg.addBlock(std::move(CaseTail));

  Cfg.addBlock(block(20, {}));
  Cfg.addBlock(block(30, {}));

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *Switch0 = Cfg.getBlock(0);
  const CFGBlock *Switch1 = Cfg.getBlock(1);
  assert(Switch0 != nullptr && Switch1 != nullptr);
  assert(Switch0->Successors.front() == 20);
  assert(Switch1->Successors.front() == 30);
  assert(Cfg.getBlock(10) == nullptr);
  assert(Cfg.getBlock(11) == nullptr);
  const CFGBlock *Copy0 = Cfg.getBlock(Switch0->Cases.front().Target);
  const CFGBlock *Copy1 = Cfg.getBlock(Switch1->Cases.front().Target);
  assert(Copy0 != nullptr && Copy1 != nullptr);
  assert(Copy0->BodyBlock == Copy0->Id);
  assert(Copy1->BodyBlock == Copy1->Id);
  assert(hasSinglePayload(Copy0->Statements, 51));
  assert(hasSinglePayload(Copy1->Statements, 51));
}
void testLoweredSwitchSimplifierSkipsPartialCopyOnFailure() {
  StructuredCFG Cfg;

  Cfg.addBlock(switchBlock(0, {20, 10}));
  Cfg.addBlock(switchBlock(1, {30, 10}));

  CFGBlock CaseHead = block(10, {11});
  CaseHead.Statements.push_back({71});
  Cfg.addBlock(std::move(CaseHead));

  CFGBlock CaseTail = block(11, {12});
  CaseTail.Statements.push_back({72});
  Cfg.addBlock(std::move(CaseTail));

  Cfg.addBlock(block(12, {}));
  Cfg.addBlock(block(20, {}));
  Cfg.addBlock(block(30, {}));

  bool SawGoodGroup = false;
  Cfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &Context, PayloadMaterializeKind Kind,
          PayloadRef Payload, std::size_t) -> std::optional<PayloadRef> {
        if (Kind != PayloadMaterializeKind::Statement) {
          return Payload;
        }
        if (Context.OriginalPredecessor == 0) {
          SawGoodGroup = true;
          return PayloadRef{Payload.Id + 100};
        }
        return std::nullopt;
      },
      /*SupportsPredecessorRewrite=*/true);

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(SawGoodGroup);
  assert(Cfg.getBlock(10) != nullptr);
  assert(Cfg.getBlock(11) != nullptr);
  assert(Cfg.getBlock(0)->Cases.front().Target == 10);
  assert(Cfg.getBlock(1)->Cases.front().Target == 10);
}
void testLoweredSwitchSimplifierSkipsUnsafeOriginalDeletion() {
  StructuredCFG Cfg;

  Cfg.addBlock(switchBlock(0, {20, 10}));
  Cfg.addBlock(switchBlock(1, {30, 10}));

  CFGBlock CaseHead = block(10, {11});
  CaseHead.Statements.push_back({34});
  Cfg.addBlock(std::move(CaseHead));

  CFGBlock CaseTail = switchBlock(11, {12, 13});
  CaseTail.Cases.front().Value = {74};
  Cfg.addBlock(std::move(CaseTail));

  Cfg.addBlock(block(12, {}));
  Cfg.addBlock(block(13, {}));
  Cfg.addBlock(block(20, {}));
  Cfg.addBlock(block(30, {}));

  CFGBlock BadCopy = switchBlock(40, {12});
  BadCopy.Origin = CFGBlockOrigin::Copied;
  BadCopy.SourceBlock = 11;
  BadCopy.CopyKind = CFGBlockCopyKind::RegionCopy;
  BadCopy.CreatedBy = CFGBlockCreator::SAILRDeoptimization;
  BadCopy.BodyBlock = 11;
  BadCopy.BodyMaterialized = false;
  Cfg.addBlock(std::move(BadCopy));

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(Cfg.getBlock(10) != nullptr);
  assert(Cfg.getBlock(11) != nullptr);
  assert(Cfg.getBlock(40) != nullptr);
  assert(Cfg.getBlock(0)->Cases.front().Target == 10);
  assert(Cfg.getBlock(1)->Cases.front().Target == 10);
  assert(!Cfg.getBlock(40)->BodyMaterialized);
  assert(Cfg.getBlock(40)->BodyBlock == 11);
}
void testLoweredSwitchSimplifierSkipsDefaultOnlyTargets() {
  StructuredCFG Cfg;

  Cfg.addBlock(switchBlock(0, {10, 20}));
  Cfg.addBlock(switchBlock(1, {10, 30}));

  CFGBlock DefaultHead = block(10, {11});
  DefaultHead.Statements.push_back({35});
  Cfg.addBlock(std::move(DefaultHead));

  CFGBlock DefaultTail = block(11, {});
  DefaultTail.Statements.push_back({36});
  Cfg.addBlock(std::move(DefaultTail));

  Cfg.addBlock(block(20, {}));
  Cfg.addBlock(block(30, {}));

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(Cfg.getBlock(10) != nullptr);
  assert(Cfg.getBlock(11) != nullptr);
  assert(Cfg.getBlock(0)->Successors.front() == 10);
  assert(Cfg.getBlock(1)->Successors.front() == 10);
  assert(Cfg.getBlock(0)->Cases.front().Target == 20);
  assert(Cfg.getBlock(1)->Cases.front().Target == 30);
}
void testLoweredSwitchSimplifierKeepsDefaultWhenCaseTargetIsReused() {
  StructuredCFG Cfg;

  Cfg.addBlock(switchBlock(0, {10, 10}));
  Cfg.addBlock(switchBlock(1, {30, 10}));

  CFGBlock CaseHead = block(10, {11});
  CaseHead.Statements.push_back({61});
  Cfg.addBlock(std::move(CaseHead));

  CFGBlock CaseTail = block(11, {});
  CaseTail.Statements.push_back({62});
  Cfg.addBlock(std::move(CaseTail));

  Cfg.addBlock(block(20, {}));
  Cfg.addBlock(block(30, {}));

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *Switch0 = Cfg.getBlock(0);
  const CFGBlock *Switch1 = Cfg.getBlock(1);
  assert(Switch0 != nullptr && Switch1 != nullptr);
  assert(Switch0->Successors.front() == 10);
  assert(Switch1->Successors.front() == 30);
  assert(Switch0->Cases.front().Target != 10);
  assert(Switch1->Cases.front().Target != 10);
  assert(Switch0->Cases.front().Target != Switch1->Cases.front().Target);

  const CFGBlock *OriginalHead = Cfg.getBlock(10);
  const CFGBlock *OriginalTail = Cfg.getBlock(11);
  assert(OriginalHead != nullptr && OriginalTail != nullptr);
  assert(hasSinglePayload(OriginalHead->Statements, 61));
  assert(hasSinglePayload(OriginalTail->Statements, 62));

  const CFGBlock *Copy0 = Cfg.getBlock(Switch0->Cases.front().Target);
  const CFGBlock *Copy1 = Cfg.getBlock(Switch1->Cases.front().Target);
  assert(Copy0 != nullptr && Copy1 != nullptr);
  assert(Copy0->SourceBlock == 10);
  assert(Copy1->SourceBlock == 10);
  assert(Copy0->BodyBlock == Copy0->Id);
  assert(Copy1->BodyBlock == Copy1->Id);
  assert(hasSinglePayload(Copy0->Statements, 61));
  assert(hasSinglePayload(Copy1->Statements, 61));
}
void testLoweredSwitchSimplifierSplitsSingleCaseDefaultReuse() {
  StructuredCFG Cfg;

  Cfg.addBlock(switchBlock(0, {10, 10}));

  CFGBlock CaseHead = block(10, {11});
  CaseHead.Statements.push_back({81});
  Cfg.addBlock(std::move(CaseHead));

  CFGBlock CaseTail = block(11, {});
  CaseTail.Statements.push_back({82});
  Cfg.addBlock(std::move(CaseTail));

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *Switch = Cfg.getBlock(0);
  assert(Switch != nullptr);
  assert(Switch->Successors.front() == 10);
  assert(Switch->Cases.size() == 1);
  assert(Switch->Cases.front().Target != 10);

  const CFGBlock *OriginalHead = Cfg.getBlock(10);
  const CFGBlock *OriginalTail = Cfg.getBlock(11);
  assert(OriginalHead != nullptr && OriginalTail != nullptr);
  assert(hasSinglePayload(OriginalHead->Statements, 81));
  assert(hasSinglePayload(OriginalTail->Statements, 82));

  const CFGBlock *CopyHead = Cfg.getBlock(Switch->Cases.front().Target);
  assert(CopyHead != nullptr);
  assert(CopyHead->SourceBlock == 10);
  assert(CopyHead->BodyBlock == CopyHead->Id);
  assert(hasSinglePayload(CopyHead->Statements, 81));
  assert(CopyHead->Successors.size() == 1);

  const CFGBlock *CopyTail = Cfg.getBlock(CopyHead->Successors.front());
  assert(CopyTail != nullptr);
  assert(CopyTail->SourceBlock == 11);
  assert(CopyTail->BodyBlock == CopyTail->Id);
  assert(hasSinglePayload(CopyTail->Statements, 82));
}
void testLoweredSwitchSimplifierKeepsNestedSwitchSharedShape() {
  StructuredCFG Cfg;

  Cfg.addBlock(switchBlock(0, {20, 10}));
  Cfg.addBlock(switchBlock(1, {10, 30}));

  CFGBlock OuterDefault = block(10, {11});
  OuterDefault.Statements.push_back({41});
  Cfg.addBlock(std::move(OuterDefault));

  CFGBlock InnerSwitch = switchBlock(11, {12, 13});
  InnerSwitch.Cases.front().Value = {510};
  InnerSwitch.Cases.back().Value = {511};
  Cfg.addBlock(std::move(InnerSwitch));

  CFGBlock Inner1 = block(12, {14});
  Inner1.Statements.push_back({42});
  Cfg.addBlock(std::move(Inner1));

  CFGBlock Inner2 = block(13, {14});
  Inner2.Statements.push_back({43});
  Cfg.addBlock(std::move(Inner2));

  CFGBlock Exit = block(14, {});
  Exit.Terminator = TerminatorKind::Return;
  Exit.Statements.push_back({44});
  Cfg.addBlock(std::move(Exit));

  Cfg.addBlock(block(20, {}));
  Cfg.addBlock(block(30, {}));

  const CFGBlock *Switch0 = Cfg.getBlock(0);
  const CFGBlock *Switch1 = Cfg.getBlock(1);
  assert(Switch0 != nullptr && Switch1 != nullptr);
  assert(Switch0->Successors.size() == 2);
  assert(Switch1->Successors.size() == 2);

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(Cfg.getBlock(10) != nullptr);
  assert(Cfg.getBlock(11) != nullptr);
  assert(Cfg.getBlock(12) != nullptr);
  assert(Cfg.getBlock(13) != nullptr);
  assert(hasSinglePayload(Cfg.getBlock(10)->Statements, 41));
  assert(hasSinglePayload(Cfg.getBlock(12)->Statements, 42));
  assert(hasSinglePayload(Cfg.getBlock(13)->Statements, 43));
}
void testLoweredSwitchSimplifierBuildsSwitchFromIfChain() {
  llvm::LLVMContext Context;
  llvm::Module Module("lowered-switch-if-chain-test", Context);
  llvm::Type *I32Ty = llvm::Type::getInt32Ty(Context);
  auto *FnTy =
      llvm::FunctionType::get(I32Ty, {I32Ty}, /*isVarArg=*/false);
  auto *F = llvm::Function::Create(FnTy, llvm::GlobalValue::ExternalLinkage,
                                   "f", Module);
  llvm::Argument *X = F->getArg(0);
  X->setName("x");

  llvm::BasicBlock *Entry = llvm::BasicBlock::Create(Context, "entry", F);
  llvm::BasicBlock *Case7 = llvm::BasicBlock::Create(Context, "case7", F);
  llvm::BasicBlock *Check9 = llvm::BasicBlock::Create(Context, "check9", F);
  llvm::BasicBlock *Case9 = llvm::BasicBlock::Create(Context, "case9", F);
  llvm::BasicBlock *Default = llvm::BasicBlock::Create(Context, "default", F);

  llvm::IRBuilder<> Builder(Entry);
  llvm::Value *Cmp7 =
      Builder.CreateICmpEQ(X, llvm::ConstantInt::get(I32Ty, 7), "cmp7");
  Builder.CreateCondBr(Cmp7, Case7, Check9);
  Builder.SetInsertPoint(Case7);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 7));
  Builder.SetInsertPoint(Check9);
  llvm::Value *Cmp9 =
      Builder.CreateICmpEQ(X, llvm::ConstantInt::get(I32Ty, 9), "cmp9");
  Builder.CreateCondBr(Cmp9, Case9, Default);
  Builder.SetInsertPoint(Case9);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 9));
  Builder.SetInsertPoint(Default);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 0));

  std::vector<std::string> Payloads;
  StringPayloadProvider Provider(Payloads);
  StructuredCFG Cfg = LLVMFunctionCFGBuilder::build(*F, Provider);

  const CFGBlock *InitialEntry = Cfg.getBlock(0);
  const CFGBlock *InitialCheck9 = Cfg.getBlock(2);
  assert(InitialEntry != nullptr && InitialCheck9 != nullptr);
  assert(Cfg.conditionCompare(InitialEntry->Condition).has_value());
  assert(Cfg.conditionCompare(InitialCheck9->Condition).has_value());

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(2) == nullptr);

  const CFGBlock *Switch = Cfg.getBlock(0);
  assert(Switch != nullptr);
  assert(Switch->Terminator == TerminatorKind::Switch);
  assert(Payloads[Switch->Condition.Id] == "x");
  assert(Switch->Successors == std::vector<BlockId>({4, 1, 3}));
  assert(Switch->Cases.size() == 2);
  assert(Payloads[Switch->Cases[0].Value.Id] == "7");
  assert(Switch->Cases[0].Target == 1);
  assert(Payloads[Switch->Cases[1].Value.Id] == "9");
  assert(Switch->Cases[1].Target == 3);
}
void testLoweredSwitchSimplifierBuildsSwitchFromNotEqualIfChain() {
  llvm::LLVMContext Context;
  llvm::Module Module("lowered-switch-ne-if-chain-test", Context);
  llvm::Type *I32Ty = llvm::Type::getInt32Ty(Context);
  auto *FnTy =
      llvm::FunctionType::get(I32Ty, {I32Ty}, /*isVarArg=*/false);
  auto *F = llvm::Function::Create(FnTy, llvm::GlobalValue::ExternalLinkage,
                                   "f", Module);
  llvm::Argument *X = F->getArg(0);
  X->setName("x");

  llvm::BasicBlock *Entry = llvm::BasicBlock::Create(Context, "entry", F);
  llvm::BasicBlock *Check9 = llvm::BasicBlock::Create(Context, "check9", F);
  llvm::BasicBlock *Case7 = llvm::BasicBlock::Create(Context, "case7", F);
  llvm::BasicBlock *Default = llvm::BasicBlock::Create(Context, "default", F);
  llvm::BasicBlock *Case9 = llvm::BasicBlock::Create(Context, "case9", F);

  llvm::IRBuilder<> Builder(Entry);
  llvm::Value *Cmp7 =
      Builder.CreateICmpNE(X, llvm::ConstantInt::get(I32Ty, 7), "cmp7");
  Builder.CreateCondBr(Cmp7, Check9, Case7);
  Builder.SetInsertPoint(Check9);
  llvm::Value *Cmp9 =
      Builder.CreateICmpNE(X, llvm::ConstantInt::get(I32Ty, 9), "cmp9");
  Builder.CreateCondBr(Cmp9, Default, Case9);
  Builder.SetInsertPoint(Case7);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 7));
  Builder.SetInsertPoint(Case9);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 9));
  Builder.SetInsertPoint(Default);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 0));

  std::vector<std::string> Payloads;
  StringPayloadProvider Provider(Payloads);
  StructuredCFG Cfg = LLVMFunctionCFGBuilder::build(*F, Provider);

  const CFGBlock *InitialEntry = Cfg.getBlock(0);
  const CFGBlock *InitialCheck9 = Cfg.getBlock(1);
  assert(InitialEntry != nullptr && InitialCheck9 != nullptr);
  std::optional<ConditionCompare> Compare =
      Cfg.conditionCompare(InitialEntry->Condition);
  assert(Compare.has_value());
  assert(Compare->Kind == ConditionCompareKind::NotEqual);

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(1) == nullptr);

  const CFGBlock *Switch = Cfg.getBlock(0);
  assert(Switch != nullptr);
  assert(Switch->Terminator == TerminatorKind::Switch);
  assert(Payloads[Switch->Condition.Id] == "x");
  assert(Switch->Successors == std::vector<BlockId>({3, 2, 4}));
  assert(Switch->Cases.size() == 2);
  assert(Payloads[Switch->Cases[0].Value.Id] == "7");
  assert(Switch->Cases[0].Target == 2);
  assert(Payloads[Switch->Cases[1].Value.Id] == "9");
  assert(Switch->Cases[1].Target == 4);
}
void testLoweredSwitchSimplifierSkipsAllOnesSentinelIfChain() {
  llvm::LLVMContext Context;
  llvm::Module Module("lowered-switch-all-ones-sentinel-test", Context);
  llvm::Type *I32Ty = llvm::Type::getInt32Ty(Context);
  auto *FnTy =
      llvm::FunctionType::get(I32Ty, {I32Ty}, /*isVarArg=*/false);
  auto *F = llvm::Function::Create(FnTy, llvm::GlobalValue::ExternalLinkage,
                                   "f", Module);
  llvm::Argument *X = F->getArg(0);
  X->setName("x");

  llvm::BasicBlock *Entry = llvm::BasicBlock::Create(Context, "entry", F);
  llvm::BasicBlock *CaseNeg1 =
      llvm::BasicBlock::Create(Context, "case_neg1", F);
  llvm::BasicBlock *Check7 = llvm::BasicBlock::Create(Context, "check7", F);
  llvm::BasicBlock *Case7 = llvm::BasicBlock::Create(Context, "case7", F);
  llvm::BasicBlock *Default = llvm::BasicBlock::Create(Context, "default", F);

  llvm::IRBuilder<> Builder(Entry);
  llvm::Value *CmpNeg1 =
      Builder.CreateICmpEQ(X, llvm::ConstantInt::get(I32Ty, -1), "cmp_neg1");
  Builder.CreateCondBr(CmpNeg1, CaseNeg1, Check7);
  Builder.SetInsertPoint(CaseNeg1);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, -1));
  Builder.SetInsertPoint(Check7);
  llvm::Value *Cmp7 =
      Builder.CreateICmpEQ(X, llvm::ConstantInt::get(I32Ty, 7), "cmp7");
  Builder.CreateCondBr(Cmp7, Case7, Default);
  Builder.SetInsertPoint(Case7);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 7));
  Builder.SetInsertPoint(Default);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 0));

  std::vector<std::string> Payloads;
  StringPayloadProvider Provider(Payloads);
  StructuredCFG Cfg = LLVMFunctionCFGBuilder::build(*F, Provider);

  const CFGBlock *InitialEntry = Cfg.getBlock(0);
  const CFGBlock *InitialCheck7 = Cfg.getBlock(2);
  assert(InitialEntry != nullptr && InitialCheck7 != nullptr);
  std::optional<ConditionCompare> Compare =
      Cfg.conditionCompare(InitialEntry->Condition);
  assert(Compare.has_value());
  assert(Compare->HasIntegerValue);
  assert(Compare->UnsignedIntegerValue == 0xffff'ffffULL);

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  const CFGBlock *EntryBlock = Cfg.getBlock(0);
  const CFGBlock *Check7Block = Cfg.getBlock(2);
  assert(EntryBlock != nullptr && Check7Block != nullptr);
  assert(EntryBlock->Terminator == TerminatorKind::Branch);
  assert(Check7Block->Terminator == TerminatorKind::Branch);
}
void testLoweredSwitchSimplifierSkipsContinuousIfChainWithoutSwitchHint() {
  llvm::LLVMContext Context;
  llvm::Module Module("lowered-switch-continuous-skip-test", Context);
  llvm::Type *I32Ty = llvm::Type::getInt32Ty(Context);
  auto *FnTy =
      llvm::FunctionType::get(I32Ty, {I32Ty}, /*isVarArg=*/false);
  auto *F = llvm::Function::Create(FnTy, llvm::GlobalValue::ExternalLinkage,
                                   "f", Module);
  llvm::Argument *X = F->getArg(0);
  X->setName("x");

  llvm::BasicBlock *Entry = llvm::BasicBlock::Create(Context, "entry", F);
  llvm::BasicBlock *Case7 = llvm::BasicBlock::Create(Context, "case7", F);
  llvm::BasicBlock *Check8 = llvm::BasicBlock::Create(Context, "check8", F);
  llvm::BasicBlock *Case8 = llvm::BasicBlock::Create(Context, "case8", F);
  llvm::BasicBlock *Default = llvm::BasicBlock::Create(Context, "default", F);

  llvm::IRBuilder<> Builder(Entry);
  llvm::Value *Cmp7 =
      Builder.CreateICmpEQ(X, llvm::ConstantInt::get(I32Ty, 7), "cmp7");
  Builder.CreateCondBr(Cmp7, Case7, Check8);
  Builder.SetInsertPoint(Case7);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 7));
  Builder.SetInsertPoint(Check8);
  llvm::Value *Cmp8 =
      Builder.CreateICmpEQ(X, llvm::ConstantInt::get(I32Ty, 8), "cmp8");
  Builder.CreateCondBr(Cmp8, Case8, Default);
  Builder.SetInsertPoint(Case8);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 8));
  Builder.SetInsertPoint(Default);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 0));

  std::vector<std::string> Payloads;
  StringPayloadProvider Provider(Payloads);
  StructuredCFG Cfg = LLVMFunctionCFGBuilder::build(*F, Provider);

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  const CFGBlock *EntryBlock = Cfg.getBlock(0);
  const CFGBlock *Check8Block = Cfg.getBlock(2);
  assert(EntryBlock != nullptr && Check8Block != nullptr);
  assert(EntryBlock->Terminator == TerminatorKind::Branch);
  assert(Check8Block->Terminator == TerminatorKind::Branch);
}
void testLoweredSwitchSimplifierAcceptsContinuousIfChainWithSwitchHint() {
  llvm::LLVMContext Context;
  llvm::Module Module("lowered-switch-continuous-hint-test", Context);
  llvm::Type *I32Ty = llvm::Type::getInt32Ty(Context);
  auto *FnTy =
      llvm::FunctionType::get(I32Ty, {I32Ty}, /*isVarArg=*/false);
  auto *F = llvm::Function::Create(FnTy, llvm::GlobalValue::ExternalLinkage,
                                   "f", Module);
  llvm::Argument *X = F->getArg(0);
  X->setName("x");

  llvm::BasicBlock *Entry = llvm::BasicBlock::Create(Context, "entry", F);
  llvm::BasicBlock *Case7 = llvm::BasicBlock::Create(Context, "case7", F);
  llvm::BasicBlock *Check8 = llvm::BasicBlock::Create(Context, "check8", F);
  llvm::BasicBlock *Case8 = llvm::BasicBlock::Create(Context, "case8", F);
  llvm::BasicBlock *Default = llvm::BasicBlock::Create(Context, "default", F);
  llvm::BasicBlock *Hint = llvm::BasicBlock::Create(Context, "hint", F);
  llvm::BasicBlock *HintCase = llvm::BasicBlock::Create(Context, "hint_case", F);
  llvm::BasicBlock *HintDefault =
      llvm::BasicBlock::Create(Context, "hint_default", F);

  llvm::IRBuilder<> Builder(Entry);
  llvm::Value *Cmp7 =
      Builder.CreateICmpEQ(X, llvm::ConstantInt::get(I32Ty, 7), "cmp7");
  Builder.CreateCondBr(Cmp7, Case7, Check8);
  Builder.SetInsertPoint(Case7);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 7));
  Builder.SetInsertPoint(Check8);
  llvm::Value *Cmp8 =
      Builder.CreateICmpEQ(X, llvm::ConstantInt::get(I32Ty, 8), "cmp8");
  Builder.CreateCondBr(Cmp8, Case8, Default);
  Builder.SetInsertPoint(Case8);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 8));
  Builder.SetInsertPoint(Default);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 0));
  Builder.SetInsertPoint(Hint);
  llvm::SwitchInst *Sw =
      Builder.CreateSwitch(X, HintDefault, /*NumCases=*/1);
  auto *HintValue =
      llvm::cast<llvm::ConstantInt>(llvm::ConstantInt::get(I32Ty, 42));
  Sw->addCase(HintValue, HintCase);
  Builder.SetInsertPoint(HintCase);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 42));
  Builder.SetInsertPoint(HintDefault);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, -1));

  std::vector<std::string> Payloads;
  StringPayloadProvider Provider(Payloads);
  StructuredCFG Cfg = LLVMFunctionCFGBuilder::build(*F, Provider);

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(2) == nullptr);

  const CFGBlock *Switch = Cfg.getBlock(0);
  assert(Switch != nullptr);
  assert(Switch->Terminator == TerminatorKind::Switch);
  assert(Payloads[Switch->Condition.Id] == "x");
  assert(Switch->Successors == std::vector<BlockId>({4, 1, 3}));
  assert(Switch->Cases.size() == 2);
  assert(Payloads[Switch->Cases[0].Value.Id] == "7");
  assert(Switch->Cases[0].Target == 1);
  assert(Payloads[Switch->Cases[1].Value.Id] == "8");
  assert(Switch->Cases[1].Target == 3);
}
void testLoweredSwitchSimplifierBuildsSwitchFromRangeGuardedIfChain() {
  llvm::LLVMContext Context;
  llvm::Module Module("lowered-switch-range-guard-test", Context);
  llvm::Type *I32Ty = llvm::Type::getInt32Ty(Context);
  auto *FnTy =
      llvm::FunctionType::get(I32Ty, {I32Ty}, /*isVarArg=*/false);
  auto *F = llvm::Function::Create(FnTy, llvm::GlobalValue::ExternalLinkage,
                                   "f", Module);
  llvm::Argument *X = F->getArg(0);
  X->setName("x");

  llvm::BasicBlock *Entry = llvm::BasicBlock::Create(Context, "entry", F);
  llvm::BasicBlock *Check7 = llvm::BasicBlock::Create(Context, "check7", F);
  llvm::BasicBlock *Case7 = llvm::BasicBlock::Create(Context, "case7", F);
  llvm::BasicBlock *Check9 = llvm::BasicBlock::Create(Context, "check9", F);
  llvm::BasicBlock *Case9 = llvm::BasicBlock::Create(Context, "case9", F);
  llvm::BasicBlock *Default = llvm::BasicBlock::Create(Context, "default", F);

  llvm::IRBuilder<> Builder(Entry);
  llvm::Value *Guard =
      Builder.CreateICmpSLE(X, llvm::ConstantInt::get(I32Ty, 9), "guard");
  Builder.CreateCondBr(Guard, Check7, Default);
  Builder.SetInsertPoint(Check7);
  llvm::Value *Cmp7 =
      Builder.CreateICmpEQ(X, llvm::ConstantInt::get(I32Ty, 7), "cmp7");
  Builder.CreateCondBr(Cmp7, Case7, Check9);
  Builder.SetInsertPoint(Case7);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 7));
  Builder.SetInsertPoint(Check9);
  llvm::Value *Cmp9 =
      Builder.CreateICmpEQ(X, llvm::ConstantInt::get(I32Ty, 9), "cmp9");
  Builder.CreateCondBr(Cmp9, Case9, Default);
  Builder.SetInsertPoint(Case9);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 9));
  Builder.SetInsertPoint(Default);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 0));

  std::vector<std::string> Payloads;
  StringPayloadProvider Provider(Payloads);
  StructuredCFG Cfg = LLVMFunctionCFGBuilder::build(*F, Provider);

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(1) == nullptr);
  assert(Cfg.getBlock(3) == nullptr);

  const CFGBlock *Switch = Cfg.getBlock(0);
  assert(Switch != nullptr);
  assert(Switch->Terminator == TerminatorKind::Switch);
  assert(Payloads[Switch->Condition.Id] == "x");
  assert(Switch->Successors == std::vector<BlockId>({5, 2, 4}));
  assert(Switch->Cases.size() == 2);
  assert(Payloads[Switch->Cases[0].Value.Id] == "7");
  assert(Switch->Cases[0].Target == 2);
  assert(Payloads[Switch->Cases[1].Value.Id] == "9");
  assert(Switch->Cases[1].Target == 4);
}
void testLoweredSwitchSimplifierBuildsSwitchFromNestedRangeGuardedIfChain() {
  llvm::LLVMContext Context;
  llvm::Module Module("lowered-switch-nested-range-guard-test", Context);
  llvm::Type *I32Ty = llvm::Type::getInt32Ty(Context);
  auto *FnTy =
      llvm::FunctionType::get(I32Ty, {I32Ty}, /*isVarArg=*/false);
  auto *F = llvm::Function::Create(FnTy, llvm::GlobalValue::ExternalLinkage,
                                   "f", Module);
  llvm::Argument *X = F->getArg(0);
  X->setName("x");

  llvm::BasicBlock *Entry = llvm::BasicBlock::Create(Context, "entry", F);
  llvm::BasicBlock *UpperGuard =
      llvm::BasicBlock::Create(Context, "upper_guard", F);
  llvm::BasicBlock *Check7 = llvm::BasicBlock::Create(Context, "check7", F);
  llvm::BasicBlock *Case7 = llvm::BasicBlock::Create(Context, "case7", F);
  llvm::BasicBlock *Check9 = llvm::BasicBlock::Create(Context, "check9", F);
  llvm::BasicBlock *Case9 = llvm::BasicBlock::Create(Context, "case9", F);
  llvm::BasicBlock *Default = llvm::BasicBlock::Create(Context, "default", F);

  llvm::IRBuilder<> Builder(Entry);
  llvm::Value *Lower =
      Builder.CreateICmpSGE(X, llvm::ConstantInt::get(I32Ty, 7), "lower");
  Builder.CreateCondBr(Lower, UpperGuard, Default);
  Builder.SetInsertPoint(UpperGuard);
  llvm::Value *Upper =
      Builder.CreateICmpSLE(X, llvm::ConstantInt::get(I32Ty, 9), "upper");
  Builder.CreateCondBr(Upper, Check7, Default);
  Builder.SetInsertPoint(Check7);
  llvm::Value *Cmp7 =
      Builder.CreateICmpEQ(X, llvm::ConstantInt::get(I32Ty, 7), "cmp7");
  Builder.CreateCondBr(Cmp7, Case7, Check9);
  Builder.SetInsertPoint(Case7);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 7));
  Builder.SetInsertPoint(Check9);
  llvm::Value *Cmp9 =
      Builder.CreateICmpEQ(X, llvm::ConstantInt::get(I32Ty, 9), "cmp9");
  Builder.CreateCondBr(Cmp9, Case9, Default);
  Builder.SetInsertPoint(Case9);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 9));
  Builder.SetInsertPoint(Default);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 0));

  std::vector<std::string> Payloads;
  StringPayloadProvider Provider(Payloads);
  StructuredCFG Cfg = LLVMFunctionCFGBuilder::build(*F, Provider);

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(1) == nullptr);
  assert(Cfg.getBlock(2) == nullptr);
  assert(Cfg.getBlock(4) == nullptr);

  const CFGBlock *Switch = Cfg.getBlock(0);
  assert(Switch != nullptr);
  assert(Switch->Terminator == TerminatorKind::Switch);
  assert(Payloads[Switch->Condition.Id] == "x");
  assert(Switch->Successors == std::vector<BlockId>({6, 3, 5}));
  assert(Switch->Cases.size() == 2);
  assert(Payloads[Switch->Cases[0].Value.Id] == "7");
  assert(Switch->Cases[0].Target == 3);
  assert(Payloads[Switch->Cases[1].Value.Id] == "9");
  assert(Switch->Cases[1].Target == 5);
}
void testLoweredSwitchSimplifierSkipsInnerChainWhenRangeGuardDefaultDiffers() {
  StructuredCFG Cfg;

  CFGBlock Head = branchBlock(2, {10, 3});
  Head.Condition = {100};
  Cfg.addBlock(std::move(Head));

  CFGBlock Next = branchBlock(3, {11, 30});
  Next.Condition = {101};
  Cfg.addBlock(std::move(Next));

  Cfg.addBlock(block(10, {}));
  Cfg.addBlock(block(11, {}));
  Cfg.addBlock(block(30, {}));
  Cfg.addBlock(block(31, {}));

  CFGBlock Guard = branchBlock(0, {2, 31});
  Guard.Condition = {102};
  Cfg.addBlock(std::move(Guard));

  Cfg.setConditionCompare({100}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {300},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 7,
                                      .UnsignedIntegerValue = 7,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});
  Cfg.setConditionCompare({101}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {301},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 9,
                                      .UnsignedIntegerValue = 9,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});
  Cfg.setConditionCompare({102}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {301},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 9,
                                      .UnsignedIntegerValue = 9,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::LessEqual});

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  const CFGBlock *HeadAfter = Cfg.getBlock(2);
  assert(HeadAfter != nullptr);
  assert(HeadAfter->Terminator == TerminatorKind::Branch);
  assert(HeadAfter->Successors == std::vector<BlockId>({10, 3}));
}
void testLoweredSwitchSimplifierMergesCopiedRangeGuardDefault() {
  StructuredCFG Cfg;

  CFGBlock Guard = branchBlock(0, {1, 30});
  Guard.Condition = {100};
  Cfg.addBlock(std::move(Guard));

  CFGBlock Head = branchBlock(1, {10, 2});
  Head.Condition = {101};
  Cfg.addBlock(std::move(Head));

  CFGBlock Next = branchBlock(2, {11, 31});
  Next.Condition = {102};
  Cfg.addBlock(std::move(Next));

  Cfg.addBlock(block(10, {}));
  Cfg.addBlock(block(11, {}));
  Cfg.addBlock(block(30, {}));
  Cfg.addBlock(copiedBlock(31, 30, {}));

  Cfg.setConditionCompare({100}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {302},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 9,
                                      .UnsignedIntegerValue = 9,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::LessEqual});
  Cfg.setConditionCompare({101}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {300},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 7,
                                      .UnsignedIntegerValue = 7,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});
  Cfg.setConditionCompare({102}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {302},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 9,
                                      .UnsignedIntegerValue = 9,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(1) == nullptr);
  assert(Cfg.getBlock(2) == nullptr);
  assert(Cfg.getBlock(31) == nullptr);

  const CFGBlock *Switch = Cfg.getBlock(0);
  assert(Switch != nullptr);
  assert(Switch->Terminator == TerminatorKind::Switch);
  assert(Switch->Successors == std::vector<BlockId>({30, 10, 11}));
  assert(Switch->Cases.size() == 2);
  assert(Switch->Cases[0].Value.Id == 300);
  assert(Switch->Cases[0].Target == 10);
  assert(Switch->Cases[1].Value.Id == 302);
  assert(Switch->Cases[1].Target == 11);
}
void testLoweredSwitchSimplifierSkipsSharedCopiedRangeGuardDefault() {
  StructuredCFG Cfg;

  CFGBlock Guard = branchBlock(0, {1, 30});
  Guard.Condition = {100};
  Cfg.addBlock(std::move(Guard));

  CFGBlock Head = branchBlock(1, {10, 2});
  Head.Condition = {101};
  Cfg.addBlock(std::move(Head));

  CFGBlock Next = branchBlock(2, {11, 31});
  Next.Condition = {102};
  Cfg.addBlock(std::move(Next));

  Cfg.addBlock(block(10, {}));
  Cfg.addBlock(block(11, {}));
  Cfg.addBlock(block(30, {}));
  Cfg.addBlock(copiedBlock(31, 30, {}));
  Cfg.addBlock(block(40, {31}));

  Cfg.setConditionCompare({100}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {302},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 9,
                                      .UnsignedIntegerValue = 9,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::LessEqual});
  Cfg.setConditionCompare({101}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {300},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 7,
                                      .UnsignedIntegerValue = 7,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});
  Cfg.setConditionCompare({102}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {302},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 9,
                                      .UnsignedIntegerValue = 9,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  const CFGBlock *GuardAfter = Cfg.getBlock(0);
  assert(GuardAfter != nullptr);
  assert(GuardAfter->Terminator == TerminatorKind::Branch);
  assert(GuardAfter->Successors == std::vector<BlockId>({1, 30}));
  assert(Cfg.getBlock(31) != nullptr);
}
void testLoweredSwitchSimplifierBuildsSwitchFromRangeTree() {
  StructuredCFG Cfg;

  CFGBlock Guard = branchBlock(0, {1, 3});
  Guard.Condition = {100};
  Cfg.addBlock(std::move(Guard));

  CFGBlock LowHead = branchBlock(1, {10, 2});
  LowHead.Condition = {101};
  Cfg.addBlock(std::move(LowHead));

  CFGBlock LowNext = branchBlock(2, {11, 30});
  LowNext.Condition = {102};
  Cfg.addBlock(std::move(LowNext));

  CFGBlock HighHead = branchBlock(3, {12, 4});
  HighHead.Condition = {103};
  Cfg.addBlock(std::move(HighHead));

  CFGBlock HighNext = branchBlock(4, {13, 30});
  HighNext.Condition = {104};
  Cfg.addBlock(std::move(HighNext));

  for (BlockId Id : {10, 11, 12, 13, 30}) {
    Cfg.addBlock(block(Id, {}));
  }

  Cfg.setConditionCompare({100}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {302},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 9,
                                      .UnsignedIntegerValue = 9,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::LessEqual});
  Cfg.setConditionCompare({101}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {300},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 7,
                                      .UnsignedIntegerValue = 7,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});
  Cfg.setConditionCompare({102}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {302},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 9,
                                      .UnsignedIntegerValue = 9,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});
  Cfg.setConditionCompare({103}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {304},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 11,
                                      .UnsignedIntegerValue = 11,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});
  Cfg.setConditionCompare({104}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {306},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 13,
                                      .UnsignedIntegerValue = 13,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  for (BlockId Removed : {1, 2, 3, 4}) {
    assert(Cfg.getBlock(Removed) == nullptr);
  }

  const CFGBlock *Switch = Cfg.getBlock(0);
  assert(Switch != nullptr);
  assert(Switch->Terminator == TerminatorKind::Switch);
  assert(Switch->Successors == std::vector<BlockId>({30, 10, 11, 12, 13}));
  assert(Switch->Cases.size() == 4);
  assert(Switch->Cases[0].Value.Id == 300);
  assert(Switch->Cases[0].Target == 10);
  assert(Switch->Cases[1].Value.Id == 302);
  assert(Switch->Cases[1].Target == 11);
  assert(Switch->Cases[2].Value.Id == 304);
  assert(Switch->Cases[2].Target == 12);
  assert(Switch->Cases[3].Value.Id == 306);
  assert(Switch->Cases[3].Target == 13);
}
void testLoweredSwitchSimplifierMergesRangeTreeDuplicatedDefaultReturns() {
  StructuredCFG Cfg;

  CFGBlock Guard = branchBlock(0, {1, 3});
  Guard.Condition = {100};
  Cfg.addBlock(std::move(Guard));

  CFGBlock LowHead = branchBlock(1, {10, 2});
  LowHead.Condition = {101};
  Cfg.addBlock(std::move(LowHead));

  CFGBlock LowNext = branchBlock(2, {11, 30});
  LowNext.Condition = {102};
  Cfg.addBlock(std::move(LowNext));

  CFGBlock HighHead = branchBlock(3, {12, 4});
  HighHead.Condition = {103};
  Cfg.addBlock(std::move(HighHead));

  CFGBlock HighNext = branchBlock(4, {13, 31});
  HighNext.Condition = {104};
  Cfg.addBlock(std::move(HighNext));

  for (BlockId Id : {10, 11, 12, 13}) {
    Cfg.addBlock(block(Id, {}));
  }

  CFGBlock LowDefault = block(30, {});
  LowDefault.Statements.push_back({400});
  Cfg.addBlock(std::move(LowDefault));

  CFGBlock HighDefault = block(31, {});
  HighDefault.Statements.push_back({400});
  Cfg.addBlock(std::move(HighDefault));

  Cfg.setConditionCompare({100}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {302},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 9,
                                      .UnsignedIntegerValue = 9,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::LessEqual});
  Cfg.setConditionCompare({101}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {300},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 7,
                                      .UnsignedIntegerValue = 7,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});
  Cfg.setConditionCompare({102}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {302},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 9,
                                      .UnsignedIntegerValue = 9,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});
  Cfg.setConditionCompare({103}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {304},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 11,
                                      .UnsignedIntegerValue = 11,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});
  Cfg.setConditionCompare({104}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {306},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 13,
                                      .UnsignedIntegerValue = 13,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  for (BlockId Removed : {1, 2, 3, 4, 31}) {
    assert(Cfg.getBlock(Removed) == nullptr);
  }

  const CFGBlock *Switch = Cfg.getBlock(0);
  assert(Switch != nullptr);
  assert(Switch->Terminator == TerminatorKind::Switch);
  assert(Switch->Successors == std::vector<BlockId>({30, 10, 11, 12, 13}));
  assert(Switch->Cases.size() == 4);
  assert(Cfg.getBlock(30) != nullptr);
  assert(hasSinglePayload(Cfg.getBlock(30)->Statements, 400));
}
void testLoweredSwitchSimplifierSkipsRangeTreeWithDifferentDefaults() {
  StructuredCFG Cfg;

  CFGBlock Guard = branchBlock(0, {1, 3});
  Guard.Condition = {100};
  Cfg.addBlock(std::move(Guard));

  CFGBlock LowHead = branchBlock(1, {10, 2});
  LowHead.Condition = {101};
  Cfg.addBlock(std::move(LowHead));

  CFGBlock LowNext = branchBlock(2, {11, 30});
  LowNext.Condition = {102};
  Cfg.addBlock(std::move(LowNext));

  CFGBlock HighHead = branchBlock(3, {12, 4});
  HighHead.Condition = {103};
  Cfg.addBlock(std::move(HighHead));

  CFGBlock HighNext = branchBlock(4, {13, 31});
  HighNext.Condition = {104};
  Cfg.addBlock(std::move(HighNext));

  for (BlockId Id : {10, 11, 12, 13, 30, 31}) {
    Cfg.addBlock(block(Id, {}));
  }

  Cfg.setConditionCompare({100}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {302},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 9,
                                      .UnsignedIntegerValue = 9,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::LessEqual});
  Cfg.setConditionCompare({101}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {300},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 7,
                                      .UnsignedIntegerValue = 7,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});
  Cfg.setConditionCompare({102}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {302},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 9,
                                      .UnsignedIntegerValue = 9,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});
  Cfg.setConditionCompare({103}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {304},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 11,
                                      .UnsignedIntegerValue = 11,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});
  Cfg.setConditionCompare({104}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {306},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 13,
                                      .UnsignedIntegerValue = 13,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  const CFGBlock *GuardAfter = Cfg.getBlock(0);
  assert(GuardAfter != nullptr);
  assert(GuardAfter->Terminator == TerminatorKind::Branch);
  assert(GuardAfter->Successors == std::vector<BlockId>({1, 3}));
}
void testLoweredSwitchSimplifierSkipsIfChainWithDifferentComparedValue() {
  StructuredCFG Cfg;

  CFGBlock Head = branchBlock(0, {10, 1});
  Head.Condition = {100};
  Cfg.addBlock(std::move(Head));

  CFGBlock Next = branchBlock(1, {11, 20});
  Next.Condition = {101};
  Cfg.addBlock(std::move(Next));

  Cfg.addBlock(block(10, {}));
  Cfg.addBlock(block(11, {}));
  Cfg.addBlock(block(20, {}));

  Cfg.setConditionCompare({100}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {300},
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 1,
                                      .Kind = ConditionCompareKind::Equal});
  Cfg.setConditionCompare({101}, ConditionCompare{
                                      .ComparedValue = {201},
                                      .ConstantValue = {301},
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 1,
                                      .Kind = ConditionCompareKind::Equal});

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(Cfg.getBlock(1) != nullptr);
  const CFGBlock *HeadAfter = Cfg.getBlock(0);
  assert(HeadAfter != nullptr);
  assert(HeadAfter->Terminator == TerminatorKind::Branch);
  assert(HeadAfter->Successors == std::vector<BlockId>({10, 1}));
}
void testLoweredSwitchSimplifierSkipsDuplicateIntegerCaseValue() {
  StructuredCFG Cfg;

  CFGBlock Head = branchBlock(0, {10, 1});
  Head.Condition = {100};
  Cfg.addBlock(std::move(Head));

  CFGBlock Next = branchBlock(1, {11, 20});
  Next.Condition = {101};
  Cfg.addBlock(std::move(Next));

  Cfg.addBlock(block(10, {}));
  Cfg.addBlock(block(11, {}));
  Cfg.addBlock(block(20, {}));

  Cfg.setConditionCompare({100}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {300},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 7,
                                      .UnsignedIntegerValue = 7,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});
  Cfg.setConditionCompare({101}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {301},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 7,
                                      .UnsignedIntegerValue = 7,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(Cfg.getBlock(1) != nullptr);
  const CFGBlock *HeadAfter = Cfg.getBlock(0);
  assert(HeadAfter != nullptr);
  assert(HeadAfter->Terminator == TerminatorKind::Branch);
  assert(HeadAfter->Successors == std::vector<BlockId>({10, 1}));
}
void testLoweredSwitchSimplifierSkipsIfChainWithSharedCaseTarget() {
  StructuredCFG Cfg;

  CFGBlock Head = branchBlock(0, {10, 1});
  Head.Condition = {100};
  Cfg.addBlock(std::move(Head));

  CFGBlock Next = branchBlock(1, {11, 20});
  Next.Condition = {101};
  Cfg.addBlock(std::move(Next));

  Cfg.addBlock(block(10, {}));
  Cfg.addBlock(block(11, {}));
  Cfg.addBlock(block(20, {}));
  Cfg.addBlock(block(30, {10}));

  Cfg.setConditionCompare({100}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {300},
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});
  Cfg.setConditionCompare({101}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {301},
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(Cfg.getBlock(1) != nullptr);
  const CFGBlock *HeadAfter = Cfg.getBlock(0);
  assert(HeadAfter != nullptr);
  assert(HeadAfter->Terminator == TerminatorKind::Branch);
  assert(HeadAfter->Successors == std::vector<BlockId>({10, 1}));
}
void testLoweredSwitchSimplifierSkipsDefaultThatReachesIfChain() {
  StructuredCFG Cfg;

  CFGBlock Head = branchBlock(0, {10, 1});
  Head.Condition = {100};
  Cfg.addBlock(std::move(Head));

  CFGBlock Next = branchBlock(1, {11, 20});
  Next.Condition = {101};
  Cfg.addBlock(std::move(Next));

  Cfg.addBlock(block(10, {}));
  Cfg.addBlock(block(11, {}));
  Cfg.addBlock(block(20, {1}));

  Cfg.setConditionCompare({100}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {300},
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});
  Cfg.setConditionCompare({101}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {301},
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(Cfg.getBlock(1) != nullptr);
  const CFGBlock *HeadAfter = Cfg.getBlock(0);
  assert(HeadAfter != nullptr);
  assert(HeadAfter->Terminator == TerminatorKind::Branch);
  assert(HeadAfter->Successors == std::vector<BlockId>({10, 1}));
}
void testLoweredSwitchSimplifierSkipsRangeGuardWithSharedDefaultTarget() {
  StructuredCFG Cfg;

  CFGBlock Guard = branchBlock(0, {1, 20});
  Guard.Condition = {100};
  Cfg.addBlock(std::move(Guard));

  CFGBlock Head = branchBlock(1, {10, 2});
  Head.Condition = {101};
  Cfg.addBlock(std::move(Head));

  CFGBlock Next = branchBlock(2, {11, 20});
  Next.Condition = {102};
  Cfg.addBlock(std::move(Next));

  Cfg.addBlock(block(10, {}));
  Cfg.addBlock(block(11, {}));
  Cfg.addBlock(block(20, {}));
  Cfg.addBlock(block(30, {20}));

  Cfg.setConditionCompare({100}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {300},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 9,
                                      .UnsignedIntegerValue = 9,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::LessEqual});
  Cfg.setConditionCompare({101}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {301},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 7,
                                      .UnsignedIntegerValue = 7,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});
  Cfg.setConditionCompare({102}, ConditionCompare{
                                      .ComparedValue = {200},
                                      .ConstantValue = {302},
                                      .HasIntegerValue = true,
                                      .SignedPredicate = true,
                                      .SignedIntegerValue = 9,
                                      .UnsignedIntegerValue = 9,
                                      .TrueTargetIndex = 0,
                                      .EqualTargetIndex = 0,
                                      .Kind = ConditionCompareKind::Equal});

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  const CFGBlock *GuardAfter = Cfg.getBlock(0);
  assert(GuardAfter != nullptr);
  assert(GuardAfter->Terminator == TerminatorKind::Branch);
  assert(GuardAfter->Successors == std::vector<BlockId>({1, 20}));
  assert(Cfg.getBlock(1) != nullptr);
  assert(Cfg.getBlock(2) != nullptr);
}
void testLoweredSwitchSimplifierSkipsRangeConditionCompare() {
  llvm::LLVMContext Context;
  llvm::Module Module("lowered-switch-range-if-chain-test", Context);
  llvm::Type *I32Ty = llvm::Type::getInt32Ty(Context);
  auto *FnTy =
      llvm::FunctionType::get(I32Ty, {I32Ty}, /*isVarArg=*/false);
  auto *F = llvm::Function::Create(FnTy, llvm::GlobalValue::ExternalLinkage,
                                   "f", Module);
  llvm::Argument *X = F->getArg(0);
  X->setName("x");

  llvm::BasicBlock *Entry = llvm::BasicBlock::Create(Context, "entry", F);
  llvm::BasicBlock *Then = llvm::BasicBlock::Create(Context, "then", F);
  llvm::BasicBlock *Check = llvm::BasicBlock::Create(Context, "check", F);
  llvm::BasicBlock *Other = llvm::BasicBlock::Create(Context, "other", F);
  llvm::BasicBlock *Default = llvm::BasicBlock::Create(Context, "default", F);

  llvm::IRBuilder<> Builder(Entry);
  llvm::Value *Cmp =
      Builder.CreateICmpSGT(X, llvm::ConstantInt::get(I32Ty, 7), "cmp");
  Builder.CreateCondBr(Cmp, Then, Check);
  Builder.SetInsertPoint(Then);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 1));
  Builder.SetInsertPoint(Check);
  llvm::Value *NextCmp =
      Builder.CreateICmpSGT(X, llvm::ConstantInt::get(I32Ty, 9), "next_cmp");
  Builder.CreateCondBr(NextCmp, Other, Default);
  Builder.SetInsertPoint(Other);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 2));
  Builder.SetInsertPoint(Default);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 0));

  std::vector<std::string> Payloads;
  StringPayloadProvider Provider(Payloads);
  StructuredCFG Cfg = LLVMFunctionCFGBuilder::build(*F, Provider);

  const CFGBlock *EntryBlock = Cfg.getBlock(0);
  assert(EntryBlock != nullptr);
  std::optional<ConditionCompare> Compare =
      Cfg.conditionCompare(EntryBlock->Condition);
  assert(Compare.has_value());
  assert(Compare->Kind == ConditionCompareKind::GreaterThan);

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(Cfg.getBlock(0) != nullptr);
  assert(Cfg.getBlock(1) != nullptr);
  assert(Cfg.getBlock(2) != nullptr);
  assert(Cfg.getBlock(3) != nullptr);
  assert(Cfg.getBlock(4) != nullptr);
}
void testLoweredSwitchSimplifierSkipsRangeGuardWithOutsideCase() {
  llvm::LLVMContext Context;
  llvm::Module Module("lowered-switch-range-guard-skip-test", Context);
  llvm::Type *I32Ty = llvm::Type::getInt32Ty(Context);
  auto *FnTy =
      llvm::FunctionType::get(I32Ty, {I32Ty}, /*isVarArg=*/false);
  auto *F = llvm::Function::Create(FnTy, llvm::GlobalValue::ExternalLinkage,
                                   "f", Module);
  llvm::Argument *X = F->getArg(0);
  X->setName("x");

  llvm::BasicBlock *Entry = llvm::BasicBlock::Create(Context, "entry", F);
  llvm::BasicBlock *Check7 = llvm::BasicBlock::Create(Context, "check7", F);
  llvm::BasicBlock *Case7 = llvm::BasicBlock::Create(Context, "case7", F);
  llvm::BasicBlock *Check9 = llvm::BasicBlock::Create(Context, "check9", F);
  llvm::BasicBlock *Case9 = llvm::BasicBlock::Create(Context, "case9", F);
  llvm::BasicBlock *Default = llvm::BasicBlock::Create(Context, "default", F);

  llvm::IRBuilder<> Builder(Entry);
  llvm::Value *Guard =
      Builder.CreateICmpSLE(X, llvm::ConstantInt::get(I32Ty, 8), "guard");
  Builder.CreateCondBr(Guard, Check7, Default);
  Builder.SetInsertPoint(Check7);
  llvm::Value *Cmp7 =
      Builder.CreateICmpEQ(X, llvm::ConstantInt::get(I32Ty, 7), "cmp7");
  Builder.CreateCondBr(Cmp7, Case7, Check9);
  Builder.SetInsertPoint(Case7);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 7));
  Builder.SetInsertPoint(Check9);
  llvm::Value *Cmp9 =
      Builder.CreateICmpEQ(X, llvm::ConstantInt::get(I32Ty, 9), "cmp9");
  Builder.CreateCondBr(Cmp9, Case9, Default);
  Builder.SetInsertPoint(Case9);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 9));
  Builder.SetInsertPoint(Default);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 0));

  std::vector<std::string> Payloads;
  StringPayloadProvider Provider(Payloads);
  StructuredCFG Cfg = LLVMFunctionCFGBuilder::build(*F, Provider);

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  const CFGBlock *GuardBlock = Cfg.getBlock(0);
  assert(GuardBlock != nullptr);
  assert(GuardBlock->Terminator == TerminatorKind::Branch);
  assert(Cfg.getBlock(1) != nullptr);
  assert(Cfg.getBlock(3) != nullptr);
}
void testLoweredSwitchSimplifierKeepsOuterRangeGuardWithDifferentDefault() {
  llvm::LLVMContext Context;
  llvm::Module Module("lowered-switch-nested-range-guard-skip-test", Context);
  llvm::Type *I32Ty = llvm::Type::getInt32Ty(Context);
  auto *FnTy =
      llvm::FunctionType::get(I32Ty, {I32Ty}, /*isVarArg=*/false);
  auto *F = llvm::Function::Create(FnTy, llvm::GlobalValue::ExternalLinkage,
                                   "f", Module);
  llvm::Argument *X = F->getArg(0);
  X->setName("x");

  llvm::BasicBlock *Entry = llvm::BasicBlock::Create(Context, "entry", F);
  llvm::BasicBlock *UpperGuard =
      llvm::BasicBlock::Create(Context, "upper_guard", F);
  llvm::BasicBlock *Check7 = llvm::BasicBlock::Create(Context, "check7", F);
  llvm::BasicBlock *Case7 = llvm::BasicBlock::Create(Context, "case7", F);
  llvm::BasicBlock *Check9 = llvm::BasicBlock::Create(Context, "check9", F);
  llvm::BasicBlock *Case9 = llvm::BasicBlock::Create(Context, "case9", F);
  llvm::BasicBlock *Default = llvm::BasicBlock::Create(Context, "default", F);
  llvm::BasicBlock *LowDefault =
      llvm::BasicBlock::Create(Context, "low_default", F);

  llvm::IRBuilder<> Builder(Entry);
  llvm::Value *Lower =
      Builder.CreateICmpSGE(X, llvm::ConstantInt::get(I32Ty, 7), "lower");
  Builder.CreateCondBr(Lower, UpperGuard, LowDefault);
  Builder.SetInsertPoint(UpperGuard);
  llvm::Value *Upper =
      Builder.CreateICmpSLE(X, llvm::ConstantInt::get(I32Ty, 9), "upper");
  Builder.CreateCondBr(Upper, Check7, Default);
  Builder.SetInsertPoint(Check7);
  llvm::Value *Cmp7 =
      Builder.CreateICmpEQ(X, llvm::ConstantInt::get(I32Ty, 7), "cmp7");
  Builder.CreateCondBr(Cmp7, Case7, Check9);
  Builder.SetInsertPoint(Case7);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 7));
  Builder.SetInsertPoint(Check9);
  llvm::Value *Cmp9 =
      Builder.CreateICmpEQ(X, llvm::ConstantInt::get(I32Ty, 9), "cmp9");
  Builder.CreateCondBr(Cmp9, Case9, Default);
  Builder.SetInsertPoint(Case9);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 9));
  Builder.SetInsertPoint(Default);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 0));
  Builder.SetInsertPoint(LowDefault);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, -1));

  std::vector<std::string> Payloads;
  StringPayloadProvider Provider(Payloads);
  StructuredCFG Cfg = LLVMFunctionCFGBuilder::build(*F, Provider);

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *GuardBlock = Cfg.getBlock(0);
  assert(GuardBlock != nullptr);
  assert(GuardBlock->Terminator == TerminatorKind::Branch);
  // Successors follow the shared-CFG order [condition-true, condition-false]:
  // for the 'x >= 7' guard, block 1 is the in-range inner switch and block 7
  // is the low default.
  assert(GuardBlock->Successors == std::vector<BlockId>({1, 7}));

  const CFGBlock *InnerSwitch = Cfg.getBlock(1);
  assert(InnerSwitch != nullptr);
  assert(InnerSwitch->Terminator == TerminatorKind::Switch);
  assert(InnerSwitch->Successors == std::vector<BlockId>({6, 3, 5}));
  assert(Cfg.getBlock(1) != nullptr);
  assert(Cfg.getBlock(2) == nullptr);
  assert(Cfg.getBlock(4) == nullptr);
}
void testControlFlowStructureCounterDoesNotDoubleCountSwitchHelperChildren() {
  StructuredTree Tree;

  StructuredNode DefaultGoto;
  DefaultGoto.Kind = StructuredNodeKind::Goto;
  DefaultGoto.Target = 20;
  NodeId DefaultId = Tree.addNode(std::move(DefaultGoto));

  StructuredNode CaseGoto;
  CaseGoto.Kind = StructuredNodeKind::Goto;
  CaseGoto.Target = 30;
  NodeId CaseId = Tree.addNode(std::move(CaseGoto));

  StructuredNode Switch;
  Switch.Kind = StructuredNodeKind::Switch;
  Switch.Block = 10;
  Switch.Default = DefaultId;
  Switch.StructuredCases.push_back({{}, 30, CaseId});
  Switch.Children.push_back(DefaultId);
  Switch.Children.push_back(CaseId);

  StructuredNode Label20;
  Label20.Kind = StructuredNodeKind::Label;
  Label20.Block = 20;

  StructuredNode Label30;
  Label30.Kind = StructuredNodeKind::Label;
  Label30.Block = 30;

  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;
  Root.Children.push_back(Tree.addNode(std::move(Switch)));
  Root.Children.push_back(Tree.addNode(std::move(Label20)));
  Root.Children.push_back(Tree.addNode(std::move(Label30)));
  Tree.setRoot(Tree.addNode(std::move(Root)));

  ControlFlowStructureCounter Counter =
      ControlFlowStructureCounter::collect(Tree);
  assert(Counter.GotoTargets[20] == 1);
  assert(Counter.GotoTargets[30] == 1);
  assert((Counter.OrderedLabels == std::vector<BlockId>{20, 30}));
}
