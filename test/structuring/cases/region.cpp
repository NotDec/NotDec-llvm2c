// 区域识别与简化（RegionIdentifier、RegionSimplifier、RecursiveStructurer）
//
// 用例来自原 structuring_analysis_test.cpp；夹具在
// structuring_analysis_test_helpers.h，调用顺序在 main 里保持原样。

#include "structuring_analysis_test_helpers.h"

#include <set>

void testMutableRegionGraphCheckpointRestoresMutations() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(block(2, {}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 2;
  Root.Blocks = {0, 1, 2};

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  std::size_t Checkpoint = Graph.checkpoint();
  Graph.virtualizeEdge(Graph.getNodeForBlock(0), Graph.getNodeForBlock(1),
                       VirtualEdgeKind::Goto);
  Graph.collapseNodes({Graph.getNodeForBlock(1), Graph.getNodeForBlock(2)}, 1,
                      42);
  assert(Graph.virtualEdges().size() == 1);
  assert(Graph.activeNodes().size() == 2);
  const MutableRegionNode *Collapsed = Graph.getNode(Graph.getNodeForBlock(1));
  assert(Collapsed != nullptr);
  assert(Collapsed->SourceNodes ==
         std::vector<OverlayNodeKey>({OverlayNodeKey::block(1),
                                      OverlayNodeKey::block(2)}));

  Graph.rollback(Checkpoint);
  Graph.commit(Checkpoint);
  assert(Graph.virtualEdges().empty());
  assert(Graph.activeNodes().size() == 3);
  assert(Graph.hasEdge(Graph.getNodeForBlock(0), Graph.getNodeForBlock(1)));
}
void testDuplicationReverterSkipsCommonTailWhenRegionIsNotLinear() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));

  CFGBlock Left = block(1, {5});
  Left.Statements.push_back({101});
  Left.Statements.push_back({201});
  Cfg.addBlock(std::move(Left));

  Cfg.addBlock(block(2, {3}));

  CFGBlock Right = branchBlock(3, {5, 1});
  Right.Statements.push_back({102});
  Right.Statements.push_back({201});
  Cfg.addBlock(std::move(Right));

  Cfg.addBlock(block(5, {}));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 1}});

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(Cfg.getBlock(1)->Successors == std::vector<BlockId>{5});
  assert(Cfg.getBlock(3)->Terminator == TerminatorKind::Branch);
  assert(Cfg.getBlock(3)->Successors == std::vector<BlockId>({5, 1}));
}
void testDuplicationReverterMergesGotoRelatedLinearRegionTail() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));

  CFGBlock Left0 = block(1, {4});
  Left0.Statements.push_back({101});
  Cfg.addBlock(std::move(Left0));

  CFGBlock Left1 = block(4, {5});
  Left1.Statements.push_back({201});
  Left1.Statements.push_back({301});
  Cfg.addBlock(std::move(Left1));

  CFGBlock Left2 = block(5, {8});
  Left2.Statements.push_back({401});
  Cfg.addBlock(std::move(Left2));

  Cfg.addBlock(block(2, {3}));

  CFGBlock Right0 = block(3, {6});
  Right0.CreatedBy = CFGBlockCreator::StructuredCFG;
  Right0.Statements.push_back({102});
  Cfg.addBlock(std::move(Right0));

  CFGBlock Right1 = block(6, {7});
  Right1.CreatedBy = CFGBlockCreator::StructuredCFG;
  Right1.Statements.push_back({201});
  Right1.Statements.push_back({301});
  Cfg.addBlock(std::move(Right1));

  CFGBlock Right2 = block(7, {8});
  Right2.CreatedBy = CFGBlockCreator::StructuredCFG;
  Right2.Statements.push_back({401});
  Cfg.addBlock(std::move(Right2));

  Cfg.addBlock(block(8, {}));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 1}});

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);

  const CFGBlock *Left0After = Cfg.getBlock(1);
  const CFGBlock *Left1After = Cfg.getBlock(4);
  const CFGBlock *Right0After = Cfg.getBlock(3);
  assert(Left0After != nullptr);
  assert(Left1After != nullptr);
  assert(Right0After != nullptr);
  assert(hasSinglePayload(Left0After->Statements, 101));
  assert(hasSinglePayload(Right0After->Statements, 102));
  assert(Left1After->Statements.size() == 2);
  assert(Left1After->Statements[0].Id == 201);
  assert(Left1After->Statements[1].Id == 301);
  assert(Left1After->Successors == std::vector<BlockId>{5});
  assert(Cfg.getBlock(3)->Successors == std::vector<BlockId>{4});
  assert(Cfg.getBlock(6) == nullptr);
  assert(Cfg.getBlock(7) == nullptr);
  assert(Cfg.getBlock(5) != nullptr);
  assert(Cfg.getBlock(5)->Successors == std::vector<BlockId>{8});
}
void testDuplicationReverterMergesGotoRelatedLinearRegionTailWithCopiedPrefix() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));

  CFGBlock Left0 = block(1, {4});
  Left0.Statements.push_back({101});
  Cfg.addBlock(std::move(Left0));

  CFGBlock Left1 = block(4, {5});
  Left1.Statements.push_back({201});
  Left1.Statements.push_back({301});
  Cfg.addBlock(std::move(Left1));

  CFGBlock Left2 = block(5, {8});
  Left2.Statements.push_back({401});
  Cfg.addBlock(std::move(Left2));

  Cfg.addBlock(block(8, {}));

  std::optional<DuplicatedRegion> CopyRegion =
      Cfg.duplicateRegion(std::vector<BlockId>{1, 4, 5});
  assert(CopyRegion.has_value());
  for (const auto &[_, Copy] : CopyRegion->Blocks) {
    assert(Cfg.materializeBlockBody(Copy));
  }

  BlockId CopyHead = CopyRegion->copyOf(1);
  BlockId CopyTail = CopyRegion->copyOf(5);
  assert(CopyHead != InvalidBlockId && CopyTail != InvalidBlockId);
  CFGBlock *CopyHeadBlock = Cfg.getBlock(CopyHead);
  assert(CopyHeadBlock != nullptr && !CopyHeadBlock->Statements.empty());
  CopyHeadBlock->Statements.front() = PayloadRef{102};

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 1}});

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);

  const CFGBlock *LeftHead = Cfg.getBlock(1);
  const CFGBlock *LeftMid = Cfg.getBlock(4);
  const CFGBlock *LeftTail = Cfg.getBlock(5);
  const CFGBlock *CopyHeadAfter = Cfg.getBlock(CopyHead);
  assert(LeftHead != nullptr && LeftMid != nullptr && LeftTail != nullptr);
  assert(CopyHeadAfter != nullptr);
  assert(LeftHead->Statements.size() == 1);
  assert(hasSinglePayload(LeftHead->Statements, 101));
  assert(hasSinglePayload(CopyHeadAfter->Statements, 102));
  assert(LeftHead->Successors == std::vector<BlockId>{4});
  assert(CopyHeadAfter->Successors == std::vector<BlockId>{4});
  assert(Cfg.getBlock(CopyRegion->copyOf(4)) == nullptr);
  assert(Cfg.getBlock(CopyTail) == nullptr);
}
void testReturnDuplicatorLowSkipsLargeReturnRegion() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));

  CFGBlock Head = block(2, {3});
  Head.Statements.push_back({20});
  Head.Statements.push_back({21});
  Cfg.addBlock(std::move(Head));

  CFGBlock Tail = block(3, {4});
  Tail.Statements.push_back({30});
  Tail.Statements.push_back({31});
  Cfg.addBlock(std::move(Tail));

  CFGBlock Ret = block(4, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({40});
  Cfg.addBlock(std::move(Ret));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 2}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions(),
                               /*MaxFunctionBlocks=*/500,
                               /*MaxDuplicatedStatements=*/4);
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(Cfg.getBlock(0)->Successors == std::vector<BlockId>{2});
  assert(Cfg.getBlock(1)->Successors == std::vector<BlockId>{2});
  assert(Cfg.getBlock(2) != nullptr);
  assert(Cfg.getBlock(3) != nullptr);
  assert(Cfg.getBlock(4) != nullptr);
}
void testReturnDuplicatorLowSkipsCallHeavyReturnRegion() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));

  CFGBlock Head = block(2, {3});
  Head.Statements.push_back({20});
  Head.CallCount = 2;
  Cfg.addBlock(std::move(Head));

  CFGBlock Ret = block(3, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({30});
  Cfg.addBlock(std::move(Ret));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 2}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions(),
                               /*MaxFunctionBlocks=*/500,
                               /*MaxDuplicatedStatements=*/16,
                               /*MaxDuplicatedCalls=*/1);
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(Cfg.getBlock(0)->Successors == std::vector<BlockId>{2});
  assert(Cfg.getBlock(1)->Successors == std::vector<BlockId>{2});
  assert(Cfg.getBlock(2) != nullptr);
  assert(Cfg.getBlock(2)->CallCount == 2);
  assert(Cfg.getBlock(3) != nullptr);
}
void testReturnDuplicatorLowAcceptsCopiedSwitchCaseReturnRegion() {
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

  StructuringOptimizationOptions Options =
      ReturnDuplicatorLow::defaultOptions();
  Options.MaxOptIters = 1;
  Options.PreventNewGotos = false;
  Options.MustImproveRelativeQuality = true;

  CFGEdgeGotoRegionStructurer Structurer;
  ReturnDuplicatorLow Pass(Options);
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Structurer);

  assert(Result.Succeeded);
  assert(Result.Changed);
  const CFGBlock *Case1 = Result.Output.getBlock(1);
  const CFGBlock *Case2 = Result.Output.getBlock(2);
  assert(Case1 != nullptr && Case2 != nullptr);
  assert(Case1->Successors.size() == 1);
  assert(Case2->Successors.size() == 1);
  assert(Case1->Successors.front() != 4);
  assert(Case2->Successors.front() != 4);
  assert(Case1->Successors.front() != Case2->Successors.front());
  assert(Result.Output.getBlock(4) == nullptr);
}
void testReturnDuplicatorLowCopiesReturnRegionWithDephicationVVars() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));

  CFGBlock Head = block(2, {3});
  Head.Statements.push_back({40});
  Cfg.addBlock(std::move(Head));

  CFGBlock Ret = block(3, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({41});
  Cfg.addBlock(std::move(Ret));

  VVarId VVar = Cfg.addDephicationVVar("x", 3);
  Cfg.addDephicationIncoming(VVar, 2, 3, 2, {40}, "x");

  VVarId CopiedVVar = InvalidVVarId;
  bool SawDephicationAssignment = false;
  bool SawCopiedReturnStatement = false;
  Cfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeKind Kind, PayloadRef Payload,
          std::size_t) -> std::optional<PayloadRef> {
        assert(Context.DephicationVVarCopies.size() == 1);
        auto CopyIt = Context.DephicationVVarCopies.begin();
        assert(CopyIt->first == VVar);
        if (CopiedVVar == InvalidVVarId) {
          CopiedVVar = CopyIt->second;
        } else {
          assert(CopyIt->second == CopiedVVar);
        }
        assert(Context.DephicationVVars.size() == 1);
        assert(Context.DephicationVVars.front().Id == CopiedVVar);

        if (Kind == PayloadMaterializeKind::DephicationAssignment) {
          SawDephicationAssignment = true;
          assert(Context.CurrentDephicationIncoming.has_value());
          assert(Context.CurrentDephicationIncoming->Target == CopiedVVar);
          assert(Context.CurrentDephicationIncoming->Assignment.Id ==
                 Payload.Id);
          return PayloadRef{Payload.Id + 1000};
        }

        if (Kind == PayloadMaterializeKind::Statement) {
          assert(!Context.CurrentDephicationIncoming.has_value());
          if (Payload.Id == 41) {
            SawCopiedReturnStatement = true;
          }
          return PayloadRef{Payload.Id + 1000};
        }

        assert(!Context.CurrentDephicationIncoming.has_value());
        return Payload;
      },
      /*SupportsPredecessorRewrite=*/true,
      /*SupportsGroupedPredecessorRewrite=*/true);

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 2}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(SawDephicationAssignment);
  assert(SawCopiedReturnStatement);
  assert(Cfg.getBlock(2) != nullptr);
  assert(Cfg.getBlock(3) != nullptr);

  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block1 = Cfg.getBlock(1);
  assert(Block0 != nullptr && Block1 != nullptr);
  assert(Block0->Successors.size() == 1);
  assert(Block1->Successors == std::vector<BlockId>{2});
  assert(Block0->Successors.front() != 2);

  const CFGBlock *CopyHead = Cfg.getBlock(Block0->Successors.front());
  const CFGBlock *CopyRet = nullptr;
  if (CopyHead != nullptr && !CopyHead->Successors.empty()) {
    CopyRet = Cfg.getBlock(CopyHead->Successors.front());
  }
  assert(CopyHead != nullptr && CopyRet != nullptr);
  assert(CopyHead->Terminator == TerminatorKind::Fallthrough);
  assert(CopyRet->Terminator == TerminatorKind::Return);
  assert(CopyHead->BodyBlock == CopyHead->Id);
  assert(CopyRet->BodyBlock == CopyRet->Id);
  assert(hasSinglePayload(CopyHead->Statements, 1040));
  assert(hasSinglePayload(CopyRet->Statements, 1041));
}
void testReturnDuplicatorLowCopiesNestedReturnRegion() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));

  CFGBlock Head = branchBlock(2, {3, 4});
  Head.Condition = {50};
  Head.Statements.push_back({20});
  Cfg.addBlock(std::move(Head));

  CFGBlock LeftTail = block(3, {5});
  LeftTail.Statements.push_back({30});
  Cfg.addBlock(std::move(LeftTail));

  CFGBlock RightRet = block(4, {});
  RightRet.Terminator = TerminatorKind::Return;
  RightRet.Statements.push_back({40});
  Cfg.addBlock(std::move(RightRet));

  CFGBlock LeftBranch = branchBlock(5, {6, 7});
  LeftBranch.Condition = {51};
  LeftBranch.Statements.push_back({31});
  Cfg.addBlock(std::move(LeftBranch));

  CFGBlock LeftRet = block(6, {});
  LeftRet.Terminator = TerminatorKind::Return;
  LeftRet.Statements.push_back({60});
  Cfg.addBlock(std::move(LeftRet));

  CFGBlock LeftRet2 = block(7, {});
  LeftRet2.Terminator = TerminatorKind::Return;
  LeftRet2.Statements.push_back({70});
  Cfg.addBlock(std::move(LeftRet2));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 2},
                                          StructuredGoto{1, 2}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  for (BlockId Original : {2, 3, 4, 5, 6, 7}) {
    assert(Cfg.getBlock(Original) == nullptr);
  }

  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block1 = Cfg.getBlock(1);
  assert(Block0 != nullptr && Block1 != nullptr);
  assert(Block0->Successors.size() == 1);
  assert(Block1->Successors.size() == 1);
  assert(Block0->Successors.front() != Block1->Successors.front());

  const CFGBlock *CopyHead0 = Cfg.getBlock(Block0->Successors.front());
  const CFGBlock *CopyHead1 = Cfg.getBlock(Block1->Successors.front());
  assert(CopyHead0 != nullptr && CopyHead1 != nullptr);
  assert(CopyHead0->Terminator == TerminatorKind::Branch);
  assert(CopyHead1->Terminator == TerminatorKind::Branch);
  assert(hasSinglePayload(CopyHead0->Statements, 20));
  assert(hasSinglePayload(CopyHead1->Statements, 20));
  assert(CopyHead0->Condition.Id == 50);
  assert(CopyHead1->Condition.Id == 50);
  assert(CopyHead0->Successors.size() == 2);
  assert(CopyHead1->Successors.size() == 2);

  const CFGBlock *CopyLeftTail0 = Cfg.getBlock(CopyHead0->Successors[0]);
  const CFGBlock *CopyRightRet0 = Cfg.getBlock(CopyHead0->Successors[1]);
  const CFGBlock *CopyLeftTail1 = Cfg.getBlock(CopyHead1->Successors[0]);
  const CFGBlock *CopyRightRet1 = Cfg.getBlock(CopyHead1->Successors[1]);
  assert(CopyLeftTail0 != nullptr && CopyRightRet0 != nullptr);
  assert(CopyLeftTail1 != nullptr && CopyRightRet1 != nullptr);
  assert(hasSinglePayload(CopyLeftTail0->Statements, 30));
  assert(hasSinglePayload(CopyLeftTail1->Statements, 30));
  assert(CopyRightRet0->Terminator == TerminatorKind::Return);
  assert(CopyRightRet1->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(CopyRightRet0->Statements, 40));
  assert(hasSinglePayload(CopyRightRet1->Statements, 40));

  const CFGBlock *CopyLeftBranch0 = Cfg.getBlock(CopyLeftTail0->Successors.front());
  const CFGBlock *CopyLeftBranch1 = Cfg.getBlock(CopyLeftTail1->Successors.front());
  assert(CopyLeftBranch0 != nullptr && CopyLeftBranch1 != nullptr);
  assert(CopyLeftBranch0->Terminator == TerminatorKind::Branch);
  assert(CopyLeftBranch1->Terminator == TerminatorKind::Branch);
  assert(hasSinglePayload(CopyLeftBranch0->Statements, 31));
  assert(hasSinglePayload(CopyLeftBranch1->Statements, 31));
  assert(CopyLeftBranch0->Condition.Id == 51);
  assert(CopyLeftBranch1->Condition.Id == 51);

  const CFGBlock *CopyLeftRet0 = Cfg.getBlock(CopyLeftBranch0->Successors[0]);
  const CFGBlock *CopyLeftRet1 = Cfg.getBlock(CopyLeftBranch1->Successors[0]);
  const CFGBlock *CopyLeftRet20 =
      Cfg.getBlock(CopyLeftBranch0->Successors[1]);
  const CFGBlock *CopyLeftRet21 =
      Cfg.getBlock(CopyLeftBranch1->Successors[1]);
  assert(CopyLeftRet0 != nullptr && CopyLeftRet1 != nullptr);
  assert(CopyLeftRet20 != nullptr && CopyLeftRet21 != nullptr);
  assert(CopyLeftRet0->Terminator == TerminatorKind::Return);
  assert(CopyLeftRet1->Terminator == TerminatorKind::Return);
  assert(CopyLeftRet20->Terminator == TerminatorKind::Return);
  assert(CopyLeftRet21->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(CopyLeftRet0->Statements, 60));
  assert(hasSinglePayload(CopyLeftRet1->Statements, 60));
  assert(hasSinglePayload(CopyLeftRet20->Statements, 70));
  assert(hasSinglePayload(CopyLeftRet21->Statements, 70));
}
void testReturnDuplicatorLowCopiesDiamondReturnRegionWithGroupedPredecessorRewrite() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  Cfg.addBlock(block(1, {2}));

  CFGBlock Head = branchBlock(2, {3, 4});
  Head.Condition = {22};
  Head.Statements.push_back({20});
  Cfg.addBlock(std::move(Head));

  CFGBlock LeftMid = block(3, {5});
  LeftMid.Statements.push_back({30});
  Cfg.addBlock(std::move(LeftMid));

  CFGBlock RightMid = block(4, {6});
  RightMid.Statements.push_back({40});
  Cfg.addBlock(std::move(RightMid));

  CFGBlock LeftJoin = block(5, {7});
  LeftJoin.Statements.push_back({50});
  Cfg.addBlock(std::move(LeftJoin));

  CFGBlock RightJoin = block(6, {7});
  RightJoin.Statements.push_back({60});
  Cfg.addBlock(std::move(RightJoin));

  CFGBlock Ret = block(7, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({70});
  Cfg.addBlock(std::move(Ret));

  std::vector<std::vector<BlockId>> SeenGroups;
  Cfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeKind Kind, PayloadRef Payload,
          std::size_t) -> std::optional<PayloadRef> {
        if (Kind != PayloadMaterializeKind::Statement) {
          return Payload;
        }

        if (Context.OriginalPredecessors == std::vector<BlockId>({0, 1})) {
          SeenGroups.push_back(Context.OriginalPredecessors);
          assert(Context.NewPredecessors == std::vector<BlockId>({0, 1}));
          return PayloadRef{Payload.Id + 1000};
        }

        if (Context.OriginalPredecessors == std::vector<BlockId>({5, 6})) {
          SeenGroups.push_back(Context.OriginalPredecessors);
          assert(Context.NewPredecessors.size() == 2);
          assert(Context.NewPredecessors[0] != InvalidBlockId);
          assert(Context.NewPredecessors[1] != InvalidBlockId);
          return PayloadRef{Payload.Id + 2000};
        }

        return Payload;
      },
      /*SupportsPredecessorRewrite=*/true,
      /*SupportsGroupedPredecessorRewrite=*/true);

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 2}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(SeenGroups.size() == 2);
  assert((SeenGroups[0] == std::vector<BlockId>({0, 1}) ||
          SeenGroups[1] == std::vector<BlockId>({0, 1})));
  assert((SeenGroups[0] == std::vector<BlockId>({5, 6}) ||
          SeenGroups[1] == std::vector<BlockId>({5, 6})));
  assert(Cfg.getBlock(2) == nullptr);
  assert(Cfg.getBlock(3) == nullptr);
  assert(Cfg.getBlock(4) == nullptr);
  assert(Cfg.getBlock(5) == nullptr);
  assert(Cfg.getBlock(6) == nullptr);
  assert(Cfg.getBlock(7) == nullptr);

  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block1 = Cfg.getBlock(1);
  assert(Block0 != nullptr && Block1 != nullptr);
  assert(Block0->Successors.size() == 2);
  assert(Block0->Successors.front() == 1 || Block0->Successors.back() == 1);

  BlockId CopyHeadId = Block0->Successors.front() == 1 ? Block0->Successors.back()
                                                       : Block0->Successors.front();
  assert(CopyHeadId != InvalidBlockId);
  const CFGBlock *CopyHead = Cfg.getBlock(CopyHeadId);
  assert(CopyHead != nullptr);
  assert(CopyHead->Terminator == TerminatorKind::Branch);
  assert(CopyHead->BodyBlock == CopyHead->Id);
  assert(CopyHead->Condition.Id == 22);
  assert(hasSinglePayload(CopyHead->Statements, 1020));

  assert(Block1->Successors == std::vector<BlockId>{CopyHeadId});
  assert(CopyHead->Successors.size() == 2);

  const CFGBlock *CopyLeftMid = Cfg.getBlock(CopyHead->Successors[0]);
  const CFGBlock *CopyRightMid = Cfg.getBlock(CopyHead->Successors[1]);
  assert(CopyLeftMid != nullptr && CopyRightMid != nullptr);
  assert(hasSinglePayload(CopyLeftMid->Statements, 30));
  assert(hasSinglePayload(CopyRightMid->Statements, 40));

  const CFGBlock *CopyLeftJoin = Cfg.getBlock(CopyLeftMid->Successors.front());
  const CFGBlock *CopyRightJoin =
      Cfg.getBlock(CopyRightMid->Successors.front());
  assert(CopyLeftJoin != nullptr && CopyRightJoin != nullptr);
  assert(hasSinglePayload(CopyLeftJoin->Statements, 50));
  assert(hasSinglePayload(CopyRightJoin->Statements, 60));

  const CFGBlock *CopyRet = Cfg.getBlock(CopyLeftJoin->Successors.front());
  assert(CopyRet != nullptr);
  assert(CopyRet == Cfg.getBlock(CopyRightJoin->Successors.front()));
  assert(CopyRet->Terminator == TerminatorKind::Return);
  assert(CopyRet->BodyBlock == CopyRet->Id);
  assert(hasSinglePayload(CopyRet->Statements, 2070));
}
void testReturnDuplicatorLowCopiesDiamondReturnRegionWithDirectReturnSide() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));

  CFGBlock Head = branchBlock(2, {3, 5});
  Head.Condition = {22};
  Head.Statements.push_back({20});
  Cfg.addBlock(std::move(Head));

  CFGBlock Tail = block(3, {5});
  Tail.Statements.push_back({30});
  Cfg.addBlock(std::move(Tail));

  CFGBlock Ret = block(5, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({50});
  Cfg.addBlock(std::move(Ret));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 2},
                                          StructuredGoto{1, 2}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(2) == nullptr);
  assert(Cfg.getBlock(3) == nullptr);
  assert(Cfg.getBlock(5) == nullptr);

  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block1 = Cfg.getBlock(1);
  assert(Block0 != nullptr && Block1 != nullptr);
  assert(Block0->Successors.size() == 1);
  assert(Block1->Successors.size() == 1);
  assert(Block0->Successors.front() != Block1->Successors.front());

  const CFGBlock *CopyHead0 = Cfg.getBlock(Block0->Successors.front());
  const CFGBlock *CopyHead1 = Cfg.getBlock(Block1->Successors.front());
  assert(CopyHead0 != nullptr && CopyHead1 != nullptr);
  assert(CopyHead0->Terminator == TerminatorKind::Branch);
  assert(CopyHead1->Terminator == TerminatorKind::Branch);
  assert(hasSinglePayload(CopyHead0->Statements, 20));
  assert(hasSinglePayload(CopyHead1->Statements, 20));
  assert(CopyHead0->Condition.Id == 22);
  assert(CopyHead1->Condition.Id == 22);
  assert(CopyHead0->Successors.size() == 2);
  assert(CopyHead1->Successors.size() == 2);

  auto CheckCopy = [&](const CFGBlock *CopyHead) {
    const CFGBlock *CopyTail = nullptr;
    const CFGBlock *CopyRet = nullptr;
    for (BlockId Succ : CopyHead->Successors) {
      const CFGBlock *SuccBlock = Cfg.getBlock(Succ);
      assert(SuccBlock != nullptr);
      if (SuccBlock->SourceBlock == 3) {
        CopyTail = SuccBlock;
      } else if (SuccBlock->SourceBlock == 5) {
        CopyRet = SuccBlock;
      }
    }
    assert(CopyTail != nullptr && CopyRet != nullptr);
    assert(CopyTail->Successors == std::vector<BlockId>{CopyRet->Id});
    assert(CopyRet->Terminator == TerminatorKind::Return);
    assert(hasSinglePayload(CopyTail->Statements, 30));
    assert(hasSinglePayload(CopyRet->Statements, 50));
  };
  CheckCopy(CopyHead0);
  CheckCopy(CopyHead1);
}
void testReturnDuplicatorLowCopiesJoinedDiamondReturnRegion() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));

  CFGBlock Head = branchBlock(2, {3, 4});
  Head.Condition = {20};
  Head.Statements.push_back({21});
  Cfg.addBlock(std::move(Head));

  CFGBlock Left = block(3, {5});
  Left.Statements.push_back({30});
  Cfg.addBlock(std::move(Left));

  CFGBlock Right = block(4, {5});
  Right.Statements.push_back({40});
  Cfg.addBlock(std::move(Right));

  CFGBlock Join = block(5, {6});
  Join.Statements.push_back({50});
  Cfg.addBlock(std::move(Join));

  CFGBlock Ret = block(6, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({60});
  Cfg.addBlock(std::move(Ret));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 2},
                                          StructuredGoto{1, 2}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  for (BlockId Original : {2, 3, 4, 5, 6}) {
    assert(Cfg.getBlock(Original) == nullptr);
  }

  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block1 = Cfg.getBlock(1);
  assert(Block0 != nullptr && Block1 != nullptr);
  assert(Block0->Successors.size() == 1);
  assert(Block1->Successors.size() == 1);
  assert(Block0->Successors.front() != Block1->Successors.front());

  auto CheckCopy = [&](const CFGBlock *CopyHead) {
    assert(CopyHead != nullptr);
    assert(CopyHead->SourceBlock == 2);
    assert(CopyHead->Terminator == TerminatorKind::Branch);
    assert(CopyHead->Condition.Id == 20);
    assert(hasSinglePayload(CopyHead->Statements, 21));
    assert(CopyHead->Successors.size() == 2);

    const CFGBlock *CopyLeft = Cfg.getBlock(CopyHead->Successors[0]);
    const CFGBlock *CopyRight = Cfg.getBlock(CopyHead->Successors[1]);
    assert(CopyLeft != nullptr && CopyRight != nullptr);
    assert(CopyLeft->SourceBlock == 3);
    assert(CopyRight->SourceBlock == 4);
    assert(hasSinglePayload(CopyLeft->Statements, 30));
    assert(hasSinglePayload(CopyRight->Statements, 40));

    const CFGBlock *CopyJoin = Cfg.getBlock(CopyLeft->Successors.front());
    assert(CopyJoin != nullptr);
    assert(CopyJoin == Cfg.getBlock(CopyRight->Successors.front()));
    assert(CopyJoin->SourceBlock == 5);
    assert(hasSinglePayload(CopyJoin->Statements, 50));

    const CFGBlock *CopyRet = Cfg.getBlock(CopyJoin->Successors.front());
    assert(CopyRet != nullptr);
    assert(CopyRet->SourceBlock == 6);
    assert(CopyRet->Terminator == TerminatorKind::Return);
    assert(hasSinglePayload(CopyRet->Statements, 60));
  };

  CheckCopy(Cfg.getBlock(Block0->Successors.front()));
  CheckCopy(Cfg.getBlock(Block1->Successors.front()));
}
void testReturnDuplicatorLowCopiesPrefixedDiamondReturnRegion() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));

  CFGBlock Prefix = block(2, {3});
  Prefix.Statements.push_back({20});
  Cfg.addBlock(std::move(Prefix));

  CFGBlock Head = branchBlock(3, {4, 5});
  Head.Condition = {30};
  Head.Statements.push_back({31});
  Cfg.addBlock(std::move(Head));

  CFGBlock Left = block(4, {6});
  Left.Statements.push_back({40});
  Cfg.addBlock(std::move(Left));

  CFGBlock Right = block(5, {7});
  Right.Statements.push_back({50});
  Cfg.addBlock(std::move(Right));

  CFGBlock LeftJoin = block(6, {8});
  LeftJoin.Statements.push_back({60});
  Cfg.addBlock(std::move(LeftJoin));

  CFGBlock RightJoin = block(7, {8});
  RightJoin.Statements.push_back({70});
  Cfg.addBlock(std::move(RightJoin));

  CFGBlock Ret = block(8, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({80});
  Cfg.addBlock(std::move(Ret));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 2}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  for (BlockId Original : {2, 3, 4, 5, 6, 7, 8}) {
    assert(Cfg.getBlock(Original) != nullptr);
  }

  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block1 = Cfg.getBlock(1);
  assert(Block0 != nullptr && Block1 != nullptr);
  assert(Block0->Successors.size() == 1);
  assert(Block1->Successors == std::vector<BlockId>{2});
  assert(Block0->Successors.front() != 2);

  const CFGBlock *CopyPrefix = Cfg.getBlock(Block0->Successors.front());
  assert(CopyPrefix != nullptr);
  assert(CopyPrefix->SourceBlock == 2);
  assert(CopyPrefix->BodyBlock == CopyPrefix->Id);
  assert(CopyPrefix->Successors.size() == 1);
  assert(hasSinglePayload(CopyPrefix->Statements, 20));

  const CFGBlock *CopyHead = Cfg.getBlock(CopyPrefix->Successors.front());
  assert(CopyHead != nullptr);
  assert(CopyHead->SourceBlock == 3);
  assert(CopyHead->Terminator == TerminatorKind::Branch);
  assert(CopyHead->Condition.Id == 30);
  assert(hasSinglePayload(CopyHead->Statements, 31));
  assert(CopyHead->Successors.size() == 2);

  const CFGBlock *CopyLeft = Cfg.getBlock(CopyHead->Successors[0]);
  const CFGBlock *CopyRight = Cfg.getBlock(CopyHead->Successors[1]);
  assert(CopyLeft != nullptr && CopyRight != nullptr);
  assert(hasSinglePayload(CopyLeft->Statements, 40));
  assert(hasSinglePayload(CopyRight->Statements, 50));

  const CFGBlock *CopyLeftJoin = Cfg.getBlock(CopyLeft->Successors.front());
  const CFGBlock *CopyRightJoin = Cfg.getBlock(CopyRight->Successors.front());
  assert(CopyLeftJoin != nullptr && CopyRightJoin != nullptr);
  assert(hasSinglePayload(CopyLeftJoin->Statements, 60));
  assert(hasSinglePayload(CopyRightJoin->Statements, 70));

  const CFGBlock *CopyRet = Cfg.getBlock(CopyLeftJoin->Successors.front());
  assert(CopyRet != nullptr);
  assert(CopyRet == Cfg.getBlock(CopyRightJoin->Successors.front()));
  assert(CopyRet->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(CopyRet->Statements, 80));
}
void testReturnDuplicatorLowCopiesBranchPrefixedDiamondReturnRegion() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));

  CFGBlock Outer = branchBlock(2, {3, 9});
  Outer.Condition = {20};
  Outer.Statements.push_back({21});
  Cfg.addBlock(std::move(Outer));

  CFGBlock Head = branchBlock(3, {4, 5});
  Head.Condition = {30};
  Head.Statements.push_back({31});
  Cfg.addBlock(std::move(Head));

  CFGBlock Left = block(4, {6});
  Left.Statements.push_back({40});
  Cfg.addBlock(std::move(Left));

  CFGBlock Right = block(5, {7});
  Right.Statements.push_back({50});
  Cfg.addBlock(std::move(Right));

  CFGBlock LeftJoin = block(6, {8});
  LeftJoin.Statements.push_back({60});
  Cfg.addBlock(std::move(LeftJoin));

  CFGBlock RightJoin = block(7, {8});
  RightJoin.Statements.push_back({70});
  Cfg.addBlock(std::move(RightJoin));

  CFGBlock DiamondRet = block(8, {});
  DiamondRet.Terminator = TerminatorKind::Return;
  DiamondRet.Statements.push_back({80});
  Cfg.addBlock(std::move(DiamondRet));

  CFGBlock OtherRet = block(9, {});
  OtherRet.Terminator = TerminatorKind::Return;
  OtherRet.Statements.push_back({90});
  Cfg.addBlock(std::move(OtherRet));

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

  const CFGBlock *CopyHead = Cfg.getBlock(CopyOuter->Successors[0]);
  const CFGBlock *CopyOtherRet = Cfg.getBlock(CopyOuter->Successors[1]);
  assert(CopyHead != nullptr && CopyOtherRet != nullptr);
  assert(CopyHead->SourceBlock == 3);
  assert(CopyHead->Terminator == TerminatorKind::Branch);
  assert(CopyHead->Condition.Id == 30);
  assert(hasSinglePayload(CopyHead->Statements, 31));
  assert(CopyOtherRet->SourceBlock == 9);
  assert(CopyOtherRet->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(CopyOtherRet->Statements, 90));

  const CFGBlock *CopyLeft = Cfg.getBlock(CopyHead->Successors[0]);
  const CFGBlock *CopyRight = Cfg.getBlock(CopyHead->Successors[1]);
  assert(CopyLeft != nullptr && CopyRight != nullptr);
  assert(hasSinglePayload(CopyLeft->Statements, 40));
  assert(hasSinglePayload(CopyRight->Statements, 50));

  const CFGBlock *CopyLeftJoin = Cfg.getBlock(CopyLeft->Successors.front());
  const CFGBlock *CopyRightJoin = Cfg.getBlock(CopyRight->Successors.front());
  assert(CopyLeftJoin != nullptr && CopyRightJoin != nullptr);
  assert(hasSinglePayload(CopyLeftJoin->Statements, 60));
  assert(hasSinglePayload(CopyRightJoin->Statements, 70));

  const CFGBlock *CopyDiamondRet =
      Cfg.getBlock(CopyLeftJoin->Successors.front());
  assert(CopyDiamondRet != nullptr);
  assert(CopyDiamondRet == Cfg.getBlock(CopyRightJoin->Successors.front()));
  assert(CopyDiamondRet->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(CopyDiamondRet->Statements, 80));
}
void testReturnDuplicatorLowCopiesPrefixedSwitchReturnRegion() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));

  CFGBlock Prefix = block(2, {3});
  Prefix.Statements.push_back({20});
  Cfg.addBlock(std::move(Prefix));

  CFGBlock Switch = switchBlock(3, {4, 6});
  Switch.Condition = {30};
  Switch.Cases.clear();
  Switch.Cases.push_back({{31}, 6});
  Switch.Statements.push_back({32});
  Cfg.addBlock(std::move(Switch));

  CFGBlock DefaultTail = block(4, {5});
  DefaultTail.Statements.push_back({40});
  Cfg.addBlock(std::move(DefaultTail));

  CFGBlock DefaultRet = block(5, {});
  DefaultRet.Terminator = TerminatorKind::Return;
  DefaultRet.Statements.push_back({50});
  Cfg.addBlock(std::move(DefaultRet));

  CFGBlock CaseTail = block(6, {7});
  CaseTail.Statements.push_back({60});
  Cfg.addBlock(std::move(CaseTail));

  CFGBlock CaseRet = block(7, {});
  CaseRet.Terminator = TerminatorKind::Return;
  CaseRet.Statements.push_back({70});
  Cfg.addBlock(std::move(CaseRet));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 2}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  for (BlockId Original : {2, 3, 4, 5, 6, 7}) {
    assert(Cfg.getBlock(Original) != nullptr);
  }

  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block1 = Cfg.getBlock(1);
  assert(Block0 != nullptr && Block1 != nullptr);
  assert(Block0->Successors.size() == 1);
  assert(Block1->Successors == std::vector<BlockId>{2});
  assert(Block0->Successors.front() != 2);

  const CFGBlock *CopyPrefix = Cfg.getBlock(Block0->Successors.front());
  assert(CopyPrefix != nullptr);
  assert(CopyPrefix->SourceBlock == 2);
  assert(CopyPrefix->Successors.size() == 1);
  assert(hasSinglePayload(CopyPrefix->Statements, 20));

  const CFGBlock *CopySwitch = Cfg.getBlock(CopyPrefix->Successors.front());
  assert(CopySwitch != nullptr);
  assert(CopySwitch->SourceBlock == 3);
  assert(CopySwitch->Terminator == TerminatorKind::Switch);
  assert(CopySwitch->Condition.Id == 30);
  assert(CopySwitch->Cases.size() == 1);
  assert(CopySwitch->Cases.front().Value.Id == 31);
  assert(CopySwitch->Successors.size() == 2);
  assert(CopySwitch->Successors[1] == CopySwitch->Cases.front().Target);
  assert(hasSinglePayload(CopySwitch->Statements, 32));

  const CFGBlock *CopyDefaultTail = Cfg.getBlock(CopySwitch->Successors[0]);
  const CFGBlock *CopyCaseTail = Cfg.getBlock(CopySwitch->Cases.front().Target);
  assert(CopyDefaultTail != nullptr && CopyCaseTail != nullptr);
  assert(hasSinglePayload(CopyDefaultTail->Statements, 40));
  assert(hasSinglePayload(CopyCaseTail->Statements, 60));

  const CFGBlock *CopyDefaultRet =
      Cfg.getBlock(CopyDefaultTail->Successors.front());
  const CFGBlock *CopyCaseRet = Cfg.getBlock(CopyCaseTail->Successors.front());
  assert(CopyDefaultRet != nullptr && CopyCaseRet != nullptr);
  assert(CopyDefaultRet->Terminator == TerminatorKind::Return);
  assert(CopyCaseRet->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(CopyDefaultRet->Statements, 50));
  assert(hasSinglePayload(CopyCaseRet->Statements, 70));
}
void testReturnDuplicatorLowCopiesTerminalForkRegion() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(branchBlock(2, {3, 4}));

  CFGBlock Ret = block(3, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({17});
  Cfg.addBlock(std::move(Ret));

  CFGBlock Trap = block(4, {});
  Trap.Terminator = TerminatorKind::Unreachable;
  Trap.Statements.push_back({19});
  Cfg.addBlock(std::move(Trap));

  StructuringOptimizationOptions Options =
      ReturnDuplicatorLow::defaultOptions();
  Options.MaxOptIters = 1;
  Options.PreventNewGotos = false;
  Options.MustImproveRelativeQuality = false;

  CFGEdgeGotoRegionStructurer Structurer;
  ReturnDuplicatorLow Pass(Options);
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Structurer);

  assert(Result.Succeeded);
  assert(Result.Changed);
  assert(Result.Output.getBlock(2) == nullptr);
  assert(Result.Output.getBlock(3) == nullptr);
  assert(Result.Output.getBlock(4) == nullptr);

  const CFGBlock *Block0 = Result.Output.getBlock(0);
  const CFGBlock *Block1 = Result.Output.getBlock(1);
  assert(Block0 != nullptr && Block1 != nullptr);
  assert(Block0->Successors.size() == 1);
  assert(Block1->Successors.size() == 1);
  assert(Block0->Successors.front() != Block1->Successors.front());

  const CFGBlock *CopyHead0 = Result.Output.getBlock(Block0->Successors.front());
  const CFGBlock *CopyHead1 = Result.Output.getBlock(Block1->Successors.front());
  assert(CopyHead0 != nullptr && CopyHead1 != nullptr);
  assert(CopyHead0->Terminator == TerminatorKind::Branch);
  assert(CopyHead1->Terminator == TerminatorKind::Branch);
  assert(CopyHead0->Successors.size() == 2);
  assert(CopyHead1->Successors.size() == 2);

  const CFGBlock *CopyRet0 = Result.Output.getBlock(CopyHead0->Successors[0]);
  const CFGBlock *CopyTrap0 = Result.Output.getBlock(CopyHead0->Successors[1]);
  const CFGBlock *CopyRet1 = Result.Output.getBlock(CopyHead1->Successors[0]);
  const CFGBlock *CopyTrap1 = Result.Output.getBlock(CopyHead1->Successors[1]);
  assert(CopyRet0 != nullptr && CopyTrap0 != nullptr);
  assert(CopyRet1 != nullptr && CopyTrap1 != nullptr);
  assert(CopyRet0->Terminator == TerminatorKind::Return);
  assert(CopyRet1->Terminator == TerminatorKind::Return);
  assert(CopyTrap0->Terminator == TerminatorKind::Unreachable);
  assert(CopyTrap1->Terminator == TerminatorKind::Unreachable);
  assert(hasSinglePayload(CopyRet0->Statements, 17));
  assert(hasSinglePayload(CopyRet1->Statements, 17));
  assert(hasSinglePayload(CopyTrap0->Statements, 19));
  assert(hasSinglePayload(CopyTrap1->Statements, 19));
}
void testReturnDuplicatorLowCopiesReturnTailForkRegion() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(branchBlock(2, {3, 5}));

  CFGBlock Tail = block(3, {4});
  Tail.Statements.push_back({20});
  Cfg.addBlock(std::move(Tail));

  CFGBlock Ret = block(4, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({21});
  Cfg.addBlock(std::move(Ret));

  CFGBlock Trap = block(5, {});
  Trap.Terminator = TerminatorKind::Unreachable;
  Trap.Statements.push_back({22});
  Cfg.addBlock(std::move(Trap));

  StructuringOptimizationOptions Options =
      ReturnDuplicatorLow::defaultOptions();
  Options.MaxOptIters = 1;
  Options.PreventNewGotos = false;
  Options.MustImproveRelativeQuality = false;

  CFGEdgeGotoRegionStructurer Structurer;
  ReturnDuplicatorLow Pass(Options);
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Structurer);

  assert(Result.Succeeded);
  assert(Result.Changed);
  assert(Result.Output.getBlock(2) == nullptr);
  assert(Result.Output.getBlock(3) == nullptr);
  assert(Result.Output.getBlock(4) == nullptr);
  assert(Result.Output.getBlock(5) == nullptr);

  const CFGBlock *Block0 = Result.Output.getBlock(0);
  const CFGBlock *Block1 = Result.Output.getBlock(1);
  assert(Block0 != nullptr && Block1 != nullptr);
  assert(Block0->Successors.size() == 1);
  assert(Block1->Successors.size() == 1);
  assert(Block0->Successors.front() != Block1->Successors.front());

  const CFGBlock *CopyHead0 = Result.Output.getBlock(Block0->Successors.front());
  const CFGBlock *CopyHead1 = Result.Output.getBlock(Block1->Successors.front());
  assert(CopyHead0 != nullptr && CopyHead1 != nullptr);
  assert(CopyHead0->Terminator == TerminatorKind::Branch);
  assert(CopyHead1->Terminator == TerminatorKind::Branch);
  assert(CopyHead0->Successors.size() == 2);
  assert(CopyHead1->Successors.size() == 2);

  const CFGBlock *CopyTail0 = Result.Output.getBlock(CopyHead0->Successors[0]);
  const CFGBlock *CopyTrap0 = Result.Output.getBlock(CopyHead0->Successors[1]);
  const CFGBlock *CopyTail1 = Result.Output.getBlock(CopyHead1->Successors[0]);
  const CFGBlock *CopyTrap1 = Result.Output.getBlock(CopyHead1->Successors[1]);
  assert(CopyTail0 != nullptr && CopyTrap0 != nullptr);
  assert(CopyTail1 != nullptr && CopyTrap1 != nullptr);
  assert(CopyTail0->Successors.size() == 1);
  assert(CopyTail1->Successors.size() == 1);
  assert(hasSinglePayload(CopyTail0->Statements, 20));
  assert(hasSinglePayload(CopyTail1->Statements, 20));
  assert(CopyTrap0->Terminator == TerminatorKind::Unreachable);
  assert(CopyTrap1->Terminator == TerminatorKind::Unreachable);
  assert(hasSinglePayload(CopyTrap0->Statements, 22));
  assert(hasSinglePayload(CopyTrap1->Statements, 22));

  const CFGBlock *CopyRet0 = Result.Output.getBlock(CopyTail0->Successors.front());
  const CFGBlock *CopyRet1 = Result.Output.getBlock(CopyTail1->Successors.front());
  assert(CopyRet0 != nullptr && CopyRet1 != nullptr);
  assert(CopyRet0->Terminator == TerminatorKind::Return);
  assert(CopyRet1->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(CopyRet0->Statements, 21));
  assert(hasSinglePayload(CopyRet1->Statements, 21));
}
void testReturnDuplicatorLowCopiesUnreachableTailRegion() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));

  CFGBlock Tail = block(2, {3});
  Tail.Statements.push_back({24});
  Cfg.addBlock(std::move(Tail));

  CFGBlock Trap = block(3, {});
  Trap.Terminator = TerminatorKind::Unreachable;
  Trap.Statements.push_back({25});
  Cfg.addBlock(std::move(Trap));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 2}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(2) != nullptr);
  assert(Cfg.getBlock(3) != nullptr);

  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block1 = Cfg.getBlock(1);
  assert(Block0 != nullptr && Block1 != nullptr);
  assert(Block0->Successors.size() == 1);
  assert(Block1->Successors == std::vector<BlockId>{2});
  assert(Block0->Successors.front() != 2);

  const CFGBlock *CopyTail = Cfg.getBlock(Block0->Successors.front());
  assert(CopyTail != nullptr);
  assert(CopyTail->Successors.size() == 1);
  assert(CopyTail->BodyBlock == CopyTail->Id);
  assert(hasSinglePayload(CopyTail->Statements, 24));

  const CFGBlock *CopyTrap = Cfg.getBlock(CopyTail->Successors.front());
  assert(CopyTrap != nullptr);
  assert(CopyTrap->Terminator == TerminatorKind::Unreachable);
  assert(CopyTrap->BodyBlock == CopyTrap->Id);
  assert(hasSinglePayload(CopyTrap->Statements, 25));
}
void testReturnDuplicatorLowCopiesBranchReturnRegionWithoutPredecessorRewriteSupport() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));

  CFGBlock Branch = branchBlock(2, {3, 5});
  Branch.Condition = {30};
  Cfg.addBlock(std::move(Branch));

  CFGBlock ThenTail = block(3, {4});
  ThenTail.Statements.push_back({31});
  Cfg.addBlock(std::move(ThenTail));

  CFGBlock ThenRet = block(4, {});
  ThenRet.Terminator = TerminatorKind::Return;
  ThenRet.Statements.push_back({32});
  Cfg.addBlock(std::move(ThenRet));

  CFGBlock ElseTail = block(5, {6});
  ElseTail.Statements.push_back({41});
  Cfg.addBlock(std::move(ElseTail));

  CFGBlock ElseRet = block(6, {});
  ElseRet.Terminator = TerminatorKind::Return;
  ElseRet.Statements.push_back({42});
  Cfg.addBlock(std::move(ElseRet));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 2}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block1 = Cfg.getBlock(1);
  assert(Block0 != nullptr && Block1 != nullptr);
  assert(Block0->Successors.size() == 1);
  assert(Block1->Successors.size() == 1);
  assert(Block0->Successors.front() != 2);
  assert(Block1->Successors.front() == 2);
  assert(Cfg.getBlock(2) != nullptr);
  assert(Cfg.getBlock(4) != nullptr);
  assert(Cfg.getBlock(6) != nullptr);

  const CFGBlock *CopyBranch = Cfg.getBlock(Block0->Successors.front());
  assert(CopyBranch != nullptr);
  assert(CopyBranch->Terminator == TerminatorKind::Branch);
  assert(CopyBranch->BodyBlock == CopyBranch->Id);
  assert(CopyBranch->Condition.Id == 30);
  assert(CopyBranch->Successors.size() == 2);

  const CFGBlock *CopyThenTail = Cfg.getBlock(CopyBranch->Successors[0]);
  const CFGBlock *CopyElseTail = Cfg.getBlock(CopyBranch->Successors[1]);
  assert(CopyThenTail != nullptr && CopyElseTail != nullptr);
  assert(hasSinglePayload(CopyThenTail->Statements, 31));
  assert(hasSinglePayload(CopyElseTail->Statements, 41));

  const CFGBlock *CopyThenRet = Cfg.getBlock(CopyThenTail->Successors.front());
  const CFGBlock *CopyElseRet = Cfg.getBlock(CopyElseTail->Successors.front());
  assert(CopyThenRet != nullptr && CopyElseRet != nullptr);
  assert(CopyThenRet->Terminator == TerminatorKind::Return);
  assert(CopyElseRet->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(CopyThenRet->Statements, 32));
  assert(hasSinglePayload(CopyElseRet->Statements, 42));
}
void testReturnDuplicatorLowCopiesSwitchReturnRegionWithoutPredecessorRewriteSupport() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));

  CFGBlock Switch = switchBlock(2, {3, 5});
  Switch.Condition = {50};
  Switch.Cases.clear();
  Switch.Cases.push_back({{51}, 5});
  Cfg.addBlock(std::move(Switch));

  CFGBlock DefaultTail = block(3, {4});
  DefaultTail.Statements.push_back({52});
  Cfg.addBlock(std::move(DefaultTail));

  CFGBlock DefaultRet = block(4, {});
  DefaultRet.Terminator = TerminatorKind::Return;
  DefaultRet.Statements.push_back({53});
  Cfg.addBlock(std::move(DefaultRet));

  CFGBlock CaseTail = block(5, {6});
  CaseTail.Statements.push_back({54});
  Cfg.addBlock(std::move(CaseTail));

  CFGBlock CaseRet = block(6, {});
  CaseRet.Terminator = TerminatorKind::Return;
  CaseRet.Statements.push_back({55});
  Cfg.addBlock(std::move(CaseRet));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 2}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block1 = Cfg.getBlock(1);
  assert(Block0 != nullptr && Block1 != nullptr);
  assert(Block0->Successors.size() == 1);
  assert(Block1->Successors.size() == 1);
  assert(Block0->Successors.front() != 2);
  assert(Block1->Successors.front() == 2);

  const CFGBlock *CopySwitch = Cfg.getBlock(Block0->Successors.front());
  const CFGBlock *OriginalSwitch = Cfg.getBlock(2);
  assert(CopySwitch != nullptr && OriginalSwitch != nullptr);
  assert(CopySwitch->Terminator == TerminatorKind::Switch);
  assert(OriginalSwitch->Terminator == TerminatorKind::Switch);
  assert(CopySwitch->Condition.Id == 50);
  assert(OriginalSwitch->Condition.Id == 50);
  assert(CopySwitch->Cases.size() == 1);
  assert(OriginalSwitch->Cases.size() == 1);
  assert(CopySwitch->Cases.front().Value.Id == 51);
  assert(OriginalSwitch->Cases.front().Value.Id == 51);
  assert(CopySwitch->Successors.size() == 2);
  assert(OriginalSwitch->Successors.size() == 2);
  assert(CopySwitch->Cases.front().Target != 5);
  assert(OriginalSwitch->Cases.front().Target == 5);
  assert(CopySwitch->Successors[1] == CopySwitch->Cases.front().Target);
  assert(OriginalSwitch->Successors[1] == 5);

  const CFGBlock *CopyDefaultTail = Cfg.getBlock(CopySwitch->Successors[0]);
  const CFGBlock *CopyCaseTail = Cfg.getBlock(CopySwitch->Cases.front().Target);
  const CFGBlock *OriginalDefaultTail = Cfg.getBlock(3);
  const CFGBlock *OriginalCaseTail = Cfg.getBlock(5);
  assert(CopyDefaultTail != nullptr && CopyCaseTail != nullptr);
  assert(OriginalDefaultTail != nullptr && OriginalCaseTail != nullptr);
  assert(hasSinglePayload(CopyDefaultTail->Statements, 52));
  assert(hasSinglePayload(CopyCaseTail->Statements, 54));
  assert(hasSinglePayload(OriginalDefaultTail->Statements, 52));
  assert(hasSinglePayload(OriginalCaseTail->Statements, 54));
}
void testReturnDuplicatorLowCopiesSwitchReturnRegionWithDephicationVVars() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));

  CFGBlock Switch = switchBlock(2, {3, 5});
  Switch.Statements.push_back({40});
  Switch.Condition = {50};
  Switch.Cases.clear();
  Switch.Cases.push_back({{51}, 5});
  Cfg.addBlock(std::move(Switch));

  CFGBlock DefaultTail = block(3, {4});
  DefaultTail.Statements.push_back({52});
  Cfg.addBlock(std::move(DefaultTail));

  CFGBlock DefaultRet = block(4, {});
  DefaultRet.Terminator = TerminatorKind::Return;
  DefaultRet.Statements.push_back({53});
  Cfg.addBlock(std::move(DefaultRet));

  CFGBlock CaseTail = block(5, {6});
  CaseTail.Statements.push_back({54});
  Cfg.addBlock(std::move(CaseTail));

  CFGBlock CaseRet = block(6, {});
  CaseRet.Terminator = TerminatorKind::Return;
  CaseRet.Statements.push_back({55});
  Cfg.addBlock(std::move(CaseRet));

  VVarId VVar = Cfg.addDephicationVVar("x", 4);
  Cfg.addDephicationIncoming(VVar, 2, 4, 2, {40}, "x");

  VVarId CopiedVVar = InvalidVVarId;
  bool SawDephicationAssignment = false;
  bool SawSwitchCondition = false;
  bool SawSwitchCaseValue = false;
  bool SawCopiedMergeReturn = false;
  Cfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeKind Kind, PayloadRef Payload,
          std::size_t) -> std::optional<PayloadRef> {
        if (!Payload.isValid()) {
          return Payload;
        }
        if (!Context.DephicationVVarCopies.empty()) {
          auto CopyIt = Context.DephicationVVarCopies.begin();
          if (CopiedVVar == InvalidVVarId) {
            CopiedVVar = CopyIt->second;
          } else {
            assert(CopyIt->second == CopiedVVar);
          }
          assert(Context.DephicationVVars.size() == 1);
          assert(Context.DephicationVVars.front().Id == CopiedVVar);
        }

        if (Kind == PayloadMaterializeKind::DephicationAssignment) {
          SawDephicationAssignment = true;
          assert(Context.CurrentDephicationIncoming.has_value());
          assert(Context.CurrentDephicationIncoming->SourceTarget == VVar);
          assert(Context.CurrentDephicationIncoming->Target == CopiedVVar);
        } else {
          assert(!Context.CurrentDephicationIncoming.has_value());
        }
        if (Kind == PayloadMaterializeKind::Condition && Payload.Id == 50) {
          SawSwitchCondition = true;
        }
        if (Kind == PayloadMaterializeKind::SwitchCaseValue &&
            Payload.Id == 51) {
          SawSwitchCaseValue = true;
        }
        if (Kind == PayloadMaterializeKind::Statement && Payload.Id == 53 &&
            Context.CopyBlock != 4) {
          SawCopiedMergeReturn = true;
        }
        return PayloadRef{Payload.Id + 1000};
      },
      /*SupportsPredecessorRewrite=*/true,
      /*SupportsGroupedPredecessorRewrite=*/true);

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 2}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(CopiedVVar != InvalidVVarId);
  assert(SawDephicationAssignment);
  assert(SawSwitchCondition);
  assert(SawSwitchCaseValue);
  assert(SawCopiedMergeReturn);

  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block1 = Cfg.getBlock(1);
  assert(Block0 != nullptr && Block1 != nullptr);
  assert(Block0->Successors.size() == 1);
  assert(Block1->Successors == std::vector<BlockId>{2});
  assert(Block0->Successors.front() != 2);

  const CFGBlock *CopySwitch = Cfg.getBlock(Block0->Successors.front());
  const CFGBlock *OriginalSwitch = Cfg.getBlock(2);
  assert(CopySwitch != nullptr && OriginalSwitch != nullptr);
  assert(CopySwitch->Terminator == TerminatorKind::Switch);
  assert(OriginalSwitch->Terminator == TerminatorKind::Switch);
  assert(hasSinglePayload(CopySwitch->Statements, 1040));
  assert(CopySwitch->Condition.Id == 1050);
  assert(CopySwitch->Cases.size() == 1);
  assert(CopySwitch->Cases.front().Value.Id == 1051);
  assert(CopySwitch->Cases.front().Target != 5);
  assert(OriginalSwitch->Cases.front().Target == 5);

  const CFGBlock *CopyDefaultTail = Cfg.getBlock(CopySwitch->Successors[0]);
  const CFGBlock *CopyCaseTail = Cfg.getBlock(CopySwitch->Cases.front().Target);
  assert(CopyDefaultTail != nullptr && CopyCaseTail != nullptr);
  assert(hasSinglePayload(CopyDefaultTail->Statements, 1052));
  assert(hasSinglePayload(CopyCaseTail->Statements, 1054));

  const CFGBlock *CopyDefaultRet =
      Cfg.getBlock(CopyDefaultTail->Successors.front());
  const CFGBlock *CopyCaseRet = Cfg.getBlock(CopyCaseTail->Successors.front());
  assert(CopyDefaultRet != nullptr && CopyCaseRet != nullptr);
  assert(CopyDefaultRet->Terminator == TerminatorKind::Return);
  assert(CopyCaseRet->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(CopyDefaultRet->Statements, 1053));
  assert(hasSinglePayload(CopyCaseRet->Statements, 1055));

  DephicationEdgeContext CopySwitchContext =
      Cfg.dephicationEdgeContext(CopySwitch->Id);
  assert(CopySwitchContext.Incomings.size() == 1);
  assert(CopySwitchContext.Incomings.front().Target == CopiedVVar);
  assert(CopySwitchContext.Incomings.front().Assignment.Id == 1040);
  DephicationEdgeContext CopyMergeContext =
      Cfg.dephicationBlockContext(CopyDefaultRet->Id);
  assert(CopyMergeContext.VVarCopies.size() == 1);
  assert(CopyMergeContext.VVarCopies.begin()->first == VVar);
  assert(CopyMergeContext.VVarCopies.begin()->second == CopiedVVar);
}
void testSwitchDefaultCaseDuplicatorCopiesDefaultTailRegion() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {1, 2}));

  CFGBlock Default = block(1, {4});
  Default.Statements.push_back({31});
  Cfg.addBlock(std::move(Default));

  CFGBlock Tail = block(4, {5});
  Tail.Statements.push_back({32});
  Cfg.addBlock(std::move(Tail));

  CFGBlock Ret = block(5, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({33});
  Cfg.addBlock(std::move(Ret));

  CFGBlock Case = block(2, {5});
  Case.Statements.push_back({34});
  Cfg.addBlock(std::move(Case));

  Cfg.addBlock(block(3, {1}));

  Cfg.setPayloadMaterializeHook(
      [](const PayloadMaterializeContext &Context, PayloadMaterializeKind,
         PayloadRef Payload, std::size_t) -> std::optional<PayloadRef> {
        if (!Payload.isValid()) {
          return Payload;
        }
        assert(Context.OriginalPredecessor != InvalidBlockId);
        assert(Context.NewPredecessor != InvalidBlockId);
        return PayloadRef{Payload.Id + Context.NewPredecessor * 1000};
      },
      /*SupportsPredecessorRewrite=*/true);

  TestSwitchDefaultCaseDuplicator Pass(
      SwitchDefaultCaseDuplicator::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(1) != nullptr);
  assert(Cfg.getBlock(4) != nullptr);
  assert(Cfg.getBlock(5) != nullptr);

  const CFGBlock *Switch = Cfg.getBlock(0);
  const CFGBlock *DefaultBlock = Cfg.getBlock(1);
  const CFGBlock *CopyPred = Cfg.getBlock(3);
  assert(Switch != nullptr && DefaultBlock != nullptr && CopyPred != nullptr);
  assert(Switch->Successors.front() == 1);
  assert(DefaultBlock->Successors == std::vector<BlockId>{4});
  assert(hasSinglePayload(DefaultBlock->Statements, 31));

  BlockId CopyId = CopyPred->Successors.front();
  assert(CopyId != 1);
  const CFGBlock *Copy = Cfg.getBlock(CopyId);
  assert(Copy != nullptr);
  assert(Copy->Successors.size() == 1);
  assert(hasSinglePayload(Copy->Statements, 31 + CopyPred->Id * 1000));

  const CFGBlock *CopyTail = Cfg.getBlock(Copy->Successors.front());
  assert(CopyTail != nullptr);
  assert(CopyTail->Successors == std::vector<BlockId>{5});
  assert(CopyTail->SourceBlock == 4);
  assert(CopyTail->BodyMaterialized);
  assert(CopyTail->BodyBlock == CopyTail->Id);
  assert(hasSinglePayload(CopyTail->Statements, 32 + Copy->Id * 1000));

  assert(hasSinglePayload(Cfg.getBlock(5)->Statements, 33));
}
void testLoweredSwitchSimplifierCopiesLinearSharedCaseRegion() {
  StructuredCFG Cfg;

  Cfg.addBlock(switchBlock(0, {20, 10}));
  Cfg.addBlock(switchBlock(1, {30, 10}));

  CFGBlock CaseHead = block(10, {11});
  CaseHead.Statements.push_back({31});
  Cfg.addBlock(std::move(CaseHead));

  CFGBlock CaseTail = block(11, {12});
  CaseTail.Statements.push_back({32});
  Cfg.addBlock(std::move(CaseTail));

  CFGBlock CaseRet = block(12, {});
  CaseRet.Terminator = TerminatorKind::Return;
  CaseRet.Statements.push_back({33});
  Cfg.addBlock(std::move(CaseRet));

  Cfg.addBlock(block(20, {}));
  Cfg.addBlock(block(30, {}));

  Cfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeKind Kind, PayloadRef Payload,
          std::size_t Index) -> std::optional<PayloadRef> {
        if (Kind == PayloadMaterializeKind::SwitchCaseValue) {
          assert(Context.OriginalTarget == 10);
          assert(Context.NewTarget != 10);
          return PayloadRef{Payload.Id + 200};
        }
        return PayloadRef{Payload.Id};
      });

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(10) == nullptr);
  assert(Cfg.getBlock(11) == nullptr);
  assert(Cfg.getBlock(12) == nullptr);

  const CFGBlock *Switch0 = Cfg.getBlock(0);
  const CFGBlock *Switch1 = Cfg.getBlock(1);
  assert(Switch0 != nullptr && Switch1 != nullptr);
  assert(Switch0->Successors.front() == 20);
  assert(Switch1->Successors.front() == 30);
  assert(Switch0->Cases.size() == 1);
  assert(Switch1->Cases.size() == 1);
  const CFGBlock *Copy0Head = Cfg.getBlock(Switch0->Cases.front().Target);
  const CFGBlock *Copy1Head = Cfg.getBlock(Switch1->Cases.front().Target);
  assert(Copy0Head != nullptr && Copy1Head != nullptr);
  assert(Copy0Head->BodyBlock == Copy0Head->Id);
  assert(Copy1Head->BodyBlock == Copy1Head->Id);
  assert(hasSinglePayload(Copy0Head->Statements, 31));
  assert(hasSinglePayload(Copy1Head->Statements, 31));
  assert(Copy0Head->Successors.size() == 1);
  assert(Copy1Head->Successors.size() == 1);

  const CFGBlock *Copy0Tail = Cfg.getBlock(Copy0Head->Successors.front());
  const CFGBlock *Copy1Tail = Cfg.getBlock(Copy1Head->Successors.front());
  assert(Copy0Tail != nullptr && Copy1Tail != nullptr);
  assert(Copy0Tail->BodyBlock == Copy0Tail->Id);
  assert(Copy1Tail->BodyBlock == Copy1Tail->Id);
  assert(hasSinglePayload(Copy0Tail->Statements, 32));
  assert(hasSinglePayload(Copy1Tail->Statements, 32));
  assert(Copy0Tail->Successors.size() == 1);
  assert(Copy1Tail->Successors.size() == 1);

  const CFGBlock *Copy0Ret = Cfg.getBlock(Copy0Tail->Successors.front());
  const CFGBlock *Copy1Ret = Cfg.getBlock(Copy1Tail->Successors.front());
  assert(Copy0Ret != nullptr && Copy1Ret != nullptr);
  assert(Copy0Ret->BodyBlock == Copy0Ret->Id);
  assert(Copy1Ret->BodyBlock == Copy1Ret->Id);
  assert(Copy0Ret->Terminator == TerminatorKind::Return);
  assert(Copy1Ret->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(Copy0Ret->Statements, 33));
  assert(hasSinglePayload(Copy1Ret->Statements, 33));
}
void testLoweredSwitchSimplifierCopiesTerminalForkCaseRegion() {
  StructuredCFG Cfg;

  Cfg.addBlock(switchBlock(0, {20, 10}));
  Cfg.addBlock(switchBlock(1, {30, 10}));

  CFGBlock CaseHead = block(10, {11});
  CaseHead.Statements.push_back({41});
  Cfg.addBlock(std::move(CaseHead));

  CFGBlock Fork = branchBlock(11, {12, 13});
  Fork.Statements.push_back({42});
  Cfg.addBlock(std::move(Fork));

  CFGBlock Ret = block(12, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({43});
  Cfg.addBlock(std::move(Ret));

  CFGBlock Trap = block(13, {});
  Trap.Terminator = TerminatorKind::Unreachable;
  Trap.Statements.push_back({44});
  Cfg.addBlock(std::move(Trap));

  Cfg.addBlock(block(20, {}));
  Cfg.addBlock(block(30, {}));

  TestLoweredSwitchSimplifier Pass(
      LoweredSwitchSimplifier::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(10) == nullptr);
  assert(Cfg.getBlock(11) == nullptr);
  assert(Cfg.getBlock(12) == nullptr);
  assert(Cfg.getBlock(13) == nullptr);

  const CFGBlock *Switch0 = Cfg.getBlock(0);
  const CFGBlock *Switch1 = Cfg.getBlock(1);
  assert(Switch0 != nullptr && Switch1 != nullptr);

  assert(Switch0->Successors.front() == 20);
  assert(Switch1->Successors.front() == 30);
  assert(Switch0->Cases.size() == 1);
  assert(Switch1->Cases.size() == 1);

  const CFGBlock *Copy0Head = Cfg.getBlock(Switch0->Cases.front().Target);
  const CFGBlock *Copy1Head = Cfg.getBlock(Switch1->Cases.front().Target);
  assert(Copy0Head != nullptr && Copy1Head != nullptr);
  assert(Copy0Head->Successors.size() == 1);
  assert(Copy1Head->Successors.size() == 1);
  assert(hasSinglePayload(Copy0Head->Statements, 41));
  assert(hasSinglePayload(Copy1Head->Statements, 41));

  const CFGBlock *Copy0Fork = Cfg.getBlock(Copy0Head->Successors.front());
  const CFGBlock *Copy1Fork = Cfg.getBlock(Copy1Head->Successors.front());
  assert(Copy0Fork != nullptr && Copy1Fork != nullptr);
  assert(Copy0Fork->Terminator == TerminatorKind::Branch);
  assert(Copy1Fork->Terminator == TerminatorKind::Branch);
  assert(Copy0Fork->Successors.size() == 2);
  assert(Copy1Fork->Successors.size() == 2);
  assert(hasSinglePayload(Copy0Fork->Statements, 42));
  assert(hasSinglePayload(Copy1Fork->Statements, 42));

  const CFGBlock *Copy0Ret = Cfg.getBlock(Copy0Fork->Successors[0]);
  const CFGBlock *Copy0Trap = Cfg.getBlock(Copy0Fork->Successors[1]);
  const CFGBlock *Copy1Ret = Cfg.getBlock(Copy1Fork->Successors[0]);
  const CFGBlock *Copy1Trap = Cfg.getBlock(Copy1Fork->Successors[1]);
  assert(Copy0Ret != nullptr && Copy0Trap != nullptr);
  assert(Copy1Ret != nullptr && Copy1Trap != nullptr);
  assert(Copy0Ret->Terminator == TerminatorKind::Return);
  assert(Copy1Ret->Terminator == TerminatorKind::Return);
  assert(Copy0Trap->Terminator == TerminatorKind::Unreachable);
  assert(Copy1Trap->Terminator == TerminatorKind::Unreachable);
  assert(hasSinglePayload(Copy0Ret->Statements, 43));
  assert(hasSinglePayload(Copy1Ret->Statements, 43));
  assert(hasSinglePayload(Copy0Trap->Statements, 44));
  assert(hasSinglePayload(Copy1Trap->Statements, 44));
}
void testGotoRegionSkipsChildBlocks() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {}));

  RegionTree Regions;
  Region Loop;
  Loop.Kind = RegionKind::NaturalLoop;
  Loop.Head = 1;
  Loop.Blocks = {1};
  RegionId LoopId = Regions.addRegion(Loop);
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1};
  Root.Children = {LoopId};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions));
  RegionOverlay *LoopOverlay = Manager.getRegion(LoopId);
  RegionOverlay *RootOverlay = Manager.getRegion(RootId);
  assert(LoopOverlay != nullptr);
  assert(RootOverlay != nullptr);

  GotoRegionTester Structurer;
  StructuredTree Tree;
  NodeId LoopRoot = Structurer.structureRegion(Cfg, *LoopOverlay, Tree);
  NodeId UnfinalizedRoot = Structurer.structureRegion(Cfg, *RootOverlay, Tree);
  assert(LoopRoot != InvalidNodeId);
  const StructuredNode *UnfinalizedRootNode = Tree.getNode(UnfinalizedRoot);
  assert(UnfinalizedRootNode != nullptr);
  bool FoundUnfinalizedChildLabel = false;
  for (NodeId ChildId : UnfinalizedRootNode->Children) {
    const StructuredNode *Child = Tree.getNode(ChildId);
    if (Child != nullptr && Child->Kind == StructuredNodeKind::Label &&
        Child->Block == 1) {
      FoundUnfinalizedChildLabel = true;
    }
  }
  assert(FoundUnfinalizedChildLabel);

  SuccessorSnapshot Snapshot = LoopOverlay->snapshotSuccessors();
  assert(Snapshot.Successors.empty());
  assert(Snapshot.NodeSuccessors.empty());
  LoopOverlay->finalize(LoopRoot, Snapshot);
  NodeId RootRoot = Structurer.structureRegion(Cfg, *RootOverlay, Tree);
  const StructuredNode *RootNode = Tree.getNode(RootRoot);
  assert(RootNode != nullptr);
  assert(!RootNode->Children.empty());
  assert(RootNode->Children.front() == LoopRoot);
  for (NodeId ChildId : RootNode->Children) {
    const StructuredNode *Child = Tree.getNode(ChildId);
    assert(Child == nullptr || Child->Kind != StructuredNodeKind::Label ||
           Child->Block != 1);
  }
}
void testRegionSimplifierMovesSkippedTailIntoBranch() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  CFGBlock Tail = block(2, {1});
  Tail.Statements.push_back({41});
  Cfg.addBlock(std::move(Tail));
  CFGBlock Target = block(1, {});
  Target.Terminator = TerminatorKind::Return;
  Target.Statements.push_back({42});
  Cfg.addBlock(std::move(Target));

  StructuredTree Tree;
  StructuredNode Goto;
  Goto.Kind = StructuredNodeKind::Goto;
  Goto.Target = 1;
  NodeId GotoId = Tree.addNode(std::move(Goto));

  StructuredNode IfNode;
  IfNode.Kind = StructuredNodeKind::If;
  IfNode.Block = 0;
  IfNode.Then = GotoId;
  NodeId IfId = Tree.addNode(std::move(IfNode));

  StructuredNode Inner;
  Inner.Kind = StructuredNodeKind::Sequence;
  Inner.Children.push_back(IfId);
  NodeId InnerId = Tree.addNode(std::move(Inner));

  StructuredNode TailLabel;
  TailLabel.Kind = StructuredNodeKind::Label;
  TailLabel.Block = 2;
  NodeId TailLabelId = Tree.addNode(std::move(TailLabel));

  StructuredNode TailBlock;
  TailBlock.Kind = StructuredNodeKind::BasicBlock;
  TailBlock.Block = 2;
  TailBlock.Statements.push_back({41});
  NodeId TailBlockId = Tree.addNode(std::move(TailBlock));

  StructuredNode TailSeq;
  TailSeq.Kind = StructuredNodeKind::Sequence;
  TailSeq.Children = {InnerId, TailLabelId, TailBlockId};
  NodeId TailSeqId = Tree.addNode(std::move(TailSeq));

  StructuredNode TargetLabel;
  TargetLabel.Kind = StructuredNodeKind::Label;
  TargetLabel.Block = 1;
  NodeId TargetLabelId = Tree.addNode(std::move(TargetLabel));

  StructuredNode TargetBlock;
  TargetBlock.Kind = StructuredNodeKind::BasicBlock;
  TargetBlock.Block = 1;
  NodeId TargetBlockId = Tree.addNode(std::move(TargetBlock));

  StructuredNode TargetSeq;
  TargetSeq.Kind = StructuredNodeKind::Sequence;
  TargetSeq.Children = {TargetLabelId, TargetBlockId};
  NodeId TargetSeqId = Tree.addNode(std::move(TargetSeq));

  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;
  Root.Children = {TailSeqId, TargetSeqId};
  Tree.setRoot(Tree.addNode(std::move(Root)));

  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Goto) == 1);
  assert(runRegionSimplifiers(Cfg, Tree, Tree.root()));
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Goto) == 0);

  // The tail moved into the branch and the condition flipped, so the rendered
  // form becomes "if (cond) { T } X:".
  const StructuredNode *RewrittenIf = Tree.getNode(IfId);
  assert(RewrittenIf != nullptr);
  assert(RewrittenIf->Kind == StructuredNodeKind::If);
  assert(RewrittenIf->ConditionNegated);
  assert(RewrittenIf->Children.empty());
  assert(RewrittenIf->Else == InvalidNodeId);
  const StructuredNode *Then = Tree.getNode(RewrittenIf->Then);
  assert(Then != nullptr && Then->Kind == StructuredNodeKind::Sequence);
  assert(Then->Children.size() == 2);
  assert(Then->Children.front() == TailLabelId);
  assert(Then->Children.back() == TailBlockId);

  // The target's label stays right after the If.
  const StructuredNode *RootNode = Tree.getNode(Tree.root());
  assert(RootNode != nullptr);
  assert(std::find(RootNode->Children.begin(), RootNode->Children.end(),
                   TargetSeqId) != RootNode->Children.end());
  const StructuredNode *TargetSeqNode = Tree.getNode(TargetSeqId);
  assert(TargetSeqNode != nullptr && !TargetSeqNode->Children.empty());
  assert(TargetSeqNode->Children.front() == TargetLabelId);
}
void testRegionSimplifierKeepsSharedSkippedTail() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  Cfg.addBlock(branchBlock(3, {2}));
  CFGBlock Tail = block(2, {1});
  Tail.Statements.push_back({41});
  Cfg.addBlock(std::move(Tail));
  // The target is not terminal, so only the move rule is under test here: the
  // exit duplicator declines a region that falls through.
  Cfg.addBlock(block(1, {2}));

  StructuredTree Tree;
  StructuredNode Goto;
  Goto.Kind = StructuredNodeKind::Goto;
  Goto.Target = 1;
  NodeId GotoId = Tree.addNode(std::move(Goto));

  StructuredNode IfNode;
  IfNode.Kind = StructuredNodeKind::If;
  IfNode.Block = 0;
  IfNode.Then = GotoId;
  NodeId IfId = Tree.addNode(std::move(IfNode));

  StructuredNode Inner;
  Inner.Kind = StructuredNodeKind::Sequence;
  Inner.Children.push_back(IfId);
  NodeId InnerId = Tree.addNode(std::move(Inner));

  StructuredNode TailLabel;
  TailLabel.Kind = StructuredNodeKind::Label;
  TailLabel.Block = 2;
  NodeId TailLabelId = Tree.addNode(std::move(TailLabel));

  StructuredNode TailBlock;
  TailBlock.Kind = StructuredNodeKind::BasicBlock;
  TailBlock.Block = 2;
  TailBlock.Statements.push_back({41});
  NodeId TailBlockId = Tree.addNode(std::move(TailBlock));

  StructuredNode TailSeq;
  TailSeq.Kind = StructuredNodeKind::Sequence;
  TailSeq.Children = {InnerId, TailLabelId, TailBlockId};
  NodeId TailSeqId = Tree.addNode(std::move(TailSeq));

  StructuredNode TargetLabel;
  TargetLabel.Kind = StructuredNodeKind::Label;
  TargetLabel.Block = 1;
  NodeId TargetLabelId = Tree.addNode(std::move(TargetLabel));

  StructuredNode TargetBlock;
  TargetBlock.Kind = StructuredNodeKind::BasicBlock;
  TargetBlock.Block = 1;
  NodeId TargetBlockId = Tree.addNode(std::move(TargetBlock));

  StructuredNode TargetSeq;
  TargetSeq.Kind = StructuredNodeKind::Sequence;
  TargetSeq.Children = {TargetLabelId, TargetBlockId};
  NodeId TargetSeqId = Tree.addNode(std::move(TargetSeq));

  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;
  Root.Children = {TailSeqId, TargetSeqId};
  Tree.setRoot(Tree.addNode(std::move(Root)));

  assert(!runRegionSimplifiers(Cfg, Tree, Tree.root()));
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Goto) == 1);

  const StructuredNode *KeptIf = Tree.getNode(IfId);
  assert(KeptIf != nullptr);
  assert(KeptIf->Then == GotoId);
  assert(!KeptIf->ConditionNegated);
  const StructuredNode *TailSeqNode = Tree.getNode(TailSeqId);
  assert(TailSeqNode != nullptr && TailSeqNode->Children.size() == 3);
  assert(TailSeqNode->Children[1] == TailLabelId);
  assert(TailSeqNode->Children[2] == TailBlockId);
}
void testRegionSimplifierMovesTailFromElseBranch() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  CFGBlock Tail = block(2, {1});
  Tail.Statements.push_back({41});
  Cfg.addBlock(std::move(Tail));
  CFGBlock Target = block(1, {});
  Target.Terminator = TerminatorKind::Return;
  Target.Statements.push_back({42});
  Cfg.addBlock(std::move(Target));

  StructuredTree Tree;
  StructuredNode Goto;
  Goto.Kind = StructuredNodeKind::Goto;
  Goto.Target = 1;
  NodeId GotoId = Tree.addNode(std::move(Goto));

  StructuredNode IfNode;
  IfNode.Kind = StructuredNodeKind::If;
  IfNode.Block = 0;
  IfNode.Else = GotoId;
  NodeId IfId = Tree.addNode(std::move(IfNode));

  StructuredNode Inner;
  Inner.Kind = StructuredNodeKind::Sequence;
  Inner.Children.push_back(IfId);
  NodeId InnerId = Tree.addNode(std::move(Inner));

  StructuredNode TailLabel;
  TailLabel.Kind = StructuredNodeKind::Label;
  TailLabel.Block = 2;
  NodeId TailLabelId = Tree.addNode(std::move(TailLabel));

  StructuredNode TailBlock;
  TailBlock.Kind = StructuredNodeKind::BasicBlock;
  TailBlock.Block = 2;
  TailBlock.Statements.push_back({41});
  NodeId TailBlockId = Tree.addNode(std::move(TailBlock));

  StructuredNode TailSeq;
  TailSeq.Kind = StructuredNodeKind::Sequence;
  TailSeq.Children = {InnerId, TailLabelId, TailBlockId};
  NodeId TailSeqId = Tree.addNode(std::move(TailSeq));

  StructuredNode TargetLabel;
  TargetLabel.Kind = StructuredNodeKind::Label;
  TargetLabel.Block = 1;
  NodeId TargetLabelId = Tree.addNode(std::move(TargetLabel));

  StructuredNode TargetBlock;
  TargetBlock.Kind = StructuredNodeKind::BasicBlock;
  TargetBlock.Block = 1;
  NodeId TargetBlockId = Tree.addNode(std::move(TargetBlock));

  StructuredNode TargetSeq;
  TargetSeq.Kind = StructuredNodeKind::Sequence;
  TargetSeq.Children = {TargetLabelId, TargetBlockId};
  NodeId TargetSeqId = Tree.addNode(std::move(TargetSeq));

  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;
  Root.Children = {TailSeqId, TargetSeqId};
  Tree.setRoot(Tree.addNode(std::move(Root)));

  assert(runRegionSimplifiers(Cfg, Tree, Tree.root()));
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Goto) == 0);

  const StructuredNode *RewrittenIf = Tree.getNode(IfId);
  assert(RewrittenIf != nullptr);
  assert(!RewrittenIf->ConditionNegated);
  assert(RewrittenIf->Else == InvalidNodeId);
  const StructuredNode *Then = Tree.getNode(RewrittenIf->Then);
  assert(Then != nullptr && Then->Children.size() == 2);
  assert(Then->Children.front() == TailLabelId);
  assert(Then->Children.back() == TailBlockId);
}
void testRegionSimplifierDuplicatesSmallTerminalExit() {
  StructuredCFG Cfg = buildGuardTailCfg(/*TerminalExit=*/true);
  GuardTailTree Built = buildGuardTailTree({{61}});
  StructuredTree &Tree = Built.Tree;

  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Goto) == 1);
  assert(runRegionSimplifiers(Cfg, Tree, Tree.root()));
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Goto) == 0);

  const StructuredNode *RewrittenIf = Tree.getNode(Built.IfId);
  assert(RewrittenIf != nullptr);
  assert(RewrittenIf->Children.empty());
  assert(RewrittenIf->Else == InvalidNodeId);
  assert(!RewrittenIf->ConditionNegated);
  const StructuredNode *Arm = Tree.getNode(RewrittenIf->Then);
  assert(Arm != nullptr && Arm->Kind == StructuredNodeKind::Sequence);
  assert(Arm->Children.size() == 2);
  assert(Arm->Children[0] != Built.ExitLabelId);
  assert(Arm->Children[1] != Built.ExitBlockId);
  const StructuredNode *CopyLabel = Tree.getNode(Arm->Children[0]);
  assert(CopyLabel != nullptr && CopyLabel->Kind == StructuredNodeKind::Label);
  assert(CopyLabel->Block == 1);
  const StructuredNode *CopyBlock = Tree.getNode(Arm->Children[1]);
  assert(CopyBlock != nullptr &&
         CopyBlock->Kind == StructuredNodeKind::BasicBlock);
  assert(CopyBlock->Block == 1);

  const StructuredNode *KeptExit = Tree.getNode(Built.ExitSeqId);
  assert(KeptExit != nullptr && KeptExit->Children.size() == 2);
  assert(KeptExit->Children[0] == Built.ExitLabelId);
  assert(KeptExit->Children[1] == Built.ExitBlockId);
}
void testRegionSimplifierKeepsNonTerminalExit() {
  StructuredCFG Cfg = buildGuardTailCfg(/*TerminalExit=*/false);
  GuardTailTree Built = buildGuardTailTree({{61}});
  StructuredTree &Tree = Built.Tree;

  assert(!runRegionSimplifiers(Cfg, Tree, Tree.root()));
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Goto) == 1);
  const StructuredNode *KeptIf = Tree.getNode(Built.IfId);
  assert(KeptIf != nullptr && KeptIf->Then != InvalidNodeId);
  const StructuredNode *KeptArm = Tree.getNode(KeptIf->Then);
  assert(KeptArm != nullptr && KeptArm->Kind == StructuredNodeKind::Goto);
}
void testRegionSimplifierKeepsLargeExit() {
  StructuredCFG Cfg = buildGuardTailCfg(/*TerminalExit=*/true);
  std::vector<PayloadId> Statements;
  for (PayloadId Id = 0; Id < 9; ++Id) {
    Statements.push_back(Id);
  }
  GuardTailTree Built = buildGuardTailTree(Statements);
  StructuredTree &Tree = Built.Tree;

  assert(!runRegionSimplifiers(Cfg, Tree, Tree.root()));
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Goto) == 1);
}
void testRegionSimplifierKeepsTodoExit() {
  StructuredCFG Cfg = buildGuardTailCfg(/*TerminalExit=*/true);
  Cfg.setPayloadTodoHook([](PayloadRef Ref) { return Ref.Id == 61; });
  GuardTailTree Built = buildGuardTailTree({{61}});
  StructuredTree &Tree = Built.Tree;

  assert(!runRegionSimplifiers(Cfg, Tree, Tree.root()));
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Goto) == 1);
}
void testRegionSimplifierKeepsSideEffectExit() {
  StructuredCFG Cfg = buildGuardTailCfg(/*TerminalExit=*/true);
  Cfg.setPayloadSideEffectHook([](PayloadRef Ref) { return Ref.Id == 61; });
  GuardTailTree Built = buildGuardTailTree({{61}});
  StructuredTree &Tree = Built.Tree;

  assert(!runRegionSimplifiers(Cfg, Tree, Tree.root()));
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Goto) == 1);
}
void testRegionSimplifierDuplicatesPureExitWithFalseSideEffectHook() {
  StructuredCFG Cfg = buildGuardTailCfg(/*TerminalExit=*/true);
  Cfg.setPayloadSideEffectHook([](PayloadRef) { return false; });
  GuardTailTree Built = buildGuardTailTree({{61}});
  StructuredTree &Tree = Built.Tree;

  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Goto) == 1);
  assert(runRegionSimplifiers(Cfg, Tree, Tree.root()));
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Goto) == 0);
}

namespace {

NodeId addTestLabel(StructuredTree &Tree, BlockId Block) {
  StructuredNode Label;
  Label.Kind = StructuredNodeKind::Label;
  Label.Block = Block;
  return Tree.addNode(std::move(Label));
}

NodeId addTestBlock(StructuredTree &Tree, BlockId Block) {
  StructuredNode Node;
  Node.Kind = StructuredNodeKind::BasicBlock;
  Node.Block = Block;
  return Tree.addNode(std::move(Node));
}

NodeId addTestSequence(StructuredTree &Tree, std::vector<NodeId> Children) {
  StructuredNode Node;
  Node.Kind = StructuredNodeKind::Sequence;
  Node.Children = std::move(Children);
  return Tree.addNode(std::move(Node));
}

struct CrossOuterIfTree {
  StructuredTree Tree;
  NodeId OuterIfId = InvalidNodeId;
  NodeId InnerIfId = InvalidNodeId;
  NodeId GotoId = InvalidNodeId;
  NodeId InnerArmId = InvalidNodeId;
  NodeId OtherArmId = InvalidNodeId;
  NodeId TailLabel2 = InvalidNodeId;
  NodeId TailBlock2 = InvalidNodeId;
  NodeId TailLabel3 = InvalidNodeId;
  NodeId TailBlock3 = InvalidNodeId;
  NodeId TargetLabelId = InvalidNodeId;
  NodeId TargetBlockId = InvalidNodeId;
};

CrossOuterIfTree buildCrossOuterIfTree(bool InnerInOuterElse) {
  CrossOuterIfTree Built;
  StructuredTree &Tree = Built.Tree;

  Built.GotoId = Tree.addNode(makeGotoNode(4));
  StructuredNode InnerIf;
  InnerIf.Kind = StructuredNodeKind::If;
  InnerIf.Block = 1;
  InnerIf.Condition = PayloadRef{11};
  InnerIf.Then = Built.GotoId;
  Built.InnerIfId = Tree.addNode(std::move(InnerIf));

  Built.InnerArmId = addTestSequence(Tree, {Built.InnerIfId});
  NodeId OtherBlock = addTestBlock(Tree, 5);
  Built.OtherArmId = addTestSequence(Tree, {OtherBlock});

  StructuredNode OuterIf;
  OuterIf.Kind = StructuredNodeKind::If;
  OuterIf.Block = 0;
  OuterIf.Condition = PayloadRef{10};
  if (InnerInOuterElse) {
    OuterIf.Then = Built.OtherArmId;
    OuterIf.Else = Built.InnerArmId;
  } else {
    OuterIf.Then = Built.InnerArmId;
    OuterIf.Else = Built.OtherArmId;
  }
  Built.OuterIfId = Tree.addNode(std::move(OuterIf));

  Built.TailLabel2 = addTestLabel(Tree, 2);
  Built.TailBlock2 = addTestBlock(Tree, 2);
  Built.TailLabel3 = addTestLabel(Tree, 3);
  Built.TailBlock3 = addTestBlock(Tree, 3);
  Built.TargetLabelId = addTestLabel(Tree, 4);
  Built.TargetBlockId = addTestBlock(Tree, 4);
  NodeId Root = addTestSequence(
      Tree, {Built.OuterIfId, Built.TailLabel2, Built.TailBlock2,
             Built.TailLabel3, Built.TailBlock3, Built.TargetLabelId,
             Built.TargetBlockId});
  Tree.setRoot(Root);
  return Built;
}

StructuredCFG buildCrossOuterIfCfg(bool SharedEntry, bool MiddleEntry,
                                   bool TerminalTarget) {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 5}));
  Cfg.addBlock(branchBlock(1, {4, 2}));
  Cfg.addBlock(block(2, {3}));
  Cfg.addBlock(block(3, {4}));
  if (TerminalTarget) {
    Cfg.addBlock(block(4, {}));
  } else {
    // Keep the target non-terminal and last in the tree so ExitDuplicator
    // declines instead of hiding an IfSkipTail rejection.
    Cfg.addBlock(block(4, {1}));
  }
  if (SharedEntry) {
    Cfg.addBlock(block(5, {2}));
  } else if (MiddleEntry) {
    Cfg.addBlock(block(5, {3}));
  } else {
    Cfg.addBlock(block(5, {4}));
  }
  return Cfg;
}

void assertCrossOuterIfTailStayed(const CrossOuterIfTree &Built) {
  const StructuredTree &Tree = Built.Tree;
  const StructuredNode *Root = Tree.getNode(Tree.root());
  assert(Root != nullptr);
  assert(Root->Children.size() == 7);
  assert(Root->Children.front() == Built.OuterIfId);
  const StructuredNode *InnerIf = Tree.getNode(Built.InnerIfId);
  assert(InnerIf != nullptr);
  assert(InnerIf->Then == Built.GotoId);
  assert(!InnerIf->ConditionNegated);
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Goto) == 1);
}

} // namespace

void testRegionSimplifierTurnsInfiniteLoopExitGotoIntoBreak() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {}));

  StructuredTree Tree;
  NodeId GotoA = Tree.addNode(makeGotoNode(1));
  NodeId GotoB = Tree.addNode(makeGotoNode(1));
  NodeId LoopBody = addTestSequence(Tree, {GotoA, GotoB});
  StructuredNode Loop;
  Loop.Kind = StructuredNodeKind::InfiniteLoop;
  Loop.Block = 0;
  Loop.Body = LoopBody;
  NodeId LoopId = Tree.addNode(std::move(Loop));
  NodeId TargetLabel = addTestLabel(Tree, 1);
  NodeId TargetBlock = addTestBlock(Tree, 1);
  NodeId TargetSeq = addTestSequence(Tree, {TargetLabel, TargetBlock});
  NodeId Root = addTestSequence(Tree, {LoopId, TargetSeq});
  Tree.setRoot(Root);

  assert(treeKindCount(Tree, Root, StructuredNodeKind::Goto) == 2);
  assert(runRegionSimplifiers(Cfg, Tree, Root));
  assert(treeKindCount(Tree, Root, StructuredNodeKind::Goto) == 0);
  assert(treeKindCount(Tree, Root, StructuredNodeKind::Break) == 2);
  for (NodeId Id : {GotoA, GotoB}) {
    const StructuredNode *Node = Tree.getNode(Id);
    assert(Node != nullptr);
    assert(Node->Kind == StructuredNodeKind::Break);
    assert(Node->Target == InvalidBlockId);
  }
}

void testRegionSimplifierTurnsInfiniteLoopExitGotoIntoBreakAfterSwitchBreak() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {1, 2}));
  Cfg.addBlock(block(1, {}));
  Cfg.addBlock(block(2, {}));

  StructuredTree Tree;
  NodeId GotoId = Tree.addNode(makeGotoNode(1));
  NodeId LoopBody = addTestSequence(Tree, {GotoId});
  StructuredNode Loop;
  Loop.Kind = StructuredNodeKind::InfiniteLoop;
  Loop.Block = 2;
  Loop.Body = LoopBody;
  NodeId LoopId = Tree.addNode(std::move(Loop));

  StructuredNode SwitchBreak;
  SwitchBreak.Kind = StructuredNodeKind::Break;
  SwitchBreak.Target = InvalidBlockId;
  NodeId SwitchBreakId = Tree.addNode(std::move(SwitchBreak));
  NodeId CaseBody = addTestSequence(Tree, {LoopId, SwitchBreakId});

  StructuredNode Switch;
  Switch.Kind = StructuredNodeKind::Switch;
  Switch.Block = 0;
  Switch.Condition = PayloadRef{0};
  Switch.DefaultTarget = 2;
  Switch.StructuredCases.push_back({PayloadRef{1}, 2, CaseBody});
  NodeId SwitchId = Tree.addNode(std::move(Switch));

  NodeId TargetLabel = addTestLabel(Tree, 1);
  NodeId TargetBlock = addTestBlock(Tree, 1);
  NodeId TargetSeq = addTestSequence(Tree, {TargetLabel, TargetBlock});
  NodeId Root = addTestSequence(Tree, {SwitchId, TargetSeq});
  Tree.setRoot(Root);

  assert(treeKindCount(Tree, Root, StructuredNodeKind::Goto) == 1);
  assert(treeKindCount(Tree, Root, StructuredNodeKind::Break) == 1);
  assert(runRegionSimplifiers(Cfg, Tree, Root));
  assert(treeKindCount(Tree, Root, StructuredNodeKind::Goto) == 0);
  assert(treeKindCount(Tree, Root, StructuredNodeKind::Break) == 2);
  const StructuredNode *RewrittenGoto = Tree.getNode(GotoId);
  assert(RewrittenGoto != nullptr);
  assert(RewrittenGoto->Kind == StructuredNodeKind::Break);
  assert(RewrittenGoto->Target == InvalidBlockId);
  const StructuredNode *KeptBreak = Tree.getNode(SwitchBreakId);
  assert(KeptBreak != nullptr);
  assert(KeptBreak->Kind == StructuredNodeKind::Break);
  assert(KeptBreak->Target == InvalidBlockId);
}

void testRegionSimplifierInfiniteLoopBreakRejectsSwitchBreakUnderOuterLoop() {
  for (StructuredNodeKind OuterKind :
       {StructuredNodeKind::While, StructuredNodeKind::InfiniteLoop}) {
    StructuredCFG Cfg;
    Cfg.addBlock(switchBlock(0, {1, 2}));
    Cfg.addBlock(block(1, {}));
    Cfg.addBlock(block(2, {}));

    StructuredTree Tree;
    NodeId GotoId = Tree.addNode(makeGotoNode(1));
    NodeId LoopBody = addTestSequence(Tree, {GotoId});
    StructuredNode InnerLoop;
    InnerLoop.Kind = StructuredNodeKind::InfiniteLoop;
    InnerLoop.Block = 2;
    InnerLoop.Body = LoopBody;
    NodeId LoopId = Tree.addNode(std::move(InnerLoop));

    StructuredNode SwitchBreak;
    SwitchBreak.Kind = StructuredNodeKind::Break;
    SwitchBreak.Target = InvalidBlockId;
    NodeId SwitchBreakId = Tree.addNode(std::move(SwitchBreak));
    NodeId CaseBody = addTestSequence(Tree, {LoopId, SwitchBreakId});

    StructuredNode Switch;
    Switch.Kind = StructuredNodeKind::Switch;
    Switch.Block = 0;
    Switch.Condition = PayloadRef{0};
    Switch.DefaultTarget = 2;
    Switch.StructuredCases.push_back({PayloadRef{1}, 2, CaseBody});
    NodeId SwitchId = Tree.addNode(std::move(Switch));

    StructuredNode OuterLoop;
    OuterLoop.Kind = OuterKind;
    OuterLoop.Block = 0;
    if (OuterKind == StructuredNodeKind::While) {
      OuterLoop.Condition = PayloadRef{2};
    }
    OuterLoop.Body = addTestSequence(Tree, {SwitchId});
    NodeId OuterLoopId = Tree.addNode(std::move(OuterLoop));

    NodeId TargetLabel = addTestLabel(Tree, 1);
    NodeId TargetBlock = addTestBlock(Tree, 1);
    NodeId TargetSeq = addTestSequence(Tree, {TargetLabel, TargetBlock});
    NodeId Root = addTestSequence(Tree, {OuterLoopId, TargetSeq});
    Tree.setRoot(Root);

    assert(!runRegionSimplifiers(Cfg, Tree, Root));
    assert(treeKindCount(Tree, Root, StructuredNodeKind::Goto) == 1);
    assert(treeKindCount(Tree, Root, StructuredNodeKind::Break) == 1);
    const StructuredNode *KeptGoto = Tree.getNode(GotoId);
    assert(KeptGoto != nullptr);
    assert(KeptGoto->Kind == StructuredNodeKind::Goto);
    assert(KeptGoto->Target == 1);
    const StructuredNode *KeptBreak = Tree.getNode(SwitchBreakId);
    assert(KeptBreak != nullptr);
    assert(KeptBreak->Kind == StructuredNodeKind::Break);
    assert(KeptBreak->Target == InvalidBlockId);
  }
}

void testRegionSimplifierInfiniteLoopBreakRejectsSwitchBreakWithFollowingNode() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {1, 2}));
  Cfg.addBlock(block(1, {}));
  Cfg.addBlock(block(2, {}));
  Cfg.addBlock(block(3, {}));

  StructuredTree Tree;
  NodeId GotoId = Tree.addNode(makeGotoNode(1));
  NodeId LoopBody = addTestSequence(Tree, {GotoId});
  StructuredNode Loop;
  Loop.Kind = StructuredNodeKind::InfiniteLoop;
  Loop.Block = 2;
  Loop.Body = LoopBody;
  NodeId LoopId = Tree.addNode(std::move(Loop));

  StructuredNode SwitchBreak;
  SwitchBreak.Kind = StructuredNodeKind::Break;
  SwitchBreak.Target = InvalidBlockId;
  NodeId SwitchBreakId = Tree.addNode(std::move(SwitchBreak));
  NodeId FollowingBlock = addTestBlock(Tree, 3);
  NodeId CaseBody =
      addTestSequence(Tree, {LoopId, SwitchBreakId, FollowingBlock});

  StructuredNode Switch;
  Switch.Kind = StructuredNodeKind::Switch;
  Switch.Block = 0;
  Switch.Condition = PayloadRef{0};
  Switch.DefaultTarget = 2;
  Switch.StructuredCases.push_back({PayloadRef{1}, 2, CaseBody});
  NodeId SwitchId = Tree.addNode(std::move(Switch));

  NodeId TargetLabel = addTestLabel(Tree, 1);
  NodeId TargetBlock = addTestBlock(Tree, 1);
  NodeId TargetSeq = addTestSequence(Tree, {TargetLabel, TargetBlock});
  NodeId Root = addTestSequence(Tree, {SwitchId, TargetSeq});
  Tree.setRoot(Root);

  assert(!runRegionSimplifiers(Cfg, Tree, Root));
  assert(treeKindCount(Tree, Root, StructuredNodeKind::Goto) == 1);
  assert(treeKindCount(Tree, Root, StructuredNodeKind::Break) == 1);
  const StructuredNode *KeptGoto = Tree.getNode(GotoId);
  assert(KeptGoto != nullptr);
  assert(KeptGoto->Kind == StructuredNodeKind::Goto);
  assert(KeptGoto->Target == 1);
  const StructuredNode *KeptCase = Tree.getNode(CaseBody);
  assert(KeptCase != nullptr && KeptCase->Children.size() == 3);
  assert(KeptCase->Children[2] == FollowingBlock);
}

void testRegionSimplifierInfiniteLoopBreakRejectsNestedScopes() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {}));

  StructuredTree Tree;
  NodeId WhileGoto = Tree.addNode(makeGotoNode(1));
  NodeId WhileBody = addTestSequence(Tree, {WhileGoto});
  StructuredNode WhileNode;
  WhileNode.Kind = StructuredNodeKind::While;
  WhileNode.Block = 2;
  WhileNode.Condition = PayloadRef{0};
  WhileNode.Body = WhileBody;
  NodeId WhileId = Tree.addNode(std::move(WhileNode));

  NodeId DoWhileGoto = Tree.addNode(makeGotoNode(1));
  NodeId DoWhileBody = addTestSequence(Tree, {DoWhileGoto});
  StructuredNode DoWhileNode;
  DoWhileNode.Kind = StructuredNodeKind::DoWhile;
  DoWhileNode.Block = 3;
  DoWhileNode.Condition = PayloadRef{1};
  DoWhileNode.Body = DoWhileBody;
  NodeId DoWhileId = Tree.addNode(std::move(DoWhileNode));

  NodeId InnerLoopGoto = Tree.addNode(makeGotoNode(1));
  NodeId InnerLoopBody = addTestSequence(Tree, {InnerLoopGoto});
  StructuredNode InnerLoopNode;
  InnerLoopNode.Kind = StructuredNodeKind::InfiniteLoop;
  InnerLoopNode.Block = 4;
  InnerLoopNode.Body = InnerLoopBody;
  NodeId InnerLoopId = Tree.addNode(std::move(InnerLoopNode));

  NodeId SwitchGoto = Tree.addNode(makeGotoNode(1));
  NodeId SwitchBody = addTestSequence(Tree, {SwitchGoto});
  StructuredNode SwitchNode;
  SwitchNode.Kind = StructuredNodeKind::Switch;
  SwitchNode.Block = 5;
  SwitchNode.Condition = PayloadRef{2};
  SwitchNode.Default = SwitchBody;
  NodeId SwitchId = Tree.addNode(std::move(SwitchNode));

  NodeId OuterBody =
      addTestSequence(Tree, {WhileId, DoWhileId, InnerLoopId, SwitchId});
  StructuredNode OuterLoop;
  OuterLoop.Kind = StructuredNodeKind::InfiniteLoop;
  OuterLoop.Block = 0;
  OuterLoop.Body = OuterBody;
  NodeId OuterLoopId = Tree.addNode(std::move(OuterLoop));
  NodeId TargetLabel = addTestLabel(Tree, 1);
  NodeId TargetBlock = addTestBlock(Tree, 1);
  NodeId TargetSeq = addTestSequence(Tree, {TargetLabel, TargetBlock});
  NodeId Root = addTestSequence(Tree, {OuterLoopId, TargetSeq});
  Tree.setRoot(Root);

  assert(!runRegionSimplifiers(Cfg, Tree, Root));
  assert(treeKindCount(Tree, Root, StructuredNodeKind::Goto) == 4);
  assert(treeKindCount(Tree, Root, StructuredNodeKind::Break) == 0);
  for (NodeId Id : {WhileGoto, DoWhileGoto, InnerLoopGoto, SwitchGoto}) {
    const StructuredNode *Node = Tree.getNode(Id);
    assert(Node != nullptr);
    assert(Node->Kind == StructuredNodeKind::Goto);
    assert(Node->Target == 1);
  }
}

void testRegionSimplifierMovesTailAcrossOuterIfThen() {
  CrossOuterIfTree Built = buildCrossOuterIfTree(/*InnerInOuterElse=*/false);
  StructuredCFG Cfg =
      buildCrossOuterIfCfg(/*SharedEntry=*/false, /*MiddleEntry=*/false,
                           /*TerminalTarget=*/true);
  StructuredTree &Tree = Built.Tree;

  assert(runRegionSimplifiers(Cfg, Tree, Tree.root()));
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Goto) == 0);

  const StructuredNode *RewrittenIf = Tree.getNode(Built.InnerIfId);
  assert(RewrittenIf != nullptr);
  assert(RewrittenIf->Kind == StructuredNodeKind::If);
  assert(RewrittenIf->ConditionNegated);
  assert(RewrittenIf->Else == InvalidNodeId);
  assert(RewrittenIf->Children.empty());
  const StructuredNode *Then = Tree.getNode(RewrittenIf->Then);
  assert(Then != nullptr && Then->Kind == StructuredNodeKind::Sequence);
  assert(Then->Children.size() == 4);
  assert(Then->Children[0] == Built.TailLabel2);
  assert(Then->Children[1] == Built.TailBlock2);
  assert(Then->Children[2] == Built.TailLabel3);
  assert(Then->Children[3] == Built.TailBlock3);

  const StructuredNode *Root = Tree.getNode(Tree.root());
  assert(Root != nullptr);
  assert(Root->Children.size() == 3);
  assert(Root->Children.front() == Built.OuterIfId);
  assert(Root->Children[1] == Built.TargetLabelId);
  assert(Root->Children[2] == Built.TargetBlockId);
  const StructuredNode *OuterIf = Tree.getNode(Built.OuterIfId);
  assert(OuterIf != nullptr);
  assert(OuterIf->Then == Built.InnerArmId);
  assert(OuterIf->Else == Built.OtherArmId);
}

void testRegionSimplifierMovesTailAcrossOuterIfElse() {
  CrossOuterIfTree Built = buildCrossOuterIfTree(/*InnerInOuterElse=*/true);
  StructuredCFG Cfg =
      buildCrossOuterIfCfg(/*SharedEntry=*/false, /*MiddleEntry=*/false,
                           /*TerminalTarget=*/true);
  StructuredTree &Tree = Built.Tree;

  assert(runRegionSimplifiers(Cfg, Tree, Tree.root()));
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Goto) == 0);

  const StructuredNode *RewrittenIf = Tree.getNode(Built.InnerIfId);
  assert(RewrittenIf != nullptr);
  assert(RewrittenIf->ConditionNegated);
  const StructuredNode *Then = Tree.getNode(RewrittenIf->Then);
  assert(Then != nullptr && Then->Children.size() == 4);
  assert(Then->Children.front() == Built.TailLabel2);
  assert(Then->Children.back() == Built.TailBlock3);
  const StructuredNode *OuterIf = Tree.getNode(Built.OuterIfId);
  assert(OuterIf != nullptr);
  assert(OuterIf->Then == Built.OtherArmId);
  assert(OuterIf->Else == Built.InnerArmId);
}

void testRegionSimplifierKeepsTailAcrossLoop() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  Cfg.addBlock(branchBlock(1, {4, 2}));
  Cfg.addBlock(block(2, {3}));
  Cfg.addBlock(block(3, {4}));
  Cfg.addBlock(block(4, {1}));

  StructuredTree Tree;
  NodeId GotoId = Tree.addNode(makeGotoNode(4));
  StructuredNode InnerIf;
  InnerIf.Kind = StructuredNodeKind::If;
  InnerIf.Block = 1;
  InnerIf.Condition = PayloadRef{11};
  InnerIf.Then = GotoId;
  NodeId InnerIfId = Tree.addNode(std::move(InnerIf));
  NodeId InnerArm = addTestSequence(Tree, {InnerIfId});
  StructuredNode Loop;
  Loop.Kind = StructuredNodeKind::While;
  Loop.Block = 0;
  Loop.Condition = PayloadRef{10};
  Loop.Body = InnerArm;
  NodeId LoopId = Tree.addNode(std::move(Loop));

  NodeId TailLabel2 = addTestLabel(Tree, 2);
  NodeId TailBlock2 = addTestBlock(Tree, 2);
  NodeId TailLabel3 = addTestLabel(Tree, 3);
  NodeId TailBlock3 = addTestBlock(Tree, 3);
  NodeId TargetLabel = addTestLabel(Tree, 4);
  NodeId TargetBlock = addTestBlock(Tree, 4);
  NodeId Root = addTestSequence(
      Tree, {LoopId, TailLabel2, TailBlock2, TailLabel3, TailBlock3,
             TargetLabel, TargetBlock});
  Tree.setRoot(Root);

  assert(!runRegionSimplifiers(Cfg, Tree, Root));
  const StructuredNode *RootNode = Tree.getNode(Root);
  assert(RootNode != nullptr && RootNode->Children.size() == 7);
  const StructuredNode *KeptIf = Tree.getNode(InnerIfId);
  assert(KeptIf != nullptr);
  assert(KeptIf->Then == GotoId);
  assert(!KeptIf->ConditionNegated);
  assert(treeKindCount(Tree, Root, StructuredNodeKind::Goto) == 1);
}

void testRegionSimplifierKeepsTailAcrossSwitch() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {6, 2}));
  Cfg.addBlock(branchBlock(1, {4, 2}));
  Cfg.addBlock(block(2, {3}));
  Cfg.addBlock(block(3, {4}));
  Cfg.addBlock(block(4, {1}));
  Cfg.addBlock(block(6, {}));

  StructuredTree Tree;
  NodeId GotoId = Tree.addNode(makeGotoNode(4));
  StructuredNode InnerIf;
  InnerIf.Kind = StructuredNodeKind::If;
  InnerIf.Block = 1;
  InnerIf.Condition = PayloadRef{11};
  InnerIf.Then = GotoId;
  NodeId InnerIfId = Tree.addNode(std::move(InnerIf));
  NodeId InnerArm = addTestSequence(Tree, {InnerIfId});

  NodeId CaseBlock = addTestBlock(Tree, 6);
  NodeId CaseBody = addTestSequence(Tree, {CaseBlock});
  StructuredNode Switch;
  Switch.Kind = StructuredNodeKind::Switch;
  Switch.Block = 0;
  Switch.Condition = PayloadRef{10};
  Switch.DefaultTarget = 2;
  Switch.Default = InnerArm;
  Switch.StructuredCases.push_back({PayloadRef{12}, 6, CaseBody});
  NodeId SwitchId = Tree.addNode(std::move(Switch));

  NodeId TailLabel2 = addTestLabel(Tree, 2);
  NodeId TailBlock2 = addTestBlock(Tree, 2);
  NodeId TailLabel3 = addTestLabel(Tree, 3);
  NodeId TailBlock3 = addTestBlock(Tree, 3);
  NodeId TargetLabel = addTestLabel(Tree, 4);
  NodeId TargetBlock = addTestBlock(Tree, 4);
  NodeId Root = addTestSequence(
      Tree, {SwitchId, TailLabel2, TailBlock2, TailLabel3, TailBlock3,
             TargetLabel, TargetBlock});
  Tree.setRoot(Root);

  assert(!runRegionSimplifiers(Cfg, Tree, Root));
  const StructuredNode *RootNode = Tree.getNode(Root);
  assert(RootNode != nullptr && RootNode->Children.size() == 7);
  const StructuredNode *KeptIf = Tree.getNode(InnerIfId);
  assert(KeptIf != nullptr);
  assert(KeptIf->Then == GotoId);
  assert(!KeptIf->ConditionNegated);
  assert(treeKindCount(Tree, Root, StructuredNodeKind::Goto) == 1);
}

void testRegionSimplifierKeepsSharedTailAcrossOuterIf() {
  CrossOuterIfTree Built = buildCrossOuterIfTree(/*InnerInOuterElse=*/false);
  StructuredCFG Cfg =
      buildCrossOuterIfCfg(/*SharedEntry=*/true, /*MiddleEntry=*/false,
                           /*TerminalTarget=*/false);

  assert(!runRegionSimplifiers(Cfg, Built.Tree, Built.Tree.root()));
  assertCrossOuterIfTailStayed(Built);
}

void testRegionSimplifierKeepsMiddleEnteredTailAcrossOuterIf() {
  CrossOuterIfTree Built = buildCrossOuterIfTree(/*InnerInOuterElse=*/false);
  StructuredCFG Cfg =
      buildCrossOuterIfCfg(/*SharedEntry=*/false, /*MiddleEntry=*/true,
                           /*TerminalTarget=*/false);

  assert(!runRegionSimplifiers(Cfg, Built.Tree, Built.Tree.root()));
  assertCrossOuterIfTailStayed(Built);
}

void testRegionSimplifierRemovesSwitchDefaultFallthroughGoto() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {1, 2}));
  Cfg.addBlock(block(1, {}));
  Cfg.addBlock(block(2, {}));

  StructuredTree Tree;
  NodeId GotoId = Tree.addNode(makeGotoNode(1));
  NodeId CaseBlock = addTestBlock(Tree, 2);
  NodeId CaseBody = addTestSequence(Tree, {CaseBlock});
  StructuredNode Switch;
  Switch.Kind = StructuredNodeKind::Switch;
  Switch.Block = 0;
  Switch.Condition = PayloadRef{0};
  Switch.DefaultTarget = 1;
  Switch.Default = GotoId;
  Switch.StructuredCases.push_back({PayloadRef{1}, 2, CaseBody});
  NodeId SwitchId = Tree.addNode(std::move(Switch));
  NodeId TargetLabel = addTestLabel(Tree, 1);
  NodeId TargetBlock = addTestBlock(Tree, 1);
  NodeId TargetSeq = addTestSequence(Tree, {TargetLabel, TargetBlock});
  NodeId Root = addTestSequence(Tree, {SwitchId, TargetSeq});
  Tree.setRoot(Root);

  assert(treeKindCount(Tree, Root, StructuredNodeKind::Goto) == 1);
  assert(runRegionSimplifiers(Cfg, Tree, Root));
  assert(treeKindCount(Tree, Root, StructuredNodeKind::Goto) == 0);
  const StructuredNode *SwitchAfter = Tree.getNode(SwitchId);
  assert(SwitchAfter != nullptr);
  assert(SwitchAfter->Default != InvalidNodeId);
  const StructuredNode *Default = Tree.getNode(SwitchAfter->Default);
  assert(Default != nullptr);
  assert(Default->Kind == StructuredNodeKind::Sequence);
  assert(Default->Children.empty());
  assert(SwitchAfter->StructuredCases.size() == 1);
  assert(SwitchAfter->StructuredCases.front().Body == CaseBody);
}

void testRegionSimplifierRemovesSequenceWrappedSwitchDefaultFallthroughGoto() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {1, 2}));
  Cfg.addBlock(block(1, {}));
  Cfg.addBlock(block(2, {}));

  StructuredTree Tree;
  NodeId GotoId = Tree.addNode(makeGotoNode(1));
  NodeId DefaultSeq = addTestSequence(Tree, {GotoId});
  NodeId CaseBlock = addTestBlock(Tree, 2);
  NodeId CaseBody = addTestSequence(Tree, {CaseBlock});
  StructuredNode Switch;
  Switch.Kind = StructuredNodeKind::Switch;
  Switch.Block = 0;
  Switch.Condition = PayloadRef{0};
  Switch.DefaultTarget = 1;
  Switch.Default = DefaultSeq;
  Switch.StructuredCases.push_back({PayloadRef{1}, 2, CaseBody});
  NodeId SwitchId = Tree.addNode(std::move(Switch));
  NodeId TargetLabel = addTestLabel(Tree, 1);
  NodeId TargetBlock = addTestBlock(Tree, 1);
  NodeId TargetSeq = addTestSequence(Tree, {TargetLabel, TargetBlock});
  NodeId Root = addTestSequence(Tree, {SwitchId, TargetSeq});
  Tree.setRoot(Root);

  assert(treeKindCount(Tree, Root, StructuredNodeKind::Goto) == 1);
  assert(runRegionSimplifiers(Cfg, Tree, Root));
  assert(treeKindCount(Tree, Root, StructuredNodeKind::Goto) == 0);
  const StructuredNode *Default = Tree.getNode(DefaultSeq);
  assert(Default != nullptr);
  assert(Default->Kind == StructuredNodeKind::Sequence);
  assert(Default->Children.empty());
}

void testRegionSimplifierKeepsSwitchCaseFallthroughGoto() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {1, 2}));
  Cfg.addBlock(block(1, {}));
  Cfg.addBlock(block(2, {}));

  StructuredTree Tree;
  NodeId GotoId = Tree.addNode(makeGotoNode(1));
  NodeId CaseBody = addTestSequence(Tree, {GotoId});
  StructuredNode Switch;
  Switch.Kind = StructuredNodeKind::Switch;
  Switch.Block = 0;
  Switch.Condition = PayloadRef{0};
  Switch.DefaultTarget = 2;
  Switch.StructuredCases.push_back({PayloadRef{1}, 2, CaseBody});
  NodeId SwitchId = Tree.addNode(std::move(Switch));
  NodeId TargetLabel = addTestLabel(Tree, 1);
  NodeId TargetBlock = addTestBlock(Tree, 1);
  NodeId TargetSeq = addTestSequence(Tree, {TargetLabel, TargetBlock});
  NodeId Root = addTestSequence(Tree, {SwitchId, TargetSeq});
  Tree.setRoot(Root);

  assert(!runRegionSimplifiers(Cfg, Tree, Root));
  assert(treeKindCount(Tree, Root, StructuredNodeKind::Goto) == 1);
  const StructuredNode *KeptGoto = Tree.getNode(GotoId);
  assert(KeptGoto != nullptr);
  assert(KeptGoto->Kind == StructuredNodeKind::Goto);
  assert(KeptGoto->Target == 1);
  const StructuredNode *KeptCase = Tree.getNode(CaseBody);
  assert(KeptCase != nullptr && KeptCase->Children.size() == 1);
  assert(KeptCase->Children.front() == GotoId);
}

void testRegionSimplifierKeepsSharedSwitchDefaultFallthroughGoto() {
  for (bool ShareBody : {true, false}) {
    StructuredCFG Cfg;
    Cfg.addBlock(switchBlock(0, {1, 2}));
    Cfg.addBlock(block(1, {}));
    Cfg.addBlock(block(2, {}));

    StructuredTree Tree;
    NodeId GotoId = Tree.addNode(makeGotoNode(1));
    NodeId CaseBody = addTestSequence(Tree, {addTestBlock(Tree, 2)});
    StructuredNode Switch;
    Switch.Kind = StructuredNodeKind::Switch;
    Switch.Block = 0;
    Switch.Condition = PayloadRef{0};
    Switch.DefaultTarget = 1;
    Switch.Default = GotoId;
    if (ShareBody) {
      Switch.StructuredCases.push_back({PayloadRef{1}, 2, GotoId});
    } else {
      Switch.StructuredCases.push_back({PayloadRef{1}, 1, CaseBody});
    }
    NodeId SwitchId = Tree.addNode(std::move(Switch));
    NodeId TargetLabel = addTestLabel(Tree, 1);
    NodeId TargetBlock = addTestBlock(Tree, 1);
    NodeId TargetSeq = addTestSequence(Tree, {TargetLabel, TargetBlock});
    NodeId Root = addTestSequence(Tree, {SwitchId, TargetSeq});
    Tree.setRoot(Root);

    assert(!runRegionSimplifiers(Cfg, Tree, Root));
    // treeKindCount walks both Default and StructuredCases.Body, so a shared
    // body node is visited twice.
    const unsigned ExpectedGotos = ShareBody ? 2 : 1;
    assert(treeKindCount(Tree, Root, StructuredNodeKind::Goto) ==
           ExpectedGotos);
    const StructuredNode *KeptGoto = Tree.getNode(GotoId);
    assert(KeptGoto != nullptr);
    assert(KeptGoto->Kind == StructuredNodeKind::Goto);
    assert(KeptGoto->Target == 1);
    const StructuredNode *SwitchAfter = Tree.getNode(SwitchId);
    assert(SwitchAfter != nullptr);
    assert(SwitchAfter->Default == GotoId);
  }
}

namespace {

unsigned countRegionsOfKind(const RegionTree &Regions, RegionKind Kind) {
  unsigned Count = 0;
  for (const Region &Region : Regions.regions()) {
    if (Region.Kind == Kind) {
      ++Count;
    }
  }
  return Count;
}

} // namespace

void testRegionIdentifierCreatesAcyclicDiamondRegion() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  Cfg.addBlock(block(1, {3}));
  Cfg.addBlock(block(2, {3}));
  Cfg.addBlock(block(3, {}));

  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  assert(Regions.root() != InvalidRegionId);
  assert(countRegionsOfKind(Regions, RegionKind::Acyclic) > 0);
  for (const Region &Region : Regions.regions()) {
    if (Region.Kind != RegionKind::Acyclic) {
      continue;
    }
    assert(Region.Head != InvalidBlockId);
    assert(std::find(Region.Blocks.begin(), Region.Blocks.end(), Region.Head) !=
           Region.Blocks.end());
    assert(Region.Blocks.size() >= 2);
  }
}

void testRegionIdentifierSkipsAcyclicRegionContainingSyntheticGoto() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  CFGBlock Synthetic = block(1, {2});
  Synthetic.Origin = CFGBlockOrigin::Synthetic;
  Synthetic.CopyKind = CFGBlockCopyKind::SyntheticGoto;
  Synthetic.CreatedBy = CFGBlockCreator::SAILRDeoptimization;
  Synthetic.SyntheticSource = 0;
  Synthetic.SyntheticTarget = 2;
  Cfg.addBlock(std::move(Synthetic));
  CFGBlock DefaultCopy = copiedBlock(2, 3, {});
  Cfg.addBlock(std::move(DefaultCopy));

  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  assert(countRegionsOfKind(Regions, RegionKind::Acyclic) == 0);
}

void testRegionIdentifierAbsorbsPrivateTerminalExitsIntoLoop() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(switchBlock(1, {4, 2, 3, 5}));
  Cfg.addBlock(block(2, {1}));
  Cfg.addBlock(block(3, {1}));
  CFGBlock Revert4 = block(4, {});
  Revert4.Terminator = TerminatorKind::Unreachable;
  Cfg.addBlock(std::move(Revert4));
  CFGBlock Revert5 = block(5, {});
  Revert5.Terminator = TerminatorKind::Unreachable;
  Cfg.addBlock(std::move(Revert5));

  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  assert(countRegionsOfKind(Regions, RegionKind::Acyclic) == 0);
  assert(countRegionsOfKind(Regions, RegionKind::NaturalLoop) == 1);
  const Region *Root = Regions.getRegion(Regions.root());
  assert(Root != nullptr);
  assert(Root->Children.size() == 1);
  const Region *Loop = Regions.getRegion(Root->Children.front());
  assert(Loop != nullptr && Loop->Kind == RegionKind::NaturalLoop);
  assert(Loop->Head == 1);
  // H1-a absorbs the loop-private terminal exit blocks (4, 5) into the
  // innermost natural loop, so the loop now owns all of its exits and has no
  // external successor left for the parent region.
  assert(Loop->Blocks == std::vector<BlockId>({1, 2, 3, 4, 5}));
  assert(Loop->Successors.empty());
  assert(Loop->Follow == InvalidBlockId);
}

namespace {

bool regionTreeIsLaminar(const RegionTree &Regions) {
  const std::vector<Region> &All = Regions.regions();
  for (std::size_t I = 0; I < All.size(); ++I) {
    std::set<BlockId> A(All[I].Blocks.begin(), All[I].Blocks.end());
    for (std::size_t J = I + 1; J < All.size(); ++J) {
      std::set<BlockId> B(All[J].Blocks.begin(), All[J].Blocks.end());
      bool Disjoint = true;
      for (BlockId Block : A) {
        if (B.count(Block) != 0) {
          Disjoint = false;
          break;
        }
      }
      if (Disjoint) {
        continue;
      }
      bool ASubsetB = std::includes(B.begin(), B.end(), A.begin(), A.end());
      bool BSubsetA = std::includes(A.begin(), A.end(), B.begin(), B.end());
      if (!ASubsetB && !BSubsetA) {
        return false;
      }
    }
  }
  for (const Region &R : All) {
    std::set<BlockId> ParentBlocks(R.Blocks.begin(), R.Blocks.end());
    for (RegionId ChildId : R.Children) {
      const Region *Child = Regions.getRegion(ChildId);
      if (Child == nullptr) {
        return false;
      }
      for (BlockId Block : Child->Blocks) {
        if (ParentBlocks.count(Block) == 0) {
          return false;
        }
      }
    }
  }
  return true;
}

unsigned countCfgBlocksWithTerminator(const StructuredCFG &Cfg,
                                      TerminatorKind Kind) {
  unsigned Count = 0;
  for (const CFGBlock &Block : Cfg.blocks()) {
    if (Block.Terminator == Kind) {
      ++Count;
    }
  }
  return Count;
}

} // namespace

void testRegionIdentifierAbsorbsPrivateUnreachableGuards() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 7}));
  Cfg.addBlock(branchBlock(1, {2, 7}));
  Cfg.addBlock(branchBlock(2, {3, 8}));
  Cfg.addBlock(branchBlock(3, {4, 9}));
  Cfg.addBlock(block(4, {1}));
  CFGBlock Exit = block(7, {});
  Exit.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Exit));
  CFGBlock Revert8 = block(8, {});
  Revert8.Terminator = TerminatorKind::Unreachable;
  Cfg.addBlock(std::move(Revert8));
  CFGBlock Revert9 = block(9, {});
  Revert9.Terminator = TerminatorKind::Unreachable;
  Cfg.addBlock(std::move(Revert9));

  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  assert(regionTreeIsLaminar(Regions));
  assert(countRegionsOfKind(Regions, RegionKind::NaturalLoop) == 1);
  const Region *Loop = nullptr;
  for (const Region &R : Regions.regions()) {
    if (R.Kind == RegionKind::NaturalLoop && R.Head == 1) {
      Loop = &R;
    }
  }
  assert(Loop != nullptr);
  assert(Loop->Blocks ==
         std::vector<BlockId>({1, 2, 3, 4, 8, 9}));
  assert(Loop->Successors == std::vector<BlockId>({7}));
  assert(Loop->Follow == 7);

  StructuredTree Tree = PhoenixStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Goto) == 0);
  assert(treeContainsBlockKind(Tree, Tree.root(), StructuredNodeKind::While,
                               1));
  for (BlockId Id : {0, 2, 3, 4, 7, 8, 9}) {
    assert(treeBlockCount(Tree, Tree.root(), Id) == 1);
  }
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::If) >= 2);
  // Critical 1: no duplicate BlockId-less Unreachable may be emitted after the
  // loop, and the normal exit Return block must stay rendered/reachable.
  const unsigned ExpectedUnreachable =
      countCfgBlocksWithTerminator(Cfg, TerminatorKind::Unreachable);
  assert(ExpectedUnreachable == 2);
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Unreachable) ==
         ExpectedUnreachable);
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Return) == 1);
  assert(treeBlockCount(Tree, Tree.root(), 7) == 1);
}

void testRegionIdentifierNestedPrivateAndSharedTerminalOwnership() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 9}));
  Cfg.addBlock(branchBlock(1, {2, 9}));
  Cfg.addBlock(branchBlock(2, {3, 10}));
  Cfg.addBlock(branchBlock(3, {4, 5}));
  Cfg.addBlock(branchBlock(4, {2, 11}));
  Cfg.addBlock(branchBlock(5, {1, 11}));
  CFGBlock Exit9 = block(9, {});
  Exit9.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Exit9));
  CFGBlock Revert10 = block(10, {});
  Revert10.Terminator = TerminatorKind::Unreachable;
  Cfg.addBlock(std::move(Revert10));
  CFGBlock Revert11 = block(11, {});
  Revert11.Terminator = TerminatorKind::Unreachable;
  Cfg.addBlock(std::move(Revert11));

  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  assert(regionTreeIsLaminar(Regions));
  const Region *Outer = nullptr;
  const Region *Inner = nullptr;
  for (const Region &R : Regions.regions()) {
    if (R.Kind != RegionKind::NaturalLoop) {
      continue;
    }
    if (R.Head == 1) {
      Outer = &R;
    } else if (R.Head == 2) {
      Inner = &R;
    }
  }
  assert(Outer != nullptr && Inner != nullptr);
  // The inner-private terminal 10 is owned by the inner loop and propagated
  // to its outer parent; the cross-layer shared terminal 11 is owned only by
  // the common outer loop because the inner loop sees an outer predecessor.
  assert(Inner->Blocks == std::vector<BlockId>({2, 3, 4, 10}));
  assert(Outer->Blocks ==
         std::vector<BlockId>({1, 2, 3, 4, 5, 10, 11}));
  assert(std::find(Inner->Blocks.begin(), Inner->Blocks.end(), 11) ==
         Inner->Blocks.end());
  assert(std::find(Outer->Blocks.begin(), Outer->Blocks.end(), 10) !=
         Outer->Blocks.end());
  bool InnerChildOfOuter = false;
  for (RegionId ChildId : Outer->Children) {
    if (ChildId == Inner->Id) {
      InnerChildOfOuter = true;
    }
  }
  assert(InnerChildOfOuter);
}

void testRegionIdentifierAbsorbsPrivateTerminalPrepChain() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 7}));
  Cfg.addBlock(branchBlock(1, {2, 7}));
  Cfg.addBlock(branchBlock(2, {3, 8}));
  Cfg.addBlock(block(3, {1}));
  CFGBlock Exit7 = block(7, {});
  Exit7.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Exit7));
  Cfg.addBlock(block(8, {10}));
  CFGBlock Revert10 = block(10, {});
  Revert10.Terminator = TerminatorKind::Unreachable;
  Cfg.addBlock(std::move(Revert10));

  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  assert(regionTreeIsLaminar(Regions));
  const Region *Loop = nullptr;
  for (const Region &R : Regions.regions()) {
    if (R.Kind == RegionKind::NaturalLoop && R.Head == 1) {
      Loop = &R;
    }
  }
  assert(Loop != nullptr);
  assert(Loop->Blocks == std::vector<BlockId>({1, 2, 3, 8, 10}));
  assert(Loop->Successors == std::vector<BlockId>({7}));

  StructuredTree Tree = PhoenixStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Goto) == 0);
  // Medium 3: the collapsed prep -> revert subnode is now absorbed into the
  // loop, so the loop reduces to a While whose condition block is 1.
  assert(treeContainsBlockKind(Tree, Tree.root(), StructuredNodeKind::While,
                               1));
  for (BlockId Id : {0, 2, 3, 7, 8, 10}) {
    assert(treeBlockCount(Tree, Tree.root(), Id) == 1);
  }
  // Critical 1: exact Unreachable count and the normal exit Return preserved.
  const unsigned ExpectedUnreachable =
      countCfgBlocksWithTerminator(Cfg, TerminatorKind::Unreachable);
  assert(ExpectedUnreachable == 1);
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Unreachable) ==
         ExpectedUnreachable);
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Return) == 1);
  assert(treeBlockCount(Tree, Tree.root(), 7) == 1);
}

void testRegionIdentifierDoesNotAbsorbIrreducibleDeadCycle() {
  // High 2: A <-> B is an irreducible private dead cycle with no terminal
  // leaf.  A greatest fixed point would keep it; the terminal-reachability
  // pruning must leave it in the parent region.
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(branchBlock(1, {2, 7}));
  Cfg.addBlock(branchBlock(2, {3, 8}));
  Cfg.addBlock(branchBlock(3, {1, 9}));
  CFGBlock Exit7 = block(7, {});
  Exit7.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Exit7));
  Cfg.addBlock(block(8, {9}));
  Cfg.addBlock(block(9, {8}));

  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  assert(regionTreeIsLaminar(Regions));
  const Region *Loop = nullptr;
  for (const Region &R : Regions.regions()) {
    if (R.Kind == RegionKind::NaturalLoop && R.Head == 1) {
      Loop = &R;
    }
  }
  assert(Loop != nullptr);
  assert(Loop->Blocks == std::vector<BlockId>({1, 2, 3}));
  assert(std::find(Loop->Blocks.begin(), Loop->Blocks.end(), 8) ==
         Loop->Blocks.end());
  assert(std::find(Loop->Blocks.begin(), Loop->Blocks.end(), 9) ==
         Loop->Blocks.end());
}

void testRegionIdentifierDoesNotAbsorbUnreachableDeadLoop() {
  // High 2: a dead cycle disconnected from the entry must not be absorbed
  // even when the dominator initialization leaves the loop head in Dom.
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(branchBlock(1, {2, 7}));
  Cfg.addBlock(block(2, {3}));
  Cfg.addBlock(block(3, {1}));
  CFGBlock Exit7 = block(7, {});
  Exit7.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Exit7));
  Cfg.addBlock(block(8, {9}));
  Cfg.addBlock(block(9, {8}));

  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  assert(regionTreeIsLaminar(Regions));
  const Region *Loop = nullptr;
  for (const Region &R : Regions.regions()) {
    if (R.Kind == RegionKind::NaturalLoop && R.Head == 1) {
      Loop = &R;
    }
  }
  assert(Loop != nullptr);
  assert(Loop->Blocks == std::vector<BlockId>({1, 2, 3}));
  assert(std::find(Loop->Blocks.begin(), Loop->Blocks.end(), 8) ==
         Loop->Blocks.end());
  assert(std::find(Loop->Blocks.begin(), Loop->Blocks.end(), 9) ==
         Loop->Blocks.end());
}

void testRegionIdentifierAbsorbsPrivateEmptyFallthroughLeaf() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 7}));
  Cfg.addBlock(branchBlock(1, {2, 7}));
  Cfg.addBlock(branchBlock(2, {1, 8}));
  CFGBlock Exit7 = block(7, {});
  Exit7.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Exit7));
  CFGBlock Empty8 = block(8, {});
  Empty8.Terminator = TerminatorKind::Fallthrough;
  Cfg.addBlock(std::move(Empty8));

  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  assert(regionTreeIsLaminar(Regions));
  const Region *Loop = nullptr;
  for (const Region &R : Regions.regions()) {
    if (R.Kind == RegionKind::NaturalLoop && R.Head == 1) {
      Loop = &R;
    }
  }
  assert(Loop != nullptr);
  assert(Loop->Blocks == std::vector<BlockId>({1, 2, 8}));
  assert(Loop->Successors == std::vector<BlockId>({7}));
  assert(Loop->Follow == 7);

  StructuredTree Tree = PhoenixStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Goto) == 0);
  assert(treeContainsBlockKind(Tree, Tree.root(), StructuredNodeKind::While,
                               1));
  assert(treeBlockCount(Tree, Tree.root(), 8) == 1);
  assert(treeBlockCount(Tree, Tree.root(), 7) == 1);
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Unreachable) ==
         0);
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Return) == 1);
}

void testRegionIdentifierKeepsPrivateReturnExitsOutsideLoop() {
  // Return leaves are intentionally not absorbed: both full Return
  // absorption and the non-terminal-exit boundary were measured to regress
  // C/Wasm source-case structuring when a child loop owned Return exits.
  StructuredCFG SelfLoopCfg;
  SelfLoopCfg.addBlock(branchBlock(0, {0, 1}));
  CFGBlock Return1 = block(1, {});
  Return1.Terminator = TerminatorKind::Return;
  SelfLoopCfg.addBlock(std::move(Return1));
  RegionTree SelfLoopRegions = RegionIdentifier::identifyRoot(SelfLoopCfg);
  const Region *SelfLoop = nullptr;
  for (const Region &R : SelfLoopRegions.regions()) {
    if (R.Kind == RegionKind::NaturalLoop) {
      SelfLoop = &R;
    }
  }
  assert(SelfLoop != nullptr);
  assert(SelfLoop->Blocks == std::vector<BlockId>({0}));
  assert(SelfLoop->Successors == std::vector<BlockId>({1}));

  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 7}));
  Cfg.addBlock(branchBlock(1, {2, 4}));
  Cfg.addBlock(branchBlock(2, {3, 5}));
  Cfg.addBlock(block(3, {1}));
  Cfg.addBlock(block(4, {7}));
  CFGBlock Return5 = block(5, {});
  Return5.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Return5));
  CFGBlock Return7 = block(7, {});
  Return7.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Return7));
  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  const Region *Loop = nullptr;
  for (const Region &R : Regions.regions()) {
    if (R.Kind == RegionKind::NaturalLoop && R.Head == 1) {
      Loop = &R;
    }
  }
  assert(Loop != nullptr);
  assert(Loop->Blocks == std::vector<BlockId>({1, 2, 3}));
  assert(std::find(Loop->Blocks.begin(), Loop->Blocks.end(), 5) ==
         Loop->Blocks.end());
}

void testNaturalLoopInnerAcyclicRespectsLoopExitSESE() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 9}));
  Cfg.addBlock(branchBlock(1, {2, 8}));
  Cfg.addBlock(block(2, {3}));
  Cfg.addBlock(block(3, {0}));
  Cfg.addBlock(block(8, {}));
  Cfg.addBlock(block(9, {}));

  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  assert(Regions.root() != InvalidRegionId);
  assert(countRegionsOfKind(Regions, RegionKind::NaturalLoop) == 1);
  for (const Region &R : Regions.regions()) {
    if (R.Kind != RegionKind::Acyclic) {
      continue;
    }
    assert(!(R.Follow == 3 &&
             R.Successors == std::vector<BlockId>({3, 8})));
    assert(R.Successors.size() <= 1);
    if (R.Successors.size() == 1) {
      assert(R.Follow == R.Successors.front());
    } else {
      assert(R.Follow == InvalidBlockId);
    }
  }
  assert(regionTreeIsLaminar(Regions));
}
