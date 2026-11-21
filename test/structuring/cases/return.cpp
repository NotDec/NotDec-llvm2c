// 返回块复制与去重（RetDup/ReturnDuplicator 系）
//
// 用例来自原 structuring_analysis_test.cpp；夹具在
// structuring_analysis_test_helpers.h，调用顺序在 main 里保持原样。

#include "structuring_analysis_test_helpers.h"

void testReturnDuplicatorLowDuplicatesGotoReturnTarget() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));

  CFGBlock Head = block(2, {3});
  Head.Statements.push_back({5});
  Cfg.addBlock(std::move(Head));

  CFGBlock Ret = block(3, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({9});
  Cfg.addBlock(std::move(Ret));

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

  const CFGBlock *Block0 = Result.Output.getBlock(0);
  const CFGBlock *Block1 = Result.Output.getBlock(1);
  assert(Block0 != nullptr && Block0->Successors.size() == 1);
  assert(Block1 != nullptr && Block1->Successors.size() == 1);
  assert(Block0->Successors.front() != 2);
  assert(Block1->Successors.front() != 2);
  assert(Block0->Successors.front() != Block1->Successors.front());

  const CFGBlock *CopyHead0 = Result.Output.getBlock(Block0->Successors.front());
  const CFGBlock *CopyHead1 = Result.Output.getBlock(Block1->Successors.front());
  assert(CopyHead0 != nullptr && CopyHead1 != nullptr);
  assert(CopyHead0->Successors.size() == 1);
  assert(CopyHead1->Successors.size() == 1);
  assert(CopyHead0->BodyBlock == CopyHead0->Id);
  assert(CopyHead1->BodyBlock == CopyHead1->Id);
  assert(hasSinglePayload(CopyHead0->Statements, 5));
  assert(hasSinglePayload(CopyHead1->Statements, 5));

  const CFGBlock *CopyRet0 = Result.Output.getBlock(CopyHead0->Successors.front());
  const CFGBlock *CopyRet1 = Result.Output.getBlock(CopyHead1->Successors.front());
  assert(CopyRet0 != nullptr && CopyRet1 != nullptr);
  assert(CopyRet0->Terminator == TerminatorKind::Return);
  assert(CopyRet1->Terminator == TerminatorKind::Return);
  assert(CopyRet0->BodyBlock == CopyRet0->Id);
  assert(CopyRet1->BodyBlock == CopyRet1->Id);
  assert(hasSinglePayload(CopyRet0->Statements, 9));
  assert(hasSinglePayload(CopyRet1->Statements, 9));
}
void testReturnDuplicatorLowCopiesReturnEndNodeWithDephicationVVars() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {3}));
  Cfg.addBlock(block(1, {4}));

  CFGBlock Ret = block(2, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({20});
  Cfg.addBlock(std::move(Ret));

  CFGBlock Edge0 = block(3, {2});
  Edge0.Origin = CFGBlockOrigin::Synthetic;
  Edge0.CopyKind = CFGBlockCopyKind::SyntheticForwarder;
  Edge0.CreatedBy = CFGBlockCreator::SAILRDephication;
  Edge0.SyntheticSource = 0;
  Edge0.SyntheticTarget = 2;
  Edge0.Statements.push_back({30});
  Cfg.addBlock(std::move(Edge0));

  CFGBlock Edge1 = block(4, {2});
  Edge1.Origin = CFGBlockOrigin::Synthetic;
  Edge1.CopyKind = CFGBlockCopyKind::SyntheticForwarder;
  Edge1.CreatedBy = CFGBlockCreator::SAILRDephication;
  Edge1.SyntheticSource = 1;
  Edge1.SyntheticTarget = 2;
  Edge1.Statements.push_back({31});
  Cfg.addBlock(std::move(Edge1));

  VVarId VVar = Cfg.addDephicationVVar("x", 2);
  Cfg.addDephicationIncoming(VVar, 0, 2, 3, {30}, "x");
  Cfg.addDephicationIncoming(VVar, 1, 2, 4, {31}, "x");

  VVarId CopiedVVar = InvalidVVarId;
  bool SawCopiedAssignment = false;
  bool SawCopiedReturn = false;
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
          SawCopiedAssignment = true;
          assert(Context.CurrentDephicationIncoming.has_value());
          assert(Context.CopyBlock == 3);
          assert(Context.CurrentDephicationIncoming->Target == CopiedVVar);
          assert(Context.CurrentDephicationIncoming->SourceTarget == VVar);
          assert(Context.CurrentDephicationIncoming->Assignment.Id == 30);
          return PayloadRef{1030};
        }

        if (Kind == PayloadMaterializeKind::Statement && Payload.Id == 20) {
          SawCopiedReturn = true;
          assert(!Context.CurrentDephicationIncoming.has_value());
          return PayloadRef{1020};
        }

        return Payload;
      },
      /*SupportsPredecessorRewrite=*/true,
      /*SupportsGroupedPredecessorRewrite=*/true);

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{3, 2}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(CopiedVVar != InvalidVVarId);
  assert(SawCopiedAssignment);
  assert(SawCopiedReturn);

  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block1 = Cfg.getBlock(1);
  const CFGBlock *Edge0Block = Cfg.getBlock(3);
  const CFGBlock *Edge1Block = Cfg.getBlock(4);
  const CFGBlock *OriginalRet = Cfg.getBlock(2);
  assert(Block0 != nullptr && Block1 != nullptr && Edge0Block != nullptr &&
         Edge1Block != nullptr && OriginalRet != nullptr);
  assert(Block0->Successors == std::vector<BlockId>{3});
  assert(Block1->Successors == std::vector<BlockId>{4});
  assert(Edge0Block->Successors.size() == 1);
  assert(Edge0Block->Successors.front() != 2);
  assert(Edge1Block->Successors == std::vector<BlockId>{2});
  assert(hasSinglePayload(Edge0Block->Statements, 1030));
  assert(hasSinglePayload(Edge1Block->Statements, 31));
  assert(hasSinglePayload(OriginalRet->Statements, 20));

  const CFGBlock *CopyRet = Cfg.getBlock(Edge0Block->Successors.front());
  assert(CopyRet != nullptr);
  assert(CopyRet->Terminator == TerminatorKind::Return);
  assert(CopyRet->SourceBlock == 2);
  assert(CopyRet->BodyBlock == CopyRet->Id);
  assert(hasSinglePayload(CopyRet->Statements, 1020));

  DephicationEdgeContext OriginalContext = Cfg.dephicationBlockContext(2);
  assert(OriginalContext.VVars.size() == 1);
  assert(OriginalContext.VVars.front().Id == VVar);
  assert(OriginalContext.Incomings.empty());

  DephicationEdgeContext OriginalEdgeContext = Cfg.dephicationEdgeContext(4);
  assert(OriginalEdgeContext.Incomings.size() == 1);
  assert(OriginalEdgeContext.Incomings.front().IncomingBlock == 1);
  assert(OriginalEdgeContext.Incomings.front().MergeBlock == 2);
  assert(OriginalEdgeContext.Incomings.front().Target == VVar);
  assert(OriginalEdgeContext.Incomings.front().Assignment.Id == 31);

  DephicationEdgeContext CopyContext =
      Cfg.dephicationBlockContext(CopyRet->Id);
  assert(CopyContext.VVars.size() == 1);
  assert(CopyContext.VVars.front().Id == CopiedVVar);
  assert(CopyContext.VVarCopies.size() == 1);
  assert(CopyContext.VVarCopies.begin()->first == VVar);
  assert(CopyContext.VVarCopies.begin()->second == CopiedVVar);
  assert(CopyContext.Incomings.empty());

  DephicationEdgeContext CopyEdgeContext = Cfg.dephicationEdgeContext(3);
  assert(CopyEdgeContext.Incomings.size() == 1);
  assert(CopyEdgeContext.Incomings.front().IncomingBlock == 0);
  assert(CopyEdgeContext.Incomings.front().MergeBlock == CopyRet->Id);
  assert(CopyEdgeContext.Incomings.front().Target == CopiedVVar);
  assert(CopyEdgeContext.Incomings.front().SourceTarget == VVar);
  assert(CopyEdgeContext.Incomings.front().Assignment.Id == 1030);
}
void testReturnDuplicatorLowDeletesOriginalReturnEndNodeWithDephicationVVars() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {3}));
  Cfg.addBlock(block(1, {4}));

  CFGBlock Ret = block(2, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({20});
  Cfg.addBlock(std::move(Ret));

  CFGBlock Edge0 = block(3, {2});
  Edge0.Origin = CFGBlockOrigin::Synthetic;
  Edge0.CopyKind = CFGBlockCopyKind::SyntheticForwarder;
  Edge0.CreatedBy = CFGBlockCreator::SAILRDephication;
  Edge0.SyntheticSource = 0;
  Edge0.SyntheticTarget = 2;
  Edge0.Statements.push_back({30});
  Cfg.addBlock(std::move(Edge0));

  CFGBlock Edge1 = block(4, {2});
  Edge1.Origin = CFGBlockOrigin::Synthetic;
  Edge1.CopyKind = CFGBlockCopyKind::SyntheticForwarder;
  Edge1.CreatedBy = CFGBlockCreator::SAILRDephication;
  Edge1.SyntheticSource = 1;
  Edge1.SyntheticTarget = 2;
  Edge1.Statements.push_back({31});
  Cfg.addBlock(std::move(Edge1));

  VVarId VVar = Cfg.addDephicationVVar("x", 2);
  Cfg.addDephicationIncoming(VVar, 0, 2, 3, {30}, "x");
  Cfg.addDephicationIncoming(VVar, 1, 2, 4, {31}, "x");

  std::set<VVarId> CopiedVVars;
  std::map<BlockId, PayloadId> RewrittenAssignments;
  Cfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeKind Kind, PayloadRef Payload,
          std::size_t) -> std::optional<PayloadRef> {
        if (Kind == PayloadMaterializeKind::DephicationAssignment) {
          assert(Context.DephicationVVarCopies.size() == 1);
          auto CopyIt = Context.DephicationVVarCopies.begin();
          assert(CopyIt->first == VVar);
          assert(Context.CurrentDephicationIncoming.has_value());
          assert(Context.CurrentDephicationIncoming->SourceTarget == VVar);
          assert(Context.CurrentDephicationIncoming->Target == CopyIt->second);
          CopiedVVars.insert(CopyIt->second);
          PayloadRef Rewritten{Payload.Id + 1000};
          RewrittenAssignments[Context.CopyBlock] = Rewritten.Id;
          return Rewritten;
        }

        if (Kind == PayloadMaterializeKind::Statement && Payload.Id == 20) {
          assert(Context.DephicationVVarCopies.size() == 1);
          return PayloadRef{Payload.Id + 1000};
        }

        return Payload;
      },
      /*SupportsPredecessorRewrite=*/true,
      /*SupportsGroupedPredecessorRewrite=*/true);

  StructuringEvaluation Current;
  Current.Gotos =
      GotoManager::fromGotos({StructuredGoto{3, 2}, StructuredGoto{4, 2}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(2) == nullptr);
  assert(CopiedVVars.size() == 2);
  assert(RewrittenAssignments.size() == 2);

  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block1 = Cfg.getBlock(1);
  const CFGBlock *Edge0Block = Cfg.getBlock(3);
  const CFGBlock *Edge1Block = Cfg.getBlock(4);
  assert(Block0 != nullptr && Block1 != nullptr && Edge0Block != nullptr &&
         Edge1Block != nullptr);
  assert(Block0->Successors == std::vector<BlockId>{3});
  assert(Block1->Successors == std::vector<BlockId>{4});
  assert(Edge0Block->Successors.size() == 1);
  assert(Edge1Block->Successors.size() == 1);
  assert(Edge0Block->Successors.front() != 2);
  assert(Edge1Block->Successors.front() != 2);
  assert(Edge0Block->Successors.front() != Edge1Block->Successors.front());
  assert(hasSinglePayload(Edge0Block->Statements, RewrittenAssignments[3]));
  assert(hasSinglePayload(Edge1Block->Statements, RewrittenAssignments[4]));

  const CFGBlock *CopyRet0 = Cfg.getBlock(Edge0Block->Successors.front());
  const CFGBlock *CopyRet1 = Cfg.getBlock(Edge1Block->Successors.front());
  assert(CopyRet0 != nullptr && CopyRet1 != nullptr);
  assert(CopyRet0->Terminator == TerminatorKind::Return);
  assert(CopyRet1->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(CopyRet0->Statements, 1020));
  assert(hasSinglePayload(CopyRet1->Statements, 1020));

  const std::vector<DephicationVVar> &AllVVars = Cfg.dephicationVVars();
  assert(AllVVars.size() == 3);
  assert(AllVVars[VVar].Retired);
  for (VVarId CopyVVar : CopiedVVars) {
    assert(CopyVVar < AllVVars.size());
    assert(!AllVVars[CopyVVar].Retired);
    assert(AllVVars[CopyVVar].SourceId == VVar);
  }

  assert(Cfg.dephicationBlockContext(2).VVars.empty());
  assert(Cfg.dephicationIncomings().size() == 2);

  DephicationEdgeContext CopyEdge0 = Cfg.dephicationEdgeContext(3);
  DephicationEdgeContext CopyEdge1 = Cfg.dephicationEdgeContext(4);
  assert(CopyEdge0.Incomings.size() == 1);
  assert(CopyEdge1.Incomings.size() == 1);
  assert(CopyEdge0.Incomings.front().MergeBlock == CopyRet0->Id);
  assert(CopyEdge1.Incomings.front().MergeBlock == CopyRet1->Id);
  assert(CopiedVVars.count(CopyEdge0.Incomings.front().Target) == 1);
  assert(CopiedVVars.count(CopyEdge1.Incomings.front().Target) == 1);
  assert(CopyEdge0.Incomings.front().Target !=
         CopyEdge1.Incomings.front().Target);
  assert(CopyEdge0.Incomings.front().SourceTarget == VVar);
  assert(CopyEdge1.Incomings.front().SourceTarget == VVar);
}
void testReturnDuplicatorLowCopiesReturnEndNodeWithMultipleDephicationVVars() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {3}));
  Cfg.addBlock(block(1, {4}));

  CFGBlock Ret = block(2, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({20});
  Cfg.addBlock(std::move(Ret));

  CFGBlock Edge0 = block(3, {2});
  Edge0.Origin = CFGBlockOrigin::Synthetic;
  Edge0.CopyKind = CFGBlockCopyKind::SyntheticForwarder;
  Edge0.CreatedBy = CFGBlockCreator::SAILRDephication;
  Edge0.SyntheticSource = 0;
  Edge0.SyntheticTarget = 2;
  Edge0.Statements.push_back({30});
  Edge0.Statements.push_back({31});
  Cfg.addBlock(std::move(Edge0));

  CFGBlock Edge1 = block(4, {2});
  Edge1.Origin = CFGBlockOrigin::Synthetic;
  Edge1.CopyKind = CFGBlockCopyKind::SyntheticForwarder;
  Edge1.CreatedBy = CFGBlockCreator::SAILRDephication;
  Edge1.SyntheticSource = 1;
  Edge1.SyntheticTarget = 2;
  Edge1.Statements.push_back({40});
  Edge1.Statements.push_back({41});
  Cfg.addBlock(std::move(Edge1));

  VVarId XVVar = Cfg.addDephicationVVar("x", 2);
  VVarId YVVar = Cfg.addDephicationVVar("y", 2);
  Cfg.addDephicationIncoming(XVVar, 0, 2, 3, {30}, "x");
  Cfg.addDephicationIncoming(YVVar, 0, 2, 3, {31}, "y");
  Cfg.addDephicationIncoming(XVVar, 1, 2, 4, {40}, "x");
  Cfg.addDephicationIncoming(YVVar, 1, 2, 4, {41}, "y");

  std::map<BlockId, std::set<VVarId>> CopiedVVarsByEdge;
  std::map<BlockId, std::vector<PayloadId>> RewrittenAssignments;
  Cfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeKind Kind, PayloadRef Payload,
          std::size_t) -> std::optional<PayloadRef> {
        if (Kind == PayloadMaterializeKind::DephicationAssignment) {
          assert(Context.DephicationVVarCopies.size() == 2);
          assert(Context.DephicationVVars.size() == 2);
          assert(Context.CurrentDephicationIncoming.has_value());
          assert(Context.CurrentDephicationIncoming->SourceTarget == XVVar ||
                 Context.CurrentDephicationIncoming->SourceTarget == YVVar);

          auto CopyIt = Context.DephicationVVarCopies.find(
              Context.CurrentDephicationIncoming->SourceTarget);
          assert(CopyIt != Context.DephicationVVarCopies.end());
          assert(Context.CurrentDephicationIncoming->Target == CopyIt->second);
          CopiedVVarsByEdge[Context.CopyBlock].insert(CopyIt->second);

          PayloadRef Rewritten{Payload.Id + 1000};
          RewrittenAssignments[Context.CopyBlock].push_back(Rewritten.Id);
          return Rewritten;
        }

        if (Kind == PayloadMaterializeKind::Statement && Payload.Id == 20) {
          assert(Context.DephicationVVarCopies.size() == 2);
          return PayloadRef{Payload.Id + 1000};
        }

        return Payload;
      },
      /*SupportsPredecessorRewrite=*/true,
      /*SupportsGroupedPredecessorRewrite=*/true);

  StructuringEvaluation Current;
  Current.Gotos =
      GotoManager::fromGotos({StructuredGoto{3, 2}, StructuredGoto{4, 2}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(2) == nullptr);
  assert(CopiedVVarsByEdge.size() == 2);
  assert(RewrittenAssignments.size() == 2);

  const CFGBlock *Edge0Block = Cfg.getBlock(3);
  const CFGBlock *Edge1Block = Cfg.getBlock(4);
  assert(Edge0Block != nullptr && Edge1Block != nullptr);
  assert(Edge0Block->Successors.size() == 1);
  assert(Edge1Block->Successors.size() == 1);
  assert(Edge0Block->Successors.front() != 2);
  assert(Edge1Block->Successors.front() != 2);
  assert(Edge0Block->Successors.front() != Edge1Block->Successors.front());
  assert(RewrittenAssignments[3] == std::vector<PayloadId>({1030, 1031}));
  assert(RewrittenAssignments[4] == std::vector<PayloadId>({1040, 1041}));
  assert(Edge0Block->Statements.size() == 2);
  assert(Edge0Block->Statements[0].Id == 1030);
  assert(Edge0Block->Statements[1].Id == 1031);
  assert(Edge1Block->Statements.size() == 2);
  assert(Edge1Block->Statements[0].Id == 1040);
  assert(Edge1Block->Statements[1].Id == 1041);

  const CFGBlock *CopyRet0 = Cfg.getBlock(Edge0Block->Successors.front());
  const CFGBlock *CopyRet1 = Cfg.getBlock(Edge1Block->Successors.front());
  assert(CopyRet0 != nullptr && CopyRet1 != nullptr);
  assert(CopyRet0->Terminator == TerminatorKind::Return);
  assert(CopyRet1->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(CopyRet0->Statements, 1020));
  assert(hasSinglePayload(CopyRet1->Statements, 1020));

  const std::vector<DephicationVVar> &AllVVars = Cfg.dephicationVVars();
  assert(AllVVars.size() == 6);
  assert(AllVVars[XVVar].Retired);
  assert(AllVVars[YVVar].Retired);
  for (const auto &[Edge, VVars] : CopiedVVarsByEdge) {
    (void)Edge;
    assert(VVars.size() == 2);
    for (VVarId CopyVVar : VVars) {
      assert(CopyVVar < AllVVars.size());
      assert(!AllVVars[CopyVVar].Retired);
      assert(AllVVars[CopyVVar].SourceId == XVVar ||
             AllVVars[CopyVVar].SourceId == YVVar);
    }
  }

  DephicationEdgeContext CopyEdge0 = Cfg.dephicationEdgeContext(3);
  DephicationEdgeContext CopyEdge1 = Cfg.dephicationEdgeContext(4);
  assert(CopyEdge0.Incomings.size() == 2);
  assert(CopyEdge1.Incomings.size() == 2);
  assert(CopyEdge0.VVarCopies.size() == 2);
  assert(CopyEdge1.VVarCopies.size() == 2);
  assert(CopyEdge0.Incomings[0].MergeBlock == CopyRet0->Id);
  assert(CopyEdge0.Incomings[1].MergeBlock == CopyRet0->Id);
  assert(CopyEdge1.Incomings[0].MergeBlock == CopyRet1->Id);
  assert(CopyEdge1.Incomings[1].MergeBlock == CopyRet1->Id);
  assert(CopyEdge0.Incomings[0].Assignment.Id == 1030);
  assert(CopyEdge0.Incomings[1].Assignment.Id == 1031);
  assert(CopyEdge1.Incomings[0].Assignment.Id == 1040);
  assert(CopyEdge1.Incomings[1].Assignment.Id == 1041);
}
void testReturnDuplicatorLowSkipsLargeFunction() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));

  CFGBlock Ret = block(2, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({9});
  Cfg.addBlock(std::move(Ret));

  Cfg.addBlock(block(3, {}));

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions(),
                               /*MaxFunctionBlocks=*/3);
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(Cfg.getBlock(0)->Successors == std::vector<BlockId>{2});
  assert(Cfg.getBlock(1)->Successors == std::vector<BlockId>{2});
  assert(Cfg.getBlock(2) != nullptr);
}
void testReturnDuplicatorLowCopiesConnectedPredsOnce() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  Cfg.addBlock(block(2, {1}));

  CFGBlock Ret = block(1, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({13});
  Cfg.addBlock(std::move(Ret));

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
  assert(Result.Output.getBlock(1) == nullptr);
  assert(Result.Output.blocks().size() == 3);

  const CFGBlock *Block0 = Result.Output.getBlock(0);
  const CFGBlock *Block2 = Result.Output.getBlock(2);
  assert(Block0 != nullptr && Block2 != nullptr);
  assert(Block0->Successors.size() == 2);
  assert(Block0->Successors.front() == 2 || Block0->Successors.back() == 2);
  BlockId CopyId = Block0->Successors.front() == 2 ? Block0->Successors.back()
                                                   : Block0->Successors.front();
  assert(Block2->Successors == std::vector<BlockId>{CopyId});

  const CFGBlock *Copy = Result.Output.getBlock(CopyId);
  assert(Copy != nullptr);
  assert(Copy->Terminator == TerminatorKind::Return);
  assert(Copy->BodyBlock == Copy->Id);
  assert(hasSinglePayload(Copy->Statements, 13));
}
void testReturnDuplicatorLowExpandsGotoPredToConnectedComponent() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  Cfg.addBlock(block(2, {1}));
  Cfg.addBlock(block(3, {1}));
  Cfg.addBlock(block(4, {1}));

  CFGBlock Ret = block(1, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({14});
  Cfg.addBlock(std::move(Ret));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 1}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(1) != nullptr);

  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block2 = Cfg.getBlock(2);
  const CFGBlock *Block3 = Cfg.getBlock(3);
  const CFGBlock *Block4 = Cfg.getBlock(4);
  assert(Block0 != nullptr && Block2 != nullptr && Block3 != nullptr &&
         Block4 != nullptr);
  assert(Block0->Successors.size() == 2);
  assert(Block0->Successors.front() == 2 || Block0->Successors.back() == 2);
  BlockId CopyId = Block0->Successors.front() == 2 ? Block0->Successors.back()
                                                   : Block0->Successors.front();
  assert(CopyId != 1);
  assert(Block2->Successors == std::vector<BlockId>{CopyId});
  assert(Block3->Successors == std::vector<BlockId>{1});
  assert(Block4->Successors == std::vector<BlockId>{1});

  const CFGBlock *Copy = Cfg.getBlock(CopyId);
  assert(Copy != nullptr);
  assert(Copy->Terminator == TerminatorKind::Return);
  assert(Copy->BodyBlock == Copy->Id);
  assert(hasSinglePayload(Copy->Statements, 14));
}
void testReturnDuplicatorLowNormalizesCopiedGotoTargets() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));

  CFGBlock Target = block(1, {});
  Target.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Target));

  BlockId Copy = Cfg.duplicateBlock(1, {});
  assert(Copy != InvalidBlockId);

  StructuringEvaluation Initial;
  Initial.Gotos = GotoManager::fromGotos({StructuredGoto{0, 1}});

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, Copy}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  GotoManager Filtered = Pass.getNewGotos(Cfg, Initial, Current);

  assert(Filtered.size() == 1);
  assert(Filtered.isGotoEdge(0, 1));
  assert(!Filtered.isGotoEdge(0, Copy));
}
void testReturnDuplicatorLowKeepsCopiedGotoTargetsWhenEdgeKindChanges() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));

  CFGBlock Target = block(1, {});
  Target.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Target));

  BlockId Copy = Cfg.duplicateBlock(1, {});
  assert(Copy != InvalidBlockId);

  StructuringEvaluation Initial;
  Initial.Gotos = GotoManager::fromGotos({StructuredGoto{
      0, 1, InvalidNodeId, StructuredGotoEdgeKind::SwitchCase}});

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{
      0, Copy, InvalidNodeId, StructuredGotoEdgeKind::SwitchDefault}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  GotoManager Filtered = Pass.getNewGotos(Cfg, Initial, Current);

  assert(Filtered.size() == 1);
  assert(!Filtered.isGotoEdge(0, 1));
  assert(Filtered.isGotoEdge(0, Copy));
  std::vector<StructuredGoto> Gotos = Filtered.gotosInBlock(0);
  assert(Gotos.size() == 1);
  assert(Gotos.front().EdgeKind == StructuredGotoEdgeKind::SwitchDefault);
}
void testReturnDuplicatorLowReportsGroupedPredecessorRewrite() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  Cfg.addBlock(block(2, {1}));

  CFGBlock Ret = block(1, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({15});
  Cfg.addBlock(std::move(Ret));

  bool SawGroupedPreds = false;
  Cfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeKind Kind, PayloadRef Payload,
          std::size_t) -> std::optional<PayloadRef> {
        if (Kind == PayloadMaterializeKind::Statement) {
          assert(Context.OriginalPredecessors ==
                 std::vector<BlockId>({0, 2}));
          assert(Context.NewPredecessors.size() == 2);
          SawGroupedPreds = true;
        }
        return Payload;
      },
      /*SupportsPredecessorRewrite=*/true,
      /*SupportsGroupedPredecessorRewrite=*/true);

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 1}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(SawGroupedPreds);
  assert(Cfg.getBlock(1) == nullptr);
  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block2 = Cfg.getBlock(2);
  assert(Block0 != nullptr && Block2 != nullptr);
  assert(Block0->Successors.size() == 2);
  BlockId CopyId = Block0->Successors.front() == 2 ? Block0->Successors.back()
                                                   : Block0->Successors.front();
  const CFGBlock *Copy = Cfg.getBlock(CopyId);
  assert(Copy != nullptr);
  assert(Copy->Terminator == TerminatorKind::Return);
}
void testReturnDuplicatorLowRollsBackGroupedPredecessorFailure() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  Cfg.addBlock(block(2, {1}));
  Cfg.addBlock(block(3, {1}));

  CFGBlock Ret = block(1, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({15});
  Cfg.addBlock(std::move(Ret));

  Cfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeKind Kind, PayloadRef Payload,
          std::size_t) -> std::optional<PayloadRef> {
        if (Kind != PayloadMaterializeKind::Statement) {
          return Payload;
        }
        if (Context.OriginalPredecessors == std::vector<BlockId>({0, 2})) {
          return std::nullopt;
        }
        return Payload;
      },
      /*SupportsPredecessorRewrite=*/true,
      /*SupportsGroupedPredecessorRewrite=*/true);

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 1}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block2 = Cfg.getBlock(2);
  const CFGBlock *Block3 = Cfg.getBlock(3);
  const CFGBlock *Block1 = Cfg.getBlock(1);
  assert(Block0 != nullptr && Block2 != nullptr && Block3 != nullptr &&
         Block1 != nullptr);
  assert(Block0->Successors == std::vector<BlockId>({1, 2}));
  assert(Block2->Successors == std::vector<BlockId>({1}));
  assert(Block3->Successors == std::vector<BlockId>({1}));
  assert(Block1->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(Block1->Statements, 15));
}
void testReturnDuplicatorLowSkipsPartialGroupedCopyOnFailure() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  Cfg.addBlock(block(2, {1}));
  Cfg.addBlock(block(3, {1}));

  CFGBlock Ret = block(1, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({15});
  Cfg.addBlock(std::move(Ret));

  bool SawGoodGroup = false;
  Cfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeKind Kind, PayloadRef Payload,
          std::size_t) -> std::optional<PayloadRef> {
        if (Kind == PayloadMaterializeKind::Statement) {
          if (Context.OriginalPredecessors == std::vector<BlockId>({0, 2})) {
            SawGoodGroup = true;
            return PayloadRef{Payload.Id + 100};
          }
          return std::nullopt;
        }
        return Payload;
      },
      /*SupportsPredecessorRewrite=*/true,
      /*SupportsGroupedPredecessorRewrite=*/true);

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 1}});

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(SawGoodGroup);
  assert(Cfg.getBlock(1) != nullptr);
  assert(Cfg.getBlock(0)->Successors == std::vector<BlockId>({1, 2}));
  assert(Cfg.getBlock(2)->Successors == std::vector<BlockId>({1}));
  assert(Cfg.getBlock(3)->Successors == std::vector<BlockId>({1}));
}
void testReturnDuplicatorLowCommitsCopyAtomically() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(2, {1}));

  CFGBlock Ret = block(1, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({23});
  Cfg.addBlock(std::move(Ret));

  StructuredTree Tree;
  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;
  StructuredNode Source0;
  Source0.Kind = StructuredNodeKind::BasicBlock;
  Source0.Block = 0;
  Root.Children.push_back(Tree.addNode(std::move(Source0)));
  StructuredNode Goto0;
  Goto0.Kind = StructuredNodeKind::Goto;
  Goto0.Target = 1;
  Root.Children.push_back(Tree.addNode(std::move(Goto0)));
  StructuredNode Source2;
  Source2.Kind = StructuredNodeKind::BasicBlock;
  Source2.Block = 2;
  Root.Children.push_back(Tree.addNode(std::move(Source2)));
  StructuredNode Goto2;
  Goto2.Kind = StructuredNodeKind::Goto;
  Goto2.Target = 1;
  Root.Children.push_back(Tree.addNode(std::move(Goto2)));
  Tree.setRoot(Tree.addNode(std::move(Root)));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::collect(Tree);

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block2 = Cfg.getBlock(2);
  assert(Block0 != nullptr && Block2 != nullptr);
  assert(Block0->Successors.front() != 1);
  assert(Block2->Successors.front() != 1);
  assert(Cfg.getBlock(1) == nullptr);
  const CFGBlock *Copy0 = Cfg.getBlock(Block0->Successors.front());
  const CFGBlock *Copy2 = Cfg.getBlock(Block2->Successors.front());
  assert(Copy0 != nullptr && Copy2 != nullptr);
  assert(Copy0->Terminator == TerminatorKind::Return);
  assert(Copy2->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(Copy0->Statements, 23));
  assert(hasSinglePayload(Copy2->Statements, 23));
}
void testReturnDuplicatorLowUsesParentGotoSource() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(block(3, {2}));

  CFGBlock Ret = block(2, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({15});
  Cfg.addBlock(std::move(Ret));

  StructuredTree Tree;
  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;

  StructuredNode Source;
  Source.Kind = StructuredNodeKind::BasicBlock;
  Source.Block = 0;
  Root.Children.push_back(Tree.addNode(std::move(Source)));

  StructuredNode Goto;
  Goto.Kind = StructuredNodeKind::Goto;
  Goto.Target = 2;
  Root.Children.push_back(Tree.addNode(std::move(Goto)));

  Tree.setRoot(Tree.addNode(std::move(Root)));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::collect(Tree);

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *Block1 = Cfg.getBlock(1);
  const CFGBlock *Block3 = Cfg.getBlock(3);
  assert(Block1 != nullptr && Block3 != nullptr);
  assert(Block1->Successors.size() == 1);
  assert(Block3->Successors == std::vector<BlockId>{2});
  assert(Block1->Successors.front() != 2);

  const CFGBlock *Copy = Cfg.getBlock(Block1->Successors.front());
  assert(Copy != nullptr);
  assert(Copy->Terminator == TerminatorKind::Return);
  assert(Copy->SourceBlock == 2);
  assert(Copy->BodyMaterialized);
  assert(Copy->BodyBlock == Copy->Id);
  assert(hasSinglePayload(Copy->Statements, 15));

  const CFGBlock *OriginalRet = Cfg.getBlock(2);
  assert(OriginalRet != nullptr);
  assert(hasSinglePayload(OriginalRet->Statements, 15));
}
void testReturnDuplicatorLowSkipsBranchParentGotoSource() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 5}));
  Cfg.addBlock(block(1, {4}));
  Cfg.addBlock(block(2, {4}));
  Cfg.addBlock(block(5, {}));

  CFGBlock Ret = block(4, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({16});
  Cfg.addBlock(std::move(Ret));

  StructuredTree Tree;
  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;

  StructuredNode BranchParent;
  BranchParent.Kind = StructuredNodeKind::BasicBlock;
  BranchParent.Block = 0;
  Root.Children.push_back(Tree.addNode(std::move(BranchParent)));

  StructuredNode BranchGoto;
  BranchGoto.Kind = StructuredNodeKind::Goto;
  BranchGoto.Target = 4;
  Root.Children.push_back(Tree.addNode(std::move(BranchGoto)));

  StructuredNode DirectSource;
  DirectSource.Kind = StructuredNodeKind::BasicBlock;
  DirectSource.Block = 2;
  Root.Children.push_back(Tree.addNode(std::move(DirectSource)));

  StructuredNode DirectGoto;
  DirectGoto.Kind = StructuredNodeKind::Goto;
  DirectGoto.Target = 4;
  Root.Children.push_back(Tree.addNode(std::move(DirectGoto)));

  Tree.setRoot(Tree.addNode(std::move(Root)));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::collect(Tree);

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *Block1 = Cfg.getBlock(1);
  const CFGBlock *Block2 = Cfg.getBlock(2);
  const CFGBlock *OriginalRet = Cfg.getBlock(4);
  assert(Block1 != nullptr && Block2 != nullptr && OriginalRet != nullptr);
  assert(Block1->Successors == std::vector<BlockId>{4});
  assert(Block2->Successors.size() == 1);
  assert(Block2->Successors.front() != 4);

  const CFGBlock *Copy = Cfg.getBlock(Block2->Successors.front());
  assert(Copy != nullptr);
  assert(Copy->Terminator == TerminatorKind::Return);
  assert(Copy->SourceBlock == 4);
  assert(Copy->BodyMaterialized);
  assert(Copy->BodyBlock == Copy->Id);
  assert(hasSinglePayload(Copy->Statements, 16));
  assert(hasSinglePayload(OriginalRet->Statements, 16));
}
void testReturnDuplicatorLowCopiesJoinedDiamondWithDirectJoinSide() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));

  CFGBlock Head = branchBlock(2, {3, 5});
  Head.Condition = {20};
  Head.Statements.push_back({21});
  Cfg.addBlock(std::move(Head));

  CFGBlock Left = block(3, {5});
  Left.Statements.push_back({30});
  Cfg.addBlock(std::move(Left));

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
  for (BlockId Original : {2, 3, 5, 6}) {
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

    const CFGBlock *CopyLeft = nullptr;
    const CFGBlock *CopyJoin = nullptr;
    for (BlockId Succ : CopyHead->Successors) {
      const CFGBlock *SuccBlock = Cfg.getBlock(Succ);
      assert(SuccBlock != nullptr);
      if (SuccBlock->SourceBlock == 3) {
        CopyLeft = SuccBlock;
      } else if (SuccBlock->SourceBlock == 5) {
        CopyJoin = SuccBlock;
      }
    }
    assert(CopyLeft != nullptr && CopyJoin != nullptr);
    assert(hasSinglePayload(CopyLeft->Statements, 30));
    assert(CopyLeft->Successors == std::vector<BlockId>{CopyJoin->Id});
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
void testReturnDuplicatorLowSkipsAllDirectJoinedDiamond() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));

  CFGBlock Head = branchBlock(2, {5, 5});
  Head.Condition = {20};
  Head.Statements.push_back({21});
  Cfg.addBlock(std::move(Head));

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

  assert(!Changed);
  assert(Cfg.getBlock(2) != nullptr);
  assert(Cfg.getBlock(5) != nullptr);
  assert(Cfg.getBlock(6) != nullptr);
  assert(Cfg.getBlock(0)->Successors == std::vector<BlockId>{2});
  assert(Cfg.getBlock(1)->Successors == std::vector<BlockId>{2});
}
void testReturnDuplicatorLowCopiesBranchWithDiamondReturnTail() {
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

  const CFGBlock *CopyOuter = Cfg.getBlock(Block0->Successors.front());
  assert(CopyOuter != nullptr);
  assert(CopyOuter->SourceBlock == 2);
  assert(CopyOuter->Terminator == TerminatorKind::Branch);
  assert(CopyOuter->Condition.Id == 20);
  assert(hasSinglePayload(CopyOuter->Statements, 21));
  assert(CopyOuter->Successors.size() == 2);

  const CFGBlock *CopyPlainTail = Cfg.getBlock(CopyOuter->Successors[0]);
  const CFGBlock *CopyDiamondHead = Cfg.getBlock(CopyOuter->Successors[1]);
  assert(CopyPlainTail != nullptr && CopyDiamondHead != nullptr);
  assert(CopyPlainTail->SourceBlock == 3);
  assert(CopyDiamondHead->SourceBlock == 5);
  assert(CopyDiamondHead->Terminator == TerminatorKind::Branch);
  assert(CopyDiamondHead->Condition.Id == 50);
  assert(hasSinglePayload(CopyPlainTail->Statements, 30));
  assert(hasSinglePayload(CopyDiamondHead->Statements, 51));

  const CFGBlock *CopyPlainRet =
      Cfg.getBlock(CopyPlainTail->Successors.front());
  assert(CopyPlainRet != nullptr);
  assert(CopyPlainRet->SourceBlock == 4);
  assert(CopyPlainRet->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(CopyPlainRet->Statements, 40));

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
void testReturnDuplicatorLowCopiesBranchWithJoinedDiamondReturnTail() {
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

  const CFGBlock *CopyOuter = Cfg.getBlock(Block0->Successors.front());
  assert(CopyOuter != nullptr);
  assert(CopyOuter->SourceBlock == 2);
  assert(CopyOuter->Terminator == TerminatorKind::Branch);
  assert(CopyOuter->Condition.Id == 20);
  assert(hasSinglePayload(CopyOuter->Statements, 21));
  assert(CopyOuter->Successors.size() == 2);

  const CFGBlock *CopyPlainTail = Cfg.getBlock(CopyOuter->Successors[0]);
  const CFGBlock *CopyJoinedHead = Cfg.getBlock(CopyOuter->Successors[1]);
  assert(CopyPlainTail != nullptr && CopyJoinedHead != nullptr);
  assert(CopyPlainTail->SourceBlock == 3);
  assert(CopyJoinedHead->SourceBlock == 5);
  assert(CopyJoinedHead->Terminator == TerminatorKind::Branch);
  assert(CopyJoinedHead->Condition.Id == 50);
  assert(hasSinglePayload(CopyPlainTail->Statements, 30));
  assert(hasSinglePayload(CopyJoinedHead->Statements, 51));

  const CFGBlock *CopyPlainRet =
      Cfg.getBlock(CopyPlainTail->Successors.front());
  assert(CopyPlainRet != nullptr);
  assert(CopyPlainRet->SourceBlock == 4);
  assert(CopyPlainRet->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(CopyPlainRet->Statements, 40));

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
void testReturnDuplicatorLowUsesGotoInReturnTail() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {2}));

  CFGBlock Head = block(2, {3});
  Head.Statements.push_back({23});
  Cfg.addBlock(std::move(Head));

  CFGBlock Tail = block(3, {4});
  Tail.Statements.push_back({24});
  Cfg.addBlock(std::move(Tail));

  CFGBlock Ret = block(4, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({25});
  Cfg.addBlock(std::move(Ret));

  StructuredTree Tree;
  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;

  StructuredNode HeadNode;
  HeadNode.Kind = StructuredNodeKind::BasicBlock;
  HeadNode.Block = 2;
  Root.Children.push_back(Tree.addNode(std::move(HeadNode)));

  StructuredNode TailGoto;
  TailGoto.Kind = StructuredNodeKind::Goto;
  TailGoto.Target = 3;
  Root.Children.push_back(Tree.addNode(std::move(TailGoto)));

  Tree.setRoot(Tree.addNode(std::move(Root)));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::collect(Tree);

  TestReturnDuplicatorLow Pass(ReturnDuplicatorLow::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(2) == nullptr);
  assert(Cfg.getBlock(3) == nullptr);
  assert(Cfg.getBlock(4) == nullptr);

  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block1 = Cfg.getBlock(1);
  assert(Block0 != nullptr && Block1 != nullptr);
  assert(Block0->Successors.size() == 1);
  assert(Block1->Successors.size() == 1);
  assert(Block0->Successors.front() != Block1->Successors.front());

  const CFGBlock *CopyHead0 = Cfg.getBlock(Block0->Successors.front());
  const CFGBlock *CopyHead1 = Cfg.getBlock(Block1->Successors.front());
  assert(CopyHead0 != nullptr && CopyHead1 != nullptr);
  assert(CopyHead0->Successors.size() == 1);
  assert(CopyHead1->Successors.size() == 1);
  assert(hasSinglePayload(CopyHead0->Statements, 23));
  assert(hasSinglePayload(CopyHead1->Statements, 23));

  const CFGBlock *CopyTail0 = Cfg.getBlock(CopyHead0->Successors.front());
  const CFGBlock *CopyTail1 = Cfg.getBlock(CopyHead1->Successors.front());
  assert(CopyTail0 != nullptr && CopyTail1 != nullptr);
  assert(CopyTail0->Successors.size() == 1);
  assert(CopyTail1->Successors.size() == 1);
  assert(hasSinglePayload(CopyTail0->Statements, 24));
  assert(hasSinglePayload(CopyTail1->Statements, 24));

  const CFGBlock *CopyRet0 = Cfg.getBlock(CopyTail0->Successors.front());
  const CFGBlock *CopyRet1 = Cfg.getBlock(CopyTail1->Successors.front());
  assert(CopyRet0 != nullptr && CopyRet1 != nullptr);
  assert(CopyRet0->Terminator == TerminatorKind::Return);
  assert(CopyRet1->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(CopyRet0->Statements, 25));
  assert(hasSinglePayload(CopyRet1->Statements, 25));
}
void testReturnDeduplicatorSharesDuplicateBranchReturns() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));

  CFGBlock ThenBlock = block(1, {});
  ThenBlock.Statements.push_back({101});
  ThenBlock.Statements.push_back({201});
  ThenBlock.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(ThenBlock));

  CFGBlock ElseBlock = block(2, {});
  ElseBlock.Statements.push_back({102});
  ElseBlock.Statements.push_back({301});
  ElseBlock.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(ElseBlock));
  Cfg.setPayloadOrigin(301, 201);

  StructuringEvaluation Current;
  TestReturnDeduplicator Pass(ReturnDeduplicator::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *ThenAfter = Cfg.getBlock(1);
  const CFGBlock *ElseAfter = Cfg.getBlock(2);
  assert(ThenAfter != nullptr && ElseAfter != nullptr);
  assert(ThenAfter->Terminator == TerminatorKind::Fallthrough);
  assert(ElseAfter->Terminator == TerminatorKind::Fallthrough);
  assert(hasSinglePayload(ThenAfter->Statements, 101));
  assert(hasSinglePayload(ElseAfter->Statements, 102));
  assert(ThenAfter->Successors.size() == 1);
  assert(ThenAfter->Successors == ElseAfter->Successors);

  const CFGBlock *SharedReturn = Cfg.getBlock(ThenAfter->Successors.front());
  assert(SharedReturn != nullptr);
  assert(SharedReturn->Origin == CFGBlockOrigin::Synthetic);
  assert(SharedReturn->CreatedBy == CFGBlockCreator::SAILRDeoptimization);
  assert(SharedReturn->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(SharedReturn->Statements, 201));
}
void testReturnDeduplicatorSharesDuplicateVoidBranchReturns() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));

  Cfg.addBlock(block(1, {}));
  Cfg.addBlock(block(2, {}));

  StructuringEvaluation Current;
  TestReturnDeduplicator Pass(ReturnDeduplicator::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *ThenAfter = Cfg.getBlock(1);
  const CFGBlock *ElseAfter = Cfg.getBlock(2);
  assert(ThenAfter != nullptr && ElseAfter != nullptr);
  assert(ThenAfter->Terminator == TerminatorKind::Fallthrough);
  assert(ElseAfter->Terminator == TerminatorKind::Fallthrough);
  assert(ThenAfter->Statements.empty());
  assert(ElseAfter->Statements.empty());
  assert(ThenAfter->Successors.size() == 1);
  assert(ThenAfter->Successors == ElseAfter->Successors);

  const CFGBlock *SharedReturn = Cfg.getBlock(ThenAfter->Successors.front());
  assert(SharedReturn != nullptr);
  assert(SharedReturn->Origin == CFGBlockOrigin::Synthetic);
  assert(SharedReturn->CreatedBy == CFGBlockCreator::SAILRDeoptimization);
  assert(SharedReturn->Terminator == TerminatorKind::Return);
  assert(SharedReturn->Statements.empty());
}
void testReturnDeduplicatorSharesLinearBranchReturnChains() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 3}));

  CFGBlock ThenHead = block(1, {2});
  ThenHead.Statements.push_back({101});
  Cfg.addBlock(std::move(ThenHead));

  CFGBlock ThenRet = block(2, {});
  ThenRet.Statements.push_back({201});
  ThenRet.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(ThenRet));

  CFGBlock ElseHead = block(3, {4});
  ElseHead.Statements.push_back({102});
  Cfg.addBlock(std::move(ElseHead));

  CFGBlock ElseRet = block(4, {});
  ElseRet.Statements.push_back({301});
  ElseRet.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(ElseRet));
  Cfg.setPayloadOrigin(301, 201);

  StructuringEvaluation Current;
  TestReturnDeduplicator Pass(ReturnDeduplicator::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  const CFGBlock *ThenHeadAfter = Cfg.getBlock(1);
  const CFGBlock *ThenRetAfter = Cfg.getBlock(2);
  const CFGBlock *ElseHeadAfter = Cfg.getBlock(3);
  const CFGBlock *ElseRetAfter = Cfg.getBlock(4);
  assert(ThenHeadAfter != nullptr && ThenRetAfter != nullptr &&
         ElseHeadAfter != nullptr && ElseRetAfter != nullptr);
  assert(ThenHeadAfter->Successors == std::vector<BlockId>{2});
  assert(ElseHeadAfter->Successors == std::vector<BlockId>{4});
  assert(hasSinglePayload(ThenHeadAfter->Statements, 101));
  assert(hasSinglePayload(ElseHeadAfter->Statements, 102));
  assert(ThenRetAfter->Terminator == TerminatorKind::Fallthrough);
  assert(ElseRetAfter->Terminator == TerminatorKind::Fallthrough);
  assert(ThenRetAfter->Statements.empty());
  assert(ElseRetAfter->Statements.empty());
  assert(ThenRetAfter->Successors.size() == 1);
  assert(ThenRetAfter->Successors == ElseRetAfter->Successors);

  const CFGBlock *SharedReturn =
      Cfg.getBlock(ThenRetAfter->Successors.front());
  assert(SharedReturn != nullptr);
  assert(SharedReturn->Origin == CFGBlockOrigin::Synthetic);
  assert(SharedReturn->CreatedBy == CFGBlockCreator::SAILRDeoptimization);
  assert(SharedReturn->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(SharedReturn->Statements, 201));
}
void testReturnDeduplicatorKeepsDivergentBranchReturns() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));

  CFGBlock ThenBlock = block(1, {});
  ThenBlock.Statements.push_back({101});
  ThenBlock.Statements.push_back({201});
  ThenBlock.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(ThenBlock));

  CFGBlock ElseBlock = block(2, {});
  ElseBlock.Statements.push_back({102});
  ElseBlock.Statements.push_back({301});
  ElseBlock.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(ElseBlock));

  StructuringEvaluation Current;
  TestReturnDeduplicator Pass(ReturnDeduplicator::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(Cfg.getBlock(1)->Terminator == TerminatorKind::Return);
  assert(Cfg.getBlock(2)->Terminator == TerminatorKind::Return);
  assert(Cfg.getBlock(1)->Statements.size() == 2);
  assert(Cfg.getBlock(2)->Statements.size() == 2);
}
