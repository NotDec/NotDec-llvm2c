// StructuredCFG / 结构化节点与 payload
//
// 用例来自原 structuring_analysis_test.cpp；夹具在
// structuring_analysis_test_helpers.h，调用顺序在 main 里保持原样。

#include "structuring_analysis_test_helpers.h"

void testStructuredCFGDuplicatesBlockBodySource() {
  StructuredCFG Cfg;
  CFGBlock Source = block(10, {11});
  Source.Statements.push_back({7});
  Cfg.addBlock(std::move(Source));
  Cfg.addBlock(block(11, {}));
  assert(Cfg.getBlock(10)->BodyMaterialized);

  BlockId CopyId = Cfg.duplicateBlock(10, {11});
  assert(CopyId == 12);

  const CFGBlock *Copy = Cfg.getBlock(CopyId);
  assert(Copy != nullptr);
  assert(Copy->Origin == CFGBlockOrigin::Copied);
  assert(Copy->SourceBlock == 10);
  assert(Copy->CopiedFromBlock == 10);
  assert(Copy->CopyKind == CFGBlockCopyKind::RegionCopy);
  assert(Copy->CreatedBy == CFGBlockCreator::SAILRDeoptimization);
  assert(!Copy->BodyMaterialized);
  assert(Copy->BodyBlock == 10);
  assert(Cfg.bodyBlock(CopyId) == 10);
  assert(Cfg.getBodyBlock(CopyId) == Cfg.getBlock(10));
  assert(Copy->Statements.empty());
  assert((Copy->Successors == std::vector<BlockId>{11}));

  BlockId SecondCopyId = Cfg.duplicateBlock(CopyId, {});
  const CFGBlock *SecondCopy = Cfg.getBlock(SecondCopyId);
  assert(SecondCopy != nullptr);
  assert(SecondCopy->Origin == CFGBlockOrigin::Copied);
  assert(SecondCopy->SourceBlock == 10);
  assert(SecondCopy->CopiedFromBlock == CopyId);
  assert(SecondCopy->CopyKind == CFGBlockCopyKind::RegionCopy);
  assert(!SecondCopy->BodyMaterialized);
  assert(SecondCopy->BodyBlock == 10);
  assert(Cfg.bodyBlock(SecondCopyId) == 10);

  assert(Cfg.materializeBlockBody(CopyId));
  Copy = Cfg.getBlock(CopyId);
  assert(Copy != nullptr);
  assert(Copy->BodyMaterialized);
  assert(Copy->BodyBlock == CopyId);
  assert(hasSinglePayload(Copy->Statements, 7));
}
void testStructuredCFGDuplicateCopyKeepsOriginalBodySource() {
  StructuredCFG Cfg;
  CFGBlock Source = block(10, {11});
  Source.Statements.push_back({7});
  Cfg.addBlock(std::move(Source));
  Cfg.addBlock(block(11, {}));

  BlockId CopyId = Cfg.duplicateBlock(10, {11});
  assert(CopyId == 12);
  BlockId CopyCopyId = Cfg.duplicateBlock(CopyId, {});
  assert(CopyCopyId == 13);

  const CFGBlock *CopyCopy = Cfg.getBlock(CopyCopyId);
  assert(CopyCopy != nullptr);
  assert(CopyCopy->Origin == CFGBlockOrigin::Copied);
  assert(CopyCopy->SourceBlock == 10);
  assert(CopyCopy->CopiedFromBlock == CopyId);
  assert(CopyCopy->BodyBlock == 10);
  assert(Cfg.bodyBlock(CopyCopyId) == 10);

  assert(Cfg.materializeBlockBody(CopyCopyId));
  CopyCopy = Cfg.getBlock(CopyCopyId);
  assert(CopyCopy != nullptr);
  assert(CopyCopy->BodyMaterialized);
  assert(CopyCopy->BodyBlock == CopyCopyId);
  assert(hasSinglePayload(CopyCopy->Statements, 7));
}
void testStructuredCFGMaterializeRewritesCopiedPayloads() {
  StructuredCFG Cfg;
  CFGBlock Source = switchBlock(10, {11, 12});
  Source.Statements.push_back({7});
  Source.Statements.push_back({8});
  Source.Condition = {70};
  Source.Cases.front().Value = {71};
  Cfg.addBlock(std::move(Source));
  Cfg.addBlock(block(11, {}));
  Cfg.addBlock(block(12, {}));

  std::size_t StatementRewrites = 0;
  std::size_t ConditionRewrites = 0;
  std::size_t CaseRewrites = 0;
  std::vector<PayloadRef> CommittedPayloads;
  std::size_t AbortNotifications = 0;
  Cfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeKind Kind, PayloadRef Payload,
          std::size_t Index) -> std::optional<PayloadRef> {
        assert(Context.SourceBlock == 10);
        assert(Context.BodyBlock == 10);
        assert(Context.CopyBlock == 13);
        assert(Context.CopiedFromBlock == 10);
        assert(Context.OriginalPredecessor == 90);
        assert(Context.NewPredecessor == 91);
        assert(Context.OriginalCases.size() == 1);
        assert(Context.NewCases.size() == 1);
        assert(Context.OriginalCases.front().Value.Id == 71);
        assert(Context.NewCases.front().Value.Id == InvalidPayloadId);
        assert(Context.OriginalCases.front().Target == 12);
        assert(Context.NewCases.front().Target == 12);
        assert(Context.OriginalSuccessors == std::vector<BlockId>({11, 12}));
        assert(Context.NewSuccessors == std::vector<BlockId>({11, 12}));
        assert(Context.OriginalTerminator == TerminatorKind::Switch);
        assert(Context.NewTerminator == TerminatorKind::Switch);
        assert(Context.CopyKind == CFGBlockCopyKind::RegionCopy);
        assert(Context.CreatedBy == CFGBlockCreator::SAILRDeoptimization);

        if (Kind == PayloadMaterializeKind::Statement) {
          ++StatementRewrites;
          return PayloadRef{Payload.Id + 1000 + Index};
        }
        if (Kind == PayloadMaterializeKind::Condition) {
          ++ConditionRewrites;
          return PayloadRef{Payload.Id + 2000};
        }

        assert(Kind == PayloadMaterializeKind::SwitchCaseValue);
        ++CaseRewrites;
        return PayloadRef{Payload.Id + 3000 + Index};
      });
  Cfg.setPayloadMaterializeResultHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeResult Result,
          const std::vector<PayloadRef> &Payloads) {
        assert(Context.CopyBlock == 13);
        assert(Context.OriginalTarget == InvalidBlockId);
        assert(Context.NewTarget == InvalidBlockId);
        if (Result == PayloadMaterializeResult::Committed) {
          CommittedPayloads = Payloads;
        } else {
          ++AbortNotifications;
        }
      });

  BlockId CopyId = Cfg.duplicateBlock(10, {11, 12});
  assert(CopyId == 13);
  assert(Cfg.materializeBlockBody(CopyId, 90, 91));

  const CFGBlock *Copy = Cfg.getBlock(CopyId);
  assert(Copy != nullptr);
  assert(Copy->Origin == CFGBlockOrigin::Copied);
  assert(Copy->SourceBlock == 10);
  assert(Copy->CopiedFromBlock == 10);
  assert(Copy->BodyMaterialized);
  assert(Copy->BodyBlock == CopyId);
  assert((Copy->Successors == std::vector<BlockId>{11, 12}));
  assert(Copy->Statements.size() == 2);
  assert(Copy->Statements[0].Id == 1007);
  assert(Copy->Statements[1].Id == 1009);
  assert(Copy->Condition.Id == 2070);
  assert(Copy->Cases.size() == 1);
  assert(Copy->Cases.front().Value.Id == 3071);
  assert(Copy->Cases.front().Target == 12);
  assert(StatementRewrites == 2);
  assert(ConditionRewrites == 1);
  assert(CaseRewrites == 1);
  assert(AbortNotifications == 0);
  assert(CommittedPayloads.size() == 4);
  assert(CommittedPayloads[0].Id == 1007);
  assert(CommittedPayloads[1].Id == 1009);
  assert(CommittedPayloads[2].Id == 2070);
  assert(CommittedPayloads[3].Id == 3071);
}
void testStructuredCFGMaterializeFastPathReportsCommit() {
  StructuredCFG Cfg;
  CFGBlock Source = block(10, {11});
  Source.Statements.push_back({7});
  Cfg.addBlock(std::move(Source));
  Cfg.addBlock(block(11, {}));

  bool SawCommit = false;
  Cfg.setPayloadMaterializeResultHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeResult Result,
          const std::vector<PayloadRef> &Payloads) {
        assert(Context.CopyBlock == 12);
        assert(Result == PayloadMaterializeResult::Committed);
        assert(Payloads.empty());
        SawCommit = true;
      });

  BlockId CopyId = Cfg.duplicateBlock(10, {11});
  assert(CopyId == 12);
  assert(Cfg.materializeBlockBody(CopyId));
  assert(SawCommit);
  const CFGBlock *Copy = Cfg.getBlock(CopyId);
  assert(Copy != nullptr);
  assert(Copy->BodyMaterialized);
}
void testStructuredCFGMaterializeFastPathKeepsCopiedSwitchIdentity() {
  StructuredCFG Cfg;
  CFGBlock Source = switchBlock(10, {11, 12});
  Source.Statements.push_back({7});
  Source.Condition = {70};
  Source.Cases.front().Value = {71};
  Cfg.addBlock(std::move(Source));
  Cfg.addBlock(block(11, {}));
  Cfg.addBlock(block(12, {}));

  BlockId CopyId = Cfg.duplicateBlock(10, {11, 12});
  assert(CopyId == 13);
  assert(Cfg.materializeBlockBody(CopyId));

  const CFGBlock *Copy = Cfg.getBlock(CopyId);
  assert(Copy != nullptr);
  assert(Copy->Origin == CFGBlockOrigin::Copied);
  assert(Copy->SourceBlock == 10);
  assert(Copy->CopiedFromBlock == 10);
  assert(Copy->CopyKind == CFGBlockCopyKind::RegionCopy);
  assert(Copy->CreatedBy == CFGBlockCreator::SAILRDeoptimization);
  assert(Copy->BodyMaterialized);
  assert(Copy->BodyBlock == CopyId);
  assert(Copy->Terminator == TerminatorKind::Switch);
  assert(Copy->Condition.Id == 70);
  assert(Copy->Cases.size() == 1);
  assert(Copy->Cases.front().Value.Id == 71);
  assert(Copy->Cases.front().Target == 12);
}
void testStructuredCFGMaterializeSelfReportsFullContext() {
  StructuredCFG Cfg;
  CFGBlock Source = switchBlock(10, {11, 12});
  Source.Statements.push_back({7});
  Source.Condition = {70};
  Source.Cases.front().Value = {71};
  Cfg.addBlock(std::move(Source));
  Cfg.addBlock(block(11, {}));
  Cfg.addBlock(block(12, {}));

  bool SawCommit = false;
  Cfg.setPayloadMaterializeResultHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeResult Result,
          const std::vector<PayloadRef> &Payloads) {
        assert(Context.SourceBlock == 10);
        assert(Context.BodyBlock == 10);
        assert(Context.CopyBlock == 10);
        assert(Context.CopiedFromBlock == InvalidBlockId);
        assert(Context.OriginalCases.size() == 1);
        assert(Context.NewCases.size() == 1);
        assert(Context.OriginalSuccessors ==
               std::vector<BlockId>({11, 12}));
        assert(Context.NewSuccessors == std::vector<BlockId>({11, 12}));
        assert(Context.OriginalTerminator == TerminatorKind::Switch);
        assert(Context.NewTerminator == TerminatorKind::Switch);
        assert(Result == PayloadMaterializeResult::Committed);
        assert(Payloads.empty());
        SawCommit = true;
      });

  assert(Cfg.materializeBlockBody(10));
  assert(SawCommit);
  const CFGBlock *Block = Cfg.getBlock(10);
  assert(Block != nullptr);
  assert(Block->BodyMaterialized);
}
void testStructuredCFGMaterializeReportsGroupedPredecessors() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(1, {10}));
  Cfg.addBlock(block(2, {10}));

  CFGBlock Source = block(10, {});
  Source.Terminator = TerminatorKind::Return;
  Source.Statements.push_back({7});
  Cfg.addBlock(std::move(Source));

  BlockId CopyId = Cfg.duplicateBlock(10, {});
  assert(CopyId != InvalidBlockId);

  bool SawGroupedPreds = false;
  Cfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeKind Kind, PayloadRef Payload,
          std::size_t) -> std::optional<PayloadRef> {
        if (Kind == PayloadMaterializeKind::Statement) {
          assert(Context.OriginalPredecessor == 1);
          assert(Context.NewPredecessor == 101);
          assert(Context.OriginalPredecessors == std::vector<BlockId>({1, 2}));
          assert(Context.NewPredecessors ==
                 std::vector<BlockId>({101, 102}));
          SawGroupedPreds = true;
          return PayloadRef{Payload.Id + Context.NewPredecessors.size()};
        }
        return Payload;
      },
      /*SupportsPredecessorRewrite=*/true,
      /*SupportsGroupedPredecessorRewrite=*/true);

  assert(Cfg.hasPredecessorRewritePayloadMaterializeHook());
  assert(Cfg.hasGroupedPredecessorRewritePayloadMaterializeHook());
  assert(Cfg.materializeBlockBody(CopyId, {1, 2}, {101, 102}));

  const CFGBlock *Copy = Cfg.getBlock(CopyId);
  assert(Copy != nullptr);
  assert(SawGroupedPreds);
  assert(hasSinglePayload(Copy->Statements, 9));
}
void testStructuredCFGMaterializeRewriteFailureIsAtomic() {
  StructuredCFG Cfg;
  CFGBlock Source = switchBlock(10, {11, 12});
  Source.Statements.push_back({7});
  Source.Statements.push_back({8});
  Source.Condition = {70};
  Source.Cases.front().Value = {71};
  Cfg.addBlock(std::move(Source));
  Cfg.addBlock(block(11, {}));
  Cfg.addBlock(block(12, {}));

  std::vector<PayloadRef> AbortedPayloads;
  std::size_t CommitNotifications = 0;
  Cfg.setPayloadMaterializeHook(
      [](const PayloadMaterializeContext &, PayloadMaterializeKind Kind,
         PayloadRef Payload, std::size_t Index) -> std::optional<PayloadRef> {
        if (Kind == PayloadMaterializeKind::Statement && Index == 1) {
          return std::nullopt;
        }
        return PayloadRef{Payload.Id + 1000};
      });
  Cfg.setPayloadMaterializeResultHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeResult Result,
          const std::vector<PayloadRef> &Payloads) {
        assert(Context.CopyBlock == 13);
        if (Result == PayloadMaterializeResult::Aborted) {
          AbortedPayloads = Payloads;
        } else {
          ++CommitNotifications;
        }
      });

  BlockId CopyId = Cfg.duplicateBlock(10, {11, 12});
  assert(CopyId == 13);
  assert(!Cfg.materializeBlockBody(CopyId));

  const CFGBlock *Copy = Cfg.getBlock(CopyId);
  assert(Copy != nullptr);
  assert(!Copy->BodyMaterialized);
  assert(Copy->BodyBlock == 10);
  assert(Copy->Statements.empty());
  assert(Copy->Condition.Id == InvalidPayloadId);
  assert(Copy->Cases.size() == 1);
  assert(Copy->Cases.front().Value.Id == InvalidPayloadId);
  assert(Copy->Cases.front().Target == 12);
  assert(CommitNotifications == 0);
  assert(AbortedPayloads.size() == 1);
  assert(AbortedPayloads.front().Id == 1007);
}
void testTerminalArmJoinStaysStructured() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 6}));
  Cfg.addBlock(branchBlock(1, {4, 2}));
  Cfg.addBlock(branchBlock(2, {5, 3}));
  Cfg.addBlock(block(3, {4}));

  CFGBlock SharedReturn = block(4, {});
  SharedReturn.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(SharedReturn));

  CFGBlock InnerRevert = block(5, {});
  InnerRevert.Terminator = TerminatorKind::Unreachable;
  Cfg.addBlock(std::move(InnerRevert));

  CFGBlock EntryRevert = block(6, {});
  EntryRevert.Terminator = TerminatorKind::Unreachable;
  Cfg.addBlock(std::move(EntryRevert));

  StructuredTree Tree = PhoenixStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Goto) == 0);

  // Every block must still be rendered: a fold that loses a node's body would
  // silently drop its statements (e.g. the hoisted temp declarations).
  for (BlockId Id = 0; Id < 7; ++Id) {
    bool Found = false;
    for (const StructuredNode &Node : Tree.nodes()) {
      if (Node.Kind == StructuredNodeKind::BasicBlock && Node.Block == Id) {
        Found = true;
        break;
      }
    }
    assert(Found);
  }
}
void testSolidityBodyBuilderConsumesStructuredSyntheticGoto() {
  using namespace notdec::backend::solidity;

  std::vector<BodyBuilder::Payload> Payloads;
  StructuredCFG Cfg;
  Cfg.addBlock(block(10, {}));
  BlockId Synthetic = Cfg.createSyntheticGoto(20, 10);

  StructuredTree Tree = GotoStructurer().structure(Cfg);
  std::vector<std::string> Out =
      renderSolidityBodyLines(BodyBuilder::renderStructuredBody(Tree, Payloads));

  assert(std::find(Out.begin(), Out.end(),
                   "// block_" + std::to_string(Synthetic) + ":") !=
         Out.end());
  assert(std::find(Out.begin(), Out.end(), "// goto block_10") != Out.end());
  assert(std::find(Out.begin(), Out.end(), "unknown") == Out.end());
}
void testLLVMFunctionCFGBuilderMaterializesPhiEdgePayloads() {
  llvm::LLVMContext Context;
  llvm::Module Module("shared-phi-test", Context);
  llvm::Function *F = makeSharedPhiFunction(Context, Module);

  std::vector<std::string> Payloads;
  StringPayloadProvider Provider(Payloads);
  StructuredCFG Cfg = LLVMFunctionCFGBuilder::build(*F, Provider);

  assert(Cfg.hasEdge(1, 4));
  assert(Cfg.hasEdge(2, 5));
  assert(!Cfg.hasEdge(1, 3));
  assert(!Cfg.hasEdge(2, 3));

  const CFGBlock *ThenEdge = Cfg.getBlock(4);
  const CFGBlock *ElseEdge = Cfg.getBlock(5);
  assert(ThenEdge != nullptr);
  assert(ElseEdge != nullptr);
  assert(ThenEdge->Origin == CFGBlockOrigin::Synthetic);
  assert(ElseEdge->Origin == CFGBlockOrigin::Synthetic);
  assert(ThenEdge->CreatedBy == CFGBlockCreator::SAILRDephication);
  assert(ElseEdge->CreatedBy == CFGBlockCreator::SAILRDephication);
  assert(ThenEdge->SyntheticSource == 1);
  assert(ThenEdge->SyntheticTarget == 3);
  assert(ElseEdge->SyntheticSource == 2);
  assert(ElseEdge->SyntheticTarget == 3);
  assert(ThenEdge->Successors == std::vector<BlockId>({3}));
  assert(ElseEdge->Successors == std::vector<BlockId>({3}));
  assert(ThenEdge->Statements.size() == 2);
  assert(ElseEdge->Statements.size() == 2);
  assert(Payloads[ThenEdge->Statements[0].Id] == "x = a;");
  assert(Payloads[ThenEdge->Statements[1].Id] == "y = c;");
  assert(Payloads[ElseEdge->Statements[0].Id] == "x = b;");
  assert(Payloads[ElseEdge->Statements[1].Id] == "y = d;");

  const std::vector<DephicationVVar> &VVars = Cfg.dephicationVVars();
  const std::vector<DephicationIncoming> &Incomings =
      Cfg.dephicationIncomings();
  assert(VVars.size() == 2);
  assert(VVars[0].Id == 0);
  assert(VVars[0].Name == "x");
  assert(VVars[0].MergeBlock == 3);
  assert(VVars[1].Id == 1);
  assert(VVars[1].Name == "y");
  assert(VVars[1].MergeBlock == 3);
  assert(Incomings.size() == 4);
  assert(Incomings[0].Target == 0);
  assert(Incomings[0].SourceTarget == 0);
  assert(Incomings[0].IncomingBlock == 1);
  assert(Incomings[0].MergeBlock == 3);
  assert(Incomings[0].EdgeBlock == 4);
  assert(Incomings[0].Assignment.Id == ThenEdge->Statements[0].Id);
  assert(Incomings[0].IncomingName == "a");
  assert(Incomings[1].Target == 1);
  assert(Incomings[1].SourceTarget == 1);
  assert(Incomings[1].IncomingBlock == 1);
  assert(Incomings[1].MergeBlock == 3);
  assert(Incomings[1].EdgeBlock == 4);
  assert(Incomings[1].Assignment.Id == ThenEdge->Statements[1].Id);
  assert(Incomings[1].IncomingName == "c");
  assert(Incomings[2].Target == 0);
  assert(Incomings[2].SourceTarget == 0);
  assert(Incomings[2].IncomingBlock == 2);
  assert(Incomings[2].MergeBlock == 3);
  assert(Incomings[2].EdgeBlock == 5);
  assert(Incomings[2].Assignment.Id == ElseEdge->Statements[0].Id);
  assert(Incomings[2].IncomingName == "b");
  assert(Incomings[3].Target == 1);
  assert(Incomings[3].SourceTarget == 1);
  assert(Incomings[3].IncomingBlock == 2);
  assert(Incomings[3].MergeBlock == 3);
  assert(Incomings[3].EdgeBlock == 5);
  assert(Incomings[3].Assignment.Id == ElseEdge->Statements[1].Id);
  assert(Incomings[3].IncomingName == "d");
}
void testStructuredCFGRemoveBlockMaterializesCopiedBody() {
  StructuredCFG Cfg;
  CFGBlock Source = block(10, {});
  Source.Statements.push_back({7});
  Cfg.addBlock(std::move(Source));

  BlockId CopyId = Cfg.duplicateBlock(10, {});
  assert(CopyId != InvalidBlockId);
  assert(Cfg.removeBlock(10));

  const CFGBlock *Copy = Cfg.getBlock(CopyId);
  assert(Copy != nullptr);
  assert(Copy->Origin == CFGBlockOrigin::Copied);
  assert(Copy->SourceBlock == 10);
  assert(Copy->CopyKind == CFGBlockCopyKind::RegionCopy);
  assert(Copy->BodyMaterialized);
  assert(Copy->BodyBlock == CopyId);
  assert(Cfg.getBodyBlock(CopyId) == Copy);
  assert(hasSinglePayload(Copy->Statements, 7));
}
void testStructuredCFGRemoveBlockRejectsUnmaterializedCopy() {
  StructuredCFG Cfg;

  CFGBlock Source = switchBlock(10, {11, 12});
  Source.Cases.front().Value = {71};
  Cfg.addBlock(std::move(Source));
  Cfg.addBlock(block(11, {}));
  Cfg.addBlock(block(12, {}));

  CFGBlock Copy = switchBlock(20, {11});
  Copy.Origin = CFGBlockOrigin::Copied;
  Copy.SourceBlock = 10;
  Copy.CopyKind = CFGBlockCopyKind::RegionCopy;
  Copy.CreatedBy = CFGBlockCreator::SAILRDeoptimization;
  Copy.BodyBlock = 10;
  Copy.BodyMaterialized = false;
  Cfg.addBlock(std::move(Copy));

  assert(!Cfg.removeBlock(10));

  const CFGBlock *SourceBlock = Cfg.getBlock(10);
  const CFGBlock *CopyBlock = Cfg.getBlock(20);
  assert(SourceBlock != nullptr && CopyBlock != nullptr);
  assert(CopyBlock->BodyBlock == 10);
  assert(!CopyBlock->BodyMaterialized);
  assert(CopyBlock->Successors == std::vector<BlockId>{11});
}
void testStructuredCFGRemoveBlockIsAtomicOnMaterializeFailure() {
  StructuredCFG Cfg;

  CFGBlock Source = switchBlock(10, {11, 12});
  Source.Statements.push_back({70});
  Source.Cases.front().Value = {71};
  Cfg.addBlock(std::move(Source));
  Cfg.addBlock(block(11, {}));
  Cfg.addBlock(block(12, {}));

  CFGBlock GoodCopy = switchBlock(20, {11, 12});
  GoodCopy.Origin = CFGBlockOrigin::Copied;
  GoodCopy.SourceBlock = 10;
  GoodCopy.CopyKind = CFGBlockCopyKind::RegionCopy;
  GoodCopy.CreatedBy = CFGBlockCreator::SAILRDeoptimization;
  GoodCopy.BodyBlock = 10;
  GoodCopy.BodyMaterialized = false;
  Cfg.addBlock(std::move(GoodCopy));

  CFGBlock BadCopy = switchBlock(30, {11, 12});
  BadCopy.Origin = CFGBlockOrigin::Copied;
  BadCopy.SourceBlock = 10;
  BadCopy.CopyKind = CFGBlockCopyKind::RegionCopy;
  BadCopy.CreatedBy = CFGBlockCreator::SAILRDeoptimization;
  BadCopy.BodyBlock = 10;
  BadCopy.BodyMaterialized = false;
  Cfg.addBlock(std::move(BadCopy));

  Cfg.setPayloadMaterializeHook(
      [](const PayloadMaterializeContext &Context, PayloadMaterializeKind Kind,
         PayloadRef Payload, std::size_t) -> std::optional<PayloadRef> {
        if (Context.CopyBlock == 30 &&
            Kind == PayloadMaterializeKind::Statement) {
          return std::nullopt;
        }
        return Payload;
      });

  assert(!Cfg.removeBlock(10));

  const CFGBlock *SourceBlock = Cfg.getBlock(10);
  const CFGBlock *GoodCopyBlock = Cfg.getBlock(20);
  const CFGBlock *BadCopyBlock = Cfg.getBlock(30);
  assert(SourceBlock != nullptr && GoodCopyBlock != nullptr &&
         BadCopyBlock != nullptr);
  assert(hasSinglePayload(SourceBlock->Statements, 70));
  assert(!GoodCopyBlock->BodyMaterialized);
  assert(GoodCopyBlock->BodyBlock == 10);
  assert(GoodCopyBlock->Statements.empty());
  assert(GoodCopyBlock->Condition.Id == InvalidPayloadId);
  assert(!BadCopyBlock->BodyMaterialized);
  assert(BadCopyBlock->BodyBlock == 10);
  assert(BadCopyBlock->Statements.empty());
  assert(BadCopyBlock->Condition.Id == InvalidPayloadId);
}
void testStructuredCFGRemoveBlocksIsAtomicOnLaterFailure() {
  StructuredCFG Cfg;

  Cfg.addBlock(block(10, {11}));
  CFGBlock Source = switchBlock(11, {12, 13});
  Source.Cases.front().Value = {71};
  Cfg.addBlock(std::move(Source));
  Cfg.addBlock(block(12, {}));
  Cfg.addBlock(block(13, {}));

  CFGBlock BadCopy = switchBlock(20, {12});
  BadCopy.Origin = CFGBlockOrigin::Copied;
  BadCopy.SourceBlock = 11;
  BadCopy.CopyKind = CFGBlockCopyKind::RegionCopy;
  BadCopy.CreatedBy = CFGBlockCreator::SAILRDeoptimization;
  BadCopy.BodyBlock = 11;
  BadCopy.BodyMaterialized = false;
  Cfg.addBlock(std::move(BadCopy));

  assert(!Cfg.removeBlocks({10, 11}));

  const CFGBlock *First = Cfg.getBlock(10);
  const CFGBlock *SourceBlock = Cfg.getBlock(11);
  const CFGBlock *BadCopyBlock = Cfg.getBlock(20);
  assert(First != nullptr && SourceBlock != nullptr && BadCopyBlock != nullptr);
  assert(First->Successors == std::vector<BlockId>{11});
  assert(!BadCopyBlock->BodyMaterialized);
  assert(BadCopyBlock->BodyBlock == 11);
  assert(BadCopyBlock->Condition.Id == InvalidPayloadId);
}
void testStructuredCFGMaterializesCopiedSwitchWithoutRewritingTargets() {
  StructuredCFG Cfg;

  CFGBlock Switch = switchBlock(10, {11, 12});
  Switch.Condition = {70};
  Switch.Cases.clear();
  Switch.Cases.push_back({{71}, 12});
  Switch.Cases.push_back({{72}, 11});
  Cfg.addBlock(std::move(Switch));

  CFGBlock Body = block(11, {13});
  Body.Statements.push_back({31});
  Cfg.addBlock(std::move(Body));

  Cfg.addBlock(block(12, {}));
  Cfg.addBlock(block(13, {}));

  std::optional<DuplicatedRegion> CopyRegion = Cfg.duplicateRegion({10, 11});
  assert(CopyRegion.has_value());

  BlockId CopySwitchId = CopyRegion->copyOf(10);
  BlockId CopyBodyId = CopyRegion->copyOf(11);
  assert(CopySwitchId != InvalidBlockId);
  assert(CopyBodyId != InvalidBlockId);

  std::size_t CaseRewrites = 0;
  Cfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeKind Kind, PayloadRef Payload,
          std::size_t Index) -> std::optional<PayloadRef> {
        if (Kind != PayloadMaterializeKind::SwitchCaseValue) {
          return Payload;
        }

        assert(Context.SourceBlock == 10);
        assert(Context.BodyBlock == 10);
        assert(Context.CopyBlock == CopySwitchId);
        assert(Context.CopiedFromBlock == 10);
        assert(Context.OriginalPredecessor == 90);
        assert(Context.NewPredecessor == 91);
        assert(Context.OriginalCases.size() == 2);
        assert(Context.NewCases.size() == 2);
        assert(Context.OriginalCases[0].Value.Id == 71);
        assert(Context.OriginalCases[1].Value.Id == 72);
        assert(Context.NewCases[0].Value.Id == InvalidPayloadId);
        assert(Context.NewCases[1].Value.Id == InvalidPayloadId);
        assert(Context.OriginalCases[0].Target == 12);
        assert(Context.OriginalCases[1].Target == 11);
        assert(Context.NewCases[0].Target == 12);
        assert(Context.NewCases[1].Target == CopyBodyId);
        assert(Context.OriginalSuccessors == std::vector<BlockId>({11, 12}));
        assert(Context.NewSuccessors ==
               std::vector<BlockId>({CopyBodyId, 12}));
        assert(Context.OriginalTerminator == TerminatorKind::Switch);
        assert(Context.NewTerminator == TerminatorKind::Switch);
        if (Index == 0) {
          assert(Context.OriginalTarget == 12);
          assert(Context.NewTarget == 12);
        } else {
          assert(Index == 1);
          assert(Context.OriginalTarget == 11);
          assert(Context.NewTarget == CopyBodyId);
        }
        ++CaseRewrites;
        return PayloadRef{Payload.Id + 1000 + Index};
      });

  assert(Cfg.materializeBlockBody(CopySwitchId, 90, 91));
  const CFGBlock *CopySwitch = Cfg.getBlock(CopySwitchId);
  assert(CopySwitch != nullptr);
  assert(CopySwitch->Origin == CFGBlockOrigin::Copied);
  assert(CopySwitch->SourceBlock == 10);
  assert(CopySwitch->CopyKind == CFGBlockCopyKind::RegionCopy);
  assert(CopySwitch->BodyMaterialized);
  assert(CopySwitch->BodyBlock == CopySwitchId);
  assert(CopySwitch->Terminator == TerminatorKind::Switch);
  assert(CopySwitch->Condition.Id == 70);
  assert(CopySwitch->Successors == std::vector<BlockId>({CopyBodyId, 12}));
  assert(CopySwitch->Cases.size() == 2);
  assert(CopySwitch->Cases[0].Value.Id == 1071);
  assert(CopySwitch->Cases[0].Target == 12);
  assert(CopySwitch->Cases[1].Value.Id == 1073);
  assert(CopySwitch->Cases[1].Target == CopyBodyId);
  assert(CaseRewrites == 2);
}
void testStructuredCFGDuplicateCopyKeepsSwitchBodySource() {
  StructuredCFG Cfg;

  CFGBlock Source = switchBlock(10, {11, 12});
  Source.Condition = {70};
  Source.Cases.front().Value = {71};
  Cfg.addBlock(std::move(Source));
  Cfg.addBlock(block(11, {}));
  Cfg.addBlock(block(12, {}));

  BlockId CopyId = Cfg.duplicateBlock(10, {11, 12});
  assert(CopyId == 13);
  BlockId CopyCopyId = Cfg.duplicateBlock(CopyId, {11, 12});
  assert(CopyCopyId == 14);

  const CFGBlock *CopyCopy = Cfg.getBlock(CopyCopyId);
  assert(CopyCopy != nullptr);
  assert(CopyCopy->Origin == CFGBlockOrigin::Copied);
  assert(CopyCopy->SourceBlock == 10);
  assert(CopyCopy->CopiedFromBlock == CopyId);
  assert(CopyCopy->BodyBlock == 10);
  assert(CopyCopy->Successors == std::vector<BlockId>({11, 12}));
  assert(CopyCopy->Cases.size() == 1);
  assert(CopyCopy->Cases.front().Target == 12);
  assert(CopyCopy->Cases.front().Value.Id == InvalidPayloadId);

  std::size_t CaseRewrites = 0;
  Cfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeKind Kind, PayloadRef Payload,
          std::size_t Index) -> std::optional<PayloadRef> {
        if (Kind != PayloadMaterializeKind::SwitchCaseValue) {
          return Payload;
        }
        assert(Context.SourceBlock == 10);
        assert(Context.BodyBlock == 10);
        assert(Context.CopyBlock == CopyCopyId);
        assert(Context.CopiedFromBlock == CopyId);
        assert(Context.OriginalCases.size() == 1);
        assert(Context.NewCases.size() == 1);
        assert(Context.OriginalCases.front().Target == 12);
        assert(Context.NewCases.front().Target == 12);
        assert(Context.OriginalSuccessors == std::vector<BlockId>({11, 12}));
        assert(Context.NewSuccessors == std::vector<BlockId>({11, 12}));
        assert(Context.OriginalTarget == 12);
        assert(Context.NewTarget == 12);
        assert(Index == 0);
        ++CaseRewrites;
        return PayloadRef{Payload.Id + 1000};
      });

  assert(Cfg.materializeBlockBody(CopyCopyId));
  CopyCopy = Cfg.getBlock(CopyCopyId);
  assert(CopyCopy != nullptr);
  assert(CopyCopy->BodyMaterialized);
  assert(CopyCopy->BodyBlock == CopyCopyId);
  assert(CopyCopy->Successors == std::vector<BlockId>({11, 12}));
  assert(CopyCopy->Cases.front().Value.Id == 1071);
  assert(CopyCopy->Cases.front().Target == 12);
  assert(CaseRewrites == 1);
}
void testStructuredCFGMaterializeCopyOfCopyKeepsSwitchIdentity() {
  StructuredCFG Cfg;

  CFGBlock Source = switchBlock(10, {11, 12});
  Source.Condition = {70};
  Source.Cases.front().Value = {71};
  Cfg.addBlock(std::move(Source));
  Cfg.addBlock(block(11, {}));
  Cfg.addBlock(block(12, {}));

  BlockId CopyId = Cfg.duplicateBlock(10, {11, 12});
  assert(CopyId == 13);
  BlockId CopyCopyId = Cfg.duplicateBlock(CopyId, {11, 12});
  assert(CopyCopyId == 14);

  bool SawCopyOfCopy = false;
  Cfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeKind Kind, PayloadRef Payload,
          std::size_t Index) -> std::optional<PayloadRef> {
        if (Kind != PayloadMaterializeKind::SwitchCaseValue) {
          return Payload;
        }

        assert(Context.SourceBlock == 10);
        assert(Context.BodyBlock == 10);
        assert(Context.CopyBlock == CopyCopyId);
        assert(Context.CopiedFromBlock == CopyId);
        assert(Context.OriginalCases.size() == 1);
        assert(Context.NewCases.size() == 1);
        assert(Context.OriginalCases.front().Target == 12);
        assert(Context.NewCases.front().Target == 12);
        assert(Context.OriginalSuccessors == std::vector<BlockId>({11, 12}));
        assert(Context.NewSuccessors == std::vector<BlockId>({11, 12}));
        assert(Context.OriginalTarget == 12);
        assert(Context.NewTarget == 12);
        assert(Index == 0);
        SawCopyOfCopy = true;
        return PayloadRef{Payload.Id + 1000};
      });

  assert(Cfg.materializeBlockBody(CopyCopyId));
  const CFGBlock *CopyCopy = Cfg.getBlock(CopyCopyId);
  assert(CopyCopy != nullptr);
  assert(CopyCopy->BodyMaterialized);
  assert(CopyCopy->BodyBlock == CopyCopyId);
  assert(CopyCopy->Cases.front().Value.Id == 1071);
  assert(CopyCopy->Cases.front().Target == 12);
  assert(SawCopyOfCopy);
}
void testStructuredCFGMaterializeRejectsMismatchedSwitchCases() {
  StructuredCFG Cfg;

  CFGBlock Source = switchBlock(10, {11, 12});
  Source.Condition = {70};
  Source.Cases.front().Value = {71};
  Cfg.addBlock(std::move(Source));
  Cfg.addBlock(block(11, {}));
  Cfg.addBlock(block(12, {}));

  CFGBlock Copy = switchBlock(20, {11});
  Copy.Origin = CFGBlockOrigin::Copied;
  Copy.SourceBlock = 10;
  Copy.CopyKind = CFGBlockCopyKind::RegionCopy;
  Copy.CreatedBy = CFGBlockCreator::SAILRDeoptimization;
  Copy.BodyBlock = 10;
  Copy.BodyMaterialized = false;
  Cfg.addBlock(std::move(Copy));

  assert(!Cfg.materializeBlockBody(20));

  const CFGBlock *CopyBlock = Cfg.getBlock(20);
  assert(CopyBlock != nullptr);
  assert(!CopyBlock->BodyMaterialized);
  assert(CopyBlock->BodyBlock == 10);
  assert(CopyBlock->Statements.empty());
  assert(CopyBlock->Condition.Id == InvalidPayloadId);
  assert(CopyBlock->Cases.empty());
}
void testStructuredCFGRejectsInconsistentCopiedSwitchSuccessors() {
  StructuredCFG Cfg;

  CFGBlock Switch = switchBlock(10, {11, 12});
  Cfg.addBlock(std::move(Switch));
  Cfg.addBlock(block(11, {}));
  Cfg.addBlock(block(12, {}));
  Cfg.addBlock(block(13, {}));

  assert(Cfg.duplicateBlock(10, {13}) == InvalidBlockId);

  const CFGBlock *Original = Cfg.getBlock(10);
  assert(Original != nullptr);
  assert(Original->Successors == std::vector<BlockId>({11, 12}));
  assert(Original->Cases.size() == 1);
  assert(Original->Cases.front().Target == 12);
}
void testStructuredCFGMaterializeFailsWhenBodySourceIsMissing() {
  StructuredCFG Cfg;

  CFGBlock Copy = block(20, {});
  Copy.Origin = CFGBlockOrigin::Copied;
  Copy.SourceBlock = 10;
  Copy.CopyKind = CFGBlockCopyKind::RegionCopy;
  Copy.CreatedBy = CFGBlockCreator::SAILRDeoptimization;
  Copy.BodyBlock = 10;
  Copy.BodyMaterialized = false;
  Copy.Statements.push_back({7});
  Cfg.addBlock(std::move(Copy));

  assert(!Cfg.materializeBlockBody(20));

  const CFGBlock *Block = Cfg.getBlock(20);
  assert(Block != nullptr);
  assert(Block->Origin == CFGBlockOrigin::Copied);
  assert(Block->SourceBlock == 10);
  assert(Block->CopyKind == CFGBlockCopyKind::RegionCopy);
  assert(!Block->BodyMaterialized);
  assert(Block->BodyBlock == 10);
  assert(hasSinglePayload(Block->Statements, 7));
}
void testStructuredCFGRedirectPredecessorsIsAtomic() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {3}));
  Cfg.addBlock(block(2, {}));
  Cfg.addBlock(block(3, {}));
  Cfg.addBlock(block(4, {}));

  assert(!Cfg.redirectPredecessors(2, 4, {0, 1}));
  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block1 = Cfg.getBlock(1);
  assert(Block0 != nullptr && Block1 != nullptr);
  assert(Block0->Successors == std::vector<BlockId>{2});
  assert(Block1->Successors == std::vector<BlockId>{3});

  assert(Cfg.redirectPredecessors(2, 4, {0}));
  assert(Block0->Successors == std::vector<BlockId>{4});
}
void testStructuredCFGRedirectPredecessorsUpdatesSwitchCases() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {1, 2}));
  Cfg.addBlock(block(1, {}));
  Cfg.addBlock(block(2, {}));
  Cfg.addBlock(block(3, {}));

  assert(Cfg.redirectPredecessors(2, 3, {0}));
  const CFGBlock *Switch = Cfg.getBlock(0);
  assert(Switch != nullptr);
  assert(Switch->Successors == std::vector<BlockId>({1, 3}));
  assert(Switch->Cases.size() == 1);
  assert(Switch->Cases.front().Target == 3);
}
void testStructuredCFGReplaceEdgeUpdatesSwitchCases() {
  StructuredCFG Cfg;

  CFGBlock Switch = switchBlock(0, {9});
  Switch.Cases.push_back({{}, 2});
  Cfg.addBlock(std::move(Switch));
  Cfg.addBlock(block(2, {}));
  Cfg.addBlock(block(9, {}));

  assert(Cfg.replaceEdge(0, 2, 3));
  const CFGBlock *Block = Cfg.getBlock(0);
  assert(Block != nullptr);
  assert(Block->Successors == std::vector<BlockId>{9});
  assert(Block->Cases.size() == 1);
  assert(Block->Cases.front().Target == 3);
  assert(!Cfg.hasEdge(0, 2));
  assert(Cfg.hasEdge(0, 3));
}
void testStructuredCFGFindsCaseOnlyPredecessors() {
  StructuredCFG Cfg;

  CFGBlock Switch = switchBlock(0, {9});
  Switch.Cases.push_back({{}, 2});
  Cfg.addBlock(std::move(Switch));
  Cfg.addBlock(block(2, {}));
  Cfg.addBlock(block(9, {}));

  assert(Cfg.hasEdge(0, 2));
  assert(Cfg.predecessorsOf(2) == std::vector<BlockId>{0});
}
void testStructuredCFGSuccessorsOfIncludesCaseTargets() {
  StructuredCFG Cfg;

  CFGBlock Switch = switchBlock(0, {9});
  Switch.Cases.push_back({{}, 2});
  Cfg.addBlock(std::move(Switch));
  Cfg.addBlock(block(2, {}));
  Cfg.addBlock(block(9, {}));

  assert(Cfg.successorsOf(0) == std::vector<BlockId>({9, 2}));
}
void testStructuredCFGSuccessorsOfDeduplicatesCaseTargets() {
  StructuredCFG Cfg;

  CFGBlock Switch = switchBlock(0, {9, 2});
  Switch.Cases.push_back({{}, 2});
  Cfg.addBlock(std::move(Switch));
  Cfg.addBlock(block(2, {}));
  Cfg.addBlock(block(9, {}));

  assert(Cfg.successorsOf(0) == std::vector<BlockId>({9, 2}));
}
void testStructuredCFGClassifiesSwitchEdges() {
  StructuredCFG Cfg;

  CFGBlock Switch = switchBlock(0, {9, 2});
  Switch.Cases.push_back({{}, 9});
  Cfg.addBlock(std::move(Switch));
  Cfg.addBlock(block(2, {}));
  Cfg.addBlock(block(9, {}));

  assert(Cfg.switchEdgeKind(0, 9) == SwitchEdgeKind::DefaultAndCase);
  assert(Cfg.switchEdgeKind(0, 2) == SwitchEdgeKind::CaseOnly);
  assert(Cfg.switchEdgeKind(0, 7) == SwitchEdgeKind::Unknown);
  assert(Cfg.switchEdgeKind(2, 9) == SwitchEdgeKind::Unknown);
}
void testStructuredCFGDuplicateRegionRewritesInternalEdges() {
  StructuredCFG Cfg;

  CFGBlock Switch = switchBlock(10, {11, 12});
  Switch.Cases.push_back({{}, 11});
  Cfg.addBlock(std::move(Switch));

  CFGBlock Body = block(11, {13});
  Body.Statements.push_back({31});
  Cfg.addBlock(std::move(Body));

  Cfg.addBlock(block(12, {}));
  Cfg.addBlock(block(13, {}));

  std::optional<DuplicatedRegion> CopyRegion = Cfg.duplicateRegion({10, 11});
  assert(CopyRegion.has_value());
  assert(CopyRegion->CopyKind == CFGBlockCopyKind::RegionCopy);
  assert(CopyRegion->CreatedBy == CFGBlockCreator::SAILRDeoptimization);

  BlockId CopySwitchId = CopyRegion->copyOf(10);
  BlockId CopyBodyId = CopyRegion->copyOf(11);
  assert(CopySwitchId != InvalidBlockId);
  assert(CopyBodyId != InvalidBlockId);
  assert(CopyRegion->originalOf(CopySwitchId) == 10);
  assert(CopyRegion->originalOf(CopyBodyId) == 11);
  assert(CopyRegion->originalOf(12) == InvalidBlockId);

  const CFGBlock *CopySwitch = Cfg.getBlock(CopySwitchId);
  const CFGBlock *CopyBody = Cfg.getBlock(CopyBodyId);
  assert(CopySwitch != nullptr && CopyBody != nullptr);
  assert(CopySwitch->Origin == CFGBlockOrigin::Copied);
  assert(CopyBody->Origin == CFGBlockOrigin::Copied);
  assert(CopySwitch->SourceBlock == 10);
  assert(CopyBody->SourceBlock == 11);
  assert(CopySwitch->CopyKind == CFGBlockCopyKind::RegionCopy);
  assert(CopyBody->CopyKind == CFGBlockCopyKind::RegionCopy);
  assert(!CopySwitch->BodyMaterialized);
  assert(!CopyBody->BodyMaterialized);
  assert(CopySwitch->BodyBlock == 10);
  assert(CopyBody->BodyBlock == 11);
  assert(CopySwitch->Successors == std::vector<BlockId>({CopyBodyId, 12}));
  assert(CopySwitch->Cases.size() == 2);
  assert(CopySwitch->Cases[0].Target == 12);
  assert(CopySwitch->Cases[1].Target == CopyBodyId);
  assert(CopyBody->Successors == std::vector<BlockId>{13});
  assert(CopyBody->Statements.empty());
  assert(Cfg.materializeBlockBody(CopyBodyId));
  CopyBody = Cfg.getBlock(CopyBodyId);
  assert(CopyBody != nullptr);
  assert(hasSinglePayload(CopyBody->Statements, 31));
}
void testStructuredCFGDuplicateRegionKeepsSyntheticForwarderIdentity() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  BlockId Forwarder = Cfg.createSyntheticForwarder(
      10, 2, CFGBlockCreator::SAILRDeoptimization);
  assert(Forwarder != InvalidBlockId);
  Cfg.addBlock(block(2, {}));

  bool SawCommit = false;
  Cfg.setPayloadMaterializeResultHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeResult Result,
          const std::vector<PayloadRef> &Payloads) {
        assert(Context.CopyBlock != InvalidBlockId);
        assert(Context.SourceBlock == Forwarder);
        assert(Context.BodyBlock == Forwarder);
        assert(Context.SyntheticSource == 10);
        assert(Context.SyntheticTarget == 2);
        assert(Result == PayloadMaterializeResult::Committed);
        assert(Payloads.empty());
        SawCommit = true;
      });

  std::optional<DuplicatedRegion> CopyRegion =
      Cfg.duplicateRegion({Forwarder});
  assert(CopyRegion.has_value());

  BlockId CopyId = CopyRegion->copyOf(Forwarder);
  const CFGBlock *Copy = Cfg.getBlock(CopyId);
  assert(Copy != nullptr);
  assert(Copy->Id != Forwarder);
  assert(Copy->Origin == CFGBlockOrigin::Copied);
  assert(Copy->SourceBlock == Forwarder);
  assert(Copy->CopyKind == CFGBlockCopyKind::RegionCopy);
  assert(Copy->CreatedBy == CFGBlockCreator::SAILRDeoptimization);
  assert(Copy->Successors == std::vector<BlockId>{2});
  assert(Copy->SyntheticSource == 10);
  assert(Copy->SyntheticTarget == 2);
  assert(Cfg.materializeBlockBody(CopyId));
  Copy = Cfg.getBlock(CopyId);
  assert(Copy != nullptr);
  assert(Copy->Origin == CFGBlockOrigin::Copied);
  assert(Copy->SourceBlock == Forwarder);
  assert(Copy->CopyKind == CFGBlockCopyKind::RegionCopy);
  assert(Copy->CreatedBy == CFGBlockCreator::SAILRDeoptimization);
  assert(Copy->BodyMaterialized);
  assert(Copy->BodyBlock == CopyId);
  assert(Copy->Statements.empty());
  assert(Copy->Successors == std::vector<BlockId>{2});
  assert(Copy->SyntheticSource == 10);
  assert(Copy->SyntheticTarget == 2);
  assert(SawCommit);
}
void testStructuredCFGDuplicateDephicationEdgeCopiesMetadata() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(1, {4}));

  CFGBlock Edge = block(4, {3});
  Edge.Origin = CFGBlockOrigin::Synthetic;
  Edge.CopyKind = CFGBlockCopyKind::SyntheticForwarder;
  Edge.CreatedBy = CFGBlockCreator::SAILRDephication;
  Edge.SyntheticSource = 1;
  Edge.SyntheticTarget = 3;
  Edge.Statements.push_back({40});
  Cfg.addBlock(std::move(Edge));
  Cfg.addBlock(block(3, {}));

  VVarId VVar = Cfg.addDephicationVVar("x", 3);
  Cfg.addDephicationIncoming(VVar, 1, 3, 4, {40}, "a");

  std::optional<DuplicatedRegion> CopyRegion = Cfg.duplicateRegion({1, 4, 3});
  assert(CopyRegion.has_value());

  BlockId CopyIncoming = CopyRegion->copyOf(1);
  BlockId CopyEdge = CopyRegion->copyOf(4);
  BlockId CopyMerge = CopyRegion->copyOf(3);
  assert(CopyIncoming != InvalidBlockId);
  assert(CopyEdge != InvalidBlockId);
  assert(CopyMerge != InvalidBlockId);

  const std::vector<DephicationIncoming> &Incomings =
      Cfg.dephicationIncomings();
  assert(Incomings.size() == 2);
  assert(Incomings[0].IncomingBlock == 1);
  assert(Incomings[0].MergeBlock == 3);
  assert(Incomings[0].EdgeBlock == 4);
  assert(Incomings[0].Target == VVar);
  assert(Incomings[0].SourceTarget == VVar);
  assert(Incomings[0].SourceIncomingBlock == 1);
  assert(Incomings[0].SourceMergeBlock == 3);
  assert(Incomings[0].SourceEdgeBlock == 4);
  assert(Incomings[0].Assignment.Id == 40);
  assert(Incomings[1].IncomingBlock == CopyIncoming);
  assert(Incomings[1].MergeBlock == CopyMerge);
  assert(Incomings[1].EdgeBlock == CopyEdge);
  assert(Incomings[1].Target != VVar);
  assert(Incomings[1].SourceTarget == VVar);
  assert(Incomings[1].SourceIncomingBlock == 1);
  assert(Incomings[1].SourceMergeBlock == 3);
  assert(Incomings[1].SourceEdgeBlock == 4);
  assert(Incomings[1].Assignment.Id == 40);

  const std::vector<DephicationVVar> &VVarsAfterCopy = Cfg.dephicationVVars();
  assert(VVarsAfterCopy.size() == 2);
  assert(VVarsAfterCopy[0].Id == VVar);
  assert(VVarsAfterCopy[0].MergeBlock == 3);
  VVarId CopyVVar = VVarsAfterCopy[1].Id;
  assert(VVarsAfterCopy[1].MergeBlock == CopyMerge);
  assert(VVarsAfterCopy[1].Name == "x");

  bool SawDephicationAssignment = false;
  Cfg.setPayloadMaterializeHook(
      [CopyEdge, CopyMerge, CopyVVar, VVar,
       &SawDephicationAssignment](const PayloadMaterializeContext &Context,
         PayloadMaterializeKind Kind,
         PayloadRef Payload, std::size_t) -> std::optional<PayloadRef> {
        assert(Context.DephicationVVarCopies.size() == 1);
        assert(Context.DephicationVVarCopies.begin()->first == VVar);
        assert(Context.DephicationVVarCopies.begin()->second == CopyVVar);
        assert(Context.DephicationVVars.size() == 1);
        assert(Context.DephicationVVars.front().Name == "x");
        assert(Context.DephicationVVars.front().MergeBlock == CopyMerge);
        assert(Context.DephicationIncomings.size() == 1);
        assert(Context.DephicationIncomings.front().Target == CopyVVar);
        assert(Context.DephicationIncomings.front().EdgeBlock == CopyEdge);
        if (Kind == PayloadMaterializeKind::DephicationAssignment) {
          SawDephicationAssignment = true;
          assert(Context.CurrentDephicationIncoming.has_value());
          assert(Context.CurrentDephicationIncoming->Target == CopyVVar);
          assert(Context.CurrentDephicationIncoming->Assignment.Id ==
                 Payload.Id);
          return PayloadRef{Payload.Id + 1000};
        }
        assert(!Context.CurrentDephicationIncoming.has_value());
        return Payload;
      });
  assert(Cfg.materializeBlockBody(CopyEdge));
  assert(SawDephicationAssignment);

  const CFGBlock *CopyEdgeBlock = Cfg.getBlock(CopyEdge);
  assert(CopyEdgeBlock != nullptr);
  assert(CopyEdgeBlock->Statements.size() == 1);
  assert(CopyEdgeBlock->Statements.front().Id == 1040);
  assert(Cfg.dephicationIncomings()[1].Assignment.Id == 1040);
}
void testStructuredCFGQueriesDephicationEdgeContext() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(1, {4}));

  CFGBlock Edge = block(4, {3});
  Edge.Origin = CFGBlockOrigin::Synthetic;
  Edge.CopyKind = CFGBlockCopyKind::SyntheticForwarder;
  Edge.CreatedBy = CFGBlockCreator::SAILRDephication;
  Edge.SyntheticSource = 1;
  Edge.SyntheticTarget = 3;
  Edge.Statements.push_back({40});
  Cfg.addBlock(std::move(Edge));
  Cfg.addBlock(block(3, {}));

  VVarId VVar = Cfg.addDephicationVVar("x", 3);
  Cfg.addDephicationIncoming(VVar, 1, 3, 4, {40}, "a");

  DephicationEdgeContext OriginalContext = Cfg.dephicationEdgeContext(4);
  assert(OriginalContext.Incomings.size() == 1);
  assert(OriginalContext.VVars.size() == 1);
  assert(OriginalContext.VVars.front().Id == VVar);
  assert(OriginalContext.VVarCopies.empty());

  std::optional<DuplicatedRegion> CopyRegion = Cfg.duplicateRegion({1, 4, 3});
  assert(CopyRegion.has_value());
  BlockId CopyEdge = CopyRegion->copyOf(4);
  BlockId CopyMerge = CopyRegion->copyOf(3);
  assert(CopyEdge != InvalidBlockId);
  assert(CopyMerge != InvalidBlockId);

  DephicationEdgeContext CopyContext = Cfg.dephicationEdgeContext(CopyEdge);
  assert(CopyContext.Incomings.size() == 1);
  assert(CopyContext.VVars.size() == 1);
  assert(CopyContext.VVars.front().MergeBlock == CopyMerge);
  assert(CopyContext.VVarCopies.size() == 1);
  assert(CopyContext.VVarCopies.begin()->first == VVar);
  assert(CopyContext.VVarCopies.begin()->second ==
         CopyContext.VVars.front().Id);

  assert(Cfg.removeBlock(CopyMerge));
  DephicationEdgeContext RetiredContext = Cfg.dephicationEdgeContext(CopyEdge);
  assert(RetiredContext.Incomings.empty());
  assert(RetiredContext.VVars.empty());
  assert(RetiredContext.VVarCopies.empty());
}
void testStructuredCFGQueriesCopiedDephicationEdgeWithoutCopiedMerge() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(1, {4}));

  CFGBlock Edge = block(4, {3});
  Edge.Origin = CFGBlockOrigin::Synthetic;
  Edge.CopyKind = CFGBlockCopyKind::SyntheticForwarder;
  Edge.CreatedBy = CFGBlockCreator::SAILRDephication;
  Edge.SyntheticSource = 1;
  Edge.SyntheticTarget = 3;
  Edge.Statements.push_back({40});
  Cfg.addBlock(std::move(Edge));
  Cfg.addBlock(block(3, {}));

  VVarId VVar = Cfg.addDephicationVVar("x", 3);
  Cfg.addDephicationIncoming(VVar, 1, 3, 4, {40}, "a");

  std::optional<DuplicatedRegion> CopyRegion = Cfg.duplicateRegion({1, 4});
  assert(CopyRegion.has_value());
  BlockId CopyEdge = CopyRegion->copyOf(4);
  assert(CopyEdge != InvalidBlockId);

  DephicationEdgeContext CopyContext = Cfg.dephicationEdgeContext(CopyEdge);
  assert(CopyContext.Incomings.size() == 1);
  assert(CopyContext.VVars.size() == 1);
  assert(CopyContext.VVars.front().Id == VVar);
  assert(CopyContext.VVarCopies.empty());
}
void testStructuredCFGMaterializeCopiedMergeReportsDephicationVVarCopy() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(1, {4}));

  CFGBlock Edge = block(4, {3});
  Edge.Origin = CFGBlockOrigin::Synthetic;
  Edge.CopyKind = CFGBlockCopyKind::SyntheticForwarder;
  Edge.CreatedBy = CFGBlockCreator::SAILRDephication;
  Edge.SyntheticSource = 1;
  Edge.SyntheticTarget = 3;
  Edge.Statements.push_back({40});
  Cfg.addBlock(std::move(Edge));

  CFGBlock Merge = block(3, {});
  Merge.Statements.push_back({41});
  Cfg.addBlock(std::move(Merge));

  VVarId VVar = Cfg.addDephicationVVar("x", 3);
  Cfg.addDephicationIncoming(VVar, 1, 3, 4, {40}, "a");

  std::optional<DuplicatedRegion> CopyRegion = Cfg.duplicateRegion({1, 4, 3});
  assert(CopyRegion.has_value());
  BlockId CopyMerge = CopyRegion->copyOf(3);
  assert(CopyMerge != InvalidBlockId);

  const std::vector<DephicationVVar> &VVars = Cfg.dephicationVVars();
  assert(VVars.size() == 2);
  VVarId CopyVVar = VVars[1].Id;
  assert(CopyVVar != VVar);
  assert(VVars[1].SourceId == VVar);
  assert(VVars[1].MergeBlock == CopyMerge);

  DephicationEdgeContext CopyMergeContext =
      Cfg.dephicationBlockContext(CopyMerge);
  assert(CopyMergeContext.Incomings.empty());
  assert(CopyMergeContext.VVars.size() == 1);
  assert(CopyMergeContext.VVars.front().Id == CopyVVar);
  assert(CopyMergeContext.VVarCopies.size() == 1);
  assert(CopyMergeContext.VVarCopies.begin()->first == VVar);
  assert(CopyMergeContext.VVarCopies.begin()->second == CopyVVar);

  bool SawCopiedVVar = false;
  Cfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeKind Kind, PayloadRef Payload,
          std::size_t) -> std::optional<PayloadRef> {
        if (Kind != PayloadMaterializeKind::Statement) {
          return Payload;
        }
        assert(Context.CopyBlock == CopyMerge);
        assert(Context.DephicationIncomings.empty());
        assert(Context.DephicationVVars.size() == 1);
        assert(Context.DephicationVVars.front().Id == CopyVVar);
        assert(Context.DephicationVVarCopies.size() == 1);
        assert(Context.DephicationVVarCopies.begin()->first == VVar);
        assert(Context.DephicationVVarCopies.begin()->second == CopyVVar);
        SawCopiedVVar = true;
        return PayloadRef{Payload.Id + 1000};
      });

  assert(Cfg.materializeBlockBody(CopyMerge));
  assert(SawCopiedVVar);

  const CFGBlock *CopyMergeBlock = Cfg.getBlock(CopyMerge);
  assert(CopyMergeBlock != nullptr);
  assert(CopyMergeBlock->Statements.size() == 1);
  assert(CopyMergeBlock->Statements.front().Id == 1041);
}
void testStructuredCFGDuplicateCopiedDephicationEdgeKeepsIdentityChain() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(1, {4}));

  CFGBlock Edge = block(4, {3});
  Edge.Origin = CFGBlockOrigin::Synthetic;
  Edge.CopyKind = CFGBlockCopyKind::SyntheticForwarder;
  Edge.CreatedBy = CFGBlockCreator::SAILRDephication;
  Edge.SyntheticSource = 1;
  Edge.SyntheticTarget = 3;
  Edge.Statements.push_back({40});
  Cfg.addBlock(std::move(Edge));

  CFGBlock Merge = block(3, {});
  Merge.Statements.push_back({41});
  Cfg.addBlock(std::move(Merge));

  VVarId VVar = Cfg.addDephicationVVar("x", 3);
  Cfg.addDephicationIncoming(VVar, 1, 3, 4, {40}, "a");

  std::optional<DuplicatedRegion> CopyRegion1 = Cfg.duplicateRegion({1, 4, 3});
  assert(CopyRegion1.has_value());
  BlockId CopyIncoming1 = CopyRegion1->copyOf(1);
  BlockId CopyEdge1 = CopyRegion1->copyOf(4);
  BlockId CopyMerge1 = CopyRegion1->copyOf(3);
  assert(CopyIncoming1 != InvalidBlockId);
  assert(CopyEdge1 != InvalidBlockId);
  assert(CopyMerge1 != InvalidBlockId);

  assert(Cfg.materializeBlockBody(CopyEdge1));
  const std::vector<DephicationVVar> &VVarsAfterFirstCopy = Cfg.dephicationVVars();
  assert(VVarsAfterFirstCopy.size() == 2);
  VVarId CopyVVar1 = VVarsAfterFirstCopy[1].Id;
  assert(VVarsAfterFirstCopy[1].SourceId == VVar);
  assert(VVarsAfterFirstCopy[1].MergeBlock == CopyMerge1);

  std::optional<DuplicatedRegion> CopyRegion2 =
      Cfg.duplicateRegion({CopyIncoming1, CopyEdge1, CopyMerge1});
  assert(CopyRegion2.has_value());
  BlockId CopyIncoming2 = CopyRegion2->copyOf(CopyIncoming1);
  BlockId CopyEdge2 = CopyRegion2->copyOf(CopyEdge1);
  BlockId CopyMerge2 = CopyRegion2->copyOf(CopyMerge1);
  assert(CopyIncoming2 != InvalidBlockId);
  assert(CopyEdge2 != InvalidBlockId);
  assert(CopyMerge2 != InvalidBlockId);

  const std::vector<DephicationVVar> &VVarsAfterSecondCopy =
      Cfg.dephicationVVars();
  assert(VVarsAfterSecondCopy.size() == 3);
  VVarId CopyVVar2 = VVarsAfterSecondCopy[2].Id;
  assert(VVarsAfterSecondCopy[2].SourceId == VVar);
  assert(VVarsAfterSecondCopy[2].MergeBlock == CopyMerge2);

  const std::vector<DephicationIncoming> &Incomings = Cfg.dephicationIncomings();
  assert(Incomings.size() == 3);
  assert(Incomings[2].IncomingBlock == CopyIncoming2);
  assert(Incomings[2].MergeBlock == CopyMerge2);
  assert(Incomings[2].EdgeBlock == CopyEdge2);
  assert(Incomings[2].SourceIncomingBlock == CopyIncoming1);
  assert(Incomings[2].SourceMergeBlock == CopyMerge1);
  assert(Incomings[2].SourceEdgeBlock == CopyEdge1);
  assert(Incomings[2].SourceTarget == CopyVVar1);
  assert(Incomings[2].Target == CopyVVar2);

  DephicationEdgeContext CopyContext = Cfg.dephicationEdgeContext(CopyEdge2);
  assert(CopyContext.Incomings.size() == 1);
  assert(CopyContext.VVars.size() == 1);
  assert(CopyContext.VVars.front().Id == CopyVVar2);
  assert(CopyContext.VVarCopies.size() == 1);
  assert(CopyContext.VVarCopies.begin()->first == CopyVVar1);
  assert(CopyContext.VVarCopies.begin()->second == CopyVVar2);
}
void testStructuredCFGDuplicateCopiedDephicationEdgeAfterOriginalRemoval() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(1, {4}));

  CFGBlock Edge = block(4, {3});
  Edge.Origin = CFGBlockOrigin::Synthetic;
  Edge.CopyKind = CFGBlockCopyKind::SyntheticForwarder;
  Edge.CreatedBy = CFGBlockCreator::SAILRDephication;
  Edge.SyntheticSource = 1;
  Edge.SyntheticTarget = 3;
  Edge.Statements.push_back({40});
  Cfg.addBlock(std::move(Edge));

  CFGBlock Merge = block(3, {});
  Merge.Statements.push_back({41});
  Cfg.addBlock(std::move(Merge));

  VVarId VVar = Cfg.addDephicationVVar("x", 3);
  Cfg.addDephicationIncoming(VVar, 1, 3, 4, {40}, "a");

  std::optional<DuplicatedRegion> FirstCopy = Cfg.duplicateRegion({1, 4, 3});
  assert(FirstCopy.has_value());
  BlockId CopyIncoming1 = FirstCopy->copyOf(1);
  BlockId CopyEdge1 = FirstCopy->copyOf(4);
  BlockId CopyMerge1 = FirstCopy->copyOf(3);
  assert(CopyIncoming1 != InvalidBlockId);
  assert(CopyEdge1 != InvalidBlockId);
  assert(CopyMerge1 != InvalidBlockId);
  assert(Cfg.dephicationVVars().size() == 2);
  VVarId CopyVVar1 = Cfg.dephicationVVars()[1].Id;

  assert(Cfg.removeBlocks({1, 4, 3}));
  assert(Cfg.getBlock(1) == nullptr);
  assert(Cfg.getBlock(4) == nullptr);
  assert(Cfg.getBlock(3) == nullptr);
  assert(Cfg.dephicationVVars()[0].Retired);
  assert(!Cfg.dephicationVVars()[1].Retired);
  assert(Cfg.dephicationIncomings().size() == 1);
  assert(Cfg.dephicationIncomings().front().IncomingBlock == CopyIncoming1);
  assert(Cfg.dephicationIncomings().front().MergeBlock == CopyMerge1);
  assert(Cfg.dephicationIncomings().front().EdgeBlock == CopyEdge1);
  assert(Cfg.dephicationIncomings().front().Target == CopyVVar1);

  std::optional<DuplicatedRegion> SecondCopy =
      Cfg.duplicateRegion({CopyIncoming1, CopyEdge1, CopyMerge1});
  assert(SecondCopy.has_value());
  BlockId CopyIncoming2 = SecondCopy->copyOf(CopyIncoming1);
  BlockId CopyEdge2 = SecondCopy->copyOf(CopyEdge1);
  BlockId CopyMerge2 = SecondCopy->copyOf(CopyMerge1);
  assert(CopyIncoming2 != InvalidBlockId);
  assert(CopyEdge2 != InvalidBlockId);
  assert(CopyMerge2 != InvalidBlockId);
  assert(Cfg.dephicationVVars().size() == 3);
  VVarId CopyVVar2 = Cfg.dephicationVVars()[2].Id;
  assert(Cfg.dephicationVVars()[2].SourceId == VVar);
  assert(Cfg.dephicationVVars()[2].MergeBlock == CopyMerge2);
  assert(!Cfg.dephicationVVars()[2].Retired);

  const std::vector<DephicationIncoming> &Incomings =
      Cfg.dephicationIncomings();
  assert(Incomings.size() == 2);
  assert(Incomings[1].IncomingBlock == CopyIncoming2);
  assert(Incomings[1].MergeBlock == CopyMerge2);
  assert(Incomings[1].EdgeBlock == CopyEdge2);
  assert(Incomings[1].SourceIncomingBlock == CopyIncoming1);
  assert(Incomings[1].SourceMergeBlock == CopyMerge1);
  assert(Incomings[1].SourceEdgeBlock == CopyEdge1);
  assert(Incomings[1].SourceTarget == CopyVVar1);
  assert(Incomings[1].Target == CopyVVar2);

  DephicationEdgeContext CopyEdgeContext = Cfg.dephicationEdgeContext(CopyEdge2);
  assert(CopyEdgeContext.Incomings.size() == 1);
  assert(CopyEdgeContext.VVarCopies.size() == 1);
  assert(CopyEdgeContext.VVarCopies.begin()->first == CopyVVar1);
  assert(CopyEdgeContext.VVarCopies.begin()->second == CopyVVar2);

  DephicationEdgeContext CopyMergeContext =
      Cfg.dephicationBlockContext(CopyMerge2);
  assert(CopyMergeContext.VVars.size() == 1);
  assert(CopyMergeContext.VVars.front().Id == CopyVVar2);
  assert(CopyMergeContext.VVarCopies.size() == 1);
  assert(CopyMergeContext.VVarCopies.begin()->first == VVar);
  assert(CopyMergeContext.VVarCopies.begin()->second == CopyVVar2);

  bool SawCopiedIncoming = false;
  bool SawCopiedMerge = false;
  Cfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeKind Kind, PayloadRef Payload,
          std::size_t) -> std::optional<PayloadRef> {
        if (Context.CopyBlock == CopyEdge2 &&
            Kind == PayloadMaterializeKind::DephicationAssignment) {
          assert(Context.CurrentDephicationIncoming.has_value());
          assert(Context.CurrentDephicationIncoming->SourceTarget == CopyVVar1);
          assert(Context.CurrentDephicationIncoming->Target == CopyVVar2);
          assert(Context.DephicationVVarCopies.size() == 1);
          assert(Context.DephicationVVarCopies.begin()->first == CopyVVar1);
          assert(Context.DephicationVVarCopies.begin()->second == CopyVVar2);
          SawCopiedIncoming = true;
          return PayloadRef{Payload.Id + 1000};
        }

        if (Context.CopyBlock == CopyMerge2 &&
            Kind == PayloadMaterializeKind::Statement) {
          assert(Context.DephicationVVars.size() == 1);
          assert(Context.DephicationVVars.front().Id == CopyVVar2);
          assert(Context.DephicationVVarCopies.size() == 1);
          assert(Context.DephicationVVarCopies.begin()->first == VVar);
          assert(Context.DephicationVVarCopies.begin()->second == CopyVVar2);
          SawCopiedMerge = true;
          return PayloadRef{Payload.Id + 2000};
        }

        return Payload;
      });

  assert(Cfg.materializeBlockBody(CopyEdge2));
  assert(Cfg.materializeBlockBody(CopyMerge2));
  assert(SawCopiedIncoming);
  assert(SawCopiedMerge);
  assert(Cfg.dephicationIncomings()[1].Assignment.Id == 1040);
  assert(hasSinglePayload(Cfg.getBlock(CopyMerge2)->Statements, 2041));
}
void testStructuredCFGRedirectDephicationEdgeRematerializesAssignment() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(1, {4}));

  CFGBlock Edge = block(4, {3});
  Edge.Origin = CFGBlockOrigin::Synthetic;
  Edge.CopyKind = CFGBlockCopyKind::SyntheticForwarder;
  Edge.CreatedBy = CFGBlockCreator::SAILRDephication;
  Edge.SyntheticSource = 1;
  Edge.SyntheticTarget = 3;
  Edge.Statements.push_back({40});
  Cfg.addBlock(std::move(Edge));

  CFGBlock Merge = block(3, {});
  Merge.Statements.push_back({41});
  Cfg.addBlock(std::move(Merge));

  VVarId VVar = Cfg.addDephicationVVar("x", 3);
  Cfg.addDephicationIncoming(VVar, 1, 3, 4, {40}, "a");

  std::optional<DuplicatedRegion> CopyRegion = Cfg.duplicateRegion({3});
  assert(CopyRegion.has_value());
  BlockId CopyMerge = CopyRegion->copyOf(3);
  assert(CopyMerge != InvalidBlockId);

  const std::vector<DephicationVVar> &VVars = Cfg.dephicationVVars();
  assert(VVars.size() == 2);
  VVarId CopyVVar = VVars[1].Id;
  assert(CopyVVar != VVar);

  bool SawRedirectedAssignment = false;
  Cfg.setPayloadMaterializeHook(
      [CopyVVar, VVar, &SawRedirectedAssignment](
          const PayloadMaterializeContext &Context,
          PayloadMaterializeKind Kind, PayloadRef Payload,
          std::size_t) -> std::optional<PayloadRef> {
        if (Kind != PayloadMaterializeKind::DephicationAssignment) {
          return Payload;
        }
        assert(Context.CurrentDephicationIncoming.has_value());
        assert(Context.CurrentDephicationIncoming->SourceTarget == VVar);
        assert(Context.CurrentDephicationIncoming->Target == CopyVVar);
        assert(Context.DephicationVVarCopies.size() == 1);
        assert(Context.DephicationVVarCopies.begin()->first == VVar);
        assert(Context.DephicationVVarCopies.begin()->second == CopyVVar);
        SawRedirectedAssignment = true;
        return PayloadRef{Payload.Id + 1000};
      });

  assert(Cfg.redirectDephicationIncomingTarget(4, 3, CopyMerge));
  assert(SawRedirectedAssignment);

  const CFGBlock *EdgeBlock = Cfg.getBlock(4);
  assert(EdgeBlock != nullptr);
  assert(EdgeBlock->BodyMaterialized);
  assert(EdgeBlock->BodyBlock == 4);
  assert(EdgeBlock->Statements.size() == 1);
  assert(EdgeBlock->Statements.front().Id == 1040);

  const DephicationIncoming &Incoming = Cfg.dephicationIncomings().front();
  assert(Incoming.MergeBlock == CopyMerge);
  assert(Incoming.Target == CopyVVar);
  assert(Incoming.Assignment.Id == 1040);
}
void testStructuredCFGRedirectDephicationEdgeFailureRollsBack() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(1, {4}));

  CFGBlock Edge = block(4, {3});
  Edge.Origin = CFGBlockOrigin::Synthetic;
  Edge.CopyKind = CFGBlockCopyKind::SyntheticForwarder;
  Edge.CreatedBy = CFGBlockCreator::SAILRDephication;
  Edge.SyntheticSource = 1;
  Edge.SyntheticTarget = 3;
  Edge.Statements.push_back({40});
  Cfg.addBlock(std::move(Edge));

  CFGBlock Merge = block(3, {});
  Merge.Statements.push_back({41});
  Cfg.addBlock(std::move(Merge));

  VVarId VVar = Cfg.addDephicationVVar("x", 3);
  Cfg.addDephicationIncoming(VVar, 1, 3, 4, {40}, "a");

  std::optional<DuplicatedRegion> CopyRegion = Cfg.duplicateRegion({3});
  assert(CopyRegion.has_value());
  BlockId CopyMerge = CopyRegion->copyOf(3);
  assert(CopyMerge != InvalidBlockId);

  bool SawRedirectedAssignment = false;
  Cfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeKind Kind, PayloadRef Payload,
          std::size_t) -> std::optional<PayloadRef> {
        (void)Payload;
        if (Kind != PayloadMaterializeKind::DephicationAssignment) {
          return Payload;
        }
        assert(Context.CurrentDephicationIncoming.has_value());
        assert(Context.CurrentDephicationIncoming->SourceTarget == VVar);
        SawRedirectedAssignment = true;
        return std::nullopt;
      });

  assert(!Cfg.redirectDephicationIncomingTarget(4, 3, CopyMerge));
  assert(SawRedirectedAssignment);

  const CFGBlock *EdgeBlock = Cfg.getBlock(4);
  assert(EdgeBlock != nullptr);
  assert(EdgeBlock->BodyMaterialized);
  assert(EdgeBlock->BodyBlock == 4);
  assert(EdgeBlock->Statements.size() == 1);
  assert(EdgeBlock->Statements.front().Id == 40);
  assert(EdgeBlock->SyntheticTarget == 3);

  const DephicationIncoming &Incoming = Cfg.dephicationIncomings().front();
  assert(Incoming.MergeBlock == 3);
  assert(Incoming.Target == VVar);
  assert(Incoming.Assignment.Id == 40);
}
void testStructuredCFGRemoveCopiedDephicationMergeRetiresVVar() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(1, {4}));

  CFGBlock Edge = block(4, {3});
  Edge.Origin = CFGBlockOrigin::Synthetic;
  Edge.CopyKind = CFGBlockCopyKind::SyntheticForwarder;
  Edge.CreatedBy = CFGBlockCreator::SAILRDephication;
  Edge.SyntheticSource = 1;
  Edge.SyntheticTarget = 3;
  Edge.Statements.push_back({40});
  Cfg.addBlock(std::move(Edge));
  Cfg.addBlock(block(3, {}));

  VVarId VVar = Cfg.addDephicationVVar("x", 3);
  Cfg.addDephicationIncoming(VVar, 1, 3, 4, {40}, "a");

  std::optional<DuplicatedRegion> CopyRegion = Cfg.duplicateRegion({1, 4, 3});
  assert(CopyRegion.has_value());
  BlockId CopyMerge = CopyRegion->copyOf(3);
  assert(CopyMerge != InvalidBlockId);
  assert(Cfg.dephicationVVars().size() == 2);

  assert(Cfg.removeBlock(CopyMerge));
  assert(Cfg.dephicationIncomings().size() == 1);
  assert(Cfg.dephicationVVars().size() == 2);
  assert(Cfg.dephicationVVars()[0].Id == VVar);
  assert(Cfg.dephicationVVars()[0].Retired == false);
  assert(Cfg.dephicationVVars()[1].Retired == true);

  const std::vector<DephicationVVar> &AllVVars = Cfg.dephicationVVars();
  assert(AllVVars.size() == 2);
  assert(AllVVars[0].Id == VVar);
  assert(AllVVars[0].Retired == false);
  assert(AllVVars[1].Retired == true);
}
void testStructuredCFGRemoveBlockMaintainsDephicationMetadata() {
  StructuredCFG Cfg;
  CFGBlock Body = block(4, {3});
  Body.Statements.push_back({40});
  Cfg.addBlock(std::move(Body));

  CFGBlock Copy = block(5, {3});
  Copy.Origin = CFGBlockOrigin::Copied;
  Copy.CopiedFromBlock = 4;
  Copy.BodyBlock = 4;
  Copy.BodyMaterialized = false;
  Cfg.addBlock(std::move(Copy));
  Cfg.addBlock(block(3, {}));

  VVarId VVar = Cfg.addDephicationVVar("x", 3);
  Cfg.addDephicationIncoming(VVar, 1, 3, 4, {40}, "a");

  CFGBlock *CopyBlock = Cfg.getBlock(5);
  assert(CopyBlock != nullptr);
  CopyBlock->Cases.push_back({{}, 3});
  assert(!Cfg.removeBlock(4));
  assert(Cfg.getBlock(4) != nullptr);
  assert(Cfg.dephicationIncomings().size() == 1);
  assert(Cfg.dephicationIncomings().front().EdgeBlock == 4);
  assert(Cfg.dephicationIncomings().front().SourceEdgeBlock == 4);

  CopyBlock->Cases.clear();
  assert(Cfg.removeBlock(4));
  assert(Cfg.getBlock(4) == nullptr);
  assert(Cfg.dephicationIncomings().empty());
}
void testStructuredCFGDuplicateSyntheticForwarderReportsTargets() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  BlockId Forwarder = Cfg.createSyntheticForwarder(
      10, 2, CFGBlockCreator::SAILRDeoptimization);
  assert(Forwarder != InvalidBlockId);
  Cfg.addBlock(block(2, {}));

  bool SawForwarder = false;
  Cfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeKind Kind, PayloadRef Payload,
          std::size_t) -> std::optional<PayloadRef> {
        assert(Kind == PayloadMaterializeKind::Statement ||
               Kind == PayloadMaterializeKind::Condition ||
               Kind == PayloadMaterializeKind::SwitchCaseValue);
        assert(Context.SourceBlock == Forwarder);
        assert(Context.BodyBlock == Forwarder);
        assert(Context.SyntheticSource == 10);
        assert(Context.SyntheticTarget == 2);
        assert(Context.CopyBlock != InvalidBlockId);
        SawForwarder = true;
        return Payload;
      });

  std::optional<DuplicatedRegion> CopyRegion =
      Cfg.duplicateRegion({Forwarder});
  assert(CopyRegion.has_value());

  BlockId CopyId = CopyRegion->copyOf(Forwarder);
  assert(Cfg.materializeBlockBody(CopyId));
  const CFGBlock *Copy = Cfg.getBlock(CopyId);
  assert(Copy != nullptr);
  assert(Copy->Origin == CFGBlockOrigin::Copied);
  assert(Copy->SourceBlock == Forwarder);
  assert(Copy->CopyKind == CFGBlockCopyKind::RegionCopy);
  assert(Copy->CreatedBy == CFGBlockCreator::SAILRDeoptimization);
  assert(Copy->BodyMaterialized);
  assert(Copy->BodyBlock == CopyId);
  assert(Copy->Successors == std::vector<BlockId>{2});
  assert(Copy->SyntheticSource == 10);
  assert(Copy->SyntheticTarget == 2);
  assert(SawForwarder);
}
void testStructuredCFGDuplicateSyntheticGotoReportsTargets() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  BlockId Goto = Cfg.createSyntheticGoto(10, 2, CFGBlockCreator::SAILRDeoptimization);
  assert(Goto != InvalidBlockId);
  Cfg.addBlock(block(2, {}));

  bool SawGoto = false;
  Cfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeKind Kind, PayloadRef Payload,
          std::size_t) -> std::optional<PayloadRef> {
        assert(Kind == PayloadMaterializeKind::Statement ||
               Kind == PayloadMaterializeKind::Condition ||
               Kind == PayloadMaterializeKind::SwitchCaseValue);
        assert(Context.SourceBlock == Goto);
        assert(Context.BodyBlock == Goto);
        assert(Context.SyntheticSource == 10);
        assert(Context.SyntheticTarget == 2);
        assert(Context.CopyBlock != InvalidBlockId);
        SawGoto = true;
        return Payload;
      });

  std::optional<DuplicatedRegion> CopyRegion =
      Cfg.duplicateRegion({Goto});
  assert(CopyRegion.has_value());

  BlockId CopyId = CopyRegion->copyOf(Goto);
  const CFGBlock *Copy = Cfg.getBlock(CopyId);
  assert(Copy != nullptr);
  assert(Copy->Origin == CFGBlockOrigin::Copied);
  assert(Copy->SourceBlock == Goto);
  assert(Copy->CopyKind == CFGBlockCopyKind::RegionCopy);
  assert(Copy->CreatedBy == CFGBlockCreator::SAILRDeoptimization);
  assert(Copy->BodyBlock == Goto);
  assert(Copy->Successors.empty());
  assert(Copy->SyntheticSource == 10);
  assert(Copy->SyntheticTarget == 2);
  assert(Cfg.materializeBlockBody(CopyId));
  Copy = Cfg.getBlock(CopyId);
  assert(Copy != nullptr);
  assert(Copy->BodyMaterialized);
  assert(Copy->BodyBlock == CopyId);
  assert(Copy->Successors.empty());
  assert(Copy->SyntheticSource == 10);
  assert(Copy->SyntheticTarget == 2);
  assert(SawGoto);
}
void testStructuredCFGDuplicateSyntheticGotoKeepsCopyIdentityChain() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  BlockId Goto = Cfg.createSyntheticGoto(30, 2, CFGBlockCreator::SAILRDeoptimization);
  assert(Goto != InvalidBlockId);
  Cfg.addBlock(block(2, {}));

  std::optional<DuplicatedRegion> CopyRegion =
      Cfg.duplicateRegion({Goto});
  assert(CopyRegion.has_value());

  BlockId CopyId = CopyRegion->copyOf(Goto);
  const CFGBlock *Copy = Cfg.getBlock(CopyId);
  assert(Copy != nullptr);
  assert(Copy->Origin == CFGBlockOrigin::Copied);
  assert(Copy->SourceBlock == Goto);
  assert(Copy->CopiedFromBlock == Goto);
  assert(Copy->CopyKind == CFGBlockCopyKind::RegionCopy);
  assert(Copy->CreatedBy == CFGBlockCreator::SAILRDeoptimization);
  assert(Copy->BodyBlock == Goto);
  assert(Copy->SyntheticSource == 30);
  assert(Copy->SyntheticTarget == 2);

  assert(Cfg.materializeBlockBody(CopyId));
  Copy = Cfg.getBlock(CopyId);
  assert(Copy != nullptr);
  assert(Copy->Origin == CFGBlockOrigin::Copied);
  assert(Copy->SourceBlock == Goto);
  assert(Copy->CopiedFromBlock == Goto);
  assert(Copy->CopyKind == CFGBlockCopyKind::RegionCopy);
  assert(Copy->CreatedBy == CFGBlockCreator::SAILRDeoptimization);
  assert(Copy->BodyMaterialized);
  assert(Copy->BodyBlock == CopyId);
  assert(Copy->SyntheticSource == 30);
  assert(Copy->SyntheticTarget == 2);
}
void testStructuredCFGMaterializeCopiedSyntheticGotoKeepsIdentity() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  BlockId Goto = Cfg.createSyntheticGoto(30, 2, CFGBlockCreator::SAILRDeoptimization);
  assert(Goto != InvalidBlockId);
  Cfg.addBlock(block(2, {}));

  bool SawCommit = false;
  Cfg.setPayloadMaterializeResultHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeResult Result,
          const std::vector<PayloadRef> &Payloads) {
        assert(Context.SourceBlock == Goto);
        assert(Context.BodyBlock == Goto);
        assert(Context.CopyBlock != InvalidBlockId);
        assert(Context.CopiedFromBlock == Goto);
        assert(Context.SyntheticSource == 30);
        assert(Context.SyntheticTarget == 2);
        assert(Context.CopyKind == CFGBlockCopyKind::RegionCopy);
        assert(Context.CreatedBy == CFGBlockCreator::SAILRDeoptimization);
        assert(Result == PayloadMaterializeResult::Committed);
        assert(Payloads.empty());
        SawCommit = true;
      });

  std::optional<DuplicatedRegion> CopyRegion =
      Cfg.duplicateRegion({Goto});
  assert(CopyRegion.has_value());

  BlockId CopyId = CopyRegion->copyOf(Goto);
  const CFGBlock *Copy = Cfg.getBlock(CopyId);
  assert(Copy != nullptr);
  assert(Copy->Origin == CFGBlockOrigin::Copied);
  assert(Copy->SourceBlock == Goto);
  assert(Copy->CopiedFromBlock == Goto);
  assert(Copy->BodyBlock == Goto);
  assert(Copy->SyntheticSource == 30);
  assert(Copy->SyntheticTarget == 2);

  assert(Cfg.materializeBlockBody(CopyId));
  Copy = Cfg.getBlock(CopyId);
  assert(Copy != nullptr);
  assert(Copy->Origin == CFGBlockOrigin::Copied);
  assert(Copy->SourceBlock == Goto);
  assert(Copy->CopiedFromBlock == Goto);
  assert(Copy->BodyMaterialized);
  assert(Copy->BodyBlock == CopyId);
  assert(Copy->SyntheticSource == 30);
  assert(Copy->SyntheticTarget == 2);
  assert(SawCommit);
}
void testStructuredCFGDuplicateRegionRollsBackOnMissingBlock() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));

  assert(!Cfg.duplicateRegion({0, 99}).has_value());
  assert(Cfg.blocks().size() == 1);
  const CFGBlock *Original = Cfg.getBlock(0);
  assert(Original != nullptr);
  assert(Original->Origin == CFGBlockOrigin::Original);
  assert(Original->SourceBlock == 0);
  assert(Original->CopyKind == CFGBlockCopyKind::None);
  assert(Original->CreatedBy == CFGBlockCreator::Input);
  assert(Original->BodyBlock == 0);
  assert(Original->BodyMaterialized);
  assert(Original->Successors == std::vector<BlockId>{1});
}
void testStructuredCFGCreateSyntheticBlock() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(10, {}));

  BlockId Synthetic = Cfg.createSyntheticBlock({10});
  const CFGBlock *Block = Cfg.getBlock(Synthetic);
  assert(Block != nullptr);
  assert(Block->Id == Synthetic);
  assert(Block->Origin == CFGBlockOrigin::Synthetic);
  assert(Block->SourceBlock == Synthetic);
  assert(Block->CopyKind == CFGBlockCopyKind::SyntheticForwarder);
  assert(Block->CreatedBy == CFGBlockCreator::StructuredCFG);
  assert(Block->BodyMaterialized);
  assert(Block->BodyBlock == Synthetic);
  assert(Block->Statements.empty());
  assert(Block->Terminator == TerminatorKind::Fallthrough);
  assert(Block->Successors == std::vector<BlockId>{10});
  assert(Block->SyntheticSource == InvalidBlockId);
  assert(Block->SyntheticTarget == InvalidBlockId);

  BlockId Forwarder = Cfg.createSyntheticForwarder(20, 10);
  const CFGBlock *ForwarderBlock = Cfg.getBlock(Forwarder);
  assert(ForwarderBlock != nullptr);
  assert(ForwarderBlock->Origin == CFGBlockOrigin::Synthetic);
  assert(ForwarderBlock->CopyKind == CFGBlockCopyKind::SyntheticForwarder);
  assert(ForwarderBlock->Successors == std::vector<BlockId>{10});
  assert(ForwarderBlock->SyntheticSource == 20);
  assert(ForwarderBlock->SyntheticTarget == 10);

  BlockId Goto = Cfg.createSyntheticGoto(30, 10);
  const CFGBlock *GotoBlock = Cfg.getBlock(Goto);
  assert(GotoBlock != nullptr);
  assert(GotoBlock->Origin == CFGBlockOrigin::Synthetic);
  assert(GotoBlock->CopyKind == CFGBlockCopyKind::SyntheticGoto);
  assert(GotoBlock->Successors.empty());
  assert(GotoBlock->SyntheticSource == 30);
  assert(GotoBlock->SyntheticTarget == 10);

  BlockId GotoEdge = Cfg.createSyntheticGotoEdge(40, 10);
  const CFGBlock *GotoEdgeBlock = Cfg.getBlock(GotoEdge);
  assert(GotoEdgeBlock != nullptr);
  assert(GotoEdgeBlock->Origin == CFGBlockOrigin::Synthetic);
  assert(GotoEdgeBlock->CopyKind == CFGBlockCopyKind::SyntheticGoto);
  assert(GotoEdgeBlock->Successors == std::vector<BlockId>{10});
  assert(GotoEdgeBlock->SyntheticSource == 40);
  assert(GotoEdgeBlock->SyntheticTarget == 10);
}
void testStructuralPayloadEquivalence() {
  StructuredCFG Cfg;
  Cfg.setPayloadKey(7, 0x1111);
  Cfg.setPayloadKey(8, 0x1111);
  Cfg.setPayloadKey(9, 0x2222);
  assert(Cfg.samePayloadSemantics({7}, {7}) &&
         "a payload is equivalent to itself");
  assert(Cfg.samePayloadSemantics({7}, {8}) &&
         "equal structural keys must be equivalent");
  assert(!Cfg.samePayloadSemantics({7}, {9}) &&
         "different structural keys must not be equivalent");
  assert(!Cfg.samePayloadSemantics({7}, {10}) &&
         "without a key the comparison falls back to origin identity");
}
void testStructuralKeyIgnoresNamesAndCanonicalizes() {
  llvm::LLVMContext Context;
  std::unique_ptr<llvm::Module> Module =
      std::make_unique<llvm::Module>("m", Context);
  llvm::Type *I256 = llvm::Type::getIntNTy(Context, 256);
  llvm::FunctionType *FnTy =
      llvm::FunctionType::get(I256, {I256, I256}, false);
  auto Build = [&](llvm::StringRef Name, llvm::StringRef Suffix, bool Swap,
                   uint64_t LhsConstant) {
    llvm::Function *F = llvm::Function::Create(
        FnTy, llvm::GlobalValue::ExternalLinkage, Name, Module.get());
    llvm::BasicBlock *BB = llvm::BasicBlock::Create(Context, "entry", F);
    llvm::IRBuilder<> Builder(BB);
    llvm::Value *A = F->getArg(0);
    llvm::Value *B = F->getArg(1);
    if (LhsConstant != 0) {
      // "1 + 2" and "3" are one computation once constants fold.
      A = llvm::ConstantInt::get(I256, 1);
      B = llvm::ConstantInt::get(I256, 2);
    }
    llvm::Value *Sum = Swap ? Builder.CreateAdd(B, A, "sum" + Suffix.str())
                            : Builder.CreateAdd(A, B, "sum" + Suffix.str());
    Builder.CreateRet(Sum);
    return Sum;
  };
  StructuralKeyCache Cache;
  llvm::Value *Base = Build("base", "1", false, 0);
  llvm::Value *Renamed = Build("renamed", "2", false, 0);
  assert(Cache.key(Base) == Cache.key(Renamed) &&
         "SSA names must not participate in the structural key");
  llvm::Value *Swapped = Build("swapped", "3", true, 0);
  assert(Cache.key(Base) == Cache.key(Swapped) &&
         "commutative operands must be canonicalized");
  llvm::Value *Folded = Build("folded", "4", false, 1);
  assert(Cache.key(Folded) == Cache.key(llvm::ConstantInt::get(I256, 3)) &&
         "constant operands must fold");
}
void testDuplicationReverterMergesCopiedPayloadByOrigin() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(2, {3}));
  Cfg.addBlock(block(4, {}));

  CFGBlock Source = block(1, {4});
  Source.Statements.push_back({72});
  Cfg.addBlock(std::move(Source));

  std::vector<BlockId> SeenOrigins;
  Cfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeKind Kind, PayloadRef Payload,
          std::size_t) -> std::optional<PayloadRef> {
        if (Kind != PayloadMaterializeKind::Statement) {
          return Payload;
        }
        assert(Context.OriginalPredecessor != InvalidBlockId);
        assert(Context.NewPredecessor != InvalidBlockId);
        SeenOrigins.push_back(Payload.Id);
        return PayloadRef{Payload.Id + Context.NewPredecessor * 1000};
      },
      /*SupportsPredecessorRewrite=*/true);

  BlockId Copy1 = Cfg.duplicateBlock(1, {4});
  BlockId Copy2 = Cfg.duplicateBlock(1, {4});
  assert(Copy1 != InvalidBlockId && Copy2 != InvalidBlockId);
  assert(Cfg.materializeBlockBody(Copy1, 10, 11));
  assert(Cfg.materializeBlockBody(Copy2, 20, 21));

  assert(Cfg.payloadOrigin(Cfg.getBlock(Copy1)->Statements.front().Id) == 72);
  assert(Cfg.payloadOrigin(Cfg.getBlock(Copy2)->Statements.front().Id) == 72);

  Cfg.getBlock(0)->Successors = {Copy1};
  Cfg.getBlock(2)->Successors = {Copy2};

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(Copy2) == nullptr);

  const CFGBlock *Merged = Cfg.getBlock(Copy1);
  assert(Merged != nullptr);
  assert(Merged->Origin == CFGBlockOrigin::Copied);
  assert(Merged->SourceBlock == 1);
  assert(Merged->Successors == std::vector<BlockId>{4});
  assert(hasSinglePayload(Merged->Statements, 11072));
}
void testDuplicationReverterKeepsPayloadDivergentDuplicateBranches() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1, 2}));

  CFGBlock ThenBlock = block(1, {3});
  ThenBlock.Statements.push_back({101});
  Cfg.addBlock(std::move(ThenBlock));

  CFGBlock ElseBlock = block(2, {3});
  ElseBlock.Statements.push_back({102});
  Cfg.addBlock(std::move(ElseBlock));

  Cfg.addBlock(block(3, {}));

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(Cfg.getBlock(1) != nullptr);
  assert(Cfg.getBlock(2) != nullptr);
  assert(hasSinglePayload(Cfg.getBlock(1)->Statements, 101));
  assert(hasSinglePayload(Cfg.getBlock(2)->Statements, 102));
}
void testDuplicationReverterKeepsDivergentBranchPayloadsWithGotoHint() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));

  CFGBlock ThenBlock = block(1, {3});
  ThenBlock.Statements.push_back({111});
  Cfg.addBlock(std::move(ThenBlock));

  CFGBlock ElseBlock = block(2, {3});
  ElseBlock.Statements.push_back({112});
  Cfg.addBlock(std::move(ElseBlock));

  Cfg.addBlock(block(3, {}));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 1}});

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(Cfg.getBlock(1) != nullptr);
  assert(Cfg.getBlock(2) != nullptr);
  assert(Cfg.getBlock(0)->Successors == std::vector<BlockId>({1, 2}));
  assert(hasSinglePayload(Cfg.getBlock(1)->Statements, 111));
  assert(hasSinglePayload(Cfg.getBlock(2)->Statements, 112));
}
void testDuplicationReverterExtractsCommonStatementTailByPayloadOrigin() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));

  CFGBlock Left = block(1, {5});
  Left.Statements.push_back({101});
  Left.Statements.push_back({201});
  Cfg.addBlock(std::move(Left));

  Cfg.addBlock(block(2, {3}));

  CFGBlock Right = block(3, {5});
  Right.Statements.push_back({102});
  Right.Statements.push_back({301});
  Cfg.addBlock(std::move(Right));

  Cfg.addBlock(block(5, {}));
  Cfg.setPayloadOrigin(301, 201);

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 1}});

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);

  const CFGBlock *LeftAfter = Cfg.getBlock(1);
  const CFGBlock *RightAfter = Cfg.getBlock(3);
  assert(LeftAfter != nullptr && RightAfter != nullptr);
  assert(hasSinglePayload(LeftAfter->Statements, 101));
  assert(hasSinglePayload(RightAfter->Statements, 102));
  assert(LeftAfter->Successors.size() == 1);
  assert(LeftAfter->Successors == RightAfter->Successors);

  const CFGBlock *Tail = Cfg.getBlock(LeftAfter->Successors.front());
  assert(Tail != nullptr);
  assert(Tail->Origin == CFGBlockOrigin::Synthetic);
  assert(hasSinglePayload(Tail->Statements, 201));
  assert(Tail->Successors == std::vector<BlockId>{5});
}
void testReturnDuplicatorLowCopiesGroupedReturnPredsWithPayloadRewrite() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  Cfg.addBlock(block(2, {1}));
  Cfg.addBlock(block(3, {1}));

  CFGBlock Ret = block(1, {});
  Ret.Terminator = TerminatorKind::Return;
  Ret.Statements.push_back({15});
  Cfg.addBlock(std::move(Ret));

  std::vector<std::vector<BlockId>> SeenOriginalGroups;
  std::vector<std::vector<BlockId>> SeenNewGroups;
  Cfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &Context,
          PayloadMaterializeKind Kind, PayloadRef Payload,
          std::size_t) -> std::optional<PayloadRef> {
        if (Kind == PayloadMaterializeKind::Statement) {
          assert(Context.OriginalPredecessors == Context.NewPredecessors);
          SeenOriginalGroups.push_back(Context.OriginalPredecessors);
          SeenNewGroups.push_back(Context.NewPredecessors);
          return PayloadRef{Payload.Id + 100};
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
  assert(SeenOriginalGroups.size() == 2);
  assert(SeenNewGroups.size() == 2);
  assert((SeenOriginalGroups[0] == std::vector<BlockId>({0, 2}) ||
          SeenOriginalGroups[1] == std::vector<BlockId>({0, 2})));
  assert((SeenOriginalGroups[0] == std::vector<BlockId>({3}) ||
          SeenOriginalGroups[1] == std::vector<BlockId>({3})));
  assert(SeenOriginalGroups == SeenNewGroups);
  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block2 = Cfg.getBlock(2);
  const CFGBlock *Block3 = Cfg.getBlock(3);
  assert(Block0 != nullptr && Block2 != nullptr && Block3 != nullptr);
  assert(Block0->Successors.size() == 2);
  assert(Block0->Successors.front() == 2 || Block0->Successors.back() == 2);
  assert(Block2->Successors.size() == 1);
  assert(Block3->Successors.size() == 1);
  BlockId Copy0Id = Block0->Successors.front() == 2 ? Block0->Successors.back()
                                                    : Block0->Successors.front();
  const CFGBlock *Copy0 = Cfg.getBlock(Copy0Id);
  const CFGBlock *Copy2 = Cfg.getBlock(Block2->Successors.front());
  const CFGBlock *Copy3 = Cfg.getBlock(Block3->Successors.front());
  assert(Copy0 != nullptr && Copy2 != nullptr && Copy3 != nullptr);
  assert(Copy0->Id == Copy2->Id);
  assert(Copy0->Id != Copy3->Id);
  assert(Copy0->BodyBlock == Copy0->Id);
  assert(Copy2->BodyBlock == Copy2->Id);
  assert(Copy3->BodyBlock == Copy3->Id);
  assert(hasSinglePayload(Copy0->Statements, 115));
  assert(hasSinglePayload(Copy2->Statements, 115));
  assert(hasSinglePayload(Copy3->Statements, 115));
}
void testReturnDuplicatorLowCopiesBranchReturnRegionWithPayloadRewrite() {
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
  for (BlockId Original : {2, 3, 4, 5, 6}) {
    assert(Result.Output.getBlock(Original) == nullptr);
  }

  const CFGBlock *Block0 = Result.Output.getBlock(0);
  const CFGBlock *Block1 = Result.Output.getBlock(1);
  assert(Block0 != nullptr && Block1 != nullptr);
  assert(Block0->Successors.size() == 1);
  assert(Block1->Successors.size() == 1);
  assert(Block0->Successors.front() != Block1->Successors.front());

  const CFGBlock *CopyBranch0 =
      Result.Output.getBlock(Block0->Successors.front());
  const CFGBlock *CopyBranch1 =
      Result.Output.getBlock(Block1->Successors.front());
  assert(CopyBranch0 != nullptr && CopyBranch1 != nullptr);
  assert(CopyBranch0->Terminator == TerminatorKind::Branch);
  assert(CopyBranch1->Terminator == TerminatorKind::Branch);
  assert(CopyBranch0->Successors.size() == 2);
  assert(CopyBranch1->Successors.size() == 2);
  assert(CopyBranch0->Condition.Id == 30 + Block0->Id * 1000);
  assert(CopyBranch1->Condition.Id == 30 + Block1->Id * 1000);

  const CFGBlock *CopyThenTail0 =
      Result.Output.getBlock(CopyBranch0->Successors[0]);
  const CFGBlock *CopyElseTail0 =
      Result.Output.getBlock(CopyBranch0->Successors[1]);
  const CFGBlock *CopyThenTail1 =
      Result.Output.getBlock(CopyBranch1->Successors[0]);
  const CFGBlock *CopyElseTail1 =
      Result.Output.getBlock(CopyBranch1->Successors[1]);
  assert(CopyThenTail0 != nullptr && CopyElseTail0 != nullptr);
  assert(CopyThenTail1 != nullptr && CopyElseTail1 != nullptr);
  assert(hasSinglePayload(CopyThenTail0->Statements,
                          31 + CopyBranch0->Id * 1000));
  assert(hasSinglePayload(CopyThenTail1->Statements,
                          31 + CopyBranch1->Id * 1000));
  assert(hasSinglePayload(CopyElseTail0->Statements,
                          41 + CopyBranch0->Id * 1000));
  assert(hasSinglePayload(CopyElseTail1->Statements,
                          41 + CopyBranch1->Id * 1000));

  const CFGBlock *CopyThenRet0 =
      Result.Output.getBlock(CopyThenTail0->Successors.front());
  const CFGBlock *CopyElseRet0 =
      Result.Output.getBlock(CopyElseTail0->Successors.front());
  const CFGBlock *CopyThenRet1 =
      Result.Output.getBlock(CopyThenTail1->Successors.front());
  const CFGBlock *CopyElseRet1 =
      Result.Output.getBlock(CopyElseTail1->Successors.front());
  assert(CopyThenRet0 != nullptr && CopyElseRet0 != nullptr);
  assert(CopyThenRet1 != nullptr && CopyElseRet1 != nullptr);
  assert(CopyThenRet0->Terminator == TerminatorKind::Return);
  assert(CopyThenRet1->Terminator == TerminatorKind::Return);
  assert(CopyElseRet0->Terminator == TerminatorKind::Return);
  assert(CopyElseRet1->Terminator == TerminatorKind::Return);
  assert(hasSinglePayload(CopyThenRet0->Statements,
                          32 + CopyThenTail0->Id * 1000));
  assert(hasSinglePayload(CopyThenRet1->Statements,
                          32 + CopyThenTail1->Id * 1000));
  assert(hasSinglePayload(CopyElseRet0->Statements,
                          42 + CopyElseTail0->Id * 1000));
  assert(hasSinglePayload(CopyElseRet1->Statements,
                          42 + CopyElseTail1->Id * 1000));
}
void testRefineCyclicRewritesStructuredSuccessorGoto() {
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
  StructuredNode SourceSequence;
  SourceSequence.Kind = StructuredNodeKind::Sequence;
  StructuredNode Body;
  Body.Kind = StructuredNodeKind::BasicBlock;
  Body.Block = 2;
  SourceSequence.Children.push_back(Tree.addNode(std::move(Body)));
  StructuredNode GotoFollow;
  GotoFollow.Kind = StructuredNodeKind::Goto;
  GotoFollow.Target = 4;
  SourceSequence.Children.push_back(Tree.addNode(std::move(GotoFollow)));
  NodeId OriginalRoot = Tree.addNode(std::move(SourceSequence));
  Graph.setStructuredRoot(BreakSourceId, OriginalRoot);

  TestPhoenixStructurer Structurer;
  assert(Structurer.refineCyclic(Cfg, Manager.regionTree(), *RootOverlay->region(),
                                 Graph, Tree, RootOverlay));

  const MutableRegionNode *BreakSource = Graph.getNode(BreakSourceId);
  assert(BreakSource != nullptr);
  assert(BreakSource->StructuredRoot != InvalidNodeId);
  assert(BreakSource->StructuredRoot != OriginalRoot);
  assert(treeContainsKind(Tree, BreakSource->StructuredRoot,
                          StructuredNodeKind::Break));
  assert(!treeContainsGotoTarget(Tree, BreakSource->StructuredRoot, 4));
}
