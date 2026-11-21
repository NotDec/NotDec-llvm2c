// 图简化 pass（duplication/cross-jump reverter 等）
//
// 用例来自原 structuring_analysis_test.cpp；夹具在
// structuring_analysis_test_helpers.h，调用顺序在 main 里保持原样。

#include "structuring_analysis_test_helpers.h"

void testCrossJumpReverterDuplicatesLinearGotoTarget() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));

  CFGBlock Target = block(1, {2});
  Target.Statements.push_back({7});
  Cfg.addBlock(std::move(Target));

  CFGBlock Tail = block(2, {4});
  Tail.Statements.push_back({8});
  Cfg.addBlock(std::move(Tail));

  Cfg.addBlock(block(3, {1}));
  Cfg.addBlock(block(4, {}));

  StructuringOptimizationOptions Options = CrossJumpReverter::defaultOptions();
  Options.MaxOptIters = 1;
  Options.PreventNewGotos = false;
  Options.StrictlyLessGotos = false;
  Options.MustImproveRelativeQuality = false;

  CFGEdgeGotoRegionStructurer Structurer;
  CrossJumpReverter Pass(Options);
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Structurer);

  assert(Result.Succeeded);
  assert(Result.Changed);
  assert(Result.Output.getBlock(1) == nullptr);
  assert(Result.Output.getBlock(2) == nullptr);
  assert(Result.Output.getBlock(4) == nullptr);

  const CFGBlock *Block0 = Result.Output.getBlock(0);
  const CFGBlock *Block3 = Result.Output.getBlock(3);
  assert(Block0 != nullptr && Block0->Successors.size() == 1);
  assert(Block3 != nullptr && Block3->Successors.size() == 1);
  assert(Block0->Successors.front() != 1);
  assert(Block3->Successors.front() != 1);
  assert(Block0->Successors.front() != Block3->Successors.front());

  const CFGBlock *Copy0 = Result.Output.getBlock(Block0->Successors.front());
  const CFGBlock *Copy3 = Result.Output.getBlock(Block3->Successors.front());
  assert(Copy0 != nullptr && Copy3 != nullptr);
  assert(Copy0->Successors.size() == 1);
  assert(Copy3->Successors.size() == 1);
  assert(Copy0->Successors.front() != 2);
  assert(Copy3->Successors.front() != 2);
  assert(Copy0->Successors.front() != Copy3->Successors.front());
  assert(Copy0->BodyBlock == Copy0->Id);
  assert(Copy3->BodyBlock == Copy3->Id);
  assert(hasSinglePayload(Copy0->Statements, 7));
  assert(hasSinglePayload(Copy3->Statements, 7));

  const CFGBlock *TailCopy0 = Result.Output.getBlock(Copy0->Successors.front());
  const CFGBlock *TailCopy3 = Result.Output.getBlock(Copy3->Successors.front());
  assert(TailCopy0 != nullptr && TailCopy3 != nullptr);
  assert(TailCopy0->Successors.size() == 1);
  assert(TailCopy3->Successors.size() == 1);
  assert(TailCopy0->Successors.front() != 4);
  assert(TailCopy3->Successors.front() != 4);
  assert(TailCopy0->Successors.front() != TailCopy3->Successors.front());
  assert(TailCopy0->BodyBlock == TailCopy0->Id);
  assert(TailCopy3->BodyBlock == TailCopy3->Id);
  assert(hasSinglePayload(TailCopy0->Statements, 8));
  assert(hasSinglePayload(TailCopy3->Statements, 8));

  const CFGBlock *ExitCopy0 =
      Result.Output.getBlock(TailCopy0->Successors.front());
  const CFGBlock *ExitCopy3 =
      Result.Output.getBlock(TailCopy3->Successors.front());
  assert(ExitCopy0 != nullptr && ExitCopy3 != nullptr);
  assert(ExitCopy0->Successors.empty());
  assert(ExitCopy3->Successors.empty());
}
void testCrossJumpReverterSkipsLargeLinearGotoTarget() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));

  CFGBlock Target = block(1, {2});
  Target.Statements.push_back({7});
  Target.Statements.push_back({8});
  Cfg.addBlock(std::move(Target));

  Cfg.addBlock(block(2, {}));

  StructuringEvaluation Current;
  Current.Gotos =
      GotoManager::fromGotos({StructuredGoto{0, 1, InvalidNodeId}});

  TestCrossJumpReverter Pass(CrossJumpReverter::defaultOptions(),
                             /*MaxDuplicatedStatements=*/1);
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  const CFGBlock *Source = Cfg.getBlock(0);
  const CFGBlock *OriginalTarget = Cfg.getBlock(1);
  const CFGBlock *Exit = Cfg.getBlock(2);
  assert(Source != nullptr && Source->Successors == std::vector<BlockId>{1});
  assert(OriginalTarget != nullptr);
  assert(OriginalTarget->Successors == std::vector<BlockId>{2});
  assert(OriginalTarget->Statements.size() == 2);
  assert(OriginalTarget->Statements[0].Id == 7);
  assert(OriginalTarget->Statements[1].Id == 8);
  assert(Exit != nullptr);
}
void testCrossJumpReverterSkipsCallHeavyLinearGotoTarget() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));

  CFGBlock Target = block(1, {2});
  Target.Statements.push_back({7});
  Target.CallCount = 2;
  Cfg.addBlock(std::move(Target));

  Cfg.addBlock(block(2, {}));

  StructuringEvaluation Current;
  Current.Gotos =
      GotoManager::fromGotos({StructuredGoto{0, 1, InvalidNodeId}});

  TestCrossJumpReverter Pass(CrossJumpReverter::defaultOptions(),
                             /*MaxDuplicatedStatements=*/16,
                             /*MaxDuplicatedCalls=*/1);
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  const CFGBlock *Source = Cfg.getBlock(0);
  const CFGBlock *OriginalTarget = Cfg.getBlock(1);
  const CFGBlock *Exit = Cfg.getBlock(2);
  assert(Source != nullptr && Source->Successors == std::vector<BlockId>{1});
  assert(OriginalTarget != nullptr);
  assert(OriginalTarget->Successors == std::vector<BlockId>{2});
  assert(OriginalTarget->CallCount == 2);
  assert(Exit != nullptr);
}
void testCrossJumpReverterCommitsCopyAtomically() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(3, {1}));

  CFGBlock Target = block(1, {2});
  Target.Statements.push_back({27});
  Cfg.addBlock(std::move(Target));

  CFGBlock Tail = block(2, {});
  Tail.Statements.push_back({28});
  Cfg.addBlock(std::move(Tail));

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

  StructuredNode Source3;
  Source3.Kind = StructuredNodeKind::BasicBlock;
  Source3.Block = 3;
  Root.Children.push_back(Tree.addNode(std::move(Source3)));

  StructuredNode Goto3;
  Goto3.Kind = StructuredNodeKind::Goto;
  Goto3.Target = 1;
  Root.Children.push_back(Tree.addNode(std::move(Goto3)));

  Tree.setRoot(Tree.addNode(std::move(Root)));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::collect(Tree);

  TestCrossJumpReverter Pass(CrossJumpReverter::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(1) == nullptr);
  assert(Cfg.getBlock(2) == nullptr);
  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block3 = Cfg.getBlock(3);
  assert(Block0 != nullptr && Block3 != nullptr);
  assert(Block0->Successors.size() == 1);
  assert(Block3->Successors.size() == 1);
  assert(Block0->Successors.front() != 1);
  assert(Block3->Successors.front() != 1);
  assert(hasSinglePayload(Cfg.getBlock(Block0->Successors.front())->Statements,
                          27));
}
void testCrossJumpReverterCopiesConnectedPredsOnce() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {3, 1}));
  Cfg.addBlock(block(3, {1}));

  CFGBlock Target = block(1, {2});
  Target.Statements.push_back({17});
  Cfg.addBlock(std::move(Target));

  CFGBlock Tail = block(2, {});
  Tail.Statements.push_back({18});
  Cfg.addBlock(std::move(Tail));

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

  StructuredNode Source3;
  Source3.Kind = StructuredNodeKind::BasicBlock;
  Source3.Block = 3;
  Root.Children.push_back(Tree.addNode(std::move(Source3)));

  StructuredNode Goto3;
  Goto3.Kind = StructuredNodeKind::Goto;
  Goto3.Target = 1;
  Root.Children.push_back(Tree.addNode(std::move(Goto3)));

  Tree.setRoot(Tree.addNode(std::move(Root)));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::collect(Tree);

  TestCrossJumpReverter Pass(CrossJumpReverter::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(1) == nullptr);
  assert(Cfg.getBlock(2) == nullptr);

  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block3 = Cfg.getBlock(3);
  assert(Block0 != nullptr && Block3 != nullptr);
  assert(Block0->Successors.size() == 2);
  assert(Block3->Successors.size() == 1);
  assert(Block0->Successors[0] == 3);
  assert(Block0->Successors[1] == Block3->Successors.front());

  const CFGBlock *CopyHead = Cfg.getBlock(Block3->Successors.front());
  assert(CopyHead != nullptr);
  assert(CopyHead->Successors.size() == 1);
  assert(CopyHead->BodyBlock == CopyHead->Id);
  assert(hasSinglePayload(CopyHead->Statements, 17));

  const CFGBlock *CopyTail = Cfg.getBlock(CopyHead->Successors.front());
  assert(CopyTail != nullptr);
  assert(CopyTail->Successors.empty());
  assert(CopyTail->BodyBlock == CopyTail->Id);
  assert(hasSinglePayload(CopyTail->Statements, 18));
}
void testCrossJumpReverterKeepsPredSensitiveCopiesSeparate() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {3, 1}));
  Cfg.addBlock(block(3, {1}));

  CFGBlock Target = block(1, {2});
  Target.Statements.push_back({17});
  Cfg.addBlock(std::move(Target));

  CFGBlock Tail = block(2, {});
  Tail.Statements.push_back({18});
  Cfg.addBlock(std::move(Tail));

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

  StructuredNode Source3;
  Source3.Kind = StructuredNodeKind::BasicBlock;
  Source3.Block = 3;
  Root.Children.push_back(Tree.addNode(std::move(Source3)));

  StructuredNode Goto3;
  Goto3.Kind = StructuredNodeKind::Goto;
  Goto3.Target = 1;
  Root.Children.push_back(Tree.addNode(std::move(Goto3)));

  Tree.setRoot(Tree.addNode(std::move(Root)));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::collect(Tree);

  TestCrossJumpReverter Pass(CrossJumpReverter::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(1) == nullptr);
  assert(Cfg.getBlock(2) == nullptr);

  const CFGBlock *Block0 = Cfg.getBlock(0);
  const CFGBlock *Block3 = Cfg.getBlock(3);
  assert(Block0 != nullptr && Block3 != nullptr);
  assert(Block0->Successors.size() == 2);
  assert(Block3->Successors.size() == 1);
  assert(Block0->Successors.front() == 3);
  assert(Block0->Successors.back() != Block3->Successors.front());

  const CFGBlock *Copy0 = Cfg.getBlock(Block0->Successors.back());
  const CFGBlock *Copy3 = Cfg.getBlock(Block3->Successors.front());
  assert(Copy0 != nullptr && Copy3 != nullptr);
  assert(Copy0->SourceBlock == 1);
  assert(Copy3->SourceBlock == 1);
  assert(hasSinglePayload(Copy0->Statements, 17 + 0 * 1000));
  assert(hasSinglePayload(Copy3->Statements, 17 + 3 * 1000));

  const CFGBlock *Tail0 = Cfg.getBlock(Copy0->Successors.front());
  const CFGBlock *Tail3 = Cfg.getBlock(Copy3->Successors.front());
  assert(Tail0 != nullptr && Tail3 != nullptr);
  assert(Tail0->SourceBlock == 2);
  assert(Tail3->SourceBlock == 2);
  assert(hasSinglePayload(Tail0->Statements, 18 + Copy0->Id * 1000));
  assert(hasSinglePayload(Tail3->Statements, 18 + Copy3->Id * 1000));
}
void testDuplicationReverterMergesExactDuplicateBlocks() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {4}));
  Cfg.addBlock(block(2, {3}));
  Cfg.addBlock(block(3, {4}));
  Cfg.addBlock(block(4, {}));

  CFGBlock *Block1 = Cfg.getBlock(1);
  CFGBlock *Block3 = Cfg.getBlock(3);
  assert(Block1 != nullptr && Block3 != nullptr);
  Block1->Statements.push_back({7});
  Block3->Statements.push_back({7});

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(3) == nullptr);

  const CFGBlock *NewBlock0 = Cfg.getBlock(0);
  const CFGBlock *NewBlock2 = Cfg.getBlock(2);
  const CFGBlock *NewBlock1 = Cfg.getBlock(1);
  assert(NewBlock0 != nullptr && NewBlock2 != nullptr && NewBlock1 != nullptr);
  assert(NewBlock0->Successors == std::vector<BlockId>{1});
  assert(NewBlock2->Successors == std::vector<BlockId>{1});
  assert(NewBlock1->Successors == std::vector<BlockId>{4});
  assert(hasSinglePayload(NewBlock1->Statements, 7));
}
void testDuplicationReverterMatchesTrueAGraphDeduplication() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {4}));
  Cfg.addBlock(block(2, {3}));
  Cfg.addBlock(block(3, {4}));
  Cfg.addBlock(block(4, {}));

  CFGBlock *Block1 = Cfg.getBlock(1);
  CFGBlock *Block3 = Cfg.getBlock(3);
  assert(Block1 != nullptr && Block3 != nullptr);
  Block1->Statements.push_back({71});
  Block3->Statements.push_back({71});
  Block1->BodyMaterialized = true;
  Block3->BodyMaterialized = true;

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(3) == nullptr);

  const CFGBlock *Merged = Cfg.getBlock(1);
  assert(Merged != nullptr);
  assert(Merged->Successors == std::vector<BlockId>{4});
  assert(hasSinglePayload(Merged->Statements, 71));
}
void testDuplicationReverterMergesExactDuplicateBlocksWithCopiedSuccessorReference() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {4}));
  Cfg.addBlock(block(2, {3}));
  Cfg.addBlock(block(4, {}));

  BlockId CopiedTarget = Cfg.duplicateBlock(4, {});
  assert(CopiedTarget != InvalidBlockId);

  Cfg.addBlock(block(3, {CopiedTarget}));

  CFGBlock *Block1 = Cfg.getBlock(1);
  CFGBlock *Block3 = Cfg.getBlock(3);
  assert(Block1 != nullptr && Block3 != nullptr);
  Block1->Statements.push_back({72});
  Block3->Statements.push_back({72});

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(3) == nullptr);

  const CFGBlock *Merged = Cfg.getBlock(1);
  const CFGBlock *Copied = Cfg.getBlock(CopiedTarget);
  assert(Merged != nullptr && Copied != nullptr);
  assert(Merged->Successors == std::vector<BlockId>{4});
  assert(Copied->Origin == CFGBlockOrigin::Copied);
  assert(Copied->SourceBlock == 4);
  assert(hasSinglePayload(Merged->Statements, 72));
}
void testDuplicationReverterKeepsProgrammerWrittenDuplication() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1, 2}));
  Cfg.addBlock(block(1, {3}));
  Cfg.addBlock(block(2, {3}));
  Cfg.addBlock(block(3, {}));

  CFGBlock *Block1 = Cfg.getBlock(1);
  CFGBlock *Block2 = Cfg.getBlock(2);
  assert(Block1 != nullptr && Block2 != nullptr);
  Block1->Statements.push_back({81});
  Block2->Statements.push_back({81});

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(Cfg.getBlock(1) != nullptr);
  assert(Cfg.getBlock(2) != nullptr);
  std::vector<BlockId> ExpectedSuccs = {1, 2};
  assert(Cfg.getBlock(0)->Successors == ExpectedSuccs);
}
void testDuplicationReverterMergesDuplicatedTailProxyShape() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {4}));
  Cfg.addBlock(block(2, {3}));
  Cfg.addBlock(block(3, {4}));
  Cfg.addBlock(block(4, {}));

  CFGBlock *Block1 = Cfg.getBlock(1);
  CFGBlock *Block3 = Cfg.getBlock(3);
  assert(Block1 != nullptr && Block3 != nullptr);
  Block1->Statements.push_back({71});
  Block3->Statements.push_back({71});

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(3) == nullptr);
  const CFGBlock *Merged = Cfg.getBlock(1);
  assert(Merged != nullptr);
  assert(Merged->Successors == std::vector<BlockId>{4});
  assert(hasSinglePayload(Merged->Statements, 71));
}
void testDuplicationReverterCommitsMergeAtomically() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {4}));
  Cfg.addBlock(block(2, {3}));
  Cfg.addBlock(block(3, {4}));
  Cfg.addBlock(block(4, {}));

  CFGBlock *Block1 = Cfg.getBlock(1);
  CFGBlock *Block3 = Cfg.getBlock(3);
  assert(Block1 != nullptr && Block3 != nullptr);
  Block1->Statements.push_back({8});
  Block3->Statements.push_back({8});

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(3) == nullptr);
  assert(Cfg.getBlock(1) != nullptr);
  assert(Cfg.getBlock(0) != nullptr);
  assert(Cfg.getBlock(2) != nullptr);
  assert(Cfg.getBlock(0)->Successors == std::vector<BlockId>{1});
  assert(Cfg.getBlock(2)->Successors == std::vector<BlockId>{1});
  assert(hasSinglePayload(Cfg.getBlock(1)->Statements, 8));
}
void testDuplicationReverterSkipsWhenDropCannotBeRemoved() {
  StructuredCFG Cfg;

  Cfg.addBlock(block(0, {1}));
  CFGBlock Keep = block(1, {4});
  Keep.Statements.push_back({7});
  Cfg.addBlock(std::move(Keep));

  Cfg.addBlock(block(2, {3}));
  CFGBlock Drop = switchBlock(3, {4, 5});
  Drop.Statements.push_back({7});
  Drop.Cases.front().Value = {71};
  Cfg.addBlock(std::move(Drop));

  Cfg.addBlock(block(4, {}));
  Cfg.addBlock(block(5, {}));

  CFGBlock BadCopy = switchBlock(20, {4});
  BadCopy.Origin = CFGBlockOrigin::Copied;
  BadCopy.SourceBlock = 3;
  BadCopy.CopyKind = CFGBlockCopyKind::RegionCopy;
  BadCopy.CreatedBy = CFGBlockCreator::SAILRDeoptimization;
  BadCopy.BodyBlock = 3;
  BadCopy.BodyMaterialized = false;
  Cfg.addBlock(std::move(BadCopy));

  CFGBlock *KeepBlock = Cfg.getBlock(1);
  CFGBlock *DropBlock = Cfg.getBlock(3);
  assert(KeepBlock != nullptr && DropBlock != nullptr);
  KeepBlock->Terminator = DropBlock->Terminator;
  KeepBlock->Condition = DropBlock->Condition;
  KeepBlock->Successors = DropBlock->Successors;
  KeepBlock->Cases = DropBlock->Cases;

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(Cfg.getBlock(3) != nullptr);
  assert(Cfg.getBlock(2)->Successors == std::vector<BlockId>{3});
  const CFGBlock *BadCopyBlock = Cfg.getBlock(20);
  assert(BadCopyBlock != nullptr);
  assert(!BadCopyBlock->BodyMaterialized);
  assert(BadCopyBlock->BodyBlock == 3);
}
void testDuplicationReverterKeepsSyntheticIdentitySeparate() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {4}));
  Cfg.addBlock(block(2, {3}));
  BlockId Synthetic = Cfg.createSyntheticBlock({4});
  assert(Synthetic == 3);
  Cfg.addBlock(block(4, {}));

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  const CFGBlock *Original = Cfg.getBlock(1);
  const CFGBlock *Forwarder = Cfg.getBlock(Synthetic);
  assert(Original != nullptr && Forwarder != nullptr);
  assert(Original->Origin == CFGBlockOrigin::Original);
  assert(Forwarder->Origin == CFGBlockOrigin::Synthetic);
  assert(Original->Successors == std::vector<BlockId>{4});
  assert(Forwarder->Successors == std::vector<BlockId>{4});
}
void testDuplicationReverterKeepsCopiedSourcesSeparate() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));

  CFGBlock Source1 = block(1, {5});
  Source1.Statements.push_back({7});
  Cfg.addBlock(std::move(Source1));

  Cfg.addBlock(block(2, {3}));

  CFGBlock Source3 = block(3, {5});
  Source3.Statements.push_back({7});
  Cfg.addBlock(std::move(Source3));

  BlockId Copy1 = Cfg.duplicateBlock(1, {5});
  BlockId Copy3 = Cfg.duplicateBlock(3, {5});
  assert(Copy1 != InvalidBlockId && Copy3 != InvalidBlockId);
  assert(Cfg.materializeBlockBody(Copy1));
  assert(Cfg.materializeBlockBody(Copy3));

  CFGBlock *Pred0 = Cfg.getBlock(0);
  CFGBlock *Pred2 = Cfg.getBlock(2);
  assert(Pred0 != nullptr && Pred2 != nullptr);
  Pred0->Successors = {Copy1};
  Pred2->Successors = {Copy3};

  Cfg.addBlock(block(5, {}));

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  const CFGBlock *FirstCopy = Cfg.getBlock(Copy1);
  const CFGBlock *SecondCopy = Cfg.getBlock(Copy3);
  assert(FirstCopy != nullptr && SecondCopy != nullptr);
  assert(FirstCopy->Origin == CFGBlockOrigin::Copied);
  assert(SecondCopy->Origin == CFGBlockOrigin::Copied);
  assert(FirstCopy->SourceBlock == 1);
  assert(SecondCopy->SourceBlock == 3);
  assert(FirstCopy->Successors == std::vector<BlockId>{5});
  assert(SecondCopy->Successors == std::vector<BlockId>{5});
}
void testDuplicationReverterFiltersFutureIrreducibleGotos() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(block(2, {}));

  CFGBlock CycleA = block(3, {4});
  CycleA.Terminator = TerminatorKind::Fallthrough;
  Cfg.addBlock(std::move(CycleA));

  CFGBlock CycleB = block(4, {3});
  CycleB.Terminator = TerminatorKind::Fallthrough;
  Cfg.addBlock(std::move(CycleB));

  StructuringEvaluation Initial;
  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({
      {0, 1, 10},
      {0, 3, 11},
  });

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  GotoManager Filtered = Pass.getNewGotos(Cfg, Initial, Current);

  assert(Filtered.size() == 1);
  assert(Filtered.isGotoEdge(0, 1));
  assert(!Filtered.isGotoEdge(0, 3));
}
void testDuplicationReverterKeepsGotosWithinEndpointCutoff() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(block(2, {3}));
  Cfg.addBlock(block(3, {4}));
  Cfg.addBlock(block(4, {5}));
  Cfg.addBlock(block(5, {6}));
  Cfg.addBlock(block(6, {7}));
  Cfg.addBlock(block(7, {}));

  StructuringEvaluation Initial;
  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({
      {0, 1, 10},
      {0, 2, 11},
  });

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  GotoManager Filtered = Pass.getNewGotos(Cfg, Initial, Current);

  assert(Filtered.size() == 1);
  assert(!Filtered.isGotoEdge(0, 1));
  assert(Filtered.isGotoEdge(0, 2));
}
void testDuplicationReverterKeepsValidEndGotos() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {2}));
  Cfg.addBlock(block(2, {}));

  StructuringEvaluation Initial;
  Initial.Gotos = GotoManager::fromGotos({StructuredGoto{0, 1}, StructuredGoto{1, 2}});

  StructuringEvaluation Current = Initial;

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  GotoManager Filtered = Pass.getNewGotos(Cfg, Initial, Current);

  assert(Filtered.size() == 2);
  assert(Filtered.isGotoEdge(0, 1));
  assert(Filtered.isGotoEdge(1, 2));
}
void testDuplicationReverterNormalizesCopiedGotoTargets() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));

  CFGBlock Target = block(1, {});
  Target.Statements.push_back({7});
  Cfg.addBlock(std::move(Target));

  BlockId Copy = Cfg.duplicateBlock(1, {});
  assert(Copy != InvalidBlockId);

  StructuringEvaluation Initial;
  Initial.Gotos = GotoManager::fromGotos({StructuredGoto{0, 1}});

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, Copy}});

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  GotoManager Filtered = Pass.getNewGotos(Cfg, Initial, Current);

  assert(Filtered.size() == 1);
  assert(Filtered.isGotoEdge(0, 1));
  assert(!Filtered.isGotoEdge(0, Copy));
}
void testDuplicationReverterKeepsCopiedGotoTargetsWhenEdgeKindChanges() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));

  CFGBlock Target = block(1, {});
  Target.Statements.push_back({8});
  Cfg.addBlock(std::move(Target));

  BlockId Copy = Cfg.duplicateBlock(1, {});
  assert(Copy != InvalidBlockId);

  StructuringEvaluation Initial;
  Initial.Gotos = GotoManager::fromGotos({StructuredGoto{
      0, 1, InvalidNodeId, StructuredGotoEdgeKind::SwitchCase}});

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{
      0, Copy, InvalidNodeId, StructuredGotoEdgeKind::SwitchDefault}});

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  GotoManager Filtered = Pass.getNewGotos(Cfg, Initial, Current);

  assert(Filtered.size() == 1);
  assert(!Filtered.isGotoEdge(0, 1));
  assert(Filtered.isGotoEdge(0, Copy));
  std::vector<StructuredGoto> Gotos = Filtered.gotosInBlock(0);
  assert(Gotos.size() == 1);
  assert(Gotos.front().EdgeKind == StructuredGotoEdgeKind::SwitchDefault);
}
void testDuplicationReverterSeparatesWrittenAndMergeableDuplication() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1, 2}));

  CFGBlock Mergeable1 = block(1, {3});
  Mergeable1.Statements.push_back({91});
  Cfg.addBlock(std::move(Mergeable1));

  CFGBlock Mergeable2 = block(2, {3});
  Mergeable2.Statements.push_back({91});
  Cfg.addBlock(std::move(Mergeable2));

  Cfg.addBlock(block(3, {}));

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  StructuringEvaluation Current;
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(Cfg.getBlock(1) != nullptr);
  assert(Cfg.getBlock(2) != nullptr);
  std::vector<BlockId> ExpectedSuccs = {1, 2};
  assert(Cfg.getBlock(0)->Successors == ExpectedSuccs);
}
void testDuplicationReverterMergesGotoRelatedDuplicateBranchArms() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));

  CFGBlock ThenBlock = block(1, {3});
  ThenBlock.Statements.push_back({101});
  ThenBlock.Statements.push_back({201});
  Cfg.addBlock(std::move(ThenBlock));

  CFGBlock ElseBlock = block(2, {3});
  ElseBlock.Statements.push_back({301});
  ElseBlock.Statements.push_back({401});
  Cfg.addBlock(std::move(ElseBlock));
  Cfg.setPayloadOrigin(301, 101);
  Cfg.setPayloadOrigin(401, 201);

  Cfg.addBlock(block(3, {}));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 1}});

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(2) == nullptr);

  const CFGBlock *Branch = Cfg.getBlock(0);
  const CFGBlock *Merged = Cfg.getBlock(1);
  assert(Branch != nullptr && Merged != nullptr);
  assert(Branch->Terminator == TerminatorKind::Fallthrough);
  assert(Branch->Condition.Id == InvalidPayloadId);
  assert(Branch->Successors == std::vector<BlockId>{1});
  assert(Merged->Successors == std::vector<BlockId>{3});
  assert(Merged->Statements.size() == 2);
  assert(Merged->Statements[0].Id == 101);
  assert(Merged->Statements[1].Id == 201);
}
void testDuplicationReverterExtractsGotoRelatedCommonStatementTail() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));

  CFGBlock Left = block(1, {5});
  Left.Statements.push_back({101});
  Left.Statements.push_back({201});
  Cfg.addBlock(std::move(Left));

  Cfg.addBlock(block(2, {3}));

  CFGBlock Right = block(3, {5});
  Right.Statements.push_back({102});
  Right.Statements.push_back({201});
  Cfg.addBlock(std::move(Right));

  Cfg.addBlock(block(5, {}));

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
  assert(Tail->CreatedBy == CFGBlockCreator::SAILRDeoptimization);
  assert(hasSinglePayload(Tail->Statements, 201));
  assert(Tail->Successors == std::vector<BlockId>{5});
}
void testDuplicationReverterExtractsGotoBranchCommonStatementTail() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));

  CFGBlock ThenBlock = block(1, {5});
  ThenBlock.Statements.push_back({101});
  ThenBlock.Statements.push_back({201});
  Cfg.addBlock(std::move(ThenBlock));

  CFGBlock ElseBlock = block(2, {5});
  ElseBlock.Statements.push_back({102});
  ElseBlock.Statements.push_back({201});
  Cfg.addBlock(std::move(ElseBlock));

  Cfg.addBlock(block(5, {}));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{0, 1}});

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(0)->Successors == std::vector<BlockId>({1, 2}));

  const CFGBlock *ThenAfter = Cfg.getBlock(1);
  const CFGBlock *ElseAfter = Cfg.getBlock(2);
  assert(ThenAfter != nullptr && ElseAfter != nullptr);
  assert(hasSinglePayload(ThenAfter->Statements, 101));
  assert(hasSinglePayload(ElseAfter->Statements, 102));
  assert(ThenAfter->Successors.size() == 1);
  assert(ThenAfter->Successors == ElseAfter->Successors);

  const CFGBlock *Tail = Cfg.getBlock(ThenAfter->Successors.front());
  assert(Tail != nullptr);
  assert(Tail->Origin == CFGBlockOrigin::Synthetic);
  assert(Tail->CreatedBy == CFGBlockCreator::SAILRDeoptimization);
  assert(hasSinglePayload(Tail->Statements, 201));
  assert(Tail->Successors == std::vector<BlockId>{5});
}
void testDuplicationReverterExtractsBranchCommonTailFromArmGotoHint() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));

  CFGBlock ThenBlock = block(1, {5});
  ThenBlock.Statements.push_back({101});
  ThenBlock.Statements.push_back({201});
  Cfg.addBlock(std::move(ThenBlock));

  CFGBlock ElseBlock = block(2, {5});
  ElseBlock.Statements.push_back({102});
  ElseBlock.Statements.push_back({201});
  Cfg.addBlock(std::move(ElseBlock));

  Cfg.addBlock(block(5, {}));

  StructuringEvaluation Current;
  Current.Gotos = GotoManager::fromGotos({StructuredGoto{1, 5}});

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(Changed);
  assert(Cfg.getBlock(0)->Successors == std::vector<BlockId>({1, 2}));

  const CFGBlock *ThenAfter = Cfg.getBlock(1);
  const CFGBlock *ElseAfter = Cfg.getBlock(2);
  assert(ThenAfter != nullptr && ElseAfter != nullptr);
  assert(hasSinglePayload(ThenAfter->Statements, 101));
  assert(hasSinglePayload(ElseAfter->Statements, 102));
  assert(ThenAfter->Successors.size() == 1);
  assert(ThenAfter->Successors == ElseAfter->Successors);

  const CFGBlock *Tail = Cfg.getBlock(ThenAfter->Successors.front());
  assert(Tail != nullptr);
  assert(Tail->Origin == CFGBlockOrigin::Synthetic);
  assert(Tail->CreatedBy == CFGBlockCreator::SAILRDeoptimization);
  assert(hasSinglePayload(Tail->Statements, 201));
  assert(Tail->Successors == std::vector<BlockId>{5});
}
void testDuplicationReverterKeepsBranchCommonStatementTailWithoutGotoHint() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));

  CFGBlock ThenBlock = block(1, {5});
  ThenBlock.Statements.push_back({101});
  ThenBlock.Statements.push_back({201});
  Cfg.addBlock(std::move(ThenBlock));

  CFGBlock ElseBlock = block(2, {5});
  ElseBlock.Statements.push_back({102});
  ElseBlock.Statements.push_back({201});
  Cfg.addBlock(std::move(ElseBlock));

  Cfg.addBlock(block(5, {}));

  StructuringEvaluation Current;

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(Cfg.getBlock(0)->Successors == std::vector<BlockId>({1, 2}));
  assert(Cfg.getBlock(1)->Statements.size() == 2);
  assert(Cfg.getBlock(2)->Statements.size() == 2);
  assert(Cfg.getBlock(1)->Successors == std::vector<BlockId>{5});
  assert(Cfg.getBlock(2)->Successors == std::vector<BlockId>{5});
}
void testDuplicationReverterExtractsGotoRelatedCommonStatementTailWithCopiedSuccessorReference() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));

  CFGBlock Left = block(1, {5});
  Left.Statements.push_back({101});
  Left.Statements.push_back({201});
  Cfg.addBlock(std::move(Left));

  Cfg.addBlock(block(2, {3}));

  Cfg.addBlock(block(5, {}));
  BlockId TailCopy = Cfg.duplicateBlock(5, {});
  assert(TailCopy != InvalidBlockId);

  CFGBlock Right = block(3, {TailCopy});
  Right.Statements.push_back({102});
  Right.Statements.push_back({201});
  Cfg.addBlock(std::move(Right));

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
  assert(Tail->CreatedBy == CFGBlockCreator::SAILRDeoptimization);
  assert(hasSinglePayload(Tail->Statements, 201));
  assert(Tail->Successors == std::vector<BlockId>{5});
}
void testDuplicationReverterKeepsCommonStatementTailWithoutGotoHint() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));

  CFGBlock Left = block(1, {5});
  Left.Statements.push_back({101});
  Left.Statements.push_back({201});
  Cfg.addBlock(std::move(Left));

  Cfg.addBlock(block(2, {3}));

  CFGBlock Right = block(3, {5});
  Right.Statements.push_back({102});
  Right.Statements.push_back({201});
  Cfg.addBlock(std::move(Right));

  Cfg.addBlock(block(5, {}));

  StructuringEvaluation Current;

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(Cfg.getBlock(1)->Successors == std::vector<BlockId>{5});
  assert(Cfg.getBlock(3)->Successors == std::vector<BlockId>{5});
  assert(Cfg.getBlock(1)->Statements.size() == 2);
  assert(Cfg.getBlock(3)->Statements.size() == 2);
}
void testDuplicationReverterSkipsGotoRelatedLinearTailWithoutHint() {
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

  TestDuplicationReverter Pass(DuplicationReverter::defaultOptions());
  bool Changed = Pass.runOnGraph(Cfg, Current);

  assert(!Changed);
  assert(Cfg.getBlock(6) != nullptr);
  assert(Cfg.getBlock(4)->Successors == std::vector<BlockId>{5});
  assert(Cfg.getBlock(6)->Successors == std::vector<BlockId>{7});
}
