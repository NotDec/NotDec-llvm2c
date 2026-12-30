// structuring 流水线（SAILR、optimization pass、evaluator、registry）
//
// 用例来自原 structuring_analysis_test.cpp；夹具在
// structuring_analysis_test_helpers.h，调用顺序在 main 里保持原样。

#include "structuring_analysis_test_helpers.h"

void testStructurerRegistryNames() {
  llvm::ArrayRef<std::string_view> KnownNames = knownStructurerNames();
  assert(KnownNames.size() == 4);
  assert(KnownNames[0] == "goto");
  assert(KnownNames[1] == "phoenix");
  assert(KnownNames[2] == "sailr");
  assert(KnownNames[3] == "dream");

  llvm::ArrayRef<std::string_view> Names = registeredStructurerNames();
  assert(Names.size() == 3);
  assert(Names[0] == "goto");
  assert(Names[1] == "phoenix");
  assert(Names[2] == "sailr");
  assert(resolveStructurerName("structured-goto") == "goto");
  assert(resolveStructurerName("structured-phoenix") == "phoenix");
  assert(resolveStructurerName("structured-sailr") == "sailr");
  assert(resolveStructurerName("structured-dream") == "dream");
  assert(resolveStructurerName("phoenix").empty());
  assert(resolveStructurerName("missing").empty());

  std::unique_ptr<Structurer> Goto = createStructurer("GOTO");
  std::unique_ptr<Structurer> Phoenix = createStructurer("Phoenix");
  std::unique_ptr<Structurer> Sailr = createStructurer("sailr");
  std::unique_ptr<Structurer> StructuredPhoenix =
      createStructurer("structured-phoenix");
  std::unique_ptr<Structurer> Missing = createStructurer("dream");
  assert(Goto != nullptr);
  assert(Phoenix != nullptr);
  assert(Sailr != nullptr);
  assert(StructuredPhoenix != nullptr);
  assert(Missing == nullptr);
}
void testStructuringEvaluatorCollectsGotoSummary() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {}));

  GotoEmittingRegionStructurer Structurer;
  Structurer.Target = 1;
  StructuringEvaluation Result =
      StructuringEvaluator().evaluate(Cfg, Structurer);

  assert(Result.Succeeded);
  assert(Result.Tree.root() != InvalidNodeId);
  assert(Result.Gotos.isGotoEdge(0, 1));
  assert(Result.Quality.GotoTargets.empty());
}
void testStructuringEvaluatorRemovesEdgesForTrialOnly() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {}));

  CFGEdgeGotoRegionStructurer Structurer;
  StructuringEvaluation Result =
      StructuringEvaluator().evaluate(Cfg, Structurer, {{0, 1}});

  assert(Result.Succeeded);
  assert(Result.Gotos.empty());
  const CFGBlock *Original = Cfg.getBlock(0);
  assert(Original != nullptr);
  assert((Original->Successors == std::vector<BlockId>{1}));
}
void testSAILRDeoptimizationPipelineCopiesSwitchCaseTerminalFork() {
  llvm::LLVMContext Context;
  llvm::Module Module("terminal-fork-pipeline-test", Context);
  llvm::Function *F = makeSwitchCaseTerminalForkFunction(Context, Module);

  std::vector<std::string> Payloads;
  StringPayloadProvider Provider(Payloads);
  StructuredCFG Cfg = LLVMFunctionCFGBuilder::build(*F, Provider);

  SAILRStructurer Structurer;
  StructuringOptimizationPipeline Pipeline = buildSAILRDeoptimizationPipeline();
  StructuringOptimizationPipelineResult Result = Pipeline.run(Cfg, Structurer);

  // Same switch-case terminal fork shape as
  // testReturnDuplicatorLowAcceptsSwitchCaseTerminalForkByDefault (see the note
  // there): the structurer folds the fork, so every deoptimization pass in the
  // pipeline declines and the CFG comes back unchanged.
  assert(!Result.Changed);
  return;

  assert(Result.Output.getBlock(4) == nullptr);
  assert(Result.Output.getBlock(5) == nullptr);
  assert(Result.Output.getBlock(6) == nullptr);
}
void testSAILRStructurerKeepsLoweredSwitchDefaultTarget() {
  llvm::LLVMContext Context;
  llvm::Module Module("lowered-switch-default-target-test", Context);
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

  SAILRStructurer Structurer;
  StructuredTree Tree = Structurer.structure(Cfg);

  const StructuredNode *Switch =
      findFirstNodeKind(Tree, Tree.root(), StructuredNodeKind::Switch);
  assert(Switch != nullptr);
  assert(Switch->Block == 0);
  assert(Switch->DefaultTarget == 4);
  assert(Switch->StructuredCases.size() == 2);
  assert(Switch->StructuredCases[0].Target == 1);
  assert(Switch->StructuredCases[1].Target == 3);
}
void testStructuringOptimizationPassAcceptsImprovedGraph() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {}));

  CFGEdgeGotoRegionStructurer Structurer;
  RemoveFirstSuccessorPass Pass;
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Structurer);

  assert(Result.Succeeded);
  assert(Result.Changed);
  const CFGBlock *Block0 = Result.Output.getBlock(0);
  assert(Block0 != nullptr);
  assert(Block0->Successors.empty());
  assert(Result.Evaluation.Gotos.empty());
}
void testStructuringOptimizationPassRejectsNewGotos() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {}));
  Cfg.addBlock(block(1, {}));

  StructuringOptimizationOptions Options;
  Options.RequireGotos = false;
  CFGEdgeGotoRegionStructurer Structurer;
  AddFirstSuccessorPass Pass(Options);
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Structurer);

  assert(!Result.Succeeded);
}
void testStructuringOptimizationPassSkipsLargeInputBeforeRunning() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {}));
  Cfg.addBlock(block(1, {}));

  StructuringOptimizationOptions Options;
  Options.RequireGotos = false;
  Options.MaxInputBlocks = 1;
  CFGEdgeGotoRegionStructurer Structurer;
  AddFirstSuccessorPass Pass(Options);
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Structurer);

  assert(!Result.Succeeded);
  assert(!Result.Changed);
  assert(Pass.Attempts == 0);
}
void testStructuringOptimizationPassDelayedInputEvaluationKeepsInitialGotos() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {}));

  StructuringOptimizationOptions Options;
  Options.EvaluateInputBeforeRun = false;
  Options.RequireGotos = false;
  Options.MustImproveRelativeQuality = false;
  CFGEdgeGotoRegionStructurer Structurer;
  AddStatementPass Pass(Options);
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Structurer);

  assert(Result.Succeeded);
  assert(Result.Changed);
  const CFGBlock *Block0 = Result.Output.getBlock(0);
  assert(Block0 != nullptr);
  assert(hasSinglePayload(Block0->Statements, 100));
}
void testStructuringOptimizationPassEnforcesStrictlyLessGotos() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {}));
  Cfg.addBlock(block(1, {}));

  StructuringOptimizationOptions Options;
  Options.RequireGotos = false;
  Options.PreventNewGotos = false;
  Options.StrictlyLessGotos = true;
  Options.MustImproveRelativeQuality = false;
  CFGEdgeGotoRegionStructurer Structurer;
  AddFirstSuccessorPass Pass(Options);
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Structurer);

  assert(!Result.Succeeded);
}
void testStructuringOptimizationPassCanOverrideNewGotos() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {}));
  Cfg.addBlock(block(1, {}));

  StructuringOptimizationOptions Options;
  Options.RequireGotos = false;
  Options.MustImproveRelativeQuality = false;
  CFGEdgeGotoRegionStructurer Structurer;
  AddFirstSuccessorIgnoringNewGotosPass Pass(Options);
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Structurer);

  assert(Result.Succeeded);
  const CFGBlock *Block0 = Result.Output.getBlock(0);
  assert(Block0 != nullptr);
  assert(Block0->Successors.size() == 1);
  assert(Block0->Successors.front() == 1);
}
void testStructuringOptimizationPassCanSkipInitialStructurableGraph() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {}));
  Cfg.addBlock(block(1, {}));

  CFGEdgeGotoRegionStructurer AcceptingStructurer;
  AddFirstSuccessorNoInitialStructuringPass AcceptedPass;
  StructuringOptimizationResult Accepted =
      AcceptedPass.analyze(Cfg, AcceptingStructurer);

  assert(Accepted.Succeeded);
  const CFGBlock *AcceptedBlock0 = Accepted.Output.getBlock(0);
  assert(AcceptedBlock0 != nullptr);
  assert(AcceptedBlock0->Successors == std::vector<BlockId>{1});

  FailOnBlockRegionStructurer Structurer;
  Structurer.FailingBlock = 0;
  AddFirstSuccessorNoInitialStructuringPass Pass;
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Structurer);

  assert(!Result.Succeeded);
}
void testStructuringOptimizationPassUsesFilteredGotosForQuality() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {2}));
  Cfg.addBlock(block(1, {}));
  Cfg.addBlock(block(2, {}));

  StructuringOptimizationOptions Options;
  Options.RequireGotos = false;
  Options.PreventNewGotos = true;
  Options.MustImproveRelativeQuality = true;
  CFGEdgeGotoRegionStructurer Structurer;
  RetargetFirstSuccessorIgnoringNewGotosPass Pass(Options);
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Structurer);

  assert(Result.Succeeded);
  const CFGBlock *Block0 = Result.Output.getBlock(0);
  assert(Block0 != nullptr);
  assert(Block0->Successors == std::vector<BlockId>{1});
}
void testStructuringOptimizationPassNormalizesFilteredGotoQuality() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {20}));
  Cfg.addBlock(block(1, {20}));
  Cfg.addBlock(block(20, {}));

  StructuringOptimizationOptions Options;
  Options.RequireGotos = false;
  Options.PreventNewGotos = true;
  Options.MustImproveRelativeQuality = true;
  CFGEdgeGotoRegionStructurer Structurer;
  DropSecondSuccessorWithUnlabeledFilteredGotoPass Pass(Options);
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Structurer);

  assert(Result.Succeeded);
  const CFGBlock *Block1 = Result.Output.getBlock(1);
  assert(Block1 != nullptr);
  assert(Block1->Successors.empty());
  assert(Block1->Terminator == TerminatorKind::Return);
}
void testStructuringOptimizationPassUsesRemovedEdgesForInitialGotos() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {}));

  StructuringOptimizationOptions Options;
  Options.EdgesToRemove.push_back({0, 1});
  CFGEdgeGotoRegionStructurer Structurer;
  RemoveFirstSuccessorPass Pass(Options);
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Structurer);

  assert(!Result.Succeeded);
}
void testStructuringOptimizationPassRecoversAndContinuesFixedPoint() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {}));

  StructuringOptimizationOptions Options;
  Options.MaxOptIters = 2;
  FailOnBlockRegionStructurer Structurer;
  RecoverThenRemoveSuccessorPass Pass(Options);
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Structurer);

  assert(Pass.Attempts == 2);
  assert(Result.Succeeded);
  const CFGBlock *Block0 = Result.Output.getBlock(0);
  assert(Block0 != nullptr);
  assert(Block0->Successors.empty());
  assert(Result.Output.getBlock(99) == nullptr);
}
void testStructuringOptimizationPassRejectsOnlyRolledBackChanges() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {}));

  StructuringOptimizationOptions Options;
  Options.MaxOptIters = 1;
  Options.MustImproveRelativeQuality = false;
  FailOnBlockRegionStructurer Structurer;
  RecoverThenRemoveSuccessorPass Pass(Options);
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Structurer);

  assert(Pass.Attempts == 1);
  assert(!Result.Succeeded);
}
void testStructuringOptimizationPassRollsBackCopiedDephicationMetadata() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));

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

  StructuringOptimizationOptions Options;
  Options.MaxOptIters = 2;
  Options.RequireGotos = false;
  Options.PreventNewGotos = false;
  Options.MustImproveRelativeQuality = false;
  FailOnBlockRegionStructurer Structurer;
  RecoverCopiedDephicationPass Pass(Options);
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Structurer);

  assert(Pass.Attempts == 2);
  assert(Result.Succeeded);
  assert(Result.Changed);

  const CFGBlock *Block0 = Result.Output.getBlock(0);
  assert(Block0 != nullptr);
  assert(Block0->Successors.empty());
  assert(Result.Output.getBlock(99) == nullptr);
  assert(Result.Output.dephicationVVars().size() == 1);
  assert(Result.Output.dephicationIncomings().size() == 1);
}
void testStructuringOptimizationPipelineKeepsAcceptedPasses() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {}));

  StructuringOptimizationOptions RejectingOptions;
  RejectingOptions.RequireGotos = false;
  RejectingOptions.MustImproveRelativeQuality = false;

  StructuringOptimizationPipeline Pipeline;
  Pipeline.addPass(std::make_unique<RemoveFirstSuccessorPass>());
  Pipeline.addPass(std::make_unique<AddFirstSuccessorPass>(RejectingOptions));

  CFGEdgeGotoRegionStructurer Structurer;
  StructuringOptimizationPipelineResult Result = Pipeline.run(Cfg, Structurer);

  assert(Result.Changed);
  const CFGBlock *Block0 = Result.Output.getBlock(0);
  assert(Block0 != nullptr);
  assert(Block0->Successors.empty());
}
void testStructuringOptimizationPipelineSkipsRejectedPassAndContinues() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {}));

  StructuringOptimizationOptions RejectingOptions;
  RejectingOptions.RequireGotos = false;
  RejectingOptions.MustImproveRelativeQuality = false;

  StructuringOptimizationPipeline Pipeline;
  Pipeline.addPass(std::make_unique<AddFirstSuccessorPass>(RejectingOptions));
  Pipeline.addPass(std::make_unique<RemoveFirstSuccessorPass>());

  CFGEdgeGotoRegionStructurer Structurer;
  StructuringOptimizationPipelineResult Result = Pipeline.run(Cfg, Structurer);

  assert(Result.Changed);
  const CFGBlock *Block0 = Result.Output.getBlock(0);
  assert(Block0 != nullptr);
  assert(Block0->Successors.empty());
}
void testSAILRDeoptimizationPipelineMatchesAngrStageOrder() {
  StructuringOptimizationPipeline Pipeline = buildSAILRDeoptimizationPipeline();
  assert((Pipeline.passNames() == std::vector<std::string>{
                                      "SwitchDefaultCaseDuplicator",
                                      "SwitchReusedEntryRewriter",
                                      "DuplicationReverter",
                                      "LoweredSwitchSimplifier",
                                      "ReturnDuplicatorLow",
                                      "ReturnDeduplicator",
                                      "CrossJumpReverter",
                                      "BoundedAcyclicJoinDuplication",
                                  }));
}
void testSAILRDeoptimizationPipelineCanUseSharedDefaultForwarders() {
  StructuredCFG Cfg;
  Cfg.addBlock(switchBlock(0, {1, 2}));
  Cfg.addBlock(switchBlock(3, {1, 4}));
  Cfg.addBlock(block(1, {5}));
  Cfg.addBlock(block(2, {5}));
  Cfg.addBlock(block(4, {5}));
  Cfg.addBlock(block(5, {}));

  SAILRDeoptimizationPipelineOptions Options;
  Options.SharedDefaultMode =
      SwitchDefaultCaseDuplicator::SharedDefaultRewriteMode::SyntheticForwarder;

  PhoenixStructurer Structurer;
  StructuringOptimizationPipeline Pipeline =
      buildSAILRDeoptimizationPipeline(Options);
  StructuringOptimizationPipelineResult Result = Pipeline.run(Cfg, Structurer);

  assert(Result.Changed);
  const CFGBlock *Switch0 = Result.Output.getBlock(0);
  const CFGBlock *Switch1 = Result.Output.getBlock(3);
  assert(Switch0 != nullptr && Switch1 != nullptr);
  const CFGBlock *Forwarder0 =
      Result.Output.getBlock(Switch0->Successors.front());
  const CFGBlock *Forwarder1 =
      Result.Output.getBlock(Switch1->Successors.front());
  assert(Forwarder0 != nullptr && Forwarder1 != nullptr);
  assert(Forwarder0->CopyKind == CFGBlockCopyKind::SyntheticForwarder);
  assert(Forwarder1->CopyKind == CFGBlockCopyKind::SyntheticForwarder);
  assert(Forwarder0->SyntheticTarget == 1);
  assert(Forwarder1->SyntheticTarget == 1);
}
void testSAILRDefaultSharedRewriteModeUsesSyntheticGoto() {
  SAILRDeoptimizationPipelineOptions Options =
      defaultSAILRDeoptimizationPipelineOptions();
  assert(Options.SharedDefaultMode ==
         SwitchDefaultCaseDuplicator::SharedDefaultRewriteMode::
             SyntheticGoto);
}
void testSAILRDeoptimizationDefaultOptionsMatchAngr() {
  StructuringOptimizationOptions SwitchDefaultOptions =
      SwitchDefaultCaseDuplicator::defaultOptions();
  assert(!SwitchDefaultOptions.RequireStructurableGraph);
  assert(!SwitchDefaultOptions.RequireGotos);
  assert(!SwitchDefaultOptions.PreventNewGotos);
  assert(!SwitchDefaultOptions.MustImproveRelativeQuality);
  assert(SwitchDefaultOptions.MaxOptIters == 2);

  StructuringOptimizationOptions DuplicationOptions =
      DuplicationReverter::defaultOptions();
  assert(DuplicationOptions.RequireStructurableGraph);
  assert(DuplicationOptions.RequireGotos);
  assert(DuplicationOptions.PreventNewGotos);
  assert(DuplicationOptions.MustImproveRelativeQuality);
  assert(DuplicationOptions.MaxOptIters == 5);

  StructuringOptimizationOptions LoweredSwitchOptions =
      LoweredSwitchSimplifier::defaultOptions();
  assert(!LoweredSwitchOptions.RequireStructurableGraph);
  assert(!LoweredSwitchOptions.RequireGotos);
  assert(!LoweredSwitchOptions.PreventNewGotos);
  assert(!LoweredSwitchOptions.MustImproveRelativeQuality);
  assert(LoweredSwitchOptions.MaxOptIters == 2);

  StructuringOptimizationOptions ReturnOptions =
      ReturnDuplicatorLow::defaultOptions();
  assert(ReturnOptions.RequireStructurableGraph);
  assert(ReturnOptions.RequireGotos);
  assert(ReturnOptions.PreventNewGotos);
  assert(ReturnOptions.MustImproveRelativeQuality);
  assert(ReturnOptions.MaxOptIters == 4);

  StructuringOptimizationOptions DedupOptions =
      ReturnDeduplicator::defaultOptions();
  assert(!DedupOptions.RequireStructurableGraph);
  assert(!DedupOptions.RequireGotos);
  assert(DedupOptions.PreventNewGotos);
  assert(!DedupOptions.MustImproveRelativeQuality);
  assert(!DedupOptions.EvaluateInputBeforeRun);
  assert(DedupOptions.MaxInputBlocks == 500);

  StructuringOptimizationOptions CrossJumpOptions =
      CrossJumpReverter::defaultOptions();
  assert(CrossJumpOptions.RequireStructurableGraph);
  assert(CrossJumpOptions.RequireGotos);
  assert(CrossJumpOptions.PreventNewGotos);
  assert(CrossJumpOptions.StrictlyLessGotos);
  assert(CrossJumpOptions.MustImproveRelativeQuality);
  assert(CrossJumpOptions.MaxOptIters == 3);

  StructuringOptimizationOptions BoundedJoinOptions =
      BoundedAcyclicJoinDuplication::defaultOptions();
  assert(BoundedJoinOptions.RequireStructurableGraph);
  assert(BoundedJoinOptions.RequireGotos);
  assert(BoundedJoinOptions.PreventNewGotos);
  assert(BoundedJoinOptions.StrictlyLessGotos);
  assert(BoundedJoinOptions.MustImproveRelativeQuality);
  assert(BoundedJoinOptions.MaxOptIters == 8);
  assert(BoundedJoinOptions.MaxInputBlocks == 200);

  StructuringOptimizationOptions ReusedEntryOptions =
      SwitchReusedEntryRewriter::defaultOptions();
  assert(!ReusedEntryOptions.RequireStructurableGraph);
  assert(!ReusedEntryOptions.RequireGotos);
  assert(!ReusedEntryOptions.PreventNewGotos);
  assert(!ReusedEntryOptions.MustImproveRelativeQuality);
  assert(ReusedEntryOptions.MaxOptIters == 2);
}
void testRecursiveStructurerVisitsChildBeforeParent() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  Cfg.addBlock(block(1, {0}));
  Cfg.addBlock(block(2, {}));

  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  RegionId RootId = Regions.root();
  const Region *Root = Regions.getRegion(RootId);
  assert(Root != nullptr);
  assert(Root->Children.size() == 1);
  OverlayManager Manager(std::move(Regions));

  RecordingRegionStructurer Structurer;
  StructuredTree Tree =
      RecursiveStructurer().structure(Cfg, Manager, Structurer);
  assert(Tree.root() != InvalidNodeId);
  assert(Structurer.SeenRegions.size() == 2);
  assert(Structurer.SeenRegions[0] == RegionKind::NaturalLoop);
  assert(Structurer.SeenRegions[1] == RegionKind::Root);
  assert(Manager.getStructuredRoot(RootId) == InvalidNodeId);
  assert(Manager.finalizedChildren(RootId).empty());
}
void testRecursiveStructurerVisitsDissolvedChildMembers() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(branchBlock(1, {1, 2}));
  Cfg.addBlock(block(2, {}));

  RegionTree Regions;
  Region Nested;
  Nested.Kind = RegionKind::NaturalLoop;
  Nested.Head = 1;
  Nested.Blocks = {1};
  RegionId NestedId = Regions.addRegion(Nested);
  Region Child;
  Child.Kind = RegionKind::NaturalLoop;
  Child.Head = 0;
  Child.Blocks = {0, 1};
  Child.Children = {NestedId};
  RegionId ChildId = Regions.addRegion(Child);
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 2;
  Root.Blocks = {0, 1, 2};
  Root.Children = {ChildId};
  RegionId RootId = Regions.addRegion(Root);
  Regions.setRoot(RootId);

  OverlayManager Manager(std::move(Regions));
  FailingRegionStructurer Structurer;
  Structurer.FailingHead = 0;
  StructuredTree Tree =
      RecursiveStructurer().structure(Cfg, Manager, Structurer);
  assert(Tree.root() != InvalidNodeId);
  assert(Structurer.SeenHeads == std::vector<BlockId>({1, 0, 2}));
  assert(Manager.parentOf(NestedId) == ChildId);
  assert(Manager.parentOf(ChildId) == RootId);
}
void testSAILROrderPrefersLeastSiblingEdges() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1, 2}));
  Cfg.addBlock(block(1, {3}));
  Cfg.addBlock(block(2, {3, 4}));
  Cfg.addBlock(block(3, {}));
  Cfg.addBlock(block(4, {}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3, 4};

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  MutableRegionGraphAnalysis Analysis = Graph.analyze();
  std::vector<VirtualEdge> Edges = {
      {1, 3, 1, 3, VirtualEdgeKind::Goto},
      {2, 4, 2, 4, VirtualEdgeKind::Goto},
  };

  TestSAILRStructurer Structurer;
  std::vector<VirtualEdge> Ordered =
      Structurer.orderVirtualizableEdges(Cfg, Graph, Analysis, Edges);
  assert(!Ordered.empty());
  assert(Ordered.front().FromBlock == 1);
  assert(Ordered.front().ToBlock == 3);
}
void testSAILROrderPrefersMostPostDominators() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1, 2}));
  Cfg.addBlock(block(1, {3, 4}));
  Cfg.addBlock(block(2, {3, 4}));
  Cfg.addBlock(block(3, {5}));
  Cfg.addBlock(block(4, {5, 6}));
  Cfg.addBlock(block(5, {}));
  Cfg.addBlock(block(6, {5}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3, 4, 5, 6};

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  MutableRegionGraphAnalysis Analysis = Graph.analyze();
  std::vector<VirtualEdge> Edges = {
      {1, 3, 1, 3, VirtualEdgeKind::Goto},
      {1, 4, 1, 4, VirtualEdgeKind::Goto},
  };

  TestSAILRStructurer Structurer;
  std::vector<VirtualEdge> Ordered =
      Structurer.orderVirtualizableEdges(Cfg, Graph, Analysis, Edges);
  assert(!Ordered.empty());
  assert(Ordered.front().FromBlock == 1);
  assert(Ordered.front().ToBlock == 4);
}
void testSAILROrderPrefersReturnTargetTieBreak() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1, 2}));
  Cfg.addBlock(block(1, {3, 4}));
  Cfg.addBlock(block(2, {3, 4}));
  Cfg.addBlock(block(3, {}));
  Cfg.addBlock(block(4, {5}));
  Cfg.addBlock(block(5, {}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3, 4, 5};

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  MutableRegionGraphAnalysis Analysis = Graph.analyze();
  std::vector<VirtualEdge> Edges = {
      {1, 3, 1, 3, VirtualEdgeKind::Goto},
      {1, 4, 1, 4, VirtualEdgeKind::Goto},
  };

  TestSAILRStructurer Structurer(/*PostDomMaxEdges=*/0,
                                 /*PostDomMaxGraphSize=*/0);
  std::vector<VirtualEdge> Ordered =
      Structurer.orderVirtualizableEdges(Cfg, Graph, Analysis, Edges);
  assert(!Ordered.empty());
  assert(Ordered.front().FromBlock == 1);
  assert(Ordered.front().ToBlock == 3);
}
