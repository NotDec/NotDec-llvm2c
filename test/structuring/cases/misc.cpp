// 杂项结构恢复用例
//
// 用例来自原 structuring_analysis_test.cpp；夹具在
// structuring_analysis_test_helpers.h，调用顺序在 main 里保持原样。

#include "structuring_analysis_test_helpers.h"

void testCFGBlockUpdateStmtFallsBackWhenSlotIsAlreadyFilled() {
  auto AST = notdec::llvm2c::buildAST("cfg_block_update_stmt");
  clang::ASTContext &Ctx = AST->getASTContext();

  notdec::llvm2c::CFG Cfg;
  auto BlockIt = Cfg.createBlock();
  notdec::llvm2c::CFGBlock *Block = *BlockIt;

  auto *Initial = new (Ctx) clang::NullStmt(clang::SourceLocation());
  auto *First = clang::IntegerLiteral::Create(
      Ctx, llvm::APInt(32, 1, false), Ctx.IntTy, clang::SourceLocation());
  auto *Second = clang::IntegerLiteral::Create(
      Ctx, llvm::APInt(32, 2, false), Ctx.IntTy, clang::SourceLocation());

  Block->appendStmt(Initial);
  assert(Block->updateStmt(0, First));
  assert(Block->front().getAs<notdec::llvm2c::CFGStmt>()->getStmt() == First);
  assert(!Block->updateStmt(0, Second));
  assert(Block->front().getAs<notdec::llvm2c::CFGStmt>()->getStmt() == First);
}
void testAcyclicDroppedEdges() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {2, 3}));
  Cfg.addBlock(block(2, {4}));
  Cfg.addBlock(block(3, {4}));
  Cfg.addBlock(block(4, {1, 5}));
  Cfg.addBlock(block(5, {}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 2;
  Root.Blocks = {0, 1, 2, 3, 4, 5};

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  MutableRegionGraphAnalysis Analysis = Graph.analyze();

  assert(Analysis.AcyclicDroppedEdges.size() == 1);
  const VirtualEdge &Edge = Analysis.AcyclicDroppedEdges.front();
  assert(Edge.FromBlock == 4);
  assert(Edge.ToBlock == 1);
}
void testEdgeVirtualizationHints() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  Cfg.addBlock(block(1, {3}));
  Cfg.addBlock(block(2, {3}));
  Cfg.addBlock(block(3, {}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3};

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  StructuredTree Tree;
  HintStructurer Structurer(0, 2);

  assert(Structurer.virtualizeOneEdge(Cfg, Root, Graph, Tree));
  assert(Graph.virtualEdges().size() == 1);
  const VirtualEdge &Edge = Graph.virtualEdges().front();
  assert(Edge.FromBlock == 0);
  assert(Edge.ToBlock == 2);
  const MutableRegionNode *Source = Graph.getNode(0);
  assert(Source != nullptr);
  assert(Source->StructuredRoot != InvalidNodeId);
}
void testBranchVirtualizationRewritesExistingSourceRoot() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  Cfg.addBlock(block(1, {}));
  Cfg.addBlock(block(2, {}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2};

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  StructuredTree Tree;

  StructuredNode OriginalIf;
  OriginalIf.Kind = StructuredNodeKind::If;
  OriginalIf.Block = 0;
  OriginalIf.Then = Tree.addNode(makeGotoNode(2));
  StructuredNode Original;
  Original.Kind = StructuredNodeKind::Sequence;
  Original.Children.push_back(Tree.addNode(std::move(OriginalIf)));
  Original.Children.push_back(Tree.addNode(makeGotoNode(1)));
  NodeId OriginalRoot = Tree.addNode(std::move(Original));

  GraphNodeId From = Graph.getNodeForBlock(0);
  GraphNodeId To = Graph.getNodeForBlock(2);
  assert(From != InvalidGraphNodeId);
  assert(To != InvalidGraphNodeId);
  Graph.setStructuredRoot(From, OriginalRoot);

  HintStructurer Structurer(From, To);
  assert(Structurer.virtualizeOneEdge(Cfg, Root, Graph, Tree));

  const MutableRegionNode *Source = Graph.getNode(From);
  assert(Source != nullptr);
  assert(Source->StructuredRoot != InvalidNodeId);
  assert(Source->StructuredRoot != OriginalRoot);
  assert(treeKindCount(Tree, Source->StructuredRoot,
                       StructuredNodeKind::If) == 1);
  assert(treeContainsGotoTarget(Tree, Source->StructuredRoot, 1));
  assert(treeContainsGotoTarget(Tree, Source->StructuredRoot, 2));
}
void testFallthroughVirtualizationInstallsSourceRoot() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(0, {1}));
  Cfg.addBlock(block(1, {}));

  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1};

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Root);
  StructuredTree Tree;
  HintStructurer Structurer(0, 1);

  assert(Structurer.virtualizeOneEdge(Cfg, Root, Graph, Tree));
  const MutableRegionNode *Source = Graph.getNode(0);
  assert(Source != nullptr);
  assert(Source->StructuredRoot != InvalidNodeId);
}
void testGuardedInnerLoopStaysNested() {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));

  CFGBlock ReturnZero = block(1, {});
  ReturnZero.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(ReturnZero));

  CFGBlock Preheader = block(2, {3});
  Preheader.Statements.push_back({41});
  Cfg.addBlock(std::move(Preheader));

  // The loop blocks carry statements (like the real loads and phi copies), so
  // each one renders its own block instead of folding into a while condition.
  CFGBlock OuterHead = branchBlock(3, {6, 4});
  OuterHead.Statements.push_back({42});
  Cfg.addBlock(std::move(OuterHead));

  CFGBlock InnerHead = branchBlock(4, {6, 5});
  InnerHead.Statements.push_back({43});
  Cfg.addBlock(std::move(InnerHead));

  CFGBlock InnerLatch = branchBlock(5, {4, 6});
  InnerLatch.Statements.push_back({44});
  Cfg.addBlock(std::move(InnerLatch));

  CFGBlock OuterLatch = branchBlock(6, {3, 7});
  OuterLatch.Statements.push_back({45});
  Cfg.addBlock(std::move(OuterLatch));

  CFGBlock Exit = block(7, {});
  Exit.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Exit));

  StructuredTree Tree = PhoenixStructurer().structure(Cfg);
  assert(Tree.root() != InvalidNodeId);
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::Goto) == 0);
  assert(treeKindCount(Tree, Tree.root(), StructuredNodeKind::If) >= 1);

  for (BlockId Id = 0; Id < 8; ++Id) {
    assert(treeBlockCount(Tree, Tree.root(), Id) == 1);
  }
}
void testLLVMFunctionCFGBuilderRecordsConditionCompare() {
  llvm::LLVMContext Context;
  llvm::Module Module("condition-compare-test", Context);
  llvm::Type *I32Ty = llvm::Type::getInt32Ty(Context);
  auto *FnTy =
      llvm::FunctionType::get(I32Ty, {I32Ty}, /*isVarArg=*/false);
  auto *F = llvm::Function::Create(FnTy, llvm::GlobalValue::ExternalLinkage,
                                   "f", Module);
  llvm::Argument *X = F->getArg(0);
  X->setName("x");

  llvm::BasicBlock *Entry = llvm::BasicBlock::Create(Context, "entry", F);
  llvm::BasicBlock *Then = llvm::BasicBlock::Create(Context, "then", F);
  llvm::BasicBlock *Else = llvm::BasicBlock::Create(Context, "else", F);
  llvm::IRBuilder<> Builder(Entry);
  llvm::Value *Cmp =
      Builder.CreateICmpEQ(X, llvm::ConstantInt::get(I32Ty, 7), "cmp");
  Builder.CreateCondBr(Cmp, Then, Else);
  Builder.SetInsertPoint(Then);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 1));
  Builder.SetInsertPoint(Else);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 0));

  std::vector<std::string> Payloads;
  StringPayloadProvider Provider(Payloads);
  StructuredCFG Cfg = LLVMFunctionCFGBuilder::build(*F, Provider);

  const CFGBlock *EntryBlock = Cfg.getBlock(0);
  assert(EntryBlock != nullptr);
  assert(EntryBlock->Terminator == TerminatorKind::Branch);
  std::optional<ConditionCompare> Compare =
      Cfg.conditionCompare(EntryBlock->Condition);
  assert(Compare.has_value());
  assert(Compare->Kind == ConditionCompareKind::Equal);
  assert(Compare->TrueTargetIndex == 0);
  assert(Compare->EqualTargetIndex == 0);
  assert(Payloads[Compare->ComparedValue.Id] == "x");
  assert(Payloads[Compare->ConstantValue.Id] == "7");

  BlockId CopyId = Cfg.duplicateBlock(0, EntryBlock->Successors);
  assert(CopyId != InvalidBlockId);
  assert(Cfg.materializeBlockBody(CopyId));
  const CFGBlock *Copy = Cfg.getBlock(CopyId);
  assert(Copy != nullptr);
  Compare = Cfg.conditionCompare(Copy->Condition);
  assert(Compare.has_value());
  assert(Compare->Kind == ConditionCompareKind::Equal);
  assert(Compare->TrueTargetIndex == 0);
  assert(Compare->EqualTargetIndex == 0);
  assert(Payloads[Compare->ComparedValue.Id] == "x");
  assert(Payloads[Compare->ConstantValue.Id] == "7");
}
void testLLVMFunctionCFGBuilderRecordsRangeConditionCompare() {
  llvm::LLVMContext Context;
  llvm::Module Module("range-condition-compare-test", Context);
  llvm::Type *I32Ty = llvm::Type::getInt32Ty(Context);
  llvm::Type *I128Ty = llvm::Type::getIntNTy(Context, 128);
  auto *FnTy =
      llvm::FunctionType::get(I32Ty, {I32Ty}, /*isVarArg=*/false);
  auto *F = llvm::Function::Create(FnTy, llvm::GlobalValue::ExternalLinkage,
                                   "f", Module);
  llvm::Argument *X = F->getArg(0);
  X->setName("x");

  llvm::BasicBlock *Entry = llvm::BasicBlock::Create(Context, "entry", F);
  llvm::BasicBlock *Gt = llvm::BasicBlock::Create(Context, "gt", F);
  llvm::BasicBlock *Check = llvm::BasicBlock::Create(Context, "check", F);
  llvm::BasicBlock *Ge = llvm::BasicBlock::Create(Context, "ge", F);
  llvm::BasicBlock *UnsignedCheck =
      llvm::BasicBlock::Create(Context, "unsigned_check", F);
  llvm::BasicBlock *UnsignedCase =
      llvm::BasicBlock::Create(Context, "unsigned_case", F);
  llvm::BasicBlock *Else = llvm::BasicBlock::Create(Context, "else", F);

  llvm::IRBuilder<> Builder(Entry);
  llvm::Value *CmpGt =
      Builder.CreateICmpSGT(X, llvm::ConstantInt::get(I32Ty, 7), "cmp_gt");
  Builder.CreateCondBr(CmpGt, Gt, Check);
  Builder.SetInsertPoint(Gt);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 1));
  Builder.SetInsertPoint(Check);
  llvm::Value *CmpGe =
      Builder.CreateICmpSLE(llvm::ConstantInt::get(I32Ty, 7), X, "cmp_ge");
  Builder.CreateCondBr(CmpGe, Ge, UnsignedCheck);
  Builder.SetInsertPoint(Ge);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 2));
  Builder.SetInsertPoint(UnsignedCheck);
  llvm::Value *CmpUgt =
      Builder.CreateICmpUGT(X, llvm::ConstantInt::get(I32Ty, 250), "cmp_ugt");
  Builder.CreateCondBr(CmpUgt, UnsignedCase, Else);
  Builder.SetInsertPoint(UnsignedCase);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 3));
  Builder.SetInsertPoint(Else);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 0));

  llvm::FunctionType *WideFnTy =
      llvm::FunctionType::get(I32Ty, {I128Ty}, /*isVarArg=*/false);
  llvm::Function *WideF = llvm::Function::Create(
      WideFnTy, llvm::GlobalValue::ExternalLinkage, "wide", Module);
  llvm::Argument *WideX = WideF->getArg(0);
  WideX->setName("wide_x");
  llvm::BasicBlock *WideEntry =
      llvm::BasicBlock::Create(Context, "wide_entry", WideF);
  llvm::BasicBlock *WideThen =
      llvm::BasicBlock::Create(Context, "wide_then", WideF);
  llvm::BasicBlock *WideElse =
      llvm::BasicBlock::Create(Context, "wide_else", WideF);
  Builder.SetInsertPoint(WideEntry);
  llvm::Value *WideCmp = Builder.CreateICmpSGT(
      WideX, llvm::ConstantInt::get(I128Ty, 7), "wide_cmp");
  Builder.CreateCondBr(WideCmp, WideThen, WideElse);
  Builder.SetInsertPoint(WideThen);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 1));
  Builder.SetInsertPoint(WideElse);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 0));

  std::vector<std::string> Payloads;
  StringPayloadProvider Provider(Payloads);
  StructuredCFG Cfg = LLVMFunctionCFGBuilder::build(*F, Provider);
  StructuredCFG WideCfg = LLVMFunctionCFGBuilder::build(*WideF, Provider);

  const CFGBlock *EntryBlock = Cfg.getBlock(0);
  const CFGBlock *CheckBlock = Cfg.getBlock(2);
  assert(EntryBlock != nullptr && CheckBlock != nullptr);

  std::optional<ConditionCompare> Compare =
      Cfg.conditionCompare(EntryBlock->Condition);
  assert(Compare.has_value());
  assert(Compare->Kind == ConditionCompareKind::GreaterThan);
  assert(Compare->TrueTargetIndex == 0);
  assert(Compare->EqualTargetIndex == 0);
  assert(Payloads[Compare->ComparedValue.Id] == "x");
  assert(Payloads[Compare->ConstantValue.Id] == "7");
  assert(Compare->HasIntegerValue);
  assert(Compare->SignedPredicate);
  assert(Compare->SignedIntegerValue == 7);
  assert(Compare->UnsignedIntegerValue == 7);

  const CFGBlock *WideBlock = WideCfg.getBlock(0);
  assert(WideBlock != nullptr);
  Compare = WideCfg.conditionCompare(WideBlock->Condition);
  assert(Compare.has_value());
  assert(Compare->Kind == ConditionCompareKind::GreaterThan);
  assert(!Compare->HasIntegerValue);
  assert(Compare->SignedIntegerValue == 0);
  assert(Compare->UnsignedIntegerValue == 0);

  Compare = Cfg.conditionCompare(CheckBlock->Condition);
  assert(Compare.has_value());
  assert(Compare->Kind == ConditionCompareKind::GreaterEqual);
  assert(Compare->TrueTargetIndex == 0);
  assert(Compare->EqualTargetIndex == 0);
  assert(Payloads[Compare->ComparedValue.Id] == "x");
  assert(Payloads[Compare->ConstantValue.Id] == "7");
  assert(Compare->HasIntegerValue);
  assert(Compare->SignedPredicate);
  assert(Compare->SignedIntegerValue == 7);
  assert(Compare->UnsignedIntegerValue == 7);

  const CFGBlock *UnsignedBlock = Cfg.getBlock(4);
  assert(UnsignedBlock != nullptr);
  Compare = Cfg.conditionCompare(UnsignedBlock->Condition);
  assert(Compare.has_value());
  assert(Compare->Kind == ConditionCompareKind::GreaterThan);
  assert(Compare->TrueTargetIndex == 0);
  assert(Compare->EqualTargetIndex == 0);
  assert(Payloads[Compare->ComparedValue.Id] == "x");
  assert(Payloads[Compare->ConstantValue.Id] == "250");
  assert(Compare->HasIntegerValue);
  assert(!Compare->SignedPredicate);
  assert(Compare->SignedIntegerValue == 250);
  assert(Compare->UnsignedIntegerValue == 250);
}
void testLLVMFunctionCFGBuilderRecordsCallCount() {
  llvm::LLVMContext Context;
  llvm::Module Module("call-count-test", Context);
  llvm::Type *VoidTy = llvm::Type::getVoidTy(Context);
  llvm::Type *I32Ty = llvm::Type::getInt32Ty(Context);
  auto *CalleeTy = llvm::FunctionType::get(VoidTy, {}, /*isVarArg=*/false);
  auto *Callee = llvm::Function::Create(CalleeTy,
                                        llvm::GlobalValue::ExternalLinkage,
                                        "callee", Module);
  auto *FnTy = llvm::FunctionType::get(I32Ty, {}, /*isVarArg=*/false);
  auto *F = llvm::Function::Create(FnTy, llvm::GlobalValue::ExternalLinkage,
                                   "f", Module);

  llvm::BasicBlock *Entry = llvm::BasicBlock::Create(Context, "entry", F);
  llvm::BasicBlock *Exit = llvm::BasicBlock::Create(Context, "exit", F);

  llvm::IRBuilder<> Builder(Entry);
  Builder.CreateCall(Callee);
  Builder.CreateCall(Callee);
  Builder.CreateBr(Exit);
  Builder.SetInsertPoint(Exit);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 0));

  std::vector<std::string> Payloads;
  StringPayloadProvider Provider(Payloads);
  StructuredCFG Cfg = LLVMFunctionCFGBuilder::build(*F, Provider);

  const CFGBlock *EntryBlock = Cfg.getBlock(0);
  const CFGBlock *ExitBlock = Cfg.getBlock(1);
  assert(EntryBlock != nullptr && ExitBlock != nullptr);
  assert(EntryBlock->CallCount == 2);
  assert(ExitBlock->CallCount == 0);
}
void testLLVMFunctionComparatorIsUsable() {
  llvm::LLVMContext Context;
  std::unique_ptr<llvm::Module> Module =
      std::make_unique<llvm::Module>("m", Context);
  llvm::Type *I256 = llvm::Type::getIntNTy(Context, 256);
  llvm::FunctionType *FnTy =
      llvm::FunctionType::get(I256, {I256, I256}, false);
  auto Build = [&](llvm::StringRef Name, uint64_t Constant,
                   llvm::StringRef Suffix) {
    llvm::Function *F = llvm::Function::Create(
        FnTy, llvm::GlobalValue::ExternalLinkage, Name, Module.get());
    llvm::BasicBlock *BB = llvm::BasicBlock::Create(Context, "entry", F);
    llvm::IRBuilder<> Builder(BB);
    llvm::Value *Sum = Builder.CreateAdd(F->getArg(0), F->getArg(1),
                                         "sum" + Suffix.str());
    llvm::Value *Scaled =
        Builder.CreateMul(Sum, llvm::ConstantInt::get(I256, Constant),
                          "scaled" + Suffix.str());
    Builder.CreateRet(Scaled);
    return F;
  };
  llvm::Function *Lhs = Build("lhs", 2, "1");
  llvm::Function *SameBody = Build("same_body", 2, "2");
  llvm::FunctionComparator Equal(Lhs, SameBody, nullptr);
  assert(Equal.compare() == 0 &&
         "same def-DAG with different SSA names must compare equal");

  llvm::Function *OtherConstant = Build("other_constant", 3, "3");
  llvm::FunctionComparator Different(Lhs, OtherConstant, nullptr);
  assert(Different.compare() != 0 && "different constants must compare unequal");
}
void testControlFlowStructureCounterCollectsSharedQuality() {
  StructuredTree Tree;

  StructuredNode Label10;
  Label10.Kind = StructuredNodeKind::Label;
  Label10.Block = 10;

  StructuredNode Goto20;
  Goto20.Kind = StructuredNodeKind::Goto;
  Goto20.Target = 20;

  StructuredNode Goto30;
  Goto30.Kind = StructuredNodeKind::Goto;
  Goto30.Target = 30;

  StructuredNode WhileNode;
  WhileNode.Kind = StructuredNodeKind::While;
  WhileNode.Block = 11;

  StructuredNode WhileBody;
  WhileBody.Kind = StructuredNodeKind::Sequence;
  WhileBody.Children.push_back(Tree.addNode(std::move(Goto20)));
  WhileBody.Children.push_back(Tree.addNode(std::move(Goto30)));
  WhileNode.Body = Tree.addNode(std::move(WhileBody));

  StructuredNode Label20;
  Label20.Kind = StructuredNodeKind::Label;
  Label20.Block = 20;

  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;
  Root.Children.push_back(Tree.addNode(std::move(Label10)));
  Root.Children.push_back(Tree.addNode(std::move(WhileNode)));
  Root.Children.push_back(Tree.addNode(std::move(Label20)));
  Tree.setRoot(Tree.addNode(std::move(Root)));

  ControlFlowStructureCounter Counter =
      ControlFlowStructureCounter::collect(Tree);
  assert(Counter.WhileLoops == 1);
  assert(Counter.DoWhileLoops == 0);
  assert(Counter.GotoTargets[20] == 1);
  assert(Counter.GotoTargets.count(30) == 0);
  assert((Counter.OrderedLabels == std::vector<BlockId>{20}));
}
