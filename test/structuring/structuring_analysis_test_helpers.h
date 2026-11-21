#include "notdec-backends/Structuring/MutableRegionGraph.h"
#include "notdec-backends/Structuring/GotoManager.h"
#include "notdec-backends/Structuring/GotoStructurer.h"
#include "notdec-backends/Structuring/LLVMFunctionCFGBuilder.h"
#include "notdec-backends/Structuring/PhoenixStructurer.h"
#include "notdec-backends/Structuring/RecursiveStructurer.h"
#include "notdec-backends/Structuring/RegionSimplifier.h"
#include "notdec-backends/Structuring/RegionIdentifier.h"
#include "notdec-backends/Structuring/RegionOverlay.h"
#include "notdec-backends/Structuring/SAILRDeoptimization.h"
#include "notdec-backends/Structuring/SAILRStructurer.h"
#include "notdec-backends/Structuring/StructurerRegistry.h"
#include "notdec-backends/Structuring/StructuringEvaluator.h"
#include "notdec-backends/Structuring/StructuringOptimizationPass.h"
#include "notdec-backends/Structuring/StructuringOptimizationPipeline.h"
#include "notdec-backends/Structuring/StructuringQuality.h"
#include "notdec-backends/Solidity/BodyBuilder.h"
#include "notdec-backends/Solidity/Printer.h"
#include "notdec-llvm2c/CFG.h"
#include "notdec-llvm2c/Utils.h"

#include <algorithm>
#include <cassert>
#include <map>
#include <memory>
#include <optional>
#include <string>
#include <variant>
#include <vector>

#include <llvm/IR/BasicBlock.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/LLVMContext.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/Instructions.h>
#include <llvm/Support/raw_ostream.h>
#include <llvm/Transforms/Utils/FunctionComparator.h>

#include "notdec-backends/Structuring/StructuralKey.h"

#include <clang/AST/Expr.h>

using namespace notdec::backend::structuring;


// 结构恢复单元测试的公共夹具。
//
// 从 1.6 万行的 structuring_analysis_test.cpp 拆出来的：测试按主题分到 cases/，
// 夹具留在匿名命名空间里（每个 TU 一份，没有跨 TU 状态）。

namespace {

class HintStructurer : public PhoenixStructurer {
public:
  using PhoenixStructurer::lastResortRefinement;
  using PhoenixStructurer::virtualizeOneEdge;

  HintStructurer(GraphNodeId From, GraphNodeId To) : From(From), To(To) {}

protected:
  std::vector<VirtualEdge> edgeVirtualizationHints(
      const StructuredCFG &Cfg, const MutableRegionGraph &Graph,
      const MutableRegionGraphAnalysis &Analysis) const override {
    (void)Cfg;
    (void)Analysis;
    const MutableRegionNode *FromNode = Graph.getNode(From);
    const MutableRegionNode *ToNode = Graph.getNode(To);
    assert(FromNode != nullptr);
    assert(ToNode != nullptr);
    return {{From, To, FromNode->TailBlock, ToNode->Blocks.front(),
             VirtualEdgeKind::Goto}};
  }

private:
  GraphNodeId From;
  GraphNodeId To;
};
class TestSAILRStructurer : public SAILRStructurer {
public:
  using SAILRStructurer::SAILRStructurer;
  using SAILRStructurer::orderVirtualizableEdges;
  using SAILRStructurer::useImprovedCyclicSchemas;
};
class TestPhoenixStructurer : public PhoenixStructurer {
public:
  using PhoenixStructurer::refineCyclic;
  using PhoenixStructurer::virtualizeOneEdge;
};
class TestDuplicationReverter : public DuplicationReverter {
public:
  using DuplicationReverter::DuplicationReverter;
  using DuplicationReverter::getNewGotos;
  using DuplicationReverter::runOnGraph;
};
class TestSwitchDefaultCaseDuplicator : public SwitchDefaultCaseDuplicator {
public:
  using SwitchDefaultCaseDuplicator::SwitchDefaultCaseDuplicator;
  using SwitchDefaultCaseDuplicator::runOnGraph;
};
class TestSwitchReusedEntryRewriter : public SwitchReusedEntryRewriter {
public:
  using SwitchReusedEntryRewriter::SwitchReusedEntryRewriter;
  using SwitchReusedEntryRewriter::runOnGraph;
};
class TestLoweredSwitchSimplifier : public LoweredSwitchSimplifier {
public:
  using LoweredSwitchSimplifier::LoweredSwitchSimplifier;
  using LoweredSwitchSimplifier::runOnGraph;
};
class TestReturnDuplicatorLow : public ReturnDuplicatorLow {
public:
  using ReturnDuplicatorLow::ReturnDuplicatorLow;
  using ReturnDuplicatorLow::getNewGotos;
  using ReturnDuplicatorLow::runOnGraph;
};
class TestReturnDeduplicator : public ReturnDeduplicator {
public:
  using ReturnDeduplicator::ReturnDeduplicator;
  using ReturnDeduplicator::runOnGraph;
};
class TestCrossJumpReverter : public CrossJumpReverter {
public:
  using CrossJumpReverter::CrossJumpReverter;
  using CrossJumpReverter::runOnGraph;
};
class OrderCaptureStructurer : public PhoenixStructurer {
public:
  using PhoenixStructurer::virtualizeOneEdge;

  std::vector<VirtualEdge> orderVirtualizableEdges(
      const StructuredCFG &Cfg, const MutableRegionGraph &Graph,
      const MutableRegionGraphAnalysis &Analysis,
      std::vector<VirtualEdge> Edges) const override {
    (void)Cfg;
    (void)Graph;
    CapturedOrder = Analysis.NodeOrder;
    CapturedEdges = Edges;
    return {};
  }

  mutable std::map<GraphNodeId, unsigned> CapturedOrder;
  mutable std::vector<VirtualEdge> CapturedEdges;
};
bool treeContainsKind(const StructuredTree &Tree, NodeId Id,
                      StructuredNodeKind Kind) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if (Node->Kind == Kind) {
    return true;
  }
  for (NodeId Child : Node->Children) {
    if (treeContainsKind(Tree, Child, Kind)) {
      return true;
    }
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    if (treeContainsKind(Tree, Case.Body, Kind)) {
      return true;
    }
  }
  return treeContainsKind(Tree, Node->Then, Kind) ||
         treeContainsKind(Tree, Node->Else, Kind) ||
         treeContainsKind(Tree, Node->Body, Kind) ||
         treeContainsKind(Tree, Node->Default, Kind);
}
bool treeContainsGotoTarget(const StructuredTree &Tree, NodeId Id,
                            BlockId Target) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if (Node->Kind == StructuredNodeKind::Goto && Node->Target == Target) {
    return true;
  }
  for (NodeId Child : Node->Children) {
    if (treeContainsGotoTarget(Tree, Child, Target)) {
      return true;
    }
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    if (treeContainsGotoTarget(Tree, Case.Body, Target)) {
      return true;
    }
  }
  return treeContainsGotoTarget(Tree, Node->Then, Target) ||
         treeContainsGotoTarget(Tree, Node->Else, Target) ||
         treeContainsGotoTarget(Tree, Node->Body, Target) ||
         treeContainsGotoTarget(Tree, Node->Default, Target);
}
StructuredNode makeGotoNode(BlockId Target) {
  StructuredNode Node;
  Node.Kind = StructuredNodeKind::Goto;
  Node.Target = Target;
  return Node;
}
class UnreachableSiblingStructurer : public PhoenixStructurer {
protected:
  bool analyzeAcyclic(const StructuredCFG &Cfg, const RegionTree &Regions,
                      const Region &R, MutableRegionGraph &Graph,
                      StructuredTree &Tree,
                      RegionOverlay *Overlay = nullptr) const override {
    (void)Cfg;
    (void)Regions;
    (void)R;
    (void)Overlay;

    GraphNodeId From = Graph.getNodeForBlock(1);
    GraphNodeId To = Graph.getNodeForBlock(2);
    assert(From != InvalidGraphNodeId);
    assert(To != InvalidGraphNodeId);

    StructuredNode Existing;
    Existing.Kind = StructuredNodeKind::Sequence;
    Existing.Children.push_back(Tree.addNode(makeGotoNode(4)));
    StructuredNode Unreachable;
    Unreachable.Kind = StructuredNodeKind::BasicBlock;
    Unreachable.Block = 20;
    Existing.Children.push_back(Tree.addNode(std::move(Unreachable)));

    Graph.setStructuredRoot(From, Tree.addNode(std::move(Existing)));
    Graph.removeEdge(From, To);
    return false;
  }
};
class NestedSequenceFallthroughStructurer : public PhoenixStructurer {
protected:
  bool analyzeAcyclic(const StructuredCFG &Cfg, const RegionTree &Regions,
                      const Region &R, MutableRegionGraph &Graph,
                      StructuredTree &Tree,
                      RegionOverlay *Overlay = nullptr) const override {
    (void)Cfg;
    (void)Regions;
    (void)R;
    (void)Overlay;

    GraphNodeId From = Graph.getNodeForBlock(1);
    GraphNodeId To = Graph.getNodeForBlock(3);
    assert(From != InvalidGraphNodeId);
    assert(To != InvalidGraphNodeId);

    StructuredNode Source;
    Source.Kind = StructuredNodeKind::Sequence;
    StructuredNode SourceBody;
    SourceBody.Kind = StructuredNodeKind::BasicBlock;
    SourceBody.Block = 1;
    Source.Children.push_back(Tree.addNode(std::move(SourceBody)));
    Source.Children.push_back(Tree.addNode(makeGotoNode(3)));

    StructuredNode Target;
    Target.Kind = StructuredNodeKind::Sequence;
    StructuredNode TargetLabel;
    TargetLabel.Kind = StructuredNodeKind::Label;
    TargetLabel.Block = 3;
    Target.Children.push_back(Tree.addNode(std::move(TargetLabel)));
    StructuredNode TargetBody;
    TargetBody.Kind = StructuredNodeKind::BasicBlock;
    TargetBody.Block = 3;
    Target.Children.push_back(Tree.addNode(std::move(TargetBody)));

    Graph.setStructuredRoot(From, Tree.addNode(std::move(Source)));
    Graph.setStructuredRoot(To, Tree.addNode(std::move(Target)));
    Graph.removeEdge(From, To);
    return false;
  }
};
unsigned treeKindCount(const StructuredTree &Tree, NodeId Id,
                       StructuredNodeKind Kind) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return 0;
  }

  unsigned Count = Node->Kind == Kind ? 1 : 0;
  for (NodeId Child : Node->Children) {
    Count += treeKindCount(Tree, Child, Kind);
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    Count += treeKindCount(Tree, Case.Body, Kind);
  }
  Count += treeKindCount(Tree, Node->Then, Kind);
  Count += treeKindCount(Tree, Node->Else, Kind);
  Count += treeKindCount(Tree, Node->Body, Kind);
  Count += treeKindCount(Tree, Node->Default, Kind);
  return Count;
}
unsigned treeBlockCount(const StructuredTree &Tree, NodeId Id, BlockId Block) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return 0;
  }

  unsigned Count =
      Node->Kind == StructuredNodeKind::BasicBlock && Node->Block == Block ? 1
                                                                          : 0;
  for (NodeId Child : Node->Children) {
    Count += treeBlockCount(Tree, Child, Block);
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    Count += treeBlockCount(Tree, Case.Body, Block);
  }
  Count += treeBlockCount(Tree, Node->Then, Block);
  Count += treeBlockCount(Tree, Node->Else, Block);
  Count += treeBlockCount(Tree, Node->Body, Block);
  Count += treeBlockCount(Tree, Node->Default, Block);
  return Count;
}
bool treeContainsBlockKind(const StructuredTree &Tree, NodeId Id,
                           StructuredNodeKind Kind, BlockId Block) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if (Node->Kind == Kind && Node->Block == Block) {
    return true;
  }
  for (NodeId Child : Node->Children) {
    if (treeContainsBlockKind(Tree, Child, Kind, Block)) {
      return true;
    }
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    if (treeContainsBlockKind(Tree, Case.Body, Kind, Block)) {
      return true;
    }
  }
  return treeContainsBlockKind(Tree, Node->Then, Kind, Block) ||
         treeContainsBlockKind(Tree, Node->Else, Kind, Block) ||
         treeContainsBlockKind(Tree, Node->Body, Kind, Block) ||
         treeContainsBlockKind(Tree, Node->Default, Kind, Block);
}
bool treeStartsWithLoopAtBlock(const StructuredTree &Tree, NodeId Id,
                               BlockId Block) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if ((Node->Kind == StructuredNodeKind::While ||
       Node->Kind == StructuredNodeKind::DoWhile ||
       Node->Kind == StructuredNodeKind::InfiniteLoop) &&
      Node->Block == Block) {
    return true;
  }
  return Node->Kind == StructuredNodeKind::Sequence &&
         !Node->Children.empty() &&
         treeStartsWithLoopAtBlock(Tree, Node->Children.front(), Block);
}
bool treeContainsGotoBeforeLoop(const StructuredTree &Tree, NodeId Id,
                                BlockId Target, BlockId LoopBlock) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if (Node->Kind == StructuredNodeKind::Sequence) {
    for (unsigned I = 0; I + 1 < Node->Children.size(); ++I) {
      const StructuredNode *Current = Tree.getNode(Node->Children[I]);
      if (Current != nullptr && Current->Kind == StructuredNodeKind::Goto &&
          Current->Target == Target &&
          treeStartsWithLoopAtBlock(Tree, Node->Children[I + 1], LoopBlock)) {
        return true;
      }
    }
  }
  for (NodeId Child : Node->Children) {
    if (treeContainsGotoBeforeLoop(Tree, Child, Target, LoopBlock)) {
      return true;
    }
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    if (treeContainsGotoBeforeLoop(Tree, Case.Body, Target, LoopBlock)) {
      return true;
    }
  }
  return treeContainsGotoBeforeLoop(Tree, Node->Then, Target, LoopBlock) ||
         treeContainsGotoBeforeLoop(Tree, Node->Else, Target, LoopBlock) ||
         treeContainsGotoBeforeLoop(Tree, Node->Body, Target, LoopBlock) ||
         treeContainsGotoBeforeLoop(Tree, Node->Default, Target, LoopBlock);
}
const StructuredNode *findFirstNodeKind(const StructuredTree &Tree, NodeId Id,
                                        StructuredNodeKind Kind) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return nullptr;
  }
  if (Node->Kind == Kind) {
    return Node;
  }
  for (NodeId Child : Node->Children) {
    if (const StructuredNode *Found = findFirstNodeKind(Tree, Child, Kind)) {
      return Found;
    }
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    if (const StructuredNode *Found =
            findFirstNodeKind(Tree, Case.Body, Kind)) {
      return Found;
    }
  }
  if (const StructuredNode *Found = findFirstNodeKind(Tree, Node->Then, Kind)) {
    return Found;
  }
  if (const StructuredNode *Found = findFirstNodeKind(Tree, Node->Else, Kind)) {
    return Found;
  }
  if (const StructuredNode *Found = findFirstNodeKind(Tree, Node->Body, Kind)) {
    return Found;
  }
  return findFirstNodeKind(Tree, Node->Default, Kind);
}
class RecordingRegionStructurer : public RegionStructurer {
public:
  bool supportsChildRegions() const override { return true; }

  NodeId structureRegion(const StructuredCFG &Cfg, const Region &R,
                         StructuredTree &Tree) override {
    (void)Cfg;
    SeenRegions.push_back(R.Kind);

    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Sequence;
    Node.Block = R.Head;
    return Tree.addNode(std::move(Node));
  }

  std::vector<RegionKind> SeenRegions;
};
class FailingRegionStructurer : public RegionStructurer {
public:
  bool supportsChildRegions() const override { return true; }

  NodeId structureRegion(const StructuredCFG &Cfg, const Region &R,
                         StructuredTree &Tree) override {
    (void)Cfg;
    SeenHeads.push_back(R.Head);
    if (R.Head == FailingHead) {
      return InvalidNodeId;
    }

    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Sequence;
    Node.Block = R.Head;
    return Tree.addNode(std::move(Node));
  }

  BlockId FailingHead = InvalidBlockId;
  std::vector<BlockId> SeenHeads;
};
class GotoEmittingRegionStructurer : public RegionStructurer {
public:
  NodeId structureRegion(const StructuredCFG &Cfg, const Region &R,
                         StructuredTree &Tree) override {
    (void)Cfg;
    StructuredNode Root;
    Root.Kind = StructuredNodeKind::Sequence;

    StructuredNode Body;
    Body.Kind = StructuredNodeKind::BasicBlock;
    Body.Block = R.Head;
    Root.Children.push_back(Tree.addNode(std::move(Body)));

    StructuredNode Goto;
    Goto.Kind = StructuredNodeKind::Goto;
    Goto.Target = Target;
    Root.Children.push_back(Tree.addNode(std::move(Goto)));

    return Tree.addNode(std::move(Root));
  }

  BlockId Target = InvalidBlockId;
};
class CFGEdgeGotoRegionStructurer : public RegionStructurer {
public:
  NodeId structureRegion(const StructuredCFG &Cfg, const Region &R,
                         StructuredTree &Tree) override {
    StructuredNode Root;
    Root.Kind = StructuredNodeKind::Sequence;

    for (BlockId Id : R.Blocks) {
      const CFGBlock *Block = Cfg.getBlock(Id);
      if (Block == nullptr) {
        continue;
      }

      StructuredNode Label;
      Label.Kind = StructuredNodeKind::Label;
      Label.Block = Id;
      Root.Children.push_back(Tree.addNode(std::move(Label)));

      for (BlockId Succ : Block->Successors) {
        StructuredNode Goto;
        Goto.Kind = StructuredNodeKind::Goto;
        Goto.Target = Succ;
        Root.Children.push_back(Tree.addNode(std::move(Goto)));
      }
    }

    return Tree.addNode(std::move(Root));
  }
};
class FailOnBlockRegionStructurer : public CFGEdgeGotoRegionStructurer {
public:
  NodeId structureRegion(const StructuredCFG &Cfg, const Region &R,
                         StructuredTree &Tree) override {
    if (std::find(R.Blocks.begin(), R.Blocks.end(), FailingBlock) !=
        R.Blocks.end()) {
      return InvalidNodeId;
    }
    return CFGEdgeGotoRegionStructurer::structureRegion(Cfg, R, Tree);
  }

  BlockId FailingBlock = 99;
};
class RemoveFirstSuccessorPass : public StructuringOptimizationPass {
public:
  using StructuringOptimizationPass::StructuringOptimizationPass;

  const char *name() const override { return "RemoveFirstSuccessorPass"; }

protected:
  bool runOnGraph(StructuredCFG &Graph,
                  const StructuringEvaluation &Current) override {
    (void)Current;
    for (CFGBlock &Block : Graph.blocks()) {
      if (!Block.Successors.empty()) {
        Block.Successors.clear();
        Block.Terminator = TerminatorKind::Return;
        return true;
      }
    }
    return false;
  }
};
class AddFirstSuccessorPass : public StructuringOptimizationPass {
public:
  using StructuringOptimizationPass::StructuringOptimizationPass;

  const char *name() const override { return "AddFirstSuccessorPass"; }

  unsigned Attempts = 0;

protected:
  bool runOnGraph(StructuredCFG &Graph,
                  const StructuringEvaluation &Current) override {
    (void)Current;
    ++Attempts;
    for (CFGBlock &Block : Graph.blocks()) {
      if (Block.Id == 0 && Block.Successors.empty()) {
        Block.Successors.push_back(1);
        Block.Terminator = TerminatorKind::Fallthrough;
        return true;
      }
    }
    return false;
  }
};
class AddFirstSuccessorIgnoringNewGotosPass : public AddFirstSuccessorPass {
public:
  using AddFirstSuccessorPass::AddFirstSuccessorPass;

protected:
  GotoManager getNewGotos(const StructuredCFG &Cfg,
                          const StructuringEvaluation &Initial,
                          const StructuringEvaluation &Current) const override {
    (void)Cfg;
    (void)Current;
    return Initial.Gotos;
  }
};
class AddFirstSuccessorNoInitialStructuringPass : public AddFirstSuccessorPass {
public:
  AddFirstSuccessorNoInitialStructuringPass()
      : AddFirstSuccessorPass(options()) {}

private:
  static StructuringOptimizationOptions options() {
    StructuringOptimizationOptions Options;
    Options.RequireStructurableGraph = false;
    Options.RequireGotos = false;
    Options.PreventNewGotos = false;
    Options.MustImproveRelativeQuality = false;
    return Options;
  }
};
class RetargetFirstSuccessorIgnoringNewGotosPass
    : public StructuringOptimizationPass {
public:
  using StructuringOptimizationPass::StructuringOptimizationPass;

  const char *name() const override {
    return "RetargetFirstSuccessorIgnoringNewGotosPass";
  }

protected:
  bool runOnGraph(StructuredCFG &Graph,
                  const StructuringEvaluation &Current) override {
    (void)Current;
    CFGBlock *Block = Graph.getBlock(0);
    if (Block == nullptr || Block->Successors != std::vector<BlockId>({2})) {
      return false;
    }
    Block->Successors = {1};
    return true;
  }

  GotoManager getNewGotos(const StructuredCFG &Cfg,
                          const StructuringEvaluation &Initial,
                          const StructuringEvaluation &Current) const override {
    (void)Cfg;
    (void)Current;
    return Initial.Gotos;
  }
};
class DropSecondSuccessorWithUnlabeledFilteredGotoPass
    : public StructuringOptimizationPass {
public:
  using StructuringOptimizationPass::StructuringOptimizationPass;

  const char *name() const override {
    return "DropSecondSuccessorWithUnlabeledFilteredGotoPass";
  }

protected:
  bool runOnGraph(StructuredCFG &Graph,
                  const StructuringEvaluation &Current) override {
    (void)Current;
    CFGBlock *Block = Graph.getBlock(1);
    if (Block == nullptr || Block->Successors != std::vector<BlockId>({20})) {
      return false;
    }
    Block->Successors.clear();
    Block->Terminator = TerminatorKind::Return;
    return true;
  }

  GotoManager getNewGotos(const StructuredCFG &Cfg,
                          const StructuringEvaluation &Initial,
                          const StructuringEvaluation &Current) const override {
    (void)Cfg;
    (void)Initial;
    (void)Current;
    return GotoManager::fromGotos({StructuredGoto{0, 20},
                                   StructuredGoto{1, 30}});
  }
};
class AddStatementPass : public StructuringOptimizationPass {
public:
  using StructuringOptimizationPass::StructuringOptimizationPass;

  const char *name() const override { return "AddStatementPass"; }

protected:
  bool runOnGraph(StructuredCFG &Graph,
                  const StructuringEvaluation &Current) override {
    (void)Current;
    CFGBlock *Block = Graph.getBlock(0);
    if (Block == nullptr || !Block->Statements.empty()) {
      return false;
    }
    Block->Statements.push_back({100});
    return true;
  }
};
class RecoverThenRemoveSuccessorPass : public StructuringOptimizationPass {
public:
  using StructuringOptimizationPass::StructuringOptimizationPass;

  const char *name() const override { return "RecoverThenRemoveSuccessorPass"; }

  unsigned Attempts = 0;

protected:
  bool runOnGraph(StructuredCFG &Graph,
                  const StructuringEvaluation &Current) override {
    (void)Current;
    ++Attempts;

    if (Attempts == 1) {
      for (CFGBlock &Block : Graph.blocks()) {
        if (Block.Id == 0) {
          Block.Successors = {99};
          Block.Terminator = TerminatorKind::Fallthrough;
          break;
        }
      }

      CFGBlock BadBlock;
      BadBlock.Id = 99;
      BadBlock.Terminator = TerminatorKind::Return;
      Graph.addBlock(std::move(BadBlock));
      return true;
    }

    for (CFGBlock &Block : Graph.blocks()) {
      if (Block.Id == 0 && !Block.Successors.empty()) {
        Block.Successors.clear();
        Block.Terminator = TerminatorKind::Return;
        return true;
      }
    }
    return false;
  }
};
class RecoverCopiedDephicationPass : public StructuringOptimizationPass {
public:
  using StructuringOptimizationPass::StructuringOptimizationPass;

  const char *name() const override {
    return "RecoverCopiedDephicationPass";
  }

  unsigned Attempts = 0;
  BlockId CopiedEdge = InvalidBlockId;
  BlockId CopiedMerge = InvalidBlockId;

protected:
  bool runOnGraph(StructuredCFG &Graph,
                  const StructuringEvaluation &Current) override {
    (void)Current;
    ++Attempts;

    if (Attempts == 1) {
      std::optional<DuplicatedRegion> CopyRegion =
          Graph.duplicateRegion({1, 4, 3});
      assert(CopyRegion.has_value());
      CopiedEdge = CopyRegion->copyOf(4);
      CopiedMerge = CopyRegion->copyOf(3);
      assert(CopiedEdge != InvalidBlockId);
      assert(CopiedMerge != InvalidBlockId);
      assert(Graph.dephicationVVars().size() == 2);
      assert(Graph.dephicationIncomings().size() == 2);

      CFGBlock *Block0 = Graph.getBlock(0);
      assert(Block0 != nullptr);
      Block0->Successors = {99};
      Block0->Terminator = TerminatorKind::Fallthrough;

      CFGBlock BadBlock;
      BadBlock.Id = 99;
      BadBlock.Terminator = TerminatorKind::Return;
      Graph.addBlock(std::move(BadBlock));
      return true;
    }

    CFGBlock *Block0 = Graph.getBlock(0);
    if (Block0 == nullptr || Block0->Successors != std::vector<BlockId>({1})) {
      return false;
    }
    assert(Graph.getBlock(99) == nullptr);
    assert(Graph.getBlock(CopiedEdge) == nullptr);
    assert(Graph.getBlock(CopiedMerge) == nullptr);
    assert(Graph.dephicationVVars().size() == 1);
    assert(Graph.dephicationIncomings().size() == 1);

    Block0->Successors.clear();
    Block0->Terminator = TerminatorKind::Return;
    return true;
  }
};
class GotoRegionTester : public GotoStructurer {
public:
  using GotoStructurer::structureRegion;
};
CFGBlock block(BlockId Id, std::vector<BlockId> Successors) {
  CFGBlock Block;
  Block.Id = Id;
  Block.Successors = std::move(Successors);
  Block.Terminator = Block.Successors.empty() ? TerminatorKind::Return
                                              : TerminatorKind::Fallthrough;
  return Block;
}
CFGBlock branchBlock(BlockId Id, std::vector<BlockId> Successors) {
  CFGBlock Block = block(Id, std::move(Successors));
  Block.Terminator = TerminatorKind::Branch;
  return Block;
}
CFGBlock copiedBlock(BlockId Id, BlockId Source, std::vector<BlockId> Successors) {
  CFGBlock Block = block(Id, std::move(Successors));
  Block.Origin = CFGBlockOrigin::Copied;
  Block.SourceBlock = Source;
  Block.CopiedFromBlock = Source;
  Block.BodyBlock = Source;
  Block.CopyKind = CFGBlockCopyKind::RegionCopy;
  Block.CreatedBy = CFGBlockCreator::SAILRDeoptimization;
  return Block;
}
CFGBlock switchBlock(BlockId Id, std::vector<BlockId> Successors) {
  CFGBlock Block = block(Id, std::move(Successors));
  Block.Terminator = TerminatorKind::Switch;
  if (Block.Successors.size() > 1) {
    for (BlockId Target : std::vector<BlockId>(Block.Successors.begin() + 1,
                                               Block.Successors.end())) {
      Block.Cases.push_back({{}, Target});
    }
  }
  return Block;
}
bool hasSinglePayload(const std::vector<PayloadRef> &Refs, PayloadId Id) {
  return Refs.size() == 1 && Refs.front().Id == Id;
}
bool containsLineSubstring(const std::vector<std::string> &Lines,
                           llvm::StringRef Needle) {
  return std::find_if(Lines.begin(), Lines.end(), [&](const std::string &Line) {
           return Line.find(Needle.str()) != std::string::npos;
         }) != Lines.end();
}
namespace sol = notdec::backend::solidity;
sol::ExprPtr solIdentifier(std::string Name) {
  return std::make_shared<sol::Expression>(
      sol::Expression{sol::IdentifierExpr{std::move(Name)}});
}
sol::Statement solAssignment(std::string LHS, std::string RHS) {
  return sol::Statement{sol::ExpressionStatement{std::make_shared<sol::Expression>(
      sol::Expression{sol::AssignmentExpr{solIdentifier(std::move(LHS)), "=",
                                          solIdentifier(std::move(RHS))}})}};
}
std::vector<std::string> renderSolidityBodyLines(const sol::Block &Body) {
  sol::SourceUnit Unit;
  sol::Function Func;
  Func.Name = "rendered_test_body";
  Func.Body = Body;
  Unit.Items.push_back(std::move(Func));

  std::string Text;
  llvm::raw_string_ostream OS(Text);
  sol::Printer(OS).print(Unit);
  OS.flush();

  std::vector<std::string> Lines;
  llvm::StringRef Rest(Text);
  while (!Rest.empty()) {
    auto Split = Rest.split('\n');
    // Trim the printer's indentation so tests can compare against payload
    // text the way the previous string-based API exposed it.
    Lines.push_back(Split.first.trim().str());
    Rest = Split.second;
  }
  return Lines;
}
std::vector<std::string>
renderSolidityPayloadLines(const sol::BodyBuilder::Payload &Payload) {
  sol::Block Body;
  std::visit(
      [&](const auto &Node) {
        using T = std::decay_t<decltype(Node)>;
        if constexpr (std::is_same_v<T, sol::Statement>) {
          Body.Statements.push_back(Node);
        } else {
          Body.Statements.push_back(sol::Statement{sol::ExpressionStatement{
              std::make_shared<sol::Expression>(Node)}});
        }
      },
      Payload);
  return renderSolidityBodyLines(Body);
}
PayloadRef addStringPayload(std::vector<std::string> &Payloads,
                            std::string Text) {
  Payloads.push_back(std::move(Text));
  return PayloadRef{Payloads.size() - 1};
}
std::string testValueName(const llvm::Value &V, llvm::StringRef Fallback) {
  if (V.hasName()) {
    return V.getName().str();
  }
  return Fallback.str();
}
class StringPayloadProvider : public LLVMFunctionCFGBuilder::PayloadProvider {
public:
  explicit StringPayloadProvider(std::vector<std::string> &Payloads)
      : Payloads(Payloads) {}

  void collectStatements(const llvm::BasicBlock &BB,
                         std::vector<PayloadRef> &Out) override {
    (void)BB;
    (void)Out;
  }

  PayloadRef getCondition(const llvm::Value &V,
                          llvm::StringRef FallbackName) override {
    return addStringPayload(Payloads, testValueName(V, FallbackName));
  }

  PayloadRef getSwitchCase(const llvm::ConstantInt &V) override {
    return addStringPayload(Payloads, std::to_string(V.getZExtValue()));
  }

  PayloadRef getPhiAssignment(const llvm::PHINode &Phi,
                              const llvm::Value &IncomingValue,
                              llvm::StringRef PhiName,
                              llvm::StringRef IncomingName) override {
    (void)Phi;
    (void)IncomingValue;
    return addStringPayload(Payloads,
                            (PhiName + " = " + IncomingName + ";").str());
  }

private:
  std::vector<std::string> &Payloads;
};
llvm::Function *makeSharedPhiFunction(llvm::LLVMContext &Context,
                                      llvm::Module &Module) {
  llvm::Type *I1Ty = llvm::Type::getInt1Ty(Context);
  llvm::Type *I32Ty = llvm::Type::getInt32Ty(Context);
  auto *FnTy =
      llvm::FunctionType::get(I32Ty, {I1Ty, I32Ty, I32Ty, I32Ty, I32Ty},
                              /*isVarArg=*/false);
  auto *F = llvm::Function::Create(FnTy, llvm::GlobalValue::ExternalLinkage,
                                   "phi_merge", Module);
  auto ArgIt = F->arg_begin();
  llvm::Value *Cond = &*ArgIt++;
  Cond->setName("cond");
  llvm::Value *A = &*ArgIt++;
  A->setName("a");
  llvm::Value *B = &*ArgIt++;
  B->setName("b");
  llvm::Value *C = &*ArgIt++;
  C->setName("c");
  llvm::Value *D = &*ArgIt++;
  D->setName("d");

  llvm::BasicBlock *Entry = llvm::BasicBlock::Create(Context, "entry", F);
  llvm::BasicBlock *Then = llvm::BasicBlock::Create(Context, "then", F);
  llvm::BasicBlock *Else = llvm::BasicBlock::Create(Context, "else", F);
  llvm::BasicBlock *Merge = llvm::BasicBlock::Create(Context, "merge", F);

  llvm::IRBuilder<> Builder(Context);
  Builder.SetInsertPoint(Entry);
  Builder.CreateCondBr(Cond, Then, Else);

  Builder.SetInsertPoint(Then);
  Builder.CreateBr(Merge);

  Builder.SetInsertPoint(Else);
  Builder.CreateBr(Merge);

  Builder.SetInsertPoint(Merge);
  auto *Phi = Builder.CreatePHI(I32Ty, 2, "x");
  Phi->addIncoming(A, Then);
  Phi->addIncoming(B, Else);
  auto *Phi2 = Builder.CreatePHI(I32Ty, 2, "y");
  Phi2->addIncoming(C, Then);
  Phi2->addIncoming(D, Else);
  Builder.CreateRet(Phi);

  return F;
}
llvm::Function *makeSharedPhiSwitchFunction(llvm::LLVMContext &Context,
                                            llvm::Module &Module) {
  llvm::IntegerType *I32Ty = llvm::Type::getInt32Ty(Context);
  auto *FnTy = llvm::FunctionType::get(I32Ty, {I32Ty, I32Ty, I32Ty},
                                       /*isVarArg=*/false);
  auto *F = llvm::Function::Create(FnTy, llvm::GlobalValue::ExternalLinkage,
                                   "phi_switch", Module);
  auto ArgIt = F->arg_begin();
  llvm::Value *X = &*ArgIt++;
  X->setName("x");
  llvm::Value *A = &*ArgIt++;
  A->setName("a");
  llvm::Value *B = &*ArgIt++;
  B->setName("b");

  llvm::BasicBlock *Entry = llvm::BasicBlock::Create(Context, "entry", F);
  llvm::BasicBlock *Case1 = llvm::BasicBlock::Create(Context, "case1", F);
  llvm::BasicBlock *Case2 = llvm::BasicBlock::Create(Context, "case2", F);
  llvm::BasicBlock *Default = llvm::BasicBlock::Create(Context, "default", F);
  llvm::BasicBlock *Shared = llvm::BasicBlock::Create(Context, "shared", F);

  llvm::IRBuilder<> Builder(Context);
  Builder.SetInsertPoint(Entry);
  llvm::SwitchInst *Switch = Builder.CreateSwitch(X, Default, 2);
  Switch->addCase(llvm::ConstantInt::get(I32Ty, 1), Case1);
  Switch->addCase(llvm::ConstantInt::get(I32Ty, 2), Case2);

  Builder.SetInsertPoint(Case1);
  Builder.CreateBr(Shared);

  Builder.SetInsertPoint(Case2);
  Builder.CreateBr(Shared);

  Builder.SetInsertPoint(Default);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 0));

  Builder.SetInsertPoint(Shared);
  auto *Phi = Builder.CreatePHI(I32Ty, 2, "p");
  Phi->addIncoming(A, Case1);
  Phi->addIncoming(B, Case2);
  Builder.CreateRet(Phi);

  return F;
}
llvm::Function *makeSwitchCaseTerminalForkFunction(llvm::LLVMContext &Context,
                                                   llvm::Module &Module) {
  llvm::IntegerType *I32Ty = llvm::Type::getInt32Ty(Context);
  auto *FnTy = llvm::FunctionType::get(I32Ty, {I32Ty, I32Ty, I32Ty},
                                       /*isVarArg=*/false);
  auto *F = llvm::Function::Create(FnTy, llvm::GlobalValue::ExternalLinkage,
                                   "terminal_fork_switch", Module);
  auto ArgIt = F->arg_begin();
  llvm::Value *X = &*ArgIt++;
  X->setName("x");
  llvm::Value *A = &*ArgIt++;
  A->setName("a");
  llvm::Value *B = &*ArgIt++;
  B->setName("b");

  llvm::BasicBlock *Entry = llvm::BasicBlock::Create(Context, "entry", F);
  llvm::BasicBlock *Case1 = llvm::BasicBlock::Create(Context, "case1", F);
  llvm::BasicBlock *Case2 = llvm::BasicBlock::Create(Context, "case2", F);
  llvm::BasicBlock *Default = llvm::BasicBlock::Create(Context, "default", F);
  llvm::BasicBlock *Fork = llvm::BasicBlock::Create(Context, "fork", F);
  llvm::BasicBlock *Ret = llvm::BasicBlock::Create(Context, "ret", F);
  llvm::BasicBlock *Trap = llvm::BasicBlock::Create(Context, "trap", F);

  llvm::IRBuilder<> Builder(Context);
  Builder.SetInsertPoint(Entry);
  llvm::SwitchInst *Switch = Builder.CreateSwitch(X, Default, 2);
  Switch->addCase(llvm::ConstantInt::get(I32Ty, 1), Case1);
  Switch->addCase(llvm::ConstantInt::get(I32Ty, 2), Case2);

  Builder.SetInsertPoint(Case1);
  Builder.CreateBr(Fork);

  Builder.SetInsertPoint(Case2);
  Builder.CreateBr(Fork);

  Builder.SetInsertPoint(Default);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 0));

  Builder.SetInsertPoint(Fork);
  llvm::Value *Cond = Builder.CreateICmpEQ(A, B, "cond");
  Builder.CreateCondBr(Cond, Ret, Trap);

  Builder.SetInsertPoint(Ret);
  Builder.CreateRet(llvm::ConstantInt::get(I32Ty, 7));

  Builder.SetInsertPoint(Trap);
  Builder.CreateUnreachable();

  return F;
}
struct GuardTailTree {
  StructuredTree Tree;
  NodeId IfId = InvalidNodeId;
  NodeId ExitLabelId = InvalidNodeId;
  NodeId ExitBlockId = InvalidNodeId;
  NodeId ExitSeqId = InvalidNodeId;
};
GuardTailTree buildGuardTailTree(const std::vector<PayloadId> &ExitStatements) {
  GuardTailTree Built;
  StructuredTree &Tree = Built.Tree;

  StructuredNode Goto;
  Goto.Kind = StructuredNodeKind::Goto;
  Goto.Target = 1;
  NodeId GotoId = Tree.addNode(std::move(Goto));

  StructuredNode IfNode;
  IfNode.Kind = StructuredNodeKind::If;
  IfNode.Block = 0;
  IfNode.Then = GotoId;
  Built.IfId = Tree.addNode(std::move(IfNode));

  StructuredNode InnerBody;
  InnerBody.Kind = StructuredNodeKind::BasicBlock;
  InnerBody.Block = 2;
  NodeId InnerBodyId = Tree.addNode(std::move(InnerBody));

  StructuredNode InnerIf;
  InnerIf.Kind = StructuredNodeKind::If;
  InnerIf.Block = 2;
  InnerIf.Then = InnerBodyId;
  NodeId InnerIfId = Tree.addNode(std::move(InnerIf));

  StructuredNode TailLabel;
  TailLabel.Kind = StructuredNodeKind::Label;
  TailLabel.Block = 2;
  NodeId TailLabelId = Tree.addNode(std::move(TailLabel));

  StructuredNode TailSeq;
  TailSeq.Kind = StructuredNodeKind::Sequence;
  TailSeq.Children = {TailLabelId, InnerIfId};
  NodeId TailSeqId = Tree.addNode(std::move(TailSeq));

  StructuredNode ExitLabel;
  ExitLabel.Kind = StructuredNodeKind::Label;
  ExitLabel.Block = 1;
  Built.ExitLabelId = Tree.addNode(std::move(ExitLabel));

  StructuredNode ExitBlock;
  ExitBlock.Kind = StructuredNodeKind::BasicBlock;
  ExitBlock.Block = 1;
  for (PayloadId Id : ExitStatements) {
    ExitBlock.Statements.push_back({Id});
  }
  Built.ExitBlockId = Tree.addNode(std::move(ExitBlock));

  StructuredNode ExitSeq;
  ExitSeq.Kind = StructuredNodeKind::Sequence;
  ExitSeq.Children = {Built.ExitLabelId, Built.ExitBlockId};
  Built.ExitSeqId = Tree.addNode(std::move(ExitSeq));

  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;
  Root.Children = {Built.IfId, TailSeqId, Built.ExitSeqId};
  Tree.setRoot(Tree.addNode(std::move(Root)));
  return Built;
}
StructuredCFG buildGuardTailCfg(bool TerminalExit) {
  StructuredCFG Cfg;
  Cfg.addBlock(branchBlock(0, {1, 2}));
  if (TerminalExit) {
    CFGBlock Exit = block(1, {});
    Exit.Terminator = TerminatorKind::Return;
    Exit.Statements.push_back({61});
    Cfg.addBlock(std::move(Exit));
  } else {
    Cfg.addBlock(block(1, {2}));
  }
  Cfg.addBlock(block(2, {3}));
  CFGBlock Rest = block(3, {});
  Rest.Terminator = TerminatorKind::Return;
  Cfg.addBlock(std::move(Rest));
  return Cfg;
}

} // namespace
