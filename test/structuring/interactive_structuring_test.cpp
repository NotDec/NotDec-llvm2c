#include "notdec-backends/Structuring/InteractiveStructuring.h"

#include <chrono>
#include <cstdio>
#include <iostream>
#include <limits>
#include <map>
#include <optional>
#include <set>
#include <string>
#include <utility>
#include <vector>

using namespace notdec::backend::structuring;
using namespace notdec::backend::structuring::interactive;

namespace {

int Checks = 0;
int Failures = 0;

void check(bool Condition, const std::string &Message) {
  ++Checks;
  if (!Condition) {
    ++Failures;
    std::cerr << "[FAIL] " << Message << "\n";
  }
}

#define CHECK(Expr)                                                            \
  check(static_cast<bool>(Expr),                                               \
        std::string(#Expr) + " (line " + std::to_string(__LINE__) + ")")

CFGBlock makeBlock(BlockId Id, std::vector<BlockId> Successors,
                   TerminatorKind Terminator = TerminatorKind::Fallthrough,
                   bool HasStatements = true) {
  CFGBlock Block;
  Block.Id = Id;
  Block.Terminator = Terminator;
  Block.Successors = std::move(Successors);
  if (HasStatements) {
    Block.Statements.push_back(
        PayloadRef{static_cast<PayloadId>(Id) + 1000});
  }
  return Block;
}

CFGBlock makeBranchBlock(BlockId Id, std::vector<BlockId> Successors,
                         PayloadId ConditionPayload,
                         bool HasStatements = false) {
  CFGBlock Block = makeBlock(Id, std::move(Successors),
                             TerminatorKind::Branch, HasStatements);
  Block.Condition = PayloadRef{ConditionPayload};
  return Block;
}

RegionTree makeRootTree(const StructuredCFG &Cfg) {
  RegionTree Tree;
  Region Root;
  Root.Kind = RegionKind::Root;
  if (!Cfg.blocks().empty()) {
    Root.Head = Cfg.blocks().front().Id;
  }
  for (const CFGBlock &Block : Cfg.blocks()) {
    Root.Blocks.push_back(Block.Id);
  }
  RegionId RootId = Tree.addRegion(std::move(Root));
  Tree.setRoot(RootId);
  return Tree;
}

StructuredCFG makePrintFortuneCfg() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 5}, 20, false));
  Cfg.addBlock(makeBlock(1, {2}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(2, {4, 3}, 21, false));
  Cfg.addBlock(makeBlock(3, {0}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBlock(4, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeBlock(5, {9}, TerminatorKind::Fallthrough, true));
  // Empty return block so the root region is a closed whole function.
  Cfg.addBlock(makeBlock(9, {}, TerminatorKind::Return, false));
  return Cfg;
}

StructuredCFG makeGetFortuneLengthCfg() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBlock(0, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(1, {2, 6}, 10, false));
  Cfg.addBlock(makeBlock(2, {3}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(3, {6, 4}, 11, false));
  Cfg.addBlock(makeBlock(4, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBlock(6, {}, TerminatorKind::Return, true));
  return Cfg;
}

StructuredCFG makeFoldedLoopCfg() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBlock(0, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(1, {2, 4}, 10, false));
  Cfg.addBlock(makeBlock(2, {3}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBlock(3, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBlock(4, {}, TerminatorKind::Return, true));
  return Cfg;
}

RegionTree makeFoldedLoopTree(const StructuredCFG &Cfg) {
  RegionTree Tree;
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3, 4};
  RegionId RootId = Tree.addRegion(std::move(Root));

  Region Loop;
  Loop.Kind = RegionKind::NaturalLoop;
  Loop.Head = 1;
  Loop.Latch = 3;
  Loop.Follow = 4;
  Loop.Blocks = {1, 2, 3};
  Loop.Successors = {4};
  RegionId LoopId = Tree.addRegion(std::move(Loop));
  Tree.getRegion(RootId)->Children.push_back(LoopId);
  Tree.setRoot(RootId);
  return Tree;
}

// ---------------------------------------------------------------------------
// View extraction and rendering
// ---------------------------------------------------------------------------

void testRegionViewBasicAndCallbacks() {
  StructuredCFG Cfg = makeGetFortuneLengthCfg();
  RegionTree Tree = makeRootTree(Cfg);

  RegionViewCallbacks Callbacks;
  Callbacks.RenderBlockSummary = [](BlockId Id, const StructuredCFG &) {
    return "summary#" + std::to_string(Id);
  };
  Callbacks.RenderCondition = [](PayloadRef Payload, const StructuredCFG &) {
    return "expr#" + std::to_string(Payload.Id);
  };

  RegionView View =
      extractRegionView(Cfg, Tree, 0, 0, true, Callbacks);
  CHECK(View.Region == Tree.root());
  CHECK(View.Entry == BlockId{0});
  CHECK(View.EntrySourceBlock == BlockId{0});
  CHECK(!View.Exit.has_value());
  CHECK(View.RegionBlocks.size() == 6);
  CHECK(View.Nodes.size() == 6);
  CHECK(View.Conditions.size() == 2);
  CHECK(View.Switches.empty());
  CHECK(View.CondPayloads.at(0).Id == PayloadId{10});
  CHECK(View.CondSourceBlocks.at(0) == BlockId{1});
  CHECK(View.CondPayloads.at(1).Id == PayloadId{11});
  CHECK(View.CondSourceBlocks.at(1) == BlockId{3});
  CHECK(View.Conditions[0].Text == "expr#10");
  CHECK(View.Conditions[1].Text == "expr#11");
  CHECK(View.AllowedBlocks.count(0) == 1);
  CHECK(View.AllowedBlocks.count(6) == 1);
  CHECK(View.AllowedBlocks.count(99) == 0);
  CHECK(View.AllowedConds.count(0) == 1);
  CHECK(View.AllowedConds.count(1) == 1);
  CHECK(View.AllowedRegions.empty());
  CHECK(View.AllowedSwitches.empty());
  const RegionViewNode *EntryNode = View.findNode(0);
  CHECK(EntryNode != nullptr);
  if (EntryNode != nullptr) {
    CHECK(EntryNode->Summary == "summary#0");
    CHECK(EntryNode->HasStatements);
    CHECK(EntryNode->Terminator == TerminatorKind::Fallthrough);
  }
  const RegionViewNode *BranchNode = View.findNode(1);
  CHECK(BranchNode != nullptr);
  if (BranchNode != nullptr) {
    CHECK(BranchNode->Terminator == TerminatorKind::Branch);
    CHECK(BranchNode->Cond == 0);
    CHECK(!BranchNode->HasStatements);
    CHECK(BranchNode->Successors == (std::vector<BlockId>{2, 6}));
  }
  bool SawTrueEdge = false;
  bool SawFalseEdge = false;
  for (const RegionViewEdge &Edge : View.Edges) {
    if (Edge.From == BlockId{1} && Edge.To == BlockId{2}) {
      SawTrueEdge = Edge.Kind == RegionViewEdgeKind::TrueBranch &&
                    Edge.Label == "c0" && Edge.Condition == 0;
    }
    if (Edge.From == BlockId{1} && Edge.To == BlockId{6}) {
      SawFalseEdge = Edge.Kind == RegionViewEdgeKind::FalseBranch &&
                     Edge.Label == "!c0" && Edge.Condition == 0;
    }
  }
  CHECK(SawTrueEdge);
  CHECK(SawFalseEdge);
}

void testFoldCleanSubregionsAndExpandLevel() {
  StructuredCFG Cfg = makeFoldedLoopCfg();
  RegionTree Tree = makeFoldedLoopTree(Cfg);

  // Root view with target outside the loop folds the clean child region.
  RegionView Folded = extractRegionView(Cfg, Tree, 0, 0, true);
  CHECK(Folded.Region == Tree.root());
  CHECK(Folded.FoldedRegions.size() == 1);
  CHECK(Folded.FoldedRegions[0] == RegionId{1});
  CHECK(Folded.AllowedRegions.count(1) == 1);
  CHECK(Folded.AllowedBlocks.count(0) == 1);
  CHECK(Folded.AllowedBlocks.count(4) == 1);
  CHECK(Folded.AllowedBlocks.count(1) == 0);
  CHECK(Folded.AllowedBlocks.count(2) == 0);
  CHECK(Folded.Nodes.size() == 3);
  const RegionViewNode *FoldedNode = Folded.findFoldedNode(1);
  CHECK(FoldedNode != nullptr);
  if (FoldedNode != nullptr) {
    CHECK(FoldedNode->Folded);
    CHECK(FoldedNode->Label == "R1");
    CHECK(FoldedNode->HasStatements);
    CHECK(FoldedNode->Terminator == TerminatorKind::Fallthrough);
    CHECK(FoldedNode->Successors == (std::vector<BlockId>{4}));
  }
  bool SawIntoFolded = false;
  bool SawOutOfFolded = false;
  for (const RegionViewEdge &Edge : Folded.Edges) {
    if (FoldedNode != nullptr && Edge.From == BlockId{0} &&
        Edge.To == FoldedNode->Id) {
      SawIntoFolded = true;
    }
    if (FoldedNode != nullptr && Edge.From == FoldedNode->Id &&
        Edge.To == BlockId{4}) {
      SawOutOfFolded = true;
    }
  }
  CHECK(SawIntoFolded);
  CHECK(SawOutOfFolded);

  // Disabling folding keeps every original block visible.
  RegionView Unfolded = extractRegionView(Cfg, Tree, 0, 0, false);
  CHECK(Unfolded.FoldedRegions.empty());
  CHECK(Unfolded.AllowedRegions.empty());
  CHECK(Unfolded.Nodes.size() == 5);
  CHECK(Unfolded.AllowedBlocks.count(1) == 1);
  CHECK(Unfolded.AllowedBlocks.count(2) == 1);
  CHECK(Unfolded.AllowedBlocks.count(3) == 1);

  // A clean-region callback can veto folding.
  RegionViewCallbacks Veto;
  Veto.IsCleanRegion = [](RegionId, const Region &, const StructuredCFG &) {
    return false;
  };
  RegionView Vetoed = extractRegionView(Cfg, Tree, 0, 0, true, Veto);
  CHECK(Vetoed.FoldedRegions.empty());
  CHECK(Vetoed.Nodes.size() == 5);

  // Selecting a block inside the child region picks the child region first.
  RegionView Child = extractRegionView(Cfg, Tree, 2, 0, true);
  CHECK(Child.Region == RegionId{1});
  CHECK(Child.Exit.has_value());
  CHECK(*Child.Exit == BlockId{4});
  CHECK(Child.Entry == BlockId{1});
  CHECK(Child.Nodes.size() == 3);
  CHECK(Child.FoldedRegions.empty());

  // ExpandLevel walks up to the root; the target path region is not folded.
  RegionView Expanded = extractRegionView(Cfg, Tree, 2, 1, true);
  CHECK(Expanded.Region == Tree.root());
  CHECK(!Expanded.Exit.has_value());
  CHECK(Expanded.Entry == BlockId{0});
  CHECK(Expanded.FoldedRegions.empty());
  CHECK(Expanded.Nodes.size() == 5);
  CHECK(Expanded.AllowedBlocks.count(1) == 1);
  CHECK(Expanded.AllowedBlocks.count(2) == 1);

  // Explicit RegionId extraction matches block extraction.
  RegionView ByRegion = extractRegionViewForRegion(Cfg, Tree, 1, 0, true);
  CHECK(ByRegion.Region == RegionId{1});
  CHECK(*ByRegion.Exit == BlockId{4});
  RegionView ByIdAlias = extractRegionViewById(Cfg, Tree, 1, 0, true);
  CHECK(ByIdAlias.Region == RegionId{1});
}

void testMermaidAndDotFormatting() {
  StructuredCFG Cfg = makeFoldedLoopCfg();
  RegionTree Tree = makeFoldedLoopTree(Cfg);
  RegionView Folded = extractRegionView(Cfg, Tree, 0, 0, true);

  const std::string Mermaid = formatRegionViewMermaid(Folded);
  CHECK(Mermaid.find("flowchart TD") != std::string::npos);
  CHECK(Mermaid.find("B0") != std::string::npos);
  CHECK(Mermaid.find("R1") != std::string::npos);
  CHECK(Mermaid.find("B4") != std::string::npos);
  CHECK(Mermaid.find("### Blocks") != std::string::npos);
  CHECK(Mermaid.find("### Conditions") != std::string::npos);
  CHECK(Mermaid.find("B1") == std::string::npos);

  const std::string Dot = formatRegionViewDot(Folded);
  CHECK(Dot.find("digraph RegionView") != std::string::npos);
  CHECK(Dot.find("R1") != std::string::npos);
  CHECK(Dot.find("B0") != std::string::npos);
  CHECK(Dot.find("->") != std::string::npos);
  CHECK(Dot.find("B1") == std::string::npos);

  // A view with visible conditions includes the condition table and labels.
  StructuredCFG BranchCfg = makeGetFortuneLengthCfg();
  RegionTree BranchTree = makeRootTree(BranchCfg);
  RegionView BranchView =
      extractRegionView(BranchCfg, BranchTree, 0, 0, true);
  const std::string BranchMermaid = formatRegionViewMermaid(BranchView);
  CHECK(BranchMermaid.find("c0") != std::string::npos);
  CHECK(BranchMermaid.find("payload#10") != std::string::npos);
  CHECK(BranchMermaid.find("c1") != std::string::npos);
  CHECK(BranchMermaid.find("payload#11") != std::string::npos);
  const std::string BranchDot = formatRegionViewDot(BranchView);
  CHECK(BranchDot.find("c0") != std::string::npos);
  CHECK(BranchDot.find("!c0") != std::string::npos);

  // Local region view renders the exit node.
  RegionView Child = extractRegionView(Cfg, Tree, 2, 0, true);
  const std::string ChildMermaid = formatRegionViewMermaid(Child);
  CHECK(ChildMermaid.find("Exit B4") != std::string::npos);
  CHECK(ChildMermaid.find("Exit: B4") != std::string::npos);
  const std::string ChildDot = formatRegionViewDot(Child);
  CHECK(ChildDot.find("Exit") != std::string::npos);
  CHECK(ChildDot.find("doublecircle") != std::string::npos);
}

// ---------------------------------------------------------------------------
// End-to-end verification
// ---------------------------------------------------------------------------

void testVerifyPrintFortune() {
  StructuredCFG Cfg = makePrintFortuneCfg();
  RegionTree Tree = makeRootTree(Cfg);
  RegionView View = extractRegionView(Cfg, Tree, 0, 0, true);

  const std::string Skeleton = "while (c0) {\n"
                               "  B1;\n"
                               "  if (c1) {\n"
                               "    B4;\n"
                               "    return;\n"
                               "  }\n"
                               "  B3;\n"
                               "}\n"
                               "B5;\n";
  RegionCheckResult Result =
      verifyRegionSkeleton(Cfg, View, Skeleton);
  CHECK(Result.Ok);
  CHECK(Result.ParseDiagnostics.empty());
  CHECK(Result.Verify.Equivalent);
  CHECK(Result.Verify.Error.empty());
  CHECK(!Result.Verify.Witness.has_value());
  CHECK(Result.Program.Statements.size() == 2);
  CHECK(Result.Metrics.GotoCount == 0);
  CHECK(Result.Metrics.LabelCount == 0);
  CHECK(Result.Metrics.BlockCopies == 4);
  CHECK(Result.Metrics.MaxNestingDepth == 2);
  CHECK(Result.Metrics.IndicatorCount == 0);
  CHECK(Result.IndicatorNames.empty());
}

void testVerifyGetFortuneLength() {
  StructuredCFG Cfg = makeGetFortuneLengthCfg();
  RegionTree Tree = makeRootTree(Cfg);
  RegionView View = extractRegionView(Cfg, Tree, 0, 0, true);

  const std::string Skeleton = "B0;\n"
                               "while (c0) {\n"
                               "  B2;\n"
                               "  if (c1) {\n"
                               "    break;\n"
                               "  }\n"
                               "  B4;\n"
                               "}\n"
                               "B6;\n"
                               "return;\n";
  RegionCheckResult Result =
      verifyRegionSkeleton(Cfg, View, Skeleton);
  CHECK(Result.Ok);
  CHECK(Result.ParseDiagnostics.empty());
  CHECK(Result.Verify.Equivalent);
  CHECK(Result.Verify.Error.empty());
  CHECK(Result.Metrics.GotoCount == 0);
  CHECK(Result.Metrics.LabelCount == 0);
  CHECK(Result.Metrics.BlockCopies == 4);
  CHECK(Result.Metrics.MaxNestingDepth == 2);
  CHECK(Result.Metrics.IndicatorCount == 0);

  // The same skeleton can be written in one-line form.
  RegionCheckResult Compact = verifyRegionSkeleton(
      Cfg, View, "B0; while (c0) { B2; if (c1) break; B4; } B6; return;");
  CHECK(Compact.Ok);
}

void testNodeSplittingBlockCopyAndMaxCopies() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 2}, 4, true));
  Cfg.addBlock(makeBlock(1, {3}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBlock(2, {3}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBlock(3, {}, TerminatorKind::Return, true));
  RegionTree Tree = makeRootTree(Cfg);
  RegionView View = extractRegionView(Cfg, Tree, 0, 0, true);
  CHECK(View.Conditions.size() == 1);
  CHECK(View.Conditions[0].Payload.Id == PayloadId{4});

  const std::string Skeleton = "B0;\n"
                               "if (c0) {\n"
                               "  B1;\n"
                               "  B3;\n"
                               "  return;\n"
                               "} else {\n"
                               "  B2;\n"
                               "  B3;\n"
                               "  return;\n"
                               "}\n";
  RegionCheckResult Result =
      verifyRegionSkeleton(Cfg, View, Skeleton, 2);
  CHECK(Result.Ok);
  CHECK(Result.Verify.Equivalent);
  CHECK(Result.Metrics.BlockCopies == 5);
  CHECK(Result.Metrics.GotoCount == 0);
  CHECK(Result.Metrics.LabelCount == 0);
  CHECK(Result.Metrics.MaxNestingDepth == 1);
  CHECK(Result.Metrics.BlockReferenceCounts.at(3) == 2);
  CHECK(Result.Metrics.BlockReferenceCounts.at(0) == 1);

  RegionCheckResult Limited =
      verifyRegionSkeleton(Cfg, View, Skeleton, 1);
  CHECK(!Limited.Ok);
  CHECK(!Limited.Verify.Equivalent);
  CHECK(!Limited.ParseDiagnostics.empty());
  if (!Limited.ParseDiagnostics.empty()) {
    CHECK(Limited.ParseDiagnostics.front().Message.find("MaxBlockCopies") !=
          std::string::npos);
  }
}

void testIrreducibleIndicatorElimination() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 2}, 1, false));
  Cfg.addBlock(makeBranchBlock(1, {2, 3}, 2, true));
  Cfg.addBlock(makeBranchBlock(2, {1, 3}, 3, true));
  Cfg.addBlock(makeBlock(3, {}, TerminatorKind::Return, true));
  RegionTree Tree = makeRootTree(Cfg);
  RegionView View = extractRegionView(Cfg, Tree, 0, 0, true);
  CHECK(View.Conditions.size() == 3);

  const std::string Skeleton =
      "int state = 0;\n"
      "while (state != 3) {\n"
      "  if (state == 0) {\n"
      "    if (c0) {\n"
      "      state = 1;\n"
      "    } else {\n"
      "      state = 2;\n"
      "    }\n"
      "  } else if (state == 1) {\n"
      "    B1;\n"
      "    if (c1) {\n"
      "      state = 2;\n"
      "    } else {\n"
      "      state = 3;\n"
      "    }\n"
      "  } else {\n"
      "    B2;\n"
      "    if (c2) {\n"
      "      state = 1;\n"
      "    } else {\n"
      "      state = 3;\n"
      "    }\n"
      "  }\n"
      "}\n"
      "B3;\n"
      "return;\n";
  RegionCheckResult Result =
      verifyRegionSkeleton(Cfg, View, Skeleton);
  CHECK(Result.Ok);
  CHECK(Result.ParseDiagnostics.empty());
  CHECK(Result.Verify.Equivalent);
  CHECK(Result.Verify.Error.empty());
  CHECK(Result.Metrics.GotoCount == 0);
  CHECK(Result.Metrics.LabelCount == 0);
  CHECK(Result.Metrics.IndicatorCount == 1);
  CHECK(Result.Metrics.MaxNestingDepth >= 3);
  CHECK(Result.IndicatorNames.size() == 1);
  if (!Result.IndicatorNames.empty()) {
    CHECK(Result.IndicatorNames.begin()->second == "state");
  }
}

void testIndicatorValuesOutOfIntRangeRejected() {
  StructuredCFG Cfg = makeGetFortuneLengthCfg();
  RegionTree Tree = makeRootTree(Cfg);
  RegionView View = extractRegionView(Cfg, Tree, 0, 0, true);

  const std::string DeclarationOverflow =
      "int state = 2147483648;\n"
      "B0;\n"
      "while (c0) {\n"
      "  B2;\n"
      "  if (c1) break;\n"
      "  B4;\n"
      "}\n"
      "B6;\n"
      "return;\n";
  RegionCheckResult Declaration =
      verifyRegionSkeleton(Cfg, View, DeclarationOverflow);
  CHECK(!Declaration.Ok);
  CHECK(!Declaration.Verify.Equivalent);
  CHECK(Declaration.Verify.Error.find("out of range") != std::string::npos);

  const std::string AssignmentOverflow =
      "int state = 0;\n"
      "state = 2147483648;\n"
      "B0;\n"
      "while (c0) {\n"
      "  B2;\n"
      "  if (c1) break;\n"
      "  B4;\n"
      "}\n"
      "B6;\n"
      "return;\n";
  RegionCheckResult Assignment =
      verifyRegionSkeleton(Cfg, View, AssignmentOverflow);
  CHECK(!Assignment.Ok);
  CHECK(!Assignment.Verify.Equivalent);
  CHECK(Assignment.Verify.Error.find("out of range") != std::string::npos);

  const std::string ComparisonOverflow =
      "int state = 0;\n"
      "B0;\n"
      "while (state == 2147483648) {\n"
      "  B2;\n"
      "  if (c1) break;\n"
      "  B4;\n"
      "}\n"
      "B6;\n"
      "return;\n";
  RegionCheckResult Comparison =
      verifyRegionSkeleton(Cfg, View, ComparisonOverflow);
  CHECK(!Comparison.Ok);
  CHECK(!Comparison.Verify.Equivalent);
  CHECK(Comparison.Verify.Error.find("out of range") != std::string::npos);
}

// ---------------------------------------------------------------------------
// Deliberately broken skeletons
// ---------------------------------------------------------------------------

void testWrongSkeletonMissingBlock() {
  StructuredCFG Cfg = makeGetFortuneLengthCfg();
  RegionTree Tree = makeRootTree(Cfg);
  RegionView View = extractRegionView(Cfg, Tree, 0, 0, true);

  const std::string Skeleton = "B0;\n"
                               "while (c0) {\n"
                               "  B2;\n"
                               "  if (c1) {\n"
                               "    break;\n"
                               "  }\n"
                               "}\n"
                               "B6;\n"
                               "return;\n";
  RegionCheckResult Result =
      verifyRegionSkeleton(Cfg, View, Skeleton);
  CHECK(!Result.Ok);
  CHECK(Result.ParseDiagnostics.empty());
  CHECK(!Result.Verify.Equivalent);
  CHECK(Result.Verify.Error.empty());
  CHECK(Result.Verify.Witness.has_value());
  if (Result.Verify.Witness.has_value()) {
    const std::string Text =
        formatCounterexample(View, *Result.Verify.Witness);
    CHECK(Text.find("B4") != std::string::npos);
    CHECK(Text.find("Counterexample") != std::string::npos);
    CHECK(Text.find("LHS action sequence") != std::string::npos);
  }
}

void testWrongSkeletonConditionInversionAndSkip() {
  StructuredCFG Cfg = makePrintFortuneCfg();
  RegionTree Tree = makeRootTree(Cfg);
  RegionView View = extractRegionView(Cfg, Tree, 0, 0, true);

  const std::string Inverted = "while (!c0) {\n"
                               "  B1;\n"
                               "  if (c1) {\n"
                               "    B4;\n"
                               "    return;\n"
                               "  }\n"
                               "  B3;\n"
                               "}\n"
                               "B5;\n";
  RegionCheckResult InvertedResult =
      verifyRegionSkeleton(Cfg, View, Inverted);
  CHECK(!InvertedResult.Ok);
  CHECK(!InvertedResult.Verify.Equivalent);
  CHECK(InvertedResult.Verify.Witness.has_value());
  if (InvertedResult.Verify.Witness.has_value()) {
    const std::string Text =
        formatCounterexample(View, *InvertedResult.Verify.Witness);
    CHECK(Text.find("c0") != std::string::npos);
    CHECK(Text.find("payload#20") != std::string::npos);
  }

  // Skips the side-effect block B1 on the loop path.
  const std::string Skipped = "while (c0) {\n"
                              "  if (c1) {\n"
                              "    B4;\n"
                              "    return;\n"
                              "  }\n"
                              "  B3;\n"
                              "}\n"
                              "B5;\n";
  RegionCheckResult SkippedResult =
      verifyRegionSkeleton(Cfg, View, Skipped);
  CHECK(!SkippedResult.Ok);
  CHECK(!SkippedResult.Verify.Equivalent);
  CHECK(SkippedResult.Verify.Witness.has_value());
  if (SkippedResult.Verify.Witness.has_value()) {
    const std::string Text =
        formatCounterexample(View, *SkippedResult.Verify.Witness);
    CHECK(Text.find("B1") != std::string::npos);
  }
}

void testWrongSkeletonLocalRegionReturn() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBlock(0, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(1, {2, 5}, 30, false));
  Cfg.addBlock(makeBlock(2, {5}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBlock(5, {}, TerminatorKind::Return, true));

  RegionTree Tree;
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 5};
  RegionId RootId = Tree.addRegion(std::move(Root));
  Region Child;
  Child.Kind = RegionKind::NaturalLoop;
  Child.Head = 1;
  Child.Latch = 2;
  Child.Follow = 5;
  Child.Blocks = {1, 2};
  Child.Successors = {5};
  RegionId ChildId = Tree.addRegion(std::move(Child));
  Tree.getRegion(RootId)->Children.push_back(ChildId);
  Tree.setRoot(RootId);

  RegionView View = extractRegionView(Cfg, Tree, 1, 0, true);
  CHECK(View.Region == ChildId);
  CHECK(View.Exit.has_value());
  CHECK(*View.Exit == BlockId{5});
  CHECK(View.Conditions.size() == 1);
  CHECK(View.Conditions[0].Payload.Id == PayloadId{30});

  RegionCheckResult Good =
      verifyRegionSkeleton(Cfg, View, "if (c0) { B2; }\n");
  CHECK(Good.Ok);
  CHECK(Good.Verify.Equivalent);

  RegionCheckResult Bad =
      verifyRegionSkeleton(Cfg, View, "if (c0) { B2; }\nreturn;\n");
  CHECK(!Bad.Ok);
  CHECK(!Bad.Verify.Equivalent);
  CHECK(Bad.Verify.Witness.has_value());
  if (Bad.Verify.Witness.has_value()) {
    const std::string Text = formatCounterexample(View, *Bad.Verify.Witness);
    CHECK(Text.find("return") != std::string::npos);
    CHECK(Text.find("region exit") != std::string::npos);
  }
}

void testWrongSkeletonOutOfRegionBlock() {
  StructuredCFG Cfg = makeGetFortuneLengthCfg();
  RegionTree Tree = makeRootTree(Cfg);
  RegionView View = extractRegionView(Cfg, Tree, 0, 0, true);

  RegionCheckResult Result =
      verifyRegionSkeleton(Cfg, View, "B99;\nB0;\nB6;\nreturn;\n");
  CHECK(!Result.Ok);
  CHECK(!Result.ParseDiagnostics.empty());
  if (!Result.ParseDiagnostics.empty()) {
    const skeleton::SkeletonDiagnostic &Diagnostic =
        Result.ParseDiagnostics.front();
    CHECK(Diagnostic.Message.find("block id 99") != std::string::npos);
    CHECK(Diagnostic.Message.find("not allowed") != std::string::npos);
  }
  CHECK(!Result.Verify.Equivalent);
  CHECK(!Result.Verify.Witness.has_value());
  CHECK(Result.Program.Statements.empty());
}

// ---------------------------------------------------------------------------
// Folded region verification
// ---------------------------------------------------------------------------

void testFoldedRegionRewriteAndVerify() {
  StructuredCFG Cfg = makeFoldedLoopCfg();
  RegionTree Tree = makeFoldedLoopTree(Cfg);
  RegionView View = extractRegionView(Cfg, Tree, 0, 0, true);
  CHECK(View.AllowedRegions.count(1) == 1);

  RegionCheckResult Good =
      verifyRegionSkeleton(Cfg, View, "B0;\nR1;\nB4;\nreturn;\n");
  CHECK(Good.Ok);
  CHECK(Good.Verify.Equivalent);
  CHECK(Good.Metrics.GotoCount == 0);
  CHECK(Good.Metrics.LabelCount == 0);
  CHECK(Good.Metrics.BlockCopies == 2);
  CHECK(Good.Metrics.RegionReferenceCount == 1);

  RegionCheckResult MissingR1 =
      verifyRegionSkeleton(Cfg, View, "B0;\nB4;\nreturn;\n");
  CHECK(!MissingR1.Ok);
  CHECK(!MissingR1.Verify.Equivalent);
  CHECK(MissingR1.Verify.Witness.has_value());
  if (MissingR1.Verify.Witness.has_value()) {
    const std::string Text =
        formatCounterexample(View, *MissingR1.Verify.Witness);
    CHECK(Text.find("R1") != std::string::npos);
  }

  // With folding disabled, R1 is outside the view's whitelist.
  RegionView Unfolded = extractRegionView(Cfg, Tree, 0, 0, false);
  RegionCheckResult NotAllowed =
      verifyRegionSkeleton(Cfg, Unfolded, "B0;\nR1;\nB4;\nreturn;\n");
  CHECK(!NotAllowed.Ok);
  CHECK(!NotAllowed.ParseDiagnostics.empty());
  if (!NotAllowed.ParseDiagnostics.empty()) {
    CHECK(NotAllowed.ParseDiagnostics.front().Message.find("region id 1") !=
          std::string::npos);
  }
}

// ---------------------------------------------------------------------------
// Switch region view and verification
// ---------------------------------------------------------------------------

void testSwitchRegionViewAndVerify() {
  StructuredCFG Cfg;
  CFGBlock SwitchBlock;
  SwitchBlock.Id = 0;
  SwitchBlock.Terminator = TerminatorKind::Switch;
  SwitchBlock.Condition = PayloadRef{50};
  SwitchBlock.Statements.push_back(PayloadRef{100});
  SwitchBlock.Successors = {3, 1, 2};
  SwitchBlock.Cases = {
      {PayloadRef{11}, 1},
      {PayloadRef{12}, 2},
  };
  Cfg.addBlock(std::move(SwitchBlock));
  Cfg.addBlock(makeBlock(1, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeBlock(2, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeBlock(3, {}, TerminatorKind::Return, true));
  RegionTree Tree = makeRootTree(Cfg);
  RegionView View = extractRegionView(Cfg, Tree, 0, 0, true);

  CHECK(View.Switches.size() == 1);
  CHECK(View.AllowedSwitches.count(0) == 1);
  if (!View.Switches.empty()) {
    const RegionViewSwitch &Switch = View.Switches[0];
    CHECK(Switch.Id == 0);
    CHECK(Switch.Payload.Id == PayloadId{50});
    CHECK(Switch.SourceBlock == BlockId{0});
    CHECK(Switch.Cases.size() == 2);
    CHECK(Switch.CasePayloads.count(11) == 1);
    CHECK(Switch.CasePayloads.count(12) == 1);
    if (Switch.CasePayloads.count(11) == 1) {
      CHECK(Switch.CasePayloads.at(11).Id == PayloadId{11});
    }
    CHECK(!View.SwitchCasePayloads.empty());
    CHECK(View.SwitchCasePayloads.count(Switch.Id) == 1);
    if (View.SwitchCasePayloads.count(Switch.Id) == 1) {
      const std::map<cfgkat::CaseKey, PayloadRef> &CasePayloads =
          View.SwitchCasePayloads.at(Switch.Id);
      CHECK(CasePayloads.size() == Switch.CasePayloads.size());
      for (const auto &Entry : Switch.CasePayloads) {
        CHECK(CasePayloads.count(Entry.first) == 1);
        if (CasePayloads.count(Entry.first) == 1) {
          CHECK(CasePayloads.at(Entry.first).Id == Entry.second.Id);
        }
      }
    }
  }
  bool SawDefault = false;
  bool SawCase11 = false;
  bool SawCase12 = false;
  for (const RegionViewEdge &Edge : View.Edges) {
    if (Edge.From == BlockId{0} && Edge.To == BlockId{3} &&
        Edge.Kind == RegionViewEdgeKind::SwitchDefault) {
      SawDefault = true;
    }
    if (Edge.From == BlockId{0} && Edge.To == BlockId{1} &&
        Edge.Kind == RegionViewEdgeKind::SwitchCase &&
        Edge.Case.has_value() && *Edge.Case == 11) {
      SawCase11 = true;
    }
    if (Edge.From == BlockId{0} && Edge.To == BlockId{2} &&
        Edge.Kind == RegionViewEdgeKind::SwitchCase &&
        Edge.Case.has_value() && *Edge.Case == 12) {
      SawCase12 = true;
    }
  }
  CHECK(SawDefault);
  CHECK(SawCase11);
  CHECK(SawCase12);

  const std::string Mermaid = formatRegionViewMermaid(View);
  CHECK(Mermaid.find("switch s0") != std::string::npos);
  CHECK(Mermaid.find("case 11") != std::string::npos);

  const std::string GoodSkeleton =
      "B0;\n"
      "switch (s0) {\n"
      "  case 11:\n"
      "    B1;\n"
      "    return;\n"
      "  case 12:\n"
      "    B2;\n"
      "    return;\n"
      "  default:\n"
      "    B3;\n"
      "    return;\n"
      "}\n";
  RegionCheckResult Good =
      verifyRegionSkeleton(Cfg, View, GoodSkeleton);
  CHECK(Good.Ok);
  CHECK(Good.Verify.Equivalent);
  CHECK(Good.Metrics.GotoCount == 0);
  CHECK(Good.Metrics.BlockCopies == 4);

  const std::string WrongCase =
      "B0;\n"
      "switch (s0) {\n"
      "  case 99:\n"
      "    B1;\n"
      "    return;\n"
      "  case 12:\n"
      "    B2;\n"
      "    return;\n"
      "  default:\n"
      "    B3;\n"
      "    return;\n"
      "}\n";
  RegionCheckResult Bad =
      verifyRegionSkeleton(Cfg, View, WrongCase);
  CHECK(!Bad.Ok);
  CHECK(!Bad.Verify.Equivalent);
  CHECK(Bad.Verify.Witness.has_value());
  if (Bad.Verify.Witness.has_value()) {
    const std::string Text = formatCounterexample(View, *Bad.Verify.Witness);
    CHECK(Text.find("s0") != std::string::npos);
    CHECK(Text.find("case 11") != std::string::npos);
  }
}

void testSwitchArmConditionalBreak() {
  StructuredCFG Cfg;
  CFGBlock SwitchBlock;
  SwitchBlock.Id = 0;
  SwitchBlock.Terminator = TerminatorKind::Switch;
  SwitchBlock.Condition = PayloadRef{50};
  SwitchBlock.Statements.push_back(PayloadRef{100});
  SwitchBlock.Successors = {3, 1};
  SwitchBlock.Cases = {
      {PayloadRef{11}, 1},
  };
  Cfg.addBlock(std::move(SwitchBlock));
  // c0 true exits the switch directly (break); false falls through B2.
  Cfg.addBlock(makeBranchBlock(1, {3, 2}, 20, false));
  Cfg.addBlock(makeBlock(2, {3}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBlock(3, {}, TerminatorKind::Return, true));
  RegionTree Tree = makeRootTree(Cfg);
  RegionView View = extractRegionView(Cfg, Tree, 0, 0, true);
  CHECK(View.AllowedSwitches.count(0) == 1);
  CHECK(View.AllowedConds.count(0) == 1);

  const std::string Good =
      "B0;\n"
      "switch (s0) {\n"
      "  case 11:\n"
      "    if (c0) break;\n"
      "    B2;\n"
      "    break;\n"
      "  default:\n"
      "    B3;\n"
      "    return;\n"
      "}\n"
      "B3;\n"
      "return;\n";
  RegionCheckResult GoodResult = verifyRegionSkeleton(Cfg, View, Good);
  CHECK(GoodResult.Ok);
  CHECK(GoodResult.ParseDiagnostics.empty());
  CHECK(GoodResult.Verify.Equivalent);
  CHECK(GoodResult.Verify.Error.empty());
  CHECK(!GoodResult.Verify.Witness.has_value());
  CHECK(GoodResult.Metrics.GotoCount == 0);
  CHECK(GoodResult.Metrics.LabelCount == 0);

  // Dropping the conditional break must be caught as non-equivalent.
  const std::string MissingConditionalBreak =
      "B0;\n"
      "switch (s0) {\n"
      "  case 11:\n"
      "    B2;\n"
      "    break;\n"
      "  default:\n"
      "    B3;\n"
      "    return;\n"
      "}\n"
      "B3;\n"
      "return;\n";
  RegionCheckResult BadResult =
      verifyRegionSkeleton(Cfg, View, MissingConditionalBreak);
  CHECK(!BadResult.Ok);
  CHECK(BadResult.ParseDiagnostics.empty());
  CHECK(!BadResult.Verify.Equivalent);
  CHECK(BadResult.Verify.Error.empty());
  CHECK(BadResult.Verify.Witness.has_value());
  if (BadResult.Verify.Witness.has_value()) {
    const std::string Text =
        formatCounterexample(View, *BadResult.Verify.Witness);
    CHECK(Text.find("B2") != std::string::npos);
  }
}

void testSwitchCaseValueIgnoresPayloadOffset() {
  auto BuildCfg = [](PayloadId Cond, PayloadId CaseA, PayloadId CaseB) {
    StructuredCFG Cfg;
    CFGBlock SwitchBlock;
    SwitchBlock.Id = 0;
    SwitchBlock.Terminator = TerminatorKind::Switch;
    SwitchBlock.Condition = PayloadRef{Cond};
    SwitchBlock.Statements.push_back(PayloadRef{Cond + 1});
    SwitchBlock.Successors = {3, 1, 2};
    SwitchBlock.Cases = {
        {PayloadRef{CaseA}, 1, std::int64_t{-1}},
        {PayloadRef{CaseB}, 2, std::numeric_limits<std::int64_t>::max()},
    };
    Cfg.addBlock(std::move(SwitchBlock));
    Cfg.addBlock(makeBlock(1, {}, TerminatorKind::Return, true));
    Cfg.addBlock(makeBlock(2, {}, TerminatorKind::Return, true));
    Cfg.addBlock(makeBlock(3, {}, TerminatorKind::Return, true));
    return Cfg;
  };

  StructuredCFG Low = BuildCfg(50, 11, 12);
  StructuredCFG High = BuildCfg(400, 300, 301);
  RegionTree LowTree = makeRootTree(Low);
  RegionTree HighTree = makeRootTree(High);
  RegionView LowView = extractRegionView(Low, LowTree, 0, 0, true);
  RegionView HighView = extractRegionView(High, HighTree, 0, 0, true);

  auto CheckView = [&](const RegionView &View, PayloadId CaseA, PayloadId CaseB) {
    CHECK(View.Switches.size() == 1);
    if (View.Switches.empty()) {
      return;
    }
    const RegionViewSwitch &Switch = View.Switches[0];
    CHECK(Switch.Cases.size() == 2);
    std::set<cfgkat::CaseKey> Keys;
    for (const RegionViewSwitchCase &Case : Switch.Cases) {
      Keys.insert(Case.Key);
      if (Case.Target == BlockId{1}) {
        CHECK(Case.Key == cfgkat::CaseKey{-1});
        CHECK(Case.Payload.Id == CaseA);
      } else if (Case.Target == BlockId{2}) {
        CHECK(Case.Key == std::numeric_limits<cfgkat::CaseKey>::max());
        CHECK(Case.Payload.Id == CaseB);
      }
    }
    CHECK(Keys.count(cfgkat::CaseKey{-1}) == 1);
    CHECK(Keys.count(std::numeric_limits<cfgkat::CaseKey>::max()) == 1);
    CHECK(View.SwitchCasePayloads.count(0) == 1);
    if (View.SwitchCasePayloads.count(0) == 1) {
      const auto &Payloads = View.SwitchCasePayloads.at(0);
      CHECK(Payloads.count(cfgkat::CaseKey{-1}) == 1);
      CHECK(Payloads.count(std::numeric_limits<cfgkat::CaseKey>::max()) == 1);
      if (Payloads.count(cfgkat::CaseKey{-1}) == 1) {
        CHECK(Payloads.at(cfgkat::CaseKey{-1}).Id == CaseA);
      }
      if (Payloads.count(std::numeric_limits<cfgkat::CaseKey>::max()) == 1) {
        CHECK(Payloads.at(std::numeric_limits<cfgkat::CaseKey>::max()).Id ==
              CaseB);
      }
    }
  };
  CheckView(LowView, 11, 12);
  CheckView(HighView, 300, 301);

  const std::string Mermaid = formatRegionViewMermaid(HighView);
  CHECK(Mermaid.find("case -1") != std::string::npos);

  const std::string Skeleton =
      "B0;\n"
      "switch (s0) {\n"
      "  case -1:\n"
      "    B1;\n"
      "    return;\n"
      "  case 9223372036854775807:\n"
      "    B2;\n"
      "    return;\n"
      "  default:\n"
      "    B3;\n"
      "    return;\n"
      "}\n";
  RegionCheckResult LowResult =
      verifyRegionSkeleton(Low, LowView, Skeleton);
  CHECK(LowResult.Ok);
  CHECK(LowResult.Verify.Equivalent);
  RegionCheckResult HighResult =
      verifyRegionSkeleton(High, HighView, Skeleton);
  CHECK(HighResult.Ok);
  CHECK(HighResult.Verify.Equivalent);
}

void testUnreachableViewAndSwitchTermination() {
  {
    StructuredCFG Cfg;
    Cfg.addBlock(makeBranchBlock(0, {1, 2}, 20, false));
    Cfg.addBlock(makeBlock(1, {}, TerminatorKind::Unreachable, true));
    Cfg.addBlock(makeBlock(2, {}, TerminatorKind::Return, true));
    RegionTree Tree = makeRootTree(Cfg);
    RegionView View = extractRegionView(Cfg, Tree, 0, 0, true);

    const std::string Good =
        "B0;\n"
        "if (c0) {\n"
        "  B1;\n"
        "  unreachable;\n"
        "} else {\n"
        "  B2;\n"
        "  return;\n"
        "}\n";
    RegionCheckResult GoodResult = verifyRegionSkeleton(Cfg, View, Good);
    CHECK(GoodResult.Ok);
    CHECK(GoodResult.ParseDiagnostics.empty());
    CHECK(GoodResult.Verify.Equivalent);

    const std::string WhileTrue =
        "B0;\n"
        "if (c0) {\n"
        "  B1;\n"
        "  while (1) {\n"
        "  }\n"
        "} else {\n"
        "  B2;\n"
        "  return;\n"
        "}\n";
    RegionCheckResult WhileResult =
        verifyRegionSkeleton(Cfg, View, WhileTrue);
    CHECK(WhileResult.ParseDiagnostics.empty());
    CHECK(!WhileResult.Ok);
    CHECK(!WhileResult.Verify.Equivalent);
    CHECK(WhileResult.Verify.Witness.has_value());

    const std::string ReturnInstead =
        "B0;\n"
        "if (c0) {\n"
        "  B1;\n"
        "  return;\n"
        "} else {\n"
        "  B2;\n"
        "  return;\n"
        "}\n";
    RegionCheckResult ReturnResult =
        verifyRegionSkeleton(Cfg, View, ReturnInstead);
    CHECK(ReturnResult.ParseDiagnostics.empty());
    CHECK(!ReturnResult.Ok);
    CHECK(!ReturnResult.Verify.Equivalent);
  }

  {
    StructuredCFG Cfg;
    CFGBlock SwitchBlock;
    SwitchBlock.Id = 0;
    SwitchBlock.Terminator = TerminatorKind::Switch;
    SwitchBlock.Condition = PayloadRef{50};
    SwitchBlock.Statements.push_back(PayloadRef{100});
    SwitchBlock.Successors = {3, 1, 2};
    SwitchBlock.Cases = {
        {PayloadRef{11}, 1, std::int64_t{10}},
        {PayloadRef{12}, 2, std::int64_t{11}},
    };
    Cfg.addBlock(std::move(SwitchBlock));
    Cfg.addBlock(makeBlock(1, {}, TerminatorKind::Unreachable, true));
    Cfg.addBlock(makeBlock(2, {}, TerminatorKind::Return, true));
    Cfg.addBlock(makeBlock(3, {}, TerminatorKind::Return, true));
    RegionTree Tree = makeRootTree(Cfg);
    RegionView View = extractRegionView(Cfg, Tree, 0, 0, true);

    const std::string UnreachableGroup =
        "B0;\n"
        "switch (s0) {\n"
        "  case 10:\n"
        "    B1;\n"
        "    unreachable;\n"
        "  case 11:\n"
        "    B2;\n"
        "    return;\n"
        "  default:\n"
        "    B3;\n"
        "    return;\n"
        "}\n";
    RegionCheckResult GoodResult =
        verifyRegionSkeleton(Cfg, View, UnreachableGroup);
    CHECK(GoodResult.Ok);
    CHECK(GoodResult.ParseDiagnostics.empty());
    CHECK(GoodResult.Verify.Equivalent);

    const std::string MissingBreakGroup =
        "B0;\n"
        "switch (s0) {\n"
        "  case 10:\n"
        "    B1;\n"
        "  case 11:\n"
        "    B2;\n"
        "    return;\n"
        "  default:\n"
        "    B3;\n"
        "    return;\n"
        "}\n";
    RegionCheckResult MissingResult =
        verifyRegionSkeleton(Cfg, View, MissingBreakGroup);
    CHECK(!MissingResult.Ok);
    CHECK(!MissingResult.ParseDiagnostics.empty());
    if (!MissingResult.ParseDiagnostics.empty()) {
      CHECK(MissingResult.ParseDiagnostics.front().Message.find(
                "non-final switch group must end with") != std::string::npos);
    }
  }

  {
    // A target block that loops to itself renders as while (1) { B1; } with
    // no break. It must terminate a non-final switch group without break.
    StructuredCFG Cfg;
    CFGBlock SwitchBlock;
    SwitchBlock.Id = 0;
    SwitchBlock.Terminator = TerminatorKind::Switch;
    SwitchBlock.Condition = PayloadRef{50};
    SwitchBlock.Statements.push_back(PayloadRef{100});
    SwitchBlock.Successors = {3, 1, 2};
    SwitchBlock.Cases = {
        {PayloadRef{11}, 1, std::int64_t{10}},
        {PayloadRef{12}, 2, std::int64_t{11}},
    };
    Cfg.addBlock(std::move(SwitchBlock));
    Cfg.addBlock(makeBlock(1, {1}, TerminatorKind::Fallthrough, true));
    Cfg.addBlock(makeBlock(2, {}, TerminatorKind::Return, true));
    Cfg.addBlock(makeBlock(3, {}, TerminatorKind::Return, true));
    RegionTree Tree = makeRootTree(Cfg);
    RegionView View = extractRegionView(Cfg, Tree, 0, 0, true);

    const std::string InfiniteLoopGroup =
        "B0;\n"
        "switch (s0) {\n"
        "  case 10:\n"
        "    while (1) {\n"
        "      B1;\n"
        "    }\n"
        "  case 11:\n"
        "    B2;\n"
        "    return;\n"
        "  default:\n"
        "    B3;\n"
        "    return;\n"
        "}\n";
    RegionCheckResult LoopResult =
        verifyRegionSkeleton(Cfg, View, InfiniteLoopGroup);
    CHECK(LoopResult.ParseDiagnostics.empty());
    CHECK(LoopResult.Ok);
    CHECK(LoopResult.Verify.Equivalent);
  }
}

void testForwardGotoAcrossReturnAndBranchMerge() {
  {
    StructuredCFG Cfg;
    Cfg.addBlock(makeBranchBlock(1, {0, 2}, 10, false));
    Cfg.addBlock(makeBlock(0, {}, TerminatorKind::Return, true));
    Cfg.addBlock(makeBlock(2, {}, TerminatorKind::Return, false));
    RegionTree Tree = makeRootTree(Cfg);
    RegionView View = extractRegionView(Cfg, Tree, 1, 0, true);
    CHECK(View.Entry == BlockId{1});

    const std::string Skeleton =
        "if (c0) goto L;\n"
        "return;\n"
        "L: B0;\n"
        "return;\n";
    RegionCheckResult Result = verifyRegionSkeleton(Cfg, View, Skeleton);
    CHECK(Result.Ok);
    CHECK(Result.ParseDiagnostics.empty());
    CHECK(Result.Verify.Equivalent);
    CHECK(Result.Verify.Error.empty());
    CHECK(Result.Metrics.GotoCount == 1);
    CHECK(Result.Metrics.LabelCount == 1);
  }

  {
    StructuredCFG Cfg;
    Cfg.addBlock(makeBlock(1, {0}, TerminatorKind::Fallthrough, false));
    Cfg.addBlock(makeBlock(0, {}, TerminatorKind::Return, true));
    RegionTree Tree = makeRootTree(Cfg);
    RegionView View = extractRegionView(Cfg, Tree, 1, 0, true);

    const std::string Skeleton =
        "goto L;\n"
        "L: B0;\n"
        "return;\n";
    RegionCheckResult Result = verifyRegionSkeleton(Cfg, View, Skeleton);
    CHECK(Result.Ok);
    CHECK(Result.ParseDiagnostics.empty());
    CHECK(Result.Verify.Equivalent);
    CHECK(Result.Verify.Error.empty());
    CHECK(Result.Metrics.GotoCount == 1);
    CHECK(Result.Metrics.LabelCount == 1);
  }

  {
    StructuredCFG Cfg;
    Cfg.addBlock(makeBranchBlock(1, {2, 3}, 10, false));
    Cfg.addBlock(makeBlock(2, {0}, TerminatorKind::Fallthrough, false));
    Cfg.addBlock(makeBlock(3, {0}, TerminatorKind::Fallthrough, false));
    Cfg.addBlock(makeBlock(0, {}, TerminatorKind::Return, true));
    RegionTree Tree = makeRootTree(Cfg);
    RegionView View = extractRegionView(Cfg, Tree, 1, 0, true);

    const std::string Skeleton =
        "if (c0) goto L;\n"
        "goto L;\n"
        "L: B0;\n"
        "return;\n";
    RegionCheckResult Result = verifyRegionSkeleton(Cfg, View, Skeleton);
    CHECK(Result.Ok);
    CHECK(Result.ParseDiagnostics.empty());
    CHECK(Result.Verify.Equivalent);
    CHECK(Result.Verify.Error.empty());
    CHECK(Result.Metrics.GotoCount == 2);
    CHECK(Result.Metrics.LabelCount == 1);
  }
}

void testFoldSubregionWithReturnNotFolded() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBlock(0, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(1, {2, 1}, 10, false));
  Cfg.addBlock(makeBlock(2, {}, TerminatorKind::Return, true));

  RegionTree Tree;
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2};
  RegionId RootId = Tree.addRegion(std::move(Root));
  Region Child;
  Child.Kind = RegionKind::NaturalLoop;
  Child.Head = 1;
  Child.Latch = 1;
  Child.Blocks = {1, 2};
  RegionId ChildId = Tree.addRegion(std::move(Child));
  Tree.getRegion(RootId)->Children.push_back(ChildId);
  Tree.setRoot(RootId);

  RegionView View = extractRegionView(Cfg, Tree, 0, 0, true);
  CHECK(View.FoldedRegions.empty());
  CHECK(View.AllowedRegions.empty());
  CHECK(View.AllowedBlocks.count(1) == 1);
  CHECK(View.AllowedBlocks.count(2) == 1);
  CHECK(View.Nodes.size() == 3);
  CHECK(View.findFoldedNode(ChildId) == nullptr);
  const RegionViewNode *ReturnNode = View.findNode(2);
  CHECK(ReturnNode != nullptr);
  if (ReturnNode != nullptr) {
    CHECK(ReturnNode->Terminator == TerminatorKind::Return);
  }
}

void testCounterexampleExplanationFoldedAction() {
  StructuredCFG Cfg = makeFoldedLoopCfg();
  RegionTree Tree = makeFoldedLoopTree(Cfg);
  RegionView View = extractRegionView(Cfg, Tree, 0, 0, true);
  CHECK(View.FoldedRegions.size() == 1);

  cfgkat::Counterexample Witness;
  const std::string RawAction =
      std::to_string(foldedRegionActionId(RegionId{1}));
  Witness.Explanation = "lhs executes action " + RawAction +
                        " while rhs reaches region exit";
  const std::string Text = formatCounterexample(View, Witness);
  const std::size_t Newline = Text.find('\n');
  const std::string FirstLine =
      Newline == std::string::npos ? Text : Text.substr(0, Newline);
  CHECK(FirstLine.find("action R1") != std::string::npos);
  CHECK(FirstLine.find("action " + RawAction) == std::string::npos);
}

void testFoldCleanInspectApplyRegionStrategy() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 3}, 10, true));
  Cfg.addBlock(makeBranchBlock(1, {2, 3}, 11, false));
  Cfg.addBlock(makeBlock(2, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBlock(3, {}, TerminatorKind::Return, true));

  RegionTree Tree;
  Region Root;
  Root.Kind = RegionKind::Root;
  Root.Head = 0;
  Root.Blocks = {0, 1, 2, 3};
  RegionId RootId = Tree.addRegion(std::move(Root));
  Region Loop;
  Loop.Kind = RegionKind::NaturalLoop;
  Loop.Head = 1;
  Loop.Latch = 2;
  Loop.Follow = 3;
  Loop.Blocks = {1, 2};
  Loop.Successors = {3};
  RegionId LoopId = Tree.addRegion(std::move(Loop));
  Tree.getRegion(RootId)->Children.push_back(LoopId);
  Tree.setRoot(RootId);

  // The root view folds the clean child loop whose head is an entry branch
  // block inside R1, even though the parent branch block B0 is outside R1.
  RegionView RootView =
      extractRegionViewForRegion(Cfg, Tree, RootId, 0, true);
  CHECK(RootView.FoldedRegions.size() == 1);
  CHECK(RootView.FoldedRegions.size() == 1 &&
        RootView.FoldedRegions[0] == LoopId);
  CHECK(RootView.AllowedRegions.count(LoopId) == 1);
  CHECK(RootView.AllowedBlocks.count(0) == 1);
  CHECK(RootView.AllowedBlocks.count(3) == 1);
  CHECK(RootView.AllowedBlocks.count(1) == 0);
  CHECK(RootView.AllowedBlocks.count(2) == 0);

  RegionCheckResult Outer = verifyRegionSkeleton(
      Cfg, RootView, "B0;\nif (c0) {\n  R1;\n}\nB3;\nreturn;\n");
  CHECK(Outer.Ok);
  CHECK(Outer.Verify.Equivalent);
  CHECK(Outer.Metrics.GotoCount == 0);
  CHECK(Outer.Metrics.RegionReferenceCount == 1);

  // Simulate the CBackend inspect/apply path: a target-block extraction is
  // rebuilt with extractRegionViewForRegion so both paths fold the same
  // regions, including when --cfg-block points inside the folded child and
  // --cfg-expand-level selects the parent region.
  RegionView TargetView = extractRegionView(Cfg, Tree, 0, 0, true);
  RegionView RebuiltView = extractRegionViewForRegion(
      Cfg, Tree, TargetView.Region, 0, true);
  CHECK(RebuiltView.Region == RootView.Region);
  CHECK(RebuiltView.FoldedRegions == RootView.FoldedRegions);
  CHECK(RebuiltView.AllowedRegions == RootView.AllowedRegions);
  CHECK(RebuiltView.AllowedBlocks == RootView.AllowedBlocks);
  CHECK(RebuiltView.Nodes.size() == RootView.Nodes.size());

  RegionView Expanded = extractRegionView(Cfg, Tree, 1, 1, true);
  CHECK(Expanded.Region == RootId);
  // The target-path exemption keeps the target block out of a folded child
  // during the first pass; the region-based rebuild used by inspect/apply must
  // fold R1 exactly like the driver's override view.
  RegionView ExpandedRebuilt = extractRegionViewForRegion(
      Cfg, Tree, Expanded.Region, 0, true);
  CHECK(ExpandedRebuilt.Region == RootView.Region);
  CHECK(ExpandedRebuilt.FoldedRegions == RootView.FoldedRegions);
  CHECK(ExpandedRebuilt.AllowedRegions == RootView.AllowedRegions);
  CHECK(ExpandedRebuilt.AllowedBlocks == RootView.AllowedBlocks);
  CHECK(verifyRegionSkeleton(
            Cfg, ExpandedRebuilt,
            "B0;\nif (c0) {\n  R1;\n}\nB3;\nreturn;\n")
            .Ok);

  // Selecting the child region itself keeps its entry branch block visible
  // and does not fold the region away.
  RegionView ChildView = extractRegionView(Cfg, Tree, 1, 0, true);
  CHECK(ChildView.Region == LoopId);
  CHECK(ChildView.FoldedRegions.empty());
  CHECK(ChildView.AllowedBlocks.count(1) == 1);
  CHECK(ChildView.AllowedBlocks.count(2) == 1);
  CHECK(ChildView.Conditions.size() == 1);
  CHECK(ChildView.Conditions[0].SourceBlock == BlockId{1});

  // Disabling folding keeps the child blocks visible in both strategies.
  RegionView Unfolded = extractRegionViewForRegion(Cfg, Tree, RootId, 0,
                                                   false);
  CHECK(Unfolded.FoldedRegions.empty());
  CHECK(Unfolded.AllowedRegions.empty());
  CHECK(Unfolded.AllowedBlocks.count(1) == 1);
  CHECK(Unfolded.AllowedBlocks.count(2) == 1);
  CHECK(!verifyRegionSkeleton(Cfg, Unfolded,
                              "B0;\nif (c0) {\n  R1;\n}\nB3;\nreturn;\n")
             .Ok);
}

void testSkeletonTreeControlBlockResolution() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 2}, 10, true));
  Cfg.addBlock(makeBlock(1, {2}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBlock(2, {}, TerminatorKind::Return, true));

  const std::string Source =
      "if (!c0) {\n"
      "  B1;\n"
      "}\n"
      "int state = 0;\n"
      "if (state == 1) {\n"
      "  B1;\n"
      "}\n"
      "if (c0 && c0) {\n"
      "  B1;\n"
      "}\n"
      "switch (s0) {\n"
      "  case 0:\n"
      "    B2;\n"
      "    break;\n"
      "  default:\n"
      "    B2;\n"
      "    break;\n"
      "}\n";
  skeleton::SkeletonParseResult Parsed = skeleton::parseSkeleton(Source);
  CHECK(Parsed.ok());

  skeleton::StructuredTreeBuildOptions Options;
  Options.ResolveCondBlock = [](skeleton::CondId Id) -> BlockId {
    return Id == 0 ? BlockId{0} : InvalidBlockId;
  };
  Options.ResolveSwitchBlock = [](skeleton::SwitchId Id) -> BlockId {
    return Id == 0 ? BlockId{2} : InvalidBlockId;
  };
  skeleton::StructuredTreeBuildResult Result =
      skeleton::buildStructuredTree(Parsed.Program, Cfg, Options);
  CHECK(Result.ok());
  const StructuredNode *Root = Result.Tree.getNode(Result.Root);
  CHECK(Root != nullptr);
  if (Root != nullptr) {
    CHECK(Root->Children.size() == 4);
    if (Root->Children.size() == 4) {
      const StructuredNode *NegatedIf =
          Result.Tree.getNode(Root->Children[0]);
      const StructuredNode *IndicatorIf =
          Result.Tree.getNode(Root->Children[1]);
      const StructuredNode *CompoundIf =
          Result.Tree.getNode(Root->Children[2]);
      const StructuredNode *SwitchNode =
          Result.Tree.getNode(Root->Children[3]);
      CHECK(NegatedIf != nullptr &&
            NegatedIf->Kind == StructuredNodeKind::If);
      CHECK(NegatedIf != nullptr && NegatedIf->Block == BlockId{0});
      CHECK(IndicatorIf != nullptr &&
            IndicatorIf->Kind == StructuredNodeKind::If);
      CHECK(IndicatorIf != nullptr &&
            IndicatorIf->Block == InvalidBlockId);
      CHECK(CompoundIf != nullptr &&
            CompoundIf->Kind == StructuredNodeKind::If);
      CHECK(CompoundIf != nullptr &&
            CompoundIf->Block == InvalidBlockId);
      CHECK(SwitchNode != nullptr &&
            SwitchNode->Kind == StructuredNodeKind::Switch);
      CHECK(SwitchNode != nullptr && SwitchNode->Block == BlockId{2});
    }
  }

  skeleton::StructuredTreeBuildResult DefaultResult =
      skeleton::buildStructuredTree(Parsed.Program, Cfg);
  CHECK(DefaultResult.ok());
  const StructuredNode *DefaultRoot =
      DefaultResult.Tree.getNode(DefaultResult.Root);
  CHECK(DefaultRoot != nullptr);
  if (DefaultRoot != nullptr && DefaultRoot->Children.size() == 4) {
    for (NodeId Child : DefaultRoot->Children) {
      const StructuredNode *Node =
          DefaultResult.Tree.getNode(Child);
      CHECK(Node != nullptr && Node->Block == InvalidBlockId);
    }
  }
}

// ---------------------------------------------------------------------------
// structuring.json config
// ---------------------------------------------------------------------------

void testStructuringConfigRoundTrip() {
  StructuringConfig Config;
  Config.Version = 1;
  StructuringOverride Override;
  Override.RegionEntry = 0;
  Override.RegionExit = 9;
  Override.Blocks = {0, 1, 2, 4};
  Override.Skeleton = "B0;\nwhile (c0) {\n  B2;\n  if (c1) break;\n  B4;\n}\n"
                      "B6;\nreturn;\n";
  Config.Functions["get_fortune_length"].Overrides.push_back(Override);

  const std::string Serialized = serializeStructuringConfig(Config);
  CHECK(Serialized.find("\"version\": 1") != std::string::npos);
  CHECK(Serialized.find("\"functions\"") != std::string::npos);
  CHECK(Serialized.find("\"get_fortune_length\"") != std::string::npos);
  CHECK(Serialized.find("\"region_entry\": 0") != std::string::npos);
  CHECK(Serialized.find("\"region_exit\": 9") != std::string::npos);
  CHECK(Serialized.find("\"blocks\"") != std::string::npos);
  CHECK(Serialized.find("\"skeleton\"") != std::string::npos);

  std::string Error = "stale";
  std::optional<StructuringConfig> Parsed =
      parseStructuringConfig(Serialized, &Error);
  CHECK(Parsed.has_value());
  CHECK(Error.empty());
  if (Parsed.has_value()) {
    CHECK(*Parsed == Config);
    CHECK(Parsed->Version == 1);
    CHECK(Parsed->Functions.size() == 1);
    CHECK(Parsed->Functions.at("get_fortune_length").Overrides.size() == 1);
    if (!Parsed->Functions.at("get_fortune_length").Overrides.empty()) {
      const StructuringOverride &RoundTripped =
          Parsed->Functions.at("get_fortune_length").Overrides[0];
      CHECK(RoundTripped.RegionEntry == BlockId{0});
      CHECK(RoundTripped.RegionExit == BlockId{9});
      CHECK(RoundTripped.Blocks == (std::vector<BlockId>{0, 1, 2, 4}));
      CHECK(RoundTripped.Skeleton == Override.Skeleton);
    }
  }

  const std::string ExampleJson = R"JSON({
    "version": 1,
    "functions": {
      "get_fortune_length": {
        "overrides": [
          {
            "region_entry": 0,
            "region_exit": 9,
            "blocks": [0, 1, 2, 4],
            "skeleton": "B0; while (c0) { B2; if (c1) break; B4; } B6; return;"
          }
        ]
      }
    }
  })JSON";
  Error.clear();
  std::optional<StructuringConfig> Example =
      parseStructuringConfig(ExampleJson, &Error);
  CHECK(Example.has_value());
  CHECK(Error.empty());
  if (Example.has_value()) {
    CHECK(Example->Functions.count("get_fortune_length") == 1);
    const StructuringFunctionConfig &Fn =
        Example->Functions.at("get_fortune_length");
    CHECK(Fn.Overrides.size() == 1);
    if (!Fn.Overrides.empty()) {
      CHECK(Fn.Overrides[0].RegionEntry == BlockId{0});
      CHECK(Fn.Overrides[0].RegionExit == BlockId{9});
      CHECK(Fn.Overrides[0].Blocks ==
            (std::vector<BlockId>{0, 1, 2, 4}));
      CHECK(Fn.Overrides[0].Skeleton.find("while (c0)") !=
            std::string::npos);
    }
  }

  // null region_exit is accepted and round-trips as InvalidBlockId.
  Error.clear();
  std::optional<StructuringConfig> NoExit = parseStructuringConfig(
      R"({"version":1,"functions":{"f":{"overrides":[{"region_entry":0,"region_exit":null,"blocks":[],"skeleton":""}]}}})",
      &Error);
  CHECK(NoExit.has_value());
  if (NoExit.has_value()) {
    CHECK(NoExit->Functions.at("f").Overrides[0].RegionExit ==
          InvalidBlockId);
    CHECK(NoExit->Functions.at("f").Overrides[0].Blocks.empty());
  }

  const std::string Path = "interactive-structuring-test-config.json";
  Error.clear();
  CHECK(saveStructuringConfigFile(Path, Config, &Error));
  CHECK(Error.empty());
  Error.clear();
  std::optional<StructuringConfig> Loaded =
      loadStructuringConfigFile(Path, &Error);
  CHECK(Loaded.has_value());
  CHECK(Error.empty());
  if (Loaded.has_value()) {
    CHECK(*Loaded == Config);
  }
  std::remove(Path.c_str());
}

void testStructuringConfigRejectsInvalidSchema() {
  std::string Error;
  std::optional<StructuringConfig> Parsed;

  Error.clear();
  Parsed = parseStructuringConfig("{", &Error);
  CHECK(!Parsed.has_value());
  CHECK(!Error.empty());

  Error.clear();
  Parsed = parseStructuringConfig(R"({"version":2,"functions":{}})", &Error);
  CHECK(!Parsed.has_value());
  CHECK(Error.find("version") != std::string::npos);

  Error.clear();
  Parsed = parseStructuringConfig(
      R"({"version":1,"functions":{},"bogus":true})", &Error);
  CHECK(!Parsed.has_value());
  CHECK(Error.find("unknown top-level key") != std::string::npos);
  CHECK(Error.find("bogus") != std::string::npos);

  Error.clear();
  Parsed = parseStructuringConfig(R"({"version":1,"functions":[]})", &Error);
  CHECK(!Parsed.has_value());
  CHECK(Error.find("functions") != std::string::npos);

  Error.clear();
  Parsed = parseStructuringConfig(
      R"({"version":1,"functions":{"f":{"overrides":{}}}})", &Error);
  CHECK(!Parsed.has_value());
  CHECK(Error.find("overrides") != std::string::npos);

  Error.clear();
  Parsed = parseStructuringConfig(
      R"({"version":1,"functions":{"f":{"overrides":[{"region_entry":0,"region_exit":1,"blocks":[0],"skeleton":7}]}}})",
      &Error);
  CHECK(!Parsed.has_value());
  CHECK(Error.find("skeleton") != std::string::npos);

  Error.clear();
  Parsed = parseStructuringConfig(
      R"({"version":1,"functions":{"f":{"overrides":[{"region_entry":-1,"region_exit":1,"blocks":[],"skeleton":""}]}}})",
      &Error);
  CHECK(!Parsed.has_value());
  CHECK(Error.find("region_entry") != std::string::npos);

  Error.clear();
  Parsed = parseStructuringConfig(
      R"({"version":1,"functions":{"f":{"overrides":[{"region_entry":4294967295,"region_exit":null,"blocks":[],"skeleton":""}]}}})",
      &Error);
  CHECK(!Parsed.has_value());
  CHECK(Error.find("region_entry") != std::string::npos);

  Error.clear();
  Parsed = parseStructuringConfig(
      R"({"version":1,"functions":{"f":{"overrides":[{"region_entry":0,"region_exit":1,"blocks":[0],"skeleton":"","extra":1}]}}})",
      &Error);
  CHECK(!Parsed.has_value());
  CHECK(Error.find("unknown key") != std::string::npos);

  Error.clear();
  Parsed = parseStructuringConfig(
      R"({"version":1,"functions":{"f":{"overrides":[{"region_entry":0,"region_exit":1,"blocks":[0],"skeleton":""}],"unknown":1}}})",
      &Error);
  CHECK(!Parsed.has_value());
  CHECK(Error.find("unknown key") != std::string::npos);

  // Missing file reports an error through the optional API.
  Error.clear();
  std::optional<StructuringConfig> Missing =
      loadStructuringConfigFile("interactive-structuring-test-missing.json",
                                &Error);
  CHECK(!Missing.has_value());
  CHECK(!Error.empty());
}

void testFoldCleanConfigRoundTrip() {
  StructuringConfig Config;
  Config.Version = 1;
  StructuringOverride Override;
  Override.RegionEntry = 0;
  Override.RegionExit = InvalidBlockId;
  Override.Blocks = {0, 1, 2};
  Override.FoldClean = false;
  Override.Skeleton = "B0;\nB2;\nreturn;\n";
  Config.Functions["fold_clean_fn"].Overrides.push_back(Override);

  const std::string Serialized = serializeStructuringConfig(Config);
  CHECK(Serialized.find("\"fold_clean\": false") != std::string::npos);
  std::string Error = "stale";
  std::optional<StructuringConfig> Parsed =
      parseStructuringConfig(Serialized, &Error);
  CHECK(Parsed.has_value());
  CHECK(Error.empty());
  if (Parsed.has_value()) {
    CHECK(*Parsed == Config);
    CHECK(!Parsed->Functions.at("fold_clean_fn")
               .Overrides.front()
               .FoldClean);
  }

  // The key is optional and defaults to true for older config files.
  Error.clear();
  std::optional<StructuringConfig> Defaulted = parseStructuringConfig(
      R"({"version":1,"functions":{"f":{"overrides":[{"region_entry":0,"region_exit":null,"blocks":[0],"skeleton":"B0;"}]}}})",
      &Error);
  CHECK(Defaulted.has_value());
  CHECK(Error.empty());
  if (Defaulted.has_value()) {
    CHECK(Defaulted->Functions.at("f").Overrides.front().FoldClean);
  }

  Error.clear();
  std::optional<StructuringConfig> ExplicitTrue = parseStructuringConfig(
      R"({"version":1,"functions":{"f":{"overrides":[{"region_entry":0,"region_exit":null,"blocks":[0],"fold_clean":true,"skeleton":"B0;"}]}}})",
      &Error);
  CHECK(ExplicitTrue.has_value());
  if (ExplicitTrue.has_value()) {
    CHECK(ExplicitTrue->Functions.at("f").Overrides.front().FoldClean);
  }

  Error.clear();
  std::optional<StructuringConfig> Invalid =
      parseStructuringConfig(
          R"({"version":1,"functions":{"f":{"overrides":[{"region_entry":0,"region_exit":null,"blocks":[0],"fold_clean":"no","skeleton":"B0;"}]}}})",
          &Error);
  CHECK(!Invalid.has_value());
  CHECK(Error.find("fold_clean") != std::string::npos);

  StructuringOverride Different = Override;
  Different.FoldClean = true;
  CHECK(Different != Override);
}

// ---------------------------------------------------------------------------
// Test runner
// ---------------------------------------------------------------------------

struct TestCase {
  const char *Name;
  void (*Function)();
};

} // namespace

int main() {
  const std::vector<TestCase> Tests = {
      {"region_view_basic_and_callbacks",
       testRegionViewBasicAndCallbacks},
      {"fold_clean_subregions_and_expand_level",
       testFoldCleanSubregionsAndExpandLevel},
      {"mermaid_and_dot_formatting", testMermaidAndDotFormatting},
      {"verify_print_fortune", testVerifyPrintFortune},
      {"verify_get_fortune_length", testVerifyGetFortuneLength},
      {"node_splitting_block_copy_and_max_copies",
       testNodeSplittingBlockCopyAndMaxCopies},
      {"irreducible_indicator_elimination",
       testIrreducibleIndicatorElimination},
      {"indicator_values_out_of_int_range_rejected",
       testIndicatorValuesOutOfIntRangeRejected},
      {"wrong_skeleton_missing_block", testWrongSkeletonMissingBlock},
      {"wrong_skeleton_condition_inversion_and_skip",
       testWrongSkeletonConditionInversionAndSkip},
      {"wrong_skeleton_local_region_return",
       testWrongSkeletonLocalRegionReturn},
      {"wrong_skeleton_out_of_region_block",
       testWrongSkeletonOutOfRegionBlock},
      {"folded_region_rewrite_and_verify",
       testFoldedRegionRewriteAndVerify},
      {"switch_region_view_and_verify", testSwitchRegionViewAndVerify},
      {"switch_arm_conditional_break", testSwitchArmConditionalBreak},
      {"switch_case_value_ignores_payload_offset",
       testSwitchCaseValueIgnoresPayloadOffset},
      {"unreachable_view_and_switch_termination",
       testUnreachableViewAndSwitchTermination},
      {"forward_goto_across_return_and_branch_merge",
       testForwardGotoAcrossReturnAndBranchMerge},
      {"fold_subregion_with_return_not_folded",
       testFoldSubregionWithReturnNotFolded},
      {"counterexample_explanation_folded_action",
       testCounterexampleExplanationFoldedAction},
      {"structuring_config_round_trip", testStructuringConfigRoundTrip},
      {"structuring_config_rejects_invalid_schema",
       testStructuringConfigRejectsInvalidSchema},
      {"fold_clean_config_round_trip", testFoldCleanConfigRoundTrip},
      {"fold_clean_inspect_apply_region_strategy",
       testFoldCleanInspectApplyRegionStrategy},
      {"skeleton_tree_control_block_resolution",
       testSkeletonTreeControlBlockResolution},
  };

  auto TotalStart = std::chrono::steady_clock::now();
  int PassedTests = 0;
  for (const TestCase &Test : Tests) {
    const int BeforeChecks = Checks;
    const int BeforeFailures = Failures;
    auto Start = std::chrono::steady_clock::now();
    Test.Function();
    auto End = std::chrono::steady_clock::now();
    const double Millis =
        std::chrono::duration<double, std::milli>(End - Start).count();
    const bool Passed = Failures == BeforeFailures;
    if (Passed) {
      ++PassedTests;
    }
    std::cout << (Passed ? "[PASS] " : "[FAIL] ") << Test.Name << " ("
              << (Checks - BeforeChecks) << " checks, " << Millis
              << " ms)\n";
  }
  auto TotalEnd = std::chrono::steady_clock::now();
  const double TotalMillis =
      std::chrono::duration<double, std::milli>(TotalEnd - TotalStart).count();

  std::cout << "\n" << PassedTests << "/" << Tests.size()
            << " tests passed, " << (Checks - Failures) << "/" << Checks
            << " checks passed in " << TotalMillis << " ms\n";
  return Failures == 0 ? 0 : 1;
}
