#include "notdec-backends/Structuring/CFGKATVerifier.h"
#include "notdec-backends/Structuring/GotoManager.h"
#include "notdec-backends/Structuring/IndicatorFallback.h"
#include "notdec-backends/Structuring/PhoenixStructurer.h"
#include "notdec-backends/Structuring/RegionIdentifier.h"
#include "notdec-backends/Structuring/SAILRDeoptimization.h"
#include "notdec-backends/Structuring/RegionSimplifier.h"
#include "notdec-backends/Structuring/SAILRStructurer.h"
#include "notdec-backends/Structuring/StructuralKey.h"
#include "notdec-backends/Structuring/StructurerRegistry.h"

#include <llvm/ADT/Hashing.h>
#include <llvm/ADT/SmallPtrSet.h>
#include <llvm/IR/BasicBlock.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/LLVMContext.h>
#include <llvm/IR/Module.h>

#include <algorithm>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <iostream>
#include <map>
#include <memory>
#include <optional>
#include <set>
#include <string>
#include <utility>
#include <vector>

using namespace notdec::backend::structuring;
using namespace notdec::backend::structuring::cfgkat;

namespace {

int Failures = 0;
int Checks = 0;

void check(bool Condition, const std::string &Message) {
  ++Checks;
  if (!Condition) {
    ++Failures;
    std::cerr << "[FAIL] " << Message << "\n";
  }
}

CFGBlock makeCFGBlock(BlockId Id, std::vector<BlockId> Successors,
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
                         PayloadId CondPayload, bool HasStatements = false) {
  CFGBlock Block =
      makeCFGBlock(Id, std::move(Successors), TerminatorKind::Branch,
                   HasStatements);
  Block.Condition = PayloadRef{CondPayload};
  return Block;
}

class VirtualizationHintFixtureStructurer : public PhoenixStructurer {
public:
  using PhoenixStructurer::virtualizeOneEdge;

  VirtualizationHintFixtureStructurer(GraphNodeId From, GraphNodeId To)
      : From(From), To(To) {}

protected:
  std::vector<VirtualEdge> edgeVirtualizationHints(
      const StructuredCFG &Cfg, const MutableRegionGraph &Graph,
      const MutableRegionGraphAnalysis &Analysis) const override {
    (void)Cfg;
    (void)Analysis;
    const MutableRegionNode *FromNode = Graph.getNode(From);
    const MutableRegionNode *ToNode = Graph.getNode(To);
    check(FromNode != nullptr && ToNode != nullptr,
          "virtualization hint fixture: missing graph node");
    if (FromNode == nullptr || ToNode == nullptr) {
      return {};
    }
    return {{From, To, FromNode->TailBlock, ToNode->Blocks.front(),
             VirtualEdgeKind::Goto}};
  }

private:
  GraphNodeId From;
  GraphNodeId To;
};

class SeededFallbackFixtureStructurer : public PhoenixStructurer {
public:
  BlockId SeedBlock = InvalidBlockId;
  NodeId SeedRoot = InvalidNodeId;

protected:
  bool preprocessRegionGraph(const StructuredCFG &Cfg, const Region &R,
                             MutableRegionGraph &Graph) const override {
    (void)Cfg;
    (void)R;
    if (!Seeded && SeedRoot != InvalidNodeId) {
      Seeded = true;
      GraphNodeId Id = Graph.getNodeForBlock(SeedBlock);
      check(Id != InvalidGraphNodeId,
            "seeded fallback fixture: missing seed block node");
      if (Id != InvalidGraphNodeId) {
        Graph.setStructuredRoot(Id, SeedRoot);
      }
    }
    return false;
  }
  bool analyzeAcyclic(const StructuredCFG &, const RegionTree &,
                      const Region &, MutableRegionGraph &, StructuredTree &,
                      RegionOverlay * = nullptr) const override {
    return false;
  }
  bool analyzeCyclic(const StructuredCFG &, const Region &,
                     MutableRegionGraph &, StructuredTree &,
                     RegionOverlay * = nullptr) const override {
    return false;
  }
  bool refineCyclic(const StructuredCFG &, const RegionTree &, const Region &,
                    MutableRegionGraph &, StructuredTree &,
                    RegionOverlay * = nullptr) const override {
    return false;
  }
  bool lastResortRefinement(const StructuredCFG &, const Region &,
                            MutableRegionGraph &, StructuredTree &,
                            RegionOverlay * = nullptr) const override {
    return false;
  }

private:
  mutable bool Seeded = false;
};

void checkWitnessShape(const Counterexample &Witness,
                       const std::string &Name) {
  check(!Witness.Steps.empty(), Name + ": witness has no steps");
  if (Witness.Steps.empty()) {
    return;
  }
  check(!Witness.Explanation.empty(), Name + ": witness has no explanation");
  check(!Witness.Steps.back().Divergence.empty(),
        Name + ": final witness step lacks divergence description");
  std::vector<ActionId> LhsActions;
  std::vector<ActionId> RhsActions;
  for (std::size_t I = 0; I < Witness.Steps.size(); ++I) {
    const CounterexampleStep &Step = Witness.Steps[I];
    bool IsFinal = (I + 1 == Witness.Steps.size());
    if (!IsFinal) {
      check(Step.Divergence.empty(),
            Name + ": non-final witness step has divergence text");
      check(Step.LhsActions == Step.RhsActions,
            Name + ": matched prefix step actions differ");
      check(Step.LhsActions.size() == 1,
            Name + ": matched prefix step should execute one action");
    }
    LhsActions.insert(LhsActions.end(), Step.LhsActions.begin(),
                      Step.LhsActions.end());
    RhsActions.insert(RhsActions.end(), Step.RhsActions.begin(),
                      Step.RhsActions.end());
  }
  check(LhsActions == Witness.LhsActionSequence,
        Name + ": flattened lhs action sequence mismatch");
  check(RhsActions == Witness.RhsActionSequence,
        Name + ": flattened rhs action sequence mismatch");
}

VerifyResult expectEquivalent(const std::string &Name, const CFExpr &Lhs,
                              const CFExpr &Rhs,
                              VerifyMode Mode = VerifyMode::LocalRegion) {
  VerifyResult Result = verifyExprs(Lhs, Rhs, Mode);
  check(Result.Equivalent, Name + ": expected equivalent, got error='" +
                               Result.Error + "'");
  check(Result.Error.empty(), Name + ": unexpected error '" + Result.Error +
                                  "'");
  check(!Result.Witness.has_value(), Name + ": equivalent result has witness");
  return Result;
}

VerifyResult expectNotEquivalent(const std::string &Name, const CFExpr &Lhs,
                                 const CFExpr &Rhs,
                                 VerifyMode Mode = VerifyMode::LocalRegion) {
  VerifyResult Result = verifyExprs(Lhs, Rhs, Mode);
  check(!Result.Equivalent, Name + ": expected non-equivalent");
  check(Result.Error.empty(), Name + ": unexpected error '" + Result.Error +
                                  "'");
  check(Result.Witness.has_value(), Name + ": missing counterexample witness");
  if (Result.Witness) {
    checkWitnessShape(*Result.Witness, Name);
  }
  return Result;
}

void expectError(const std::string &Name, const CFExpr &Lhs, const CFExpr &Rhs,
                 const std::string &Needle) {
  VerifyResult Result = verifyExprs(Lhs, Rhs);
  check(!Result.Equivalent, Name + ": invalid program must not be equivalent");
  check(!Result.Error.empty(), Name + ": expected error message");
  check(!Result.Witness.has_value(), Name + ": error result must not have witness");
  check(Result.Error.find(Needle) != std::string::npos,
        Name + ": error '" + Result.Error + "' lacks '" + Needle + "'");
}

StructuredNode treeNode(StructuredNodeKind Kind,
                        BlockId Block = InvalidBlockId) {
  StructuredNode Node;
  Node.Kind = Kind;
  Node.Block = Block;
  return Node;
}

StructuredNode treeBasicBlock(BlockId Block,
                              std::vector<PayloadId> Statements = {}) {
  StructuredNode Node = treeNode(StructuredNodeKind::BasicBlock, Block);
  for (PayloadId Id : Statements) {
    Node.Statements.push_back(PayloadRef{Id});
  }
  return Node;
}

StructuredNode treeLabel(BlockId Block) {
  return treeNode(StructuredNodeKind::Label, Block);
}

StructuredNode treeGoto(BlockId Target) {
  StructuredNode Node = treeNode(StructuredNodeKind::Goto);
  Node.Target = Target;
  return Node;
}

StructuredNode treeIf(PayloadId Condition, NodeId Then, NodeId Else,
                      bool Negated = false,
                      BlockId Block = InvalidBlockId) {
  StructuredNode Node = treeNode(StructuredNodeKind::If, Block);
  Node.Condition = PayloadRef{Condition};
  Node.ConditionNegated = Negated;
  Node.Then = Then;
  Node.Else = Else;
  return Node;
}

StructuredNode treeWhile(PayloadId Condition, NodeId Body,
                         bool Negated = false,
                         BlockId Block = InvalidBlockId) {
  StructuredNode Node = treeNode(StructuredNodeKind::While, Block);
  Node.Condition = PayloadRef{Condition};
  Node.ConditionNegated = Negated;
  Node.Body = Body;
  return Node;
}

StructuredNode treeDoWhile(PayloadId Condition, NodeId Body,
                           bool Negated = false,
                           BlockId Block = InvalidBlockId) {
  StructuredNode Node = treeNode(StructuredNodeKind::DoWhile, Block);
  Node.Condition = PayloadRef{Condition};
  Node.ConditionNegated = Negated;
  Node.Body = Body;
  return Node;
}

CFExpr buildTreeChecked(
    const std::string &Name, const StructuredTree &Tree,
    const StructuredCFG &Cfg,
    const std::map<BlockId, ActionId> &BlockActions = {},
    const std::map<PayloadId, CondId> &CondIds = {},
    const std::map<PayloadId, SwitchId> &SwitchIds = {}) {
  std::string Error = "stale";
  CFExpr Expr = buildFromStructuredTree(Tree, Cfg, BlockActions, CondIds,
                                        SwitchIds, &Error);
  check(Error.empty(), Name + ": build failed: '" + Error + "'");
  if (!Error.empty()) {
    return CFExpr::Empty();
  }
  std::string CompileError;
  CFAutomaton Automaton = buildAutomaton(Expr, &CompileError);
  check(Automaton.valid(),
        Name + ": built expression failed compilation: " + CompileError);
  return Expr;
}

void expectTreeBuildError(const std::string &Name, const StructuredTree &Tree,
                          const StructuredCFG &Cfg,
                          const std::string &Needle) {
  std::string Error = "stale";
  CFExpr Bad = buildFromStructuredTree(Tree, Cfg, {}, {}, {}, &Error);
  check(!Error.empty(), Name + ": expected explicit build error");
  check(Error.find(Needle) != std::string::npos,
        Name + ": error '" + Error + "' lacks '" + Needle + "'");
  VerifyResult Invalid = verifyExprs(Bad, CFExpr::Empty());
  check(!Invalid.Equivalent, Name + ": invalid expression must not verify");
  check(!Invalid.Error.empty(),
        Name + ": invalid expression must fail validation: '" + Invalid.Error +
            "'");
  check(!Invalid.Witness.has_value(),
        Name + ": invalid expression must not produce witness");
}

VerifyResult expectStructuredTreeEquivalent(
    const std::string &Name, const StructuredCFG &OriginalCfg, BlockId Entry,
    const StructuredCFG &PostCfg, const StructuredTree &Tree,
    VerifyMode Mode = VerifyMode::WholeFunction) {
  VerifyResult Result =
      verifyStructuredTreeEquivalence(OriginalCfg, Entry, PostCfg, Tree, Mode);
  check(Result.Equivalent,
        Name + ": expected equivalent, got error='" + Result.Error + "'");
  check(Result.Error.empty(), Name + ": unexpected error '" + Result.Error +
                                  "'");
  check(!Result.Witness.has_value(),
        Name + ": equivalent result must not have witness");
  return Result;
}

VerifyResult expectStructuredTreeNotEquivalent(
    const std::string &Name, const StructuredCFG &OriginalCfg, BlockId Entry,
    const StructuredCFG &PostCfg, const StructuredTree &Tree,
    VerifyMode Mode = VerifyMode::WholeFunction) {
  VerifyResult Result =
      verifyStructuredTreeEquivalence(OriginalCfg, Entry, PostCfg, Tree, Mode);
  check(!Result.Equivalent, Name + ": expected non-equivalent");
  check(Result.Error.empty(), Name + ": unexpected error '" + Result.Error +
                                  "'");
  check(Result.Witness.has_value(), Name + ": missing counterexample witness");
  if (Result.Witness) {
    checkWitnessShape(*Result.Witness, Name);
  }
  return Result;
}

VerifyResult expectStructuredTreeError(
    const std::string &Name, const StructuredCFG &OriginalCfg, BlockId Entry,
    const StructuredCFG &PostCfg, const StructuredTree &Tree,
    const std::string &Needle) {
  VerifyResult Result =
      verifyStructuredTreeEquivalence(OriginalCfg, Entry, PostCfg, Tree);
  check(!Result.Equivalent, Name + ": error result must not be equivalent");
  check(!Result.Error.empty(), Name + ": expected explicit error");
  check(!Result.Witness.has_value(),
        Name + ": error result must not have witness");
  check(Result.Error.find(Needle) != std::string::npos,
        Name + ": error '" + Result.Error + "' lacks '" + Needle + "'");
  return Result;
}

// ---------------------------------------------------------------------------
// Shared program expressions
// ---------------------------------------------------------------------------

BoolExpr cond(CondId Id) { return BoolExpr::Cond(Id); }

CFExpr program3GotoLoop() {
  BoolExpr C = cond(0);
  return CFExpr::Seq({
      CFExpr::Label(0),
      CFExpr::If(BoolExpr::Not(C), CFExpr::Goto(1), CFExpr::Empty()),
      CFExpr::Action(10),
      CFExpr::If(C, CFExpr::Goto(1), CFExpr::Empty()),
      CFExpr::Action(20),
      CFExpr::Goto(0),
      CFExpr::Label(1),
  });
}

CFExpr program4WhileBreak() {
  BoolExpr C = cond(0);
  return CFExpr::While(
      C, CFExpr::Seq({
             CFExpr::Action(10),
             CFExpr::If(BoolExpr::Not(C), CFExpr::Action(20),
                        CFExpr::Break()),
         }));
}

CFExpr program5Indicator() {
  BoolExpr C = cond(0);
  BoolExpr IsZero = BoolExpr::IndicatorEq(0, 0);
  BoolExpr IsOne = BoolExpr::IndicatorEq(0, 1);
  BoolExpr IsTwo = BoolExpr::IndicatorEq(0, 2);
  return CFExpr::Seq({
      CFExpr::SetIndicator(0, 1),
      CFExpr::While(
          BoolExpr::Not(IsZero),
          CFExpr::If(
              BoolExpr::And(IsOne, C),
              CFExpr::Seq(CFExpr::Action(10), CFExpr::SetIndicator(0, 2)),
              CFExpr::If(
                  BoolExpr::And(IsTwo, BoolExpr::Not(C)),
                  CFExpr::Seq(CFExpr::Action(20),
                              CFExpr::SetIndicator(0, 1)),
                  CFExpr::SetIndicator(0, 0)))),
  });
}

// ---------------------------------------------------------------------------
// Equivalence tests
// ---------------------------------------------------------------------------

void testIfElseFlip() {
  BoolExpr C = cond(0);
  CFExpr Lhs = CFExpr::If(C, CFExpr::Action(1), CFExpr::Action(2));
  CFExpr Rhs = CFExpr::If(BoolExpr::Not(C), CFExpr::Action(2),
                          CFExpr::Action(1));
  expectEquivalent("if_else_flip", Lhs, Rhs);
}

void testWhileBreakVsGotoLoop() {
  expectEquivalent("while_break_vs_goto_loop_program3_program4",
                   program3GotoLoop(), program4WhileBreak());
}

void testBohmJacopiniProgram3VsProgram5() {
  expectEquivalent("bohm_jacopini_program3_vs_program5", program3GotoLoop(),
                   program5Indicator());
}

void testDoWhileBreakContinue() {
  BoolExpr C0 = cond(0);
  BoolExpr C1 = cond(1);
  BoolExpr C2 = cond(2);
  CFExpr Body = CFExpr::Seq({
      CFExpr::Action(1),
      CFExpr::If(C0, CFExpr::Continue(), CFExpr::Empty()),
      CFExpr::Action(2),
      CFExpr::If(C1, CFExpr::Break(), CFExpr::Empty()),
      CFExpr::Action(3),
  });
  CFExpr Lhs = CFExpr::DoWhile(Body, C2);
  CFExpr Rhs = CFExpr::Seq({
      CFExpr::Label(10),
      CFExpr::Action(1),
      CFExpr::If(C0, CFExpr::Goto(11), CFExpr::Empty()),
      CFExpr::Action(2),
      CFExpr::If(C1, CFExpr::Goto(12), CFExpr::Empty()),
      CFExpr::Action(3),
      CFExpr::Label(11),
      CFExpr::If(C2, CFExpr::Goto(10), CFExpr::Empty()),
      CFExpr::Label(12),
  });
  expectEquivalent("do_while_break_continue", Lhs, Rhs);
}

void testDoWhileInternalLabel() {
  BoolExpr C0 = cond(0);
  BoolExpr C1 = cond(1);
  CFExpr Body = CFExpr::Seq({
      CFExpr::Label(0),
      CFExpr::Action(1),
      CFExpr::If(C0, CFExpr::Goto(1), CFExpr::Empty()),
      CFExpr::Action(2),
      CFExpr::Label(1),
      CFExpr::Action(3),
  });
  CFExpr Lhs = CFExpr::DoWhile(Body, C1);
  CFExpr Rhs = CFExpr::DoWhile(
      CFExpr::Seq(
          CFExpr::Action(1),
          CFExpr::If(C0, CFExpr::Action(3),
                     CFExpr::Seq(CFExpr::Action(2), CFExpr::Action(3)))),
      C1);
  expectEquivalent("do_while_internal_label", Lhs, Rhs);
}

void testSwitchFallthroughDefaultFromCFG() {
  StructuredCFG Cfg;
  CFGBlock SwitchBlock;
  SwitchBlock.Id = 0;
  SwitchBlock.Terminator = TerminatorKind::Switch;
  SwitchBlock.Condition = PayloadRef{7};
  SwitchBlock.Successors = {3, 1, 2}; // default first
  SwitchBlock.Cases = {
      {PayloadRef{1}, 1},
      {PayloadRef{2}, 2},
  };
  Cfg.addBlock(std::move(SwitchBlock));
  Cfg.addBlock(makeCFGBlock(1, {2}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(2, {9}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(3, {9}, TerminatorKind::Fallthrough, true));

  std::map<BlockId, ActionId> Actions = {
      {1, 10}, {2, 20}, {3, 40}};
  CFExpr Lhs =
      buildFromStructuredCFG(Cfg, 0, BlockId{9}, {0, 1, 2, 3}, Actions);
  CFExpr Rhs = CFExpr::Switch(
      7,
      {
          {1, CFExpr::Seq(CFExpr::Action(10), CFExpr::Action(20))},
          {2, CFExpr::Action(20)},
      },
      CFExpr::Action(40));
  expectEquivalent("switch_fallthrough_default_cfg", Lhs, Rhs);
}

void testSwitchCaseOrder() {
  CFExpr Lhs = CFExpr::Switch(
      5,
      {
          {1, CFExpr::Seq(CFExpr::Action(10), CFExpr::Action(20))},
          {2, CFExpr::Action(20)},
          {3, CFExpr::Action(30)},
      },
      CFExpr::Action(40));
  CFExpr Rhs = CFExpr::Switch(
      5,
      {
          {3, CFExpr::Action(30)},
          {1, CFExpr::Seq(CFExpr::Action(10), CFExpr::Action(20))},
          {2, CFExpr::Action(20)},
      },
      CFExpr::Action(40));
  expectEquivalent("switch_case_order", Lhs, Rhs);
}

void testSwitchMutexEntailment() {
  BoolExpr Case1 = BoolExpr::SwitchCaseEq(3, 1);
  BoolExpr Case2 = BoolExpr::SwitchCaseEq(3, 2);
  CFExpr Lhs = CFExpr::If(Case1, CFExpr::Action(1), CFExpr::Action(2));
  CFExpr Rhs = CFExpr::If(BoolExpr::And(Case1, BoolExpr::Not(Case2)),
                          CFExpr::Action(1), CFExpr::Action(2));
  expectEquivalent("switch_mutex_entailment", Lhs, Rhs);
}

void testUnreachableSemantics() {
  expectEquivalent("unreachable_self", CFExpr::Unreachable(),
                   CFExpr::Unreachable());

  VerifyResult VsExit = expectNotEquivalent(
      "unreachable_vs_exit", CFExpr::Unreachable(), CFExpr::Empty());
  if (VsExit.Witness && !VsExit.Witness->Steps.empty()) {
    const std::string &Divergence = VsExit.Witness->Steps.back().Divergence;
    check(Divergence.find("unreachable") != std::string::npos,
          "unreachable_vs_exit: divergence should mention unreachable: '" +
              Divergence + "'");
    check(Divergence.find("region exit") != std::string::npos,
          "unreachable_vs_exit: divergence should mention region exit: '" +
              Divergence + "'");
  }
  expectNotEquivalent("unreachable_vs_return_local", CFExpr::Unreachable(),
                      CFExpr::Return(), VerifyMode::LocalRegion);
  expectNotEquivalent("unreachable_vs_return_whole", CFExpr::Unreachable(),
                      CFExpr::Return(), VerifyMode::WholeFunction);
  expectNotEquivalent(
      "unreachable_vs_while_true", CFExpr::Unreachable(),
      CFExpr::While(BoolExpr::True(), CFExpr::Empty()));
  expectNotEquivalent("unreachable_vs_reject", CFExpr::Unreachable(),
                      CFExpr::Assert(BoolExpr::False()));

  CFExpr ActionThenUnreachable =
      CFExpr::Seq(CFExpr::Action(7), CFExpr::Unreachable());
  expectEquivalent("action_then_unreachable_self", ActionThenUnreachable,
                   CFExpr::Seq(CFExpr::Action(7), CFExpr::Unreachable()));
  expectNotEquivalent(
      "action_then_unreachable_vs_while_true", ActionThenUnreachable,
      CFExpr::Seq(CFExpr::Action(7),
                  CFExpr::While(BoolExpr::True(), CFExpr::Empty())));
  expectNotEquivalent("action_then_unreachable_vs_unreachable",
                      ActionThenUnreachable, CFExpr::Unreachable());

  CFExpr SwitchUnreachable = CFExpr::Switch(
      5,
      {
          {0, CFExpr::Seq(CFExpr::Action(10), CFExpr::Unreachable())},
          {1, CFExpr::Action(20)},
      },
      CFExpr::Action(30));
  expectEquivalent("switch_unreachable_self", SwitchUnreachable,
                   SwitchUnreachable);
  expectNotEquivalent(
      "switch_unreachable_vs_while_true", SwitchUnreachable,
      CFExpr::Switch(
          5,
          {
              {0, CFExpr::Seq(CFExpr::Action(10),
                              CFExpr::While(BoolExpr::True(),
                                            CFExpr::Empty()))},
              {1, CFExpr::Action(20)},
          },
          CFExpr::Action(30)));
}

void testNodeSplittingBlockCopy() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 2}, 4, false));
  Cfg.addBlock(makeBranchBlock(1, {3, 4}, 5, true));
  Cfg.addBlock(makeBranchBlock(2, {3, 4}, 5, true));
  Cfg.addBlock(makeCFGBlock(3, {9}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(4, {9}, TerminatorKind::Fallthrough, true));
  std::map<BlockId, ActionId> Actions = {
      {1, 10}, {2, 10}, {3, 20}, {4, 30}};
  CFExpr Lhs = buildFromStructuredCFG(Cfg, 0, BlockId{9}, {0, 1, 2, 3, 4},
                                      Actions);
  CFExpr Inner = CFExpr::Seq(
      CFExpr::Action(10),
      CFExpr::If(cond(5), CFExpr::Action(20), CFExpr::Action(30)));
  CFExpr Rhs = CFExpr::If(cond(4), Inner, Inner);
  expectEquivalent("node_splitting_block_copy", Lhs, Rhs);
}

void testEmptyConditionBlocksConjunction() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 9}, 1, false));
  Cfg.addBlock(makeBranchBlock(1, {2, 9}, 2, false));
  Cfg.addBlock(makeCFGBlock(2, {9}, TerminatorKind::Fallthrough, true));
  std::map<BlockId, ActionId> Actions = {{2, 7}};
  CFExpr Lhs = buildFromStructuredCFG(Cfg, 0, BlockId{9}, {0, 1, 2}, Actions);
  CFExpr Rhs = CFExpr::If(BoolExpr::And(cond(1), cond(2)),
                          CFExpr::Action(7), CFExpr::Empty());
  expectEquivalent("empty_condition_blocks_conjunction", Lhs, Rhs);
}

void testStructuredCFGPrintFortune() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 5}, 20, false));
  Cfg.addBlock(makeCFGBlock(1, {2}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(2, {4, 3}, 21, false));
  Cfg.addBlock(makeCFGBlock(3, {0}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(4, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeCFGBlock(5, {9}, TerminatorKind::Fallthrough, true));
  std::map<BlockId, ActionId> Actions = {
      {1, 510}, {3, 520}, {4, 530}, {5, 540}};
  CFExpr Lhs = buildFromStructuredCFG(Cfg, 0, BlockId{9}, {0, 1, 2, 3, 4, 5},
                                      Actions);
  CFExpr Rhs = CFExpr::Seq(
      CFExpr::While(
          cond(20),
          CFExpr::Seq(
              CFExpr::Action(510),
              CFExpr::If(cond(21),
                         CFExpr::Seq(CFExpr::Action(530),
                                     CFExpr::Return()),
                         CFExpr::Action(520)))),
      CFExpr::Action(540));
  expectEquivalent("structured_cfg_print_fortune", Lhs, Rhs);
}

void testStructuredCFGGetFortuneLength() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeCFGBlock(0, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(1, {2, 6}, 10, false));
  Cfg.addBlock(makeCFGBlock(2, {3}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(3, {6, 4}, 11, false));
  Cfg.addBlock(makeCFGBlock(4, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(6, {}, TerminatorKind::Return, true));
  std::map<BlockId, ActionId> Actions = {
      {0, 100}, {2, 200}, {4, 300}, {6, 400}};
  CFExpr Lhs = buildFromStructuredCFG(Cfg, 0, BlockId{9},
                                      {0, 1, 2, 3, 4, 6}, Actions);
  CFExpr Rhs = CFExpr::Seq(
      CFExpr::Action(100),
      CFExpr::While(
          cond(10),
          CFExpr::Seq(
              CFExpr::Action(200),
              CFExpr::If(cond(11), CFExpr::Break(), CFExpr::Empty()),
              CFExpr::Action(300))),
      CFExpr::Action(400), CFExpr::Return());
  expectEquivalent("structured_cfg_get_fortune_length", Lhs, Rhs);
}

void testManyConditions16() {
  BoolExpr LhsCond = BoolExpr::True();
  for (CondId I = 0; I < 16; ++I) {
    LhsCond = BoolExpr::And(LhsCond, cond(I));
  }
  BoolExpr RhsCond = BoolExpr::True();
  for (CondId I = 16; I > 0; --I) {
    RhsCond = BoolExpr::And(RhsCond, cond(I - 1));
  }
  CFExpr Lhs = CFExpr::If(LhsCond, CFExpr::Action(1), CFExpr::Action(2));
  CFExpr Rhs = CFExpr::If(RhsCond, CFExpr::Action(1), CFExpr::Action(2));
  auto Start = std::chrono::steady_clock::now();
  expectEquivalent("high_condition_count_16", Lhs, Rhs);
  auto End = std::chrono::steady_clock::now();
  auto Millis = std::chrono::duration_cast<std::chrono::milliseconds>(
                    End - Start)
                    .count();
  check(Millis < 500, "high_condition_count_16 took " +
                          std::to_string(Millis) + " ms");
}

void testAssertConjunction() {
  CFExpr Lhs = CFExpr::Assert(BoolExpr::And(cond(0), cond(1)));
  CFExpr Rhs =
      CFExpr::Seq(CFExpr::Assert(cond(0)), CFExpr::Assert(cond(1)));
  expectEquivalent("assert_conjunction", Lhs, Rhs);
}

void testReturnEquivalentToAcceptAtTopLevel() {
  CFExpr Lhs =
      CFExpr::If(cond(0), CFExpr::Return(), CFExpr::Action(1));
  CFExpr Rhs = CFExpr::If(cond(0), CFExpr::Empty(), CFExpr::Action(1));
  expectEquivalent("return_vs_accept_top_level", Lhs, Rhs,
                   VerifyMode::WholeFunction);
}

void testLocalRegionReturnVsExit() {
  CFExpr Lhs =
      CFExpr::If(cond(0), CFExpr::Return(), CFExpr::Action(1));
  CFExpr Rhs = CFExpr::If(cond(0), CFExpr::Empty(), CFExpr::Action(1));
  VerifyResult Local = verifyExprs(Lhs, Rhs, VerifyMode::LocalRegion);
  check(!Local.Equivalent,
        "local_region_return_vs_exit: expected non-equivalent in LocalRegion");
  check(Local.Error.empty(),
        "local_region_return_vs_exit: unexpected error '" + Local.Error + "'");
  check(Local.Witness.has_value(),
        "local_region_return_vs_exit: missing counterexample witness");
  if (Local.Witness) {
    checkWitnessShape(*Local.Witness, "local_region_return_vs_exit");
    const CounterexampleStep &Final = Local.Witness->Steps.back();
    check(Final.Conditions.cond(0),
          "local_region_return_vs_exit: expected counterexample C=true");
    check(Final.Divergence.find("region exit") != std::string::npos,
          "local_region_return_vs_exit: divergence should mention region exit");
    check(Final.Divergence.find("return") != std::string::npos,
          "local_region_return_vs_exit: divergence should mention return");
  }
  expectEquivalent("local_region_return_vs_exit_whole_function", Lhs, Rhs,
                   VerifyMode::WholeFunction);

  CFExpr ActionThenReturn =
      CFExpr::Seq(CFExpr::Action(7), CFExpr::Return());
  CFExpr ActionThenExit =
      CFExpr::Seq(CFExpr::Action(7), CFExpr::Empty());
  VerifyResult Productive = expectNotEquivalent(
      "local_region_return_path_action_not_dropped", ActionThenReturn,
      ActionThenExit);
  if (Productive.Witness) {
    check(Productive.Witness->LhsActionSequence ==
              std::vector<ActionId>{7},
          "local_region_return_path: lhs action path to return was dropped");
    check(Productive.Witness->RhsActionSequence ==
              std::vector<ActionId>{7},
          "local_region_return_path: rhs action path was dropped");
  }
}

void testJumpResolvedMutualCycleFixedPoint() {
  BoolExpr E = cond(0);
  BoolExpr C = cond(1);
  BoolExpr D = cond(2);
  CFExpr Program = CFExpr::Seq({
      CFExpr::If(E, CFExpr::Goto(0), CFExpr::Goto(1)),
      CFExpr::Label(0),
      CFExpr::If(C, CFExpr::Goto(1), CFExpr::Goto(3)),
      CFExpr::Label(1),
      CFExpr::If(D, CFExpr::Goto(0), CFExpr::Goto(3)),
      CFExpr::Label(3),
  });
  CFExpr Reject = CFExpr::Assert(BoolExpr::False());
  CFExpr ACond =
      CFExpr::If(C, CFExpr::If(D, Reject, CFExpr::Empty()), CFExpr::Empty());
  CFExpr BCond =
      CFExpr::If(D, CFExpr::If(C, Reject, CFExpr::Empty()), CFExpr::Empty());
  CFExpr ActualRhs = CFExpr::If(E, ACond, BCond);
  expectEquivalent("jump_resolved_mutual_cycle", Program, ActualRhs);

  CFExpr BWrong = CFExpr::If(D, Reject, CFExpr::Empty());
  CFExpr WrongRhs = CFExpr::If(E, ACond, BWrong);
  expectNotEquivalent("jump_resolved_mutual_cycle_wrong_rhs", Program,
                      WrongRhs);
}

void testWhileIterFixedPoint() {
  BoolExpr IsZero = BoolExpr::IndicatorEq(0, 0);
  BoolExpr IsOne = BoolExpr::IndicatorEq(0, 1);
  CFExpr Lhs = CFExpr::While(
      IsOne, CFExpr::If(IsZero, CFExpr::SetIndicator(0, 1),
                        CFExpr::SetIndicator(0, 0)));
  expectEquivalent("while_indicator_iter_fixed_point", Lhs, CFExpr::Empty());
  CFExpr WrongRhs = CFExpr::If(IsOne, CFExpr::Assert(BoolExpr::False()),
                               CFExpr::Empty());
  VerifyResult Result = expectNotEquivalent(
      "while_indicator_iter_wrong_rhs", Lhs, WrongRhs);
  if (Result.Witness) {
    auto It = Result.Witness->InitialIndicators.find(0);
    check(It != Result.Witness->InitialIndicators.end() && It->second &&
              *It->second == 1,
          "while_indicator_iter: witness should start with G=1");
  }
}

void testBuildFromStructuredCFGRejectsOutOfRegionEdge() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 5}, 7, false));
  Cfg.addBlock(makeCFGBlock(1, {5}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(5, {9}, TerminatorKind::Fallthrough, true));

  std::string Error;
  CFExpr Bad =
      buildFromStructuredCFG(Cfg, 0, BlockId{9}, {0, 1}, {}, &Error);
  check(!Error.empty(),
        "out_of_region_edge: expected explicit build error");
  check(Error.find("outside region") != std::string::npos,
        "out_of_region_edge: error '" + Error + "' lacks 'outside region'");
  VerifyResult BadResult = verifyExprs(Bad, CFExpr::Empty());
  check(!BadResult.Equivalent && !BadResult.Error.empty(),
        "out_of_region_edge: invalid expression should fail validation");

  std::string ExitError;
  CFExpr Good =
      buildFromStructuredCFG(Cfg, 0, BlockId{5}, {0, 1}, {}, &ExitError);
  check(ExitError.empty(),
        "out_of_region_edge: edge to Exit should be accepted, got '" +
            ExitError + "'");
  std::string CompileError;
  CFAutomaton Aut = buildAutomaton(Good, &CompileError);
  check(Aut.valid(),
        "out_of_region_edge: accepted exit edge failed to compile: " +
            CompileError);
}

void testBuildFromStructuredCFGCopiedBranchBlock() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(1, {2, 3}, 7, true));
  Cfg.addBlock(makeCFGBlock(2, {9}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(3, {9}, TerminatorKind::Fallthrough, true));
  BlockId Copy = Cfg.duplicateBlock(1, {2, 3});
  check(Copy != InvalidBlockId, "copied_branch: duplicateBlock failed");
  const CFGBlock *CopyBlock = Cfg.getBlock(Copy);
  check(CopyBlock != nullptr && !CopyBlock->BodyMaterialized,
        "copied_branch: copy should be an unmaterialized copied block");
  check(CopyBlock != nullptr && CopyBlock->Statements.empty() &&
            !CopyBlock->Condition.isValid(),
        "copied_branch: copy should not materialize its payloads");

  std::map<BlockId, ActionId> Actions = {
      {1, 10}, {Copy, 10}, {2, 20}, {3, 30}};
  std::string CopyError;
  CFExpr Copied = buildFromStructuredCFG(
      Cfg, Copy, BlockId{9}, {Copy, 2, 3}, Actions, &CopyError);
  check(CopyError.empty(),
        "copied_branch: build failed: '" + CopyError + "'");
  CFExpr Expected = CFExpr::Seq(
      CFExpr::Action(10),
      CFExpr::If(cond(7), CFExpr::Action(20), CFExpr::Action(30)));
  expectEquivalent("structured_cfg_copied_branch_block", Copied, Expected);
}

void testBuildFromStructuredCFGCopiedSwitchBlock() {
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
  Cfg.addBlock(makeCFGBlock(1, {9}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(2, {9}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(3, {9}, TerminatorKind::Fallthrough, true));
  BlockId Copy = Cfg.duplicateBlock(0, {3, 1, 2});
  check(Copy != InvalidBlockId, "copied_switch: duplicateBlock failed");
  const CFGBlock *CopyBlock = Cfg.getBlock(Copy);
  check(CopyBlock != nullptr && !CopyBlock->BodyMaterialized,
        "copied_switch: copy should be an unmaterialized copied block");
  check(CopyBlock != nullptr && CopyBlock->Statements.empty() &&
            !CopyBlock->Condition.isValid() && !CopyBlock->Cases.empty() &&
            !CopyBlock->Cases[0].Value.isValid(),
        "copied_switch: copy should not materialize its payloads");

  std::map<BlockId, ActionId> Actions = {
      {0, 5}, {Copy, 5}, {1, 10}, {2, 20}, {3, 40}};
  std::string CopyError;
  CFExpr Copied = buildFromStructuredCFG(
      Cfg, Copy, BlockId{9}, {Copy, 1, 2, 3}, Actions, &CopyError);
  check(CopyError.empty(),
        "copied_switch: build failed: '" + CopyError + "'");
  CFExpr Expected = CFExpr::Seq(
      CFExpr::Action(5),
      CFExpr::Switch(
          50,
          {
              {11, CFExpr::Action(10)},
              {12, CFExpr::Action(20)},
          },
          CFExpr::Action(40)));
  expectEquivalent("structured_cfg_copied_switch_block", Copied, Expected);
}

void testBuildFromStructuredCFGUnreachable() {
  StructuredCFG Cfg;
  Cfg.addBlock(
      makeCFGBlock(0, {}, TerminatorKind::Unreachable, /*HasStatements=*/true));
  std::map<BlockId, ActionId> Actions = {{0, 42}};
  std::string Error;
  CFExpr Built =
      buildFromStructuredCFG(Cfg, 0, std::nullopt, {0}, Actions, &Error);
  check(Error.empty(),
        "structured_cfg_unreachable: build failed: '" + Error + "'");
  expectEquivalent(
      "structured_cfg_unreachable", Built,
      CFExpr::Seq(CFExpr::Action(42), CFExpr::Unreachable()));
  expectNotEquivalent(
      "structured_cfg_unreachable_vs_while_true", Built,
      CFExpr::Seq(CFExpr::Action(42),
                  CFExpr::While(BoolExpr::True(), CFExpr::Empty())));
  expectNotEquivalent("structured_cfg_unreachable_block_vs_exit", Built,
                      CFExpr::Action(42));

  StructuredCFG EmptyCfg;
  EmptyCfg.addBlock(
      makeCFGBlock(0, {}, TerminatorKind::Unreachable, /*HasStatements=*/false));
  Error.clear();
  CFExpr EmptyBuilt =
      buildFromStructuredCFG(EmptyCfg, 0, std::nullopt, {0}, {}, &Error);
  check(Error.empty(),
        "structured_cfg_empty_unreachable: build failed: '" + Error + "'");
  expectEquivalent("structured_cfg_empty_unreachable", EmptyBuilt,
                   CFExpr::Unreachable());
}

void testBuildFromStructuredCFGSwitchCaseValue() {
  StructuredCFG Cfg;
  CFGBlock SwitchBlock;
  SwitchBlock.Id = 0;
  SwitchBlock.Terminator = TerminatorKind::Switch;
  SwitchBlock.Condition = PayloadRef{50};
  SwitchBlock.Statements.push_back(PayloadRef{100});
  SwitchBlock.Successors = {3, 1, 2};
  SwitchBlock.Cases = {
      {PayloadRef{11}, 1, std::int64_t{-1}},
      {PayloadRef{12}, 2, std::numeric_limits<std::int64_t>::max()},
  };
  Cfg.addBlock(std::move(SwitchBlock));
  Cfg.addBlock(makeCFGBlock(1, {9}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(2, {9}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(3, {9}, TerminatorKind::Fallthrough, true));
  std::map<BlockId, ActionId> Actions = {
      {0, 5}, {1, 10}, {2, 20}, {3, 40}};
  std::string Error;
  CFExpr Built = buildFromStructuredCFG(
      Cfg, 0, BlockId{9}, {0, 1, 2, 3}, Actions, &Error);
  check(Error.empty(),
        "switch_case_value: build failed: '" + Error + "'");
  CFExpr Expected = CFExpr::Seq(
      CFExpr::Action(5),
      CFExpr::Switch(
          50,
          {
              {std::int64_t{-1}, CFExpr::Action(10)},
              {std::numeric_limits<std::int64_t>::max(),
               CFExpr::Action(20)},
          },
          CFExpr::Action(40)));
  expectEquivalent("switch_case_value_keys", Built, Expected);

  // An invalid payload id must fall back to the case ordinal, never to -1
  // (which is a valid signed switch constant).
  StructuredCFG FallbackCfg;
  CFGBlock FallbackSwitch;
  FallbackSwitch.Id = 0;
  FallbackSwitch.Terminator = TerminatorKind::Switch;
  FallbackSwitch.Condition = PayloadRef{50};
  FallbackSwitch.Successors = {3, 1, 2};
  FallbackSwitch.Cases = {
      {PayloadRef{}, 1, std::int64_t{-1}},
      {PayloadRef{}, 2},
  };
  FallbackCfg.addBlock(std::move(FallbackSwitch));
  FallbackCfg.addBlock(makeCFGBlock(1, {9}, TerminatorKind::Fallthrough,
                                    /*HasStatements=*/true));
  FallbackCfg.addBlock(makeCFGBlock(2, {9}, TerminatorKind::Fallthrough,
                                    /*HasStatements=*/true));
  FallbackCfg.addBlock(makeCFGBlock(3, {9}, TerminatorKind::Fallthrough,
                                    /*HasStatements=*/true));
  Error.clear();
  CFExpr FallbackBuilt = buildFromStructuredCFG(
      FallbackCfg, 0, BlockId{9}, {0, 1, 2, 3}, Actions, &Error);
  check(Error.empty(),
        "switch_case_value_fallback: build failed: '" + Error + "'");
  CFExpr FallbackExpected = CFExpr::Switch(
      50,
      {
          {std::int64_t{-1}, CFExpr::Action(10)},
          {std::int64_t{1}, CFExpr::Action(20)},
      },
      CFExpr::Action(40));
  expectEquivalent("switch_case_value_fallback_keys", FallbackBuilt,
                   FallbackExpected);
}

void testBuildFromStructuredCFGErrors() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeCFGBlock(0, {9}, TerminatorKind::Fallthrough, true));

  std::string Error = "stale";
  CFExpr Missing =
      buildFromStructuredCFG(Cfg, 42, BlockId{9}, {0}, {}, &Error);
  check(!Error.empty(), "missing_entry: expected explicit build error");
  check(Error.find("entry") != std::string::npos,
        "missing_entry: error '" + Error + "' lacks 'entry'");
  VerifyResult MissingResult = verifyExprs(Missing, CFExpr::Empty());
  check(!MissingResult.Equivalent && !MissingResult.Error.empty(),
        "missing_entry: invalid expression should fail validation");

  Error = "stale";
  CFExpr NotInRegion =
      buildFromStructuredCFG(Cfg, 0, BlockId{9}, {1}, {}, &Error);
  check(!Error.empty(), "entry_not_in_region: expected explicit build error");
  check(Error.find("region") != std::string::npos,
        "entry_not_in_region: error '" + Error + "' lacks 'region'");

  StructuredCFG SwitchCfg;
  CFGBlock SwitchBlock;
  SwitchBlock.Id = 0;
  SwitchBlock.Terminator = TerminatorKind::Switch;
  SwitchBlock.Condition = PayloadRef{20};
  SwitchBlock.Successors = {9, 1, 2};
  SwitchBlock.Cases = {
      {PayloadRef{7}, 1},
      {PayloadRef{7}, 2},
  };
  SwitchCfg.addBlock(std::move(SwitchBlock));
  SwitchCfg.addBlock(makeCFGBlock(1, {9}, TerminatorKind::Fallthrough, true));
  SwitchCfg.addBlock(makeCFGBlock(2, {9}, TerminatorKind::Fallthrough, true));
  std::string SwitchError;
  CFExpr DuplicateSwitchCFG = buildFromStructuredCFG(
      SwitchCfg, 0, BlockId{9}, {0, 1, 2}, {}, &SwitchError);
  check(SwitchError.find("duplicate switch case key") != std::string::npos,
        "duplicate_switch_case_cfg: error '" + SwitchError +
            "' lacks duplicate case diagnostic");
  VerifyResult DupCfgResult =
      verifyExprs(DuplicateSwitchCFG, CFExpr::Empty());
  check(!DupCfgResult.Equivalent && !DupCfgResult.Error.empty(),
        "duplicate_switch_case_cfg: invalid expression should fail validation");

  CFExpr DuplicateSwitchExpr = CFExpr::Switch(
      5,
      {
          {1, CFExpr::Action(10)},
          {1, CFExpr::Action(20)},
      },
      CFExpr::Empty());
  expectError("invalid_duplicate_switch_case", DuplicateSwitchExpr,
              CFExpr::Empty(), "duplicate switch case key");
}

void testMultipleIndicatorVariables() {
  CFExpr Lhs = CFExpr::Seq({
      CFExpr::SetIndicator(0, 1),
      CFExpr::SetIndicator(1, 2),
      CFExpr::If(BoolExpr::And(BoolExpr::IndicatorEq(0, 1),
                               BoolExpr::IndicatorEq(1, 2)),
                 CFExpr::Action(5), CFExpr::Action(6)),
  });
  CFExpr Rhs = CFExpr::Seq({
      CFExpr::SetIndicator(0, 3),
      CFExpr::SetIndicator(1, 4),
      CFExpr::SetIndicator(0, 1),
      CFExpr::SetIndicator(1, 2),
      CFExpr::Action(5),
  });
  expectEquivalent("multiple_indicator_variables", Lhs, Rhs);
}

void testCompiledAutomataAPI() {
  CFExpr LhsExpr = CFExpr::If(cond(0), CFExpr::Action(1), CFExpr::Action(2));
  CFExpr RhsExpr = CFExpr::If(BoolExpr::Not(cond(0)), CFExpr::Action(2),
                              CFExpr::Action(1));
  std::string LhsError;
  std::string RhsError;
  CFAutomaton Lhs = buildAutomaton(LhsExpr, &LhsError);
  CFAutomaton Rhs = buildAutomaton(RhsExpr, &RhsError);
  check(Lhs.valid(), "compiled automata API: lhs compile failed: " + LhsError);
  check(Rhs.valid(), "compiled automata API: rhs compile failed: " + RhsError);
  VerifyResult Result = verifyEquivalence(Lhs, Rhs);
  check(Result.Equivalent, "compiled automata API: expected equivalent");
  check(Result.Error.empty(), "compiled automata API: unexpected error");
  check(!Result.Witness.has_value(), "compiled automata API: unexpected witness");
}

// ---------------------------------------------------------------------------
// Non-equivalence tests
// ---------------------------------------------------------------------------

void testNonEquivalentConditionSkipsSideEffect() {
  CFExpr Lhs = CFExpr::Seq(
      CFExpr::Action(1),
      CFExpr::If(cond(0), CFExpr::Action(2), CFExpr::Empty()));
  CFExpr Rhs = CFExpr::If(
      cond(0), CFExpr::Seq(CFExpr::Action(1), CFExpr::Action(2)),
      CFExpr::Empty());
  VerifyResult Result =
      expectNotEquivalent("non_equivalent_condition_skips_side_effect", Lhs,
                          Rhs);
  if (Result.Witness && !Result.Witness->Steps.empty()) {
    const CounterexampleStep &First = Result.Witness->Steps.front();
    check(!First.Conditions.cond(0),
          "condition_skips_side_effect: expected counterexample C=false");
    check(First.LhsActions == std::vector<ActionId>{1},
          "condition_skips_side_effect: lhs should execute action 1");
    check(First.RhsActions.empty(),
          "condition_skips_side_effect: rhs should skip action 1");
  }
}

void testNonEquivalentMissingBlock() {
  CFExpr Lhs = CFExpr::Seq(CFExpr::Action(1), CFExpr::Action(2),
                           CFExpr::Action(3));
  CFExpr Rhs = CFExpr::Seq(CFExpr::Action(1), CFExpr::Action(3));
  VerifyResult Result =
      expectNotEquivalent("non_equivalent_missing_block", Lhs, Rhs);
  if (Result.Witness) {
    check(Result.Witness->Steps.size() == 2,
          "missing_block: expected two-step shortest witness");
    check(Result.Witness->LhsActionSequence ==
              std::vector<ActionId>{1, 2},
          "missing_block: lhs action sequence should be [1, 2]");
    check(Result.Witness->RhsActionSequence ==
              std::vector<ActionId>{1, 3},
          "missing_block: rhs action sequence should be [1, 3]");
  }
}

void testNonEquivalentReversedOrder() {
  CFExpr Lhs = CFExpr::Seq(CFExpr::Action(1), CFExpr::Action(2));
  CFExpr Rhs = CFExpr::Seq(CFExpr::Action(2), CFExpr::Action(1));
  VerifyResult Result =
      expectNotEquivalent("non_equivalent_reversed_order", Lhs, Rhs);
  if (Result.Witness && !Result.Witness->Steps.empty()) {
    const CounterexampleStep &First = Result.Witness->Steps.front();
    check(First.LhsActions == std::vector<ActionId>{1},
          "reversed_order: lhs first action should be 1");
    check(First.RhsActions == std::vector<ActionId>{2},
          "reversed_order: rhs first action should be 2");
  }
}

void testNonEquivalentBreakWrongLevel() {
  BoolExpr C0 = cond(0);
  BoolExpr C1 = cond(1);
  BoolExpr C2 = cond(2);
  CFExpr Lhs = CFExpr::While(
      C0,
      CFExpr::Seq(
          CFExpr::Action(10),
          CFExpr::While(
              C1, CFExpr::Seq(
                      CFExpr::Action(20),
                      CFExpr::If(C2, CFExpr::Break(), CFExpr::Empty()))),
          CFExpr::Action(30)));
  CFExpr Rhs = CFExpr::While(
      C0,
      CFExpr::Seq(
          CFExpr::Action(10), CFExpr::Action(20),
          CFExpr::If(C2, CFExpr::Break(), CFExpr::Empty()),
          CFExpr::Action(30)));
  expectNotEquivalent("non_equivalent_break_wrong_level", Lhs, Rhs);
}

void testNonEquivalentDeadLoopVsTermination() {
  CFExpr Lhs = CFExpr::While(BoolExpr::True(), CFExpr::Empty());
  CFExpr Rhs = CFExpr::Empty();
  VerifyResult Result = expectNotEquivalent(
      "non_equivalent_dead_loop_vs_termination", Lhs, Rhs);
  if (Result.Witness && !Result.Witness->Steps.empty()) {
    check(!Result.Witness->Steps.back().Divergence.empty(),
          "dead_loop: outcome divergence should be described");
  }
}

void testNonEquivalentDeadActionLoopVsTermination() {
  CFExpr Lhs = CFExpr::While(BoolExpr::True(), CFExpr::Action(7));
  CFExpr Rhs = CFExpr::Empty();
  expectNotEquivalent("non_equivalent_dead_action_loop_vs_termination", Lhs,
                      Rhs);
}

void testNonEquivalentMissingReturnPath() {
  CFExpr Lhs = CFExpr::Seq(
      CFExpr::If(cond(0), CFExpr::Action(1), CFExpr::Empty()),
      CFExpr::Action(2));
  CFExpr Rhs = CFExpr::Seq(
      CFExpr::If(cond(0), CFExpr::Action(1), CFExpr::Return()),
      CFExpr::Action(2));
  VerifyResult Result =
      expectNotEquivalent("non_equivalent_missing_return_path", Lhs, Rhs);
  if (Result.Witness && !Result.Witness->Steps.empty()) {
    const CounterexampleStep &First = Result.Witness->Steps.front();
    check(!First.Conditions.cond(0),
          "missing_return_path: expected counterexample C=false");
    check(First.LhsActions == std::vector<ActionId>{2},
          "missing_return_path: lhs should execute action 2");
    check(First.RhsActions.empty(),
          "missing_return_path: rhs returns before action 2");
  }
}

void testNonEquivalentIndicatorMismatch() {
  CFExpr Lhs = CFExpr::If(BoolExpr::IndicatorEq(0, 0),
                          CFExpr::Action(1), CFExpr::Action(2));
  CFExpr Rhs = CFExpr::If(BoolExpr::IndicatorEq(0, 1),
                          CFExpr::Action(1), CFExpr::Action(2));
  VerifyResult Result =
      expectNotEquivalent("non_equivalent_indicator_mismatch", Lhs, Rhs);
  if (Result.Witness) {
    check(Result.Witness->InitialIndicators.find(0) !=
              Result.Witness->InitialIndicators.end(),
          "indicator_mismatch: witness should report initial indicator value");
  }
}

void testNonEquivalentFreshIndicatorMatters() {
  CFExpr Lhs = CFExpr::Assert(BoolExpr::Not(BoolExpr::IndicatorEq(0, 0)));
  CFExpr Rhs = CFExpr::Empty();
  VerifyResult Result =
      expectNotEquivalent("non_equivalent_fresh_indicator_initial", Lhs, Rhs);
  if (Result.Witness) {
    auto It = Result.Witness->InitialIndicators.find(0);
    check(It != Result.Witness->InitialIndicators.end() && It->second &&
              *It->second == 0,
          "fresh_indicator_initial: witness should start with G=0");
  }
}

// ---------------------------------------------------------------------------
// Invalid programs and complexity limits
// ---------------------------------------------------------------------------

void testInvalidDuplicateLabel() {
  CFExpr Lhs = CFExpr::Seq(CFExpr::Label(0), CFExpr::Label(0));
  expectError("invalid_duplicate_label", Lhs, CFExpr::Empty(),
              "duplicate label");
}

void testInvalidUndefinedGoto() {
  expectError("invalid_undefined_goto", CFExpr::Goto(42), CFExpr::Empty(),
              "undefined goto");
}

void testInvalidBreakOutsideLoop() {
  expectError("invalid_break_outside_loop", CFExpr::Break(),
              CFExpr::Empty(), "break outside loop");
}

void testInvalidContinueOutsideLoop() {
  expectError("invalid_continue_outside_loop", CFExpr::Continue(),
              CFExpr::Empty(), "continue outside loop");
}

void testComplexityLimitIndicatorSpace() {
  BoolExpr Combined = BoolExpr::True();
  for (VarId V = 0; V < 5; ++V) {
    for (int Value = 0; Value < 5; ++Value) {
      Combined =
          BoolExpr::And(Combined, BoolExpr::IndicatorEq(V, Value));
    }
  }
  expectError("invalid_indicator_state_space_limit",
              CFExpr::Assert(Combined), CFExpr::Empty(),
              "complexity limit exceeded");
}

// ---------------------------------------------------------------------------
// StructuredTree construction and end-to-end verification
// ---------------------------------------------------------------------------

void testStructuredTreeBasicBlocksAndTerminals() {
  {
    StructuredTree Tree;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    Root.Children.push_back(Tree.addNode(treeBasicBlock(0, {1000})));
    Root.Children.push_back(Tree.addNode(treeBasicBlock(1, {1001})));
    Root.Children.push_back(Tree.addNode(treeNode(StructuredNodeKind::Return)));
    Tree.setRoot(Tree.addNode(std::move(Root)));
    StructuredCFG EmptyCfg;
    CFExpr Built = buildTreeChecked("tree_basic_sequence", Tree, EmptyCfg);
    expectEquivalent(
        "tree_basic_sequence", Built,
        CFExpr::Seq(CFExpr::Action(0), CFExpr::Action(1), CFExpr::Return()));
  }

  {
    StructuredCFG RetCfg;
    RetCfg.addBlock(
        makeCFGBlock(0, {}, TerminatorKind::Return, /*HasStatements=*/false));
    RetCfg.addBlock(makeCFGBlock(
        1, {}, TerminatorKind::Unreachable, /*HasStatements=*/false));

    StructuredTree ImplicitRet;
    ImplicitRet.setRoot(ImplicitRet.addNode(treeBasicBlock(0, {500})));
    CFExpr BuiltRet =
        buildTreeChecked("tree_terminal_return_implicit", ImplicitRet, RetCfg);
    expectEquivalent("tree_terminal_return_implicit", BuiltRet,
                     CFExpr::Seq(CFExpr::Action(0), CFExpr::Return()));

    StructuredTree ExplicitRet;
    {
      StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
      Root.Children.push_back(ExplicitRet.addNode(treeBasicBlock(0, {500})));
      Root.Children.push_back(
          ExplicitRet.addNode(treeNode(StructuredNodeKind::Return)));
      ExplicitRet.setRoot(ExplicitRet.addNode(std::move(Root)));
    }
    CFExpr BuiltExplicitRet = buildTreeChecked(
        "tree_terminal_return_explicit", ExplicitRet, RetCfg);
    expectEquivalent("tree_terminal_return_explicit", BuiltExplicitRet,
                     CFExpr::Seq(CFExpr::Action(0), CFExpr::Return()));

    StructuredTree EmptyRet;
    EmptyRet.setRoot(EmptyRet.addNode(treeBasicBlock(0, {})));
    CFExpr BuiltEmptyRet =
        buildTreeChecked("tree_terminal_return_empty", EmptyRet, RetCfg);
    expectEquivalent("tree_terminal_return_empty", BuiltEmptyRet,
                     CFExpr::Return());

    StructuredTree EmptyExplicitRet;
    {
      StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
      Root.Children.push_back(EmptyExplicitRet.addNode(treeBasicBlock(0, {})));
      Root.Children.push_back(
          EmptyExplicitRet.addNode(treeNode(StructuredNodeKind::Return)));
      EmptyExplicitRet.setRoot(EmptyExplicitRet.addNode(std::move(Root)));
    }
    CFExpr BuiltEmptyExplicitRet = buildTreeChecked(
        "tree_terminal_return_empty_explicit", EmptyExplicitRet, RetCfg);
    expectEquivalent("tree_terminal_return_empty_explicit",
                     BuiltEmptyExplicitRet, CFExpr::Return());

    StructuredTree ImplicitUnreachable;
    ImplicitUnreachable.setRoot(
        ImplicitUnreachable.addNode(treeBasicBlock(1, {501})));
    CFExpr BuiltUnreachable = buildTreeChecked(
        "tree_terminal_unreachable_implicit", ImplicitUnreachable, RetCfg);
    expectEquivalent(
        "tree_terminal_unreachable_implicit", BuiltUnreachable,
        CFExpr::Seq(CFExpr::Action(1), CFExpr::Unreachable()));

    StructuredTree ExplicitUnreachable;
    {
      StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
      Root.Children.push_back(
          ExplicitUnreachable.addNode(treeBasicBlock(1, {501})));
      Root.Children.push_back(ExplicitUnreachable.addNode(
          treeNode(StructuredNodeKind::Unreachable)));
      ExplicitUnreachable.setRoot(
          ExplicitUnreachable.addNode(std::move(Root)));
    }
    CFExpr BuiltExplicitUnreachable = buildTreeChecked(
        "tree_terminal_unreachable_explicit", ExplicitUnreachable, RetCfg);
    expectEquivalent(
        "tree_terminal_unreachable_explicit", BuiltExplicitUnreachable,
        CFExpr::Seq(CFExpr::Action(1), CFExpr::Unreachable()));

    StructuredTree EmptyUnreachable;
    EmptyUnreachable.setRoot(
        EmptyUnreachable.addNode(treeBasicBlock(1, {})));
    CFExpr BuiltEmptyUnreachable = buildTreeChecked(
        "tree_terminal_unreachable_empty", EmptyUnreachable, RetCfg);
    expectEquivalent("tree_terminal_unreachable_empty", BuiltEmptyUnreachable,
                     CFExpr::Unreachable());
  }

  {
    StructuredCFG EmptyCfg;
    StructuredTree MissingBlockTree;
    {
      StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
      Root.Children.push_back(
          MissingBlockTree.addNode(treeBasicBlock(77, {900})));
      Root.Children.push_back(
          MissingBlockTree.addNode(treeNode(StructuredNodeKind::Return)));
      MissingBlockTree.setRoot(MissingBlockTree.addNode(std::move(Root)));
    }
    CFExpr Built = buildTreeChecked("tree_missing_cfg_block",
                                    MissingBlockTree, EmptyCfg);
    expectEquivalent("tree_missing_cfg_block", Built,
                     CFExpr::Seq(CFExpr::Action(77), CFExpr::Return()));

    StructuredTree MissingBlockNoTerminal;
    MissingBlockNoTerminal.setRoot(
        MissingBlockNoTerminal.addNode(treeBasicBlock(77, {900})));
    CFExpr NoTerminal = buildTreeChecked("tree_missing_cfg_block_no_terminal",
                                         MissingBlockNoTerminal, EmptyCfg);
    expectEquivalent("tree_missing_cfg_block_no_terminal", NoTerminal,
                     CFExpr::Action(77));

    StructuredTree ExplicitTerminalOnly;
    ExplicitTerminalOnly.setRoot(ExplicitTerminalOnly.addNode(
        treeNode(StructuredNodeKind::Unreachable)));
    CFExpr TerminalOnly = buildTreeChecked(
        "tree_explicit_unreachable_only", ExplicitTerminalOnly, EmptyCfg);
    expectEquivalent("tree_explicit_unreachable_only", TerminalOnly,
                     CFExpr::Unreachable());
  }
}

void testStructuredTreeIfWhileDoWhileInfinite() {
  {
    StructuredTree Tree;
    StructuredNode IfNode = treeIf(7, InvalidNodeId, InvalidNodeId);
    IfNode.Then = Tree.addNode(treeNode(StructuredNodeKind::Return));
    IfNode.Else = Tree.addNode(treeNode(StructuredNodeKind::Unreachable));
    Tree.setRoot(Tree.addNode(std::move(IfNode)));
    StructuredCFG EmptyCfg;
    CFExpr Built = buildTreeChecked(
        "tree_if_semantic", Tree, EmptyCfg, {}, {{7, 3}}, {});
    expectEquivalent("tree_if_semantic", Built,
                     CFExpr::If(cond(3), CFExpr::Return(),
                                CFExpr::Unreachable()));
  }

  {
    StructuredTree Tree;
    StructuredNode IfNode = treeNode(StructuredNodeKind::If);
    IfNode.Condition = PayloadRef{7};
    IfNode.Children.push_back(
        Tree.addNode(treeNode(StructuredNodeKind::Return)));
    Tree.setRoot(Tree.addNode(std::move(IfNode)));
    StructuredCFG EmptyCfg;
    CFExpr Built = buildTreeChecked(
        "tree_if_children_fallback", Tree, EmptyCfg, {}, {{7, 3}}, {});
    expectEquivalent("tree_if_children_fallback", Built,
                     CFExpr::If(cond(3), CFExpr::Return(), CFExpr::Empty()));
  }

  {
    StructuredTree Tree;
    StructuredNode WhileNode = treeWhile(8, InvalidNodeId);
    StructuredNode Body = treeNode(StructuredNodeKind::Sequence);
    Body.Children.push_back(Tree.addNode(treeBasicBlock(1, {100})));
    StructuredNode IfNode = treeIf(9, InvalidNodeId, InvalidNodeId);
    IfNode.Then = Tree.addNode(treeNode(StructuredNodeKind::Break));
    IfNode.Else = Tree.addNode(treeNode(StructuredNodeKind::Sequence));
    Body.Children.push_back(Tree.addNode(std::move(IfNode)));
    WhileNode.Body = Tree.addNode(std::move(Body));
    Tree.setRoot(Tree.addNode(std::move(WhileNode)));
    StructuredCFG EmptyCfg;
    CFExpr Built = buildTreeChecked(
        "tree_while_break", Tree, EmptyCfg, {}, {{8, 4}, {9, 5}}, {});
    expectEquivalent(
        "tree_while_break", Built,
        CFExpr::While(cond(4),
                      CFExpr::Seq(CFExpr::Action(1),
                                  CFExpr::If(cond(5), CFExpr::Break(),
                                             CFExpr::Empty()))));
  }

  {
    StructuredTree Tree;
    StructuredNode WhileNode = treeWhile(8, InvalidNodeId);
    StructuredNode Body = treeNode(StructuredNodeKind::Sequence);
    StructuredNode IfNode = treeIf(9, InvalidNodeId, InvalidNodeId);
    IfNode.Then = Tree.addNode(treeNode(StructuredNodeKind::Continue));
    IfNode.Else = Tree.addNode(treeNode(StructuredNodeKind::Sequence));
    Body.Children.push_back(Tree.addNode(std::move(IfNode)));
    Body.Children.push_back(Tree.addNode(treeBasicBlock(1, {100})));
    WhileNode.Body = Tree.addNode(std::move(Body));
    Tree.setRoot(Tree.addNode(std::move(WhileNode)));
    StructuredCFG EmptyCfg;
    CFExpr Built = buildTreeChecked(
        "tree_while_continue", Tree, EmptyCfg, {}, {{8, 4}, {9, 5}}, {});
    expectEquivalent(
        "tree_while_continue", Built,
        CFExpr::While(cond(4),
                      CFExpr::Seq(
                          CFExpr::If(cond(5), CFExpr::Continue(),
                                     CFExpr::Empty()),
                          CFExpr::Action(1))));
  }

  {
    StructuredTree Tree;
    StructuredNode DoWhileNode = treeDoWhile(10, InvalidNodeId);
    StructuredNode Body = treeNode(StructuredNodeKind::Sequence);
    Body.Children.push_back(Tree.addNode(treeBasicBlock(3, {300})));
    StructuredNode ContinueIf = treeIf(11, InvalidNodeId, InvalidNodeId);
    ContinueIf.Then =
        Tree.addNode(treeNode(StructuredNodeKind::Continue));
    ContinueIf.Else = Tree.addNode(treeNode(StructuredNodeKind::Sequence));
    Body.Children.push_back(Tree.addNode(std::move(ContinueIf)));
    StructuredNode BreakIf = treeIf(12, InvalidNodeId, InvalidNodeId);
    BreakIf.Then = Tree.addNode(treeNode(StructuredNodeKind::Break));
    BreakIf.Else = Tree.addNode(treeNode(StructuredNodeKind::Sequence));
    Body.Children.push_back(Tree.addNode(std::move(BreakIf)));
    DoWhileNode.Body = Tree.addNode(std::move(Body));
    Tree.setRoot(Tree.addNode(std::move(DoWhileNode)));
    StructuredCFG EmptyCfg;
    CFExpr Built = buildTreeChecked(
        "tree_do_while_break_continue", Tree, EmptyCfg, {},
        {{10, 6}, {11, 7}, {12, 8}}, {});
    expectEquivalent(
        "tree_do_while_break_continue", Built,
        CFExpr::DoWhile(
            CFExpr::Seq(
                CFExpr::Action(3),
                CFExpr::If(cond(7), CFExpr::Continue(), CFExpr::Empty()),
                CFExpr::If(cond(8), CFExpr::Break(), CFExpr::Empty())),
            cond(6)));
  }

  {
    StructuredTree Tree;
    StructuredNode Loop = treeNode(StructuredNodeKind::InfiniteLoop);
    StructuredNode Body = treeNode(StructuredNodeKind::Sequence);
    Body.Children.push_back(Tree.addNode(treeBasicBlock(2, {200})));
    StructuredNode BreakIf = treeIf(11, InvalidNodeId, InvalidNodeId);
    BreakIf.Then = Tree.addNode(treeNode(StructuredNodeKind::Break));
    BreakIf.Else = Tree.addNode(treeNode(StructuredNodeKind::Sequence));
    Body.Children.push_back(Tree.addNode(std::move(BreakIf)));
    StructuredNode ContinueIf = treeIf(12, InvalidNodeId, InvalidNodeId);
    ContinueIf.Then =
        Tree.addNode(treeNode(StructuredNodeKind::Continue));
    ContinueIf.Else = Tree.addNode(treeNode(StructuredNodeKind::Sequence));
    Body.Children.push_back(Tree.addNode(std::move(ContinueIf)));
    Loop.Body = Tree.addNode(std::move(Body));
    Tree.setRoot(Tree.addNode(std::move(Loop)));
    StructuredCFG EmptyCfg;
    CFExpr Built = buildTreeChecked(
        "tree_infinite_loop", Tree, EmptyCfg, {}, {{11, 7}, {12, 8}}, {});
    expectEquivalent(
        "tree_infinite_loop", Built,
        CFExpr::While(
            BoolExpr::True(),
            CFExpr::Seq(
                CFExpr::Action(2),
                CFExpr::If(cond(7), CFExpr::Break(), CFExpr::Empty()),
                CFExpr::If(cond(8), CFExpr::Continue(), CFExpr::Empty()))));
  }

  {
    StructuredTree Tree;
    StructuredNode IfNode =
        treeIf(7, InvalidNodeId, InvalidNodeId, /*Negated=*/true);
    IfNode.Then = Tree.addNode(treeNode(StructuredNodeKind::Unreachable));
    IfNode.Else = Tree.addNode(treeNode(StructuredNodeKind::Return));
    Tree.setRoot(Tree.addNode(std::move(IfNode)));
    StructuredCFG EmptyCfg;
    CFExpr Built = buildTreeChecked(
        "tree_if_negated", Tree, EmptyCfg, {}, {{7, 3}}, {});
    expectEquivalent("tree_if_negated", Built,
                     CFExpr::If(cond(3), CFExpr::Return(),
                                CFExpr::Unreachable()));
  }
}

void testStructuredTreeGotoAndLabels() {
  {
    StructuredTree Tree;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    Root.Children.push_back(Tree.addNode(treeBasicBlock(0, {100})));
    Root.Children.push_back(Tree.addNode(treeGoto(1)));
    Root.Children.push_back(Tree.addNode(treeLabel(1)));
    Root.Children.push_back(Tree.addNode(treeNode(StructuredNodeKind::Return)));
    Tree.setRoot(Tree.addNode(std::move(Root)));
    StructuredCFG EmptyCfg;
    CFExpr Built =
        buildTreeChecked("tree_goto_explicit_label", Tree, EmptyCfg);
    expectEquivalent(
        "tree_goto_explicit_label", Built,
        CFExpr::Seq(CFExpr::Action(0), CFExpr::Goto(0), CFExpr::Label(0),
                    CFExpr::Return()));
  }

  {
    StructuredTree Tree;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    Root.Children.push_back(Tree.addNode(treeLabel(1)));
    Root.Children.push_back(Tree.addNode(treeBasicBlock(0, {100})));
    Root.Children.push_back(Tree.addNode(treeLabel(1)));
    Root.Children.push_back(Tree.addNode(treeNode(StructuredNodeKind::Return)));
    Tree.setRoot(Tree.addNode(std::move(Root)));
    StructuredCFG EmptyCfg;
    CFExpr Built =
        buildTreeChecked("tree_duplicate_label_dedup", Tree, EmptyCfg);
    expectEquivalent("tree_duplicate_label_dedup", Built,
                     CFExpr::Seq(CFExpr::Label(0), CFExpr::Action(0),
                                 CFExpr::Return()));
  }

  {
    StructuredTree Tree;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    Root.Children.push_back(Tree.addNode(treeBasicBlock(0, {100})));
    Root.Children.push_back(Tree.addNode(treeGoto(1)));
    Root.Children.push_back(Tree.addNode(treeBasicBlock(1, {200})));
    Root.Children.push_back(Tree.addNode(treeNode(StructuredNodeKind::Return)));
    Tree.setRoot(Tree.addNode(std::move(Root)));
    StructuredCFG EmptyCfg;
    CFExpr Built =
        buildTreeChecked("tree_goto_implicit_label", Tree, EmptyCfg);
    expectEquivalent(
        "tree_goto_implicit_label", Built,
        CFExpr::Seq(CFExpr::Action(0), CFExpr::Goto(0), CFExpr::Label(0),
                    CFExpr::Action(1), CFExpr::Return()));
  }

  {
    StructuredTree Tree;
    StructuredNode Body = treeNode(StructuredNodeKind::Sequence);
    Body.Children.push_back(Tree.addNode(treeBasicBlock(0, {100})));
    StructuredNode GotoIf = treeIf(21, InvalidNodeId, InvalidNodeId);
    GotoIf.Then = Tree.addNode(treeGoto(1));
    GotoIf.Else = Tree.addNode(treeNode(StructuredNodeKind::Sequence));
    Body.Children.push_back(Tree.addNode(std::move(GotoIf)));
    StructuredNode Loop = treeDoWhile(20, InvalidNodeId);
    Loop.Block = 1;
    Loop.Body = Tree.addNode(std::move(Body));
    Tree.setRoot(Tree.addNode(std::move(Loop)));
    StructuredCFG EmptyCfg;
    CFExpr Built = buildTreeChecked(
        "tree_do_while_implicit_label", Tree, EmptyCfg, {},
        {{20, 0}, {21, 1}}, {});
    expectEquivalent("tree_do_while_implicit_label", Built,
                     CFExpr::DoWhile(CFExpr::Action(0), cond(0)));
  }
}

void testStructuredTreeTopLevelTargetedBreakContinue() {
  StructuredCFG EmptyCfg;

  {
    StructuredTree Tree;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    StructuredNode BreakNode = treeNode(StructuredNodeKind::Break);
    BreakNode.Target = 1;
    Root.Children.push_back(Tree.addNode(std::move(BreakNode)));
    Root.Children.push_back(Tree.addNode(treeLabel(1)));
    Root.Children.push_back(Tree.addNode(treeNode(StructuredNodeKind::Return)));
    Tree.setRoot(Tree.addNode(std::move(Root)));

    CFExpr Built =
        buildTreeChecked("tree_top_level_targeted_break", Tree, EmptyCfg);
    check(Built.Kind == CFExpr::Kind::Seq && Built.Children.size() == 3 &&
              Built.Children[0].Kind == CFExpr::Kind::Goto &&
              Built.Children[0].LabelValue == 0 &&
              Built.Children[1].Kind == CFExpr::Kind::Label &&
              Built.Children[1].LabelValue == 0 &&
              Built.Children[2].Kind == CFExpr::Kind::Return,
          "tree_top_level_targeted_break: expected Goto(0)/Label(0)/Return");
    expectEquivalent(
        "tree_top_level_targeted_break", Built,
        CFExpr::Seq(CFExpr::Goto(0), CFExpr::Label(0), CFExpr::Return()));
    expectEquivalent("tree_top_level_targeted_break_vs_return", Built,
                     CFExpr::Return());
  }

  {
    StructuredTree Tree;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    StructuredNode ContinueNode = treeNode(StructuredNodeKind::Continue);
    ContinueNode.Target = 1;
    Root.Children.push_back(Tree.addNode(std::move(ContinueNode)));
    Root.Children.push_back(Tree.addNode(treeLabel(1)));
    Root.Children.push_back(Tree.addNode(treeNode(StructuredNodeKind::Return)));
    Tree.setRoot(Tree.addNode(std::move(Root)));

    CFExpr Built =
        buildTreeChecked("tree_top_level_targeted_continue", Tree, EmptyCfg);
    check(Built.Kind == CFExpr::Kind::Seq && Built.Children.size() == 3 &&
              Built.Children[0].Kind == CFExpr::Kind::Goto &&
              Built.Children[0].LabelValue == 0 &&
              Built.Children[1].Kind == CFExpr::Kind::Label &&
              Built.Children[1].LabelValue == 0 &&
              Built.Children[2].Kind == CFExpr::Kind::Return,
          "tree_top_level_targeted_continue: expected Goto(0)/Label(0)/"
          "Return");
    expectEquivalent(
        "tree_top_level_targeted_continue", Built,
        CFExpr::Seq(CFExpr::Goto(0), CFExpr::Label(0), CFExpr::Return()));
    expectEquivalent("tree_top_level_targeted_continue_vs_return", Built,
                     CFExpr::Return());
  }

  {
    StructuredTree Tree;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    StructuredNode BreakNode = treeNode(StructuredNodeKind::Break);
    BreakNode.Target = 1;
    Root.Children.push_back(Tree.addNode(std::move(BreakNode)));
    Root.Children.push_back(Tree.addNode(treeBasicBlock(1, {200})));
    Root.Children.push_back(Tree.addNode(treeNode(StructuredNodeKind::Return)));
    Tree.setRoot(Tree.addNode(std::move(Root)));

    CFExpr Built = buildTreeChecked(
        "tree_top_level_targeted_break_implicit_label", Tree, EmptyCfg);
    expectEquivalent(
        "tree_top_level_targeted_break_implicit_label", Built,
        CFExpr::Seq(CFExpr::Goto(0), CFExpr::Label(0), CFExpr::Action(1),
                    CFExpr::Return()));
  }

  {
    StructuredTree Tree;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    Root.Children.push_back(Tree.addNode(treeNode(StructuredNodeKind::Break)));
    Root.Children.push_back(Tree.addNode(treeNode(StructuredNodeKind::Return)));
    Tree.setRoot(Tree.addNode(std::move(Root)));
    expectTreeBuildError("tree_break_outside_loop_invalid_target", Tree,
                         EmptyCfg, "break outside loop or switch");
  }

  {
    StructuredTree Tree;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    Root.Children.push_back(
        Tree.addNode(treeNode(StructuredNodeKind::Continue)));
    Root.Children.push_back(Tree.addNode(treeNode(StructuredNodeKind::Return)));
    Tree.setRoot(Tree.addNode(std::move(Root)));
    expectTreeBuildError("tree_continue_outside_loop_invalid_target", Tree,
                         EmptyCfg, "continue outside loop");
  }

  {
    StructuredTree Tree;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    StructuredNode BreakNode = treeNode(StructuredNodeKind::Break);
    BreakNode.Target = 42;
    Root.Children.push_back(Tree.addNode(std::move(BreakNode)));
    Root.Children.push_back(Tree.addNode(treeNode(StructuredNodeKind::Return)));
    Tree.setRoot(Tree.addNode(std::move(Root)));
    expectTreeBuildError("tree_break_outside_loop_undefined_target", Tree,
                         EmptyCfg, "undefined goto target block");
  }

  {
    StructuredTree Tree;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    StructuredNode ContinueNode = treeNode(StructuredNodeKind::Continue);
    ContinueNode.Target = 42;
    Root.Children.push_back(Tree.addNode(std::move(ContinueNode)));
    Root.Children.push_back(Tree.addNode(treeNode(StructuredNodeKind::Return)));
    Tree.setRoot(Tree.addNode(std::move(Root)));
    expectTreeBuildError("tree_continue_outside_loop_undefined_target", Tree,
                         EmptyCfg, "undefined goto target block");
  }
}

void testStructuredTreeSwitchBreakSemantics() {
  StructuredTree Tree;
  StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
  Root.Children.push_back(Tree.addNode(treeBasicBlock(7, {700})));

  StructuredNode CaseBody = treeNode(StructuredNodeKind::Sequence);
  CaseBody.Children.push_back(Tree.addNode(treeBasicBlock(8, {800})));
  StructuredNode EarlyBreakIf = treeIf(52, InvalidNodeId, InvalidNodeId);
  EarlyBreakIf.Then = Tree.addNode(treeNode(StructuredNodeKind::Break));
  EarlyBreakIf.Else = Tree.addNode(treeNode(StructuredNodeKind::Sequence));
  CaseBody.Children.push_back(Tree.addNode(std::move(EarlyBreakIf)));
  CaseBody.Children.push_back(Tree.addNode(treeBasicBlock(9, {900})));
  CaseBody.Children.push_back(Tree.addNode(treeNode(StructuredNodeKind::Break)));
  NodeId CaseBodyId = Tree.addNode(std::move(CaseBody));

  StructuredNode DefaultBody = treeNode(StructuredNodeKind::Sequence);
  DefaultBody.Children.push_back(Tree.addNode(treeBasicBlock(10, {1000})));
  DefaultBody.Children.push_back(
      Tree.addNode(treeNode(StructuredNodeKind::Return)));
  NodeId DefaultBodyId = Tree.addNode(std::move(DefaultBody));

  StructuredNode SwitchNode = treeNode(StructuredNodeKind::Switch);
  SwitchNode.Condition = PayloadRef{50};
  SwitchNode.StructuredCases.push_back(
      {PayloadRef{51}, InvalidBlockId, CaseBodyId});
  SwitchNode.Default = DefaultBodyId;
  Root.Children.push_back(Tree.addNode(std::move(SwitchNode)));
  Tree.setRoot(Tree.addNode(std::move(Root)));

  StructuredCFG EmptyCfg;
  std::map<BlockId, ActionId> Actions = {
      {7, 10}, {8, 20}, {9, 30}, {10, 40}};
  CFExpr Built = buildTreeChecked("tree_switch_breaks", Tree, EmptyCfg,
                                  Actions, {{52, 5}}, {{50, 6}});
  CFExpr Expected = CFExpr::Seq(
      CFExpr::Action(10),
      CFExpr::Seq(
          CFExpr::Switch(
              6,
              {{51, CFExpr::Seq(CFExpr::Action(20),
                                CFExpr::If(cond(5), CFExpr::Goto(0),
                                           CFExpr::Empty()),
                                CFExpr::Action(30), CFExpr::Goto(0))}},
              CFExpr::Seq(CFExpr::Action(40), CFExpr::Return())),
          CFExpr::Label(0)));
  expectEquivalent("tree_switch_breaks", Built, Expected,
                   VerifyMode::LocalRegion);
}

void testStructuredTreeCustomMappingsAndDefaults() {
  {
    StructuredTree Tree;
    Tree.setRoot(Tree.addNode(treeBasicBlock(5, {700})));
    StructuredCFG Cfg;
    Cfg.addBlock(
        makeCFGBlock(5, {}, TerminatorKind::Return, /*HasStatements=*/false));
    CFExpr Built = buildFromStructuredTree(Tree, Cfg);
    expectEquivalent("tree_default_arguments", Built,
                     CFExpr::Seq(CFExpr::Action(5), CFExpr::Return()));
  }

  {
    StructuredCFG Cfg;
    Cfg.addBlock(makeBranchBlock(0, {1, 2}, 77, false));
    Cfg.addBlock(makeCFGBlock(1, {}, TerminatorKind::Return, true));
    Cfg.addBlock(makeCFGBlock(2, {}, TerminatorKind::Return, true));
    StructuredTree Tree;
    StructuredNode IfNode = treeNode(StructuredNodeKind::If, 0);
    IfNode.Condition = PayloadRef{77};
    IfNode.Then = Tree.addNode(treeBasicBlock(1, {1001}));
    IfNode.Else = Tree.addNode(treeBasicBlock(2, {1002}));
    Tree.setRoot(Tree.addNode(std::move(IfNode)));
    std::map<BlockId, ActionId> Actions = {{1, 11}, {2, 22}};
    std::map<PayloadId, CondId> CondIds = {{77, 9}};
    CFExpr Built = buildTreeChecked("tree_custom_condition_actions", Tree, Cfg,
                                    Actions, CondIds);
    CFExpr Expected = CFExpr::If(
        cond(9), CFExpr::Seq(CFExpr::Action(11), CFExpr::Return()),
        CFExpr::Seq(CFExpr::Action(22), CFExpr::Return()));
    expectEquivalent("tree_custom_condition_actions", Built, Expected);
  }

  {
    StructuredTree Tree;
    StructuredNode CaseBody = treeNode(StructuredNodeKind::Sequence);
    CaseBody.Children.push_back(
        Tree.addNode(treeNode(StructuredNodeKind::Return)));
    StructuredNode SwitchNode = treeNode(StructuredNodeKind::Switch);
    SwitchNode.Condition = PayloadRef{88};
    SwitchNode.StructuredCases.push_back(
        {PayloadRef{99}, InvalidBlockId, Tree.addNode(std::move(CaseBody))});
    Tree.setRoot(Tree.addNode(std::move(SwitchNode)));
    StructuredCFG EmptyCfg;
    CFExpr Built = buildTreeChecked("tree_custom_switch_id", Tree, EmptyCfg,
                                    {}, {}, {{88, 3}});
    CFExpr Expected = CFExpr::Seq(
        CFExpr::Switch(3, {{99, CFExpr::Return()}}, CFExpr::Empty()),
        CFExpr::Label(0));
    expectEquivalent("tree_custom_switch_id", Built, Expected,
                     VerifyMode::LocalRegion);
  }
}

struct CopiedTreeFixture {
  StructuredCFG OriginalCfg;
  StructuredCFG PostCfg;
  StructuredTree Tree;
  BlockId Entry = 0;
};

CopiedTreeFixture makeCopiedBranchSwitchFixture(bool UseOrigin) {
  CopiedTreeFixture Fixture;
  StructuredCFG &Cfg = Fixture.PostCfg;

  CFGBlock Branch;
  Branch.Id = 0;
  Branch.Terminator = TerminatorKind::Branch;
  Branch.Condition = PayloadRef{50};
  Branch.Statements.push_back(PayloadRef{100});
  Branch.Successors = {1, 2};
  Cfg.addBlock(std::move(Branch));
  Cfg.addBlock(makeCFGBlock(1, {3}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(2, {3}, TerminatorKind::Fallthrough, true));

  CFGBlock Switch;
  Switch.Id = 3;
  Switch.Terminator = TerminatorKind::Switch;
  Switch.Condition = PayloadRef{51};
  Switch.Statements.push_back(PayloadRef{103});
  Switch.Successors = {4, 5}; // default first
  Switch.Cases.push_back(
      {PayloadRef{52}, 5, std::int64_t{-7}});
  Cfg.addBlock(std::move(Switch));
  Cfg.addBlock(makeCFGBlock(4, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeCFGBlock(5, {}, TerminatorKind::Return, true));
  Fixture.OriginalCfg = Cfg;

  BlockId CopyBranch = Cfg.duplicateBlock(0, {1, 2});
  BlockId CopySwitch = Cfg.duplicateBlock(3, {4, 5});
  check(CopyBranch != InvalidBlockId && CopySwitch != InvalidBlockId,
        "copied_tree_fixture: duplicateBlock failed");
  if (CopyBranch == InvalidBlockId || CopySwitch == InvalidBlockId) {
    return Fixture;
  }

  const PayloadId NewStmtBranch = 2000;
  const PayloadId NewCondBranch = 2001;
  const PayloadId NewStmtSwitch = 2002;
  const PayloadId NewCondSwitch = 2003;
  const PayloadId NewCaseValue = 2004;
  auto LinkPayload = [&](PayloadId NewId, PayloadId OldId) {
    if (UseOrigin) {
      Cfg.setPayloadOrigin(NewId, OldId);
    } else {
      const std::size_t Key = 4000 + static_cast<std::size_t>(OldId);
      Cfg.setPayloadKey(NewId, Key);
      Cfg.setPayloadKey(OldId, Key);
    }
  };
  LinkPayload(NewStmtBranch, 100);
  LinkPayload(NewCondBranch, 50);
  LinkPayload(NewStmtSwitch, 103);
  LinkPayload(NewCondSwitch, 51);
  LinkPayload(NewCaseValue, 52);

  StructuredTree &Tree = Fixture.Tree;
  StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
  Root.Children.push_back(
      Tree.addNode(treeBasicBlock(CopyBranch, {NewStmtBranch})));
  StructuredNode IfNode =
      treeIf(NewCondBranch, InvalidNodeId, InvalidNodeId, false, CopyBranch);
  IfNode.Then = Tree.addNode(treeGoto(1));
  IfNode.Else = Tree.addNode(treeGoto(2));
  Root.Children.push_back(Tree.addNode(std::move(IfNode)));
  Root.Children.push_back(Tree.addNode(treeLabel(1)));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(1, {1001})));
  Root.Children.push_back(Tree.addNode(treeGoto(3)));
  Root.Children.push_back(Tree.addNode(treeLabel(2)));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(2, {1002})));
  Root.Children.push_back(Tree.addNode(treeGoto(3)));
  Root.Children.push_back(Tree.addNode(treeLabel(3)));
  Root.Children.push_back(
      Tree.addNode(treeBasicBlock(CopySwitch, {NewStmtSwitch})));
  StructuredNode SwitchNode = treeNode(StructuredNodeKind::Switch, CopySwitch);
  SwitchNode.Condition = PayloadRef{NewCondSwitch};
  SwitchNode.StructuredCases.push_back(
      {PayloadRef{NewCaseValue}, 5, Tree.addNode(treeGoto(5))});
  SwitchNode.Default = Tree.addNode(treeGoto(4));
  Root.Children.push_back(Tree.addNode(std::move(SwitchNode)));
  Root.Children.push_back(Tree.addNode(treeLabel(4)));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(4, {1004})));
  Root.Children.push_back(Tree.addNode(treeLabel(5)));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(5, {1005})));
  Tree.setRoot(Tree.addNode(std::move(Root)));
  return Fixture;
}

void testVerifyTreeCopiedPayloadOrigins() {
  CopiedTreeFixture Fixture = makeCopiedBranchSwitchFixture(true);
  expectStructuredTreeEquivalent("tree_copied_payload_origins",
                                 Fixture.OriginalCfg, Fixture.Entry,
                                 Fixture.PostCfg,
                                 Fixture.Tree, VerifyMode::WholeFunction);
}

void testVerifyTreeCopiedPayloadKeys() {
  CopiedTreeFixture Fixture = makeCopiedBranchSwitchFixture(false);
  expectStructuredTreeNotEquivalent("tree_copied_payload_keys_do_not_merge",
                                    Fixture.OriginalCfg, Fixture.Entry,
                                    Fixture.PostCfg, Fixture.Tree,
                                    VerifyMode::WholeFunction);
}

void testVerifyTreeSwitchFallbackCaseKeyCanonical() {
  StructuredCFG OriginalCfg;
  {
    CFGBlock Switch;
    Switch.Id = 0;
    Switch.Terminator = TerminatorKind::Switch;
    Switch.Condition = PayloadRef{60};
    Switch.Successors = {3, 1, 2};
    Switch.Cases.push_back({PayloadRef{61}, 1});
    Switch.Cases.push_back({PayloadRef{62}, 2});
    OriginalCfg.addBlock(std::move(Switch));
  }
  OriginalCfg.addBlock(
      makeCFGBlock(1, {3}, TerminatorKind::Fallthrough, true));
  OriginalCfg.addBlock(
      makeCFGBlock(2, {3}, TerminatorKind::Fallthrough, true));
  OriginalCfg.addBlock(makeCFGBlock(3, {}, TerminatorKind::Return, true));

  StructuredCFG PostCfg = OriginalCfg;
  PostCfg.setPayloadOrigin(2061, 61);
  PostCfg.setPayloadOrigin(2062, 62);

  StructuredTree Tree;
  StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
  StructuredNode SwitchNode = treeNode(StructuredNodeKind::Switch, 0);
  SwitchNode.Condition = PayloadRef{60};
  SwitchNode.StructuredCases.push_back(
      {PayloadRef{2061}, 1, Tree.addNode(treeGoto(1))});
  SwitchNode.StructuredCases.push_back(
      {PayloadRef{2062}, 2, Tree.addNode(treeGoto(2))});
  SwitchNode.Default = Tree.addNode(treeGoto(3));
  Root.Children.push_back(Tree.addNode(std::move(SwitchNode)));
  Root.Children.push_back(Tree.addNode(treeLabel(1)));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(1, {1001})));
  Root.Children.push_back(Tree.addNode(treeGoto(3)));
  Root.Children.push_back(Tree.addNode(treeLabel(2)));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(2, {1002})));
  Root.Children.push_back(Tree.addNode(treeGoto(3)));
  Root.Children.push_back(Tree.addNode(treeLabel(3)));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(3, {1003})));
  Tree.setRoot(Tree.addNode(std::move(Root)));

  expectStructuredTreeEquivalent(
      "tree_switch_fallback_case_key_canonical", OriginalCfg, 0, PostCfg, Tree,
      VerifyMode::WholeFunction);
}

void testVerifyTreeCounterexampleBareGoto() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 2}, 1, false));
  Cfg.addBlock(makeCFGBlock(1, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeCFGBlock(2, {}, TerminatorKind::Return, true));

  StructuredTree Tree;
  StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
  Root.Children.push_back(Tree.addNode(treeGoto(1)));
  Root.Children.push_back(Tree.addNode(treeLabel(1)));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(1, {1001})));
  Tree.setRoot(Tree.addNode(std::move(Root)));

  VerifyResult Result = expectStructuredTreeNotEquivalent(
      "tree_missing_if_bare_goto", Cfg, 0, Cfg, Tree);
  if (Result.Witness) {
    check(Result.Witness->LhsActionSequence !=
              Result.Witness->RhsActionSequence ||
              Result.Witness->Steps.back().Divergence.find("executes action") !=
                  std::string::npos,
          "tree_missing_if_bare_goto: expected action divergence");
  }
}

void testVerifyTreeLoopWrongUnreachableExit() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 2}, 10, false));
  Cfg.addBlock(makeCFGBlock(1, {0}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(2, {}, TerminatorKind::Return, true));
  CFGBlock UnreachableTail =
      makeCFGBlock(3, {}, TerminatorKind::Unreachable, false);
  UnreachableTail.Statements.push_back(PayloadRef{1002});
  Cfg.addBlock(std::move(UnreachableTail));

  StructuredTree Tree;
  StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
  StructuredNode Loop = treeWhile(10, InvalidNodeId, false, 0);
  Loop.Body = Tree.addNode(treeBasicBlock(1, {1001}));
  Root.Children.push_back(Tree.addNode(std::move(Loop)));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(3, {1002})));
  Tree.setRoot(Tree.addNode(std::move(Root)));

  VerifyResult Result = expectStructuredTreeNotEquivalent(
      "tree_loop_wrong_unreachable_exit", Cfg, 0, Cfg, Tree,
      VerifyMode::LocalRegion);
  if (Result.Witness && !Result.Witness->Steps.empty()) {
    const CounterexampleStep &Final = Result.Witness->Steps.back();
    check(Final.Divergence.find("unreachable") != std::string::npos,
          "tree_loop_wrong_unreachable_exit: divergence should mention "
          "unreachable: '" +
              Final.Divergence + "'");
    check(Final.Divergence.find("return") != std::string::npos,
          "tree_loop_wrong_unreachable_exit: divergence should mention "
          "return: '" +
              Final.Divergence + "'");
    check(!Final.Conditions.cond(0),
          "tree_loop_wrong_unreachable_exit: expected loop exit condition "
          "false");
  }
}

void testVerifyTreeConditionNegationWrong() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 2}, 1, false));
  Cfg.addBlock(makeCFGBlock(1, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeCFGBlock(2, {}, TerminatorKind::Return, true));

  StructuredTree Tree;
  StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
  StructuredNode IfNode =
      treeIf(1, InvalidNodeId, InvalidNodeId, /*Negated=*/true, 0);
  IfNode.Then = Tree.addNode(treeGoto(1));
  IfNode.Else = Tree.addNode(treeGoto(2));
  Root.Children.push_back(Tree.addNode(std::move(IfNode)));
  Root.Children.push_back(Tree.addNode(treeLabel(1)));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(1, {1001})));
  Root.Children.push_back(Tree.addNode(treeLabel(2)));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(2, {1002})));
  Tree.setRoot(Tree.addNode(std::move(Root)));

  VerifyResult Result = expectStructuredTreeNotEquivalent(
      "tree_condition_negation_wrong", Cfg, 0, Cfg, Tree);
  if (Result.Witness) {
    check(Result.Witness->LhsActionSequence !=
              Result.Witness->RhsActionSequence ||
              Result.Witness->Steps.back().Divergence.find("executes action") !=
                  std::string::npos,
          "tree_condition_negation_wrong: expected action divergence");
  }
}

void testVerifyTreeMissingLoopBreak() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 3}, 20, false));
  Cfg.addBlock(makeBranchBlock(1, {3, 2}, 21, false));
  Cfg.addBlock(makeCFGBlock(2, {0}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(3, {}, TerminatorKind::Return, true));

  auto BuildTree = [](bool WithBreak) {
    StructuredTree Tree;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    StructuredNode Loop = treeWhile(20, InvalidNodeId, false, 0);
    StructuredNode Body = treeNode(StructuredNodeKind::Sequence);
    if (WithBreak) {
      StructuredNode BreakIf = treeIf(21, InvalidNodeId, InvalidNodeId, false, 1);
      BreakIf.Then = Tree.addNode(treeNode(StructuredNodeKind::Break));
      BreakIf.Else = Tree.addNode(treeNode(StructuredNodeKind::Sequence));
      Body.Children.push_back(Tree.addNode(std::move(BreakIf)));
    }
    Body.Children.push_back(Tree.addNode(treeBasicBlock(2, {1002})));
    Loop.Body = Tree.addNode(std::move(Body));
    Root.Children.push_back(Tree.addNode(std::move(Loop)));
    Root.Children.push_back(Tree.addNode(treeBasicBlock(3, {1003})));
    Tree.setRoot(Tree.addNode(std::move(Root)));
    return Tree;
  };

  StructuredTree CorrectTree = BuildTree(true);
  expectStructuredTreeEquivalent("tree_loop_break_correct", Cfg, 0, Cfg,
                                 CorrectTree, VerifyMode::LocalRegion);
  StructuredTree MissingBreakTree = BuildTree(false);
  VerifyResult Result = expectStructuredTreeNotEquivalent(
      "tree_loop_break_missing", Cfg, 0, Cfg, MissingBreakTree,
      VerifyMode::LocalRegion);
  if (Result.Witness) {
    check(Result.Witness->LhsActionSequence !=
              Result.Witness->RhsActionSequence ||
              Result.Witness->Steps.back().Divergence.find("executes action") !=
                  std::string::npos,
          "tree_loop_break_missing: expected action divergence");
  }
}

void testVerifyTreeMissingSwitchEarlyBreak() {
  StructuredCFG Cfg;
  {
    CFGBlock Switch;
    Switch.Id = 0;
    Switch.Terminator = TerminatorKind::Switch;
    Switch.Condition = PayloadRef{30};
    Switch.Successors = {3, 1};
    Switch.Cases.push_back({PayloadRef{31}, 1, std::int64_t{-1}});
    Cfg.addBlock(std::move(Switch));
  }
  Cfg.addBlock(makeBranchBlock(1, {3, 2}, 32, false));
  Cfg.addBlock(makeCFGBlock(2, {3}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(3, {}, TerminatorKind::Return, true));

  auto BuildTree = [](bool WithEarlyBreak) {
    StructuredTree Tree;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    StructuredNode SwitchNode = treeNode(StructuredNodeKind::Switch, 0);
    SwitchNode.Condition = PayloadRef{30};
    StructuredNode CaseBody = treeNode(StructuredNodeKind::Sequence);
    if (WithEarlyBreak) {
      StructuredNode BreakIf = treeIf(32, InvalidNodeId, InvalidNodeId, false, 1);
      BreakIf.Then = Tree.addNode(treeNode(StructuredNodeKind::Break));
      BreakIf.Else = Tree.addNode(treeNode(StructuredNodeKind::Sequence));
      CaseBody.Children.push_back(Tree.addNode(std::move(BreakIf)));
    }
    CaseBody.Children.push_back(Tree.addNode(treeBasicBlock(2, {1002})));
    CaseBody.Children.push_back(Tree.addNode(treeNode(StructuredNodeKind::Break)));
    SwitchNode.StructuredCases.push_back(
        {PayloadRef{31}, 1, Tree.addNode(std::move(CaseBody))});
    SwitchNode.Default =
        Tree.addNode(treeNode(StructuredNodeKind::Sequence));
    Root.Children.push_back(Tree.addNode(std::move(SwitchNode)));
    Root.Children.push_back(Tree.addNode(treeLabel(3)));
    Root.Children.push_back(Tree.addNode(treeBasicBlock(3, {1003})));
    Tree.setRoot(Tree.addNode(std::move(Root)));
    return Tree;
  };

  StructuredTree CorrectTree = BuildTree(true);
  expectStructuredTreeEquivalent("tree_switch_early_break_correct", Cfg, 0, Cfg,
                                 CorrectTree, VerifyMode::LocalRegion);
  StructuredTree MissingBreakTree = BuildTree(false);
  VerifyResult Result = expectStructuredTreeNotEquivalent(
      "tree_switch_early_break_missing", Cfg, 0, Cfg, MissingBreakTree,
      VerifyMode::LocalRegion);
  if (Result.Witness) {
    check(Result.Witness->LhsActionSequence !=
              Result.Witness->RhsActionSequence ||
              Result.Witness->Steps.back().Divergence.find("executes action") !=
                  std::string::npos,
          "tree_switch_early_break_missing: expected action divergence");
  }
}

void testVerifyTreeWrongSwitchCaseBranch() {
  StructuredCFG Cfg;
  {
    CFGBlock Switch;
    Switch.Id = 0;
    Switch.Terminator = TerminatorKind::Switch;
    Switch.Condition = PayloadRef{30};
    Switch.Successors = {3, 1, 2};
    Switch.Cases.push_back({PayloadRef{31}, 1, std::int64_t{1}});
    Switch.Cases.push_back({PayloadRef{32}, 2, std::int64_t{2}});
    Cfg.addBlock(std::move(Switch));
  }
  Cfg.addBlock(makeCFGBlock(1, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeCFGBlock(2, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeCFGBlock(3, {}, TerminatorKind::Return, true));

  StructuredTree Tree;
  StructuredNode SwitchNode = treeNode(StructuredNodeKind::Switch, 0);
  SwitchNode.Condition = PayloadRef{30};
  SwitchNode.StructuredCases.push_back(
      {PayloadRef{31}, 1, Tree.addNode(treeBasicBlock(2, {1002}))});
  SwitchNode.StructuredCases.push_back(
      {PayloadRef{32}, 2, Tree.addNode(treeBasicBlock(1, {1001}))});
  SwitchNode.Default = Tree.addNode(treeBasicBlock(3, {1003}));
  Tree.setRoot(Tree.addNode(std::move(SwitchNode)));

  VerifyResult Result = expectStructuredTreeNotEquivalent(
      "tree_wrong_switch_case_branch", Cfg, 0, Cfg, Tree);
  if (Result.Witness) {
    check(Result.Witness->LhsActionSequence !=
              Result.Witness->RhsActionSequence ||
              Result.Witness->Steps.back().Divergence.find("executes action") !=
                  std::string::npos,
          "tree_wrong_switch_case_branch: expected action divergence");
  }
}

void testVerifyTreeTopLevelTargetedBreak() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeCFGBlock(0, {1}, TerminatorKind::Fallthrough,
                            /*HasStatements=*/false));
  Cfg.addBlock(
      makeCFGBlock(1, {}, TerminatorKind::Return, /*HasStatements=*/false));

  StructuredTree Tree;
  StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
  Root.Children.push_back(Tree.addNode(treeLabel(0)));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(0, {})));
  StructuredNode BreakNode = treeNode(StructuredNodeKind::Break);
  BreakNode.Target = 1;
  Root.Children.push_back(Tree.addNode(std::move(BreakNode)));
  Root.Children.push_back(Tree.addNode(treeLabel(1)));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(1, {})));
  Root.Children.push_back(Tree.addNode(treeNode(StructuredNodeKind::Return)));
  Tree.setRoot(Tree.addNode(std::move(Root)));

  expectStructuredTreeEquivalent(
      "tree_top_level_targeted_break_verify", Cfg, 0, Cfg, Tree,
      VerifyMode::WholeFunction);
}

void testStructuredTreeBoundaryErrors() {
  StructuredCFG SimpleCfg;
  SimpleCfg.addBlock(
      makeCFGBlock(0, {}, TerminatorKind::Return, /*HasStatements=*/false));

  {
    StructuredTree EmptyTree;
    expectTreeBuildError("tree_missing_root", EmptyTree, SimpleCfg, "root");
    expectStructuredTreeError("tree_missing_root_verify", SimpleCfg, 0,
                              SimpleCfg, EmptyTree, "root");
  }

  {
    StructuredTree Tree;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    Root.Children.push_back(Tree.addNode(treeNode(StructuredNodeKind::Return)));
    Root.Children.push_back(99);
    Tree.setRoot(Tree.addNode(std::move(Root)));
    expectTreeBuildError("tree_missing_child", Tree, SimpleCfg, "missing");
    expectStructuredTreeError("tree_missing_child_verify", SimpleCfg, 0,
                              SimpleCfg, Tree, "missing");
  }

  {
    StructuredTree GotoInvalid;
    {
      StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
      Root.Children.push_back(
          GotoInvalid.addNode(treeGoto(InvalidBlockId)));
      Root.Children.push_back(
          GotoInvalid.addNode(treeNode(StructuredNodeKind::Return)));
      GotoInvalid.setRoot(GotoInvalid.addNode(std::move(Root)));
    }
    expectTreeBuildError("tree_goto_invalid_target", GotoInvalid, SimpleCfg,
                         "invalid target");
    expectStructuredTreeError("tree_goto_invalid_target_verify", SimpleCfg, 0,
                              SimpleCfg, GotoInvalid, "invalid target");

    StructuredTree UndefinedGoto;
    {
      StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
      Root.Children.push_back(UndefinedGoto.addNode(treeGoto(42)));
      Root.Children.push_back(
          UndefinedGoto.addNode(treeNode(StructuredNodeKind::Return)));
      UndefinedGoto.setRoot(UndefinedGoto.addNode(std::move(Root)));
    }
    expectTreeBuildError("tree_goto_undefined", UndefinedGoto, SimpleCfg,
                         "undefined goto");
    expectTreeBuildError("tree_goto_undefined_block_id", UndefinedGoto,
                         SimpleCfg, "42");
    expectStructuredTreeError("tree_goto_undefined_verify", SimpleCfg, 0,
                              SimpleCfg, UndefinedGoto, "undefined goto");

    StructuredTree InvalidLabel;
    {
      StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
      Root.Children.push_back(
          InvalidLabel.addNode(treeLabel(InvalidBlockId)));
      Root.Children.push_back(
          InvalidLabel.addNode(treeNode(StructuredNodeKind::Return)));
      InvalidLabel.setRoot(InvalidLabel.addNode(std::move(Root)));
    }
    expectTreeBuildError("tree_label_invalid_block", InvalidLabel, SimpleCfg,
                         "invalid block");
    expectStructuredTreeError("tree_label_invalid_block_verify", SimpleCfg, 0,
                              SimpleCfg, InvalidLabel, "invalid block");
  }

  {
    StructuredTree IfMissing;
    StructuredNode IfNode = treeNode(StructuredNodeKind::If);
    IfNode.Then =
        IfMissing.addNode(treeNode(StructuredNodeKind::Return));
    IfMissing.setRoot(IfMissing.addNode(std::move(IfNode)));
    expectTreeBuildError("tree_if_missing_condition", IfMissing, SimpleCfg,
                         "condition");
    expectStructuredTreeError("tree_if_missing_condition_verify", SimpleCfg, 0,
                              SimpleCfg, IfMissing, "condition");

    StructuredTree SwitchMissing;
    StructuredNode SwitchNode = treeNode(StructuredNodeKind::Switch);
    SwitchNode.StructuredCases.push_back(
        {PayloadRef{60}, InvalidBlockId,
         SwitchMissing.addNode(treeNode(StructuredNodeKind::Return))});
    SwitchMissing.setRoot(SwitchMissing.addNode(std::move(SwitchNode)));
    expectTreeBuildError("tree_switch_missing_condition", SwitchMissing,
                         SimpleCfg, "condition");
    expectStructuredTreeError("tree_switch_missing_condition_verify",
                              SimpleCfg, 0, SimpleCfg, SwitchMissing,
                              "condition");
  }

  {
    StructuredTree DuplicateKeyTree;
    NodeId Body = DuplicateKeyTree.addNode(
        treeNode(StructuredNodeKind::Return));
    StructuredNode SwitchNode = treeNode(StructuredNodeKind::Switch);
    SwitchNode.Condition = PayloadRef{50};
    SwitchNode.StructuredCases.push_back(
        {PayloadRef{51}, InvalidBlockId, Body});
    SwitchNode.StructuredCases.push_back(
        {PayloadRef{52}, InvalidBlockId, Body});
    SwitchNode.Cases.push_back({PayloadRef{51}, InvalidBlockId, 5});
    SwitchNode.Cases.push_back({PayloadRef{52}, InvalidBlockId, 5});
    DuplicateKeyTree.setRoot(
        DuplicateKeyTree.addNode(std::move(SwitchNode)));
    expectTreeBuildError("tree_duplicate_switch_key", DuplicateKeyTree,
                         SimpleCfg, "duplicate switch case key");
    expectStructuredTreeError("tree_duplicate_switch_key_verify", SimpleCfg, 0,
                              SimpleCfg, DuplicateKeyTree,
                              "duplicate switch case key");
  }

  {
    StructuredTree CycleTree;
    NodeId A = CycleTree.addNode(treeNode(StructuredNodeKind::Sequence));
    NodeId B = CycleTree.addNode(treeNode(StructuredNodeKind::Sequence));
    CycleTree.nodes()[A].Children.push_back(B);
    CycleTree.nodes()[B].Children.push_back(A);
    CycleTree.setRoot(A);
    expectTreeBuildError("tree_cycle", CycleTree, SimpleCfg, "cycle");
    expectStructuredTreeError("tree_cycle_verify", SimpleCfg, 0, SimpleCfg,
                              CycleTree, "cycle");
  }

  {
    StructuredTree DeepTree;
    NodeId Leaf = DeepTree.addNode(treeNode(StructuredNodeKind::Return));
    NodeId Current = Leaf;
    for (int I = 0; I < 1100; ++I) {
      StructuredNode Parent = treeNode(StructuredNodeKind::Sequence);
      Parent.Children.push_back(Current);
      Current = DeepTree.addNode(std::move(Parent));
    }
    DeepTree.setRoot(Current);
    expectTreeBuildError("tree_deep_nesting", DeepTree, SimpleCfg,
                         "complexity limit exceeded");
    expectStructuredTreeError("tree_deep_nesting_verify", SimpleCfg, 0,
                              SimpleCfg, DeepTree,
                              "complexity limit exceeded");
  }

  {
    StructuredTree DagTree;
    NodeId Shared =
        DagTree.addNode(treeNode(StructuredNodeKind::Sequence));
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    Root.Children.assign(200001, Shared);
    DagTree.setRoot(DagTree.addNode(std::move(Root)));
    expectTreeBuildError("tree_shared_dag_limit", DagTree, SimpleCfg,
                         "complexity limit exceeded");
    expectStructuredTreeError("tree_shared_dag_limit_verify", SimpleCfg, 0,
                              SimpleCfg, DagTree,
                              "complexity limit exceeded");
  }

  {
    StructuredTree ValidTree;
    ValidTree.setRoot(
        ValidTree.addNode(treeNode(StructuredNodeKind::Return)));
    expectStructuredTreeError("verify_original_missing_entry", SimpleCfg, 99,
                              SimpleCfg, ValidTree, "entry");
  }

  {
    StructuredTree Tree;
    NodeId Root = Tree.addNode(treeNode(StructuredNodeKind::Return));
    NodeId Orphan = Tree.addNode(treeNode(StructuredNodeKind::Sequence));
    Tree.nodes()[Orphan].Children.push_back(Orphan);
    Tree.addNode(treeBasicBlock(InvalidBlockId));
    Tree.setRoot(Root);
    CFExpr Built =
        buildTreeChecked("tree_ignore_orphan_nodes", Tree, SimpleCfg);
    expectEquivalent("tree_ignore_orphan_nodes", Built,
                     CFExpr::Return());
    expectStructuredTreeEquivalent("tree_ignore_orphan_nodes_verify",
                                   SimpleCfg, 0, SimpleCfg, Tree,
                                   VerifyMode::WholeFunction);
  }
}

void testRealStructurerEndToEnd() {
  struct StructurerCase {
    std::string Name;
    StructuredCFG Cfg;
    BlockId Entry = 0;
  };

  std::vector<StructurerCase> Cases;
  {
    StructurerCase Case;
    Case.Name = "multi_exit_loop";
    Case.Cfg.addBlock(makeBranchBlock(0, {1, 3}, 70, false));
    Case.Cfg.addBlock(makeBranchBlock(1, {2, 4}, 71, false));
    Case.Cfg.addBlock(
        makeCFGBlock(2, {0}, TerminatorKind::Fallthrough, true));
    Case.Cfg.addBlock(makeCFGBlock(3, {}, TerminatorKind::Return, true));
    Case.Cfg.addBlock(makeCFGBlock(4, {}, TerminatorKind::Return, true));
    Cases.push_back(std::move(Case));
  }
  {
    StructurerCase Case;
    Case.Name = "private_unreachable_loop";
    Case.Cfg.addBlock(makeBranchBlock(0, {1, 3}, 80, false));
    Case.Cfg.addBlock(makeBranchBlock(1, {2, 4}, 81, false));
    Case.Cfg.addBlock(
        makeCFGBlock(2, {0}, TerminatorKind::Fallthrough, true));
    Case.Cfg.addBlock(makeCFGBlock(3, {}, TerminatorKind::Return, true));
    Case.Cfg.addBlock(
        makeCFGBlock(4, {}, TerminatorKind::Unreachable, true));
    Cases.push_back(std::move(Case));
  }
  {
    StructurerCase Case;
    Case.Name = "diamond_if_else";
    Case.Cfg.addBlock(makeBranchBlock(0, {1, 2}, 90, false));
    Case.Cfg.addBlock(
        makeCFGBlock(1, {3}, TerminatorKind::Fallthrough, true));
    Case.Cfg.addBlock(
        makeCFGBlock(2, {3}, TerminatorKind::Fallthrough, true));
    Case.Cfg.addBlock(makeCFGBlock(3, {}, TerminatorKind::Return, true));
    Cases.push_back(std::move(Case));
  }
  {
    StructurerCase Case;
    Case.Name = "switch_cfg";
    CFGBlock Switch;
    Switch.Id = 0;
    Switch.Terminator = TerminatorKind::Switch;
    Switch.Condition = PayloadRef{100};
    Switch.Successors = {3, 1, 2}; // default first
    Switch.Cases.push_back({PayloadRef{101}, 1, std::int64_t{1}});
    Switch.Cases.push_back({PayloadRef{102}, 2, std::int64_t{2}});
    Case.Cfg.addBlock(std::move(Switch));
    Case.Cfg.addBlock(
        makeCFGBlock(1, {3}, TerminatorKind::Fallthrough, true));
    Case.Cfg.addBlock(
        makeCFGBlock(2, {3}, TerminatorKind::Fallthrough, true));
    Case.Cfg.addBlock(makeCFGBlock(3, {}, TerminatorKind::Return, true));
    Cases.push_back(std::move(Case));
  }

  check(createStructurer("phoenix") != nullptr,
        "real_structurer: phoenix registry factory unavailable");
  check(createStructurer("sailr") != nullptr,
        "real_structurer: sailr registry factory unavailable");

  for (const StructurerCase &Case : Cases) {
    for (std::string_view StructurerName : {"phoenix", "sailr"}) {
      const std::string FullName =
          Case.Name + "_" + std::string(StructurerName);
      std::unique_ptr<Structurer> Structurer =
          createStructurer(StructurerName);
      check(Structurer != nullptr,
            FullName + ": failed to create structurer");
      if (!Structurer) {
        continue;
      }
      StructuredCFG PreCfg = Case.Cfg;
      StructuredCFG PostCfg = Case.Cfg;
      StructuredTree Tree = Structurer->structure(PostCfg);
      check(Tree.root() != InvalidNodeId &&
                Tree.getNode(Tree.root()) != nullptr,
            FullName + ": structurer returned no root");
      if (Tree.root() == InvalidNodeId ||
          Tree.getNode(Tree.root()) == nullptr) {
        continue;
      }
      runRegionSimplifiers(PostCfg, Tree, Tree.root());
      expectStructuredTreeEquivalent(FullName, PreCfg, Case.Entry, PostCfg,
                                     Tree, VerifyMode::WholeFunction);
    }
  }
}

void testVerifyTreePayloadKeyDoesNotMergeStatements() {
  StructuredCFG Cfg;
  CFGBlock First;
  First.Id = 0;
  First.Terminator = TerminatorKind::Fallthrough;
  First.Successors = {1};
  First.Statements.push_back(PayloadRef{100});
  CFGBlock Second;
  Second.Id = 1;
  Second.Terminator = TerminatorKind::Return;
  Second.Statements.push_back(PayloadRef{101});
  Cfg.addBlock(std::move(First));
  Cfg.addBlock(std::move(Second));
  Cfg.setPayloadKey(100, 777);
  Cfg.setPayloadKey(101, 777);

  StructuredTree Tree;
  StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
  Root.Children.push_back(Tree.addNode(treeBasicBlock(0, {101})));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(1, {100})));
  Tree.setRoot(Tree.addNode(std::move(Root)));

  VerifyResult Result = expectStructuredTreeNotEquivalent(
      "tree_payload_key_does_not_merge_statements", Cfg, 0, Cfg, Tree,
      VerifyMode::WholeFunction);
  check(Result.Witness.has_value(),
        "tree_payload_key_does_not_merge_statements: missing witness");
}

void testVerifyTreeSAILRPostCfgMaterializeHook() {
  StructuredCFG PreCfg;
  {
    CFGBlock Entry;
    Entry.Id = 0;
    Entry.Terminator = TerminatorKind::Branch;
    Entry.Condition = PayloadRef{60};
    Entry.Statements.push_back(PayloadRef{100});
    Entry.Successors = {1, 3};
    PreCfg.addBlock(std::move(Entry));
  }
  {
    CFGBlock Switch;
    Switch.Id = 1;
    Switch.Terminator = TerminatorKind::Switch;
    Switch.Condition = PayloadRef{50};
    Switch.Statements.push_back(PayloadRef{101});
    Switch.Successors = {2, 4};
    Switch.Cases.push_back({PayloadRef{51}, 4, std::int64_t{1}});
    PreCfg.addBlock(std::move(Switch));
  }
  {
    CFGBlock Default;
    Default.Id = 2;
    Default.Terminator = TerminatorKind::Fallthrough;
    Default.Successors = {5};
    Default.Statements.push_back(PayloadRef{31});
    PreCfg.addBlock(std::move(Default));
  }
  {
    CFGBlock Rejoin;
    Rejoin.Id = 3;
    Rejoin.Terminator = TerminatorKind::Fallthrough;
    Rejoin.Successors = {2};
    Rejoin.Statements.push_back(PayloadRef{21});
    PreCfg.addBlock(std::move(Rejoin));
  }
  {
    CFGBlock Case;
    Case.Id = 4;
    Case.Terminator = TerminatorKind::Return;
    Case.Statements.push_back(PayloadRef{20});
    PreCfg.addBlock(std::move(Case));
  }
  {
    CFGBlock Ret;
    Ret.Id = 5;
    Ret.Terminator = TerminatorKind::Return;
    Ret.Statements.push_back(PayloadRef{32});
    PreCfg.addBlock(std::move(Ret));
  }

  StructuredCFG InputCfg = PreCfg;
  PayloadId NextRewritten = 20000;
  std::set<PayloadId> RewrittenPayloads;
  InputCfg.setPayloadMaterializeHook(
      [&](const PayloadMaterializeContext &, PayloadMaterializeKind Kind,
          PayloadRef Payload, std::size_t) -> std::optional<PayloadRef> {
        if (!Payload.isValid()) {
          return Payload;
        }
        if (Kind != PayloadMaterializeKind::Statement &&
            Kind != PayloadMaterializeKind::Condition &&
            Kind != PayloadMaterializeKind::SwitchCaseValue) {
          return Payload;
        }
        PayloadId NewId = NextRewritten++;
        RewrittenPayloads.insert(NewId);
        return PayloadRef{NewId};
      },
      /*SupportsPredecessorRewrite=*/true,
      /*SupportsGroupedPredecessorRewrite=*/true);

  SAILRStructurer Structurer;
  StructuredCFG PostCfg;
  StructuredTree Tree = Structurer.structure(InputCfg, &PostCfg);
  check(Tree.root() != InvalidNodeId &&
            Tree.getNode(Tree.root()) != nullptr,
        "sailr_postcfg_materialize: structurer returned no root");
  check(!RewrittenPayloads.empty(),
        "sailr_postcfg_materialize: payload materialize hook was not called");
  bool SawRewrittenInPostCfg = false;
  for (const CFGBlock &Block : PostCfg.blocks()) {
    for (PayloadRef Ref : Block.Statements) {
      if (RewrittenPayloads.count(Ref.Id) != 0) {
        SawRewrittenInPostCfg = true;
      }
    }
    if (const CFGBlock *Body = PostCfg.getBodyBlock(Block.Id)) {
      for (PayloadRef Ref : Body->Statements) {
        if (RewrittenPayloads.count(Ref.Id) != 0) {
          SawRewrittenInPostCfg = true;
        }
      }
    }
  }
  check(SawRewrittenInPostCfg, "sailr_postcfg_materialize: PostCfg does not "
                               "contain rewritten payload ids");
  runRegionSimplifiers(InputCfg, Tree, Tree.root());
  check(Tree.root() != InvalidNodeId && Tree.getNode(Tree.root()) != nullptr,
        "sailr_postcfg_materialize: tree root lost after simplifiers");
  if (Tree.root() != InvalidNodeId && Tree.getNode(Tree.root()) != nullptr) {
    expectStructuredTreeEquivalent(
        "sailr_postcfg_materialize_equivalent", PreCfg,
        PreCfg.blocks().empty() ? InvalidBlockId
                                : PreCfg.blocks().front().Id,
        PostCfg, Tree, VerifyMode::WholeFunction);
  }
}

void testStructuredTreeIfFallbackTargets() {
  StructuredCFG EmptyCfg;
  {
    StructuredTree Tree;
    StructuredNode IfNode = treeNode(StructuredNodeKind::If);
    IfNode.Condition = PayloadRef{7};
    IfNode.TrueTarget = 1;
    IfNode.FalseTarget = 2;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    Root.Children.push_back(Tree.addNode(std::move(IfNode)));
    Root.Children.push_back(Tree.addNode(treeBasicBlock(1, {100})));
    Root.Children.push_back(Tree.addNode(treeBasicBlock(2, {200})));
    Tree.setRoot(Tree.addNode(std::move(Root)));
    CFExpr Built = buildTreeChecked("tree_if_fallback_targets", Tree,
                                    EmptyCfg, {}, {{7, 3}});
    CFExpr Expected = CFExpr::Seq(
        CFExpr::If(cond(3), CFExpr::Goto(0), CFExpr::Goto(1)),
        CFExpr::Seq(CFExpr::Label(0), CFExpr::Action(1)),
        CFExpr::Seq(CFExpr::Label(1), CFExpr::Action(2)));
    expectEquivalent("tree_if_fallback_targets", Built, Expected);
  }

  {
    StructuredTree Tree;
    StructuredNode IfNode = treeNode(StructuredNodeKind::If);
    IfNode.Condition = PayloadRef{8};
    IfNode.FalseTarget = 2;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    Root.Children.push_back(Tree.addNode(std::move(IfNode)));
    Root.Children.push_back(Tree.addNode(treeBasicBlock(2, {200})));
    Tree.setRoot(Tree.addNode(std::move(Root)));
    CFExpr Built = buildTreeChecked("tree_if_fallback_false_only", Tree,
                                    EmptyCfg, {}, {{8, 4}});
    CFExpr Expected = CFExpr::Seq(
        CFExpr::If(cond(4), CFExpr::Empty(), CFExpr::Goto(0)),
        CFExpr::Seq(CFExpr::Label(0), CFExpr::Action(2)));
    expectEquivalent("tree_if_fallback_false_only", Built, Expected);
  }

  {
    StructuredTree Tree;
    StructuredNode IfNode = treeNode(StructuredNodeKind::If);
    IfNode.Condition = PayloadRef{9};
    Tree.setRoot(Tree.addNode(std::move(IfNode)));
    expectTreeBuildError("tree_if_fallback_missing_targets", Tree, EmptyCfg,
                         "true/false targets");

    StructuredCFG SimpleCfg;
    SimpleCfg.addBlock(
        makeCFGBlock(0, {}, TerminatorKind::Return,
                     /*HasStatements=*/false));
    expectStructuredTreeError("tree_if_fallback_missing_targets_verify",
                              SimpleCfg, 0, SimpleCfg, Tree,
                              "true/false targets");
  }
}

void testStructuredTreeRequiresExplicitCondition() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 2}, 77, false));
  Cfg.addBlock(makeCFGBlock(1, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeCFGBlock(2, {}, TerminatorKind::Return, true));

  {
    StructuredTree Tree;
    StructuredNode IfNode = treeNode(StructuredNodeKind::If, 0);
    IfNode.Then = Tree.addNode(treeNode(StructuredNodeKind::Return));
    IfNode.Else = Tree.addNode(treeNode(StructuredNodeKind::Return));
    Tree.setRoot(Tree.addNode(std::move(IfNode)));
    expectTreeBuildError("tree_if_cfg_condition_fallback", Tree, Cfg,
                         "condition");
    expectStructuredTreeError("tree_if_cfg_condition_fallback_verify", Cfg, 0,
                              Cfg, Tree, "condition");
  }

  {
    StructuredTree Tree;
    StructuredNode WhileNode = treeNode(StructuredNodeKind::While, 0);
    WhileNode.Body = Tree.addNode(treeNode(StructuredNodeKind::Return));
    Tree.setRoot(Tree.addNode(std::move(WhileNode)));
    expectTreeBuildError("tree_while_cfg_condition_fallback", Tree, Cfg,
                         "condition");
  }

  {
    StructuredTree Tree;
    StructuredNode DoWhileNode = treeNode(StructuredNodeKind::DoWhile, 0);
    DoWhileNode.Body = Tree.addNode(treeNode(StructuredNodeKind::Return));
    Tree.setRoot(Tree.addNode(std::move(DoWhileNode)));
    expectTreeBuildError("tree_dowhile_cfg_condition_fallback", Tree, Cfg,
                         "condition");
  }

  {
    StructuredTree Tree;
    StructuredNode SwitchNode = treeNode(StructuredNodeKind::Switch, 0);
    SwitchNode.StructuredCases.push_back(
        {PayloadRef{88}, 1, Tree.addNode(treeNode(StructuredNodeKind::Return))});
    SwitchNode.Default = Tree.addNode(treeNode(StructuredNodeKind::Return));
    Tree.setRoot(Tree.addNode(std::move(SwitchNode)));
    expectTreeBuildError("tree_switch_cfg_condition_fallback", Tree, Cfg,
                         "condition");
  }
}

void testStructuredTreeLegacyChildrenOnlySwitchError() {
  StructuredTree Tree;
  StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
  StructuredNode SwitchNode = treeNode(StructuredNodeKind::Switch, 0);
  SwitchNode.Condition = PayloadRef{50};
  SwitchNode.Children.push_back(
      Tree.addNode(treeNode(StructuredNodeKind::Return)));
  Root.Children.push_back(Tree.addNode(std::move(SwitchNode)));
  Tree.setRoot(Tree.addNode(std::move(Root)));

  StructuredCFG EmptyCfg;
  expectTreeBuildError("tree_legacy_children_only_switch", Tree, EmptyCfg,
                       "missing structured cases");

  StructuredCFG SimpleCfg;
  SimpleCfg.addBlock(
      makeCFGBlock(0, {}, TerminatorKind::Return, /*HasStatements=*/false));
  expectStructuredTreeError("tree_legacy_children_only_switch_verify",
                            SimpleCfg, 0, SimpleCfg, Tree,
                            "missing structured cases");
}

unsigned countTreeGotoTarget(const StructuredTree &Tree, NodeId Id,
                             BlockId Target) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return 0;
  }
  unsigned Count =
      Node->Kind == StructuredNodeKind::Goto && Node->Target == Target ? 1 : 0;
  for (NodeId Child : Node->Children) {
    Count += countTreeGotoTarget(Tree, Child, Target);
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    Count += countTreeGotoTarget(Tree, Case.Body, Target);
  }
  Count += countTreeGotoTarget(Tree, Node->Then, Target);
  Count += countTreeGotoTarget(Tree, Node->Else, Target);
  Count += countTreeGotoTarget(Tree, Node->Body, Target);
  Count += countTreeGotoTarget(Tree, Node->Default, Target);
  return Count;
}

void checkStructuringSoundnessFixture(const std::string &Name,
                                      const StructuredCFG &Cfg,
                                      BlockId Entry = 0) {
  for (std::string_view StructurerName : {"phoenix", "sailr"}) {
    const std::string FullName =
        Name + "_" + std::string(StructurerName);
    std::unique_ptr<Structurer> Structurer =
        createStructurer(StructurerName);
    check(Structurer != nullptr,
          FullName + ": failed to create structurer");
    if (!Structurer) {
      continue;
    }
    StructuredCFG PostCfg;
    StructuredTree Tree = Structurer->structure(Cfg, &PostCfg);
    check(Tree.root() != InvalidNodeId &&
              Tree.getNode(Tree.root()) != nullptr,
          FullName + ": structurer returned no root");
    if (Tree.root() == InvalidNodeId ||
        Tree.getNode(Tree.root()) == nullptr) {
      continue;
    }
    runRegionSimplifiers(PostCfg, Tree, Tree.root());
    expectStructuredTreeEquivalent(FullName, Cfg, Entry, PostCfg, Tree,
                                   VerifyMode::WholeFunction);
  }
}

void testStructuringSoundnessFixtures() {
  {
    // Improved cyclic schemas must not choose a later statementless branch
    // as the loop header and absorb the real header into the loop body.
    StructuredCFG Cfg;
    Cfg.addBlock(makeCFGBlock(0, {1}, TerminatorKind::Fallthrough, true));
    Cfg.addBlock(makeBranchBlock(1, {2, 3}, 2008, true));
    Cfg.addBlock(makeCFGBlock(2, {}, TerminatorKind::Return, true));
    Cfg.addBlock(makeBranchBlock(3, {5, 4}, 2010, false));
    Cfg.addBlock(makeCFGBlock(4, {1}, TerminatorKind::Fallthrough, true));
    Cfg.addBlock(
        makeCFGBlock(5, {}, TerminatorKind::Unreachable, true));
    checkStructuringSoundnessFixture(
        "soundness_improved_cyclic_header_entry", Cfg);
  }
  {
    // Overlay edges whose successor was already collapsed to a structured
    // region key must resolve to that region's entry block instead of being
    // dropped from the quotient graph.
    StructuredCFG Cfg;
    Cfg.addBlock(makeBranchBlock(0, {5, 1}, 2013, true));
    Cfg.addBlock(makeBranchBlock(1, {2, 4}, 2014, false));
    Cfg.addBlock(makeCFGBlock(2, {3}, TerminatorKind::Fallthrough, true));
    Cfg.addBlock(makeBranchBlock(3, {3, 5}, 2022, true));
    Cfg.addBlock(makeCFGBlock(4, {5}, TerminatorKind::Fallthrough, true));
    Cfg.addBlock(makeBranchBlock(5, {7, 6}, 2024, false));
    Cfg.addBlock(makeCFGBlock(6, {}, TerminatorKind::Return, true));
    Cfg.addBlock(
        makeCFGBlock(7, {}, TerminatorKind::Unreachable, true));
    checkStructuringSoundnessFixture(
        "soundness_overlay_external_structured_successor", Cfg);
  }
  {
    // A virtualized source root may contain a transfer to a later target from
    // an earlier block.  It must not hide the next tail block's branch.
    StructuredCFG Cfg;
    Cfg.addBlock(makeBranchBlock(0, {1, 8}, 2004, true));
    Cfg.addBlock(makeBranchBlock(1, {2, 8}, 2005, false));
    Cfg.addBlock(makeBranchBlock(2, {3, 8}, 2006, false));
    Cfg.addBlock(makeBranchBlock(3, {4, 8}, 2007, false));
    Cfg.addBlock(makeBranchBlock(4, {5, 8}, 2010, true));
    Cfg.addBlock(makeBranchBlock(5, {7, 6}, 2012, true));
    Cfg.addBlock(makeCFGBlock(6, {}, TerminatorKind::Return, true));
    Cfg.addBlock(makeCFGBlock(7, {5}, TerminatorKind::Fallthrough, true));
    Cfg.addBlock(
        makeCFGBlock(8, {}, TerminatorKind::Unreachable, true));
    checkStructuringSoundnessFixture(
        "soundness_virtualized_source_next_branch", Cfg);
  }
  {
    // Loop fallback bodies must place the latch last so private terminal
    // blocks are not executed after the latch on every iteration.
    StructuredCFG Cfg;
    Cfg.addBlock(makeBranchBlock(0, {2, 3}, 2004, true));
    Cfg.addBlock(makeCFGBlock(1, {}, TerminatorKind::Return, true));
    Cfg.addBlock(makeCFGBlock(2, {}, TerminatorKind::Return, true));
    Cfg.addBlock(makeCFGBlock(3, {4}, TerminatorKind::Fallthrough, true));
    Cfg.addBlock(makeBranchBlock(4, {8, 5}, 2010, true));
    Cfg.addBlock(makeBranchBlock(5, {4, 6}, 2012, true));
    Cfg.addBlock(makeBranchBlock(6, {1, 7}, 2013, false));
    Cfg.addBlock(
        makeCFGBlock(7, {}, TerminatorKind::Unreachable, true));
    Cfg.addBlock(
        makeCFGBlock(8, {}, TerminatorKind::Unreachable, true));
    checkStructuringSoundnessFixture(
        "soundness_loop_fallback_latch_order", Cfg);
  }
  {
    // A private terminal block inside a loop body is an internal label, not
    // a loop break, even when the loop's real exits are terminal blocks.
    StructuredCFG Cfg;
    Cfg.addBlock(makeCFGBlock(0, {1}, TerminatorKind::Fallthrough, true));
    Cfg.addBlock(makeBranchBlock(1, {3, 2}, 2101, true));
    Cfg.addBlock(makeBranchBlock(2, {1, 4}, 2102, true));
    Cfg.addBlock(
        makeCFGBlock(3, {}, TerminatorKind::Unreachable, true));
    Cfg.addBlock(makeCFGBlock(4, {}, TerminatorKind::Return, true));
    checkStructuringSoundnessFixture(
        "soundness_loop_internal_terminal_exit", Cfg);
  }
  {
    // A switch arm jumping to an enclosing loop's follow block cannot use a
    // plain break (which would only exit the switch).
    StructuredCFG Cfg;
    Cfg.addBlock(makeCFGBlock(0, {1}, TerminatorKind::Fallthrough, true));
    Cfg.addBlock(makeBranchBlock(1, {2, 5}, 2201, true));
    CFGBlock Switch;
    Switch.Id = 2;
    Switch.Terminator = TerminatorKind::Switch;
    Switch.Condition = PayloadRef{2202};
    Switch.Statements.push_back(PayloadRef{1002});
    Switch.Successors = {3, 5};
    Switch.Cases.push_back({PayloadRef{2203}, 5, std::int64_t{1}});
    Cfg.addBlock(std::move(Switch));
    Cfg.addBlock(makeCFGBlock(3, {1}, TerminatorKind::Fallthrough, true));
    Cfg.addBlock(makeCFGBlock(5, {}, TerminatorKind::Return, true));
    checkStructuringSoundnessFixture(
        "soundness_switch_loop_exit_stays_goto", Cfg);
  }
  {
    // A natural loop with two external terminal exits must model both exits
    // as targeted transfers; folding both to plain break would collapse them.
    StructuredCFG Cfg;
    Cfg.addBlock(makeBranchBlock(0, {1, 5}, 2401, true));
    Cfg.addBlock(makeBranchBlock(1, {2, 3}, 2402, true));
    Cfg.addBlock(makeBranchBlock(2, {1, 4}, 2403, true));
    Cfg.addBlock(makeCFGBlock(3, {}, TerminatorKind::Unreachable, true));
    Cfg.addBlock(makeCFGBlock(4, {}, TerminatorKind::Return, true));
    Cfg.addBlock(makeBranchBlock(5, {3, 4}, 2404, true));
    checkStructuringSoundnessFixture("soundness_loop_two_terminal_exits",
                                     Cfg);
  }
  {
    // SAILR deoptimization rewrites the CFG before structuring.  The verifier
    // must compare the original CFG against the actual post-pass CFG carrying
    // copied/synthetic blocks, not a stale copy of the input.
    StructuredCFG Cfg;
    {
      CFGBlock Switch;
      Switch.Id = 0;
      Switch.Terminator = TerminatorKind::Switch;
      Switch.Condition = PayloadRef{2501};
      Switch.Statements.push_back(PayloadRef{1000});
      Switch.Successors = {1, 2};
      Switch.Cases.push_back({PayloadRef{2502}, 2, std::int64_t{1}});
      Cfg.addBlock(std::move(Switch));
    }
    {
      CFGBlock Switch;
      Switch.Id = 3;
      Switch.Terminator = TerminatorKind::Switch;
      Switch.Condition = PayloadRef{2503};
      Switch.Statements.push_back(PayloadRef{1003});
      Switch.Successors = {1, 4};
      Switch.Cases.push_back({PayloadRef{2504}, 4, std::int64_t{2}});
      Cfg.addBlock(std::move(Switch));
    }
    Cfg.addBlock(makeCFGBlock(1, {5}, TerminatorKind::Fallthrough, true));
    Cfg.addBlock(makeCFGBlock(2, {5}, TerminatorKind::Fallthrough, true));
    Cfg.addBlock(makeCFGBlock(4, {5}, TerminatorKind::Fallthrough, true));
    Cfg.addBlock(makeCFGBlock(5, {}, TerminatorKind::Return, true));
    SAILRStructurer Sailr;
    StructuredCFG PostCfg;
    StructuredTree Tree = Sailr.structure(Cfg, &PostCfg);
    bool HasDeoptBlock = false;
    for (const CFGBlock &Block : PostCfg.blocks()) {
      if (Block.Origin == CFGBlockOrigin::Copied ||
          Block.CopyKind != CFGBlockCopyKind::None ||
          Block.CreatedBy == CFGBlockCreator::SAILRDeoptimization) {
        HasDeoptBlock = true;
        break;
      }
    }
    check(HasDeoptBlock,
          "soundness_sailr_deopt_copied_blocks: SAILR produced no copied block");
    runRegionSimplifiers(PostCfg, Tree, Tree.root());
    expectStructuredTreeEquivalent("soundness_sailr_deopt_copied_blocks",
                                   Cfg, 0, PostCfg, Tree,
                                   VerifyMode::WholeFunction);
  }
  {
    // H1: a source root containing a nested loop must not let an early
    // synthetic transfer to the virtualized target hide an unrendered tail
    // branch condition.
    StructuredCFG Cfg;
    Cfg.addBlock(makeBranchBlock(0, {1, 3}, 2601, true));
    Cfg.addBlock(makeBranchBlock(1, {0, 3}, 2602, true));
    Cfg.addBlock(makeCFGBlock(3, {}, TerminatorKind::Return, true));
    Region RootRegion;
    RootRegion.Kind = RegionKind::Root;
    RootRegion.Head = 0;
    RootRegion.Blocks = {0, 1, 3};
    MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, RootRegion);
    StructuredTree Tree;
    StructuredNode LoopBody;
    LoopBody.Kind = StructuredNodeKind::Sequence;
    LoopBody.Children.push_back(Tree.addNode(treeLabel(10)));
    LoopBody.Children.push_back(Tree.addNode(treeBasicBlock(10)));
    NodeId LoopBodyId = Tree.addNode(std::move(LoopBody));
    StructuredNode Loop =
        treeWhile(2603, LoopBodyId, false, /*Block=*/10);
    NodeId LoopId = Tree.addNode(std::move(Loop));
    StructuredNode Prebuilt;
    Prebuilt.Kind = StructuredNodeKind::Sequence;
    Prebuilt.Children.push_back(LoopId);
    Prebuilt.Children.push_back(Tree.addNode(treeGoto(3)));
    NodeId PrebuiltId = Tree.addNode(std::move(Prebuilt));
    GraphNodeId Node0 = Graph.getNodeForBlock(0);
    GraphNodeId Node1 = Graph.getNodeForBlock(1);
    GraphNodeId Node3 = Graph.getNodeForBlock(3);
    check(Node0 != InvalidGraphNodeId && Node1 != InvalidGraphNodeId &&
              Node3 != InvalidGraphNodeId,
          "soundness_h1_nested_loop_tail_branch: missing graph node");
    Graph.collapseNodes({Node0, Node1}, 0, PrebuiltId);
    GraphNodeId SourceId = Graph.getNodeForBlock(0);
    check(SourceId != InvalidGraphNodeId && Graph.hasEdge(SourceId, Node3),
          "soundness_h1_nested_loop_tail_branch: missing virtualized edge");
    VirtualizationHintFixtureStructurer Structurer(SourceId, Node3);
    bool Virtualized =
        Structurer.virtualizeOneEdge(Cfg, RootRegion, Graph, Tree);
    check(Virtualized,
          "soundness_h1_nested_loop_tail_branch: virtualization failed");
    const MutableRegionNode *Source = Graph.getNode(SourceId);
    check(Source != nullptr && Source->StructuredRoot != InvalidNodeId,
          "soundness_h1_nested_loop_tail_branch: source root missing");
    if (Source != nullptr) {
      const StructuredNode *RootNode = Tree.getNode(Source->StructuredRoot);
      bool HasTailBranch = false;
      std::function<void(NodeId)> FindTailBranch = [&](NodeId Id) {
        const StructuredNode *Node = Tree.getNode(Id);
        if (Node == nullptr) {
          return;
        }
        if (Node->Kind == StructuredNodeKind::If && Node->Block == 1) {
          HasTailBranch = true;
          return;
        }
        for (NodeId Child : Node->Children) FindTailBranch(Child);
        for (const StructuredSwitchCase &Case : Node->StructuredCases)
          FindTailBranch(Case.Body);
        for (NodeId Child : {Node->Then, Node->Else, Node->Body, Node->Default})
          if (Child != InvalidNodeId) FindTailBranch(Child);
      };
      if (RootNode != nullptr) {
        FindTailBranch(Source->StructuredRoot);
      }
      check(HasTailBranch,
            "soundness_h1_nested_loop_tail_branch: tail branch condition lost");
    }
  }
  {
    // H4-a: an external successor already rendered by the structured root must
    // not be appended again as an unconditional Goto from ExternalSuccs.
    StructuredCFG Cfg;
    Cfg.addBlock(makeBranchBlock(0, {2, 3}, 2701, true));
    Cfg.addBlock(makeCFGBlock(1, {}, TerminatorKind::Return, true));
    Cfg.addBlock(makeCFGBlock(2, {}, TerminatorKind::Return, true));
    Cfg.addBlock(makeCFGBlock(3, {}, TerminatorKind::Return, true));
    Region LoopRegion;
    LoopRegion.Kind = RegionKind::NaturalLoop;
    LoopRegion.Head = 0;
    LoopRegion.Blocks = {0, 1};
    LoopRegion.Successors = {2, 3};
    StructuredTree Tree;
    StructuredNode Prebuilt;
    Prebuilt.Kind = StructuredNodeKind::Sequence;
    Prebuilt.Children.push_back(Tree.addNode(treeLabel(0)));
    Prebuilt.Children.push_back(Tree.addNode(treeBasicBlock(0)));
    StructuredNode IfNode =
        treeIf(2702, Tree.addNode(treeGoto(2)), InvalidNodeId, false, 0);
    Prebuilt.Children.push_back(Tree.addNode(std::move(IfNode)));
    NodeId PrebuiltId = Tree.addNode(std::move(Prebuilt));
    SeededFallbackFixtureStructurer Structurer;
    Structurer.SeedBlock = 0;
    Structurer.SeedRoot = PrebuiltId;
    NodeId RootId = Structurer.structureRegion(Cfg, LoopRegion, Tree);
    check(RootId != InvalidNodeId,
          "soundness_h4_rendered_external_succ: missing root");
    check(countTreeGotoTarget(Tree, RootId, 2) == 1,
          "soundness_h4_rendered_external_succ: duplicate goto to block 2");
    check(countTreeGotoTarget(Tree, RootId, 3) == 1,
          "soundness_h4_rendered_external_succ: missing goto to block 3");
  }
  {
    // H4-b: when the structured root starts with a loop, a transfer appended
    // after that loop root is outside the loop and must remain a Goto.
    StructuredCFG Cfg;
    Cfg.addBlock(makeBranchBlock(0, {0, 2}, 2801, true));
    Cfg.addBlock(makeCFGBlock(1, {}, TerminatorKind::Return, true));
    Cfg.addBlock(makeCFGBlock(2, {}, TerminatorKind::Return, true));
    Region LoopRegion;
    LoopRegion.Kind = RegionKind::NaturalLoop;
    LoopRegion.Head = 0;
    LoopRegion.Blocks = {0, 1};
    LoopRegion.Successors = {2};
    StructuredTree Tree;
    StructuredNode LoopBody;
    LoopBody.Kind = StructuredNodeKind::Sequence;
    LoopBody.Children.push_back(Tree.addNode(treeLabel(0)));
    LoopBody.Children.push_back(Tree.addNode(treeBasicBlock(0)));
    NodeId LoopBodyId = Tree.addNode(std::move(LoopBody));
    StructuredNode Loop = treeWhile(2802, LoopBodyId, false, 0);
    NodeId LoopId = Tree.addNode(std::move(Loop));
    SeededFallbackFixtureStructurer Structurer;
    Structurer.SeedBlock = 0;
    Structurer.SeedRoot = LoopId;
    NodeId RootId = Structurer.structureRegion(Cfg, LoopRegion, Tree);
    check(RootId != InvalidNodeId,
          "soundness_h4_loop_started_external_succ: missing root");
    check(countTreeGotoTarget(Tree, RootId, 2) == 1,
          "soundness_h4_loop_started_external_succ: missing goto to block 2");
  }
}

bool treeHasConditionTree(const StructuredTree &Tree) {
  for (const StructuredNode &Node : Tree.nodes()) {
    if (Node.ConditionTree != nullptr) {
      return true;
    }
  }
  return false;
}

std::size_t countCopiedBlocksFromSource(const StructuredCFG &Cfg,
                                        BlockId Source) {
  std::size_t Count = 0;
  for (const CFGBlock &Block : Cfg.blocks()) {
    if (Block.Origin == CFGBlockOrigin::Copied &&
        (Block.SourceBlock == Source || Block.CopiedFromBlock == Source)) {
      ++Count;
    }
  }
  return Count;
}

StructuredCFG makeOzShortCircuitCfg() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 4}, 3001, false));
  Cfg.addBlock(makeBranchBlock(1, {3, 4}, 3002, false));
  Cfg.addBlock(makeBranchBlock(4, {5, 6}, 3003, false));
  Cfg.addBlock(makeBranchBlock(5, {3, 6}, 3004, false));
  Cfg.addBlock(makeCFGBlock(3, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeCFGBlock(6, {}, TerminatorKind::Unreachable, true));
  return Cfg;
}

void testComposedConditionTreeCFGKAT() {
  StructuredCFG Cfg = makeOzShortCircuitCfg();
  StructuredConditionPtr Cond = makeStructuredConditionOr(
      makeStructuredConditionAnd(
          makeStructuredConditionLeaf(PayloadRef{3001}, 0),
          makeStructuredConditionLeaf(PayloadRef{3002}, 1)),
      makeStructuredConditionAnd(
          makeStructuredConditionLeaf(PayloadRef{3003}, 4),
          makeStructuredConditionLeaf(PayloadRef{3004}, 5)));

  StructuredTree Tree;
  StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
  StructuredNode IfNode = treeNode(StructuredNodeKind::If, 0);
  IfNode.ConditionTree = Cond;
  IfNode.TrueTarget = 3;
  IfNode.FalseTarget = 6;
  IfNode.Then = Tree.addNode(treeBasicBlock(3, {1003}));
  IfNode.Else = Tree.addNode(treeBasicBlock(6, {1006}));
  Root.Children.push_back(Tree.addNode(std::move(IfNode)));
  Tree.setRoot(Tree.addNode(std::move(Root)));
  expectStructuredTreeEquivalent("composed_condition_tree_direct", Cfg, 0,
                                 Cfg, Tree);

  StructuredTree NegatedTree;
  StructuredNode NegRoot = treeNode(StructuredNodeKind::Sequence);
  StructuredNode NegIf = treeNode(StructuredNodeKind::If, 0);
  NegIf.ConditionTree = Cond;
  NegIf.ConditionNegated = true;
  NegIf.TrueTarget = 6;
  NegIf.FalseTarget = 3;
  NegIf.Then = NegatedTree.addNode(treeBasicBlock(6, {1006}));
  NegIf.Else = NegatedTree.addNode(treeBasicBlock(3, {1003}));
  NegRoot.Children.push_back(NegatedTree.addNode(std::move(NegIf)));
  NegatedTree.setRoot(NegatedTree.addNode(std::move(NegRoot)));
  expectStructuredTreeEquivalent("composed_condition_tree_outer_negated",
                                 Cfg, 0, Cfg, NegatedTree);

  StructuredCFG NegLeafCfg;
  NegLeafCfg.addBlock(makeBranchBlock(0, {1, 4}, 3001, false));
  NegLeafCfg.addBlock(makeBranchBlock(1, {3, 4}, 3002, false));
  NegLeafCfg.addBlock(makeBranchBlock(4, {5, 6}, 3003, false));
  NegLeafCfg.addBlock(makeBranchBlock(5, {6, 3}, 3004, false));
  NegLeafCfg.addBlock(
      makeCFGBlock(3, {}, TerminatorKind::Return, true));
  NegLeafCfg.addBlock(
      makeCFGBlock(6, {}, TerminatorKind::Unreachable, true));
  StructuredConditionPtr NegLeafCond = makeStructuredConditionOr(
      makeStructuredConditionAnd(
          makeStructuredConditionLeaf(PayloadRef{3001}, 0),
          makeStructuredConditionLeaf(PayloadRef{3002}, 1)),
      makeStructuredConditionAnd(
          makeStructuredConditionLeaf(PayloadRef{3003}, 4),
          makeStructuredConditionLeaf(PayloadRef{3004}, 5, true)));
  StructuredTree LeafTree;
  StructuredNode LeafRoot = treeNode(StructuredNodeKind::Sequence);
  StructuredNode LeafIf = treeNode(StructuredNodeKind::If, 0);
  LeafIf.ConditionTree = NegLeafCond;
  LeafIf.TrueTarget = 3;
  LeafIf.FalseTarget = 6;
  LeafIf.Then = LeafTree.addNode(treeBasicBlock(3, {1003}));
  LeafIf.Else = LeafTree.addNode(treeBasicBlock(6, {1006}));
  LeafRoot.Children.push_back(LeafTree.addNode(std::move(LeafIf)));
  LeafTree.setRoot(LeafTree.addNode(std::move(LeafRoot)));
  expectStructuredTreeEquivalent("composed_condition_tree_leaf_negated",
                                 NegLeafCfg, 0, NegLeafCfg, LeafTree);
}

void testShortCircuitFourPolaritiesEndToEnd() {
  for (int Polarity = 0; Polarity < 2; ++Polarity) {
    for (int FoldedTrueIsAlt = 0; FoldedTrueIsAlt < 2; ++FoldedTrueIsAlt) {
      StructuredCFG Cfg;
      if (Polarity == 0) {
        Cfg.addBlock(makeBranchBlock(0, {1, 2}, 3011, false));
      } else {
        Cfg.addBlock(makeBranchBlock(0, {2, 1}, 3011, false));
      }
      if (FoldedTrueIsAlt != 0) {
        Cfg.addBlock(makeBranchBlock(1, {2, 3}, 3012, false));
      } else {
        Cfg.addBlock(makeBranchBlock(1, {3, 2}, 3012, false));
      }
      Cfg.addBlock(makeCFGBlock(2, {}, TerminatorKind::Unreachable, true));
      Cfg.addBlock(makeCFGBlock(3, {}, TerminatorKind::Return, true));
      const std::string CaseName = "short_circuit_polarity_" +
                                   std::to_string(Polarity) + "_" +
                                   std::to_string(FoldedTrueIsAlt);
      for (std::string_view StructurerName : {"phoenix", "sailr"}) {
        const std::string FullName =
            CaseName + "_" + std::string(StructurerName);
        std::unique_ptr<Structurer> Structurer =
            createStructurer(StructurerName);
        check(Structurer != nullptr, FullName + ": missing structurer");
        if (!Structurer) {
          continue;
        }
        StructuredCFG PostCfg;
        StructuredTree Tree = Structurer->structure(Cfg, &PostCfg);
        check(Tree.root() != InvalidNodeId, FullName + ": missing tree root");
        if (Tree.root() == InvalidNodeId) {
          continue;
        }
        runRegionSimplifiers(PostCfg, Tree, Tree.root());
        expectStructuredTreeEquivalent(FullName, Cfg, 0, PostCfg, Tree,
                                       VerifyMode::WholeFunction);
        check(GotoManager::collect(Tree).empty(),
              FullName + ": expected zero gotos");
        check(treeHasConditionTree(Tree),
              FullName + ": expected composed condition tree");
      }
    }
  }
}

void testShortCircuitHeadWithMidStatementsEndToEnd() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 2}, 3021, true));
  Cfg.addBlock(makeBranchBlock(1, {3, 2}, 3022, false));
  Cfg.addBlock(makeBranchBlock(2, {3, 4}, 3023, true));
  Cfg.addBlock(makeCFGBlock(3, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeCFGBlock(4, {}, TerminatorKind::Unreachable, true));
  for (std::string_view StructurerName : {"phoenix", "sailr"}) {
    const std::string FullName =
        "short_circuit_mid_statements_" + std::string(StructurerName);
    std::unique_ptr<Structurer> Structurer =
        createStructurer(StructurerName);
    check(Structurer != nullptr, FullName + ": missing structurer");
    if (!Structurer) {
      continue;
    }
    StructuredCFG PostCfg;
    StructuredTree Tree = Structurer->structure(Cfg, &PostCfg);
    check(Tree.root() != InvalidNodeId, FullName + ": missing tree root");
    if (Tree.root() == InvalidNodeId) {
      continue;
    }
    runRegionSimplifiers(PostCfg, Tree, Tree.root());
    expectStructuredTreeEquivalent(FullName, Cfg, 0, PostCfg, Tree,
                                   VerifyMode::WholeFunction);
  }
}

void testShortCircuitSameAtomEndToEnd() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 2}, 3041, false));
  Cfg.addBlock(makeBranchBlock(1, {3, 2}, 3041, false));
  Cfg.addBlock(makeCFGBlock(3, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeCFGBlock(2, {}, TerminatorKind::Unreachable, true));
  for (std::string_view StructurerName : {"phoenix", "sailr"}) {
    const std::string FullName =
        "short_circuit_same_atom_" + std::string(StructurerName);
    std::unique_ptr<Structurer> Structurer =
        createStructurer(StructurerName);
    check(Structurer != nullptr, FullName + ": missing structurer");
    if (!Structurer) {
      continue;
    }
    StructuredCFG PostCfg;
    StructuredTree Tree = Structurer->structure(Cfg, &PostCfg);
    check(Tree.root() != InvalidNodeId, FullName + ": missing tree root");
    if (Tree.root() == InvalidNodeId) {
      continue;
    }
    runRegionSimplifiers(PostCfg, Tree, Tree.root());
    expectStructuredTreeEquivalent(FullName, Cfg, 0, PostCfg, Tree,
                                   VerifyMode::WholeFunction);
    check(GotoManager::collect(Tree).empty(),
          FullName + ": expected zero gotos");
    std::vector<PayloadId> LeafPayloads;
    std::function<void(const StructuredConditionPtr &)> CollectLeaves =
        [&](const StructuredConditionPtr &Condition) {
          if (Condition == nullptr) {
            return;
          }
          if (Condition->NodeKind == StructuredCondition::Kind::Leaf) {
            if (Condition->Payload.isValid()) {
              LeafPayloads.push_back(Condition->Payload.Id);
            }
            return;
          }
          CollectLeaves(Condition->Left);
          CollectLeaves(Condition->Right);
        };
    for (const StructuredNode &Node : Tree.nodes()) {
      CollectLeaves(Node.ConditionTree);
    }
    check(LeafPayloads.size() == 2,
          FullName + ": expected two condition-tree leaves");
    check(std::all_of(LeafPayloads.begin(), LeafPayloads.end(),
                      [](PayloadId Id) { return Id == 3041; }),
          FullName + ": shared atom was not preserved");
  }
}

void testShortCircuitNegativeFoldedStatementsDoNotCompose() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 2}, 3031, false));
  Cfg.addBlock(makeBranchBlock(1, {3, 2}, 3032, true));
  Cfg.addBlock(makeCFGBlock(2, {3}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(3, {}, TerminatorKind::Return, true));
  for (std::string_view StructurerName : {"phoenix", "sailr"}) {
    const std::string FullName =
        "short_circuit_negative_statement_" + std::string(StructurerName);
    std::unique_ptr<Structurer> Structurer =
        createStructurer(StructurerName);
    check(Structurer != nullptr, FullName + ": missing structurer");
    if (!Structurer) {
      continue;
    }
    StructuredCFG PostCfg;
    StructuredTree Tree = Structurer->structure(Cfg, &PostCfg);
    check(Tree.root() != InvalidNodeId, FullName + ": missing tree root");
    if (Tree.root() == InvalidNodeId) {
      continue;
    }
    runRegionSimplifiers(PostCfg, Tree, Tree.root());
    expectStructuredTreeEquivalent(FullName, Cfg, 0, PostCfg, Tree,
                                   VerifyMode::WholeFunction);
    check(!treeHasConditionTree(Tree),
          FullName + ": statement-bearing B1 must not be composed");
  }
}

StructuredCFG makeShortCircuitSharedFollowCfg() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 8}, 3401, true));
  Cfg.addBlock(makeBranchBlock(1, {2, 3}, 3402, false));
  Cfg.addBlock(makeBranchBlock(2, {4, 3}, 3403, false));
  Cfg.addBlock(makeCFGBlock(3, {5}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(4, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeBranchBlock(5, {6, 7}, 3404, false));
  Cfg.addBlock(makeCFGBlock(6, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeCFGBlock(7, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeBranchBlock(8, {3, 5}, 3405, false));
  return Cfg;
}

void testShortCircuitSharedFollowVirtualizationOrFallback() {
  StructuredCFG Cfg = makeShortCircuitSharedFollowCfg();
  for (std::string_view StructurerName : {"phoenix", "sailr"}) {
    const std::string FullName =
        "short_circuit_shared_follow_" + std::string(StructurerName);
    std::unique_ptr<Structurer> Structurer =
        createStructurer(StructurerName);
    check(Structurer != nullptr, FullName + ": missing structurer");
    if (!Structurer) {
      continue;
    }
    StructuredCFG PostCfg;
    StructuredTree Tree = Structurer->structure(Cfg, &PostCfg);
    check(Tree.root() != InvalidNodeId, FullName + ": missing tree root");
    if (Tree.root() == InvalidNodeId) {
      continue;
    }
    runRegionSimplifiers(PostCfg, Tree, Tree.root());
    expectStructuredTreeEquivalent(FullName, Cfg, 0, PostCfg, Tree,
                                   VerifyMode::WholeFunction);
    check(treeHasConditionTree(Tree),
          FullName + ": expected composed condition tree");
    bool HasRawComposedBranch = false;
    for (const StructuredNode &Node : Tree.nodes()) {
      if (Node.Kind == StructuredNodeKind::If &&
          Node.ConditionTree == nullptr && Node.Condition.isValid() &&
          (Node.Condition.Id == 3402 || Node.Condition.Id == 3403)) {
        HasRawComposedBranch = true;
      }
    }
    check(!HasRawComposedBranch,
          FullName + ": rebuilt stale raw branch from B0/B1");
  }
}

void testComposedConditionTreeNegativeCFGKAT() {
  StructuredCFG Cfg = makeOzShortCircuitCfg();
  StructuredConditionPtr A = makeStructuredConditionLeaf(PayloadRef{3001}, 0);
  StructuredConditionPtr B = makeStructuredConditionLeaf(PayloadRef{3002}, 1);
  StructuredConditionPtr C = makeStructuredConditionLeaf(PayloadRef{3003}, 4);
  StructuredConditionPtr D = makeStructuredConditionLeaf(PayloadRef{3004}, 5);
  StructuredConditionPtr Correct =
      makeStructuredConditionOr(makeStructuredConditionAnd(A, B),
                                makeStructuredConditionAnd(C, D));

  auto BuildTree = [](const StructuredConditionPtr &Condition,
                      bool Negated, BlockId TrueTarget,
                      BlockId FalseTarget) {
    auto BlockStatements = [](BlockId Block) -> std::vector<PayloadId> {
      if (Block == 3) {
        return {1003};
      }
      if (Block == 6) {
        return {1006};
      }
      return {};
    };
    StructuredTree Tree;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    StructuredNode IfNode = treeNode(StructuredNodeKind::If, 0);
    IfNode.ConditionTree = Condition;
    IfNode.ConditionNegated = Negated;
    IfNode.TrueTarget = TrueTarget;
    IfNode.FalseTarget = FalseTarget;
    IfNode.Then =
        Tree.addNode(treeBasicBlock(TrueTarget, BlockStatements(TrueTarget)));
    IfNode.Else =
        Tree.addNode(treeBasicBlock(FalseTarget, BlockStatements(FalseTarget)));
    Root.Children.push_back(Tree.addNode(std::move(IfNode)));
    Tree.setRoot(Tree.addNode(std::move(Root)));
    return Tree;
  };

  StructuredConditionPtr WrongAndForOr =
      makeStructuredConditionAnd(makeStructuredConditionAnd(A, B),
                                 makeStructuredConditionAnd(C, D));
  StructuredTree WrongAndForOrTree = BuildTree(WrongAndForOr, false, 3, 6);
  expectStructuredTreeNotEquivalent("composed_condition_tree_wrong_and_or",
                                    Cfg, 0, Cfg, WrongAndForOrTree);

  StructuredConditionPtr WrongLeafNegation = makeStructuredConditionOr(
      makeStructuredConditionAnd(
          A, makeStructuredConditionLeaf(PayloadRef{3002}, 1, true)),
      makeStructuredConditionAnd(C, D));
  StructuredTree WrongLeafNegationTree =
      BuildTree(WrongLeafNegation, false, 3, 6);
  expectStructuredTreeNotEquivalent(
      "composed_condition_tree_wrong_leaf_negation", Cfg, 0, Cfg,
      WrongLeafNegationTree);

  StructuredTree WrongOuterNegationTree = BuildTree(Correct, true, 3, 6);
  expectStructuredTreeNotEquivalent(
      "composed_condition_tree_wrong_outer_negation", Cfg, 0, Cfg,
      WrongOuterNegationTree);

  StructuredTree WrongTargetTree = BuildTree(Correct, false, 6, 3);
  expectStructuredTreeNotEquivalent("composed_condition_tree_wrong_target",
                                    Cfg, 0, Cfg, WrongTargetTree);

  StructuredConditionPtr MissingPayload = makeStructuredConditionOr(
      makeStructuredConditionAnd(
          A, makeStructuredConditionLeaf(PayloadRef{}, 1, false)),
      makeStructuredConditionAnd(C, D));
  StructuredTree MissingPayloadTree = BuildTree(MissingPayload, false, 3, 6);
  expectStructuredTreeError("composed_condition_tree_missing_payload", Cfg, 0,
                            Cfg, MissingPayloadTree, "invalid payload");

  StructuredTree MissingCondMapTree = BuildTree(Correct, false, 3, 6);
  std::string BuildError = "stale";
  CFExpr Built = buildFromStructuredTree(
      MissingCondMapTree, Cfg, {}, {}, {}, &BuildError);
  check(!BuildError.empty(),
        "composed_condition_tree_missing_map: expected build error");
  check(BuildError.find("known condition map") != std::string::npos,
        "composed_condition_tree_missing_map: unexpected error '" +
            BuildError + "'");
  VerifyResult Invalid = verifyExprs(Built, CFExpr::Empty());
  check(!Invalid.Equivalent && !Invalid.Error.empty(),
        "composed_condition_tree_missing_map: invalid expression verified");
}

StructuredCFG makeAcyclicTerminalJoinCfg(bool OverBudgetJoin) {
  StructuredCFG Cfg;
  Cfg.addBlock(makeCFGBlock(0, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(1, {2, 3}, 3101, false));
  Cfg.addBlock(makeBranchBlock(2, {4, 5}, 3102, false));
  Cfg.addBlock(makeBranchBlock(3, {5, 6}, 3103, false));
  Cfg.addBlock(makeCFGBlock(4, {7}, TerminatorKind::Fallthrough, true));
  CFGBlock ReturnJoin;
  ReturnJoin.Id = 5;
  ReturnJoin.Terminator = TerminatorKind::Return;
  if (OverBudgetJoin) {
    for (PayloadId Id = 7000; Id < 7009; ++Id) {
      ReturnJoin.Statements.push_back(PayloadRef{Id});
    }
  } else {
    ReturnJoin.Statements.push_back(PayloadRef{1005});
  }
  Cfg.addBlock(std::move(ReturnJoin));
  Cfg.addBlock(makeCFGBlock(6, {7}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(7, {}, TerminatorKind::Return, true));
  return Cfg;
}

void testBoundedAcyclicJoinDuplicationPositive() {
  StructuringOptimizationOptions Options =
      BoundedAcyclicJoinDuplication::defaultOptions();
  check(Options.RequireStructurableGraph, "bounded_join: require graph");
  check(Options.RequireGotos, "bounded_join: require gotos");
  check(Options.PreventNewGotos, "bounded_join: prevent new gotos");
  check(Options.StrictlyLessGotos, "bounded_join: strict less gotos");
  check(Options.MustImproveRelativeQuality, "bounded_join: quality");
  check(Options.MaxOptIters == 8, "bounded_join: max iterations");
  check(Options.MaxInputBlocks == 200, "bounded_join: max input blocks");

  StructuredCFG Cfg = makeAcyclicTerminalJoinCfg(false);
  PhoenixStructurer Phoenix;
  StructuringEvaluator Evaluator;
  StructuringEvaluation Initial = Evaluator.evaluate(Cfg, Phoenix);
  check(Initial.Succeeded, "bounded_join: initial structuring failed");
  check(!Initial.Gotos.empty(), "bounded_join: expected initial goto");

  BoundedAcyclicJoinDuplication Pass;
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Phoenix);
  check(Result.Succeeded && Result.Changed,
        "bounded_join: acyclic terminal join was not accepted");
  check(Result.Evaluation.Succeeded,
        "bounded_join: accepted candidate failed structuring");
  check(Result.Evaluation.Gotos.empty(),
        "bounded_join: expected acyclic goto to be eliminated");
  check(Result.Output.blocks().size() == Cfg.blocks().size() + 1,
        "bounded_join: expected one copied block");
  bool SawCopy = false;
  for (const CFGBlock &Block : Result.Output.blocks()) {
    if (Block.Origin != CFGBlockOrigin::Copied) {
      continue;
    }
    SawCopy = true;
    check(Block.CreatedBy == CFGBlockCreator::SAILRDeoptimization,
          "bounded_join: copy creator not recorded");
    check(Block.CopyKind == CFGBlockCopyKind::RegionCopy,
          "bounded_join: copy kind not recorded");
    check(Block.SourceBlock == 5 && Block.CopiedFromBlock == 5,
          "bounded_join: source/from block mismatch");
    check(Block.BodyBlock == Block.Id,
          "bounded_join: copied body not materialized");
  }
  check(SawCopy, "bounded_join: missing copied block");
  runRegionSimplifiers(Result.Output, Result.Evaluation.Tree,
                       Result.Evaluation.Tree.root());
  expectStructuredTreeEquivalent("bounded_join_acyclic_terminal",
                                 Cfg, 0, Result.Output,
                                 Result.Evaluation.Tree);

  SAILRStructurer Sailr;
  StructuredCFG PostCfg;
  StructuredTree Tree = Sailr.structure(Cfg, &PostCfg);
  runRegionSimplifiers(PostCfg, Tree, Tree.root());
  expectStructuredTreeEquivalent("bounded_join_acyclic_terminal_sailr",
                                 Cfg, 0, PostCfg, Tree);
  check(GotoManager::collect(Tree).empty(),
        "bounded_join: SAILR pipeline left a goto");
}

void testBoundedAcyclicJoinDuplicationRejectsOverBudget() {
  StructuredCFG Cfg = makeAcyclicTerminalJoinCfg(true);
  PhoenixStructurer Phoenix;
  StructuringEvaluator Evaluator;
  StructuringEvaluation Initial = Evaluator.evaluate(Cfg, Phoenix);
  check(Initial.Succeeded, "bounded_join_budget: initial structuring failed");
  check(!Initial.Gotos.empty(),
        "bounded_join_budget: expected initial goto for budget case");

  BoundedAcyclicJoinDuplication Pass;
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Phoenix);
  check(!Result.Changed && !Result.Succeeded,
        "bounded_join_budget: over-budget join must be rejected");
  for (const CFGBlock &Block : Cfg.blocks()) {
    check(Block.Origin == CFGBlockOrigin::Original,
          "bounded_join_budget: input mutated");
  }
}

void testBoundedAcyclicJoinDuplicationRejectsLoopHeader() {
  // Loop header block 1 has one predecessor outside its SCC (block 0) and one
  // backedge predecessor inside the SCC (block 5).  It must not be duplicated.
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 2}, 3201, false));
  Cfg.addBlock(makeBranchBlock(1, {3, 4}, 3202, false));
  Cfg.addBlock(makeCFGBlock(2, {4}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(3, {5}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(4, {5}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(5, {1, 6}, 3203, false));
  Cfg.addBlock(makeCFGBlock(6, {}, TerminatorKind::Return, true));

  SAILRStructurer Sailr;
  StructuredCFG PostCfg;
  StructuredTree Tree = Sailr.structure(Cfg, &PostCfg);
  check(Tree.root() != InvalidNodeId,
        "bounded_join_loop_header: missing tree root");
  if (Tree.root() == InvalidNodeId) {
    return;
  }
  runRegionSimplifiers(PostCfg, Tree, Tree.root());
  expectStructuredTreeEquivalent("bounded_join_loop_header_equiv", Cfg, 0,
                                 PostCfg, Tree);
  check(countCopiedBlocksFromSource(PostCfg, 1) == 0,
        "bounded_join_loop_header: loop header was duplicated");
  check(!GotoManager::collect(Tree).empty(),
        "bounded_join_loop_header: expected loop-header goto to remain");
}

void testBoundedAcyclicJoinDuplicationRejectsNestedLoopHeader() {
  // Nested loops: block 2 is the inner loop header.  Its predecessors {1, 3}
  // both belong to the outer SCC {1,2,3,4}, so an SCC-only check wrongly
  // accepts Join=2.  Dominance must reject it because block 2 dominates the
  // backedge predecessor 3.
  StructuredCFG Cfg;
  Cfg.addBlock(makeCFGBlock(0, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(1, {2, 5}, 3301, false));
  Cfg.addBlock(makeBranchBlock(2, {3, 4}, 3302, true));
  Cfg.addBlock(makeCFGBlock(3, {2}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(4, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(5, {}, TerminatorKind::Return, true));
  check(!BoundedAcyclicJoinDuplication::isJoinMergeStructurallySafe(Cfg, 2),
        "bounded_join_nested_loop: inner loop header must be rejected");

  PhoenixStructurer Phoenix;
  StructuringEvaluator Evaluator;
  StructuringEvaluation Initial = Evaluator.evaluate(Cfg, Phoenix);
  check(Initial.Succeeded, "bounded_join_nested_loop: initial structuring failed");

  BoundedAcyclicJoinDuplication Pass;
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Phoenix);
  check(countCopiedBlocksFromSource(Result.Output, 2) == 0,
        "bounded_join_nested_loop: inner loop header was duplicated");

  SAILRStructurer Sailr;
  StructuredCFG PostCfg;
  StructuredTree Tree = Sailr.structure(Cfg, &PostCfg);
  check(Tree.root() != InvalidNodeId,
        "bounded_join_nested_loop: missing tree root");
  if (Tree.root() == InvalidNodeId) {
    return;
  }
  runRegionSimplifiers(PostCfg, Tree, Tree.root());
  expectStructuredTreeEquivalent("bounded_join_nested_loop_equiv", Cfg, 0,
                                 PostCfg, Tree);
  check(countCopiedBlocksFromSource(PostCfg, 2) == 0,
        "bounded_join_nested_loop: SAILR duplicated inner loop header");
}

void testBoundedAcyclicJoinDuplicationRejectsDephicationJoin() {
  StructuredCFG Cfg = makeAcyclicTerminalJoinCfg(false);
  Cfg.addDephicationVVar("phi_merge", 5);

  PhoenixStructurer Phoenix;
  StructuringEvaluator Evaluator;
  StructuringEvaluation Initial = Evaluator.evaluate(Cfg, Phoenix);
  check(Initial.Succeeded,
        "bounded_join_dephication: initial structuring failed");
  check(!Initial.Gotos.empty(),
        "bounded_join_dephication: expected initial goto");

  BoundedAcyclicJoinDuplication Pass;
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Phoenix);
  check(!Result.Changed && !Result.Succeeded,
        "bounded_join_dephication: dephication join must be rejected");
  check(countCopiedBlocksFromSource(Result.Output, 5) == 0,
        "bounded_join_dephication: join was copied despite dephication vvar");
  for (const CFGBlock &Block : Cfg.blocks()) {
    check(Block.Origin == CFGBlockOrigin::Original,
          "bounded_join_dephication: input mutated");
  }
}

void testBoundedAcyclicJoinDuplicationRejectsThreePredJoin() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeCFGBlock(0, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(1, {2, 3}, 3501, false));
  Cfg.addBlock(makeBranchBlock(2, {4, 5}, 3502, false));
  Cfg.addBlock(makeBranchBlock(3, {5, 6}, 3503, false));
  Cfg.addBlock(makeBranchBlock(4, {5, 7}, 3504, false));
  Cfg.addBlock(makeCFGBlock(5, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeCFGBlock(6, {7}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(7, {}, TerminatorKind::Return, true));

  PhoenixStructurer Phoenix;
  StructuringEvaluator Evaluator;
  StructuringEvaluation Initial = Evaluator.evaluate(Cfg, Phoenix);
  check(Initial.Succeeded, "bounded_join_three_preds: initial structuring failed");
  check(!Initial.Gotos.empty(),
        "bounded_join_three_preds: expected initial goto");

  BoundedAcyclicJoinDuplication Pass;
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Phoenix);
  check(!Result.Changed && !Result.Succeeded,
        "bounded_join_three_preds: 3-predecessor join must be rejected");
  check(countCopiedBlocksFromSource(Result.Output, 5) == 0,
        "bounded_join_three_preds: join was copied despite MaxJoinPreds=2");
}

const Region *findNaturalLoopRegion(const RegionTree &Regions,
                                    BlockId Head) {
  for (const Region &R : Regions.regions()) {
    if (R.Kind == RegionKind::NaturalLoop && R.Head == Head) {
      return &R;
    }
  }
  return nullptr;
}

bool regionBlocksContain(const Region &R, BlockId Block) {
  return std::find(R.Blocks.begin(), R.Blocks.end(), Block) != R.Blocks.end();
}

void checkLaminarRegionSubtree(const RegionTree &Regions, RegionId Id,
                               const std::string &Name) {
  const Region *Parent = Regions.getRegion(Id);
  check(Parent != nullptr, Name + ": missing region in tree");
  if (Parent == nullptr) {
    return;
  }
  for (std::size_t I = 0; I < Parent->Children.size(); ++I) {
    RegionId ChildId = Parent->Children[I];
    const Region *Child = Regions.getRegion(ChildId);
    check(Child != nullptr, Name + ": missing child region");
    if (Child == nullptr) {
      continue;
    }
    for (BlockId Block : Child->Blocks) {
      check(regionBlocksContain(*Parent, Block),
            Name + ": child region block not contained in parent");
    }
    for (std::size_t J = I + 1; J < Parent->Children.size(); ++J) {
      const Region *Sibling = Regions.getRegion(Parent->Children[J]);
      if (Sibling == nullptr) {
        continue;
      }
      for (BlockId Block : Child->Blocks) {
        check(!regionBlocksContain(*Sibling, Block),
              Name + ": sibling regions have overlapping blocks");
      }
    }
    checkLaminarRegionSubtree(Regions, ChildId, Name);
  }
}

void checkLaminarRegionTree(const RegionTree &Regions,
                            const std::string &Name) {
  check(Regions.root() != InvalidRegionId &&
            Regions.getRegion(Regions.root()) != nullptr,
        Name + ": missing region tree root");
  if (Regions.root() == InvalidRegionId ||
      Regions.getRegion(Regions.root()) == nullptr) {
    return;
  }
  std::map<RegionId, unsigned> ParentCounts;
  for (const Region &R : Regions.regions()) {
    for (RegionId Child : R.Children) {
      ++ParentCounts[Child];
    }
  }
  for (const Region &R : Regions.regions()) {
    if (R.Id == Regions.root()) {
      check(ParentCounts[R.Id] == 0, Name + ": root region has a parent");
    } else {
      check(ParentCounts[R.Id] == 1,
            Name + ": non-root region must have exactly one parent");
    }
  }
  checkLaminarRegionSubtree(Regions, Regions.root(), Name);
}

bool regionTreeContainsDescendant(const RegionTree &Regions, RegionId Ancestor,
                                  RegionId Descendant) {
  const Region *Region = Regions.getRegion(Ancestor);
  if (Region == nullptr) {
    return false;
  }
  for (RegionId Child : Region->Children) {
    if (Child == Descendant ||
        regionTreeContainsDescendant(Regions, Child, Descendant)) {
      return true;
    }
  }
  return false;
}

void testExitBridgeLoopInlinePositive() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeCFGBlock(0, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(1, {2, 5}, 4101, true));
  Cfg.addBlock(makeBranchBlock(2, {3, 4}, 4102, false));
  Cfg.addBlock(makeCFGBlock(3, {5}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(4, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(5, {6, 7}, 4103, false));
  Cfg.addBlock(makeCFGBlock(6, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeCFGBlock(7, {}, TerminatorKind::Return, true));

  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  const Region *Loop = findNaturalLoopRegion(Regions, 1);
  check(Loop != nullptr, "exit_bridge_positive: missing natural loop region");
  if (Loop != nullptr) {
    check(regionBlocksContain(*Loop, 3),
          "exit_bridge_positive: bridge block was not absorbed into loop");
    check(Loop->Successors.size() == 1 && Loop->Successors.front() == 5,
          "exit_bridge_positive: loop should have single follow block 5");
  }

  checkStructuringSoundnessFixture("exit_bridge_loop_inline_positive", Cfg);
  for (std::string_view StructurerName : {"phoenix", "sailr"}) {
    const std::string Name =
        "exit_bridge_positive_" + std::string(StructurerName);
    std::unique_ptr<Structurer> Structurer =
        createStructurer(StructurerName);
    check(Structurer != nullptr, Name + ": missing structurer");
    if (!Structurer) {
      continue;
    }
    StructuredCFG PostCfg;
    StructuredTree Tree = Structurer->structure(Cfg, &PostCfg);
    runRegionSimplifiers(PostCfg, Tree, Tree.root());
    check(GotoManager::collect(Tree).empty(),
          Name + ": bridge layout must eliminate gotos");
  }
}

void testExitBridgeLoopInlineRejectsMultiPred() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 8}, 4111, false));
  Cfg.addBlock(makeBranchBlock(1, {2, 5}, 4112, true));
  Cfg.addBlock(makeBranchBlock(2, {3, 4}, 4113, false));
  Cfg.addBlock(makeCFGBlock(3, {5}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(4, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(5, {6, 7}, 4114, false));
  Cfg.addBlock(makeCFGBlock(6, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeCFGBlock(7, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeCFGBlock(8, {3}, TerminatorKind::Fallthrough, true));

  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  const Region *Loop = findNaturalLoopRegion(Regions, 1);
  check(Loop != nullptr,
        "exit_bridge_multipred: missing natural loop region");
  if (Loop != nullptr) {
    check(!regionBlocksContain(*Loop, 3),
          "exit_bridge_multipred: multi-predecessor bridge must not be "
          "absorbed into loop");
  }
  checkStructuringSoundnessFixture("exit_bridge_loop_inline_multipred", Cfg);
}

StructuredCFG makeClosedTerminalSubLoopCfg(bool EscapeSubloop) {
  StructuredCFG Cfg;
  Cfg.addBlock(makeCFGBlock(0, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(1, {2, 9}, 4201, false));
  Cfg.addBlock(makeBranchBlock(2, {3, 8}, 4202, false));
  Cfg.addBlock(makeBranchBlock(3, {4, 5}, 4203, false));
  Cfg.addBlock(makeCFGBlock(4, {}, TerminatorKind::Unreachable, true));
  Cfg.addBlock(makeBranchBlock(5, {6, 7}, 4204, false));
  if (EscapeSubloop) {
    Cfg.addBlock(makeCFGBlock(6, {10}, TerminatorKind::Fallthrough, true));
  } else {
    Cfg.addBlock(makeCFGBlock(6, {}, TerminatorKind::Unreachable, true));
  }
  Cfg.addBlock(makeCFGBlock(7, {5}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(8, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(9, {}, TerminatorKind::Return, true));
  if (EscapeSubloop) {
    Cfg.addBlock(makeCFGBlock(10, {}, TerminatorKind::Return, true));
  }
  return Cfg;
}

void testLoopPrivateTerminalsClosedSubloopPositive() {
  StructuredCFG Cfg = makeClosedTerminalSubLoopCfg(false);
  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  const Region *Outer = findNaturalLoopRegion(Regions, 1);
  const Region *Inner = findNaturalLoopRegion(Regions, 5);
  check(Outer != nullptr && Inner != nullptr,
        "closed_terminal_subloop_positive: missing loop region");
  if (Outer != nullptr) {
    for (BlockId Block : {3, 4, 5, 6, 7}) {
      check(regionBlocksContain(*Outer, Block),
            "closed_terminal_subloop_positive: outer loop missing terminal "
            "subgraph block");
    }
    check(Outer->Successors.size() == 1 && Outer->Successors.front() == 9,
          "closed_terminal_subloop_positive: outer loop should follow block 9");
  }
  if (Inner != nullptr) {
    for (BlockId Block : {5, 6, 7}) {
      check(regionBlocksContain(*Inner, Block),
            "closed_terminal_subloop_positive: inner loop missing block");
    }
  }
  checkStructuringSoundnessFixture("closed_terminal_subloop_positive", Cfg);
  for (std::string_view StructurerName : {"phoenix", "sailr"}) {
    const std::string Name =
        "closed_terminal_subloop_positive_" + std::string(StructurerName);
    std::unique_ptr<Structurer> Structurer =
        createStructurer(StructurerName);
    check(Structurer != nullptr, Name + ": missing structurer");
    if (!Structurer) {
      continue;
    }
    StructuredCFG PostCfg;
    StructuredTree Tree = Structurer->structure(Cfg, &PostCfg);
    runRegionSimplifiers(PostCfg, Tree, Tree.root());
    check(GotoManager::collect(Tree).empty(),
          Name + ": absorbed terminal subloop should not leave gotos");
  }
}

void testLoopPrivateTerminalsClosedSubloopRejectsEscape() {
  StructuredCFG Cfg = makeClosedTerminalSubLoopCfg(true);
  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  const Region *Outer = findNaturalLoopRegion(Regions, 1);
  const Region *Inner = findNaturalLoopRegion(Regions, 5);
  check(Outer != nullptr && Inner != nullptr,
        "closed_terminal_subloop_escape: missing loop region");
  if (Outer != nullptr) {
    for (BlockId Block : {3, 4, 5, 6, 7}) {
      check(!regionBlocksContain(*Outer, Block),
            "closed_terminal_subloop_escape: escaping subloop blocks must not "
            "be absorbed into outer loop");
    }
  }
  if (Inner != nullptr) {
    check(regionBlocksContain(*Inner, 5) &&
              regionBlocksContain(*Inner, 7) &&
              !regionBlocksContain(*Inner, 6),
          "closed_terminal_subloop_escape: inner loop must keep only its "
          "cycle blocks");
  }
  checkStructuringSoundnessFixture("closed_terminal_subloop_escape", Cfg);
}

void testBoundedAcyclicJoinDuplicationThreePredOption() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeCFGBlock(0, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(1, {2, 3}, 4301, false));
  Cfg.addBlock(makeBranchBlock(2, {4, 5}, 4302, false));
  Cfg.addBlock(makeBranchBlock(3, {5, 6}, 4303, false));
  Cfg.addBlock(makeBranchBlock(4, {5, 7}, 4304, false));
  CFGBlock Join;
  Join.Id = 5;
  Join.Terminator = TerminatorKind::Return;
  Join.Statements.push_back(PayloadRef{1005});
  // Keep ReturnDuplicatorLow from absorbing this join so the test exercises
  // BoundedAcyclicJoinDuplication's MaxJoinPreds gate directly.
  Join.CallCount = 3;
  Cfg.addBlock(std::move(Join));
  Cfg.addBlock(makeCFGBlock(6, {7}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(7, {}, TerminatorKind::Return, true));

  SAILRDeoptimizationPipelineOptions DefaultOptions;
  check(DefaultOptions.BoundedJoinMaxPreds == 2,
        "bounded_join_option: shared default MaxJoinPreds must stay 2");

  PhoenixStructurer Phoenix;
  StructuringEvaluator Evaluator;
  StructuringEvaluation Initial = Evaluator.evaluate(Cfg, Phoenix);
  check(Initial.Succeeded && !Initial.Gotos.empty(),
        "bounded_join_option: expected initial goto");
  BoundedAcyclicJoinDuplication DefaultPass;
  StructuringOptimizationResult DefaultResult =
      DefaultPass.analyze(Cfg, Phoenix);
  check(!DefaultResult.Changed,
        "bounded_join_option: default MaxJoinPreds=2 must reject 3-pred join");

  BoundedAcyclicJoinDuplication Pass(
      BoundedAcyclicJoinDuplication::defaultOptions(),
      /*MaxFunctionBlocks=*/200, /*MaxJoinPreds=*/3);
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Phoenix);
  check(Result.Succeeded && Result.Changed,
        "bounded_join_option: MaxJoinPreds=3 should accept 3-pred join");
  check(Result.Evaluation.Gotos.empty(),
        "bounded_join_option: 3-pred join copy should remove goto");
  check(countCopiedBlocksFromSource(Result.Output, 5) >= 1,
        "bounded_join_option: expected copied join block");
  runRegionSimplifiers(Result.Output, Result.Evaluation.Tree,
                       Result.Evaluation.Tree.root());
  expectStructuredTreeEquivalent("bounded_join_option_manual_equiv", Cfg, 0,
                                 Result.Output, Result.Evaluation.Tree);

  SAILRStructurer DefaultSailr;
  StructuredCFG DefaultPostCfg;
  StructuredTree DefaultTree = DefaultSailr.structure(Cfg, &DefaultPostCfg);
  runRegionSimplifiers(DefaultPostCfg, DefaultTree, DefaultTree.root());
  check(countCopiedBlocksFromSource(DefaultPostCfg, 5) == 0,
        "bounded_join_option: default SAILR must not copy 3-pred join");
  expectStructuredTreeEquivalent("bounded_join_option_default_reject_equiv",
                                 Cfg, 0, DefaultPostCfg, DefaultTree);

  SAILRDeoptimizationPipelineOptions EVMOptions = DefaultOptions;
  EVMOptions.BoundedJoinMaxPreds = 3;
  SAILRStructurer EVMSailr(/*ImprovePhoenix=*/true, /*PostDomMaxEdges=*/10,
                           /*PostDomMaxGraphSize=*/50, EVMOptions);
  StructuredCFG EVMPostCfg;
  StructuredTree EVMTree = EVMSailr.structure(Cfg, &EVMPostCfg);
  check(countCopiedBlocksFromSource(EVMPostCfg, 5) >= 1,
        "bounded_join_option: EVM structurer should copy 3-pred join");
  check(GotoManager::collect(EVMTree).empty(),
        "bounded_join_option: EVM structurer should eliminate goto");
  runRegionSimplifiers(EVMPostCfg, EVMTree, EVMTree.root());
  expectStructuredTreeEquivalent("bounded_join_option_evm_equiv", Cfg, 0,
                                 EVMPostCfg, EVMTree);
  SAILRDeoptimizationPipelineOptions GlobalDefault =
      defaultSAILRDeoptimizationPipelineOptions();
  check(GlobalDefault.BoundedJoinMaxPreds == 2,
        "bounded_join_option: global default options were mutated");
}

void expectSoundAndZeroGotoForStructurers(const std::string &Name,
                                          const StructuredCFG &Cfg) {
  for (std::string_view StructurerName : {"phoenix", "sailr"}) {
    const std::string FullName =
        Name + "_" + std::string(StructurerName);
    std::unique_ptr<Structurer> Structurer =
        createStructurer(StructurerName);
    check(Structurer != nullptr, FullName + ": failed to create structurer");
    if (!Structurer) {
      continue;
    }
    StructuredCFG PostCfg;
    StructuredTree Tree = Structurer->structure(Cfg, &PostCfg);
    check(Tree.root() != InvalidNodeId &&
              Tree.getNode(Tree.root()) != nullptr,
          FullName + ": structurer returned no root");
    if (Tree.root() == InvalidNodeId ||
        Tree.getNode(Tree.root()) == nullptr) {
      continue;
    }
    runRegionSimplifiers(PostCfg, Tree, Tree.root());
    check(GotoManager::collect(Tree).empty(),
          FullName + ": expected zero gotos");
    expectStructuredTreeEquivalent(FullName, Cfg, 0, PostCfg, Tree,
                                   VerifyMode::WholeFunction);
  }
}

void testLaminarOuterLoopCoveringRoot() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {2, 1}, 4401, true));
  Cfg.addBlock(makeBranchBlock(1, {1, 3}, 4402, true));
  Cfg.addBlock(makeBranchBlock(2, {0, 3}, 4403, true));
  Cfg.addBlock(makeCFGBlock(3, {}, TerminatorKind::Unreachable, true));

  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  const Region *Outer = findNaturalLoopRegion(Regions, 0);
  const Region *Inner = findNaturalLoopRegion(Regions, 1);
  const Region *Root = Regions.getRegion(Regions.root());
  check(Outer != nullptr && Inner != nullptr && Root != nullptr,
        "critical_laminar_outer_root: missing loop/root region");
  if (Outer != nullptr) {
    for (BlockId Block : {0, 1, 2, 3}) {
      check(regionBlocksContain(*Outer, Block),
            "critical_laminar_outer_root: outer loop missing block");
    }
    check(Outer->Successors.empty(),
          "critical_laminar_outer_root: outer loop covers whole CFG");
  }
  if (Inner != nullptr) {
    check(regionBlocksContain(*Inner, 1),
          "critical_laminar_outer_root: inner loop missing head");
  }
  if (Outer != nullptr && Inner != nullptr && Root != nullptr) {
    check(Root->Children.size() == 1 && Root->Children.front() == Outer->Id,
          "critical_laminar_outer_root: outer loop must be sole root child");
    check(std::find(Outer->Children.begin(), Outer->Children.end(),
                    Inner->Id) != Outer->Children.end(),
          "critical_laminar_outer_root: inner loop must be child of outer");
  }
  checkLaminarRegionTree(Regions, "critical_laminar_outer_root");
  checkStructuringSoundnessFixture("critical_laminar_outer_root", Cfg);
}

StructuredCFG makeLatchPrivateTerminalCfg(bool HeaderHasStatements) {
  StructuredCFG Cfg;
  Cfg.addBlock(makeCFGBlock(0, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(1, {2, 5}, 4411, HeaderHasStatements));
  Cfg.addBlock(makeBranchBlock(2, {1, 3}, 4412, HeaderHasStatements));
  Cfg.addBlock(makeCFGBlock(3, {}, TerminatorKind::Unreachable, true));
  Cfg.addBlock(makeCFGBlock(5, {}, TerminatorKind::Return, true));
  return Cfg;
}

void testLatchPrivateTerminalLoopExit() {
  for (bool HeaderHasStatements : {true, false}) {
    StructuredCFG Cfg = makeLatchPrivateTerminalCfg(HeaderHasStatements);
    const std::string Name =
        std::string("latch_private_terminal_") +
        (HeaderHasStatements ? "statementful" : "statementless");
    RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
    const Region *Loop = findNaturalLoopRegion(Regions, 1);
    check(Loop != nullptr, Name + ": missing natural loop region");
    if (Loop != nullptr) {
      check(regionBlocksContain(*Loop, 3),
            Name + ": private terminal was not absorbed into loop");
      check(Loop->Successors.size() == 1 && Loop->Successors.front() == 5,
            Name + ": loop follow must stay external block 5");
    }
    checkStructuringSoundnessFixture(Name, Cfg);
  }
}

StructuredCFG makeNestedClosedTerminalSubloopCfg() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeCFGBlock(0, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(1, {2, 12}, 4421, true));
  Cfg.addBlock(makeBranchBlock(2, {3, 11}, 4422, true));
  Cfg.addBlock(makeBranchBlock(3, {4, 9}, 4423, true));
  Cfg.addBlock(makeCFGBlock(4, {5}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(5, {6, 10}, 4424, true));
  Cfg.addBlock(makeCFGBlock(6, {7}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(7, {5}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(9, {3}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(10, {}, TerminatorKind::Unreachable, true));
  Cfg.addBlock(makeCFGBlock(11, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(12, {}, TerminatorKind::Return, true));
  return Cfg;
}

void testNestedClosedTerminalSubloops() {
  StructuredCFG Cfg = makeNestedClosedTerminalSubloopCfg();
  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  const Region *Outer = findNaturalLoopRegion(Regions, 1);
  const Region *Middle = findNaturalLoopRegion(Regions, 3);
  const Region *Inner = findNaturalLoopRegion(Regions, 5);
  check(Outer != nullptr && Middle != nullptr && Inner != nullptr,
        "nested_closed_subloops: missing nested loop region");
  if (Outer != nullptr) {
    for (BlockId Block : {1, 2, 3, 4, 5, 6, 7, 9, 10, 11}) {
      check(regionBlocksContain(*Outer, Block),
            "nested_closed_subloops: outer loop missing absorbed block");
    }
    check(Outer->Successors.size() == 1 && Outer->Successors.front() == 12,
          "nested_closed_subloops: outer loop follow must be block 12");
  }
  if (Middle != nullptr) {
    for (BlockId Block : {3, 4, 5, 6, 7, 9, 10}) {
      check(regionBlocksContain(*Middle, Block),
            "nested_closed_subloops: middle loop missing absorbed block");
    }
  }
  if (Inner != nullptr) {
    for (BlockId Block : {5, 6, 7, 10}) {
      check(regionBlocksContain(*Inner, Block),
            "nested_closed_subloops: inner loop missing absorbed block");
    }
  }
  if (Outer != nullptr && Middle != nullptr && Inner != nullptr) {
    check(regionTreeContainsDescendant(Regions, Outer->Id, Middle->Id),
          "nested_closed_subloops: middle loop must be child of outer");
    check(regionTreeContainsDescendant(Regions, Middle->Id, Inner->Id),
          "nested_closed_subloops: inner loop must be child of middle");
  }
  checkLaminarRegionTree(Regions, "nested_closed_subloops");
  expectSoundAndZeroGotoForStructurers("nested_closed_subloops", Cfg);
}

StructuredCFG makeThreePredStatementJoinCfg() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeCFGBlock(0, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(1, {2, 3}, 4301, true));
  Cfg.addBlock(makeBranchBlock(2, {4, 5}, 4302, true));
  Cfg.addBlock(makeBranchBlock(3, {5, 6}, 4303, true));
  Cfg.addBlock(makeBranchBlock(4, {5, 7}, 4304, true));
  CFGBlock Join;
  Join.Id = 5;
  Join.Terminator = TerminatorKind::Return;
  Join.Statements.push_back(PayloadRef{1005});
  Join.CallCount = 3;
  Cfg.addBlock(std::move(Join));
  Cfg.addBlock(makeCFGBlock(6, {7}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(7, {}, TerminatorKind::Return, true));
  return Cfg;
}

void testBoundedAcyclicJoinDuplicationFunctionBlockBudget() {
  StructuredCFG Cfg = makeThreePredStatementJoinCfg();
  PhoenixStructurer Phoenix;
  StructuringEvaluator Evaluator;
  StructuringEvaluation Initial = Evaluator.evaluate(Cfg, Phoenix);
  check(Initial.Succeeded && !Initial.Gotos.empty(),
        "bounded_join_block_budget: expected initial structured goto");
  check(Cfg.blocks().size() == 8,
        "bounded_join_block_budget: fixture must have 8 blocks");

  for (std::size_t MaxBlocks : {std::size_t{8}, std::size_t{9}}) {
    const std::string Name =
        "bounded_join_block_budget_reject_" + std::to_string(MaxBlocks);
    BoundedAcyclicJoinDuplication GuardPass(
        BoundedAcyclicJoinDuplication::defaultOptions(), MaxBlocks,
        /*MaxJoinPreds=*/3);
    StructuringOptimizationResult GuardResult =
        GuardPass.analyze(Cfg, Phoenix);
    check(!GuardResult.Changed && !GuardResult.Succeeded,
          Name + ": copy must be rejected when output would exceed budget");
    check(GuardResult.Output.blocks().size() <= MaxBlocks,
          Name + ": output block count exceeded MaxFunctionBlocks");
    check(countCopiedBlocksFromSource(GuardResult.Output, 5) == 0,
          Name + ": join must not be copied over budget");
    for (const CFGBlock &Block : GuardResult.Output.blocks()) {
      check(Block.Origin == CFGBlockOrigin::Original,
            Name + ": rejected budget case mutated output");
    }
  }

  BoundedAcyclicJoinDuplication Pass(
      BoundedAcyclicJoinDuplication::defaultOptions(),
      /*MaxFunctionBlocks=*/10, /*MaxJoinPreds=*/3);
  StructuringOptimizationResult Result = Pass.analyze(Cfg, Phoenix);
  check(Result.Succeeded && Result.Changed,
        "bounded_join_block_budget: exact budget should be accepted");
  check(Result.Output.blocks().size() <= 10,
        "bounded_join_block_budget: accepted output exceeded budget");
  check(Result.Output.blocks().size() == Cfg.blocks().size() + 2,
        "bounded_join_block_budget: expected two new join copies");
  check(countCopiedBlocksFromSource(Result.Output, 5) >= 2,
        "bounded_join_block_budget: CopyPreds >= 2 not exercised");
  check(Result.Evaluation.Gotos.empty(),
        "bounded_join_block_budget: copied joins should remove goto");
  runRegionSimplifiers(Result.Output, Result.Evaluation.Tree,
                       Result.Evaluation.Tree.root());
  expectStructuredTreeEquivalent("bounded_join_block_budget_equiv", Cfg, 0,
                                 Result.Output, Result.Evaluation.Tree);
}

void testExitBridgeLoopInlinePolarityReversed() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeCFGBlock(0, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(1, {5, 2}, 4501, true));
  Cfg.addBlock(makeBranchBlock(2, {3, 4}, 4502, true));
  Cfg.addBlock(makeCFGBlock(3, {5}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(4, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(5, {6, 7}, 4503, false));
  Cfg.addBlock(makeCFGBlock(6, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeCFGBlock(7, {}, TerminatorKind::Return, true));

  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  const Region *Loop = findNaturalLoopRegion(Regions, 1);
  check(Loop != nullptr,
        "exit_bridge_polarity_reversed: missing natural loop");
  if (Loop != nullptr) {
    check(regionBlocksContain(*Loop, 3),
          "exit_bridge_polarity_reversed: bridge was not absorbed");
    check(Loop->Successors.size() == 1 && Loop->Successors.front() == 5,
          "exit_bridge_polarity_reversed: loop follow must be block 5");
  }
  expectSoundAndZeroGotoForStructurers("exit_bridge_polarity_reversed", Cfg);
}

void testExitBridgeHeaderDirectBranch() {
  for (bool BridgeIsTrue : {false, true}) {
    StructuredCFG Cfg;
    Cfg.addBlock(makeCFGBlock(0, {1}, TerminatorKind::Fallthrough, true));
    if (BridgeIsTrue) {
      Cfg.addBlock(makeBranchBlock(1, {3, 2}, 4511, true));
    } else {
      Cfg.addBlock(makeBranchBlock(1, {2, 3}, 4511, true));
    }
    Cfg.addBlock(makeBranchBlock(2, {1, 4}, 4512, true));
    Cfg.addBlock(makeCFGBlock(3, {4}, TerminatorKind::Fallthrough, true));
    Cfg.addBlock(makeCFGBlock(4, {}, TerminatorKind::Return, true));
    const std::string Name =
        std::string("exit_bridge_header_direct_") +
        (BridgeIsTrue ? "true" : "false");
    RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
    const Region *Loop = findNaturalLoopRegion(Regions, 1);
    check(Loop != nullptr, Name + ": missing natural loop");
    if (Loop != nullptr) {
      check(regionBlocksContain(*Loop, 3),
            Name + ": header-direct bridge was not absorbed");
      check(Loop->Successors.size() == 1 && Loop->Successors.front() == 4,
            Name + ": loop follow must be block 4");
    }
    expectSoundAndZeroGotoForStructurers(Name, Cfg);
  }

  // Negative: the loop header directly branches to a Return terminal that
  // does not forward to the loop's other exit; it must not be absorbed.
  StructuredCFG Cfg;
  Cfg.addBlock(makeCFGBlock(0, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(1, {2, 3}, 4521, true));
  Cfg.addBlock(makeBranchBlock(2, {1, 4}, 4522, true));
  Cfg.addBlock(makeCFGBlock(3, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeCFGBlock(4, {}, TerminatorKind::Return, true));
  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  const Region *Loop = findNaturalLoopRegion(Regions, 1);
  check(Loop != nullptr,
        "exit_bridge_header_direct_terminal: missing natural loop");
  if (Loop != nullptr) {
    check(!regionBlocksContain(*Loop, 3),
          "exit_bridge_header_direct_terminal: terminal must not be absorbed");
    check(Loop->Successors.size() == 2 &&
              std::find(Loop->Successors.begin(), Loop->Successors.end(),
                        3) != Loop->Successors.end() &&
              std::find(Loop->Successors.begin(), Loop->Successors.end(),
                        4) != Loop->Successors.end(),
          "exit_bridge_header_direct_terminal: both exits must remain");
  }
  checkStructuringSoundnessFixture("exit_bridge_header_direct_terminal", Cfg);
}

void testExitBridgeLoopInlineRejectsSwitchPred() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeCFGBlock(0, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(1, {2, 5}, 4531, true));
  CFGBlock Switch;
  Switch.Id = 2;
  Switch.Terminator = TerminatorKind::Switch;
  Switch.Condition = PayloadRef{4532};
  Switch.Statements.push_back(PayloadRef{1002});
  Switch.Successors = {3, 4};
  Switch.Cases.push_back({PayloadRef{4533}, 4, std::int64_t{1}});
  Cfg.addBlock(std::move(Switch));
  Cfg.addBlock(makeCFGBlock(3, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(4, {5}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(5, {}, TerminatorKind::Return, true));

  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  const Region *Loop = findNaturalLoopRegion(Regions, 1);
  check(Loop != nullptr, "exit_bridge_switch_pred: missing natural loop");
  if (Loop != nullptr) {
    check(!regionBlocksContain(*Loop, 4),
          "exit_bridge_switch_pred: switch-pred bridge must not be absorbed");
    check(Loop->Successors.size() == 2 &&
              std::find(Loop->Successors.begin(), Loop->Successors.end(),
                        4) != Loop->Successors.end() &&
              std::find(Loop->Successors.begin(), Loop->Successors.end(),
                        5) != Loop->Successors.end(),
          "exit_bridge_switch_pred: both exits must remain");
  }
  checkStructuringSoundnessFixture("exit_bridge_switch_pred", Cfg);
}

void testExitBridgeLoopInlineRejectsDuplicateBridgeEdges() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeCFGBlock(0, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(1, {2, 4}, 4541, true));
  Cfg.addBlock(makeBranchBlock(2, {3, 3}, 4542, true));
  Cfg.addBlock(makeCFGBlock(3, {5}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(4, {1, 6}, 4543, true));
  Cfg.addBlock(makeCFGBlock(5, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeCFGBlock(6, {}, TerminatorKind::Return, true));

  RegionTree Regions = RegionIdentifier::identifyRoot(Cfg);
  const Region *Loop = findNaturalLoopRegion(Regions, 1);
  check(Loop != nullptr,
        "exit_bridge_duplicate_edges: missing natural loop");
  if (Loop != nullptr) {
    check(!regionBlocksContain(*Loop, 3),
          "exit_bridge_duplicate_edges: bridge must not be absorbed");
    check(Loop->Successors.size() == 2 &&
              std::find(Loop->Successors.begin(), Loop->Successors.end(),
                        2) != Loop->Successors.end() &&
              std::find(Loop->Successors.begin(), Loop->Successors.end(),
                        6) != Loop->Successors.end(),
          "exit_bridge_duplicate_edges: loop exits must stay {2, 6}");
  }
  checkLaminarRegionTree(Regions, "exit_bridge_duplicate_edges");
  checkStructuringSoundnessFixture("exit_bridge_duplicate_edges", Cfg);
}

void testStructurerRegistryCanonicalNames() {
  for (std::string_view Name : {"sailr", "structured-sailr", "SAILR",
                                "Structured-Sailr"}) {
    check(canonicalStructurerName(Name) == "sailr",
          "structurer_registry: alias/case did not canonicalize to sailr");
  }
  check(canonicalStructurerName("structured-phoenix") == "phoenix",
        "structurer_registry: structured-phoenix canonical name");
  check(canonicalStructurerName("structured-goto") == "goto",
        "structurer_registry: structured-goto canonical name");
  check(canonicalStructurerName("missing").empty(),
        "structurer_registry: unknown name must canonicalize to empty");
  check(resolveStructurerName("phoenix").empty(),
        "structurer_registry: CLI alias resolver must keep its contract");
}

// ---------------------------------------------------------------------------
// Solidity finite-domain indicator fallback
// ---------------------------------------------------------------------------

struct FallbackTreeScan {
  std::size_t GotoCount = 0;
  std::size_t UnrenderableBreakCount = 0;
  std::size_t OutsideContinueCount = 0;
  std::set<std::uint32_t> IndicatorVars;
  bool HasSetIndicator = false;
  bool HasIndicatorDispatcher = false;
};

struct FallbackScanContext {
  bool InLoop = false;
  bool InSwitch = false;
  BlockId LoopBreakTarget = InvalidBlockId;
};

void collectConditionIndicatorVars(const StructuredConditionPtr &Condition,
                                   std::set<std::uint32_t> &Vars) {
  if (Condition == nullptr) {
    return;
  }
  if (Condition->NodeKind == StructuredCondition::Kind::IndicatorEq) {
    Vars.insert(Condition->IndicatorVar);
  }
  collectConditionIndicatorVars(Condition->Left, Vars);
  collectConditionIndicatorVars(Condition->Right, Vars);
}

void scanFallbackTree(const StructuredTree &Tree, NodeId Id,
                      FallbackScanContext Context, FallbackTreeScan &Scan) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return;
  }
  collectConditionIndicatorVars(Node->ConditionTree, Scan.IndicatorVars);
  if (Node->Kind == StructuredNodeKind::SetIndicator) {
    Scan.HasSetIndicator = true;
    Scan.IndicatorVars.insert(Node->IndicatorVar);
  }
  if (Node->Kind == StructuredNodeKind::InfiniteLoop &&
      Node->IsIndicatorFallback) {
    Scan.HasIndicatorDispatcher = true;
  }
  if (Node->Kind == StructuredNodeKind::Goto) {
    ++Scan.GotoCount;
  }
  if (Node->Kind == StructuredNodeKind::Break) {
    bool Unrenderable = false;
    if (Context.InSwitch) {
      Unrenderable = Node->Target != InvalidBlockId;
    } else if (Context.InLoop) {
      Unrenderable = Node->Target != InvalidBlockId &&
                     Context.LoopBreakTarget != InvalidBlockId &&
                     Node->Target != Context.LoopBreakTarget;
    } else {
      Unrenderable = Node->Target != InvalidBlockId;
    }
    if (Unrenderable) {
      ++Scan.UnrenderableBreakCount;
    }
  }
  if (Node->Kind == StructuredNodeKind::Continue && !Context.InLoop) {
    ++Scan.OutsideContinueCount;
  }
  FallbackScanContext ChildContext = Context;
  if (Node->Kind == StructuredNodeKind::While ||
      Node->Kind == StructuredNodeKind::DoWhile ||
      Node->Kind == StructuredNodeKind::InfiniteLoop) {
    ChildContext.InLoop = true;
    ChildContext.InSwitch = false;
    ChildContext.LoopBreakTarget = Node->BreakTarget;
  } else if (Node->Kind == StructuredNodeKind::Switch) {
    ChildContext.InSwitch = true;
  }
  if (Node->Kind == StructuredNodeKind::Sequence) {
    for (NodeId Child : Node->Children) {
      scanFallbackTree(Tree, Child, Context, Scan);
    }
    return;
  }
  if (Node->Kind == StructuredNodeKind::If) {
    if (Node->Then != InvalidNodeId || Node->Else != InvalidNodeId) {
      scanFallbackTree(Tree, Node->Then, Context, Scan);
      scanFallbackTree(Tree, Node->Else, Context, Scan);
    } else {
      for (NodeId Child : Node->Children) {
        scanFallbackTree(Tree, Child, Context, Scan);
      }
    }
    return;
  }
  if (Node->Kind == StructuredNodeKind::Switch) {
    if (!Node->StructuredCases.empty() ||
        Node->Default != InvalidNodeId) {
      for (const StructuredSwitchCase &Case : Node->StructuredCases) {
        scanFallbackTree(Tree, Case.Body, ChildContext, Scan);
      }
      scanFallbackTree(Tree, Node->Default, ChildContext, Scan);
    } else {
      for (NodeId Child : Node->Children) {
        scanFallbackTree(Tree, Child, Context, Scan);
      }
    }
    return;
  }
  if (Node->Kind == StructuredNodeKind::While ||
      Node->Kind == StructuredNodeKind::DoWhile ||
      Node->Kind == StructuredNodeKind::InfiniteLoop) {
    if (Node->Body != InvalidNodeId) {
      scanFallbackTree(Tree, Node->Body, ChildContext, Scan);
    } else {
      for (NodeId Child : Node->Children) {
        scanFallbackTree(Tree, Child, ChildContext, Scan);
      }
    }
  }
}

void expectIndicatorFallbackLowers(
    const std::string &Name, const StructuredCFG &Cfg,
    StructuredTree &Tree, std::size_t ExpectedRegions) {
  expectStructuredTreeEquivalent(Name + ": original tree", Cfg, 0, Cfg, Tree,
                                 VerifyMode::WholeFunction);
  notdec::backend::structuring::IndicatorFallbackStats Stats =
      notdec::backend::structuring::runIndicatorFallback(Cfg, Tree);
  check(Stats.Changed, Name + ": fallback did not trigger");
  check(!Stats.Failed, Name + ": fallback unexpectedly failed");
  check(Stats.RegionCount == ExpectedRegions,
        Name + ": expected " + std::to_string(ExpectedRegions) +
            " regions, got " + std::to_string(Stats.RegionCount));
  check(Stats.StateCount >= Stats.MaxRegionStates,
        Name + ": total state count must cover max region state count");
  check(Stats.MaxRegionStates >= 1 && Stats.MaxRegionStates <= 64,
        Name + ": unexpected max region state count " +
            std::to_string(Stats.MaxRegionStates));
  check(Stats.IndicatorVars.size() == 1 &&
            Stats.IndicatorVars.count(0) == 1,
        Name + ": fallback must use only indicator variable 0");
  FallbackTreeScan Scan;
  scanFallbackTree(Tree, Tree.root(), FallbackScanContext{}, Scan);
  check(Scan.GotoCount == 0,
        Name + ": lowered tree still has Goto nodes: " +
            std::to_string(Scan.GotoCount));
  check(Scan.UnrenderableBreakCount == 0,
        Name + ": lowered tree still has unrenderable Break nodes: " +
            std::to_string(Scan.UnrenderableBreakCount));
  check(Scan.OutsideContinueCount == 0,
        Name + ": lowered tree still has Continue outside loop: " +
            std::to_string(Scan.OutsideContinueCount));
  check(Scan.HasSetIndicator,
        Name + ": lowered tree is missing SetIndicator");
  check(Scan.HasIndicatorDispatcher,
        Name + ": lowered tree is missing the indicator dispatcher loop");
  check(Scan.IndicatorVars.size() == 1 && Scan.IndicatorVars.count(0) == 1,
        Name + ": lowered tree must only refer to indicator variable 0");
  for (const StructuredNode &Node : Tree.nodes()) {
    check(Node.Kind != StructuredNodeKind::Goto,
          Name + ": compacted tree still contains a Goto node");
  }
  expectStructuredTreeEquivalent(Name, Cfg, 0, Cfg, Tree,
                                 VerifyMode::WholeFunction);
}

void expectIndicatorFallbackFailsAtomically(const std::string &Name,
                                            const StructuredCFG &Cfg,
                                            StructuredTree &Tree) {
  const std::size_t BeforeNodes = Tree.nodes().size();
  const NodeId BeforeRoot = Tree.root();
  notdec::backend::structuring::IndicatorFallbackStats Stats =
      notdec::backend::structuring::runIndicatorFallback(Cfg, Tree);
  check(Stats.Failed, Name + ": fallback must report Failed");
  check(!Stats.Changed, Name + ": failed fallback must report Changed=false");
  check(Stats.RegionCount == 0 && Stats.StateCount == 0 &&
            Stats.MaxRegionStates == 0 && Stats.IndicatorVars.empty(),
        Name + ": failed fallback must clear stats");
  check(Tree.nodes().size() == BeforeNodes,
        Name + ": failed fallback must roll back appended tree nodes");
  check(Tree.root() == BeforeRoot,
        Name + ": failed fallback must leave the tree root unchanged");
}

void testStructuredTreeIndicatorNodes() {
  StructuredCFG EmptyCfg;
  {
    StructuredTree Tree;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    StructuredNode Set = treeNode(StructuredNodeKind::SetIndicator);
    Set.IndicatorVar = 0;
    Set.IndicatorValue = 1;
    Root.Children.push_back(Tree.addNode(std::move(Set)));
    StructuredNode IfNode = treeNode(StructuredNodeKind::If);
    IfNode.ConditionTree = makeStructuredConditionIndicatorEq(0, 1);
    IfNode.Then = Tree.addNode(treeNode(StructuredNodeKind::Return));
    IfNode.Else = Tree.addNode(treeNode(StructuredNodeKind::Unreachable));
    Root.Children.push_back(Tree.addNode(std::move(IfNode)));
    Tree.setRoot(Tree.addNode(std::move(Root)));
    CFExpr Built =
        buildTreeChecked("tree_indicator_mapping", Tree, EmptyCfg);
    CFExpr Expected = CFExpr::Seq(
        CFExpr::SetIndicator(0, 1),
        CFExpr::If(BoolExpr::IndicatorEq(0, 1), CFExpr::Return(),
                   CFExpr::Unreachable()));
    expectEquivalent("tree_indicator_mapping", Built, Expected);
  }
  {
    StructuredTree Tree;
    StructuredNode IfNode = treeNode(StructuredNodeKind::If);
    IfNode.ConditionTree =
        makeStructuredConditionIndicatorEq(0, 2, /*Negated=*/true);
    IfNode.Then = Tree.addNode(treeNode(StructuredNodeKind::Return));
    IfNode.Else = Tree.addNode(treeNode(StructuredNodeKind::Unreachable));
    Tree.setRoot(Tree.addNode(std::move(IfNode)));
    CFExpr Built =
        buildTreeChecked("tree_indicator_negated_condition", Tree, EmptyCfg);
    CFExpr Expected = CFExpr::If(
        BoolExpr::Not(BoolExpr::IndicatorEq(0, 2)), CFExpr::Return(),
        CFExpr::Unreachable());
    expectEquivalent("tree_indicator_negated_condition", Built, Expected);
  }
  {
    StructuredTree Tree;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    StructuredNode Set = treeNode(StructuredNodeKind::SetIndicator);
    Set.IndicatorVar = 0;
    Set.IndicatorValue = 0;
    Root.Children.push_back(Tree.addNode(std::move(Set)));
    StructuredNode IfNode = treeNode(StructuredNodeKind::If);
    IfNode.ConditionTree = makeStructuredConditionIndicatorEq(0, 0);
    IfNode.Then = Tree.addNode(treeNode(StructuredNodeKind::Return));
    IfNode.Else = Tree.addNode(treeNode(StructuredNodeKind::Unreachable));
    Root.Children.push_back(Tree.addNode(std::move(IfNode)));
    Tree.setRoot(Tree.addNode(std::move(Root)));
    CFExpr Built =
        buildTreeChecked("tree_indicator_initialized_equiv", Tree, EmptyCfg);
    expectEquivalent("tree_indicator_initialized_equiv", Built,
                     CFExpr::Return());
  }
  {
    StructuredTree Tree;
    StructuredNode IfNode = treeNode(StructuredNodeKind::If);
    IfNode.ConditionTree = makeStructuredConditionIndicatorEq(0, 0);
    IfNode.Then = Tree.addNode(treeNode(StructuredNodeKind::Return));
    IfNode.Else = Tree.addNode(treeNode(StructuredNodeKind::Unreachable));
    Tree.setRoot(Tree.addNode(std::move(IfNode)));
    CFExpr Built = buildTreeChecked(
        "tree_indicator_uninitialized_counterexample", Tree, EmptyCfg);
    VerifyResult Result = expectNotEquivalent(
        "tree_indicator_uninitialized_counterexample", Built,
        CFExpr::Return());
    if (Result.Witness) {
      auto It = Result.Witness->InitialIndicators.find(0);
      check(It != Result.Witness->InitialIndicators.end() && !It->second,
            "tree_indicator_uninitialized_counterexample: witness should use "
            "a fresh indicator value");
    }
  }
}

void testIndicatorFallbackForwardCrossBranchGoto() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 2}, 10, true));
  Cfg.addBlock(makeCFGBlock(1, {3}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(2, {3}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(3, {}, TerminatorKind::Return, true));

  StructuredTree Tree;
  StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
  Root.Children.push_back(Tree.addNode(treeLabel(0)));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(0, {1000})));
  StructuredNode IfNode = treeNode(StructuredNodeKind::If, 0);
  IfNode.Condition = PayloadRef{10};
  StructuredNode Then = treeNode(StructuredNodeKind::Sequence);
  Then.Children.push_back(Tree.addNode(treeLabel(1)));
  Then.Children.push_back(Tree.addNode(treeBasicBlock(1, {1001})));
  Then.Children.push_back(Tree.addNode(treeGoto(3)));
  IfNode.Then = Tree.addNode(std::move(Then));
  StructuredNode Else = treeNode(StructuredNodeKind::Sequence);
  Else.Children.push_back(Tree.addNode(treeLabel(2)));
  Else.Children.push_back(Tree.addNode(treeBasicBlock(2, {1002})));
  Else.Children.push_back(Tree.addNode(treeLabel(3)));
  Else.Children.push_back(Tree.addNode(treeBasicBlock(3, {1003})));
  IfNode.Else = Tree.addNode(std::move(Else));
  Root.Children.push_back(Tree.addNode(std::move(IfNode)));
  Tree.setRoot(Tree.addNode(std::move(Root)));

  expectIndicatorFallbackLowers(
      "indicator_fallback_forward_cross_branch", Cfg, Tree, 1);
}

void testIndicatorFallbackInterleavedDiamond() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 2}, 10, true));
  Cfg.addBlock(makeBranchBlock(1, {3, 4}, 11, true));
  Cfg.addBlock(makeCFGBlock(2, {4}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(3, {5}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(4, {5, 6}, 12, true));
  Cfg.addBlock(makeCFGBlock(5, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeCFGBlock(6, {}, TerminatorKind::Return, true));

  StructuredTree Tree;
  StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
  Root.Children.push_back(Tree.addNode(treeLabel(0)));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(0, {1000})));
  StructuredNode OuterIf = treeNode(StructuredNodeKind::If, 0);
  OuterIf.Condition = PayloadRef{10};

  StructuredNode Then = treeNode(StructuredNodeKind::Sequence);
  Then.Children.push_back(Tree.addNode(treeLabel(1)));
  Then.Children.push_back(Tree.addNode(treeBasicBlock(1, {1001})));
  StructuredNode InnerIf = treeNode(StructuredNodeKind::If, 1);
  InnerIf.Condition = PayloadRef{11};
  StructuredNode InnerThen = treeNode(StructuredNodeKind::Sequence);
  InnerThen.Children.push_back(Tree.addNode(treeLabel(3)));
  InnerThen.Children.push_back(Tree.addNode(treeBasicBlock(3, {1003})));
  InnerThen.Children.push_back(Tree.addNode(treeGoto(5)));
  InnerIf.Then = Tree.addNode(std::move(InnerThen));
  StructuredNode InnerElse = treeNode(StructuredNodeKind::Sequence);
  InnerElse.Children.push_back(Tree.addNode(treeLabel(4)));
  InnerElse.Children.push_back(Tree.addNode(treeBasicBlock(4, {1004})));
  StructuredNode DeepIf = treeNode(StructuredNodeKind::If, 4);
  DeepIf.Condition = PayloadRef{12};
  StructuredNode DeepThen = treeNode(StructuredNodeKind::Sequence);
  DeepThen.Children.push_back(Tree.addNode(treeLabel(5)));
  DeepThen.Children.push_back(Tree.addNode(treeBasicBlock(5, {1005})));
  DeepIf.Then = Tree.addNode(std::move(DeepThen));
  StructuredNode DeepElse = treeNode(StructuredNodeKind::Sequence);
  DeepElse.Children.push_back(Tree.addNode(treeLabel(6)));
  DeepElse.Children.push_back(Tree.addNode(treeBasicBlock(6, {1006})));
  DeepIf.Else = Tree.addNode(std::move(DeepElse));
  InnerElse.Children.push_back(Tree.addNode(std::move(DeepIf)));
  InnerIf.Else = Tree.addNode(std::move(InnerElse));
  Then.Children.push_back(Tree.addNode(std::move(InnerIf)));
  OuterIf.Then = Tree.addNode(std::move(Then));

  StructuredNode Else = treeNode(StructuredNodeKind::Sequence);
  Else.Children.push_back(Tree.addNode(treeLabel(2)));
  Else.Children.push_back(Tree.addNode(treeBasicBlock(2, {1002})));
  Else.Children.push_back(Tree.addNode(treeGoto(4)));
  OuterIf.Else = Tree.addNode(std::move(Else));
  Root.Children.push_back(Tree.addNode(std::move(OuterIf)));
  Tree.setRoot(Tree.addNode(std::move(Root)));

  expectIndicatorFallbackLowers(
      "indicator_fallback_interleaved_diamond", Cfg, Tree, 1);
}

void testIndicatorFallbackIrreduciblePseudoLoop() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 2}, 10, true));
  Cfg.addBlock(makeBranchBlock(1, {2, 3}, 11, true));
  Cfg.addBlock(makeCFGBlock(2, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(3, {}, TerminatorKind::Return, true));

  StructuredTree Tree;
  StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
  Root.Children.push_back(Tree.addNode(treeLabel(0)));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(0, {1000})));
  StructuredNode OuterIf = treeNode(StructuredNodeKind::If, 0);
  OuterIf.Condition = PayloadRef{10};

  StructuredNode Then = treeNode(StructuredNodeKind::Sequence);
  Then.Children.push_back(Tree.addNode(treeLabel(1)));
  Then.Children.push_back(Tree.addNode(treeBasicBlock(1, {1001})));
  StructuredNode InnerIf = treeNode(StructuredNodeKind::If, 1);
  InnerIf.Condition = PayloadRef{11};
  StructuredNode InnerThen = treeNode(StructuredNodeKind::Sequence);
  InnerThen.Children.push_back(Tree.addNode(treeLabel(2)));
  InnerThen.Children.push_back(Tree.addNode(treeBasicBlock(2, {1002})));
  InnerThen.Children.push_back(Tree.addNode(treeGoto(1)));
  InnerIf.Then = Tree.addNode(std::move(InnerThen));
  InnerIf.Else = Tree.addNode(treeGoto(3));
  Then.Children.push_back(Tree.addNode(std::move(InnerIf)));
  OuterIf.Then = Tree.addNode(std::move(Then));
  OuterIf.Else = Tree.addNode(treeGoto(2));
  Root.Children.push_back(Tree.addNode(std::move(OuterIf)));
  Root.Children.push_back(Tree.addNode(treeLabel(3)));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(3, {1003})));
  Tree.setRoot(Tree.addNode(std::move(Root)));

  expectIndicatorFallbackLowers(
      "indicator_fallback_irreducible_pseudo_loop", Cfg, Tree, 1);
}

void testIndicatorFallbackSwitchTargetedBreak() {
  StructuredCFG Cfg;
  CFGBlock Switch;
  Switch.Id = 0;
  Switch.Terminator = TerminatorKind::Switch;
  Switch.Condition = PayloadRef{20};
  Switch.Statements.push_back(PayloadRef{1000});
  Switch.Successors = {1, 2};
  Switch.Cases.push_back({PayloadRef{21}, 2});
  Cfg.addBlock(std::move(Switch));
  Cfg.addBlock(makeCFGBlock(1, {3}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(2, {3}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(3, {}, TerminatorKind::Return, true));

  StructuredTree Tree;
  StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
  Root.Children.push_back(Tree.addNode(treeLabel(0)));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(0, {1000})));
  StructuredNode SwitchNode = treeNode(StructuredNodeKind::Switch, 0);
  SwitchNode.Condition = PayloadRef{20};
  StructuredNode CaseBody = treeNode(StructuredNodeKind::Sequence);
  CaseBody.Children.push_back(Tree.addNode(treeLabel(2)));
  CaseBody.Children.push_back(Tree.addNode(treeBasicBlock(2, {1002})));
  StructuredNode TargetedBreak = treeNode(StructuredNodeKind::Break);
  TargetedBreak.Target = 3;
  CaseBody.Children.push_back(Tree.addNode(std::move(TargetedBreak)));
  SwitchNode.StructuredCases.push_back(
      {PayloadRef{21}, 2, Tree.addNode(std::move(CaseBody))});
  StructuredNode DefaultBody = treeNode(StructuredNodeKind::Sequence);
  DefaultBody.Children.push_back(Tree.addNode(treeLabel(1)));
  DefaultBody.Children.push_back(Tree.addNode(treeBasicBlock(1, {1001})));
  DefaultBody.Children.push_back(
      Tree.addNode(treeNode(StructuredNodeKind::Break)));
  SwitchNode.Default = Tree.addNode(std::move(DefaultBody));
  Root.Children.push_back(Tree.addNode(std::move(SwitchNode)));
  Root.Children.push_back(Tree.addNode(treeLabel(3)));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(3, {1003})));
  Tree.setRoot(Tree.addNode(std::move(Root)));

  expectIndicatorFallbackLowers(
      "indicator_fallback_switch_targeted_break", Cfg, Tree, 1);
}

void testIndicatorFallbackMultipleLocalRegions() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 2}, 10, true));
  Cfg.addBlock(makeBranchBlock(1, {3, 4}, 11, true));
  Cfg.addBlock(makeBranchBlock(2, {5, 6}, 12, true));
  Cfg.addBlock(makeCFGBlock(3, {4}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(4, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeCFGBlock(5, {6}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(6, {}, TerminatorKind::Return, true));

  StructuredTree Tree;
  StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
  Root.Children.push_back(Tree.addNode(treeLabel(0)));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(0, {1000})));
  StructuredNode OuterIf = treeNode(StructuredNodeKind::If, 0);
  OuterIf.Condition = PayloadRef{10};

  StructuredNode Then = treeNode(StructuredNodeKind::Sequence);
  Then.Children.push_back(Tree.addNode(treeLabel(1)));
  Then.Children.push_back(Tree.addNode(treeBasicBlock(1, {1001})));
  StructuredNode FirstIf = treeNode(StructuredNodeKind::If, 1);
  FirstIf.Condition = PayloadRef{11};
  StructuredNode FirstThen = treeNode(StructuredNodeKind::Sequence);
  FirstThen.Children.push_back(Tree.addNode(treeLabel(3)));
  FirstThen.Children.push_back(Tree.addNode(treeBasicBlock(3, {1003})));
  FirstThen.Children.push_back(Tree.addNode(treeGoto(4)));
  FirstIf.Then = Tree.addNode(std::move(FirstThen));
  StructuredNode FirstElse = treeNode(StructuredNodeKind::Sequence);
  FirstElse.Children.push_back(Tree.addNode(treeLabel(4)));
  FirstElse.Children.push_back(Tree.addNode(treeBasicBlock(4, {1004})));
  FirstIf.Else = Tree.addNode(std::move(FirstElse));
  Then.Children.push_back(Tree.addNode(std::move(FirstIf)));
  OuterIf.Then = Tree.addNode(std::move(Then));

  StructuredNode Else = treeNode(StructuredNodeKind::Sequence);
  Else.Children.push_back(Tree.addNode(treeLabel(2)));
  Else.Children.push_back(Tree.addNode(treeBasicBlock(2, {1002})));
  StructuredNode SecondIf = treeNode(StructuredNodeKind::If, 2);
  SecondIf.Condition = PayloadRef{12};
  StructuredNode SecondThen = treeNode(StructuredNodeKind::Sequence);
  SecondThen.Children.push_back(Tree.addNode(treeLabel(5)));
  SecondThen.Children.push_back(Tree.addNode(treeBasicBlock(5, {1005})));
  SecondThen.Children.push_back(Tree.addNode(treeGoto(6)));
  SecondIf.Then = Tree.addNode(std::move(SecondThen));
  StructuredNode SecondElse = treeNode(StructuredNodeKind::Sequence);
  SecondElse.Children.push_back(Tree.addNode(treeLabel(6)));
  SecondElse.Children.push_back(Tree.addNode(treeBasicBlock(6, {1006})));
  SecondIf.Else = Tree.addNode(std::move(SecondElse));
  Else.Children.push_back(Tree.addNode(std::move(SecondIf)));
  OuterIf.Else = Tree.addNode(std::move(Else));
  Root.Children.push_back(Tree.addNode(std::move(OuterIf)));
  Tree.setRoot(Tree.addNode(std::move(Root)));

  expectIndicatorFallbackLowers(
      "indicator_fallback_multiple_local_regions", Cfg, Tree, 2);
}

void testIndicatorFallbackLoopWithContinueAndEscapeGoto() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeCFGBlock(0, {1}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeBranchBlock(1, {2, 3}, 10, false));
  Cfg.addBlock(makeBranchBlock(2, {1, 4}, 11, true));
  Cfg.addBlock(makeCFGBlock(3, {}, TerminatorKind::Return, true));
  Cfg.addBlock(makeCFGBlock(4, {}, TerminatorKind::Return, true));

  StructuredTree Tree;
  StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
  Root.Children.push_back(Tree.addNode(treeLabel(0)));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(0, {1000})));
  StructuredNode Loop = treeNode(StructuredNodeKind::While, 1);
  Loop.Condition = PayloadRef{10};
  StructuredNode Body = treeNode(StructuredNodeKind::Sequence);
  Body.Children.push_back(Tree.addNode(treeLabel(2)));
  Body.Children.push_back(Tree.addNode(treeBasicBlock(2, {1002})));
  StructuredNode BodyIf = treeNode(StructuredNodeKind::If, 2);
  BodyIf.Condition = PayloadRef{11};
  BodyIf.Then = Tree.addNode(treeNode(StructuredNodeKind::Continue));
  BodyIf.Else = Tree.addNode(treeGoto(4));
  Body.Children.push_back(Tree.addNode(std::move(BodyIf)));
  Loop.Body = Tree.addNode(std::move(Body));
  Root.Children.push_back(Tree.addNode(std::move(Loop)));
  Root.Children.push_back(Tree.addNode(treeLabel(3)));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(3, {1003})));
  Root.Children.push_back(Tree.addNode(treeLabel(4)));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(4, {1004})));
  Tree.setRoot(Tree.addNode(std::move(Root)));

  expectIndicatorFallbackLowers(
      "indicator_fallback_loop_continue_escape_goto", Cfg, Tree, 1);
}

void testIndicatorFallbackSwitchWithBreakBranchFollowedByBlock() {
  StructuredCFG Cfg;
  CFGBlock SwitchBlock;
  SwitchBlock.Id = 0;
  SwitchBlock.Terminator = TerminatorKind::Switch;
  SwitchBlock.Condition = PayloadRef{7};
  SwitchBlock.Successors = {2, 1}; // default 2 first, case 8 -> 1
  SwitchBlock.Cases.push_back({PayloadRef{8}, 1});
  Cfg.addBlock(std::move(SwitchBlock));
  Cfg.addBlock(makeCFGBlock(1, {}, TerminatorKind::Return, false));
  Cfg.addBlock(makeCFGBlock(2, {0}, TerminatorKind::Fallthrough, true));

  StructuredTree Tree;
  StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
  Root.Children.push_back(Tree.addNode(treeLabel(0)));
  StructuredNode SwitchNode = treeNode(StructuredNodeKind::Switch, 0);
  SwitchNode.Condition = PayloadRef{7};
  SwitchNode.StructuredCases.push_back(
      {PayloadRef{8}, 1, Tree.addNode(treeNode(StructuredNodeKind::Return))});
  SwitchNode.Default =
      Tree.addNode(treeNode(StructuredNodeKind::Break));
  Root.Children.push_back(Tree.addNode(std::move(SwitchNode)));
  Root.Children.push_back(Tree.addNode(treeBasicBlock(2, {1002})));
  Root.Children.push_back(Tree.addNode(treeGoto(0)));
  Tree.setRoot(Tree.addNode(std::move(Root)));

  expectIndicatorFallbackLowers(
      "indicator_fallback_switch_break_then_block", Cfg, Tree, 1);
  bool HasBlock2 = false;
  for (const StructuredNode &Node : Tree.nodes()) {
    if (Node.Kind == StructuredNodeKind::BasicBlock && Node.Block == 2) {
      HasBlock2 = true;
    }
  }
  check(HasBlock2,
        "indicator_fallback_switch_break_then_block: BasicBlock(2) must "
        "survive lowering");
}

void testIndicatorFallbackDoWhileCondAnchor() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {3, 32}, 10, false));
  Cfg.addBlock(makeBranchBlock(3, {32, 5}, 11, false));
  Cfg.addBlock(makeCFGBlock(5, {}, TerminatorKind::Return, false));
  Cfg.addBlock(
      makeCFGBlock(32, {3}, TerminatorKind::Fallthrough, true));

  StructuredTree Tree;
  StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
  StructuredNode IfNode = treeIf(10, InvalidNodeId, InvalidNodeId);
  IfNode.Then = Tree.addNode(treeGoto(0));
  StructuredNode DoWhileNode =
      treeDoWhile(11, InvalidNodeId, false, /*Block=*/0);
  DoWhileNode.Body = Tree.addNode(treeBasicBlock(32, {1032}));
  IfNode.Else = Tree.addNode(std::move(DoWhileNode));
  Root.Children.push_back(Tree.addNode(std::move(IfNode)));
  Tree.setRoot(Tree.addNode(std::move(Root)));

  expectIndicatorFallbackLowers(
      "indicator_fallback_do_while_cond_anchor", Cfg, Tree, 1);
}

void testIndicatorFallbackSwitchTargetedBreakDifferentTarget() {
  StructuredCFG Cfg;
  CFGBlock SwitchBlock;
  SwitchBlock.Id = 0;
  SwitchBlock.Terminator = TerminatorKind::Switch;
  SwitchBlock.Condition = PayloadRef{7};
  SwitchBlock.Successors = {9, 4}; // default 9 first, case 8 -> 4
  SwitchBlock.Cases.push_back({PayloadRef{8}, 4});
  Cfg.addBlock(std::move(SwitchBlock));
  Cfg.addBlock(makeCFGBlock(4, {5}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(5, {10}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(9, {10}, TerminatorKind::Fallthrough, true));
  Cfg.addBlock(makeCFGBlock(10, {}, TerminatorKind::Return, false));

  StructuredTree Tree;
  StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
  StructuredNode SwitchNode = treeNode(StructuredNodeKind::Switch, 0);
  SwitchNode.Condition = PayloadRef{7};
  StructuredNode CaseBody = treeNode(StructuredNodeKind::Sequence);
  CaseBody.Children.push_back(Tree.addNode(treeBasicBlock(4, {1004})));
  CaseBody.Children.push_back(Tree.addNode(treeBasicBlock(5, {1005})));
  StructuredNode BreakNode = treeNode(StructuredNodeKind::Break);
  BreakNode.Target = 4;
  CaseBody.Children.push_back(Tree.addNode(std::move(BreakNode)));
  SwitchNode.StructuredCases.push_back(
      {PayloadRef{8}, 4, Tree.addNode(std::move(CaseBody))});
  SwitchNode.Default = Tree.addNode(treeBasicBlock(9, {1009}));
  Root.Children.push_back(Tree.addNode(std::move(SwitchNode)));
  Tree.setRoot(Tree.addNode(std::move(Root)));

  expectIndicatorFallbackLowers(
      "indicator_fallback_switch_break_ignores_target", Cfg, Tree, 1);
}

void testIndicatorFallbackContinueOutsideLoop() {
  {
    StructuredCFG Cfg;
    Cfg.addBlock(makeCFGBlock(0, {0}, TerminatorKind::Fallthrough, false));
    StructuredTree Tree;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    Root.Children.push_back(Tree.addNode(treeLabel(0)));
    StructuredNode ContinueNode = treeNode(StructuredNodeKind::Continue);
    ContinueNode.Target = 0;
    Root.Children.push_back(Tree.addNode(std::move(ContinueNode)));
    Tree.setRoot(Tree.addNode(std::move(Root)));
    expectIndicatorFallbackLowers(
        "indicator_fallback_continue_outside_loop", Cfg, Tree, 1);
  }
  {
    StructuredCFG Cfg;
    Cfg.addBlock(makeCFGBlock(0, {0}, TerminatorKind::Fallthrough, false));
    StructuredTree Tree;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    StructuredNode First = treeNode(StructuredNodeKind::Sequence);
    First.Children.push_back(Tree.addNode(treeLabel(0)));
    First.Children.push_back(Tree.addNode(treeGoto(0)));
    Root.Children.push_back(Tree.addNode(std::move(First)));
    StructuredNode Second = treeNode(StructuredNodeKind::Sequence);
    Second.Children.push_back(Tree.addNode(treeLabel(1)));
    StructuredNode ContinueNode = treeNode(StructuredNodeKind::Continue);
    ContinueNode.Target = 1;
    Second.Children.push_back(Tree.addNode(std::move(ContinueNode)));
    Root.Children.push_back(Tree.addNode(std::move(Second)));
    Tree.setRoot(Tree.addNode(std::move(Root)));
    expectIndicatorFallbackLowers(
        "indicator_fallback_continue_outside_loop_two_regions", Cfg, Tree, 2);
  }
}

void testIndicatorFallbackFailureRollsBackAtomically() {
  {
    StructuredCFG Cfg;
    StructuredTree Tree;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    Root.Children.push_back(Tree.addNode(treeGoto(0)));
    Tree.setRoot(Tree.addNode(std::move(Root)));
    expectIndicatorFallbackFailsAtomically(
        "indicator_fallback_missing_anchor_fails_atomically", Cfg, Tree);
  }
  {
    StructuredCFG Cfg;
    StructuredTree Tree;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    StructuredNode First = treeNode(StructuredNodeKind::Sequence);
    First.Children.push_back(Tree.addNode(treeLabel(0)));
    First.Children.push_back(Tree.addNode(treeGoto(0)));
    Root.Children.push_back(Tree.addNode(std::move(First)));
    StructuredNode Second = treeNode(StructuredNodeKind::Sequence);
    Second.Children.push_back(Tree.addNode(treeLabel(1)));
    Second.Children.push_back(Tree.addNode(treeGoto(1)));
    Second.Children.push_back(Tree.addNode(treeGoto(InvalidBlockId)));
    Root.Children.push_back(Tree.addNode(std::move(Second)));
    Tree.setRoot(Tree.addNode(std::move(Root)));
    // The first region lowers and appends nodes before the second region's
    // invalid Goto fails; the whole operation must roll back atomically.
    expectIndicatorFallbackFailsAtomically(
        "indicator_fallback_partial_lower_fails_atomically", Cfg, Tree);
  }
}

void testIndicatorFallbackUnreachableStateEquivalent() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeBranchBlock(0, {1, 2}, 10, false));
  Cfg.addBlock(makeCFGBlock(1, {}, TerminatorKind::Unreachable, false));
  Cfg.addBlock(makeCFGBlock(2, {0}, TerminatorKind::Fallthrough, true));

  StructuredTree Tree;
  StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
  Root.Children.push_back(Tree.addNode(treeLabel(0)));
  StructuredNode IfNode = treeIf(10, InvalidNodeId, InvalidNodeId);
  IfNode.Block = 0;
  IfNode.Then = Tree.addNode(treeNode(StructuredNodeKind::Unreachable));
  IfNode.Else = Tree.addNode(treeBasicBlock(2, {1002}));
  Root.Children.push_back(Tree.addNode(std::move(IfNode)));
  Root.Children.push_back(Tree.addNode(treeGoto(0)));
  Tree.setRoot(Tree.addNode(std::move(Root)));

  expectIndicatorFallbackLowers(
      "indicator_fallback_unreachable_state_equiv", Cfg, Tree, 1);
  bool HasUnreachable = false;
  for (const StructuredNode &Node : Tree.nodes()) {
    if (Node.Kind == StructuredNodeKind::Unreachable) {
      HasUnreachable = true;
    }
  }
  check(HasUnreachable,
        "indicator_fallback_unreachable_state_equiv: Unreachable node must "
        "remain in the lowered dispatcher");
}

void testIndicatorFallbackRejectsMixedChildren() {
  {
    StructuredTree Tree;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    StructuredNode IfNode = treeIf(10, InvalidNodeId, InvalidNodeId);
    IfNode.Then = Tree.addNode(treeNode(StructuredNodeKind::Return));
    IfNode.Else = Tree.addNode(treeNode(StructuredNodeKind::Unreachable));
    IfNode.Children.push_back(Tree.addNode(treeBasicBlock(0, {1000})));
    Root.Children.push_back(Tree.addNode(std::move(IfNode)));
    Tree.setRoot(Tree.addNode(std::move(Root)));
    StructuredCFG Cfg;
    expectIndicatorFallbackFailsAtomically(
        "indicator_fallback_mixed_if_children_fails_atomically", Cfg, Tree);
  }
  {
    StructuredTree Tree;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    StructuredNode SwitchNode = treeNode(StructuredNodeKind::Switch, 0);
    SwitchNode.Condition = PayloadRef{7};
    SwitchNode.StructuredCases.push_back(
        {PayloadRef{8}, InvalidBlockId,
         Tree.addNode(treeNode(StructuredNodeKind::Return))});
    SwitchNode.Default =
        Tree.addNode(treeNode(StructuredNodeKind::Return));
    SwitchNode.Children.push_back(Tree.addNode(treeBasicBlock(1, {1001})));
    Root.Children.push_back(Tree.addNode(std::move(SwitchNode)));
    Tree.setRoot(Tree.addNode(std::move(Root)));
    StructuredCFG Cfg;
    expectIndicatorFallbackFailsAtomically(
        "indicator_fallback_mixed_switch_children_fails_atomically", Cfg,
        Tree);
  }
}

void testIndicatorFallbackDepthAndStateLimits() {
  {
    StructuredTree Tree;
    NodeId DeepChild = Tree.addNode(treeBasicBlock(0, {1000}));
    for (unsigned I = 0; I < 1030; ++I) {
      StructuredNode Seq = treeNode(StructuredNodeKind::Sequence);
      Seq.Children.push_back(DeepChild);
      DeepChild = Tree.addNode(std::move(Seq));
    }
    Tree.setRoot(DeepChild);
    StructuredCFG Cfg;
    expectIndicatorFallbackFailsAtomically(
        "indicator_fallback_depth_limit_fails_atomically", Cfg, Tree);
  }
  {
    StructuredTree Tree;
    StructuredNode Root = treeNode(StructuredNodeKind::Sequence);
    Root.Children.push_back(Tree.addNode(treeLabel(0)));
    StructuredNode SwitchNode = treeNode(StructuredNodeKind::Switch, 0);
    SwitchNode.Condition = PayloadRef{7};
    for (unsigned I = 0; I < 520; ++I) {
      StructuredNode CaseBody = treeNode(StructuredNodeKind::Sequence);
      if (I == 0) {
        CaseBody.Children.push_back(Tree.addNode(treeGoto(0)));
      }
      CaseBody.Children.push_back(
          Tree.addNode(treeNode(StructuredNodeKind::Break)));
      SwitchNode.StructuredCases.push_back(
          {PayloadRef{static_cast<PayloadId>(100 + I)}, InvalidBlockId,
           Tree.addNode(std::move(CaseBody))});
    }
    SwitchNode.Default = Tree.addNode(treeNode(StructuredNodeKind::Break));
    Root.Children.push_back(Tree.addNode(std::move(SwitchNode)));
    Root.Children.push_back(Tree.addNode(treeGoto(0)));
    Tree.setRoot(Tree.addNode(std::move(Root)));
    StructuredCFG Cfg;
    expectIndicatorFallbackFailsAtomically(
        "indicator_fallback_state_limit_fails_atomically", Cfg, Tree);
  }
}

std::uint64_t naiveStructuralKey(
    const llvm::Value *V, unsigned Depth,
    llvm::SmallPtrSetImpl<const llvm::Value *> &Active) {
  constexpr unsigned MaxDepth = 32;
  constexpr std::uint64_t CycleKey = 0x9e3779b97f4a7c15ULL;
  constexpr std::uint64_t DepthKey = 0xbf58476d1ce4e5b9ULL;
  constexpr std::uint64_t NullKey = 0x94d049bb133111ebULL;
  auto TypeKind = [](const llvm::Value *Val, llvm::StringRef Kind) {
    return llvm::hash_combine(
        Kind, Val->getType()->getTypeID(),
        Val->getType()->isSized()
            ? Val->getType()->getPrimitiveSizeInBits().getFixedValue()
            : 0);
  };
  if (V == nullptr) {
    return NullKey;
  }
  if (Depth >= MaxDepth) {
    return llvm::hash_combine(TypeKind(V, "depth"), DepthKey);
  }
  if (!Active.insert(V).second) {
    return CycleKey;
  }
  auto Key = [&](const llvm::Value *Operand) {
    return naiveStructuralKey(Operand, Depth + 1, Active);
  };
  std::uint64_t Result = NullKey;
  if (const auto *Int = llvm::dyn_cast<llvm::ConstantInt>(V)) {
    Result = llvm::hash_combine("const", Int->getType()->getIntegerBitWidth(),
                                llvm::hash_value(Int->getValue()));
  } else if (const auto *Arg = llvm::dyn_cast<llvm::Argument>(V)) {
    Result =
        llvm::hash_combine("arg", Arg->getArgNo(), Arg->getType()->getTypeID());
  } else if (const auto *Op = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    std::uint64_t L = Key(Op->getOperand(0));
    std::uint64_t R = Key(Op->getOperand(1));
    const unsigned Opcode = Op->getOpcode();
    const bool Commutative = Opcode == llvm::Instruction::Add ||
                             Opcode == llvm::Instruction::Mul ||
                             Opcode == llvm::Instruction::And ||
                             Opcode == llvm::Instruction::Or ||
                             Opcode == llvm::Instruction::Xor;
    Result = Commutative
                 ? llvm::hash_combine("binop", Opcode, std::min(L, R),
                                      std::max(L, R))
                 : llvm::hash_combine("binop", Opcode, L, R);
  } else if (const auto *Phi = llvm::dyn_cast<llvm::PHINode>(V)) {
    Result = llvm::hash_combine("phi", Phi->getNumIncomingValues());
    for (unsigned I = 0; I < Phi->getNumIncomingValues(); ++I) {
      Result = llvm::hash_combine(Result, Key(Phi->getIncomingValue(I)));
    }
  } else {
    Result = TypeKind(V, "value");
  }
  Active.erase(V);
  return Result;
}

void testStructuralKeySharedDagCache() {
  llvm::LLVMContext Context;
  auto Module = std::make_unique<llvm::Module>("m", Context);
  llvm::Type *I256 = llvm::Type::getIntNTy(Context, 256);
  llvm::FunctionType *FnTy =
      llvm::FunctionType::get(I256, {I256}, false);
  llvm::Function *F = llvm::Function::Create(
      FnTy, llvm::GlobalValue::ExternalLinkage, "dag", Module.get());
  llvm::BasicBlock *BB = llvm::BasicBlock::Create(Context, "entry", F);
  llvm::IRBuilder<> Builder(BB);
  std::vector<llvm::Value *> Layers;
  Layers.push_back(F->getArg(0));
  const unsigned LayerCount = 30;
  for (unsigned I = 1; I <= LayerCount; ++I) {
    Layers.push_back(Builder.CreateAdd(Layers.back(), Layers.back(),
                                       "x" + std::to_string(I)));
  }
  Builder.CreateRet(Layers.back());

  StructuralKeyCache Cache;
  const std::uint64_t CachedKey = Cache.key(Layers.back());
  check(Cache.key(Layers.back()) == CachedKey,
        "shared 30-layer DAG repeated query returns stable cached key");
  check(Cache.size() == LayerCount + 1,
        "shared 30-layer DAG caches every layer exactly once");

  std::uint64_t Expected = llvm::hash_combine(
      "arg", F->getArg(0)->getArgNo(), F->getArg(0)->getType()->getTypeID());
  const unsigned AddOpcode =
      llvm::cast<llvm::BinaryOperator>(Layers[1])->getOpcode();
  for (unsigned I = 1; I <= LayerCount; ++I) {
    const std::uint64_t L = Expected;
    const std::uint64_t R = Expected;
    Expected = llvm::hash_combine("binop", AddOpcode, std::min(L, R),
                                  std::max(L, R));
  }
  check(CachedKey == Expected,
        "shared 30-layer DAG key matches bitwise reference hash");

  llvm::SmallPtrSet<const llvm::Value *, 32> Active;
  const std::uint64_t NaiveSmallDepth =
      naiveStructuralKey(Layers[10], 0, Active);
  check(Cache.key(Layers[10]) == NaiveSmallDepth,
        "cached key matches naive uncached computation at small depth");
}

void testStructuralKeyCyclicPhiStability() {
  llvm::LLVMContext Context;
  auto Module = std::make_unique<llvm::Module>("m", Context);
  llvm::Type *I256 = llvm::Type::getIntNTy(Context, 256);
  llvm::FunctionType *FnTy =
      llvm::FunctionType::get(I256, {I256}, false);
  llvm::Function *F = llvm::Function::Create(
      FnTy, llvm::GlobalValue::ExternalLinkage, "loop", Module.get());
  llvm::BasicBlock *Entry =
      llvm::BasicBlock::Create(Context, "entry", F);
  llvm::BasicBlock *Loop = llvm::BasicBlock::Create(Context, "loop", F);
  llvm::BasicBlock *Exit = llvm::BasicBlock::Create(Context, "exit", F);
  llvm::IRBuilder<> EntryBuilder(Entry);
  EntryBuilder.CreateBr(Loop);
  llvm::IRBuilder<> LoopBuilder(Loop);
  llvm::PHINode *Phi = LoopBuilder.CreatePHI(I256, 2, "p");
  Phi->addIncoming(llvm::ConstantInt::get(I256, 0), Entry);
  llvm::Value *Next =
      LoopBuilder.CreateAdd(Phi, llvm::ConstantInt::get(I256, 1), "next");
  Phi->addIncoming(Next, Loop);
  llvm::Value *Cond = LoopBuilder.CreateICmpEQ(
      Next, llvm::ConstantInt::get(I256, 0), "cond");
  LoopBuilder.CreateCondBr(Cond, Loop, Exit);
  llvm::IRBuilder<> ExitBuilder(Exit);
  ExitBuilder.CreateRet(Next);

  StructuralKeyCache Cache;
  std::uint64_t NaivePhi = 0;
  {
    llvm::SmallPtrSet<const llvm::Value *, 32> Active;
    NaivePhi = naiveStructuralKey(Phi, 0, Active);
  }
  check(Cache.key(Phi) == NaivePhi,
        "cyclic phi structural key matches naive recursion");
  check(Cache.key(Phi) == NaivePhi,
        "cyclic phi structural key stays stable without caching");
  llvm::SmallPtrSet<const llvm::Value *, 32> Active;
  const std::uint64_t NaiveNext = naiveStructuralKey(Next, 0, Active);
  check(Cache.key(Next) == NaiveNext,
        "cyclic add structural key matches naive recursion");
}

void testStructuralKeyCyclicTruncatedCacheOrder() {
  llvm::LLVMContext Context;
  auto Module = std::make_unique<llvm::Module>("h1", Context);
  llvm::Type *I256 = llvm::Type::getIntNTy(Context, 256);
  llvm::FunctionType *FnTy =
      llvm::FunctionType::get(I256, {I256}, false);
  llvm::Function *F = llvm::Function::Create(
      FnTy, llvm::GlobalValue::ExternalLinkage, "h1", Module.get());
  llvm::BasicBlock *Entry =
      llvm::BasicBlock::Create(Context, "entry", F);
  llvm::BasicBlock *Loop = llvm::BasicBlock::Create(Context, "loop", F);
  llvm::IRBuilder<> EntryBuilder(Entry);
  EntryBuilder.CreateRet(llvm::ConstantInt::get(I256, 0));
  llvm::IRBuilder<> LoopBuilder(Loop);
  llvm::PHINode *X = LoopBuilder.CreatePHI(I256, 1, "X");
  llvm::Value *C = llvm::ConstantInt::get(I256, 1);
  llvm::Value *Y = LoopBuilder.CreateAdd(X, C, "Y");
  X->addIncoming(Y, Loop);
  // L1 -> ... -> L30 -> X (X sits at depth 30 when queried from L1).
  std::vector<llvm::Value *> L(31, nullptr);
  L[30] = LoopBuilder.CreateAdd(X, C, "L30");
  for (unsigned I = 30; I > 1; --I) {
    L[I - 1] =
        LoopBuilder.CreateAdd(L[I], C, "L" + std::to_string(I - 1));
  }
  // M1 -> ... -> M29 -> Y (Y sits at depth 29 when queried from M1).
  std::vector<llvm::Value *> M(30, nullptr);
  M[29] = LoopBuilder.CreateAdd(Y, C, "M29");
  for (unsigned I = 29; I > 1; --I) {
    M[I - 1] =
        LoopBuilder.CreateAdd(M[I], C, "M" + std::to_string(I - 1));
  }
  LoopBuilder.CreateBr(Loop);

  std::vector<const llvm::Value *> Values;
  for (unsigned I = 1; I <= 30; ++I) {
    Values.push_back(L[I]);
  }
  for (unsigned I = 1; I <= 29; ++I) {
    Values.push_back(M[I]);
  }
  Values.push_back(X);
  Values.push_back(Y);

  auto QueryAll = [&](const std::vector<const llvm::Value *> &Order) {
    StructuralKeyCache Cache;
    std::map<const llvm::Value *, std::uint64_t> Keys;
    for (const llvm::Value *V : Order) {
      Keys[V] = Cache.key(V);
    }
    return Keys;
  };

  std::vector<const llvm::Value *> LThenM = {L[1], M[1]};
  for (unsigned I = 2; I <= 30; ++I) {
    LThenM.push_back(L[I]);
  }
  for (unsigned I = 2; I <= 29; ++I) {
    LThenM.push_back(M[I]);
  }
  LThenM.push_back(X);
  LThenM.push_back(Y);

  std::vector<const llvm::Value *> MThenL = {M[1], L[1]};
  for (unsigned I = 2; I <= 29; ++I) {
    MThenL.push_back(M[I]);
  }
  for (unsigned I = 2; I <= 30; ++I) {
    MThenL.push_back(L[I]);
  }
  MThenL.push_back(X);
  MThenL.push_back(Y);

  const auto LThenMKeys = QueryAll(LThenM);
  const auto MThenLKeys = QueryAll(MThenL);
  bool AllOrdersMatch = true;
  for (const llvm::Value *V : Values) {
    AllOrdersMatch = AllOrdersMatch &&
                     LThenMKeys.at(V) == MThenLKeys.at(V);
  }
  check(AllOrdersMatch,
        "H-1 cyclic truncated keys are query-order independent for all "
        "L/M/X/Y values");

  StructuralKeyCache IndependentL;
  const std::uint64_t L1Independent = IndependentL.key(L[1]);
  StructuralKeyCache IndependentM;
  const std::uint64_t M1Independent = IndependentM.key(M[1]);
  check(LThenMKeys.at(L[1]) == MThenLKeys.at(L[1]) &&
            LThenMKeys.at(L[1]) == L1Independent,
        "H-1 L1 key matches across L-then-M, M-then-L and independent caches");
  check(LThenMKeys.at(M[1]) == MThenLKeys.at(M[1]) &&
            LThenMKeys.at(M[1]) == M1Independent,
        "H-1 M1 key matches across L-then-M, M-then-L and independent caches");

  llvm::SmallPtrSet<const llvm::Value *, 32> Active;
  const std::uint64_t NaiveL1 = naiveStructuralKey(L[1], 0, Active);
  Active.clear();
  const std::uint64_t NaiveM1 = naiveStructuralKey(M[1], 0, Active);
  check(L1Independent == NaiveL1 && M1Independent == NaiveM1,
        "H-1 truncated cyclic L1/M1 keys match naive uncached recursion");
}

void testStructuralKeyDepthTruncatedDiamond() {
  llvm::LLVMContext Context;
  auto Module = std::make_unique<llvm::Module>("diamond", Context);
  llvm::Type *I256 = llvm::Type::getIntNTy(Context, 256);
  llvm::FunctionType *FnTy =
      llvm::FunctionType::get(I256, {I256}, false);
  llvm::Function *F = llvm::Function::Create(
      FnTy, llvm::GlobalValue::ExternalLinkage, "diamond", Module.get());
  llvm::BasicBlock *BB = llvm::BasicBlock::Create(Context, "entry", F);
  llvm::IRBuilder<> Builder(BB);
  std::vector<llvm::Value *> Layers;
  Layers.push_back(F->getArg(0));
  constexpr unsigned LayerCount = 40;
  for (unsigned I = 1; I <= LayerCount; ++I) {
    Layers.push_back(Builder.CreateAdd(Layers.back(), Layers.back(),
                                       "d" + std::to_string(I)));
  }
  Builder.CreateRet(Layers.back());

  auto TypeKind = [](const llvm::Value *Val, llvm::StringRef Kind) {
    return llvm::hash_combine(
        Kind, Val->getType()->getTypeID(),
        Val->getType()->isSized()
            ? Val->getType()->getPrimitiveSizeInBits().getFixedValue()
            : 0);
  };
  const unsigned AddOpcode =
      llvm::cast<llvm::BinaryOperator>(Layers[1])->getOpcode();
  const std::uint64_t ArgHash = llvm::hash_combine(
      "arg", F->getArg(0)->getArgNo(), F->getArg(0)->getType()->getTypeID());
  constexpr std::uint64_t DepthKey = 0xbf58476d1ce4e5b9ULL;
  const std::uint64_t DepthSentinel = llvm::hash_combine(
      TypeKind(Layers[8], "depth"), DepthKey);
  std::uint64_t ExpectedExact30 = ArgHash;
  for (unsigned I = 0; I < 30; ++I) {
    ExpectedExact30 = llvm::hash_combine("binop", AddOpcode, ExpectedExact30,
                                         ExpectedExact30);
  }
  std::uint64_t ExpectedTruncated = DepthSentinel;
  for (unsigned I = 0; I < 32; ++I) {
    ExpectedTruncated = llvm::hash_combine("binop", AddOpcode, ExpectedTruncated,
                                           ExpectedTruncated);
  }

  StructuralKeyCache Cache;
  const std::uint64_t TruncatedKey = Cache.key(Layers[LayerCount]);
  check(TruncatedKey == ExpectedTruncated,
        "40-layer shared diamond matches depth-truncated reference hash");
  check(Cache.size() == 32,
        "40-layer shared diamond caches 32 truncated layers in DepthKeys");
  check(Cache.key(Layers[LayerCount]) == TruncatedKey,
        "40-layer shared diamond repeated query returns stable depth key");
  check(Cache.key(Layers[30]) == ExpectedExact30,
        "40-layer shared diamond sub-DAG key matches exact reference hash");
  check(Cache.key(Layers[LayerCount]) == TruncatedKey,
        "40-layer shared diamond depth key survives untruncated sub-DAG query");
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
      {"if_else_flip", testIfElseFlip},
      {"while_break_vs_goto_loop_program3_program4",
       testWhileBreakVsGotoLoop},
      {"bohm_jacopini_program3_vs_program5",
       testBohmJacopiniProgram3VsProgram5},
      {"do_while_break_continue", testDoWhileBreakContinue},
      {"do_while_internal_label", testDoWhileInternalLabel},
      {"switch_fallthrough_default_cfg",
       testSwitchFallthroughDefaultFromCFG},
      {"switch_case_order", testSwitchCaseOrder},
      {"switch_mutex_entailment", testSwitchMutexEntailment},
      {"unreachable_semantics", testUnreachableSemantics},
      {"node_splitting_block_copy", testNodeSplittingBlockCopy},
      {"empty_condition_blocks_conjunction",
       testEmptyConditionBlocksConjunction},
      {"structured_cfg_print_fortune", testStructuredCFGPrintFortune},
      {"structured_cfg_get_fortune_length",
       testStructuredCFGGetFortuneLength},
      {"high_condition_count_16", testManyConditions16},
      {"assert_conjunction", testAssertConjunction},
      {"return_vs_accept_top_level", testReturnEquivalentToAcceptAtTopLevel},
      {"local_region_return_vs_exit", testLocalRegionReturnVsExit},
      {"jump_resolved_mutual_cycle_fixed_point",
       testJumpResolvedMutualCycleFixedPoint},
      {"while_indicator_iter_fixed_point", testWhileIterFixedPoint},
      {"structured_cfg_out_of_region_edge",
       testBuildFromStructuredCFGRejectsOutOfRegionEdge},
      {"structured_cfg_copied_branch_block",
       testBuildFromStructuredCFGCopiedBranchBlock},
      {"structured_cfg_copied_switch_block",
       testBuildFromStructuredCFGCopiedSwitchBlock},
      {"structured_cfg_unreachable",
       testBuildFromStructuredCFGUnreachable},
      {"structured_cfg_switch_case_value",
       testBuildFromStructuredCFGSwitchCaseValue},
      {"structured_cfg_build_errors", testBuildFromStructuredCFGErrors},
      {"multiple_indicator_variables", testMultipleIndicatorVariables},
      {"compiled_automata_api", testCompiledAutomataAPI},
      {"non_equivalent_condition_skips_side_effect",
       testNonEquivalentConditionSkipsSideEffect},
      {"non_equivalent_missing_block", testNonEquivalentMissingBlock},
      {"non_equivalent_reversed_order",
       testNonEquivalentReversedOrder},
      {"non_equivalent_break_wrong_level",
       testNonEquivalentBreakWrongLevel},
      {"non_equivalent_dead_loop_vs_termination",
       testNonEquivalentDeadLoopVsTermination},
      {"non_equivalent_dead_action_loop_vs_termination",
       testNonEquivalentDeadActionLoopVsTermination},
      {"non_equivalent_missing_return_path",
       testNonEquivalentMissingReturnPath},
      {"non_equivalent_indicator_mismatch",
       testNonEquivalentIndicatorMismatch},
      {"non_equivalent_fresh_indicator_initial",
       testNonEquivalentFreshIndicatorMatters},
      {"invalid_duplicate_label", testInvalidDuplicateLabel},
      {"invalid_undefined_goto", testInvalidUndefinedGoto},
      {"invalid_break_outside_loop", testInvalidBreakOutsideLoop},
      {"invalid_continue_outside_loop", testInvalidContinueOutsideLoop},
      {"invalid_indicator_state_space_limit",
       testComplexityLimitIndicatorSpace},
      {"structured_tree_basic_blocks_and_terminals",
       testStructuredTreeBasicBlocksAndTerminals},
      {"structured_tree_if_while_dowhile_infinite",
       testStructuredTreeIfWhileDoWhileInfinite},
      {"structured_tree_goto_and_labels", testStructuredTreeGotoAndLabels},
      {"structured_tree_top_level_targeted_break_continue",
       testStructuredTreeTopLevelTargetedBreakContinue},
      {"structured_tree_switch_break_semantics",
       testStructuredTreeSwitchBreakSemantics},
      {"structured_tree_custom_mappings_and_defaults",
       testStructuredTreeCustomMappingsAndDefaults},
      {"verify_tree_copied_payload_origins",
       testVerifyTreeCopiedPayloadOrigins},
      {"verify_tree_copied_payload_keys", testVerifyTreeCopiedPayloadKeys},
      {"verify_tree_switch_fallback_case_key_canonical",
       testVerifyTreeSwitchFallbackCaseKeyCanonical},
      {"verify_tree_counterexample_bare_goto",
       testVerifyTreeCounterexampleBareGoto},
      {"verify_tree_loop_wrong_unreachable_exit",
       testVerifyTreeLoopWrongUnreachableExit},
      {"verify_tree_condition_negation_wrong",
       testVerifyTreeConditionNegationWrong},
      {"verify_tree_missing_loop_break", testVerifyTreeMissingLoopBreak},
      {"verify_tree_missing_switch_early_break",
       testVerifyTreeMissingSwitchEarlyBreak},
      {"verify_tree_wrong_switch_case_branch",
       testVerifyTreeWrongSwitchCaseBranch},
      {"verify_tree_top_level_targeted_break",
       testVerifyTreeTopLevelTargetedBreak},
      {"structured_tree_boundary_errors",
       testStructuredTreeBoundaryErrors},
      {"real_structurer_end_to_end", testRealStructurerEndToEnd},
      {"verify_tree_payload_key_does_not_merge_statements",
       testVerifyTreePayloadKeyDoesNotMergeStatements},
      {"verify_tree_sailr_postcfg_materialize_hook",
       testVerifyTreeSAILRPostCfgMaterializeHook},
      {"structured_tree_if_fallback_targets",
       testStructuredTreeIfFallbackTargets},
      {"structured_tree_requires_explicit_condition",
       testStructuredTreeRequiresExplicitCondition},
      {"structured_tree_legacy_children_only_switch_error",
       testStructuredTreeLegacyChildrenOnlySwitchError},
      {"composed_condition_tree_cfgkat", testComposedConditionTreeCFGKAT},
      {"short_circuit_four_polarities_end_to_end",
       testShortCircuitFourPolaritiesEndToEnd},
      {"short_circuit_head_with_mid_statements_end_to_end",
       testShortCircuitHeadWithMidStatementsEndToEnd},
      {"short_circuit_same_atom_end_to_end",
       testShortCircuitSameAtomEndToEnd},
      {"short_circuit_negative_folded_statements_do_not_compose",
       testShortCircuitNegativeFoldedStatementsDoNotCompose},
      {"short_circuit_shared_follow_virtualization_or_fallback",
       testShortCircuitSharedFollowVirtualizationOrFallback},
      {"composed_condition_tree_negative_cfgkat",
       testComposedConditionTreeNegativeCFGKAT},
      {"bounded_acyclic_join_duplication_positive",
       testBoundedAcyclicJoinDuplicationPositive},
      {"bounded_acyclic_join_duplication_rejects_over_budget",
       testBoundedAcyclicJoinDuplicationRejectsOverBudget},
      {"bounded_acyclic_join_duplication_rejects_loop_header",
       testBoundedAcyclicJoinDuplicationRejectsLoopHeader},
      {"bounded_acyclic_join_duplication_rejects_nested_loop_header",
       testBoundedAcyclicJoinDuplicationRejectsNestedLoopHeader},
      {"bounded_acyclic_join_duplication_rejects_dephication_join",
       testBoundedAcyclicJoinDuplicationRejectsDephicationJoin},
      {"bounded_acyclic_join_duplication_rejects_three_pred_join",
       testBoundedAcyclicJoinDuplicationRejectsThreePredJoin},
      {"bounded_acyclic_join_duplication_three_pred_option",
       testBoundedAcyclicJoinDuplicationThreePredOption},
      {"bounded_acyclic_join_duplication_function_block_budget",
       testBoundedAcyclicJoinDuplicationFunctionBlockBudget},
      {"exit_bridge_loop_inline_positive",
       testExitBridgeLoopInlinePositive},
      {"exit_bridge_loop_inline_rejects_multi_pred",
       testExitBridgeLoopInlineRejectsMultiPred},
      {"exit_bridge_loop_inline_polarity_reversed",
       testExitBridgeLoopInlinePolarityReversed},
      {"exit_bridge_header_direct_branch",
       testExitBridgeHeaderDirectBranch},
      {"exit_bridge_loop_inline_rejects_switch_pred",
       testExitBridgeLoopInlineRejectsSwitchPred},
      {"exit_bridge_loop_inline_rejects_duplicate_edges",
       testExitBridgeLoopInlineRejectsDuplicateBridgeEdges},
      {"laminar_outer_loop_covering_root",
       testLaminarOuterLoopCoveringRoot},
      {"latch_private_terminal_loop_exit",
       testLatchPrivateTerminalLoopExit},
      {"nested_two_level_closed_terminal_subloops",
       testNestedClosedTerminalSubloops},
      {"loop_private_terminals_closed_subloop_positive",
       testLoopPrivateTerminalsClosedSubloopPositive},
      {"loop_private_terminals_closed_subloop_rejects_escape",
       testLoopPrivateTerminalsClosedSubloopRejectsEscape},
      {"structured_tree_indicator_nodes",
       testStructuredTreeIndicatorNodes},
      {"indicator_fallback_forward_cross_branch_goto",
       testIndicatorFallbackForwardCrossBranchGoto},
      {"indicator_fallback_interleaved_diamond",
       testIndicatorFallbackInterleavedDiamond},
      {"indicator_fallback_irreducible_pseudo_loop",
       testIndicatorFallbackIrreduciblePseudoLoop},
      {"indicator_fallback_switch_targeted_break",
       testIndicatorFallbackSwitchTargetedBreak},
      {"indicator_fallback_multiple_local_regions",
       testIndicatorFallbackMultipleLocalRegions},
      {"indicator_fallback_loop_continue_escape_goto",
       testIndicatorFallbackLoopWithContinueAndEscapeGoto},
      {"indicator_fallback_switch_break_then_block",
       testIndicatorFallbackSwitchWithBreakBranchFollowedByBlock},
      {"indicator_fallback_do_while_cond_anchor",
       testIndicatorFallbackDoWhileCondAnchor},
      {"indicator_fallback_switch_break_ignores_target",
       testIndicatorFallbackSwitchTargetedBreakDifferentTarget},
      {"indicator_fallback_continue_outside_loop",
       testIndicatorFallbackContinueOutsideLoop},
      {"indicator_fallback_failure_rollback",
       testIndicatorFallbackFailureRollsBackAtomically},
      {"indicator_fallback_unreachable_state_equiv",
       testIndicatorFallbackUnreachableStateEquivalent},
      {"indicator_fallback_rejects_mixed_children",
       testIndicatorFallbackRejectsMixedChildren},
      {"indicator_fallback_depth_and_state_limits",
       testIndicatorFallbackDepthAndStateLimits},
      {"structurer_registry_canonical_names",
       testStructurerRegistryCanonicalNames},
      {"structuring_soundness_fixtures",
       testStructuringSoundnessFixtures},
      {"structural_key_shared_dag_cache",
       testStructuralKeySharedDagCache},
      {"structural_key_cyclic_phi_stability",
       testStructuralKeyCyclicPhiStability},
      {"structural_key_cyclic_truncated_cache_order",
       testStructuralKeyCyclicTruncatedCacheOrder},
      {"structural_key_depth_truncated_diamond",
       testStructuralKeyDepthTruncatedDiamond},
  };

  auto TotalStart = std::chrono::steady_clock::now();
  int PassedTests = 0;
  for (const TestCase &Test : Tests) {
    int BeforeChecks = Checks;
    int BeforeFailures = Failures;
    auto Start = std::chrono::steady_clock::now();
    Test.Function();
    auto End = std::chrono::steady_clock::now();
    double Millis =
        std::chrono::duration<double, std::milli>(End - Start).count();
    bool Passed = (Failures == BeforeFailures);
    if (Passed) {
      ++PassedTests;
    }
    std::cout << Test.Name << ": "
              << (Passed ? "PASS" : "FAIL") << " (" << Millis
              << " ms, " << (Checks - BeforeChecks) << " checks)\n";
  }
  auto TotalEnd = std::chrono::steady_clock::now();
  double TotalMillis =
      std::chrono::duration<double, std::milli>(TotalEnd - TotalStart).count();
  std::cout << "Summary: " << PassedTests << "/" << Tests.size()
            << " tests passed, " << (Checks - Failures) << "/" << Checks
            << " checks passed, total " << TotalMillis << " ms\n";
  return Failures == 0 ? 0 : 1;
}
