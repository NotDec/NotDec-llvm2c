#include "notdec-backends/Structuring/CFGKATVerifier.h"

#include <algorithm>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <iostream>
#include <map>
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
