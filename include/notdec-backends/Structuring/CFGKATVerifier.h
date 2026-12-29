#ifndef NOTDEC_BACKENDS_STRUCTURING_CFGKATVERIFIER_H
#define NOTDEC_BACKENDS_STRUCTURING_CFGKATVERIFIER_H

#include "notdec-backends/Structuring/StructuredCFG.h"

#include <cstdint>
#include <initializer_list>
#include <map>
#include <memory>
#include <optional>
#include <set>
#include <string>
#include <utility>
#include <vector>

namespace notdec::backend::structuring::cfgkat {

// Symbolic CF-GKAT control-flow equivalence verifier.
//
// The implementation follows "CF-GKAT: Efficient Validation of Control-Flow
// Transformations" (POPL 2025).  Primitive conditions are kept symbolic.  The
// verifier lowers expressions to CF-GKAT Thompson automata, embeds finite
// indicator domains into the state space, resolves jump chains with iter, and
// compares symbolic GKAT transitions on demand without enumerating all 2^|T|
// condition assignments.  Non-equivalent programs yield a shortest guarded
// counterexample path (BFS depth) with per-step condition assignments and
// action sequences.

using CondId = std::uint32_t;
using VarId = std::uint32_t;
using SwitchId = std::uint32_t;
using CaseKey = std::int64_t;
using ActionId = std::uint64_t;
using LabelId = std::uint32_t;

// ---------------------------------------------------------------------------
// Boolean conditions
// ---------------------------------------------------------------------------

struct BoolExpr {
  enum class Kind {
    True,
    False,
    Cond,
    IndicatorEq,
    SwitchCaseEq,
    Not,
    And,
    Or,
  };

  Kind Kind = Kind::True;
  CondId ConditionId = 0;
  VarId Variable = 0;
  int Value = 0;
  SwitchId Switch = 0;
  CaseKey Case = 0;
  std::shared_ptr<const BoolExpr> Lhs;
  std::shared_ptr<const BoolExpr> Rhs;

  static BoolExpr True();
  static BoolExpr False();
  static BoolExpr Cond(CondId Id);
  static BoolExpr IndicatorEq(VarId Var, int ExpectedValue);
  // Case tests for the same SwitchId are mutually exclusive.
  static BoolExpr SwitchCaseEq(SwitchId Id, CaseKey Key);
  static BoolExpr Not(const BoolExpr &Expr);
  static BoolExpr And(const BoolExpr &Left, const BoolExpr &Right);
  static BoolExpr Or(const BoolExpr &Left, const BoolExpr &Right);
};

inline BoolExpr operator!(const BoolExpr &Expr) { return BoolExpr::Not(Expr); }
inline BoolExpr operator&&(const BoolExpr &Left, const BoolExpr &Right) {
  return BoolExpr::And(Left, Right);
}
inline BoolExpr operator||(const BoolExpr &Left, const BoolExpr &Right) {
  return BoolExpr::Or(Left, Right);
}

// ---------------------------------------------------------------------------
// CF-GKAT expression AST
// ---------------------------------------------------------------------------

struct CFExpr {
  enum class Kind {
    Empty,       // assert true / sequential identity
    Assert,      // assert Condition
    Action,      // primitive action (basic block or folded subregion id)
    SetIndicator,// Variable := Value
    Seq,         // Children in order
    If,          // Children = {Then, Else}, Condition
    While,       // Children = {Body}, Condition
    DoWhile,     // Children = {Body}, Condition
    Switch,      // Cases (CaseKey, body), DefaultExpr
    Break,
    Continue,
    Return,
    Unreachable, // terminator with no outgoing behavior (distinct from exit,
                 // return, and diverging while(true) loops)
    Goto,        // LabelValue
    Label,       // LabelValue: label marker (usually used in Seq)
  };

  Kind Kind = Kind::Empty;
  BoolExpr Condition;
  ActionId ActionValue = 0;
  VarId Variable = 0;
  int Value = 0;
  SwitchId SwitchValue = 0;
  LabelId LabelValue = 0;
  std::vector<CFExpr> Children;
  std::vector<std::pair<CaseKey, CFExpr>> Cases;
  std::shared_ptr<const CFExpr> DefaultExpr;

  static CFExpr Empty();
  static CFExpr Assert(const BoolExpr &Condition);
  static CFExpr Action(ActionId Id);
  static CFExpr SetIndicator(VarId Var, int Value);
  static CFExpr Seq(std::vector<CFExpr> Children);
  static CFExpr Seq(std::initializer_list<CFExpr> Children);
  static CFExpr Seq(const CFExpr &First, const CFExpr &Second);
  template <typename... Rest>
  static CFExpr Seq(const CFExpr &First, const CFExpr &Second,
                    const CFExpr &Third, const Rest &...More) {
    std::vector<CFExpr> Result;
    Result.reserve(3 + sizeof...(Rest));
    Result.push_back(First);
    Result.push_back(Second);
    Result.push_back(Third);
    (Result.push_back(More), ...);
    return Seq(std::move(Result));
  }
  static CFExpr If(const BoolExpr &Condition, const CFExpr &Then,
                   const CFExpr &Else);
  static CFExpr While(const BoolExpr &Condition, const CFExpr &Body);
  static CFExpr DoWhile(const CFExpr &Body, const BoolExpr &Condition);
  static CFExpr Switch(SwitchId Id,
                       const std::vector<std::pair<CaseKey, CFExpr>> &Cases,
                       const CFExpr &Default);
  static CFExpr Break();
  static CFExpr Continue();
  static CFExpr Return();
  static CFExpr Unreachable();
  static CFExpr Goto(LabelId Label);
  static CFExpr Label(LabelId Label);
};

// ---------------------------------------------------------------------------
// Verification result and counterexample witness
// ---------------------------------------------------------------------------

// Complete assignment of primitive tests observed at one guarded step.
// Unlisted conditions default to false; an absent SwitchCases entry means no
// case test is true (the switch's default branch).
struct ConditionAssignment {
  std::map<CondId, bool> Conds;
  std::map<SwitchId, CaseKey> SwitchCases;

  bool cond(CondId Id) const {
    auto It = Conds.find(Id);
    return It != Conds.end() && It->second;
  }
  bool switchCase(SwitchId Id, CaseKey Key) const {
    auto It = SwitchCases.find(Id);
    return It != SwitchCases.end() && It->second == Key;
  }
};

struct CounterexampleStep {
  ConditionAssignment Conditions;
  std::vector<ActionId> LhsActions;
  std::vector<ActionId> RhsActions;
  // Non-empty only on the first divergence step.
  std::string Divergence;
};

struct Counterexample {
  std::vector<CounterexampleStep> Steps;
  std::vector<ActionId> LhsActionSequence;
  std::vector<ActionId> RhsActionSequence;
  std::string Explanation;
  // Initial indicator values used by the witness.  nullopt denotes the fresh
  // value not mentioned explicitly by either program.
  std::map<VarId, std::optional<int>> InitialIndicators;
};

struct VerifyResult {
  bool Equivalent = false;
  // Non-empty only for invalid programs / complexity limit errors.
  std::string Error;
  // Present only when Equivalent is false and Error is empty.
  std::optional<Counterexample> Witness;
};

enum class VerifyMode {
  // Local SESE region: reaching the region exit (Accept) is distinct from a
  // direct function return (Return).
  LocalRegion,
  // Whole function: Return and the final region exit both accept, following
  // Definition 2.18 of the paper.
  WholeFunction,
};

// ---------------------------------------------------------------------------
// Compiled CF-GKAT automaton
// ---------------------------------------------------------------------------

namespace detail {
struct AutomatonData;
}

class CFAutomaton {
public:
  CFAutomaton() = default;
  bool valid() const;
  explicit operator bool() const { return valid(); }

private:
  std::shared_ptr<const detail::AutomatonData> Data;
  friend CFAutomaton buildAutomaton(const CFExpr &Expr, std::string *Error);
  friend VerifyResult verifyEquivalence(const CFAutomaton &Lhs,
                                        const CFAutomaton &Rhs,
                                        VerifyMode Mode);
};

// Validates and compiles a CFExpr into its CF-GKAT Thompson automaton.
// On failure returns an invalid CFAutomaton and, when Error is non-null, sets a
// descriptive error (duplicate label, undefined goto, break/continue outside
// loop, complexity limit, ...).
CFAutomaton buildAutomaton(const CFExpr &Expr, std::string *Error = nullptr);

// Compares two compiled CF-GKAT automata.  The indicator domain is unified
// across both automata and a fresh initial value is checked in addition to
// every explicitly mentioned value.
VerifyResult verifyEquivalence(const CFAutomaton &Lhs, const CFAutomaton &Rhs,
                               VerifyMode Mode = VerifyMode::LocalRegion);

// Validates, compiles and compares two CF-GKAT expressions.
VerifyResult verifyExprs(const CFExpr &Lhs, const CFExpr &Rhs,
                         VerifyMode Mode = VerifyMode::LocalRegion);

// Builds a CFExpr for the subgraph of Struct/Switch CFG reachable from Entry
// until Exit (an edge to Exit becomes an accepting exit) or Return.
// Empty blocks (no statements) directly test their terminator condition;
// non-empty blocks execute Action first.  ActionId defaults to BlockId unless
// BlockActions overrides it.  Condition payload ids become CondIds, and switch
// condition payload ids / switch case constants become SwitchIds / CaseKeys
// (SwitchCase::CaseValue is preferred; without it an absent payload id falls
// back to block id / case ordinal).  Statement,
// condition and switch case value payloads are read through the block's body
// block so unmaterialized copied blocks keep the original semantics while
// control-flow edges still come from the block itself.  Edges leaving the
// region are only accepted when they target Exit; an entry outside the region,
// a missing entry, an out-of-region edge or duplicate switch case keys set
// Error and return an invalid expression.
CFExpr buildFromStructuredCFG(
    const StructuredCFG &Cfg, BlockId Entry, std::optional<BlockId> Exit,
    const std::set<BlockId> &RegionBlocks,
    const std::map<BlockId, ActionId> &BlockActions = {},
    std::string *Error = nullptr);

// Builds a CFExpr directly from a StructuredTree rooted at Tree.root().
// Reachable nodes are translated in renderer order; BasicBlock statements come
// from Node->Statements and a Return/Unreachable terminator is appended from
// the shared CFG block (or its body block) when present.  Explicit Label nodes
// are emitted once per block; Goto targets without an explicit Label get an
// implicit label before the first matching control node (or before a DoWhile's
// condition is evaluated).  Switch nodes wrap their expression with a fresh
// exit label and route Break nodes inside case/default bodies to that label.
// If/While/DoWhile/Switch nodes must carry their own Condition; missing
// conditions are rejected instead of being recovered from the shared CFG.
// Fallback If nodes without Then/Else/Children may carry explicit
// TrueTarget/FalseTarget blocks, and legacy Children-only Switch nodes are
// rejected.
// BlockActions, CondIds and SwitchIds override the default block/payload ids.
// On malformed, cyclic or over-limit trees, sets Error and returns the same
// sentinel invalid expression as buildFromStructuredCFG.
CFExpr buildFromStructuredTree(
    const StructuredTree &Tree, const StructuredCFG &Cfg,
    const std::map<BlockId, ActionId> &BlockActions = {},
    const std::map<PayloadId, CondId> &CondIds = {},
    const std::map<PayloadId, SwitchId> &SwitchIds = {},
    std::string *Error = nullptr);

// Verifies that Tree is equivalent to the StructuredCFG rooted at Entry.
// Payloads are canonicalized across OriginalCfg, PostCfg and the reachable
// tree exclusively through the explicit payloadOrigin chains maintained by
// StructuredCFG; payloadKey values are deliberately ignored because distinct
// void/discarded statements can share a structural key.  Action signatures
// (canonical statement payload sequences) and switch case keys are aligned
// through the same origin classes.
// This interface verifies StructuredCFG <-> StructuredTree abstract control-
// flow equivalence.  For Solidity, final rendered semantics additionally rely
// on the zero-goto rendering contract (together with this verifier).
// OriginalCfg is lowered with buildFromStructuredCFG and Tree with
// buildFromStructuredTree, then both expressions are compared with verifyExprs.
VerifyResult verifyStructuredTreeEquivalence(
    const StructuredCFG &OriginalCfg, BlockId Entry,
    const StructuredCFG &PostCfg, const StructuredTree &Tree,
    VerifyMode Mode = VerifyMode::WholeFunction);

} // namespace notdec::backend::structuring::cfgkat

#endif // NOTDEC_BACKENDS_STRUCTURING_CFGKATVERIFIER_H
