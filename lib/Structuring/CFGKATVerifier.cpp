#include "notdec-backends/Structuring/CFGKATVerifier.h"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <deque>
#include <functional>
#include <limits>
#include <map>
#include <memory>
#include <optional>
#include <queue>
#include <set>
#include <sstream>
#include <string>
#include <tuple>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <vector>

namespace notdec::backend::structuring::cfgkat {

// ---------------------------------------------------------------------------
// BoolExpr factories
// ---------------------------------------------------------------------------

BoolExpr BoolExpr::True() {
  BoolExpr Expr;
  Expr.Kind = Kind::True;
  return Expr;
}

BoolExpr BoolExpr::False() {
  BoolExpr Expr;
  Expr.Kind = Kind::False;
  return Expr;
}

BoolExpr BoolExpr::Cond(CondId Id) {
  BoolExpr Expr;
  Expr.Kind = Kind::Cond;
  Expr.ConditionId = Id;
  return Expr;
}

BoolExpr BoolExpr::IndicatorEq(VarId Var, int ExpectedValue) {
  BoolExpr Expr;
  Expr.Kind = Kind::IndicatorEq;
  Expr.Variable = Var;
  Expr.Value = ExpectedValue;
  return Expr;
}

BoolExpr BoolExpr::SwitchCaseEq(SwitchId Id, CaseKey Key) {
  BoolExpr Expr;
  Expr.Kind = Kind::SwitchCaseEq;
  Expr.Switch = Id;
  Expr.Case = Key;
  return Expr;
}

BoolExpr BoolExpr::Not(const BoolExpr &Expr) {
  BoolExpr Result;
  Result.Kind = Kind::Not;
  Result.Lhs = std::make_shared<BoolExpr>(Expr);
  return Result;
}

BoolExpr BoolExpr::And(const BoolExpr &Left, const BoolExpr &Right) {
  BoolExpr Result;
  Result.Kind = Kind::And;
  Result.Lhs = std::make_shared<BoolExpr>(Left);
  Result.Rhs = std::make_shared<BoolExpr>(Right);
  return Result;
}

BoolExpr BoolExpr::Or(const BoolExpr &Left, const BoolExpr &Right) {
  BoolExpr Result;
  Result.Kind = Kind::Or;
  Result.Lhs = std::make_shared<BoolExpr>(Left);
  Result.Rhs = std::make_shared<BoolExpr>(Right);
  return Result;
}

// ---------------------------------------------------------------------------
// CFExpr factories
// ---------------------------------------------------------------------------

CFExpr CFExpr::Empty() {
  CFExpr Expr;
  Expr.Kind = Kind::Empty;
  return Expr;
}

CFExpr CFExpr::Assert(const BoolExpr &Condition) {
  CFExpr Expr;
  Expr.Kind = Kind::Assert;
  Expr.Condition = Condition;
  return Expr;
}

CFExpr CFExpr::Action(ActionId Id) {
  CFExpr Expr;
  Expr.Kind = Kind::Action;
  Expr.ActionValue = Id;
  return Expr;
}

CFExpr CFExpr::SetIndicator(VarId Var, int Value) {
  CFExpr Expr;
  Expr.Kind = Kind::SetIndicator;
  Expr.Variable = Var;
  Expr.Value = Value;
  return Expr;
}

CFExpr CFExpr::Seq(std::vector<CFExpr> Children) {
  CFExpr Expr;
  Expr.Kind = Kind::Seq;
  Expr.Children = std::move(Children);
  return Expr;
}

CFExpr CFExpr::Seq(std::initializer_list<CFExpr> Children) {
  CFExpr Expr;
  Expr.Kind = Kind::Seq;
  Expr.Children.assign(Children.begin(), Children.end());
  return Expr;
}

CFExpr CFExpr::Seq(const CFExpr &First, const CFExpr &Second) {
  CFExpr Expr;
  Expr.Kind = Kind::Seq;
  Expr.Children.push_back(First);
  Expr.Children.push_back(Second);
  return Expr;
}

CFExpr CFExpr::If(const BoolExpr &Condition, const CFExpr &Then,
                  const CFExpr &Else) {
  CFExpr Expr;
  Expr.Kind = Kind::If;
  Expr.Condition = Condition;
  Expr.Children.push_back(Then);
  Expr.Children.push_back(Else);
  return Expr;
}

CFExpr CFExpr::While(const BoolExpr &Condition, const CFExpr &Body) {
  CFExpr Expr;
  Expr.Kind = Kind::While;
  Expr.Condition = Condition;
  Expr.Children.push_back(Body);
  return Expr;
}

CFExpr CFExpr::DoWhile(const CFExpr &Body, const BoolExpr &Condition) {
  CFExpr Expr;
  Expr.Kind = Kind::DoWhile;
  Expr.Condition = Condition;
  Expr.Children.push_back(Body);
  return Expr;
}

CFExpr CFExpr::Switch(
    SwitchId Id, const std::vector<std::pair<CaseKey, CFExpr>> &Cases,
    const CFExpr &Default) {
  CFExpr Expr;
  Expr.Kind = Kind::Switch;
  Expr.SwitchValue = Id;
  Expr.Cases = Cases;
  Expr.DefaultExpr = std::make_shared<CFExpr>(Default);
  return Expr;
}

CFExpr CFExpr::Break() {
  CFExpr Expr;
  Expr.Kind = Kind::Break;
  return Expr;
}

CFExpr CFExpr::Continue() {
  CFExpr Expr;
  Expr.Kind = Kind::Continue;
  return Expr;
}

CFExpr CFExpr::Return() {
  CFExpr Expr;
  Expr.Kind = Kind::Return;
  return Expr;
}

CFExpr CFExpr::Unreachable() {
  CFExpr Expr;
  Expr.Kind = Kind::Unreachable;
  return Expr;
}

CFExpr CFExpr::Goto(LabelId Label) {
  CFExpr Expr;
  Expr.Kind = Kind::Goto;
  Expr.LabelValue = Label;
  return Expr;
}

CFExpr CFExpr::Label(LabelId Label) {
  CFExpr Expr;
  Expr.Kind = Kind::Label;
  Expr.LabelValue = Label;
  return Expr;
}

namespace detail {

// ---------------------------------------------------------------------------
// Limits
// ---------------------------------------------------------------------------

constexpr std::size_t MaxExpressionNodes = 2000000;
constexpr std::uint64_t MaxIndicatorEnvironments = 4096;
constexpr std::size_t MaxSymbolicTreeNodes = 4000000;
constexpr std::size_t MaxGkatStates = 200000;
constexpr std::size_t MaxBfsPairs = 500000;
constexpr std::size_t MaxComparisonVisits = 2000000;

// ---------------------------------------------------------------------------
// Expression validation and alphabet collection
// ---------------------------------------------------------------------------

struct Alphabet {
  std::map<VarId, std::set<int>> VarValues;
  std::set<CondId> CondIds;
  std::set<SwitchId> SwitchIds;
  std::set<LabelId> DefinedLabels;
  std::set<LabelId> GotoLabels;
  std::size_t NodeCount = 0;
};

bool bumpNodeCount(Alphabet &Alpha, std::string &Error) {
  ++Alpha.NodeCount;
  if (Alpha.NodeCount > MaxExpressionNodes) {
    Error = "complexity limit exceeded: expression is too large";
    return false;
  }
  return true;
}

bool collectBool(const BoolExpr &Expr, Alphabet &Alpha, std::string &Error) {
  if (!bumpNodeCount(Alpha, Error)) {
    return false;
  }
  switch (Expr.Kind) {
  case BoolExpr::Kind::True:
  case BoolExpr::Kind::False:
    return true;
  case BoolExpr::Kind::Cond:
    Alpha.CondIds.insert(Expr.ConditionId);
    return true;
  case BoolExpr::Kind::IndicatorEq:
    Alpha.VarValues[Expr.Variable].insert(Expr.Value);
    return true;
  case BoolExpr::Kind::SwitchCaseEq:
    Alpha.SwitchIds.insert(Expr.Switch);
    return true;
  case BoolExpr::Kind::Not:
    if (!Expr.Lhs) {
      Error = "malformed boolean expression: missing operand";
      return false;
    }
    return collectBool(*Expr.Lhs, Alpha, Error);
  case BoolExpr::Kind::And:
  case BoolExpr::Kind::Or:
    if (!Expr.Lhs || !Expr.Rhs) {
      Error = "malformed boolean expression: missing operand";
      return false;
    }
    return collectBool(*Expr.Lhs, Alpha, Error) &&
           collectBool(*Expr.Rhs, Alpha, Error);
  }
  Error = "malformed boolean expression";
  return false;
}

bool collectExpr(const CFExpr &Expr, Alphabet &Alpha, std::string &Error,
                 unsigned LoopDepth) {
  if (!bumpNodeCount(Alpha, Error)) {
    return false;
  }
  switch (Expr.Kind) {
  case CFExpr::Kind::Empty:
  case CFExpr::Kind::Action:
    return true;
  case CFExpr::Kind::Assert:
    return collectBool(Expr.Condition, Alpha, Error);
  case CFExpr::Kind::SetIndicator:
    Alpha.VarValues[Expr.Variable].insert(Expr.Value);
    return true;
  case CFExpr::Kind::Seq:
    for (const CFExpr &Child : Expr.Children) {
      if (!collectExpr(Child, Alpha, Error, LoopDepth)) {
        return false;
      }
    }
    return true;
  case CFExpr::Kind::If:
    if (Expr.Children.size() != 2) {
      Error = "malformed if expression: expected then and else branches";
      return false;
    }
    return collectBool(Expr.Condition, Alpha, Error) &&
           collectExpr(Expr.Children[0], Alpha, Error, LoopDepth) &&
           collectExpr(Expr.Children[1], Alpha, Error, LoopDepth);
  case CFExpr::Kind::While:
  case CFExpr::Kind::DoWhile:
    if (Expr.Children.size() != 1) {
      Error = "malformed loop expression: expected one body";
      return false;
    }
    return collectBool(Expr.Condition, Alpha, Error) &&
           collectExpr(Expr.Children[0], Alpha, Error, LoopDepth + 1);
  case CFExpr::Kind::Switch:
    if (!Expr.DefaultExpr) {
      Error = "malformed switch expression: missing default branch";
      return false;
    }
    Alpha.SwitchIds.insert(Expr.SwitchValue);
    {
      std::set<CaseKey> SeenCases;
      for (const auto &Case : Expr.Cases) {
        if (!SeenCases.insert(Case.first).second) {
          Error = "duplicate switch case key " + std::to_string(Case.first);
          return false;
        }
      }
    }
    for (const auto &Case : Expr.Cases) {
      if (!collectExpr(Case.second, Alpha, Error, LoopDepth)) {
        return false;
      }
    }
    return collectExpr(*Expr.DefaultExpr, Alpha, Error, LoopDepth);
  case CFExpr::Kind::Break:
    if (LoopDepth == 0) {
      Error = "break outside loop";
      return false;
    }
    return true;
  case CFExpr::Kind::Continue:
    if (LoopDepth == 0) {
      Error = "continue outside loop";
      return false;
    }
    return true;
  case CFExpr::Kind::Return:
    return true;
  case CFExpr::Kind::Unreachable:
    return true;
  case CFExpr::Kind::Goto:
    Alpha.GotoLabels.insert(Expr.LabelValue);
    return true;
  case CFExpr::Kind::Label:
    if (!Alpha.DefinedLabels.insert(Expr.LabelValue).second) {
      Error = "duplicate label " + std::to_string(Expr.LabelValue);
      return false;
    }
    return true;
  }
  Error = "unknown expression kind";
  return false;
}

bool validateAndCollect(const CFExpr &Expr, Alphabet &Alpha,
                        std::string &Error) {
  if (!collectExpr(Expr, Alpha, Error, 0)) {
    return false;
  }
  for (LabelId Target : Alpha.GotoLabels) {
    if (Alpha.DefinedLabels.find(Target) == Alpha.DefinedLabels.end()) {
      Error = "undefined goto label " + std::to_string(Target);
      return false;
    }
  }
  return true;
}

// ---------------------------------------------------------------------------
// Lowering: DoWhile / Continue normalization
// ---------------------------------------------------------------------------

struct LabelAllocator {
  std::set<LabelId> Used;
  LabelId Next = 0;
  bool Ok = true;
  std::string Error;

  explicit LabelAllocator(const std::set<LabelId> &Existing) : Used(Existing) {}

  LabelId fresh() {
    if (!Ok) {
      return 0;
    }
    std::size_t Remaining = Used.size() + 1;
    while (Remaining-- > 0) {
      LabelId Candidate = Next;
      Next = (Next == std::numeric_limits<LabelId>::max())
                 ? static_cast<LabelId>(0)
                 : static_cast<LabelId>(Next + 1);
      if (Used.insert(Candidate).second) {
        return Candidate;
      }
    }
    Ok = false;
    Error = "complexity limit exceeded: label space exhausted";
    return 0;
  }
};

struct LowerContext {
  LabelAllocator Labels;
  bool Ok = true;
  std::string Error;

  explicit LowerContext(const std::set<LabelId> &Existing)
      : Labels(Existing) {}
};

CFExpr rewriteContinueOnly(const CFExpr &Expr, LabelId TailLabel) {
  if (Expr.Kind == CFExpr::Kind::While) {
    // Nested loops already lowered their own continues; their remaining break
    // nodes belong to the nested While.
    return Expr;
  }
  if (Expr.Kind == CFExpr::Kind::Continue) {
    return CFExpr::Goto(TailLabel);
  }
  CFExpr Result = Expr;
  switch (Expr.Kind) {
  case CFExpr::Kind::Seq:
    Result.Children.clear();
    for (const CFExpr &Child : Expr.Children) {
      Result.Children.push_back(rewriteContinueOnly(Child, TailLabel));
    }
    break;
  case CFExpr::Kind::If:
    Result.Children.clear();
    for (const CFExpr &Child : Expr.Children) {
      Result.Children.push_back(rewriteContinueOnly(Child, TailLabel));
    }
    break;
  case CFExpr::Kind::Switch:
    Result.Cases.clear();
    for (const auto &Case : Expr.Cases) {
      Result.Cases.emplace_back(Case.first,
                                rewriteContinueOnly(Case.second, TailLabel));
    }
    if (Expr.DefaultExpr) {
      Result.DefaultExpr = std::make_shared<CFExpr>(
          rewriteContinueOnly(*Expr.DefaultExpr, TailLabel));
    }
    break;
  default:
    break;
  }
  return Result;
}

CFExpr rewriteDoWhileControl(const CFExpr &Expr, LabelId ContinueLabel,
                             LabelId BreakLabel) {
  if (Expr.Kind == CFExpr::Kind::While) {
    return Expr;
  }
  if (Expr.Kind == CFExpr::Kind::Continue) {
    return CFExpr::Goto(ContinueLabel);
  }
  if (Expr.Kind == CFExpr::Kind::Break) {
    return CFExpr::Goto(BreakLabel);
  }
  CFExpr Result = Expr;
  switch (Expr.Kind) {
  case CFExpr::Kind::Seq:
    Result.Children.clear();
    for (const CFExpr &Child : Expr.Children) {
      Result.Children.push_back(
          rewriteDoWhileControl(Child, ContinueLabel, BreakLabel));
    }
    break;
  case CFExpr::Kind::If:
    Result.Children.clear();
    for (const CFExpr &Child : Expr.Children) {
      Result.Children.push_back(
          rewriteDoWhileControl(Child, ContinueLabel, BreakLabel));
    }
    break;
  case CFExpr::Kind::Switch:
    Result.Cases.clear();
    for (const auto &Case : Expr.Cases) {
      Result.Cases.emplace_back(
          Case.first,
          rewriteDoWhileControl(Case.second, ContinueLabel, BreakLabel));
    }
    if (Expr.DefaultExpr) {
      Result.DefaultExpr = std::make_shared<CFExpr>(rewriteDoWhileControl(
          *Expr.DefaultExpr, ContinueLabel, BreakLabel));
    }
    break;
  default:
    break;
  }
  return Result;
}

bool lowerExpr(const CFExpr &Expr, LowerContext &Ctx, CFExpr &Out) {
  if (!Ctx.Ok) {
    return false;
  }
  switch (Expr.Kind) {
  case CFExpr::Kind::DoWhile: {
    if (Expr.Children.size() != 1) {
      Ctx.Ok = false;
      Ctx.Error = "malformed do-while expression: expected one body";
      return false;
    }
    CFExpr Body;
    if (!lowerExpr(Expr.Children[0], Ctx, Body)) {
      return false;
    }
    LabelId HeadLabel = Ctx.Labels.fresh();
    LabelId TailLabel = Ctx.Labels.fresh();
    LabelId ExitLabel = Ctx.Labels.fresh();
    if (!Ctx.Ok) {
      Ctx.Error = Ctx.Labels.Error;
      return false;
    }
    Body = rewriteDoWhileControl(Body, TailLabel, ExitLabel);
    // Label(head); body; Label(tail); if cond then goto head else Empty;
    // Label(exit).
    Out = CFExpr::Seq(
        {CFExpr::Label(HeadLabel), std::move(Body),
         CFExpr::Label(TailLabel),
         CFExpr::If(Expr.Condition, CFExpr::Goto(HeadLabel),
                    CFExpr::Empty()),
         CFExpr::Label(ExitLabel)});
    return true;
  }
  case CFExpr::Kind::While: {
    if (Expr.Children.size() != 1) {
      Ctx.Ok = false;
      Ctx.Error = "malformed while expression: expected one body";
      return false;
    }
    CFExpr Body;
    if (!lowerExpr(Expr.Children[0], Ctx, Body)) {
      return false;
    }
    LabelId TailLabel = Ctx.Labels.fresh();
    if (!Ctx.Ok) {
      Ctx.Error = Ctx.Labels.Error;
      return false;
    }
    Body = rewriteContinueOnly(Body, TailLabel);
    Out = CFExpr::While(
        Expr.Condition,
        CFExpr::Seq({std::move(Body), CFExpr::Label(TailLabel)}));
    return true;
  }
  case CFExpr::Kind::Seq: {
    std::vector<CFExpr> Lowered;
    Lowered.reserve(Expr.Children.size());
    for (const CFExpr &Child : Expr.Children) {
      CFExpr Item;
      if (!lowerExpr(Child, Ctx, Item)) {
        return false;
      }
      Lowered.push_back(std::move(Item));
    }
    Out = CFExpr::Seq(std::move(Lowered));
    return true;
  }
  case CFExpr::Kind::If: {
    if (Expr.Children.size() != 2) {
      Ctx.Ok = false;
      Ctx.Error = "malformed if expression: expected then and else branches";
      return false;
    }
    CFExpr Then;
    CFExpr Else;
    if (!lowerExpr(Expr.Children[0], Ctx, Then) ||
        !lowerExpr(Expr.Children[1], Ctx, Else)) {
      return false;
    }
    Out = CFExpr::If(Expr.Condition, Then, Else);
    return true;
  }
  case CFExpr::Kind::Switch: {
    if (!Expr.DefaultExpr) {
      Ctx.Ok = false;
      Ctx.Error = "malformed switch expression: missing default branch";
      return false;
    }
    std::vector<std::pair<CaseKey, CFExpr>> Cases;
    Cases.reserve(Expr.Cases.size());
    for (const auto &Case : Expr.Cases) {
      CFExpr Arm;
      if (!lowerExpr(Case.second, Ctx, Arm)) {
        return false;
      }
      Cases.emplace_back(Case.first, std::move(Arm));
    }
    CFExpr Default;
    if (!lowerExpr(*Expr.DefaultExpr, Ctx, Default)) {
      return false;
    }
    Out = CFExpr::Switch(Expr.SwitchValue, Cases, Default);
    return true;
  }
  default:
    Out = Expr;
    return true;
  }
}

// ---------------------------------------------------------------------------
// Symbolic decision trees and outcomes
// ---------------------------------------------------------------------------

enum class TestKind { Cond, SwitchCase };

struct AtomTest {
  TestKind Kind = TestKind::Cond;
  CondId ConditionId = 0;
  SwitchId Switch = 0;
  CaseKey Case = 0;

  static AtomTest CondTest(CondId Id) {
    AtomTest Test;
    Test.Kind = TestKind::Cond;
    Test.ConditionId = Id;
    return Test;
  }
  static AtomTest SwitchCaseTest(SwitchId Id, CaseKey Key) {
    AtomTest Test;
    Test.Kind = TestKind::SwitchCase;
    Test.Switch = Id;
    Test.Case = Key;
    return Test;
  }
};

enum class OutcomeKind {
  Reject,
  Accept,
  Break,
  Return,
  Unreachable,
  Goto,
  Action,
};

struct Outcome {
  OutcomeKind Kind = OutcomeKind::Reject;
  // Resulting local indicator environment for continuation-carrying outcomes.
  std::uint32_t Env = 0;
  LabelId Label = 0;
  ActionId Action = 0;
  // CF state during Thompson construction; lowered GKAT state afterwards.
  std::uint32_t Next = 0;
};

struct SymTree;
using TreePtr = std::shared_ptr<const SymTree>;

struct SymTree {
  bool IsLeaf = true;
  AtomTest Test;
  TreePtr TrueChild;
  TreePtr FalseChild;
  Outcome Result;
};

struct TreeFactory {
  std::size_t NodeCount = 0;
  bool Ok = true;
  std::string Error;
  std::map<std::tuple<int, std::uint32_t, std::uint32_t, std::uint64_t,
                      std::uint32_t>,
           TreePtr>
      LeafCache;

  TreePtr rawLeaf(const Outcome &Value) {
    auto Node = std::make_shared<SymTree>();
    Node->IsLeaf = true;
    Node->Result = Value;
    return Node;
  }

  TreePtr leaf(const Outcome &Value) {
    auto Key = std::make_tuple(static_cast<int>(Value.Kind), Value.Env,
                               Value.Label, Value.Action, Value.Next);
    auto It = LeafCache.find(Key);
    if (It != LeafCache.end()) {
      return It->second;
    }
    if (Ok && NodeCount >= MaxSymbolicTreeNodes) {
      Ok = false;
      Error = "complexity limit exceeded: symbolic transition tree too large";
      return rawLeaf(Value);
    }
    if (Ok) {
      ++NodeCount;
    }
    TreePtr Node = rawLeaf(Value);
    if (Ok) {
      LeafCache.emplace(Key, Node);
    }
    return Node;
  }

  TreePtr ite(const AtomTest &Test, const TreePtr &TrueTree,
              const TreePtr &FalseTree) {
    if (!TrueTree) {
      return FalseTree;
    }
    if (!FalseTree) {
      return TrueTree;
    }
    if (TrueTree.get() == FalseTree.get()) {
      return TrueTree;
    }
    if (!Ok) {
      return TrueTree;
    }
    if (NodeCount >= MaxSymbolicTreeNodes) {
      Ok = false;
      Error = "complexity limit exceeded: symbolic transition tree too large";
      return TrueTree;
    }
    ++NodeCount;
    auto Node = std::make_shared<SymTree>();
    Node->IsLeaf = false;
    Node->Test = Test;
    Node->TrueChild = TrueTree;
    Node->FalseChild = FalseTree;
    return Node;
  }
};

Outcome makeOutcome(OutcomeKind Kind, std::uint32_t Env = 0) {
  Outcome Result;
  Result.Kind = Kind;
  Result.Env = Env;
  return Result;
}

Outcome makeAccept(std::uint32_t Env) {
  return makeOutcome(OutcomeKind::Accept, Env);
}

Outcome makeReject() { return makeOutcome(OutcomeKind::Reject, 0); }

Outcome makeAction(ActionId Action, std::uint32_t Next, std::uint32_t Env) {
  Outcome Result;
  Result.Kind = OutcomeKind::Action;
  Result.Env = Env;
  Result.Action = Action;
  Result.Next = Next;
  return Result;
}

Outcome makeGoto(LabelId Label, std::uint32_t Env) {
  Outcome Result;
  Result.Kind = OutcomeKind::Goto;
  Result.Label = Label;
  Result.Env = Env;
  return Result;
}

Outcome makeBreak(std::uint32_t Env) {
  return makeOutcome(OutcomeKind::Break, Env);
}

Outcome makeReturn(std::uint32_t Env) {
  return makeOutcome(OutcomeKind::Return, Env);
}

Outcome makeUnreachable(std::uint32_t Env) {
  return makeOutcome(OutcomeKind::Unreachable, Env);
}

// ---------------------------------------------------------------------------
// Indicator environment space
// ---------------------------------------------------------------------------

struct EnvSpace {
  std::vector<VarId> Vars;
  std::vector<std::vector<int>> ExplicitValues;
  std::map<VarId, std::size_t> VarIndex;
  std::vector<std::uint64_t> Stride;
  std::vector<std::uint64_t> Radix;
  std::uint64_t Count = 1;

  bool build(const std::map<VarId, std::set<int>> &Values, std::string &Error) {
    Vars.clear();
    ExplicitValues.clear();
    VarIndex.clear();
    Stride.clear();
    Radix.clear();
    Count = 1;
    std::uint64_t CurrentStride = 1;
    for (const auto &Entry : Values) {
      std::size_t Position = Vars.size();
      Vars.push_back(Entry.first);
      VarIndex.emplace(Entry.first, Position);
      ExplicitValues.emplace_back(Entry.second.begin(), Entry.second.end());
      std::uint64_t Base = static_cast<std::uint64_t>(Entry.second.size()) + 1;
      if (CurrentStride > MaxIndicatorEnvironments / Base) {
        Error = "complexity limit exceeded: indicator state space too large";
        return false;
      }
      Stride.push_back(CurrentStride);
      Radix.push_back(Base);
      CurrentStride *= Base;
      Count = CurrentStride;
    }
    if (Count > MaxIndicatorEnvironments) {
      Error = "complexity limit exceeded: indicator state space too large";
      return false;
    }
    return true;
  }

  std::vector<std::size_t> decode(std::uint64_t Env) const {
    std::vector<std::size_t> Indices(Vars.size(), 0);
    for (std::size_t I = 0; I < Vars.size(); ++I) {
      Indices[I] = static_cast<std::size_t>((Env / Stride[I]) % Radix[I]);
    }
    return Indices;
  }

  std::uint64_t encode(const std::vector<std::size_t> &Indices) const {
    std::uint64_t Env = 0;
    for (std::size_t I = 0; I < Vars.size(); ++I) {
      Env += static_cast<std::uint64_t>(Indices[I]) * Stride[I];
    }
    return Env;
  }

  std::size_t valueIndex(VarId Var, int Value, bool &Found) const {
    auto VarIt = VarIndex.find(Var);
    if (VarIt == VarIndex.end()) {
      Found = false;
      return 0;
    }
    const std::vector<int> &Values = ExplicitValues[VarIt->second];
    auto It = std::lower_bound(Values.begin(), Values.end(), Value);
    if (It == Values.end() || *It != Value) {
      Found = false;
      return Values.size();
    }
    Found = true;
    return static_cast<std::size_t>(It - Values.begin());
  }

  std::size_t valueIndexAt(std::uint64_t Env, std::size_t VarPos) const {
    return static_cast<std::size_t>((Env / Stride[VarPos]) % Radix[VarPos]);
  }

  bool indicatorHolds(std::uint64_t Env, VarId Var, int Value) const {
    auto VarIt = VarIndex.find(Var);
    if (VarIt == VarIndex.end()) {
      return false;
    }
    bool Found = false;
    std::size_t Desired = valueIndex(Var, Value, Found);
    if (!Found) {
      return false;
    }
    return valueIndexAt(Env, VarIt->second) == Desired;
  }
};

// Returns the SCC condensation of a dependency graph in dependency-first
// order: if component A depends on component B (an edge A -> B), B appears
// before A.  This lets each fixed-point component be solved after all
// components it depends on have reached their final value.
std::vector<std::vector<std::size_t>>
dependencyOrderedSccs(const std::vector<std::vector<std::size_t>> &Deps) {
  const std::size_t NodeCount = Deps.size();
  std::vector<std::size_t> FinishOrder;
  FinishOrder.reserve(NodeCount);
  std::vector<char> Visited(NodeCount, 0);
  for (std::size_t Start = 0; Start < NodeCount; ++Start) {
    if (Visited[Start]) {
      continue;
    }
    Visited[Start] = 1;
    std::vector<std::pair<std::size_t, std::size_t>> Stack;
    Stack.emplace_back(Start, 0);
    while (!Stack.empty()) {
      std::size_t Node = Stack.back().first;
      std::size_t &EdgeIndex = Stack.back().second;
      if (EdgeIndex < Deps[Node].size()) {
        std::size_t Next = Deps[Node][EdgeIndex++];
        if (!Visited[Next]) {
          Visited[Next] = 1;
          Stack.emplace_back(Next, 0);
        }
      } else {
        FinishOrder.push_back(Node);
        Stack.pop_back();
      }
    }
  }
  std::vector<std::vector<std::size_t>> ReverseDeps(NodeCount);
  for (std::size_t Node = 0; Node < NodeCount; ++Node) {
    for (std::size_t Next : Deps[Node]) {
      ReverseDeps[Next].push_back(Node);
    }
  }
  std::vector<char> Assigned(NodeCount, 0);
  std::vector<std::vector<std::size_t>> Components;
  for (auto It = FinishOrder.rbegin(); It != FinishOrder.rend(); ++It) {
    std::size_t Start = *It;
    if (Assigned[Start]) {
      continue;
    }
    std::vector<std::size_t> Component;
    std::vector<std::size_t> Stack{Start};
    Assigned[Start] = 1;
    while (!Stack.empty()) {
      std::size_t Node = Stack.back();
      Stack.pop_back();
      Component.push_back(Node);
      for (std::size_t Pred : ReverseDeps[Node]) {
        if (!Assigned[Pred]) {
          Assigned[Pred] = 1;
          Stack.push_back(Pred);
        }
      }
    }
    Components.push_back(std::move(Component));
  }
  std::reverse(Components.begin(), Components.end());
  return Components;
}

// Evaluates the part of a boolean condition that is statically known for one
// indicator environment.  Symbolic tests stay unknown (nullopt).
std::optional<bool> evalStaticBool(const BoolExpr &Condition,
                                   const EnvSpace &Env,
                                   std::uint32_t EnvIndex) {
  switch (Condition.Kind) {
  case BoolExpr::Kind::True:
    return true;
  case BoolExpr::Kind::False:
    return false;
  case BoolExpr::Kind::Cond:
  case BoolExpr::Kind::SwitchCaseEq:
    return std::nullopt;
  case BoolExpr::Kind::IndicatorEq:
    return Env.indicatorHolds(EnvIndex, Condition.Variable,
                              Condition.Value);
  case BoolExpr::Kind::Not: {
    if (!Condition.Lhs) {
      return false;
    }
    auto Inner = evalStaticBool(*Condition.Lhs, Env, EnvIndex);
    if (!Inner) {
      return std::nullopt;
    }
    return !*Inner;
  }
  case BoolExpr::Kind::And: {
    if (!Condition.Lhs || !Condition.Rhs) {
      return false;
    }
    auto Left = evalStaticBool(*Condition.Lhs, Env, EnvIndex);
    if (Left && !*Left) {
      return false;
    }
    auto Right = evalStaticBool(*Condition.Rhs, Env, EnvIndex);
    if (Right && !*Right) {
      return false;
    }
    if (Left && Right) {
      return true;
    }
    return std::nullopt;
  }
  case BoolExpr::Kind::Or: {
    if (!Condition.Lhs || !Condition.Rhs) {
      return false;
    }
    auto Left = evalStaticBool(*Condition.Lhs, Env, EnvIndex);
    if (Left && *Left) {
      return true;
    }
    auto Right = evalStaticBool(*Condition.Rhs, Env, EnvIndex);
    if (Right && *Right) {
      return true;
    }
    if (Left && Right) {
      return false;
    }
    return std::nullopt;
  }
  }
  return std::nullopt;
}

// ---------------------------------------------------------------------------
// Thompson construction
// ---------------------------------------------------------------------------

struct CFState {
  std::vector<TreePtr> Transition; // indexed by local environment
};

using Dyn = std::vector<TreePtr>;

struct PhiAut {
  Dyn Start;
  std::map<LabelId, Dyn> Jump;
  std::vector<std::uint32_t> StateIds;
};

struct BuilderContext {
  const EnvSpace &Env;
  TreeFactory &Factory;
  std::vector<CFState> States;
};

TreePtr makeLeaf(BuilderContext &Ctx, const Outcome &Value) {
  return Ctx.Factory.leaf(Value);
}

TreePtr rejectTree(BuilderContext &Ctx) {
  return makeLeaf(Ctx, makeReject());
}

TreePtr acceptTree(BuilderContext &Ctx, std::uint32_t Env) {
  return makeLeaf(Ctx, makeAccept(Env));
}

Dyn makeConstantDyn(BuilderContext &Ctx,
                    const std::function<Outcome(std::uint32_t)> &MakeOutcome) {
  Dyn Result(Ctx.Env.Count);
  for (std::uint32_t E = 0; E < Ctx.Env.Count; ++E) {
    Result[E] = makeLeaf(Ctx, MakeOutcome(E));
  }
  return Result;
}

Dyn makeAcceptDyn(BuilderContext &Ctx) {
  return makeConstantDyn(Ctx,
                         [](std::uint32_t E) { return makeAccept(E); });
}

Dyn makeRejectDyn(BuilderContext &Ctx) {
  return makeConstantDyn(Ctx, [](std::uint32_t) { return makeReject(); });
}

Dyn makeActionDyn(BuilderContext &Ctx, ActionId Action, std::uint32_t Next) {
  return makeConstantDyn(Ctx, [Action, Next](std::uint32_t E) {
    return makeAction(Action, Next, E);
  });
}

TreePtr guardBool(BuilderContext &Ctx, const BoolExpr &Condition,
                  std::uint32_t Env, const TreePtr &TrueTree,
                  const TreePtr &FalseTree) {
  if (!Ctx.Factory.Ok) {
    return TrueTree ? TrueTree : FalseTree;
  }
  if (TrueTree && FalseTree && TrueTree.get() == FalseTree.get()) {
    return TrueTree;
  }
  switch (Condition.Kind) {
  case BoolExpr::Kind::True:
    return TrueTree;
  case BoolExpr::Kind::False:
    return FalseTree;
  case BoolExpr::Kind::Cond:
    return Ctx.Factory.ite(AtomTest::CondTest(Condition.ConditionId), TrueTree,
                           FalseTree);
  case BoolExpr::Kind::SwitchCaseEq:
    return Ctx.Factory.ite(
        AtomTest::SwitchCaseTest(Condition.Switch, Condition.Case), TrueTree,
        FalseTree);
  case BoolExpr::Kind::IndicatorEq: {
    bool Holds = Ctx.Env.indicatorHolds(Env, Condition.Variable,
                                        Condition.Value);
    return Holds ? TrueTree : FalseTree;
  }
  case BoolExpr::Kind::Not:
    if (!Condition.Lhs) {
      return FalseTree;
    }
    return guardBool(Ctx, *Condition.Lhs, Env, FalseTree, TrueTree);
  case BoolExpr::Kind::And: {
    if (!Condition.Lhs || !Condition.Rhs) {
      return FalseTree;
    }
    TreePtr RightPart =
        guardBool(Ctx, *Condition.Rhs, Env, TrueTree, FalseTree);
    return guardBool(Ctx, *Condition.Lhs, Env, RightPart, FalseTree);
  }
  case BoolExpr::Kind::Or: {
    if (!Condition.Lhs || !Condition.Rhs) {
      return FalseTree;
    }
    TreePtr RightPart =
        guardBool(Ctx, *Condition.Rhs, Env, TrueTree, FalseTree);
    return guardBool(Ctx, *Condition.Lhs, Env, TrueTree, RightPart);
  }
  }
  return FalseTree;
}

TreePtr substAcceptsTree(
    BuilderContext &Ctx, const TreePtr &Tree,
    const std::function<TreePtr(std::uint32_t)> &Replace,
    std::unordered_map<const SymTree *, TreePtr> &Memo) {
  if (!Tree) {
    return Tree;
  }
  if (Tree->IsLeaf) {
    if (Tree->Result.Kind == OutcomeKind::Accept) {
      return Replace(Tree->Result.Env);
    }
    return Tree;
  }
  auto It = Memo.find(Tree.get());
  if (It != Memo.end()) {
    return It->second;
  }
  TreePtr TrueChild =
      substAcceptsTree(Ctx, Tree->TrueChild, Replace, Memo);
  TreePtr FalseChild =
      substAcceptsTree(Ctx, Tree->FalseChild, Replace, Memo);
  TreePtr Result = Tree;
  if (TrueChild.get() != Tree->TrueChild.get() ||
      FalseChild.get() != Tree->FalseChild.get()) {
    Result = Ctx.Factory.ite(Tree->Test, TrueChild, FalseChild);
  }
  Memo.emplace(Tree.get(), Result);
  return Result;
}

Dyn composeDyn(BuilderContext &Ctx, const Dyn &Left, const Dyn &Right) {
  Dyn Result(Ctx.Env.Count);
  std::unordered_map<const SymTree *, TreePtr> Memo;
  auto Replace = [&Right](std::uint32_t Env) -> TreePtr {
    if (Env >= Right.size()) {
      return nullptr;
    }
    return Right[Env];
  };
  for (std::uint32_t E = 0; E < Ctx.Env.Count; ++E) {
    Result[E] = substAcceptsTree(Ctx, Left[E], Replace, Memo);
    if (!Result[E]) {
      Result[E] = rejectTree(Ctx);
    }
  }
  return Result;
}

Dyn mapLeavesDyn(
    BuilderContext &Ctx, const Dyn &Source,
    const std::function<TreePtr(const Outcome &)> &Mapper) {
  Dyn Result(Ctx.Env.Count);
  std::unordered_map<const SymTree *, TreePtr> Memo;
  std::function<TreePtr(const TreePtr &)> Visit =
      [&](const TreePtr &Tree) -> TreePtr {
    if (!Tree) {
      return Tree;
    }
    if (Tree->IsLeaf) {
      TreePtr Mapped = Mapper(Tree->Result);
      return Mapped ? Mapped : Tree;
    }
    auto It = Memo.find(Tree.get());
    if (It != Memo.end()) {
      return It->second;
    }
    TreePtr TrueChild = Visit(Tree->TrueChild);
    TreePtr FalseChild = Visit(Tree->FalseChild);
    TreePtr ResultTree = Tree;
    if (TrueChild.get() != Tree->TrueChild.get() ||
        FalseChild.get() != Tree->FalseChild.get()) {
      ResultTree = Ctx.Factory.ite(Tree->Test, TrueChild, FalseChild);
    }
    Memo.emplace(Tree.get(), ResultTree);
    return ResultTree;
  };
  for (std::uint32_t E = 0; E < Ctx.Env.Count; ++E) {
    Result[E] = Visit(Source[E]);
  }
  return Result;
}

Dyn mapBreakToAccept(BuilderContext &Ctx, const Dyn &Source) {
  return mapLeavesDyn(Ctx, Source, [&Ctx](const Outcome &Value) -> TreePtr {
    if (Value.Kind == OutcomeKind::Break) {
      return acceptTree(Ctx, Value.Env);
    }
    return nullptr;
  });
}

std::uint32_t addState(BuilderContext &Ctx, Dyn Transition) {
  if (!Ctx.Factory.Ok) {
    return 0;
  }
  if (Ctx.States.size() >= MaxGkatStates) {
    Ctx.Factory.Ok = false;
    Ctx.Factory.Error =
        "complexity limit exceeded: too many CF-GKAT automaton states";
    return 0;
  }
  std::uint32_t Id = static_cast<std::uint32_t>(Ctx.States.size());
  CFState State;
  State.Transition = std::move(Transition);
  Ctx.States.push_back(std::move(State));
  return Id;
}

PhiAut buildExpr(BuilderContext &Ctx, const CFExpr &Expr);

PhiAut emptyAut(BuilderContext &Ctx) {
  PhiAut Result;
  Result.Start = makeAcceptDyn(Ctx);
  return Result;
}

PhiAut buildSeq(BuilderContext &Ctx,
                const std::vector<CFExpr> &Children) {
  if (Children.empty()) {
    return emptyAut(Ctx);
  }
  PhiAut Result = buildExpr(Ctx, Children.back());
  for (std::size_t Index = Children.size() - 1; Index > 0; --Index) {
    PhiAut Left = buildExpr(Ctx, Children[Index - 1]);
    if (!Ctx.Factory.Ok) {
      return PhiAut{};
    }
    for (std::uint32_t StateId : Left.StateIds) {
      Ctx.States[StateId].Transition =
          composeDyn(Ctx, Ctx.States[StateId].Transition, Result.Start);
    }
    for (auto &Entry : Left.Jump) {
      Entry.second = composeDyn(Ctx, Entry.second, Result.Start);
    }
    Left.Start = composeDyn(Ctx, Left.Start, Result.Start);
    Left.StateIds.insert(Left.StateIds.end(), Result.StateIds.begin(),
                         Result.StateIds.end());
    for (auto &Entry : Result.Jump) {
      Left.Jump.emplace(Entry.first, Entry.second);
    }
    Result = std::move(Left);
  }
  return Result;
}

PhiAut buildWhile(BuilderContext &Ctx, const CFExpr &Expr) {
  if (Expr.Children.size() != 1) {
    Ctx.Factory.Ok = false;
    Ctx.Factory.Error = "malformed while expression";
    return PhiAut{};
  }
  PhiAut Body = buildExpr(Ctx, Expr.Children[0]);
  if (!Ctx.Factory.Ok) {
    return PhiAut{};
  }
  const std::size_t EnvCount = Ctx.Env.Count;
  std::vector<std::optional<bool>> StaticConditions(EnvCount);
  for (std::uint32_t E = 0; E < EnvCount; ++E) {
    StaticConditions[E] = evalStaticBool(Expr.Condition, Ctx.Env, E);
  }
  // IterDyn[E] is the least fixed point of
  //   Cond ? substAccepts(Body.Start[E], IterDyn) : Accept(E).
  // Collect the finite Env dependency graph and solve SCCs bottom-up so no
  // DFS stack context can truncate a cached result.
  std::vector<std::vector<std::size_t>> Dependencies(EnvCount);
  for (std::uint32_t E = 0; E < EnvCount; ++E) {
    if (StaticConditions[E].has_value() && !*StaticConditions[E]) {
      continue;
    }
    std::unordered_set<const SymTree *> Visited;
    std::vector<const SymTree *> Work;
    if (Body.Start[E]) {
      Work.push_back(Body.Start[E].get());
    }
    while (!Work.empty()) {
      const SymTree *Node = Work.back();
      Work.pop_back();
      if (Node == nullptr || !Visited.insert(Node).second) {
        continue;
      }
      if (Node->IsLeaf) {
        if (Node->Result.Kind == OutcomeKind::Accept &&
            Node->Result.Env < EnvCount) {
          Dependencies[E].push_back(Node->Result.Env);
        }
        continue;
      }
      if (Node->TrueChild) {
        Work.push_back(Node->TrueChild.get());
      }
      if (Node->FalseChild) {
        Work.push_back(Node->FalseChild.get());
      }
    }
  }
  std::vector<std::vector<std::size_t>> Components =
      dependencyOrderedSccs(Dependencies);
  Dyn IterDyn(EnvCount);
  for (std::uint32_t E = 0; E < EnvCount; ++E) {
    IterDyn[E] = rejectTree(Ctx);
  }
  for (const std::vector<std::size_t> &Component : Components) {
    std::map<std::size_t, TreePtr> Current;
    for (std::size_t Index : Component) {
      Current[Index] = rejectTree(Ctx);
    }
    for (std::size_t Round = 0; Round < Component.size(); ++Round) {
      std::map<std::size_t, TreePtr> Next;
      std::unordered_map<const SymTree *, TreePtr> Memo;
      auto Lookup = [&](std::uint32_t NextEnv) -> TreePtr {
        auto CurrentIt = Current.find(NextEnv);
        if (CurrentIt != Current.end()) {
          return CurrentIt->second;
        }
        if (NextEnv < EnvCount && IterDyn[NextEnv]) {
          return IterDyn[NextEnv];
        }
        return rejectTree(Ctx);
      };
      for (std::size_t Index : Component) {
        std::uint32_t E = static_cast<std::uint32_t>(Index);
        if (StaticConditions[E].has_value() && !*StaticConditions[E]) {
          Next[Index] = acceptTree(Ctx, E);
          continue;
        }
        TreePtr ThenTree = substAcceptsTree(
            Ctx, Body.Start[E],
            [&Lookup](std::uint32_t NextEnv) -> TreePtr {
              return Lookup(NextEnv);
            },
            Memo);
        if (!Ctx.Factory.Ok) {
          return PhiAut{};
        }
        Next[Index] =
            guardBool(Ctx, Expr.Condition, E, ThenTree, acceptTree(Ctx, E));
      }
      bool Changed = false;
      for (std::size_t Index : Component) {
        if (!Current[Index] || Current[Index].get() != Next[Index].get()) {
          Changed = true;
        }
        Current[Index] = Next[Index];
      }
      if (!Changed) {
        break;
      }
    }
    for (std::size_t Index : Component) {
      IterDyn[Index] = Current[Index];
    }
  }
  if (!Ctx.Factory.Ok) {
    return PhiAut{};
  }
  Dyn LoopStart = mapBreakToAccept(Ctx, IterDyn);
  for (std::uint32_t StateId : Body.StateIds) {
    Dyn Advanced =
        composeDyn(Ctx, Ctx.States[StateId].Transition, IterDyn);
    Ctx.States[StateId].Transition =
        mapBreakToAccept(Ctx, Advanced);
  }
  std::map<LabelId, Dyn> NewJump;
  for (const auto &Entry : Body.Jump) {
    Dyn Advanced = composeDyn(Ctx, Entry.second, IterDyn);
    NewJump.emplace(Entry.first, mapBreakToAccept(Ctx, Advanced));
  }
  PhiAut Result;
  Result.Start = std::move(LoopStart);
  Result.Jump = std::move(NewJump);
  Result.StateIds = std::move(Body.StateIds);
  return Result;
}

PhiAut buildSwitch(BuilderContext &Ctx, const CFExpr &Expr) {
  if (!Expr.DefaultExpr) {
    Ctx.Factory.Ok = false;
    Ctx.Factory.Error = "malformed switch expression";
    return PhiAut{};
  }
  PhiAut DefaultAut = buildExpr(Ctx, *Expr.DefaultExpr);
  if (!Ctx.Factory.Ok) {
    return PhiAut{};
  }
  std::vector<std::pair<CaseKey, PhiAut>> Arms;
  Arms.reserve(Expr.Cases.size());
  for (const auto &Case : Expr.Cases) {
    PhiAut Arm = buildExpr(Ctx, Case.second);
    if (!Ctx.Factory.Ok) {
      return PhiAut{};
    }
    Arms.emplace_back(Case.first, std::move(Arm));
  }
  PhiAut Result;
  Result.StateIds = std::move(DefaultAut.StateIds);
  Result.Jump = std::move(DefaultAut.Jump);
  for (auto &Arm : Arms) {
    Result.StateIds.insert(Result.StateIds.end(), Arm.second.StateIds.begin(),
                           Arm.second.StateIds.end());
    for (auto &Entry : Arm.second.Jump) {
      if (!Result.Jump.emplace(Entry.first, Entry.second).second) {
        Ctx.Factory.Ok = false;
        Ctx.Factory.Error = "duplicate label in switch";
        return PhiAut{};
      }
    }
  }
  Result.Start.resize(Ctx.Env.Count);
  for (std::uint32_t E = 0; E < Ctx.Env.Count; ++E) {
    TreePtr Current = DefaultAut.Start[E];
    for (std::size_t I = Arms.size(); I > 0; --I) {
      const auto &Arm = Arms[I - 1];
      Current = Ctx.Factory.ite(
          AtomTest::SwitchCaseTest(Expr.SwitchValue, Arm.first),
          Arm.second.Start[E], Current);
    }
    Result.Start[E] = Current;
  }
  return Result;
}

PhiAut buildExpr(BuilderContext &Ctx, const CFExpr &Expr) {
  if (!Ctx.Factory.Ok) {
    return PhiAut{};
  }
  switch (Expr.Kind) {
  case CFExpr::Kind::Empty:
    return emptyAut(Ctx);
  case CFExpr::Kind::Assert: {
    PhiAut Result;
    Result.Start.resize(Ctx.Env.Count);
    for (std::uint32_t E = 0; E < Ctx.Env.Count; ++E) {
      Result.Start[E] = guardBool(Ctx, Expr.Condition, E, acceptTree(Ctx, E),
                                  rejectTree(Ctx));
    }
    return Result;
  }
  case CFExpr::Kind::Action: {
    std::uint32_t StateId = addState(Ctx, makeAcceptDyn(Ctx));
    if (!Ctx.Factory.Ok) {
      return PhiAut{};
    }
    PhiAut Result;
    Result.Start = makeActionDyn(Ctx, Expr.ActionValue, StateId);
    Result.StateIds.push_back(StateId);
    return Result;
  }
  case CFExpr::Kind::SetIndicator: {
    PhiAut Result;
    Result.Start.resize(Ctx.Env.Count);
    auto VarIt = Ctx.Env.VarIndex.find(Expr.Variable);
    if (VarIt == Ctx.Env.VarIndex.end()) {
      Ctx.Factory.Ok = false;
      Ctx.Factory.Error = "internal error: unknown indicator variable";
      return PhiAut{};
    }
    bool Found = false;
    std::size_t Desired =
        Ctx.Env.valueIndex(Expr.Variable, Expr.Value, Found);
    if (!Found) {
      Ctx.Factory.Ok = false;
      Ctx.Factory.Error = "internal error: unknown indicator value";
      return PhiAut{};
    }
    for (std::uint32_t E = 0; E < Ctx.Env.Count; ++E) {
      std::vector<std::size_t> Indices = Ctx.Env.decode(E);
      Indices[VarIt->second] = Desired;
      std::uint32_t NewEnv =
          static_cast<std::uint32_t>(Ctx.Env.encode(Indices));
      Result.Start[E] = acceptTree(Ctx, NewEnv);
    }
    return Result;
  }
  case CFExpr::Kind::Seq:
    return buildSeq(Ctx, Expr.Children);
  case CFExpr::Kind::If: {
    if (Expr.Children.size() != 2) {
      Ctx.Factory.Ok = false;
      Ctx.Factory.Error = "malformed if expression";
      return PhiAut{};
    }
    PhiAut ThenAut = buildExpr(Ctx, Expr.Children[0]);
    PhiAut ElseAut = buildExpr(Ctx, Expr.Children[1]);
    if (!Ctx.Factory.Ok) {
      return PhiAut{};
    }
    PhiAut Result;
    Result.Start.resize(Ctx.Env.Count);
    for (std::uint32_t E = 0; E < Ctx.Env.Count; ++E) {
      Result.Start[E] =
          guardBool(Ctx, Expr.Condition, E, ThenAut.Start[E],
                    ElseAut.Start[E]);
    }
    Result.StateIds = std::move(ThenAut.StateIds);
    Result.StateIds.insert(Result.StateIds.end(),
                           ElseAut.StateIds.begin(), ElseAut.StateIds.end());
    Result.Jump = std::move(ThenAut.Jump);
    for (auto &Entry : ElseAut.Jump) {
      if (!Result.Jump.emplace(Entry.first, Entry.second).second) {
        Ctx.Factory.Ok = false;
        Ctx.Factory.Error = "duplicate label in if expression";
        return PhiAut{};
      }
    }
    return Result;
  }
  case CFExpr::Kind::While:
    return buildWhile(Ctx, Expr);
  case CFExpr::Kind::DoWhile:
    Ctx.Factory.Ok = false;
    Ctx.Factory.Error = "internal error: DoWhile was not lowered";
    return PhiAut{};
  case CFExpr::Kind::Switch:
    return buildSwitch(Ctx, Expr);
  case CFExpr::Kind::Break: {
    PhiAut Result;
    Result.Start =
        makeConstantDyn(Ctx, [](std::uint32_t E) { return makeBreak(E); });
    return Result;
  }
  case CFExpr::Kind::Continue:
    Ctx.Factory.Ok = false;
    Ctx.Factory.Error = "internal error: Continue was not lowered";
    return PhiAut{};
  case CFExpr::Kind::Return: {
    PhiAut Result;
    Result.Start =
        makeConstantDyn(Ctx, [](std::uint32_t E) { return makeReturn(E); });
    return Result;
  }
  case CFExpr::Kind::Unreachable: {
    PhiAut Result;
    Result.Start =
        makeConstantDyn(Ctx, [](std::uint32_t E) { return makeUnreachable(E); });
    return Result;
  }
  case CFExpr::Kind::Goto: {
    PhiAut Result;
    Result.Start = makeConstantDyn(
        Ctx, [Label = Expr.LabelValue](std::uint32_t E) {
          return makeGoto(Label, E);
        });
    return Result;
  }
  case CFExpr::Kind::Label: {
    PhiAut Result;
    Result.Start = makeAcceptDyn(Ctx);
    Result.Jump.emplace(Expr.LabelValue, makeAcceptDyn(Ctx));
    return Result;
  }
  }
  Ctx.Factory.Ok = false;
  Ctx.Factory.Error = "unknown expression kind";
  return PhiAut{};
}

// ---------------------------------------------------------------------------
// Compiled automaton storage
// ---------------------------------------------------------------------------

struct AutomatonData {
  std::vector<CFState> States;
  Dyn Start;
  std::map<LabelId, Dyn> JumpMap;
  EnvSpace Env;
  std::set<CondId> CondIds;
  std::set<SwitchId> SwitchIds;
};

// ---------------------------------------------------------------------------
// Constraints and symbolic assignment
// ---------------------------------------------------------------------------

struct Assignment {
  struct SwitchState {
    bool HasActive = false;
    CaseKey Active = 0;
    std::set<CaseKey> FalseCases;
  };

  std::map<CondId, bool> Conds;
  std::map<SwitchId, SwitchState> Switches;

  bool testValue(const AtomTest &Test, bool &Value) const {
    if (Test.Kind == TestKind::Cond) {
      auto It = Conds.find(Test.ConditionId);
      if (It == Conds.end()) {
        return false;
      }
      Value = It->second;
      return true;
    }
    auto It = Switches.find(Test.Switch);
    if (It == Switches.end()) {
      return false;
    }
    const SwitchState &State = It->second;
    if (State.HasActive) {
      Value = (State.Active == Test.Case);
      return true;
    }
    if (State.FalseCases.find(Test.Case) != State.FalseCases.end()) {
      Value = false;
      return true;
    }
    return false;
  }

  bool assign(const AtomTest &Test, bool Value) {
    if (Test.Kind == TestKind::Cond) {
      auto It = Conds.find(Test.ConditionId);
      if (It != Conds.end()) {
        return It->second == Value;
      }
      Conds.emplace(Test.ConditionId, Value);
      return true;
    }
    SwitchState &State = Switches[Test.Switch];
    if (Value) {
      if (State.FalseCases.find(Test.Case) != State.FalseCases.end()) {
        return false;
      }
      if (State.HasActive) {
        return State.Active == Test.Case;
      }
      State.HasActive = true;
      State.Active = Test.Case;
      return true;
    }
    if (State.HasActive) {
      return State.Active != Test.Case;
    }
    State.FalseCases.insert(Test.Case);
    return true;
  }
};

ConditionAssignment concretizeAssignment(
    const Assignment &Asg, const std::set<CondId> &AllConds,
    const std::set<SwitchId> &AllSwitches) {
  ConditionAssignment Result;
  for (CondId Id : AllConds) {
    auto It = Asg.Conds.find(Id);
    Result.Conds[Id] = (It != Asg.Conds.end() && It->second);
  }
  for (SwitchId Id : AllSwitches) {
    auto It = Asg.Switches.find(Id);
    if (It != Asg.Switches.end() && It->second.HasActive) {
      Result.SwitchCases[Id] = It->second.Active;
    }
  }
  return Result;
}

void forEachFeasibleLeaf(
    const TreePtr &Tree, const Assignment &Asg,
    const std::function<bool(const Outcome &, const Assignment &)> &Callback) {
  if (!Tree) {
    return;
  }
  if (Tree->IsLeaf) {
    Callback(Tree->Result, Asg);
    return;
  }
  Assignment TrueAsg = Asg;
  if (TrueAsg.assign(Tree->Test, true)) {
    forEachFeasibleLeaf(Tree->TrueChild, TrueAsg, Callback);
  }
  Assignment FalseAsg = Asg;
  if (FalseAsg.assign(Tree->Test, false)) {
    forEachFeasibleLeaf(Tree->FalseChild, FalseAsg, Callback);
  }
}

// ---------------------------------------------------------------------------
// Lowered GKAT automaton view with jump resolution and productivity
// ---------------------------------------------------------------------------

constexpr std::uint32_t StartCfState =
    std::numeric_limits<std::uint32_t>::max();

class LoweredSide {
public:
  explicit LoweredSide(const AutomatonData &Data) : Data(Data) {}

  TreeFactory Factory;

  std::uint32_t startState(std::uint32_t EnvIndex) {
    return intern(StartCfState, EnvIndex);
  }

  std::uint32_t intern(std::uint32_t CfState, std::uint32_t EnvIndex) {
    std::uint64_t Key =
        (static_cast<std::uint64_t>(CfState) << 32) |
        static_cast<std::uint64_t>(EnvIndex);
    auto It = StateIndex.find(Key);
    if (It != StateIndex.end()) {
      return It->second;
    }
    if (!Factory.Ok) {
      return 0;
    }
    if (States.size() >= MaxGkatStates) {
      Factory.Ok = false;
      Factory.Error =
          "complexity limit exceeded: too many lowered GKAT states";
      return 0;
    }
    std::uint32_t Id = static_cast<std::uint32_t>(States.size());
    GkatState State;
    State.CfState = CfState;
    State.EnvIndex = EnvIndex;
    States.push_back(std::move(State));
    StateIndex.emplace(Key, Id);
    ProductiveKnown.push_back(false);
    ProductiveValue.push_back(false);
    return Id;
  }

  std::size_t stateCount() const { return States.size(); }

  TreePtr transition(std::uint32_t StateId) {
    if (StateId >= States.size()) {
      return TreePtr();
    }
    if (States[StateId].Transition) {
      return States[StateId].Transition;
    }
    if (!Factory.Ok) {
      return TreePtr();
    }
    std::uint32_t CfState = States[StateId].CfState;
    std::uint32_t EnvIndex = States[StateId].EnvIndex;
    const Dyn *TransitionDyn = nullptr;
    if (CfState == StartCfState) {
      TransitionDyn = &Data.Start;
    } else if (CfState < Data.States.size()) {
      TransitionDyn = &Data.States[CfState].Transition;
    }
    if (!TransitionDyn || EnvIndex >= TransitionDyn->size()) {
      Factory.Ok = false;
      Factory.Error = "internal error: invalid CF-GKAT state or environment";
      return TreePtr();
    }
    TreePtr Raw = (*TransitionDyn)[EnvIndex];
    if (!Raw) {
      TreePtr Result = Factory.leaf(makeReject());
      States[StateId].Transition = Result;
      return Result;
    }
    std::unordered_map<const SymTree *, TreePtr> Memo;
    TreePtr Result = convertTree(Raw, Memo);
    // convertTree may intern new target states and reallocate States.
    States[StateId].Transition = Result;
    return Result;
  }

  bool isProductive(std::uint32_t StateId) {
    if (!Factory.Ok || StateId >= States.size()) {
      return false;
    }
    if (ProductiveKnown[StateId]) {
      return ProductiveValue[StateId];
    }
    std::vector<std::uint32_t> Nodes;
    std::map<std::uint32_t, std::size_t> IndexOf;
    std::vector<std::vector<std::uint32_t>> OutTargets;
    std::vector<bool> AcceptCapable;
    std::queue<std::uint32_t> Work;

    auto AddNode = [&](std::uint32_t Node) -> std::size_t {
      auto It = IndexOf.find(Node);
      if (It != IndexOf.end()) {
        return It->second;
      }
      std::size_t Index = Nodes.size();
      Nodes.push_back(Node);
      IndexOf.emplace(Node, Index);
      OutTargets.emplace_back();
      AcceptCapable.push_back(false);
      Work.push(Node);
      return Index;
    };

    AddNode(StateId);
    while (!Work.empty()) {
      std::uint32_t Current = Work.front();
      Work.pop();
      std::size_t CurrentIndex = IndexOf[Current];
      TreePtr Tree = transition(Current);
      if (!Factory.Ok) {
        return false;
      }
      forEachFeasibleLeaf(
          Tree, Assignment{},
          [&](const Outcome &Value, const Assignment &) -> bool {
            if (Value.Kind == OutcomeKind::Accept ||
                Value.Kind == OutcomeKind::Return ||
                Value.Kind == OutcomeKind::Unreachable) {
              AcceptCapable[CurrentIndex] = true;
            } else if (Value.Kind == OutcomeKind::Action) {
              OutTargets[CurrentIndex].push_back(Value.Next);
              AddNode(Value.Next);
            }
            return true;
          });
    }

    std::vector<std::vector<std::size_t>> ReverseEdges(Nodes.size());
    for (std::size_t I = 0; I < Nodes.size(); ++I) {
      for (std::uint32_t Target : OutTargets[I]) {
        std::size_t TargetIndex = IndexOf[Target];
        ReverseEdges[TargetIndex].push_back(I);
      }
    }
    std::vector<bool> Productive(Nodes.size(), false);
    std::queue<std::size_t> Back;
    for (std::size_t I = 0; I < Nodes.size(); ++I) {
      if (AcceptCapable[I]) {
        Productive[I] = true;
        Back.push(I);
      }
    }
    while (!Back.empty()) {
      std::size_t Index = Back.front();
      Back.pop();
      for (std::size_t Pred : ReverseEdges[Index]) {
        if (!Productive[Pred]) {
          Productive[Pred] = true;
          Back.push(Pred);
        }
      }
    }
    for (std::size_t I = 0; I < Nodes.size(); ++I) {
      std::uint32_t Node = Nodes[I];
      if (!ProductiveKnown[Node]) {
        ProductiveKnown[Node] = true;
        ProductiveValue[Node] = Productive[I];
      }
    }
    return ProductiveKnown[StateId] && ProductiveValue[StateId];
  }

private:
  struct GkatState {
    std::uint32_t CfState = 0;
    std::uint32_t EnvIndex = 0;
    TreePtr Transition;
  };

  const AutomatonData &Data;
  std::vector<GkatState> States;
  std::map<std::uint64_t, std::uint32_t> StateIndex;
  std::vector<bool> ProductiveKnown;
  std::vector<bool> ProductiveValue;
  std::map<std::pair<LabelId, std::uint32_t>, TreePtr> JumpResolved;

  TreePtr rejectLeaf() { return Factory.leaf(makeReject()); }

  TreePtr acceptLeaf(std::uint32_t Env = 0) {
    return Factory.leaf(makeOutcome(OutcomeKind::Accept, Env));
  }

  TreePtr returnLeaf(std::uint32_t Env = 0) {
    return Factory.leaf(makeOutcome(OutcomeKind::Return, Env));
  }

  TreePtr unreachableLeaf(std::uint32_t Env = 0) {
    return Factory.leaf(makeOutcome(OutcomeKind::Unreachable, Env));
  }

  TreePtr lowerJumpTree(
      const TreePtr &Tree,
      const std::function<TreePtr(LabelId, std::uint32_t)> &LookupJump,
      std::unordered_map<const SymTree *, TreePtr> &Memo) {
    if (!Tree) {
      return rejectLeaf();
    }
    if (Tree->IsLeaf) {
      const Outcome &Value = Tree->Result;
      switch (Value.Kind) {
      case OutcomeKind::Reject:
        return rejectLeaf();
      case OutcomeKind::Accept:
        return acceptLeaf(Value.Env);
      case OutcomeKind::Return:
        return returnLeaf(Value.Env);
      case OutcomeKind::Unreachable:
        return unreachableLeaf(Value.Env);
      case OutcomeKind::Break:
        return rejectLeaf();
      case OutcomeKind::Goto:
        return LookupJump(Value.Label, Value.Env);
      case OutcomeKind::Action: {
        std::uint32_t Target = intern(Value.Next, Value.Env);
        if (!Factory.Ok) {
          return rejectLeaf();
        }
        Outcome Lowered;
        Lowered.Kind = OutcomeKind::Action;
        Lowered.Action = Value.Action;
        Lowered.Next = Target;
        return Factory.leaf(Lowered);
      }
      }
      return rejectLeaf();
    }
    auto It = Memo.find(Tree.get());
    if (It != Memo.end()) {
      return It->second;
    }
    TreePtr TrueChild = lowerJumpTree(Tree->TrueChild, LookupJump, Memo);
    TreePtr FalseChild = lowerJumpTree(Tree->FalseChild, LookupJump, Memo);
    TreePtr Result = Tree;
    if (TrueChild.get() != Tree->TrueChild.get() ||
        FalseChild.get() != Tree->FalseChild.get()) {
      Result = Factory.ite(Tree->Test, TrueChild, FalseChild);
    }
    Memo.emplace(Tree.get(), Result);
    return Result;
  }

  TreePtr resolveJump(LabelId Label, std::uint32_t EnvIndex) {
    if (!Factory.Ok) {
      return rejectLeaf();
    }
    using JumpKey = std::pair<LabelId, std::uint32_t>;
    JumpKey Root(Label, EnvIndex);
    auto Cached = JumpResolved.find(Root);
    if (Cached != JumpResolved.end()) {
      return Cached->second;
    }

    auto rawFor = [this](const JumpKey &Key) -> TreePtr {
      auto JumpIt = Data.JumpMap.find(Key.first);
      if (JumpIt == Data.JumpMap.end() ||
          Key.second >= JumpIt->second.size()) {
        return TreePtr();
      }
      return JumpIt->second[Key.second];
    };

    std::vector<JumpKey> Keys;
    std::map<JumpKey, std::size_t> KeyIndex;
    std::vector<TreePtr> RawTrees;
    std::vector<std::vector<std::size_t>> Dependencies;
    auto addKey = [&](const JumpKey &Key) -> std::size_t {
      auto It = KeyIndex.find(Key);
      if (It != KeyIndex.end()) {
        return It->second;
      }
      std::size_t Index = Keys.size();
      KeyIndex.emplace(Key, Index);
      Keys.push_back(Key);
      RawTrees.push_back(rawFor(Key));
      Dependencies.emplace_back();
      return Index;
    };
    addKey(Root);
    for (std::size_t I = 0; I < Keys.size(); ++I) {
      std::unordered_set<const SymTree *> Visited;
      std::vector<const SymTree *> Work;
      if (RawTrees[I]) {
        Work.push_back(RawTrees[I].get());
      }
      while (!Work.empty()) {
        const SymTree *Node = Work.back();
        Work.pop_back();
        if (Node == nullptr || !Visited.insert(Node).second) {
          continue;
        }
        if (Node->IsLeaf) {
          if (Node->Result.Kind == OutcomeKind::Goto) {
            JumpKey Target(Node->Result.Label, Node->Result.Env);
            if (JumpResolved.find(Target) != JumpResolved.end()) {
              continue;
            }
            std::size_t TargetIndex = addKey(Target);
            Dependencies[I].push_back(TargetIndex);
          }
          continue;
        }
        if (Node->TrueChild) {
          Work.push_back(Node->TrueChild.get());
        }
        if (Node->FalseChild) {
          Work.push_back(Node->FalseChild.get());
        }
      }
    }

    // Least fixed point over the finite set (Label, Env): every state starts
    // at Reject and each SCC is iterated bottom-up until no jump leaf depends
    // on a stale stack context.
    std::vector<std::vector<std::size_t>> Components =
        dependencyOrderedSccs(Dependencies);
    for (const std::vector<std::size_t> &Component : Components) {
      std::map<std::size_t, TreePtr> Current;
      for (std::size_t Index : Component) {
        Current[Index] = rejectLeaf();
      }
      for (std::size_t Round = 0; Round < Component.size(); ++Round) {
        std::map<std::size_t, TreePtr> Next;
        std::unordered_map<const SymTree *, TreePtr> Memo;
        auto Lookup = [&](LabelId TargetLabel,
                          std::uint32_t TargetEnv) -> TreePtr {
          JumpKey Target(TargetLabel, TargetEnv);
          auto KeyIt = KeyIndex.find(Target);
          if (KeyIt != KeyIndex.end()) {
            auto CurrentIt = Current.find(KeyIt->second);
            if (CurrentIt != Current.end()) {
              return CurrentIt->second;
            }
          }
          auto Resolved = JumpResolved.find(Target);
          if (Resolved != JumpResolved.end()) {
            return Resolved->second;
          }
          return rejectLeaf();
        };
        for (std::size_t Index : Component) {
          Next[Index] = lowerJumpTree(RawTrees[Index], Lookup, Memo);
          if (!Factory.Ok) {
            return rejectLeaf();
          }
        }
        bool Changed = false;
        for (std::size_t Index : Component) {
          if (!Current[Index] || Current[Index].get() != Next[Index].get()) {
            Changed = true;
          }
          Current[Index] = Next[Index];
        }
        if (!Changed) {
          break;
        }
      }
      for (std::size_t Index : Component) {
        JumpResolved.emplace(Keys[Index], Current[Index]);
      }
    }
    auto Result = JumpResolved.find(Root);
    return Result == JumpResolved.end() ? rejectLeaf() : Result->second;
  }

  TreePtr convertTree(const TreePtr &Tree,
                      std::unordered_map<const SymTree *, TreePtr> &Memo) {
    if (!Tree) {
      return rejectLeaf();
    }
    if (Tree->IsLeaf) {
      const Outcome &Value = Tree->Result;
      switch (Value.Kind) {
      case OutcomeKind::Reject:
        return rejectLeaf();
      case OutcomeKind::Accept:
        return acceptLeaf(Value.Env);
      case OutcomeKind::Return:
        return returnLeaf(Value.Env);
      case OutcomeKind::Unreachable:
        return unreachableLeaf(Value.Env);
      case OutcomeKind::Break:
        return rejectLeaf();
      case OutcomeKind::Goto:
        return resolveJump(Value.Label, Value.Env);
      case OutcomeKind::Action: {
        std::uint32_t Target = intern(Value.Next, Value.Env);
        if (!Factory.Ok) {
          return rejectLeaf();
        }
        Outcome Lowered;
        Lowered.Kind = OutcomeKind::Action;
        Lowered.Action = Value.Action;
        Lowered.Next = Target;
        return Factory.leaf(Lowered);
      }
      }
      return rejectLeaf();
    }
    auto It = Memo.find(Tree.get());
    if (It != Memo.end()) {
      return It->second;
    }
    TreePtr TrueChild = convertTree(Tree->TrueChild, Memo);
    TreePtr FalseChild = convertTree(Tree->FalseChild, Memo);
    TreePtr Result = Tree;
    if (TrueChild.get() != Tree->TrueChild.get() ||
        FalseChild.get() != Tree->FalseChild.get()) {
      Result = Factory.ite(Tree->Test, TrueChild, FalseChild);
    }
    Memo.emplace(Tree.get(), Result);
    return Result;
  }
};

// ---------------------------------------------------------------------------
// Symbolic transition comparison
// ---------------------------------------------------------------------------

struct TreeStep {
  bool IsLeaf = true;
  Outcome Value;
  AtomTest Test;
  TreePtr TrueChild;
  TreePtr FalseChild;
};

TreeStep advanceTree(const TreePtr &Tree, const Assignment &Asg) {
  TreePtr Current = Tree;
  while (Current && !Current->IsLeaf) {
    bool TestVal = false;
    if (Asg.testValue(Current->Test, TestVal)) {
      Current = TestVal ? Current->TrueChild : Current->FalseChild;
    } else {
      TreeStep Step;
      Step.IsLeaf = false;
      Step.Test = Current->Test;
      Step.TrueChild = Current->TrueChild;
      Step.FalseChild = Current->FalseChild;
      return Step;
    }
  }
  TreeStep Step;
  Step.IsLeaf = true;
  if (Current) {
    Step.Value = Current->Result;
  } else {
    Step.Value = makeReject();
  }
  return Step;
}

struct MismatchInfo {
  ConditionAssignment Conditions;
  Outcome Lhs;
  Outcome Rhs;
  std::string Explanation;
};

struct MatchedEdgeInfo {
  ConditionAssignment Conditions;
  ActionId Action = 0;
};

struct PairComparison {
  bool Ok = true;
  std::string Error;
  bool HasMismatch = false;
  MismatchInfo Mismatch;
  std::map<std::pair<std::uint32_t, std::uint32_t>, MatchedEdgeInfo> Next;
  std::size_t Visits = 0;
};

Outcome normalizeOutcome(LoweredSide &Side, const Outcome &Value,
                         bool &Ok) {
  if (Value.Kind != OutcomeKind::Action) {
    return Value;
  }
  bool Productive = Side.isProductive(Value.Next);
  if (!Side.Factory.Ok) {
    Ok = false;
    return Value;
  }
  if (Productive) {
    return Value;
  }
  // A transition into a state whose guarded language is empty is
  // observationally a reject, matching trace semantics of non-terminating
  // action loops.
  return makeReject();
}

std::string describeMismatch(const Outcome &Lhs, const Outcome &Rhs) {
  auto kindName = [](OutcomeKind Kind) -> std::string {
    switch (Kind) {
    case OutcomeKind::Reject:
      return "rejects";
    case OutcomeKind::Accept:
      return "reaches region exit";
    case OutcomeKind::Return:
      return "returns directly (function return)";
    case OutcomeKind::Unreachable:
      return "hits unreachable";
    case OutcomeKind::Action:
      return "executes action";
    case OutcomeKind::Break:
      return "breaks";
    case OutcomeKind::Goto:
      return "jumps";
    default:
      return "continues";
    }
  };
  std::ostringstream OS;
  OS << "lhs " << kindName(Lhs.Kind);
  if (Lhs.Kind == OutcomeKind::Action) {
    OS << " " << Lhs.Action;
  }
  OS << " while rhs " << kindName(Rhs.Kind);
  if (Rhs.Kind == OutcomeKind::Action) {
    OS << " " << Rhs.Action;
  }
  return OS.str();
}

void compareTrees(LoweredSide &LhsSide, LoweredSide &RhsSide,
                  TreePtr LhsTree, TreePtr RhsTree,
                  const Assignment &Asg, const std::set<CondId> &AllConds,
                  const std::set<SwitchId> &AllSwitches,
                  VerifyMode Mode,
                  PairComparison &Comparison) {
  if (!Comparison.Ok || Comparison.HasMismatch) {
    return;
  }
  if (++Comparison.Visits > MaxComparisonVisits) {
    Comparison.Ok = false;
    Comparison.Error =
        "complexity limit exceeded: symbolic comparison budget exhausted";
    return;
  }
  TreeStep LhsStep = advanceTree(LhsTree, Asg);
  TreeStep RhsStep = advanceTree(RhsTree, Asg);
  if (LhsStep.IsLeaf && RhsStep.IsLeaf) {
    bool LhsOk = true;
    bool RhsOk = true;
    Outcome LhsValue = normalizeOutcome(LhsSide, LhsStep.Value, LhsOk);
    Outcome RhsValue = normalizeOutcome(RhsSide, RhsStep.Value, RhsOk);
    if (Mode == VerifyMode::WholeFunction) {
      if (LhsValue.Kind == OutcomeKind::Return) {
        LhsValue.Kind = OutcomeKind::Accept;
      }
      if (RhsValue.Kind == OutcomeKind::Return) {
        RhsValue.Kind = OutcomeKind::Accept;
      }
    }
    if (!LhsOk || !RhsOk) {
      Comparison.Ok = false;
      Comparison.Error = LhsSide.Factory.Ok ? RhsSide.Factory.Error
                                           : LhsSide.Factory.Error;
      return;
    }
    if (LhsValue.Kind == OutcomeKind::Reject &&
        RhsValue.Kind == OutcomeKind::Reject) {
      return;
    }
    if (LhsValue.Kind == OutcomeKind::Accept &&
        RhsValue.Kind == OutcomeKind::Accept) {
      return;
    }
    if (Mode == VerifyMode::LocalRegion &&
        LhsValue.Kind == OutcomeKind::Return &&
        RhsValue.Kind == OutcomeKind::Return) {
      return;
    }
    if (LhsValue.Kind == OutcomeKind::Unreachable &&
        RhsValue.Kind == OutcomeKind::Unreachable) {
      return;
    }
    if (LhsValue.Kind == OutcomeKind::Action &&
        RhsValue.Kind == OutcomeKind::Action &&
        LhsValue.Action == RhsValue.Action) {
      std::pair<std::uint32_t, std::uint32_t> Key(LhsValue.Next,
                                                  RhsValue.Next);
      if (Comparison.Next.find(Key) == Comparison.Next.end()) {
        MatchedEdgeInfo Edge;
        Edge.Conditions =
            concretizeAssignment(Asg, AllConds, AllSwitches);
        Edge.Action = LhsValue.Action;
        Comparison.Next.emplace(Key, std::move(Edge));
      }
      return;
    }
    Comparison.HasMismatch = true;
    Comparison.Mismatch.Conditions =
        concretizeAssignment(Asg, AllConds, AllSwitches);
    Comparison.Mismatch.Lhs = LhsValue;
    Comparison.Mismatch.Rhs = RhsValue;
    Comparison.Mismatch.Explanation = describeMismatch(LhsValue, RhsValue);
    return;
  }

  AtomTest SplitTest = !LhsStep.IsLeaf ? LhsStep.Test : RhsStep.Test;
  for (int Choice = 0; Choice < 2; ++Choice) {
    bool TargetValue = (Choice == 0);
    Assignment Branch = Asg;
    if (!Branch.assign(SplitTest, TargetValue)) {
      continue;
    }
    compareTrees(LhsSide, RhsSide, LhsTree, RhsTree, Branch, AllConds,
                 AllSwitches, Mode, Comparison);
    if (!Comparison.Ok || Comparison.HasMismatch) {
      return;
    }
  }
}

// ---------------------------------------------------------------------------
// Union-Find with parent pointers
// ---------------------------------------------------------------------------

class UnionFind {
public:
  int add() {
    int Id = static_cast<int>(Parent.size());
    Parent.push_back(Id);
    Rank.push_back(0);
    return Id;
  }

  int find(int Node) {
    int Root = Node;
    while (Parent[Root] != Root) {
      Root = Parent[Root];
    }
    while (Parent[Node] != Node) {
      int Next = Parent[Node];
      Parent[Node] = Root;
      Node = Next;
    }
    return Root;
  }

  bool unite(int Left, int Right) {
    int LeftRoot = find(Left);
    int RightRoot = find(Right);
    if (LeftRoot == RightRoot) {
      return false;
    }
    if (Rank[LeftRoot] < Rank[RightRoot]) {
      std::swap(LeftRoot, RightRoot);
    }
    Parent[RightRoot] = LeftRoot;
    if (Rank[LeftRoot] == Rank[RightRoot]) {
      ++Rank[LeftRoot];
    }
    return true;
  }

private:
  std::vector<int> Parent;
  std::vector<int> Rank;
};

} // namespace detail

bool CFAutomaton::valid() const { return Data != nullptr; }

CFAutomaton buildAutomaton(const CFExpr &Expr, std::string *Error) {
  if (Error) {
    Error->clear();
  }
  std::string LocalError;
  detail::Alphabet FirstAlpha;
  if (!detail::validateAndCollect(Expr, FirstAlpha, LocalError)) {
    if (Error) {
      *Error = LocalError;
    }
    return CFAutomaton();
  }
  detail::LowerContext LowerCtx(FirstAlpha.DefinedLabels);
  CFExpr Lowered;
  if (!detail::lowerExpr(Expr, LowerCtx, Lowered)) {
    if (Error) {
      *Error = LowerCtx.Error.empty() ? "lowering failed" : LowerCtx.Error;
    }
    return CFAutomaton();
  }
  detail::Alphabet Alpha;
  if (!detail::validateAndCollect(Lowered, Alpha, LocalError)) {
    if (Error) {
      *Error = LocalError;
    }
    return CFAutomaton();
  }
  detail::EnvSpace Env;
  if (!Env.build(Alpha.VarValues, LocalError)) {
    if (Error) {
      *Error = LocalError;
    }
    return CFAutomaton();
  }
  detail::TreeFactory Factory;
  detail::BuilderContext Builder{Env, Factory, {}};
  detail::PhiAut Aut = detail::buildExpr(Builder, Lowered);
  if (!Factory.Ok) {
    if (Error) {
      *Error = Factory.Error;
    }
    return CFAutomaton();
  }
  auto Data = std::make_shared<detail::AutomatonData>();
  Data->States = std::move(Builder.States);
  Data->Start = std::move(Aut.Start);
  Data->JumpMap = std::move(Aut.Jump);
  Data->Env = std::move(Env);
  Data->CondIds = std::move(Alpha.CondIds);
  Data->SwitchIds = std::move(Alpha.SwitchIds);
  CFAutomaton Result;
  Result.Data = std::move(Data);
  return Result;
}

namespace detail {

struct SearchNode {
  std::uint32_t LhsState = 0;
  std::uint32_t RhsState = 0;
  int Parent = -1;
  int Depth = 0;
  ConditionAssignment IncomingConditions;
  ActionId IncomingAction = 0;
  std::map<VarId, std::optional<int>> InitialIndicators;
};

std::uint32_t projectEnv(const EnvSpace &Local, const EnvSpace &Global,
                         const std::vector<std::size_t> &GlobalIndices) {
  if (Local.Vars.empty()) {
    return 0;
  }
  std::uint64_t LocalEnv = 0;
  for (std::size_t LocalVarPos = 0; LocalVarPos < Local.Vars.size();
       ++LocalVarPos) {
    VarId Var = Local.Vars[LocalVarPos];
    auto GlobalPosIt = Global.VarIndex.find(Var);
    if (GlobalPosIt == Global.VarIndex.end()) {
      continue;
    }
    std::size_t GlobalVarPos = GlobalPosIt->second;
    std::size_t GlobalValueIndex = GlobalIndices[GlobalVarPos];
    const std::vector<int> &LocalValues = Local.ExplicitValues[LocalVarPos];
    std::size_t LocalValueIndex = LocalValues.size(); // fresh by default
    if (GlobalValueIndex < Global.ExplicitValues[GlobalVarPos].size()) {
      int Value = Global.ExplicitValues[GlobalVarPos][GlobalValueIndex];
      auto It = std::lower_bound(LocalValues.begin(), LocalValues.end(), Value);
      if (It != LocalValues.end() && *It == Value) {
        LocalValueIndex = static_cast<std::size_t>(It - LocalValues.begin());
      }
    }
    LocalEnv += static_cast<std::uint64_t>(LocalValueIndex) *
                Local.Stride[LocalVarPos];
  }
  return static_cast<std::uint32_t>(LocalEnv);
}

std::map<VarId, std::optional<int>> initialIndicatorsFor(
    const EnvSpace &Global, const std::vector<std::size_t> &Indices) {
  std::map<VarId, std::optional<int>> Result;
  for (std::size_t I = 0; I < Global.Vars.size(); ++I) {
    std::size_t ValueIndex = Indices[I];
    if (ValueIndex < Global.ExplicitValues[I].size()) {
      Result[Global.Vars[I]] = Global.ExplicitValues[I][ValueIndex];
    } else {
      Result[Global.Vars[I]] = std::nullopt;
    }
  }
  return Result;
}

Counterexample buildWitness(const std::vector<SearchNode> &Nodes,
                            std::size_t MismatchNode,
                            const MismatchInfo &Mismatch) {
  std::vector<std::size_t> Chain;
  int Current = static_cast<int>(MismatchNode);
  while (Current >= 0) {
    Chain.push_back(static_cast<std::size_t>(Current));
    Current = Nodes[static_cast<std::size_t>(Current)].Parent;
  }
  std::reverse(Chain.begin(), Chain.end());

  Counterexample Witness;
  Witness.InitialIndicators = Nodes[Chain.front()].InitialIndicators;
  for (std::size_t I = 1; I < Chain.size(); ++I) {
    const SearchNode &Child = Nodes[Chain[I]];
    CounterexampleStep Step;
    Step.Conditions = Child.IncomingConditions;
    Step.LhsActions.push_back(Child.IncomingAction);
    Step.RhsActions.push_back(Child.IncomingAction);
    Witness.Steps.push_back(std::move(Step));
  }
  CounterexampleStep FinalStep;
  FinalStep.Conditions = Mismatch.Conditions;
  if (Mismatch.Lhs.Kind == OutcomeKind::Action) {
    FinalStep.LhsActions.push_back(Mismatch.Lhs.Action);
  }
  if (Mismatch.Rhs.Kind == OutcomeKind::Action) {
    FinalStep.RhsActions.push_back(Mismatch.Rhs.Action);
  }
  FinalStep.Divergence = Mismatch.Explanation;
  Witness.Steps.push_back(std::move(FinalStep));
  for (const CounterexampleStep &Step : Witness.Steps) {
    Witness.LhsActionSequence.insert(Witness.LhsActionSequence.end(),
                                     Step.LhsActions.begin(),
                                     Step.LhsActions.end());
    Witness.RhsActionSequence.insert(Witness.RhsActionSequence.end(),
                                     Step.RhsActions.begin(),
                                     Step.RhsActions.end());
  }
  std::ostringstream OS;
  OS << "first divergence at step " << (Witness.Steps.size() - 1) << ": "
     << Mismatch.Explanation;
  Witness.Explanation = OS.str();
  return Witness;
}

} // namespace detail

VerifyResult verifyEquivalence(const CFAutomaton &Lhs,
                               const CFAutomaton &Rhs,
                               VerifyMode Mode) {
  VerifyResult Result;
  if (!Lhs.valid() || !Rhs.valid()) {
    Result.Error = "invalid CF-GKAT automaton";
    return Result;
  }
  const detail::AutomatonData &LhsData = *Lhs.Data;
  const detail::AutomatonData &RhsData = *Rhs.Data;

  std::map<VarId, std::set<int>> MergedValues;
  for (std::size_t I = 0; I < LhsData.Env.Vars.size(); ++I) {
    auto &Set = MergedValues[LhsData.Env.Vars[I]];
    const auto &Values = LhsData.Env.ExplicitValues[I];
    Set.insert(Values.begin(), Values.end());
  }
  for (std::size_t I = 0; I < RhsData.Env.Vars.size(); ++I) {
    auto &Set = MergedValues[RhsData.Env.Vars[I]];
    const auto &Values = RhsData.Env.ExplicitValues[I];
    Set.insert(Values.begin(), Values.end());
  }
  detail::EnvSpace GlobalEnv;
  if (!GlobalEnv.build(MergedValues, Result.Error)) {
    return Result;
  }

  std::set<CondId> AllConds = LhsData.CondIds;
  AllConds.insert(RhsData.CondIds.begin(), RhsData.CondIds.end());
  std::set<SwitchId> AllSwitches = LhsData.SwitchIds;
  AllSwitches.insert(RhsData.SwitchIds.begin(), RhsData.SwitchIds.end());

  detail::LoweredSide LhsSide(LhsData);
  detail::LoweredSide RhsSide(RhsData);
  detail::UnionFind Uf;
  std::vector<int> LhsDsuIds;
  std::vector<int> RhsDsuIds;

  auto ensureDsuId = [&Uf](std::vector<int> &Ids, std::size_t StateId) -> int {
    if (Ids.size() <= StateId) {
      Ids.resize(StateId + 1, -1);
    }
    if (Ids[StateId] < 0) {
      Ids[StateId] = Uf.add();
    }
    return Ids[StateId];
  };
  auto findLhs = [&](std::uint32_t State) -> int {
    return Uf.find(ensureDsuId(LhsDsuIds, State));
  };
  auto findRhs = [&](std::uint32_t State) -> int {
    return Uf.find(ensureDsuId(RhsDsuIds, State));
  };
  auto unitePair = [&](std::uint32_t LhsState,
                       std::uint32_t RhsState) -> bool {
    return Uf.unite(ensureDsuId(LhsDsuIds, LhsState),
                    ensureDsuId(RhsDsuIds, RhsState));
  };

  std::vector<detail::SearchNode> Nodes;
  std::queue<std::size_t> Queue;
  std::map<std::pair<std::uint32_t, std::uint32_t>, std::size_t> VisitedPairs;

  for (std::uint64_t GlobalIndex = 0; GlobalIndex < GlobalEnv.Count;
       ++GlobalIndex) {
    std::vector<std::size_t> Indices =
        GlobalEnv.decode(GlobalIndex);
    std::uint32_t LhsEnv =
        detail::projectEnv(LhsData.Env, GlobalEnv, Indices);
    std::uint32_t RhsEnv =
        detail::projectEnv(RhsData.Env, GlobalEnv, Indices);
    std::uint32_t LhsStart = LhsSide.startState(LhsEnv);
    std::uint32_t RhsStart = RhsSide.startState(RhsEnv);
    if (!LhsSide.Factory.Ok) {
      Result.Error = LhsSide.Factory.Error;
      return Result;
    }
    if (!RhsSide.Factory.Ok) {
      Result.Error = RhsSide.Factory.Error;
      return Result;
    }
    std::pair<std::uint32_t, std::uint32_t> Key(LhsStart, RhsStart);
    if (VisitedPairs.find(Key) != VisitedPairs.end()) {
      continue;
    }
    if (findLhs(LhsStart) == findRhs(RhsStart)) {
      continue;
    }
    unitePair(LhsStart, RhsStart);
    detail::SearchNode Source;
    Source.LhsState = LhsStart;
    Source.RhsState = RhsStart;
    Source.Parent = -1;
    Source.Depth = 0;
    Source.InitialIndicators =
        detail::initialIndicatorsFor(GlobalEnv, Indices);
    VisitedPairs.emplace(Key, Nodes.size());
    Queue.push(Nodes.size());
    Nodes.push_back(std::move(Source));
  }

  while (!Queue.empty()) {
    std::size_t NodeIndex = Queue.front();
    Queue.pop();
    const std::uint32_t CurrentLhsState = Nodes[NodeIndex].LhsState;
    const std::uint32_t CurrentRhsState = Nodes[NodeIndex].RhsState;
    const int CurrentDepth = Nodes[NodeIndex].Depth;
    const std::map<VarId, std::optional<int>> CurrentInitialIndicators =
        Nodes[NodeIndex].InitialIndicators;
    detail::TreePtr LhsTree = LhsSide.transition(CurrentLhsState);
    if (!LhsSide.Factory.Ok) {
      Result.Error = LhsSide.Factory.Error;
      return Result;
    }
    detail::TreePtr RhsTree = RhsSide.transition(CurrentRhsState);
    if (!RhsSide.Factory.Ok) {
      Result.Error = RhsSide.Factory.Error;
      return Result;
    }
    detail::PairComparison Comparison;
    detail::compareTrees(LhsSide, RhsSide, LhsTree, RhsTree,
                         detail::Assignment{}, AllConds, AllSwitches,
                         Mode,
                         Comparison);
    if (!Comparison.Ok) {
      Result.Error = Comparison.Error;
      return Result;
    }
    if (Comparison.HasMismatch) {
      Result.Equivalent = false;
      Result.Error.clear();
      Result.Witness = detail::buildWitness(Nodes, NodeIndex,
                                            Comparison.Mismatch);
      return Result;
    }
    for (const auto &Edge : Comparison.Next) {
      std::uint32_t NextLhs = Edge.first.first;
      std::uint32_t NextRhs = Edge.first.second;
      if (findLhs(NextLhs) == findRhs(NextRhs)) {
        continue;
      }
      std::pair<std::uint32_t, std::uint32_t> PairKey(NextLhs, NextRhs);
      if (VisitedPairs.find(PairKey) != VisitedPairs.end()) {
        continue;
      }
      unitePair(NextLhs, NextRhs);
      detail::SearchNode Child;
      Child.LhsState = NextLhs;
      Child.RhsState = NextRhs;
      Child.Parent = static_cast<int>(NodeIndex);
      Child.Depth = CurrentDepth + 1;
      Child.IncomingConditions = Edge.second.Conditions;
      Child.IncomingAction = Edge.second.Action;
      Child.InitialIndicators = CurrentInitialIndicators;
      if (Nodes.size() >= detail::MaxBfsPairs) {
        Result.Error =
            "complexity limit exceeded: too many product-state pairs";
        return Result;
      }
      std::size_t ChildIndex = Nodes.size();
      VisitedPairs.emplace(PairKey, ChildIndex);
      Nodes.push_back(std::move(Child));
      Queue.push(ChildIndex);
    }
  }

  Result.Equivalent = true;
  Result.Error.clear();
  Result.Witness.reset();
  return Result;
}

VerifyResult verifyExprs(const CFExpr &Lhs, const CFExpr &Rhs,
                         VerifyMode Mode) {
  std::string LhsError;
  CFAutomaton LhsAut = buildAutomaton(Lhs, &LhsError);
  if (!LhsAut.valid()) {
    VerifyResult Result;
    Result.Error = LhsError.empty() ? "failed to compile lhs" : LhsError;
    return Result;
  }
  std::string RhsError;
  CFAutomaton RhsAut = buildAutomaton(Rhs, &RhsError);
  if (!RhsAut.valid()) {
    VerifyResult Result;
    Result.Error = RhsError.empty() ? "failed to compile rhs" : RhsError;
    return Result;
  }
  return verifyEquivalence(LhsAut, RhsAut, Mode);
}

// ---------------------------------------------------------------------------
// StructuredCFG subgraph construction
// ---------------------------------------------------------------------------

CFExpr buildFromStructuredCFG(
    const StructuredCFG &Cfg, BlockId Entry, std::optional<BlockId> Exit,
    const std::set<BlockId> &RegionBlocks,
    const std::map<BlockId, ActionId> &BlockActions, std::string *Error) {
  if (Error) {
    Error->clear();
  }
  auto fail = [Error](const std::string &Message) -> CFExpr {
    if (Error) {
      *Error = Message;
    }
    return CFExpr::Goto(std::numeric_limits<LabelId>::max());
  };
  if (Exit.has_value() && Entry == *Exit) {
    return CFExpr::Empty();
  }
  if (Cfg.getBlock(Entry) == nullptr) {
    return fail("missing entry block " + std::to_string(Entry));
  }
  if (RegionBlocks.find(Entry) == RegionBlocks.end()) {
    return fail("entry block " + std::to_string(Entry) +
                " is not in region");
  }

  std::vector<BlockId> Emitted;
  Emitted.push_back(Entry);
  for (const CFGBlock &Block : Cfg.blocks()) {
    if (Block.Id == Entry) {
      continue;
    }
    if (Exit.has_value() && Block.Id == *Exit) {
      continue;
    }
    if (RegionBlocks.find(Block.Id) != RegionBlocks.end()) {
      Emitted.push_back(Block.Id);
    }
  }

  std::map<BlockId, LabelId> Labels;
  LabelId NextLabel = 0;
  for (BlockId Id : Emitted) {
    Labels[Id] = NextLabel++;
  }
  LabelId AcceptLabel = NextLabel++;

  std::string LocalError;
  auto setError = [&LocalError](const std::string &Message) {
    if (LocalError.empty()) {
      LocalError = Message;
    }
  };
  auto controlFor = [&Labels, &Exit, AcceptLabel, &setError](
                        BlockId Source, BlockId Target) -> CFExpr {
    if (Exit.has_value() && Target == *Exit) {
      return CFExpr::Goto(AcceptLabel);
    }
    auto It = Labels.find(Target);
    if (It != Labels.end()) {
      return CFExpr::Goto(It->second);
    }
    setError("block " + std::to_string(Source) + " has an edge to block " +
             std::to_string(Target) +
             " outside region and not exit");
    return CFExpr::Empty();
  };
  auto condIdOf = [](const CFGBlock &Block) -> CondId {
    return Block.Condition.isValid()
               ? static_cast<CondId>(Block.Condition.Id)
               : static_cast<CondId>(Block.Id);
  };
  auto switchIdOf = [](const CFGBlock &Block) -> SwitchId {
    return Block.Condition.isValid()
               ? static_cast<SwitchId>(Block.Condition.Id)
               : static_cast<SwitchId>(Block.Id);
  };
  auto actionIdOf = [&BlockActions](BlockId Id) -> ActionId {
    auto It = BlockActions.find(Id);
    if (It != BlockActions.end()) {
      return It->second;
    }
    return static_cast<ActionId>(Id);
  };

  std::vector<CFExpr> Parts;
  Parts.reserve(Emitted.size() + 1);
  for (BlockId Id : Emitted) {
    const CFGBlock *BlockPtr = Cfg.getBlock(Id);
    if (BlockPtr == nullptr) {
      return fail("region block " + std::to_string(Id) + " does not exist");
    }
    const CFGBlock &Block = *BlockPtr;
    const CFGBlock *BodyPtr = Cfg.getBodyBlock(Id);
    if (BodyPtr == nullptr) {
      BodyPtr = BlockPtr;
    }
    const CFGBlock &BodyBlock = *BodyPtr;
    CFExpr Terminator;
    switch (Block.Terminator) {
    case TerminatorKind::Fallthrough:
      if (Block.Successors.empty()) {
        setError("fallthrough block " + std::to_string(Id) +
                 " has no successor");
        break;
      }
      Terminator = controlFor(Id, Block.Successors[0]);
      break;
    case TerminatorKind::Branch: {
      if (Block.Successors.empty()) {
        setError("branch block " + std::to_string(Id) +
                 " has no then successor");
        break;
      }
      CFExpr ThenBranch = controlFor(Id, Block.Successors[0]);
      if (!LocalError.empty()) {
        break;
      }
      if (Block.Successors.size() < 2) {
        setError("branch block " + std::to_string(Id) +
                 " has no else successor");
        break;
      }
      CFExpr ElseBranch = controlFor(Id, Block.Successors[1]);
      if (!LocalError.empty()) {
        break;
      }
      Terminator = CFExpr::If(BoolExpr::Cond(condIdOf(BodyBlock)),
                              ThenBranch, ElseBranch);
      break;
    }
    case TerminatorKind::Switch: {
      if (Block.Successors.empty()) {
        setError("switch block " + std::to_string(Id) +
                 " has no default successor");
        break;
      }
      CFExpr DefaultBranch = controlFor(Id, Block.Successors[0]);
      if (!LocalError.empty()) {
        break;
      }
      if (BodyBlock.Cases.size() != Block.Cases.size()) {
        setError("switch block " + std::to_string(Id) +
                 " body case metadata does not match block cases");
        break;
      }
      std::vector<std::pair<CaseKey, CFExpr>> Cases;
      Cases.reserve(Block.Cases.size());
      std::set<CaseKey> SeenKeys;
      for (std::size_t I = 0; I < Block.Cases.size(); ++I) {
        const SwitchCase &Case = Block.Cases[I];
        const SwitchCase &MetaCase = BodyBlock.Cases[I];
        std::optional<std::int64_t> CaseValue = MetaCase.CaseValue;
        if (!CaseValue.has_value()) {
          CaseValue = Case.CaseValue;
        }
        CaseKey Key = static_cast<CaseKey>(I);
        if (CaseValue.has_value()) {
          Key = *CaseValue;
        } else if (MetaCase.Value.isValid()) {
          const std::uint64_t Raw =
              static_cast<std::uint64_t>(MetaCase.Value.Id);
          if (Raw <= static_cast<std::uint64_t>(
                         std::numeric_limits<CaseKey>::max())) {
            Key = static_cast<CaseKey>(Raw);
          }
        } else if (Case.Value.isValid()) {
          const std::uint64_t Raw = static_cast<std::uint64_t>(Case.Value.Id);
          if (Raw <= static_cast<std::uint64_t>(
                         std::numeric_limits<CaseKey>::max())) {
            Key = static_cast<CaseKey>(Raw);
          }
        }
        if (!SeenKeys.insert(Key).second) {
          setError("duplicate switch case key " + std::to_string(Key) +
                   " in block " + std::to_string(Id));
          break;
        }
        CFExpr Arm = controlFor(Id, Case.Target);
        if (!LocalError.empty()) {
          break;
        }
        Cases.emplace_back(Key, std::move(Arm));
      }
      if (!LocalError.empty()) {
        break;
      }
      Terminator = CFExpr::Switch(switchIdOf(BodyBlock), Cases,
                                  DefaultBranch);
      break;
    }
    case TerminatorKind::Return:
      Terminator = CFExpr::Return();
      break;
    case TerminatorKind::Unreachable:
      Terminator = CFExpr::Unreachable();
      break;
    }
    if (!LocalError.empty()) {
      return fail(LocalError);
    }
    CFExpr Body =
        BodyBlock.Statements.empty()
            ? Terminator
            : CFExpr::Seq(CFExpr::Action(actionIdOf(Id)), Terminator);
    Parts.push_back(
        CFExpr::Seq(CFExpr::Label(Labels[Id]), std::move(Body)));
  }
  Parts.push_back(CFExpr::Label(AcceptLabel));
  return CFExpr::Seq(std::move(Parts));
}

namespace {

constexpr std::size_t MaxStructuredTreeDepth = 1024;
constexpr std::size_t MaxStructuredTreeTraversalVisits = 200000;

CFExpr invalidStructuredTreeExpr() {
  return CFExpr::Goto(std::numeric_limits<LabelId>::max());
}

// Returns the child node ids in renderer traversal order for the semantic tree
// slots that buildFromStructuredTree actually translates.  Sequence keeps its
// Children order; If prefers Then/Else over the legacy Children list; loops
// prefer Body over Children; Switch prefers StructuredCases/Default over the
// fallback Cases/DefaultTarget slots, and only falls back to Children when no
// switch metadata exists at all.  Legacy Children-only Switch nodes are
// rejected explicitly because their control-flow semantics are unverifiable.
bool collectStructuredTreeChildren(const StructuredNode &Node,
                                   std::vector<NodeId> &Out,
                                   std::string &Error) {
  Out.clear();
  switch (Node.Kind) {
  case StructuredNodeKind::Sequence:
    Out = Node.Children;
    return true;
  case StructuredNodeKind::BasicBlock:
  case StructuredNodeKind::Label:
  case StructuredNodeKind::Goto:
  case StructuredNodeKind::Break:
  case StructuredNodeKind::Continue:
  case StructuredNodeKind::Return:
  case StructuredNodeKind::Unreachable:
  case StructuredNodeKind::SetIndicator:
    return true;
  case StructuredNodeKind::If:
    if (Node.Then != InvalidNodeId || Node.Else != InvalidNodeId) {
      if (Node.Then != InvalidNodeId) {
        Out.push_back(Node.Then);
      }
      if (Node.Else != InvalidNodeId) {
        Out.push_back(Node.Else);
      }
    } else {
      Out = Node.Children;
    }
    return true;
  case StructuredNodeKind::While:
  case StructuredNodeKind::DoWhile:
  case StructuredNodeKind::InfiniteLoop:
    if (Node.Body != InvalidNodeId) {
      Out.push_back(Node.Body);
    } else {
      Out = Node.Children;
    }
    return true;
  case StructuredNodeKind::Switch:
    if (!Node.StructuredCases.empty() || Node.Default != InvalidNodeId) {
      for (const StructuredSwitchCase &Case : Node.StructuredCases) {
        if (Case.Body == InvalidNodeId) {
          Error = "switch node has structured case with missing body node";
          return false;
        }
        Out.push_back(Case.Body);
      }
      if (Node.Default != InvalidNodeId) {
        Out.push_back(Node.Default);
      }
      return true;
    }
    if (!Node.Cases.empty() || Node.DefaultTarget != InvalidBlockId) {
      // Fallback switch nodes lower their Cases/DefaultTarget into explicit
      // gotos; their legacy Children list is not rendered separately.
      return true;
    }
    Error = "switch node is missing structured cases, cases, and default";
    return false;
  }
  Error = "unknown structured node kind";
  return false;
}

enum class StructuredBreakScope { None, Loop, Switch };

struct StructuredControlContext {
  bool InLoop = false;
  StructuredBreakScope BreakScope = StructuredBreakScope::None;
  LabelId SwitchExit = 0;
  BlockId LoopBreakTarget = InvalidBlockId;
};

class StructuredTreeBuilder {
public:
  StructuredTreeBuilder(const StructuredTree &Tree, const StructuredCFG &Cfg,
                        const std::map<BlockId, ActionId> &BlockActions,
                        const std::map<PayloadId, CondId> &CondIds,
                        const std::map<PayloadId, SwitchId> &SwitchIds,
                        const std::map<PayloadId, CaseKey> &CaseKeys,
                        const std::map<PayloadId, PayloadId> &PayloadClass)
      : Tree(Tree), Cfg(Cfg), BlockActions(BlockActions), CondIds(CondIds),
        SwitchIds(SwitchIds), CaseKeys(CaseKeys), PayloadClass(PayloadClass) {}

  bool build(CFExpr &Out) {
    if (!Ok) {
      return false;
    }
    const NodeId Root = Tree.root();
    if (Root == InvalidNodeId || Tree.getNode(Root) == nullptr) {
      fail("missing structure tree root");
      return false;
    }

    ExplicitLabelBlocks.clear();
    GotoTargets.clear();
    PassState.assign(Tree.nodes().size(), 0);
    PassVisits = 0;
    if (!scanForLabels(Root, 0, StructuredControlContext{})) {
      return false;
    }

    std::set<BlockId> AllLabelBlocks = ExplicitLabelBlocks;
    AllLabelBlocks.insert(GotoTargets.begin(), GotoTargets.end());
    if (static_cast<std::uint64_t>(AllLabelBlocks.size()) >
        static_cast<std::uint64_t>(std::numeric_limits<LabelId>::max())) {
      fail("complexity limit exceeded: label id space exhausted");
      return false;
    }
    std::uint64_t NextBlockLabel = 0;
    for (BlockId Block : AllLabelBlocks) {
      BlockLabels[Block] = static_cast<LabelId>(NextBlockLabel++);
    }
    NextFreshLabel = static_cast<LabelId>(AllLabelBlocks.size());

    PlacedLabelBlocks.clear();
    ImplicitLabelAtNode.clear();
    PassState.assign(Tree.nodes().size(), 0);
    PassVisits = 0;
    if (!placeImplicitLabels(Root, 0)) {
      return false;
    }
    for (BlockId Target : GotoTargets) {
      if (ExplicitLabelBlocks.count(Target) != 0) {
        continue;
      }
      if (PlacedLabelBlocks.count(Target) == 0) {
        fail("undefined goto target block " + std::to_string(Target) +
             ": no explicit label or matching control node");
        return false;
      }
    }

    Active.assign(Tree.nodes().size(), 0);
    TranslationVisits = 0;
    EmittedLabels.clear();
    ExplicitEmittedBlocks.clear();
    Context = StructuredControlContext{};
    CFExpr RootExpr = translate(Root, 0);
    if (!Ok) {
      return false;
    }
    for (BlockId Target : GotoTargets) {
      auto It = BlockLabels.find(Target);
      if (It == BlockLabels.end() ||
          EmittedLabels.count(It->second) == 0) {
        fail("undefined goto target block " + std::to_string(Target));
        return false;
      }
    }
    Out = std::move(RootExpr);
    return true;
  }

  std::string Error;

private:
  const StructuredTree &Tree;
  const StructuredCFG &Cfg;
  const std::map<BlockId, ActionId> &BlockActions;
  const std::map<PayloadId, CondId> &CondIds;
  const std::map<PayloadId, SwitchId> &SwitchIds;
  const std::map<PayloadId, CaseKey> &CaseKeys;
  const std::map<PayloadId, PayloadId> &PayloadClass;

  bool Ok = true;
  std::vector<char> PassState;
  std::size_t PassVisits = 0;
  std::vector<char> Active;
  std::size_t TranslationVisits = 0;

  std::set<BlockId> ExplicitLabelBlocks;
  std::set<BlockId> GotoTargets;
  std::map<BlockId, LabelId> BlockLabels;
  std::map<NodeId, LabelId> ImplicitLabelAtNode;
  std::set<BlockId> PlacedLabelBlocks;
  LabelId NextFreshLabel = 0;
  std::set<LabelId> EmittedLabels;
  std::set<BlockId> ExplicitEmittedBlocks;
  StructuredControlContext Context;

  bool fail(const std::string &Message) {
    if (Ok) {
      Ok = false;
      Error = Message;
    }
    return false;
  }

  bool switchUsesFallbackGotos(const StructuredNode &Node) const {
    return Node.Kind == StructuredNodeKind::Switch &&
           Node.StructuredCases.empty() && Node.Default == InvalidNodeId &&
           (!Node.Cases.empty() || Node.DefaultTarget != InvalidBlockId);
  }

  BlockId fallbackSwitchDefaultTarget(const StructuredNode &Node) const {
    if (Node.DefaultTarget != InvalidBlockId) {
      return Node.DefaultTarget;
    }
    if (Node.Block == InvalidBlockId) {
      return InvalidBlockId;
    }
    const CFGBlock *Block = Cfg.getBlock(Node.Block);
    if (Block != nullptr && !Block->Successors.empty()) {
      return Block->Successors.front();
    }
    return InvalidBlockId;
  }

  bool scanForLabels(NodeId Id, unsigned Depth,
                     StructuredControlContext Ctx) {
    if (!Ok) {
      return false;
    }
    if (Depth > MaxStructuredTreeDepth) {
      return fail("complexity limit exceeded: structure tree nesting too "
                  "deep");
    }
    if (++PassVisits > MaxStructuredTreeTraversalVisits) {
      return fail("complexity limit exceeded: structure tree traversal "
                  "expanded too many nodes");
    }
    if (Id == InvalidNodeId) {
      return fail("missing structure tree node (invalid node id)");
    }
    const StructuredNode *Node = Tree.getNode(Id);
    if (Node == nullptr) {
      return fail("missing structure tree node " + std::to_string(Id));
    }
    if (PassState[Id] == 1) {
      return fail("cycle detected in structure tree at node " +
                  std::to_string(Id));
    }
    PassState[Id] = 1;

    switch (Node->Kind) {
    case StructuredNodeKind::Label:
      if (Node->Block == InvalidBlockId) {
        return fail("label node has invalid block id");
      }
      ExplicitLabelBlocks.insert(Node->Block);
      break;
    case StructuredNodeKind::Goto:
      if (Node->Target == InvalidBlockId) {
        return fail("goto node has invalid target block");
      }
      GotoTargets.insert(Node->Target);
      break;
    case StructuredNodeKind::BasicBlock:
      if (Node->Block == InvalidBlockId) {
        return fail("basic block node has invalid block id");
      }
      break;
    case StructuredNodeKind::If:
      if (Node->Then == InvalidNodeId && Node->Else == InvalidNodeId &&
          Node->Children.empty()) {
        if (Node->TrueTarget == InvalidBlockId &&
            Node->FalseTarget == InvalidBlockId) {
          return fail("if node is missing then/else/children and true/false "
                      "targets");
        }
        if (Node->TrueTarget != InvalidBlockId) {
          GotoTargets.insert(Node->TrueTarget);
        }
        if (Node->FalseTarget != InvalidBlockId) {
          GotoTargets.insert(Node->FalseTarget);
        }
      }
      break;
    case StructuredNodeKind::Switch:
      if (switchUsesFallbackGotos(*Node)) {
        BlockId DefaultTarget = fallbackSwitchDefaultTarget(*Node);
        if (DefaultTarget != InvalidBlockId) {
          GotoTargets.insert(DefaultTarget);
        }
        for (const SwitchCase &Case : Node->Cases) {
          if (Case.Target == InvalidBlockId) {
            return fail("switch node has case with invalid target block");
          }
          GotoTargets.insert(Case.Target);
        }
      }
      break;
    case StructuredNodeKind::Break:
      // StructuringDriver emits a normal break only when Target is unset or
      // equals the enclosing loop's BreakTarget; a distinct target renders as
      // a targeted goto (Phoenix uses this for private loop exits).
      if (Ctx.BreakScope == StructuredBreakScope::Loop &&
          Node->Target != InvalidBlockId &&
          Ctx.LoopBreakTarget != InvalidBlockId &&
          Node->Target != Ctx.LoopBreakTarget) {
        GotoTargets.insert(Node->Target);
      }
      if (Ctx.BreakScope == StructuredBreakScope::None &&
          Node->Target != InvalidBlockId) {
        // Match StructuringDriver: an out-of-loop/switch break with a target
        // renders as a targeted goto.
        GotoTargets.insert(Node->Target);
      }
      break;
    case StructuredNodeKind::Continue:
      if (!Ctx.InLoop && Node->Target != InvalidBlockId) {
        GotoTargets.insert(Node->Target);
      }
      break;
    default:
      break;
    }

    std::vector<NodeId> Children;
    std::string ChildError;
    if (!collectStructuredTreeChildren(*Node, Children, ChildError)) {
      return fail(ChildError);
    }
    StructuredControlContext ChildCtx = Ctx;
    if (Node->Kind == StructuredNodeKind::While ||
        Node->Kind == StructuredNodeKind::DoWhile ||
        Node->Kind == StructuredNodeKind::InfiniteLoop) {
      ChildCtx.InLoop = true;
      ChildCtx.BreakScope = StructuredBreakScope::Loop;
      ChildCtx.SwitchExit = 0;
      ChildCtx.LoopBreakTarget = Node->BreakTarget;
    } else if (Node->Kind == StructuredNodeKind::Switch) {
      ChildCtx.BreakScope = StructuredBreakScope::Switch;
    }
    for (NodeId Child : Children) {
      if (!scanForLabels(Child, Depth + 1, ChildCtx)) {
        return false;
      }
    }
    PassState[Id] = 0;
    return true;
  }

  bool placeImplicitLabels(NodeId Id, unsigned Depth) {
    if (!Ok) {
      return false;
    }
    if (Depth > MaxStructuredTreeDepth) {
      return fail("complexity limit exceeded: structure tree nesting too "
                  "deep");
    }
    if (++PassVisits > MaxStructuredTreeTraversalVisits) {
      return fail("complexity limit exceeded: structure tree traversal "
                  "expanded too many nodes");
    }
    if (Id == InvalidNodeId) {
      return fail("missing structure tree node (invalid node id)");
    }
    const StructuredNode *Node = Tree.getNode(Id);
    if (Node == nullptr) {
      return fail("missing structure tree node " + std::to_string(Id));
    }
    if (PassState[Id] == 1) {
      return fail("cycle detected in structure tree at node " +
                  std::to_string(Id));
    }
    PassState[Id] = 1;

    auto TryPlace = [&]() {
      if (Node->Block == InvalidBlockId ||
          ExplicitLabelBlocks.count(Node->Block) != 0 ||
          GotoTargets.count(Node->Block) == 0 ||
          PlacedLabelBlocks.count(Node->Block) != 0) {
        return;
      }
      auto It = BlockLabels.find(Node->Block);
      if (It != BlockLabels.end()) {
        ImplicitLabelAtNode[Id] = It->second;
        PlacedLabelBlocks.insert(Node->Block);
      }
    };

    switch (Node->Kind) {
    case StructuredNodeKind::BasicBlock:
    case StructuredNodeKind::If:
    case StructuredNodeKind::Switch:
    case StructuredNodeKind::While:
    case StructuredNodeKind::InfiniteLoop:
      TryPlace();
      break;
    default:
      break;
    }

    std::vector<NodeId> Children;
    std::string ChildError;
    if (!collectStructuredTreeChildren(*Node, Children, ChildError)) {
      return fail(ChildError);
    }
    for (NodeId Child : Children) {
      if (!placeImplicitLabels(Child, Depth + 1)) {
        return false;
      }
    }

    if (Node->Kind == StructuredNodeKind::DoWhile) {
      TryPlace();
    }
    PassState[Id] = 0;
    return true;
  }

  bool allocateFreshLabel(LabelId &Out) {
    if (!Ok) {
      return false;
    }
    if (NextFreshLabel == std::numeric_limits<LabelId>::max()) {
      fail("complexity limit exceeded: label id space exhausted");
      return false;
    }
    Out = NextFreshLabel++;
    return true;
  }

  void maybeApplyImplicitPrefix(NodeId Id, CFExpr &Expr) {
    if (!Ok) {
      return;
    }
    auto It = ImplicitLabelAtNode.find(Id);
    if (It == ImplicitLabelAtNode.end()) {
      return;
    }
    if (!EmittedLabels.insert(It->second).second) {
      return;
    }
    Expr = CFExpr::Seq(CFExpr::Label(It->second), std::move(Expr));
  }

  bool resolveConditionPayload(const StructuredNode &Node, const char *NodeName,
                               PayloadRef &Out) {
    if (!Node.Condition.isValid()) {
      fail(std::string(NodeName) + " node is missing condition payload");
      return false;
    }
    Out = Node.Condition;
    return true;
  }

  bool translateStructuredCondition(const StructuredCondition &Condition,
                                    const char *NodeName, BoolExpr &Out) {
    switch (Condition.NodeKind) {
    case StructuredCondition::Kind::Leaf: {
      if (!Condition.Payload.isValid()) {
        fail(std::string(NodeName) +
             " condition tree leaf has invalid payload");
        return false;
      }
      auto It = CondIds.find(Condition.Payload.Id);
      if (It == CondIds.end()) {
        fail(std::string(NodeName) +
             " condition tree payload is not in the known condition map");
        return false;
      }
      CondId Id = It->second;
      BoolExpr Base = BoolExpr::Cond(Id);
      Out = Condition.Negated ? BoolExpr::Not(Base) : Base;
      return true;
    }
    case StructuredCondition::Kind::IndicatorEq: {
      BoolExpr Base =
          BoolExpr::IndicatorEq(Condition.IndicatorVar, Condition.IndicatorValue);
      Out = Condition.Negated ? BoolExpr::Not(Base) : Base;
      return true;
    }
    case StructuredCondition::Kind::Not: {
      if (Condition.Left == nullptr) {
        fail(std::string(NodeName) + " condition tree negation is missing operand");
        return false;
      }
      BoolExpr Inner;
      if (!translateStructuredCondition(*Condition.Left, NodeName, Inner)) {
        return false;
      }
      Out = BoolExpr::Not(Inner);
      return true;
    }
    case StructuredCondition::Kind::And:
    case StructuredCondition::Kind::Or: {
      if (Condition.Left == nullptr || Condition.Right == nullptr) {
        fail(std::string(NodeName) +
             " condition tree binary operator is missing operand");
        return false;
      }
      BoolExpr Lhs;
      BoolExpr Rhs;
      if (!translateStructuredCondition(*Condition.Left, NodeName, Lhs) ||
          !translateStructuredCondition(*Condition.Right, NodeName, Rhs)) {
        return false;
      }
      Out = Condition.NodeKind == StructuredCondition::Kind::And
                ? BoolExpr::And(Lhs, Rhs)
                : BoolExpr::Or(Lhs, Rhs);
      return true;
    }
    }
    fail(std::string(NodeName) + " condition tree has unknown node kind");
    return false;
  }

  bool resolveBooleanCondition(const StructuredNode &Node,
                               const char *NodeName, BoolExpr &Out) {
    BoolExpr Base;
    if (Node.ConditionTree != nullptr) {
      if (!translateStructuredCondition(*Node.ConditionTree, NodeName, Base)) {
        return false;
      }
    } else {
      PayloadRef Ref;
      if (!resolveConditionPayload(Node, NodeName, Ref)) {
        return false;
      }
      auto It = CondIds.find(Ref.Id);
      if (It == CondIds.end()) {
        fail(std::string(NodeName) +
             " node condition payload is not in the known condition map");
        return false;
      }
      CondId Id = It->second;
      Base = BoolExpr::Cond(Id);
    }
    Out = Node.ConditionNegated ? BoolExpr::Not(Base) : Base;
    return true;
  }

  bool resolveSwitchConditionId(const StructuredNode &Node, SwitchId &Out) {
    if (!Node.Condition.isValid()) {
      fail("switch node is missing condition payload");
      return false;
    }
    Out = static_cast<SwitchId>(Node.Condition.Id);
    auto It = SwitchIds.find(Node.Condition.Id);
    if (It != SwitchIds.end()) {
      Out = It->second;
    }
    return true;
  }

  CaseKey payloadCaseFallbackKey(PayloadRef Ref, std::size_t Ordinal,
                                 bool &Matched) const {
    Matched = false;
    if (!Ref.isValid()) {
      return 0;
    }
    Matched = true;
    auto It = CaseKeys.find(Ref.Id);
    if (It != CaseKeys.end()) {
      return It->second;
    }
    const std::uint64_t Raw = static_cast<std::uint64_t>(Ref.Id);
    if (Raw <= static_cast<std::uint64_t>(
                   std::numeric_limits<CaseKey>::max())) {
      return static_cast<CaseKey>(Raw);
    }
    return static_cast<CaseKey>(Ordinal);
  }

  bool samePayloadClass(PayloadRef Lhs, PayloadRef Rhs) const {
    if (!Lhs.isValid() || !Rhs.isValid()) {
      return false;
    }
    if (Lhs.Id == Rhs.Id) {
      return true;
    }
    auto LhsIt = PayloadClass.find(Lhs.Id);
    auto RhsIt = PayloadClass.find(Rhs.Id);
    return LhsIt != PayloadClass.end() && RhsIt != PayloadClass.end() &&
           LhsIt->second == RhsIt->second;
  }

  const SwitchCase *findSwitchCaseMeta(const std::vector<SwitchCase> &Cases,
                                       PayloadRef Value, BlockId Target,
                                       std::size_t Index,
                                       std::string &LookupError) const {
    LookupError.clear();
    if (Cases.empty()) {
      return nullptr;
    }
    const SwitchCase *ValueMatch = nullptr;
    if (Value.isValid()) {
      for (const SwitchCase &Case : Cases) {
        if (!Case.Value.isValid()) {
          continue;
        }
        if (samePayloadClass(Case.Value, Value)) {
          if (ValueMatch != nullptr) {
            LookupError =
                "ambiguous switch case value match for case index " +
                std::to_string(Index);
            return nullptr;
          }
          ValueMatch = &Case;
        }
      }
      if (ValueMatch != nullptr) {
        return ValueMatch;
      }
    }
    if (Target != InvalidBlockId) {
      const SwitchCase *Matched = nullptr;
      for (const SwitchCase &Case : Cases) {
        if (Case.Target != Target) {
          continue;
        }
        if (Matched == nullptr) {
          Matched = &Case;
        } else {
          Matched = nullptr;
          break;
        }
      }
      if (Matched != nullptr) {
        return Matched;
      }
    }
    LookupError = "cannot match switch case metadata at index " +
                  std::to_string(Index) + " (target " +
                  std::to_string(Target) +
                  ") by payload value or unique target";
    return nullptr;
  }

  CaseKey resolveCaseKey(const SwitchCase *NodeMeta,
                         const SwitchCase *BlockMeta,
                         const SwitchCase *BodyMeta, PayloadRef StructuredValue,
                         std::size_t Ordinal) const {
    if (NodeMeta != nullptr && NodeMeta->CaseValue.has_value()) {
      return *NodeMeta->CaseValue;
    }
    if (BlockMeta != nullptr && BlockMeta->CaseValue.has_value()) {
      return *BlockMeta->CaseValue;
    }
    if (BodyMeta != nullptr && BodyMeta->CaseValue.has_value()) {
      return *BodyMeta->CaseValue;
    }
    for (const SwitchCase *Meta : {BodyMeta, BlockMeta, NodeMeta}) {
      if (Meta == nullptr) {
        continue;
      }
      bool Matched = false;
      CaseKey Key = payloadCaseFallbackKey(Meta->Value, Ordinal, Matched);
      if (Matched) {
        return Key;
      }
    }
    bool Matched = false;
    CaseKey Key =
        payloadCaseFallbackKey(StructuredValue, Ordinal, Matched);
    if (Matched) {
      return Key;
    }
    return static_cast<CaseKey>(Ordinal);
  }

  CFExpr translateSequence(const std::vector<NodeId> &Children,
                           unsigned Depth) {
    std::vector<CFExpr> Parts;
    Parts.reserve(Children.size());
    for (NodeId Child : Children) {
      CFExpr Part = translate(Child, Depth + 1);
      if (!Ok) {
        return CFExpr::Empty();
      }
      if (Part.Kind != CFExpr::Kind::Empty) {
        Parts.push_back(std::move(Part));
      }
    }
    if (Parts.empty()) {
      return CFExpr::Empty();
    }
    if (Parts.size() == 1) {
      return std::move(Parts.front());
    }
    return CFExpr::Seq(std::move(Parts));
  }

  CFExpr translate(NodeId Id, unsigned Depth);

  CFExpr translateBasicBlock(const StructuredNode &Node, NodeId Id) {
    if (Node.Block == InvalidBlockId) {
      fail("basic block node has invalid block id");
      return CFExpr::Empty();
    }
    bool IsReturn = false;
    bool IsUnreachable = false;
    if (const CFGBlock *Block = Cfg.getBlock(Node.Block)) {
      if (Block->Terminator == TerminatorKind::Return) {
        IsReturn = true;
      } else if (Block->Terminator == TerminatorKind::Unreachable) {
        IsUnreachable = true;
      }
      if (!IsReturn && !IsUnreachable) {
        if (const CFGBlock *Body = Cfg.getBodyBlock(Node.Block)) {
          if (Body->Terminator == TerminatorKind::Return) {
            IsReturn = true;
          } else if (Body->Terminator == TerminatorKind::Unreachable) {
            IsUnreachable = true;
          }
        }
      }
    }
    CFExpr Result = CFExpr::Empty();
    if (!Node.Statements.empty()) {
      ActionId Action = static_cast<ActionId>(Node.Block);
      auto It = BlockActions.find(Node.Block);
      if (It != BlockActions.end()) {
        Action = It->second;
      }
      Result = CFExpr::Action(Action);
    }
    auto AppendTerminal = [&](const CFExpr &Terminal) {
      if (Result.Kind == CFExpr::Kind::Empty) {
        Result = Terminal;
      } else {
        Result = CFExpr::Seq(std::move(Result), Terminal);
      }
    };
    if (IsReturn) {
      AppendTerminal(CFExpr::Return());
    } else if (IsUnreachable) {
      AppendTerminal(CFExpr::Unreachable());
    }
    maybeApplyImplicitPrefix(Id, Result);
    return Result;
  }

  CFExpr translateSwitch(const StructuredNode &Node, NodeId Id,
                         unsigned Depth) {
    SwitchId Switch = 0;
    if (!resolveSwitchConditionId(Node, Switch)) {
      return CFExpr::Empty();
    }
    const bool Semantic =
        !Node.StructuredCases.empty() || Node.Default != InvalidNodeId;
    const bool Fallback =
        !Semantic && (!Node.Cases.empty() || Node.DefaultTarget != InvalidBlockId);
    auto LookupCaseMeta = [&](const std::vector<SwitchCase> &Cases,
                              PayloadRef Value, BlockId Target,
                              std::size_t Index,
                              const SwitchCase *&Out) -> bool {
      std::string LookupError;
      Out = findSwitchCaseMeta(Cases, Value, Target, Index, LookupError);
      if (!LookupError.empty()) {
        fail("switch case metadata lookup failed in block " +
             std::to_string(Node.Block) + ": " + LookupError);
        return false;
      }
      return true;
    };

    if (Semantic) {
      LabelId ExitLabel = 0;
      if (!allocateFreshLabel(ExitLabel)) {
        return CFExpr::Empty();
      }
      StructuredControlContext Saved = Context;
      Context.BreakScope = StructuredBreakScope::Switch;
      Context.SwitchExit = ExitLabel;

      const CFGBlock *Block = nullptr;
      const CFGBlock *BodyBlock = nullptr;
      if (Node.Block != InvalidBlockId) {
        Block = Cfg.getBlock(Node.Block);
        BodyBlock = Cfg.getBodyBlock(Node.Block);
      }
      const std::size_t Total = Node.StructuredCases.size();
      std::vector<std::pair<CaseKey, CFExpr>> Cases;
      Cases.reserve(Total);
      std::set<CaseKey> SeenKeys;
      for (std::size_t I = 0; I < Total; ++I) {
        const StructuredSwitchCase &StructuredCase = Node.StructuredCases[I];
        if (StructuredCase.Body == InvalidNodeId) {
          fail("switch node has structured case with missing body node");
          Context = Saved;
          return CFExpr::Empty();
        }
        const SwitchCase *NodeMeta = nullptr;
        if (!LookupCaseMeta(Node.Cases, StructuredCase.Value,
                            StructuredCase.Target, I, NodeMeta)) {
          Context = Saved;
          return CFExpr::Empty();
        }
        const SwitchCase *BlockMeta = nullptr;
        if (Block != nullptr &&
            !LookupCaseMeta(Block->Cases, StructuredCase.Value,
                            StructuredCase.Target, I, BlockMeta)) {
          Context = Saved;
          return CFExpr::Empty();
        }
        const SwitchCase *BodyMeta = nullptr;
        if (BodyBlock != nullptr &&
            !LookupCaseMeta(BodyBlock->Cases, StructuredCase.Value,
                            StructuredCase.Target, I, BodyMeta)) {
          Context = Saved;
          return CFExpr::Empty();
        }
        const CaseKey Key = resolveCaseKey(NodeMeta, BlockMeta, BodyMeta,
                                           StructuredCase.Value, I);
        if (!SeenKeys.insert(Key).second) {
          fail("duplicate switch case key " + std::to_string(Key) +
               " in block " + std::to_string(Node.Block));
          Context = Saved;
          return CFExpr::Empty();
        }
        CFExpr Arm = translate(StructuredCase.Body, Depth + 1);
        if (!Ok) {
          Context = Saved;
          return CFExpr::Empty();
        }
        Cases.emplace_back(Key, std::move(Arm));
      }
      CFExpr DefaultExpr = CFExpr::Empty();
      if (Node.Default != InvalidNodeId) {
        DefaultExpr = translate(Node.Default, Depth + 1);
        if (!Ok) {
          Context = Saved;
          return CFExpr::Empty();
        }
      }
      Context = Saved;
      CFExpr SwitchExpr = CFExpr::Switch(Switch, Cases, DefaultExpr);
      CFExpr Result = CFExpr::Seq(std::move(SwitchExpr),
                                  CFExpr::Label(ExitLabel));
      maybeApplyImplicitPrefix(Id, Result);
      return Result;
    }

    if (Fallback) {
      LabelId ExitLabel = 0;
      if (!allocateFreshLabel(ExitLabel)) {
        return CFExpr::Empty();
      }
      const CFGBlock *Block = nullptr;
      const CFGBlock *BodyBlock = nullptr;
      if (Node.Block != InvalidBlockId) {
        Block = Cfg.getBlock(Node.Block);
        BodyBlock = Cfg.getBodyBlock(Node.Block);
      }
      const std::size_t Total = Node.Cases.size();
      std::vector<std::pair<CaseKey, CFExpr>> Cases;
      Cases.reserve(Total);
      std::set<CaseKey> SeenKeys;
      for (std::size_t I = 0; I < Total; ++I) {
        const SwitchCase &Case = Node.Cases[I];
        if (Case.Target == InvalidBlockId) {
          fail("switch node has case with invalid target block");
          return CFExpr::Empty();
        }
        const SwitchCase *BlockMeta = nullptr;
        if (Block != nullptr &&
            !LookupCaseMeta(Block->Cases, Case.Value, Case.Target, I,
                            BlockMeta)) {
          return CFExpr::Empty();
        }
        const SwitchCase *BodyMeta = nullptr;
        if (BodyBlock != nullptr &&
            !LookupCaseMeta(BodyBlock->Cases, Case.Value, Case.Target, I,
                            BodyMeta)) {
          return CFExpr::Empty();
        }
        const CaseKey Key =
            resolveCaseKey(&Case, BlockMeta, BodyMeta, Case.Value, I);
        if (!SeenKeys.insert(Key).second) {
          fail("duplicate switch case key " + std::to_string(Key) +
               " in block " + std::to_string(Node.Block));
          return CFExpr::Empty();
        }
        auto LabelIt = BlockLabels.find(Case.Target);
        if (LabelIt == BlockLabels.end()) {
          fail("undefined goto target block " + std::to_string(Case.Target));
          return CFExpr::Empty();
        }
        Cases.emplace_back(Key, CFExpr::Goto(LabelIt->second));
      }
      BlockId DefaultTarget = fallbackSwitchDefaultTarget(Node);
      CFExpr DefaultExpr = CFExpr::Empty();
      if (DefaultTarget != InvalidBlockId) {
        auto LabelIt = BlockLabels.find(DefaultTarget);
        if (LabelIt == BlockLabels.end()) {
          fail("undefined goto target block " + std::to_string(DefaultTarget));
          return CFExpr::Empty();
        }
        DefaultExpr = CFExpr::Goto(LabelIt->second);
      }
      CFExpr SwitchExpr = CFExpr::Switch(Switch, Cases, DefaultExpr);
      CFExpr Result = CFExpr::Seq(std::move(SwitchExpr),
                                  CFExpr::Label(ExitLabel));
      maybeApplyImplicitPrefix(Id, Result);
      return Result;
    }

    fail("switch node is missing structured cases, cases, and default");
    return CFExpr::Empty();
  }

  CFExpr translateLoopBody(const StructuredNode &Node, unsigned Depth) {
    if (Node.Body != InvalidNodeId) {
      return translate(Node.Body, Depth + 1);
    }
    if (!Node.Children.empty()) {
      return translateSequence(Node.Children, Depth);
    }
    return CFExpr::Empty();
  }

  CFExpr translateNode(const StructuredNode &Node, NodeId Id,
                       unsigned Depth) {
    switch (Node.Kind) {
    case StructuredNodeKind::Sequence:
      return translateSequence(Node.Children, Depth);
    case StructuredNodeKind::BasicBlock:
      return translateBasicBlock(Node, Id);
    case StructuredNodeKind::Label: {
      if (Node.Block == InvalidBlockId) {
        fail("label node has invalid block id");
        return CFExpr::Empty();
      }
      auto It = BlockLabels.find(Node.Block);
      if (It == BlockLabels.end()) {
        fail("internal error: label block " + std::to_string(Node.Block) +
             " has no assigned label id");
        return CFExpr::Empty();
      }
      if (ExplicitEmittedBlocks.insert(Node.Block).second) {
        EmittedLabels.insert(It->second);
        return CFExpr::Label(It->second);
      }
      return CFExpr::Empty();
    }
    case StructuredNodeKind::Goto: {
      if (Node.Target == InvalidBlockId) {
        fail("goto node has invalid target block");
        return CFExpr::Empty();
      }
      auto It = BlockLabels.find(Node.Target);
      if (It == BlockLabels.end()) {
        fail("undefined goto target block " + std::to_string(Node.Target));
        return CFExpr::Empty();
      }
      return CFExpr::Goto(It->second);
    }
    case StructuredNodeKind::Break:
      if (Context.BreakScope == StructuredBreakScope::Switch) {
        return CFExpr::Goto(Context.SwitchExit);
      }
      if (Context.BreakScope == StructuredBreakScope::Loop) {
        // Match StructuringDriver: a loop break whose target differs from the
        // loop's BreakTarget is a targeted goto rather than a plain break.
        if (Node.Target != InvalidBlockId &&
            Context.LoopBreakTarget != InvalidBlockId &&
            Node.Target != Context.LoopBreakTarget) {
          auto It = BlockLabels.find(Node.Target);
          if (It == BlockLabels.end()) {
            fail("undefined goto target block " +
                 std::to_string(Node.Target));
            return CFExpr::Empty();
          }
          return CFExpr::Goto(It->second);
        }
        return CFExpr::Break();
      }
      if (Node.Target != InvalidBlockId) {
        auto It = BlockLabels.find(Node.Target);
        if (It == BlockLabels.end()) {
          fail("undefined goto target block " +
               std::to_string(Node.Target));
          return CFExpr::Empty();
        }
        return CFExpr::Goto(It->second);
      }
      fail("break outside loop or switch");
      return CFExpr::Empty();
    case StructuredNodeKind::Continue:
      if (Context.InLoop) {
        return CFExpr::Continue();
      }
      if (Node.Target != InvalidBlockId) {
        auto It = BlockLabels.find(Node.Target);
        if (It == BlockLabels.end()) {
          fail("undefined goto target block " +
               std::to_string(Node.Target));
          return CFExpr::Empty();
        }
        return CFExpr::Goto(It->second);
      }
      fail("continue outside loop");
      return CFExpr::Empty();
    case StructuredNodeKind::Return:
      return CFExpr::Return();
    case StructuredNodeKind::Unreachable:
      return CFExpr::Unreachable();
    case StructuredNodeKind::SetIndicator:
      return CFExpr::SetIndicator(Node.IndicatorVar, Node.IndicatorValue);
    case StructuredNodeKind::If: {
      BoolExpr Condition;
      if (!resolveBooleanCondition(Node, "if", Condition)) {
        return CFExpr::Empty();
      }
      CFExpr Then = CFExpr::Empty();
      CFExpr Else = CFExpr::Empty();
      if (Node.Then != InvalidNodeId || Node.Else != InvalidNodeId) {
        if (Node.Then != InvalidNodeId) {
          Then = translate(Node.Then, Depth + 1);
          if (!Ok) {
            return CFExpr::Empty();
          }
        }
        if (Node.Else != InvalidNodeId) {
          Else = translate(Node.Else, Depth + 1);
          if (!Ok) {
            return CFExpr::Empty();
          }
        }
      } else if (!Node.Children.empty()) {
        Then = translateSequence(Node.Children, Depth);
        if (!Ok) {
          return CFExpr::Empty();
        }
      } else if (Node.TrueTarget != InvalidBlockId ||
                 Node.FalseTarget != InvalidBlockId) {
        auto TranslateTarget = [&](BlockId Target, CFExpr &Out) -> bool {
          if (Target == InvalidBlockId) {
            Out = CFExpr::Empty();
            return true;
          }
          auto It = BlockLabels.find(Target);
          if (It == BlockLabels.end()) {
            fail("undefined goto target block " + std::to_string(Target));
            return false;
          }
          Out = CFExpr::Goto(It->second);
          return true;
        };
        if (!TranslateTarget(Node.TrueTarget, Then) ||
            !TranslateTarget(Node.FalseTarget, Else)) {
          return CFExpr::Empty();
        }
      } else {
        fail("if node is missing then/else/children and true/false targets");
        return CFExpr::Empty();
      }
      CFExpr Result = CFExpr::If(Condition, Then, Else);
      maybeApplyImplicitPrefix(Id, Result);
      return Result;
    }
    case StructuredNodeKind::Switch:
      return translateSwitch(Node, Id, Depth);
    case StructuredNodeKind::While: {
      BoolExpr Condition;
      if (!resolveBooleanCondition(Node, "while", Condition)) {
        return CFExpr::Empty();
      }
      StructuredControlContext Saved = Context;
      Context.InLoop = true;
      Context.BreakScope = StructuredBreakScope::Loop;
      Context.SwitchExit = 0;
      Context.LoopBreakTarget = Node.BreakTarget;
      CFExpr Body = translateLoopBody(Node, Depth);
      Context = Saved;
      if (!Ok) {
        return CFExpr::Empty();
      }
      CFExpr Result = CFExpr::While(Condition, Body);
      maybeApplyImplicitPrefix(Id, Result);
      return Result;
    }
    case StructuredNodeKind::DoWhile: {
      BoolExpr Condition;
      if (!resolveBooleanCondition(Node, "do-while", Condition)) {
        return CFExpr::Empty();
      }
      StructuredControlContext Saved = Context;
      Context.InLoop = true;
      Context.BreakScope = StructuredBreakScope::Loop;
      Context.SwitchExit = 0;
      Context.LoopBreakTarget = Node.BreakTarget;
      CFExpr Body = translateLoopBody(Node, Depth);
      Context = Saved;
      if (!Ok) {
        return CFExpr::Empty();
      }
      auto It = ImplicitLabelAtNode.find(Id);
      if (It != ImplicitLabelAtNode.end() &&
          EmittedLabels.insert(It->second).second) {
        if (Body.Kind == CFExpr::Kind::Empty) {
          Body = CFExpr::Label(It->second);
        } else {
          Body = CFExpr::Seq(std::move(Body), CFExpr::Label(It->second));
        }
      }
      return CFExpr::DoWhile(Body, Condition);
    }
    case StructuredNodeKind::InfiniteLoop: {
      StructuredControlContext Saved = Context;
      Context.InLoop = true;
      Context.BreakScope = StructuredBreakScope::Loop;
      Context.SwitchExit = 0;
      Context.LoopBreakTarget = Node.BreakTarget;
      CFExpr Body = translateLoopBody(Node, Depth);
      Context = Saved;
      if (!Ok) {
        return CFExpr::Empty();
      }
      CFExpr Result = CFExpr::While(BoolExpr::True(), Body);
      maybeApplyImplicitPrefix(Id, Result);
      return Result;
    }
    }
    fail("unknown structured node kind");
    return CFExpr::Empty();
  }
};

CFExpr StructuredTreeBuilder::translate(NodeId Id, unsigned Depth) {
  if (!Ok) {
    return CFExpr::Empty();
  }
  if (Depth > MaxStructuredTreeDepth) {
    fail("complexity limit exceeded: structure tree nesting too deep");
    return CFExpr::Empty();
  }
  if (++TranslationVisits > MaxStructuredTreeTraversalVisits) {
    fail("complexity limit exceeded: structure tree traversal expanded too "
         "many nodes");
    return CFExpr::Empty();
  }
  if (Id == InvalidNodeId) {
    fail("missing structure tree node (invalid node id)");
    return CFExpr::Empty();
  }
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    fail("missing structure tree node " + std::to_string(Id));
    return CFExpr::Empty();
  }
  if (Active[Id]) {
    fail("cycle detected in structure tree at node " + std::to_string(Id));
    return CFExpr::Empty();
  }
  Active[Id] = 1;
  CFExpr Result = translateNode(*Node, Id, Depth);
  Active[Id] = 0;
  return Result;
}

CFExpr buildFromStructuredTreeInternal(
    const StructuredTree &Tree, const StructuredCFG &Cfg,
    const std::map<BlockId, ActionId> &BlockActions,
    const std::map<PayloadId, CondId> &CondIds,
    const std::map<PayloadId, SwitchId> &SwitchIds,
    const std::map<PayloadId, CaseKey> &CaseKeys,
    const std::map<PayloadId, PayloadId> &PayloadClass, std::string *Error) {
  if (Error != nullptr) {
    Error->clear();
  }
  StructuredTreeBuilder Builder(Tree, Cfg, BlockActions, CondIds, SwitchIds,
                                CaseKeys, PayloadClass);
  CFExpr Result;
  if (!Builder.build(Result)) {
    if (Error != nullptr) {
      *Error = Builder.Error.empty() ? "failed to build structured tree"
                                     : Builder.Error;
    }
    return invalidStructuredTreeExpr();
  }
  if (Error != nullptr) {
    Error->clear();
  }
  return Result;
}

} // namespace

CFExpr buildFromStructuredTree(
    const StructuredTree &Tree, const StructuredCFG &Cfg,
    const std::map<BlockId, ActionId> &BlockActions,
    const std::map<PayloadId, CondId> &CondIds,
    const std::map<PayloadId, SwitchId> &SwitchIds, std::string *Error) {
  static const std::map<PayloadId, CaseKey> NoCaseKeys;
  static const std::map<PayloadId, PayloadId> NoPayloadClass;
  return buildFromStructuredTreeInternal(Tree, Cfg, BlockActions, CondIds,
                                         SwitchIds, NoCaseKeys, NoPayloadClass,
                                         Error);
}

namespace {

class PayloadUnionFind {
public:
  void add(PayloadId Id) {
    if (Parent.find(Id) == Parent.end()) {
      Parent[Id] = Id;
    }
  }

  PayloadId find(PayloadId Id) {
    add(Id);
    PayloadId Root = Id;
    while (Parent[Root] != Root) {
      Root = Parent[Root];
    }
    while (Parent[Id] != Id) {
      PayloadId Next = Parent[Id];
      Parent[Id] = Root;
      Id = Next;
    }
    return Root;
  }

  void unite(PayloadId Lhs, PayloadId Rhs) {
    PayloadId LRoot = find(Lhs);
    PayloadId RRoot = find(Rhs);
    if (LRoot == RRoot) {
      return;
    }
    if (LRoot < RRoot) {
      Parent[RRoot] = LRoot;
    } else {
      Parent[LRoot] = RRoot;
    }
  }

  const std::map<PayloadId, PayloadId> &parents() const { return Parent; }

private:
  std::map<PayloadId, PayloadId> Parent;
};

struct TreeScanResult {
  struct BasicBlockRecord {
    BlockId Block = InvalidBlockId;
    NodeId Node = InvalidNodeId;
    std::vector<PayloadRef> Statements;
  };

  std::vector<char> Color;
  std::size_t Visits = 0;
  std::set<PayloadId> PayloadIds;
  std::vector<BasicBlockRecord> BasicBlocks;
  std::string Error;
};

bool scanReachableTree(const StructuredTree &Tree, NodeId Id, unsigned Depth,
                       TreeScanResult &Result) {
  if (!Result.Error.empty()) {
    return false;
  }
  if (Depth > MaxStructuredTreeDepth) {
    Result.Error =
        "complexity limit exceeded: structure tree nesting too deep";
    return false;
  }
  if (++Result.Visits > MaxStructuredTreeTraversalVisits) {
    Result.Error = "complexity limit exceeded: structure tree traversal "
                   "expanded too many nodes";
    return false;
  }
  if (Id == InvalidNodeId) {
    Result.Error = "missing structure tree node (invalid node id)";
    return false;
  }
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    Result.Error = "missing structure tree node " + std::to_string(Id);
    return false;
  }
  if (Result.Color[Id] == 1) {
    Result.Error = "cycle detected in structure tree at node " +
                   std::to_string(Id);
    return false;
  }
  Result.Color[Id] = 1;

  auto AddPayload = [&](PayloadRef Ref) {
    if (Ref.isValid()) {
      Result.PayloadIds.insert(Ref.Id);
    }
  };
  for (PayloadRef Ref : Node->Statements) {
    AddPayload(Ref);
  }
  AddPayload(Node->Condition);
  visitStructuredConditionPayloads(
      Node->ConditionTree, [&](PayloadRef Ref) { AddPayload(Ref); });
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    AddPayload(Case.Value);
  }
  for (const SwitchCase &Case : Node->Cases) {
    AddPayload(Case.Value);
  }

  switch (Node->Kind) {
  case StructuredNodeKind::BasicBlock:
    if (Node->Block == InvalidBlockId) {
      Result.Error = "basic block node has invalid block id";
      return false;
    }
    Result.BasicBlocks.push_back({Node->Block, Id, Node->Statements});
    break;
  case StructuredNodeKind::Label:
    if (Node->Block == InvalidBlockId) {
      Result.Error = "label node has invalid block id";
      return false;
    }
    break;
  case StructuredNodeKind::Goto:
    if (Node->Target == InvalidBlockId) {
      Result.Error = "goto node has invalid target block";
      return false;
    }
    break;
  default:
    break;
  }

  std::vector<NodeId> Children;
  if (!collectStructuredTreeChildren(*Node, Children, Result.Error)) {
    return false;
  }
  for (NodeId Child : Children) {
    if (!scanReachableTree(Tree, Child, Depth + 1, Result)) {
      return false;
    }
  }
  Result.Color[Id] = 0;
  return true;
}

} // namespace

VerifyResult verifyStructuredTreeEquivalence(
    const StructuredCFG &OriginalCfg, BlockId Entry,
    const StructuredCFG &PostCfg, const StructuredTree &Tree,
    VerifyMode Mode) {
  VerifyResult Result;
  auto Fail = [&Result](const std::string &Message) -> VerifyResult {
    Result.Equivalent = false;
    Result.Error = Message;
    Result.Witness.reset();
    return Result;
  };

  if (OriginalCfg.getBlock(Entry) == nullptr) {
    return Fail("missing entry block " + std::to_string(Entry));
  }

  std::set<BlockId> ReachableBlocks;
  std::deque<BlockId> WorkQueue;
  ReachableBlocks.insert(Entry);
  WorkQueue.push_back(Entry);
  while (!WorkQueue.empty()) {
    BlockId Current = WorkQueue.front();
    WorkQueue.pop_front();
    for (BlockId Succ : OriginalCfg.successorsOf(Current)) {
      if (ReachableBlocks.insert(Succ).second) {
        WorkQueue.push_back(Succ);
      }
    }
  }

  const NodeId Root = Tree.root();
  if (Root == InvalidNodeId || Tree.getNode(Root) == nullptr) {
    return Fail("missing structure tree root");
  }
  TreeScanResult Scan;
  Scan.Color.assign(Tree.nodes().size(), 0);
  if (!scanReachableTree(Tree, Root, 0, Scan)) {
    return Fail(Scan.Error);
  }

  std::set<PayloadId> KnownPayloads = Scan.PayloadIds;
  auto GatherRef = [&KnownPayloads](PayloadRef Ref) {
    if (Ref.isValid()) {
      KnownPayloads.insert(Ref.Id);
    }
  };
  auto GatherBlockPayloads = [&GatherRef](const StructuredCFG &,
                                          const CFGBlock &Block) {
    for (PayloadRef Ref : Block.Statements) {
      GatherRef(Ref);
    }
    GatherRef(Block.Condition);
    for (const SwitchCase &Case : Block.Cases) {
      GatherRef(Case.Value);
    }
  };
  for (BlockId Id : ReachableBlocks) {
    const CFGBlock *Block = OriginalCfg.getBlock(Id);
    if (Block == nullptr) {
      continue;
    }
    GatherBlockPayloads(OriginalCfg, *Block);
    if (const CFGBlock *Body = OriginalCfg.getBodyBlock(Id)) {
      GatherBlockPayloads(OriginalCfg, *Body);
    }
  }
  for (const CFGBlock &Block : PostCfg.blocks()) {
    GatherBlockPayloads(PostCfg, Block);
    if (const CFGBlock *Body = PostCfg.getBodyBlock(Block.Id)) {
      GatherBlockPayloads(PostCfg, *Body);
    }
  }

  PayloadUnionFind UnionFind;
  for (PayloadId Id : KnownPayloads) {
    UnionFind.add(Id);
  }
  std::set<PayloadId> Pending(KnownPayloads.begin(), KnownPayloads.end());
  std::set<PayloadId> Processed;
  const StructuredCFG *Cfgs[] = {&OriginalCfg, &PostCfg};
  while (!Pending.empty()) {
    PayloadId Id = *Pending.begin();
    Pending.erase(Pending.begin());
    if (!Processed.insert(Id).second) {
      continue;
    }
    UnionFind.add(Id);
    for (const StructuredCFG *Cfg : Cfgs) {
      PayloadId Origin = Cfg->payloadOrigin(Id);
      std::set<PayloadId> ChainSeen;
      while (Origin != InvalidPayloadId && Origin != Id &&
             ChainSeen.insert(Origin).second) {
        UnionFind.add(Origin);
        UnionFind.unite(Id, Origin);
        if (Processed.count(Origin) == 0) {
          Pending.insert(Origin);
        }
        PayloadId Next = Cfg->payloadOrigin(Origin);
        if (Next == Origin) {
          break;
        }
        Origin = Next;
      }
    }
  }

  std::map<PayloadId, PayloadId> RootToClass;
  std::map<PayloadId, PayloadId> PayloadClass;
  std::uint64_t NextClass = 0;
  for (const auto &EntryPair : UnionFind.parents()) {
    PayloadId Id = EntryPair.first;
    PayloadId RootId = UnionFind.find(Id);
    auto It = RootToClass.find(RootId);
    if (It == RootToClass.end()) {
      if (NextClass >
          static_cast<std::uint64_t>(std::numeric_limits<std::uint32_t>::max())) {
        return Fail("complexity limit exceeded: too many payload equivalence "
                    "classes");
      }
      It = RootToClass
               .emplace(RootId, static_cast<PayloadId>(NextClass++))
               .first;
    }
    PayloadClass[Id] = It->second;
  }

  auto SignatureOf = [&PayloadClass](
                         const std::vector<PayloadRef> &Statements,
                         std::vector<std::uint64_t> &Signature) -> bool {
    Signature.clear();
    if (Statements.empty()) {
      return true;
    }
    Signature.reserve(Statements.size());
    for (PayloadRef Ref : Statements) {
      if (!Ref.isValid()) {
        Signature.push_back(std::numeric_limits<std::uint64_t>::max());
        continue;
      }
      auto It = PayloadClass.find(Ref.Id);
      if (It == PayloadClass.end()) {
        return false;
      }
      Signature.push_back(static_cast<std::uint64_t>(It->second));
    }
    return true;
  };

  std::set<std::vector<std::uint64_t>> Signatures;
  std::map<BlockId, std::vector<std::uint64_t>> OriginalBlockSignatures;
  for (BlockId Id : ReachableBlocks) {
    const CFGBlock *Block = OriginalCfg.getBlock(Id);
    if (Block == nullptr) {
      continue;
    }
    const CFGBlock *Body = OriginalCfg.getBodyBlock(Id);
    if (Body == nullptr) {
      Body = Block;
    }
    if (Body->Statements.empty()) {
      continue;
    }
    std::vector<std::uint64_t> Signature;
    if (!SignatureOf(Body->Statements, Signature)) {
      return Fail("internal error: unclassified statement payload in "
                  "original cfg block " +
                  std::to_string(Id));
    }
    OriginalBlockSignatures[Id] = Signature;
    Signatures.insert(std::move(Signature));
  }

  std::map<BlockId, std::vector<std::uint64_t>> PostBlockSignatures;
  for (const CFGBlock &Block : PostCfg.blocks()) {
    const CFGBlock *Body = PostCfg.getBodyBlock(Block.Id);
    if (Body == nullptr) {
      Body = &Block;
    }
    if (Body->Statements.empty()) {
      continue;
    }
    std::vector<std::uint64_t> Signature;
    if (!SignatureOf(Body->Statements, Signature)) {
      return Fail("internal error: unclassified statement payload in post cfg "
                  "block " +
                  std::to_string(Block.Id));
    }
    PostBlockSignatures[Block.Id] = Signature;
    Signatures.insert(std::move(Signature));
  }

  std::map<BlockId, std::vector<std::uint64_t>> TreeBlockSignatures;
  for (const TreeScanResult::BasicBlockRecord &Record : Scan.BasicBlocks) {
    std::vector<std::uint64_t> Signature;
    if (!SignatureOf(Record.Statements, Signature)) {
      return Fail("internal error: unclassified statement payload in tree "
                  "basic block " +
                  std::to_string(Record.Block));
    }
    if (Signature.empty()) {
      continue;
    }
    auto It = TreeBlockSignatures.find(Record.Block);
    if (It != TreeBlockSignatures.end() && It->second != Signature) {
      return Fail("conflicting statement signatures for basic block " +
                  std::to_string(Record.Block) + " in structured tree");
    }
    TreeBlockSignatures[Record.Block] = Signature;
    Signatures.insert(std::move(Signature));
  }

  std::map<std::vector<std::uint64_t>, ActionId> ActionBySignature;
  ActionId NextAction = 1;
  for (const std::vector<std::uint64_t> &Signature : Signatures) {
    if (NextAction == 0) {
      return Fail("complexity limit exceeded: action id space exhausted");
    }
    ActionBySignature[Signature] = NextAction++;
  }

  std::map<BlockId, ActionId> OriginalBlockActions;
  for (const auto &EntryPair : OriginalBlockSignatures) {
    OriginalBlockActions[EntryPair.first] =
        ActionBySignature[EntryPair.second];
  }
  std::map<BlockId, ActionId> TreeBlockActions;
  for (const auto &EntryPair : PostBlockSignatures) {
    TreeBlockActions[EntryPair.first] = ActionBySignature[EntryPair.second];
  }
  for (const auto &EntryPair : TreeBlockSignatures) {
    TreeBlockActions[EntryPair.first] = ActionBySignature[EntryPair.second];
  }

  StructuredCFG CanonicalCfg = OriginalCfg;
  auto CanonicalizeRef = [&PayloadClass](PayloadRef &Ref) {
    if (!Ref.isValid()) {
      return;
    }
    auto It = PayloadClass.find(Ref.Id);
    if (It != PayloadClass.end()) {
      Ref.Id = It->second;
    }
  };
  for (CFGBlock &Block : CanonicalCfg.blocks()) {
    CanonicalizeRef(Block.Condition);
    for (SwitchCase &Case : Block.Cases) {
      CanonicalizeRef(Case.Value);
    }
  }

  std::string BuildError;
  CFExpr Lhs = buildFromStructuredCFG(
      CanonicalCfg, Entry, std::nullopt, ReachableBlocks,
      OriginalBlockActions, &BuildError);
  if (!BuildError.empty()) {
    return Fail("failed to build original expression: " + BuildError);
  }

  std::map<PayloadId, CondId> TreeCondIds;
  std::map<PayloadId, SwitchId> TreeSwitchIds;
  std::map<PayloadId, CaseKey> TreeCaseKeys;
  for (const auto &EntryPair : PayloadClass) {
    PayloadId Id = EntryPair.first;
    PayloadId Class = EntryPair.second;
    TreeCondIds[Id] = static_cast<CondId>(Class);
    TreeSwitchIds[Id] = static_cast<SwitchId>(Class);
    TreeCaseKeys[Id] = static_cast<CaseKey>(Class);
  }

  std::string TreeBuildError;
  CFExpr Rhs = buildFromStructuredTreeInternal(
      Tree, PostCfg, TreeBlockActions, TreeCondIds, TreeSwitchIds,
      TreeCaseKeys, PayloadClass, &TreeBuildError);
  if (!TreeBuildError.empty()) {
    return Fail("failed to build structured tree expression: " +
                TreeBuildError);
  }

  Result = verifyExprs(Lhs, Rhs, Mode);
  if (!Result.Error.empty()) {
    Result.Witness.reset();
  }
  return Result;
}

} // namespace notdec::backend::structuring::cfgkat
