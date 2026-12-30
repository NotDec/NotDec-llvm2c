#include "BodyBuilderInternal.h"

namespace notdec::backend::solidity::detail {

// Only Solidity void functions may emit a bare `return;`; every `returns (...)`
// signature (named or unnamed) rejects it with a solc TypeError.
static bool
isVoidSolidityFunction(const std::vector<std::string> *ReturnTypes) {
  return ReturnTypes == nullptr || ReturnTypes->empty();
}

struct RenderControlContext {
  bool InLoop = false;
  bool InSwitch = false;
  bool InIndicatorFallback = false;
  structuring::BlockId LoopBreakTarget = structuring::InvalidBlockId;
  const IndicatorVarNameMap *IndicatorNames = nullptr;
};


bool containsDispatcherExitBreak(const StructuredTree &Tree,
                                 structuring::NodeId Id,
                                 bool InsideNestedLoopOrSwitch) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if (Node->Kind == StructuredNodeKind::Break) {
    return !InsideNestedLoopOrSwitch;
  }
  auto ScanChildren = [&](const std::vector<structuring::NodeId> &Children,
                          bool Nested) {
    for (structuring::NodeId Child : Children) {
      if (containsDispatcherExitBreak(Tree, Child, Nested)) {
        return true;
      }
    }
    return false;
  };
  switch (Node->Kind) {
  case StructuredNodeKind::Sequence:
    return ScanChildren(Node->Children, InsideNestedLoopOrSwitch);
  case StructuredNodeKind::If:
    if (Node->Then != structuring::InvalidNodeId ||
        Node->Else != structuring::InvalidNodeId) {
      return containsDispatcherExitBreak(Tree, Node->Then,
                                         InsideNestedLoopOrSwitch) ||
             containsDispatcherExitBreak(Tree, Node->Else,
                                         InsideNestedLoopOrSwitch);
    }
    return ScanChildren(Node->Children, InsideNestedLoopOrSwitch);
  case StructuredNodeKind::Switch:
    if (!Node->StructuredCases.empty() ||
        Node->Default != structuring::InvalidNodeId) {
      for (const structuring::StructuredSwitchCase &Case :
           Node->StructuredCases) {
        if (containsDispatcherExitBreak(Tree, Case.Body, true)) {
          return true;
        }
      }
      return containsDispatcherExitBreak(Tree, Node->Default, true);
    }
    return ScanChildren(Node->Children, true);
  case StructuredNodeKind::While:
  case StructuredNodeKind::DoWhile:
  case StructuredNodeKind::InfiniteLoop:
    if (Node->Body != structuring::InvalidNodeId) {
      return containsDispatcherExitBreak(Tree, Node->Body, true);
    }
    return ScanChildren(Node->Children, true);
  default:
    return false;
  }
}



BodyCompletion analyzeBodyCompletion(const StructuredCFG &Cfg,
                                     const StructuredTree &Tree,
                                     structuring::NodeId Id) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return {};
  }
  switch (Node->Kind) {
  case StructuredNodeKind::Goto:
    return {true, false};
  case StructuredNodeKind::Return:
  case StructuredNodeKind::Unreachable:
    return {false, true};
  case StructuredNodeKind::SetIndicator:
    return {};
  case StructuredNodeKind::BasicBlock: {
    // The Phoenix structurer materializes explicit Return/Unreachable nodes
    // only on some paths, so read terminality from the CFG terminator of the
    // block this node renders.  appendBlockBody() may render a synthetic
    // block's merged body, hence the getBodyBlock() fallback.
    auto IsExitBlock = [&](const CFGBlock *Block) {
      return Block != nullptr &&
             (Block->Terminator == TerminatorKind::Return ||
              Block->Terminator == TerminatorKind::Unreachable);
    };
    bool ReachesExit = IsExitBlock(Cfg.getBlock(Node->Block)) ||
                       IsExitBlock(Cfg.getBodyBlock(Node->Block));
    return {false, ReachesExit};
  }
  case StructuredNodeKind::Sequence: {
    BodyCompletion Result;
    for (structuring::NodeId Child : Node->Children) {
      BodyCompletion ChildResult = analyzeBodyCompletion(Cfg, Tree, Child);
      Result.HasGoto |= ChildResult.HasGoto;
      Result.ReachesExit = Result.ReachesExit || ChildResult.ReachesExit;
    }
    return Result;
  }
  case StructuredNodeKind::If: {
    BodyCompletion Then = analyzeBodyCompletion(Cfg, Tree, Node->Then);
    BodyCompletion Else = analyzeBodyCompletion(Cfg, Tree, Node->Else);
    return {Then.HasGoto || Else.HasGoto, Then.ReachesExit && Else.ReachesExit};
  }
  case StructuredNodeKind::Switch: {
    if (!(Node->Children.empty() &&
          (!Node->StructuredCases.empty() ||
           Node->Default != InvalidNodeId))) {
      BodyCompletion Result;
      for (structuring::NodeId Child : Node->Children) {
        BodyCompletion ChildResult =
            analyzeBodyCompletion(Cfg, Tree, Child);
        Result.HasGoto |= ChildResult.HasGoto;
        Result.ReachesExit =
            Result.ReachesExit || ChildResult.ReachesExit;
      }
      return Result;
    }
    BodyCompletion Result;
    bool AllReachExit = Node->Default != InvalidNodeId;
    for (const structuring::StructuredSwitchCase &Case :
         Node->StructuredCases) {
      BodyCompletion CaseResult = analyzeBodyCompletion(Cfg, Tree, Case.Body);
      Result.HasGoto |= CaseResult.HasGoto;
      AllReachExit &= CaseResult.ReachesExit;
    }
    if (Node->Default != InvalidNodeId) {
      BodyCompletion Default =
          analyzeBodyCompletion(Cfg, Tree, Node->Default);
      Result.HasGoto |= Default.HasGoto;
      AllReachExit &= Default.ReachesExit;
    }
    Result.ReachesExit = AllReachExit;
    return Result;
  }
  case StructuredNodeKind::While:
  case StructuredNodeKind::DoWhile:
  case StructuredNodeKind::InfiniteLoop: {
    BodyCompletion Result;
    if (Node->Body != InvalidNodeId) {
      Result.HasGoto = analyzeBodyCompletion(Cfg, Tree, Node->Body).HasGoto;
    }
    for (structuring::NodeId Child : Node->Children) {
      Result.HasGoto |= analyzeBodyCompletion(Cfg, Tree, Child).HasGoto;
    }
    // A generated indicator fallback dispatcher only reaches the function
    // exit without falling out when none of its state bodies breaks out of the
    // dispatcher loop: all exits are Return/Unreachable or infinite loops.  If
    // a dispatcher Break is reachable, leave ReachesExit false so the
    // surrounding Sequence (the code after the dispatcher) decides whether the
    // function really reaches its exit.
    if (Node->Kind == StructuredNodeKind::InfiniteLoop &&
        Node->IsIndicatorFallback) {
      bool HasDispatcherBreak = false;
      if (Node->Body != structuring::InvalidNodeId) {
        HasDispatcherBreak =
            containsDispatcherExitBreak(Tree, Node->Body, false);
      } else {
        for (structuring::NodeId Child : Node->Children) {
          if (containsDispatcherExitBreak(Tree, Child, false)) {
            HasDispatcherBreak = true;
            break;
          }
        }
      }
      if (!HasDispatcherBreak) {
        Result.ReachesExit = true;
      }
    }
    // A loop only reaches the exit through a break; stay conservative here.
    return Result;
  }
  default:
    return {};
  }
}


// Solidity lowers require(cond) to a conditional revert(0, 0) guard in front of
// the body.  The revert pass marks a plain empty revert with kind "empty" and a
// recovered Error(string) as require(false, "..."); both can be rebuilt from
// the negated guard condition.  Panic, custom error and returndata-bubble
// reverts keep their explicit if because their payload cannot be reproduced by
// a negated condition.
const Statement *soleNonCommentStatement(const BlockPtr &Branch) {
  if (Branch == nullptr) {
    return nullptr;
  }
  const Statement *Only = nullptr;
  for (const Statement &Stmt : Branch->Statements) {
    if (std::holds_alternative<CommentStatement>(Stmt.Node)) {
      continue;
    }
    if (Only != nullptr) {
      return nullptr;
    }
    Only = &Stmt;
  }
  return Only;
}


std::optional<llvm::StringRef> invertedComparisonOperator(llvm::StringRef Op) {
  if (Op == "==") {
    return "!=";
  }
  if (Op == "!=") {
    return "==";
  }
  if (Op == "<") {
    return ">=";
  }
  if (Op == "<=") {
    return ">";
  }
  if (Op == ">") {
    return "<=";
  }
  if (Op == ">=") {
    return "<";
  }
  return std::nullopt;
}


// Negate a guard condition for require(): comparisons flip to their inverse so
// the common "if (a < b) revert" reads back as "require(a >= b)".  Other
// conditions fall back to a parenthesized "!".
ExprPtr negateConditionExpr(const ExprPtr &Condition) {
  if (!Condition) {
    return makeExpr(UnaryExpr{"!", Condition, /*Prefix=*/true, 30});
  }
  if (const auto *Unary = std::get_if<UnaryExpr>(&Condition->Node)) {
    if (Unary->Prefix && Unary->Operator == "!" && Unary->Operand) {
      return Unary->Operand;
    }
  }
  if (const auto *Binary = std::get_if<BinaryExpr>(&Condition->Node)) {
    if (std::optional<llvm::StringRef> Inverted =
            invertedComparisonOperator(Binary->Operator)) {
      return makeExpr(BinaryExpr{Binary->Left, Inverted->str(), Binary->Right,
                                 Binary->Precedence,
                                 Binary->ParenthesizeLeftOnEqual,
                                 Binary->ParenthesizeRightOnEqual});
    }
  }
  return makeExpr(UnaryExpr{"!", Condition, /*Prefix=*/true, 30});
}

namespace {

std::string indicatorVarName(const IndicatorVarNameMap *Names,
                             std::uint32_t Var) {
  if (Names != nullptr) {
    auto It = Names->find(Var);
    if (It != Names->end()) {
      return It->second;
    }
  }
  if (Var == 0) {
    return "__cfg_state";
  }
  return "__cfg_state_" + std::to_string(Var);
}

ExprPtr cloneConditionPayloadExpr(
    const std::vector<BodyBuilder::Payload> &Payloads, PayloadRef Ref) {
  if (const Expression *Condition = payloadExpression(Payloads, Ref)) {
    ExprPtr Result = std::make_shared<Expression>(*Condition);
    if (currentContext().ExprRoles != nullptr) {
      currentContext().ExprRoles->erase(Result.get());
      if (currentContext().PayloadRootRoles != nullptr) {
        auto It = currentContext().PayloadRootRoles->find(Ref.Id);
        if (It != currentContext().PayloadRootRoles->end()) {
          currentContext().ExprRoles->emplace(Result.get(), It->second);
        }
      }
    }
    return Result;
  }
  std::string Text = payloadDebugText(Payloads, Ref);
  std::string Comment = Text;
  std::string::size_type Pos = 0;
  while ((Pos = Comment.find("*/", Pos)) != std::string::npos) {
    Comment.replace(Pos, 2, "* /");
    Pos += 3;
  }
  return makeExpr(TodoConditionExpr{Comment});
}

ExprPtr buildStructuredConditionExpr(
    const std::vector<BodyBuilder::Payload> &Payloads,
    const structuring::StructuredCondition &Condition,
    const IndicatorVarNameMap *IndicatorNames) {
  using Kind = structuring::StructuredCondition::Kind;
  switch (Condition.NodeKind) {
  case Kind::Leaf: {
    ExprPtr Result = cloneConditionPayloadExpr(Payloads, Condition.Payload);
    if (!Result) {
      return nullptr;
    }
    return Condition.Negated ? negateConditionExpr(Result) : Result;
  }
  case Kind::IndicatorEq: {
    ExprPtr Var = makeExpr(IdentifierExpr{
        indicatorVarName(IndicatorNames, Condition.IndicatorVar)});
    ExprPtr Value =
        makeExpr(LiteralExpr{std::to_string(Condition.IndicatorValue), ""});
    return makeExpr(BinaryExpr{std::move(Var),
                               Condition.Negated ? "!=" : "==",
                               std::move(Value), 3, false, true});
  }
  case Kind::Not: {
    if (Condition.Left == nullptr) {
      return nullptr;
    }
    ExprPtr Inner =
        buildStructuredConditionExpr(Payloads, *Condition.Left, IndicatorNames);
    if (!Inner) {
      return nullptr;
    }
    return negateConditionExpr(Inner);
  }
  case Kind::And:
  case Kind::Or: {
    if (Condition.Left == nullptr || Condition.Right == nullptr) {
      return nullptr;
    }
    ExprPtr Lhs =
        buildStructuredConditionExpr(Payloads, *Condition.Left, IndicatorNames);
    ExprPtr Rhs = buildStructuredConditionExpr(Payloads, *Condition.Right,
                                               IndicatorNames);
    if (!Lhs || !Rhs) {
      return nullptr;
    }
    const bool IsAnd = Condition.NodeKind == Kind::And;
    return makeBinaryExpr(std::move(Lhs), IsAnd ? "&&" : "||",
                          std::move(Rhs), IsAnd ? 2 : 1);
  }
  }
  return nullptr;
}

ExprPtr structuredConditionExpr(
    const std::vector<BodyBuilder::Payload> &Payloads,
    const structuring::StructuredNode &Node,
    const IndicatorVarNameMap *IndicatorNames) {
  if (Node.ConditionTree != nullptr) {
    ExprPtr Result = buildStructuredConditionExpr(
        Payloads, *Node.ConditionTree, IndicatorNames);
    if (Result) {
      return Node.ConditionNegated ? negateConditionExpr(Result) : Result;
    }
  }
  return conditionExpr(Payloads, Node);
}

} // namespace

namespace {

bool stmtContainsRole(const Statement &Stmt, ArithExprRole Role);

bool blockPtrContainsRole(const BlockPtr &Body, ArithExprRole Role) {
  if (Body == nullptr) {
    return false;
  }
  for (const Statement &Stmt : Body->Statements) {
    if (stmtContainsRole(Stmt, Role)) {
      return true;
    }
  }
  return false;
}

bool stmtPtrContainsRole(const StmtPtr &Stmt, ArithExprRole Role) {
  return Stmt != nullptr && stmtContainsRole(*Stmt, Role);
}

bool stmtContainsRole(const Statement &Stmt, ArithExprRole Role) {
  return std::visit(
      [&](const auto &Node) -> bool {
        using T = std::decay_t<decltype(Node)>;
        if constexpr (std::is_same_v<T, CommentStatement> ||
                      std::is_same_v<T, BreakStatement> ||
                      std::is_same_v<T, ContinueStatement> ||
                      std::is_same_v<T, AssemblyStatement>) {
          return false;
        } else if constexpr (std::is_same_v<T, ReturnStatement> ||
                             std::is_same_v<T, ExpressionStatement>) {
          return exprContainsRole(Node.Value, Role);
        } else if constexpr (std::is_same_v<T, VariableDeclarationStatement>) {
          return exprContainsRole(Node.InitialValue, Role);
        } else if constexpr (std::is_same_v<T, RevertStatement>) {
          if (exprContainsRole(Node.Error, Role)) {
            return true;
          }
          for (const ExprPtr &Arg : Node.Arguments) {
            if (exprContainsRole(Arg, Role)) {
              return true;
            }
          }
          return false;
        } else if constexpr (std::is_same_v<T, RequireStatement>) {
          if (exprContainsRole(Node.Condition, Role)) {
            return true;
          }
          for (const ExprPtr &Arg : Node.Arguments) {
            if (exprContainsRole(Arg, Role)) {
              return true;
            }
          }
          return false;
        } else if constexpr (std::is_same_v<T, EmitStatement>) {
          if (exprContainsRole(Node.Event, Role)) {
            return true;
          }
          for (const ExprPtr &Arg : Node.Arguments) {
            if (exprContainsRole(Arg, Role)) {
              return true;
            }
          }
          return false;
        } else if constexpr (std::is_same_v<T, IfStatement>) {
          return exprContainsRole(Node.Condition, Role) ||
                 blockPtrContainsRole(Node.Then, Role) ||
                 blockPtrContainsRole(Node.Else, Role);
        } else if constexpr (std::is_same_v<T, ForStatement>) {
          if (stmtPtrContainsRole(Node.Init, Role) ||
              exprContainsRole(Node.Condition, Role) ||
              exprContainsRole(Node.Loop, Role) ||
              stmtPtrContainsRole(Node.Body, Role)) {
            return true;
          }
          return false;
        } else if constexpr (std::is_same_v<T, WhileStatement>) {
          return exprContainsRole(Node.Condition, Role) ||
                 blockPtrContainsRole(Node.Body, Role);
        } else if constexpr (std::is_same_v<T, DoWhileStatement>) {
          return stmtPtrContainsRole(Node.Body, Role) ||
                 exprContainsRole(Node.Condition, Role);
        } else if constexpr (std::is_same_v<T, TryStatement>) {
          if (exprContainsRole(Node.ExternalCall, Role) ||
              blockPtrContainsRole(Node.Body, Role)) {
            return true;
          }
          for (const TryCatchClause &Clause : Node.Catches) {
            if (blockPtrContainsRole(Clause.Body, Role)) {
              return true;
            }
          }
          return false;
        } else if constexpr (std::is_same_v<T, UncheckedBlockStatement> ||
                             std::is_same_v<T, BlockStatement>) {
          return blockPtrContainsRole(Node.Body, Role);
        }
        return false;
      },
      Stmt.Node);
}

std::string allocateUncheckedTempName() {
  static thread_local unsigned FallbackIndex = 0;
  BodyBuilderContext &Context = currentContext();
  while (true) {
    const unsigned Index =
        Context.NextTempIndex != nullptr ? (*Context.NextTempIndex)++
                                         : FallbackIndex++;
    std::string Name = "temp_" + std::to_string(Index);
    if (Context.ReservedTempNames != nullptr &&
        Context.ReservedTempNames->count(Name) != 0) {
      continue;
    }
    if (nameIsTaken(Name, Context.ParameterTypes, Context.ArgumentNames,
                    Context.StorageSlots)) {
      continue;
    }
    if (Context.ReservedTempNames != nullptr) {
      Context.ReservedTempNames->insert(Name);
    }
    return Name;
  }
}

struct HoistState {
  std::vector<Statement> Prefix;
};

void transformBlock(Block &Body, bool InUnchecked);

ExprPtr emitHoistedRoleTemp(const ExprPtr &OpExpr, ArithExprRole Role,
                            HoistState &State, bool &Changed) {
  const std::string TempName = allocateUncheckedTempName();
  TypeRef TempType{"uint256"};
  if (isSignedIntegerExpr(OpExpr)) {
    TempType.Name = "int256";
  }
  if (Role == ArithExprRole::Checked) {
    State.Prefix.push_back(makeStmt(VariableDeclarationStatement{
        std::vector<std::optional<VariableDeclaration>>{
            VariableDeclaration{TempType, "", TempName}},
        OpExpr}));
  } else {
    State.Prefix.push_back(makeStmt(VariableDeclarationStatement{
        std::vector<std::optional<VariableDeclaration>>{
            VariableDeclaration{TempType, "", TempName}},
        nullptr}));
    State.Prefix.push_back(makeStmt(ExpressionStatement{
        makeExpr(AssignmentExpr{makeExpr(IdentifierExpr{TempName}), "=",
                                OpExpr})}));
  }
  Changed = true;
  return makeExpr(IdentifierExpr{TempName});
}

ExprPtr hoistMarkedExpr(const ExprPtr &Expr, HoistState &State, bool &Changed) {
  if (Expr == nullptr) {
    Changed = false;
    return Expr;
  }
  ExpressionNode NodeCopy = Expr->Node;
  bool AnyChildChanged = false;
  auto Process = [&](ExprPtr &Child) {
    if (Child == nullptr) {
      return;
    }
    bool ChildChanged = false;
    ExprPtr NewChild = hoistMarkedExpr(Child, State, ChildChanged);
    if (ChildChanged) {
      Child = std::move(NewChild);
      AnyChildChanged = true;
    }
  };
  std::visit(
      [&](auto &Node) {
        using T = std::decay_t<decltype(Node)>;
        if constexpr (std::is_same_v<T, IdentifierExpr> ||
                      std::is_same_v<T, TypeNameExpr> ||
                      std::is_same_v<T, LiteralExpr> ||
                      std::is_same_v<T, UnresolvedValueExpr> ||
                      std::is_same_v<T, TodoConditionExpr> ||
                      std::is_same_v<T, NewExpr> ||
                      std::is_same_v<T, MetaTypeExpr>) {
          return;
        } else if constexpr (std::is_same_v<T, MemberAccessExpr>) {
          Process(Node.Base);
        } else if constexpr (std::is_same_v<T, IndexAccessExpr>) {
          Process(Node.Base);
          Process(Node.Index);
        } else if constexpr (std::is_same_v<T, IndexRangeAccessExpr>) {
          Process(Node.Base);
          Process(Node.Start);
          Process(Node.End);
        } else if constexpr (std::is_same_v<T, FunctionCallOptionsExpr>) {
          Process(Node.Callee);
          for (NamedArgument &Option : Node.Options) {
            Process(Option.Value);
          }
        } else if constexpr (std::is_same_v<T, UnaryExpr>) {
          Process(Node.Operand);
        } else if constexpr (std::is_same_v<T, BinaryExpr>) {
          if (Node.Operator == "&&" || Node.Operator == "||") {
            // Short-circuit right operands are lazy: never hoist them into
            // the unconditional State.Prefix.
            Process(Node.Left);
          } else {
            Process(Node.Left);
            Process(Node.Right);
          }
        } else if constexpr (std::is_same_v<T, ConditionalExpr>) {
          Process(Node.Condition);
          // Conditional branches are lazy as well.
        } else if constexpr (std::is_same_v<T, AssignmentExpr>) {
          Process(Node.Left);
          Process(Node.Right);
        } else if constexpr (std::is_same_v<T, CallExpr>) {
          Process(Node.Callee);
          for (ExprPtr &Arg : Node.Arguments) {
            Process(Arg);
          }
          for (NamedArgument &Arg : Node.NamedArguments) {
            Process(Arg.Value);
          }
        } else if constexpr (std::is_same_v<T, TupleExpr> ||
                             std::is_same_v<T, InlineArrayExpr>) {
          for (ExprPtr &Element : Node.Elements) {
            Process(Element);
          }
        }
      },
      NodeCopy);
  ArithExprRole Role = exprRoleOf(Expr.get());
  if (Role == ArithExprRole::None) {
    if (!AnyChildChanged) {
      Changed = false;
      return Expr;
    }
    Changed = true;
    return makeExpr(std::move(NodeCopy));
  }
  ExprPtr OpExpr;
  if (AnyChildChanged) {
    OpExpr = makeExpr(std::move(NodeCopy));
    setExprRole(OpExpr.get(), Role);
  } else {
    OpExpr = Expr;
  }
  return emitHoistedRoleTemp(OpExpr, Role, State, Changed);
}

bool exprHasLazyUnchecked(const ExprPtr &Expr) {
  if (Expr == nullptr) {
    return false;
  }
  return std::visit(
      [&](const auto &Node) -> bool {
        using T = std::decay_t<decltype(Node)>;
        if constexpr (std::is_same_v<T, IdentifierExpr> ||
                      std::is_same_v<T, TypeNameExpr> ||
                      std::is_same_v<T, LiteralExpr> ||
                      std::is_same_v<T, UnresolvedValueExpr> ||
                      std::is_same_v<T, TodoConditionExpr> ||
                      std::is_same_v<T, NewExpr> ||
                      std::is_same_v<T, MetaTypeExpr>) {
          return false;
        } else if constexpr (std::is_same_v<T, MemberAccessExpr>) {
          return exprHasLazyUnchecked(Node.Base);
        } else if constexpr (std::is_same_v<T, IndexAccessExpr>) {
          return exprHasLazyUnchecked(Node.Base) ||
                 exprHasLazyUnchecked(Node.Index);
        } else if constexpr (std::is_same_v<T, IndexRangeAccessExpr>) {
          return exprHasLazyUnchecked(Node.Base) ||
                 exprHasLazyUnchecked(Node.Start) ||
                 exprHasLazyUnchecked(Node.End);
        } else if constexpr (std::is_same_v<T, FunctionCallOptionsExpr>) {
          if (exprHasLazyUnchecked(Node.Callee)) {
            return true;
          }
          for (const NamedArgument &Option : Node.Options) {
            if (exprHasLazyUnchecked(Option.Value)) {
              return true;
            }
          }
          return false;
        } else if constexpr (std::is_same_v<T, UnaryExpr>) {
          return exprHasLazyUnchecked(Node.Operand);
        } else if constexpr (std::is_same_v<T, BinaryExpr>) {
          if (Node.Operator == "&&" || Node.Operator == "||") {
            return exprHasLazyUnchecked(Node.Left) ||
                   exprContainsRole(Node.Right, ArithExprRole::Unchecked);
          }
          return exprHasLazyUnchecked(Node.Left) ||
                 exprHasLazyUnchecked(Node.Right);
        } else if constexpr (std::is_same_v<T, ConditionalExpr>) {
          return exprHasLazyUnchecked(Node.Condition) ||
                 exprContainsRole(Node.TrueValue, ArithExprRole::Unchecked) ||
                 exprContainsRole(Node.FalseValue, ArithExprRole::Unchecked);
        } else if constexpr (std::is_same_v<T, AssignmentExpr>) {
          return exprHasLazyUnchecked(Node.Left) ||
                 exprHasLazyUnchecked(Node.Right);
        } else if constexpr (std::is_same_v<T, CallExpr>) {
          if (exprHasLazyUnchecked(Node.Callee)) {
            return true;
          }
          for (const ExprPtr &Arg : Node.Arguments) {
            if (exprHasLazyUnchecked(Arg)) {
              return true;
            }
          }
          for (const NamedArgument &Arg : Node.NamedArguments) {
            if (exprHasLazyUnchecked(Arg.Value)) {
              return true;
            }
          }
          return false;
        } else if constexpr (std::is_same_v<T, TupleExpr> ||
                             std::is_same_v<T, InlineArrayExpr>) {
          for (const ExprPtr &Element : Node.Elements) {
            if (exprHasLazyUnchecked(Element)) {
              return true;
            }
          }
          return false;
        }
        return false;
      },
      Expr->Node);
}

ExprPtr lowerLazyUncheckedExpr(const ExprPtr &Expr, HoistState &State,
                               bool &Changed) {
  if (Expr == nullptr) {
    Changed = false;
    return Expr;
  }
  if (!exprHasLazyUnchecked(Expr)) {
    return hoistMarkedExpr(Expr, State, Changed);
  }
  if (const auto *Bin = std::get_if<BinaryExpr>(&Expr->Node);
      Bin != nullptr && (Bin->Operator == "&&" || Bin->Operator == "||")) {
    bool LeftChanged = false;
    ExprPtr NewLeft = lowerLazyUncheckedExpr(Bin->Left, State, LeftChanged);
    if (!exprContainsRole(Bin->Right, ArithExprRole::Unchecked)) {
      if (!LeftChanged) {
        Changed = false;
        return Expr;
      }
      BinaryExpr NewBin = *Bin;
      NewBin.Left = std::move(NewLeft);
      ExprPtr Result = makeExpr(std::move(NewBin));
      copyExprRole(Expr.get(), Result.get());
      Changed = true;
      return Result;
    }
    const std::string CondName = allocateUncheckedTempName();
    State.Prefix.push_back(makeStmt(VariableDeclarationStatement{
        std::vector<std::optional<VariableDeclaration>>{
            VariableDeclaration{TypeRef{"bool"}, "", CondName}},
        NewLeft}));
    HoistState RightState;
    bool RightChanged = false;
    ExprPtr LoweredRight =
        lowerLazyUncheckedExpr(Bin->Right, RightState, RightChanged);
    Block ThenBlock;
    ThenBlock.Statements = std::move(RightState.Prefix);
    ThenBlock.Statements.push_back(makeStmt(ExpressionStatement{
        makeExpr(AssignmentExpr{makeExpr(IdentifierExpr{CondName}), "=",
                                LoweredRight})}));
    transformBlock(ThenBlock, false);
    IfStatement Guard;
    Guard.Condition =
        Bin->Operator == "&&"
            ? makeExpr(IdentifierExpr{CondName})
            : makeExpr(UnaryExpr{"!", makeExpr(IdentifierExpr{CondName}), true,
                                 30});
    Guard.Then = makeBlock(std::move(ThenBlock));
    State.Prefix.push_back(makeStmt(std::move(Guard)));
    Changed = true;
    return makeExpr(IdentifierExpr{CondName});
  }
  if (const auto *Cond = std::get_if<ConditionalExpr>(&Expr->Node)) {
    bool CondChanged = false;
    ExprPtr NewCond =
        lowerLazyUncheckedExpr(Cond->Condition, State, CondChanged);
    const bool ThenUnchecked =
        exprContainsRole(Cond->TrueValue, ArithExprRole::Unchecked);
    const bool ElseUnchecked =
        exprContainsRole(Cond->FalseValue, ArithExprRole::Unchecked);
    if (!ThenUnchecked && !ElseUnchecked) {
      if (!CondChanged) {
        Changed = false;
        return Expr;
      }
      ConditionalExpr NewNode = *Cond;
      NewNode.Condition = std::move(NewCond);
      ExprPtr Result = makeExpr(std::move(NewNode));
      copyExprRole(Expr.get(), Result.get());
      Changed = true;
      return Result;
    }
    TypeRef ResultType{"uint256"};
    if (isBoolValuedExpr(Expr)) {
      ResultType.Name = "bool";
    } else if (isSignedIntegerExpr(Expr)) {
      ResultType.Name = "int256";
    }
    const std::string ResultName = allocateUncheckedTempName();
    State.Prefix.push_back(makeStmt(VariableDeclarationStatement{
        std::vector<std::optional<VariableDeclaration>>{
            VariableDeclaration{ResultType, "", ResultName}},
        nullptr}));
    auto MakeBranch = [&](const ExprPtr &BranchExpr) -> BlockPtr {
      HoistState BranchState;
      bool BranchChanged = false;
      ExprPtr Lowered =
          lowerLazyUncheckedExpr(BranchExpr, BranchState, BranchChanged);
      Block BranchBlock;
      BranchBlock.Statements = std::move(BranchState.Prefix);
      BranchBlock.Statements.push_back(makeStmt(ExpressionStatement{
          makeExpr(AssignmentExpr{makeExpr(IdentifierExpr{ResultName}), "=",
                                  Lowered})}));
      transformBlock(BranchBlock, false);
      return makeBlock(std::move(BranchBlock));
    };
    IfStatement Guard;
    Guard.Condition = NewCond;
    Guard.Then = MakeBranch(Cond->TrueValue);
    Guard.Else = MakeBranch(Cond->FalseValue);
    State.Prefix.push_back(makeStmt(std::move(Guard)));
    Changed = true;
    return makeExpr(IdentifierExpr{ResultName});
  }

  ExpressionNode NodeCopy = Expr->Node;
  bool AnyChildChanged = false;
  auto Process = [&](ExprPtr &Child) {
    if (Child == nullptr) {
      return;
    }
    bool ChildChanged = false;
    ExprPtr NewChild = lowerLazyUncheckedExpr(Child, State, ChildChanged);
    if (ChildChanged) {
      Child = std::move(NewChild);
      AnyChildChanged = true;
    }
  };
  std::visit(
      [&](auto &Node) {
        using T = std::decay_t<decltype(Node)>;
        if constexpr (std::is_same_v<T, IdentifierExpr> ||
                      std::is_same_v<T, TypeNameExpr> ||
                      std::is_same_v<T, LiteralExpr> ||
                      std::is_same_v<T, UnresolvedValueExpr> ||
                      std::is_same_v<T, TodoConditionExpr> ||
                      std::is_same_v<T, NewExpr> ||
                      std::is_same_v<T, MetaTypeExpr>) {
          return;
        } else if constexpr (std::is_same_v<T, MemberAccessExpr>) {
          Process(Node.Base);
        } else if constexpr (std::is_same_v<T, IndexAccessExpr>) {
          Process(Node.Base);
          Process(Node.Index);
        } else if constexpr (std::is_same_v<T, IndexRangeAccessExpr>) {
          Process(Node.Base);
          Process(Node.Start);
          Process(Node.End);
        } else if constexpr (std::is_same_v<T, FunctionCallOptionsExpr>) {
          Process(Node.Callee);
          for (NamedArgument &Option : Node.Options) {
            Process(Option.Value);
          }
        } else if constexpr (std::is_same_v<T, UnaryExpr>) {
          Process(Node.Operand);
        } else if constexpr (std::is_same_v<T, BinaryExpr>) {
          Process(Node.Left);
          Process(Node.Right);
        } else if constexpr (std::is_same_v<T, ConditionalExpr>) {
          Process(Node.Condition);
          Process(Node.TrueValue);
          Process(Node.FalseValue);
        } else if constexpr (std::is_same_v<T, AssignmentExpr>) {
          Process(Node.Left);
          Process(Node.Right);
        } else if constexpr (std::is_same_v<T, CallExpr>) {
          Process(Node.Callee);
          for (ExprPtr &Arg : Node.Arguments) {
            Process(Arg);
          }
          for (NamedArgument &Arg : Node.NamedArguments) {
            Process(Arg.Value);
          }
        } else if constexpr (std::is_same_v<T, TupleExpr> ||
                             std::is_same_v<T, InlineArrayExpr>) {
          for (ExprPtr &Element : Node.Elements) {
            Process(Element);
          }
        }
      },
      NodeCopy);
  ArithExprRole Role = exprRoleOf(Expr.get());
  if (Role == ArithExprRole::None) {
    if (!AnyChildChanged) {
      Changed = false;
      return Expr;
    }
    Changed = true;
    return makeExpr(std::move(NodeCopy));
  }
  ExprPtr OpExpr;
  if (AnyChildChanged) {
    OpExpr = makeExpr(std::move(NodeCopy));
    setExprRole(OpExpr.get(), Role);
  } else {
    OpExpr = Expr;
  }
  return emitHoistedRoleTemp(OpExpr, Role, State, Changed);
}

Statement hoistSimpleStatement(const Statement &Stmt, HoistState &State) {
  StatementNode NodeCopy = Stmt.Node;
  std::visit(
      [&](auto &Node) {
        using T = std::decay_t<decltype(Node)>;
        auto Process = [&](ExprPtr &Expr) {
          if (Expr == nullptr) {
            return;
          }
          bool Changed = false;
          ExprPtr NewExpr = lowerLazyUncheckedExpr(Expr, State, Changed);
          if (Changed) {
            Expr = std::move(NewExpr);
          }
        };
        if constexpr (std::is_same_v<T, ExpressionStatement> ||
                      std::is_same_v<T, ReturnStatement>) {
          Process(Node.Value);
        } else if constexpr (std::is_same_v<T, RevertStatement>) {
          Process(Node.Error);
          for (ExprPtr &Arg : Node.Arguments) {
            Process(Arg);
          }
        } else if constexpr (std::is_same_v<T, RequireStatement>) {
          Process(Node.Condition);
          for (ExprPtr &Arg : Node.Arguments) {
            Process(Arg);
          }
        } else if constexpr (std::is_same_v<T, EmitStatement>) {
          Process(Node.Event);
          for (ExprPtr &Arg : Node.Arguments) {
            Process(Arg);
          }
        } else if constexpr (std::is_same_v<T, VariableDeclarationStatement>) {
          Process(Node.InitialValue);
        }
      },
      NodeCopy);
  return Statement{std::move(NodeCopy)};
}

bool isSimpleWrapStatement(const Statement &Stmt) {
  return std::holds_alternative<ExpressionStatement>(Stmt.Node) ||
         std::holds_alternative<ReturnStatement>(Stmt.Node) ||
         std::holds_alternative<RequireStatement>(Stmt.Node) ||
         std::holds_alternative<RevertStatement>(Stmt.Node) ||
         std::holds_alternative<EmitStatement>(Stmt.Node);
}

void emitTransformedStatement(const Statement &Stmt,
                              std::vector<Statement> &Expanded,
                              bool InUnchecked) {
  if (InUnchecked) {
    Expanded.push_back(Stmt);
    return;
  }
  if (isSimpleWrapStatement(Stmt)) {
    const bool HasUnchecked = stmtContainsRole(Stmt, ArithExprRole::Unchecked);
    const bool HasChecked = stmtContainsRole(Stmt, ArithExprRole::Checked);
    if (!HasUnchecked) {
      Expanded.push_back(Stmt);
      return;
    }
    if (!HasChecked) {
      Expanded.push_back(Stmt);
      return;
    }
    HoistState State;
    Statement Rewritten = hoistSimpleStatement(Stmt, State);
    for (Statement &PrefixStmt : State.Prefix) {
      Expanded.push_back(std::move(PrefixStmt));
    }
    Expanded.push_back(std::move(Rewritten));
    return;
  }
  if (const auto *Var = std::get_if<VariableDeclarationStatement>(&Stmt.Node)) {
    const bool HasUnchecked =
        exprContainsRole(Var->InitialValue, ArithExprRole::Unchecked);
    const bool HasChecked =
        exprContainsRole(Var->InitialValue, ArithExprRole::Checked);
    if (!HasUnchecked) {
      Expanded.push_back(Stmt);
      return;
    }
    if (HasChecked) {
      HoistState State;
      Statement Rewritten = hoistSimpleStatement(Stmt, State);
      for (Statement &PrefixStmt : State.Prefix) {
        Expanded.push_back(std::move(PrefixStmt));
      }
      Expanded.push_back(std::move(Rewritten));
      return;
    }
    bool AllNamed = !Var->Variables.empty();
    for (const auto &Variable : Var->Variables) {
      if (!Variable.has_value() || Variable->Name.empty()) {
        AllNamed = false;
        break;
      }
    }
    if (!AllNamed) {
      // A declaration cannot live inside unchecked without narrowing scope.
      // Split named tuple slots into declarations outside and assign them
      // inside unchecked; keep omitted slots in the tuple assignment so its
      // arity is preserved.
      bool HasNamed = false;
      for (const auto &Variable : Var->Variables) {
        if (Variable.has_value() && !Variable->Name.empty()) {
          HasNamed = true;
          break;
        }
      }
      if (HasNamed) {
        for (const auto &Variable : Var->Variables) {
          if (!Variable.has_value() || Variable->Name.empty()) {
            continue;
          }
          Expanded.push_back(makeStmt(VariableDeclarationStatement{
              std::vector<std::optional<VariableDeclaration>>{Variable},
              nullptr}));
        }
        std::vector<ExprPtr> Elements;
        Elements.reserve(Var->Variables.size());
        for (const auto &Variable : Var->Variables) {
          if (Variable.has_value() && !Variable->Name.empty()) {
            Elements.push_back(makeExpr(IdentifierExpr{Variable->Name}));
          } else {
            Elements.push_back(nullptr);
          }
        }
        ExprPtr Target;
        if (Var->Variables.size() == 1) {
          Target = Elements.front();
        } else {
          Target = makeExpr(TupleExpr{std::move(Elements)});
        }
        Expanded.push_back(makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
            std::move(Target), "=", Var->InitialValue})}));
        return;
      }
      // No named slot at all (unreachable for current Solidity producers, but
      // keep unchecked semantics conservative if a future producer emits it).
      Block Wrapped;
      Wrapped.Statements.push_back(Stmt);
      Expanded.push_back(
          makeStmt(UncheckedBlockStatement{makeBlock(std::move(Wrapped))}));
      return;
    }
    Expanded.push_back(makeStmt(VariableDeclarationStatement{
        Var->Variables, nullptr}));
    ExprPtr Target;
    if (Var->Variables.size() == 1) {
      Target = makeExpr(IdentifierExpr{(*Var->Variables[0]).Name});
    } else {
      std::vector<ExprPtr> Elements;
      for (const auto &Variable : Var->Variables) {
        Elements.push_back(
            makeExpr(IdentifierExpr{(*Variable).Name}));
      }
      Target = makeExpr(TupleExpr{std::move(Elements)});
    }
    Expanded.push_back(makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
        std::move(Target), "=", Var->InitialValue})}));
    return;
  }
  if (const auto *If = std::get_if<IfStatement>(&Stmt.Node)) {
    const bool CondUnchecked =
        exprContainsRole(If->Condition, ArithExprRole::Unchecked);
    const bool CondChecked =
        exprContainsRole(If->Condition, ArithExprRole::Checked);
    const bool BodyChecked =
        blockPtrContainsRole(If->Then, ArithExprRole::Checked) ||
        blockPtrContainsRole(If->Else, ArithExprRole::Checked);
    if (!CondUnchecked) {
      IfStatement NewIf = *If;
      if (NewIf.Then != nullptr) {
        Block Then = *NewIf.Then;
        transformBlock(Then, false);
        NewIf.Then = makeBlock(std::move(Then));
      }
      if (NewIf.Else != nullptr) {
        Block Else = *NewIf.Else;
        transformBlock(Else, false);
        NewIf.Else = makeBlock(std::move(Else));
      }
      Expanded.push_back(makeStmt(std::move(NewIf)));
      return;
    }
    if (!CondChecked && !BodyChecked) {
      Block Wrapped;
      Wrapped.Statements.push_back(Stmt);
      Expanded.push_back(makeStmt(
          UncheckedBlockStatement{makeBlock(std::move(Wrapped))}));
      return;
    }
    if (!CondChecked) {
      const std::string CondName = allocateUncheckedTempName();
      Expanded.push_back(makeStmt(VariableDeclarationStatement{
          std::vector<std::optional<VariableDeclaration>>{
              VariableDeclaration{TypeRef{"bool"}, "", CondName}},
          nullptr}));
      Expanded.push_back(makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
          makeExpr(IdentifierExpr{CondName}), "=", If->Condition})}));
      IfStatement NewIf;
      NewIf.Condition = makeExpr(IdentifierExpr{CondName});
      NewIf.Then = If->Then;
      NewIf.Else = If->Else;
      if (NewIf.Then != nullptr) {
        Block Then = *NewIf.Then;
        transformBlock(Then, false);
        NewIf.Then = makeBlock(std::move(Then));
      }
      if (NewIf.Else != nullptr) {
        Block Else = *NewIf.Else;
        transformBlock(Else, false);
        NewIf.Else = makeBlock(std::move(Else));
      }
      Expanded.push_back(makeStmt(std::move(NewIf)));
      return;
    }
    HoistState State;
    bool Changed = false;
    ExprPtr NewCondition =
        lowerLazyUncheckedExpr(If->Condition, State, Changed);
    for (Statement &PrefixStmt : State.Prefix) {
      Expanded.push_back(std::move(PrefixStmt));
    }
    IfStatement NewIf;
    NewIf.Condition = std::move(NewCondition);
    NewIf.Then = If->Then;
    NewIf.Else = If->Else;
    if (NewIf.Then != nullptr) {
      Block Then = *NewIf.Then;
      transformBlock(Then, false);
      NewIf.Then = makeBlock(std::move(Then));
    }
    if (NewIf.Else != nullptr) {
      Block Else = *NewIf.Else;
      transformBlock(Else, false);
      NewIf.Else = makeBlock(std::move(Else));
    }
    Expanded.push_back(makeStmt(std::move(NewIf)));
    return;
  }
  if (const auto *While = std::get_if<WhileStatement>(&Stmt.Node)) {
    const bool CondUnchecked =
        exprContainsRole(While->Condition, ArithExprRole::Unchecked);
    const bool CondChecked =
        exprContainsRole(While->Condition, ArithExprRole::Checked);
    const bool BodyChecked =
        blockPtrContainsRole(While->Body, ArithExprRole::Checked);
    if (!CondUnchecked) {
      WhileStatement NewWhile = *While;
      if (NewWhile.Body != nullptr) {
        Block Body = *NewWhile.Body;
        transformBlock(Body, false);
        NewWhile.Body = makeBlock(std::move(Body));
      }
      Expanded.push_back(makeStmt(std::move(NewWhile)));
      return;
    }
    if (!CondChecked && !BodyChecked) {
      Block Wrapped;
      Wrapped.Statements.push_back(Stmt);
      Expanded.push_back(makeStmt(
          UncheckedBlockStatement{makeBlock(std::move(Wrapped))}));
      return;
    }
    Block LoopBody;
    if (!CondChecked) {
      const std::string CondName = allocateUncheckedTempName();
      LoopBody.Statements.push_back(makeStmt(VariableDeclarationStatement{
          std::vector<std::optional<VariableDeclaration>>{
              VariableDeclaration{TypeRef{"bool"}, "", CondName}},
          nullptr}));
      LoopBody.Statements.push_back(makeStmt(ExpressionStatement{
          makeExpr(AssignmentExpr{makeExpr(IdentifierExpr{CondName}), "=",
                                  While->Condition})}));
      IfStatement BreakIf;
      BreakIf.Condition = makeExpr(
          UnaryExpr{"!", makeExpr(IdentifierExpr{CondName}), true, 30});
      BreakIf.Then = makeBlock(Block{});
      BreakIf.Then->Statements.push_back(makeStmt(BreakStatement{}));
      LoopBody.Statements.push_back(makeStmt(std::move(BreakIf)));
    } else {
      HoistState State;
      bool Changed = false;
      ExprPtr NewCondition =
          lowerLazyUncheckedExpr(While->Condition, State, Changed);
      for (Statement &PrefixStmt : State.Prefix) {
        LoopBody.Statements.push_back(std::move(PrefixStmt));
      }
      IfStatement BreakIf;
      BreakIf.Condition = negateConditionExpr(NewCondition);
      BreakIf.Then = makeBlock(Block{});
      BreakIf.Then->Statements.push_back(makeStmt(BreakStatement{}));
      LoopBody.Statements.push_back(makeStmt(std::move(BreakIf)));
    }
    if (While->Body != nullptr) {
      for (const Statement &BodyStmt : While->Body->Statements) {
        LoopBody.Statements.push_back(BodyStmt);
      }
    }
    transformBlock(LoopBody, false);
    WhileStatement NewWhile;
    NewWhile.Condition = makeExpr(LiteralExpr{"true", ""});
    NewWhile.Body = makeBlock(std::move(LoopBody));
    Expanded.push_back(makeStmt(std::move(NewWhile)));
    return;
  }
  if (const auto *DoWhile = std::get_if<DoWhileStatement>(&Stmt.Node)) {
    const bool CondUnchecked =
        exprContainsRole(DoWhile->Condition, ArithExprRole::Unchecked);
    const bool CondChecked =
        exprContainsRole(DoWhile->Condition, ArithExprRole::Checked);
    const bool BodyChecked =
        stmtPtrContainsRole(DoWhile->Body, ArithExprRole::Checked);
    if (!CondUnchecked) {
      DoWhileStatement NewDoWhile = *DoWhile;
      if (NewDoWhile.Body != nullptr) {
        if (const auto *BodyBlock =
                std::get_if<BlockStatement>(&NewDoWhile.Body->Node)) {
          if (BodyBlock->Body != nullptr) {
            Block Inner = *BodyBlock->Body;
            transformBlock(Inner, false);
            NewDoWhile.Body = std::make_shared<Statement>(makeStmt(
                BlockStatement{makeBlock(std::move(Inner))}));
          }
        }
      }
      Expanded.push_back(makeStmt(std::move(NewDoWhile)));
      return;
    }
    if (!CondChecked && !BodyChecked) {
      Block Wrapped;
      Wrapped.Statements.push_back(Stmt);
      Expanded.push_back(makeStmt(
          UncheckedBlockStatement{makeBlock(std::move(Wrapped))}));
      return;
    }
    const std::string FirstName = allocateUncheckedTempName();
    Expanded.push_back(makeStmt(VariableDeclarationStatement{
        std::vector<std::optional<VariableDeclaration>>{
            VariableDeclaration{TypeRef{"bool"}, "", FirstName}},
        makeExpr(LiteralExpr{"true", ""})}));
    Block LoopBody;
    IfStatement NotFirst;
    NotFirst.Condition = makeExpr(
        UnaryExpr{"!", makeExpr(IdentifierExpr{FirstName}), true, 30});
    Block CheckBlock;
    if (!CondChecked) {
      const std::string CondName = allocateUncheckedTempName();
      CheckBlock.Statements.push_back(makeStmt(VariableDeclarationStatement{
          std::vector<std::optional<VariableDeclaration>>{
              VariableDeclaration{TypeRef{"bool"}, "", CondName}},
          nullptr}));
      CheckBlock.Statements.push_back(makeStmt(ExpressionStatement{
          makeExpr(AssignmentExpr{makeExpr(IdentifierExpr{CondName}), "=",
                                  DoWhile->Condition})}));
      IfStatement BreakIf;
      BreakIf.Condition = makeExpr(
          UnaryExpr{"!", makeExpr(IdentifierExpr{CondName}), true, 30});
      BreakIf.Then = makeBlock(Block{});
      BreakIf.Then->Statements.push_back(makeStmt(BreakStatement{}));
      CheckBlock.Statements.push_back(makeStmt(std::move(BreakIf)));
    } else {
      HoistState State;
      bool Changed = false;
      ExprPtr NewCondition =
          lowerLazyUncheckedExpr(DoWhile->Condition, State, Changed);
      for (Statement &PrefixStmt : State.Prefix) {
        CheckBlock.Statements.push_back(std::move(PrefixStmt));
      }
      IfStatement BreakIf;
      BreakIf.Condition = negateConditionExpr(NewCondition);
      BreakIf.Then = makeBlock(Block{});
      BreakIf.Then->Statements.push_back(makeStmt(BreakStatement{}));
      CheckBlock.Statements.push_back(makeStmt(std::move(BreakIf)));
    }
    NotFirst.Then = makeBlock(std::move(CheckBlock));
    LoopBody.Statements.push_back(makeStmt(std::move(NotFirst)));
    LoopBody.Statements.push_back(makeStmt(ExpressionStatement{makeExpr(
        AssignmentExpr{makeExpr(IdentifierExpr{FirstName}), "=",
                       makeExpr(LiteralExpr{"false", ""})})}));
    if (DoWhile->Body != nullptr) {
      if (const auto *BodyBlock =
              std::get_if<BlockStatement>(&DoWhile->Body->Node);
          BodyBlock != nullptr && BodyBlock->Body != nullptr) {
        for (const Statement &BodyStmt : BodyBlock->Body->Statements) {
          LoopBody.Statements.push_back(BodyStmt);
        }
      } else {
        LoopBody.Statements.push_back(*DoWhile->Body);
      }
    }
    transformBlock(LoopBody, false);
    WhileStatement NewWhile;
    NewWhile.Condition = makeExpr(LiteralExpr{"true", ""});
    NewWhile.Body = makeBlock(std::move(LoopBody));
    Expanded.push_back(makeStmt(std::move(NewWhile)));
    return;
  }
  if (const auto *BlockStmt = std::get_if<BlockStatement>(&Stmt.Node)) {
    if (BlockStmt->Body != nullptr) {
      Block Inner = *BlockStmt->Body;
      transformBlock(Inner, false);
      Expanded.push_back(makeStmt(
          BlockStatement{makeBlock(std::move(Inner))}));
    } else {
      Expanded.push_back(Stmt);
    }
    return;
  }
  if (std::holds_alternative<UncheckedBlockStatement>(Stmt.Node)) {
    Expanded.push_back(Stmt);
    return;
  }
  if (const auto *Try = std::get_if<TryStatement>(&Stmt.Node)) {
    TryStatement NewTry = *Try;
    if (NewTry.Body != nullptr) {
      Block Inner = *NewTry.Body;
      transformBlock(Inner, false);
      NewTry.Body = makeBlock(std::move(Inner));
    }
    for (TryCatchClause &Clause : NewTry.Catches) {
      if (Clause.Body != nullptr) {
        Block Inner = *Clause.Body;
        transformBlock(Inner, false);
        Clause.Body = makeBlock(std::move(Inner));
      }
    }
    Expanded.push_back(makeStmt(std::move(NewTry)));
    return;
  }
  if (const auto *For = std::get_if<ForStatement>(&Stmt.Node)) {
    const bool AnyChecked = stmtContainsRole(Stmt, ArithExprRole::Checked);
    const bool AnyUnchecked = stmtContainsRole(Stmt, ArithExprRole::Unchecked);
    if (AnyUnchecked && !AnyChecked) {
      Block Wrapped;
      Wrapped.Statements.push_back(Stmt);
      Expanded.push_back(makeStmt(
          UncheckedBlockStatement{makeBlock(std::move(Wrapped))}));
      return;
    }
    ForStatement NewFor = *For;
    if (NewFor.Body != nullptr) {
      if (const auto *BodyBlock =
              std::get_if<BlockStatement>(&NewFor.Body->Node)) {
        if (BodyBlock->Body != nullptr) {
          Block Inner = *BodyBlock->Body;
          transformBlock(Inner, false);
          NewFor.Body = std::make_shared<Statement>(
              makeStmt(BlockStatement{makeBlock(std::move(Inner))}));
        }
      }
    }
    Expanded.push_back(makeStmt(std::move(NewFor)));
    return;
  }
  Expanded.push_back(Stmt);
}

std::vector<Statement>
groupUncheckedStatements(std::vector<Statement> Expanded, bool InUnchecked) {
  if (InUnchecked) {
    return Expanded;
  }
  std::vector<Statement> Out;
  std::vector<Statement> Pending;
  auto Flush = [&]() {
    if (Pending.empty()) {
      return;
    }
    Block Wrapped;
    Wrapped.Statements = std::move(Pending);
    Pending.clear();
    Out.push_back(makeStmt(
        UncheckedBlockStatement{makeBlock(std::move(Wrapped))}));
  };
  for (std::size_t I = 0; I < Expanded.size(); ++I) {
    Statement &Stmt = Expanded[I];
    if (std::holds_alternative<CommentStatement>(Stmt.Node)) {
      if (!Pending.empty()) {
        Pending.push_back(Stmt);
      } else {
        std::size_t Look = I + 1;
        while (Look < Expanded.size() &&
               std::holds_alternative<CommentStatement>(Expanded[Look].Node)) {
          ++Look;
        }
        const bool FollowedByUnchecked =
            Look < Expanded.size() && isSimpleWrapStatement(Expanded[Look]) &&
            stmtContainsRole(Expanded[Look], ArithExprRole::Unchecked) &&
            !stmtContainsRole(Expanded[Look], ArithExprRole::Checked);
        if (FollowedByUnchecked) {
          Pending.push_back(Stmt);
        } else {
          Out.push_back(Stmt);
        }
      }
      continue;
    }
    if (isSimpleWrapStatement(Stmt)) {
      const bool HasUnchecked =
          stmtContainsRole(Stmt, ArithExprRole::Unchecked);
      const bool HasChecked = stmtContainsRole(Stmt, ArithExprRole::Checked);
      if (HasUnchecked && !HasChecked) {
        Pending.push_back(Stmt);
      } else {
        Flush();
        Out.push_back(Stmt);
      }
      continue;
    }
    Flush();
    Out.push_back(Stmt);
  }
  Flush();
  return Out;
}

void transformBlock(Block &Body, bool InUnchecked) {
  std::vector<Statement> Expanded;
  for (const Statement &Stmt : Body.Statements) {
    emitTransformedStatement(Stmt, Expanded, InUnchecked);
  }
  Body.Statements = groupUncheckedStatements(std::move(Expanded), InUnchecked);
}

} // namespace

void wrapUncheckedStatements(Block &Body) { transformBlock(Body, false); }


std::optional<RequireStatement>
guardRevertRequire(const BlockPtr &Branch, const ExprPtr &Condition) {
  const Statement *Only = soleNonCommentStatement(Branch);
  if (Only == nullptr) {
    return std::nullopt;
  }
  if (const auto *Req = std::get_if<RequireStatement>(&Only->Node)) {
    const auto *Literal =
        Req->Condition == nullptr
            ? nullptr
            : std::get_if<LiteralExpr>(&Req->Condition->Node);
    if (Literal == nullptr || Literal->Text != "false") {
      return std::nullopt;
    }
    return RequireStatement{negateConditionExpr(Condition), Req->Arguments};
  }
  const auto *Rev = std::get_if<RevertStatement>(&Only->Node);
  if (Rev == nullptr || Rev->Error != nullptr || !Rev->Arguments.empty() ||
      Rev->Comment != "empty") {
    return std::nullopt;
  }
  return RequireStatement{negateConditionExpr(Condition), {}};
}


std::string solidityStringLiteral(llvm::StringRef Text) {
  std::string Result = "\"";
  for (char C : Text) {
    switch (C) {
    case '\\':
      Result += "\\\\";
      break;
    case '"':
      Result += "\\\"";
      break;
    case '\n':
      Result += "\\n";
      break;
    case '\r':
      Result += "\\r";
      break;
    case '\t':
      Result += "\\t";
      break;
    default:
      if (static_cast<unsigned char>(C) >= 0x20 &&
          static_cast<unsigned char>(C) < 0x7f) {
        Result.push_back(C);
      } else {
        Result += "\\x";
        constexpr char Hex[] = "0123456789abcdef";
        Result.push_back(Hex[(static_cast<unsigned char>(C) >> 4) & 0xf]);
        Result.push_back(Hex[static_cast<unsigned char>(C) & 0xf]);
      }
      break;
    }
  }
  Result += "\"";
  return Result;
}

namespace {

constexpr unsigned kWordBits = 256;

std::optional<llvm::APInt> parseLinearConstText(llvm::StringRef Text) {
  Text = Text.trim();
  if (Text.empty()) {
    return std::nullopt;
  }
  if (Text.starts_with("0x") || Text.starts_with("0X")) {
    llvm::StringRef Digits = Text.drop_front(2);
    if (Digits.empty()) {
      return std::nullopt;
    }
    llvm::APInt Wide(512, 0);
    for (char C : Digits) {
      unsigned Digit = 0;
      if (C >= '0' && C <= '9') {
        Digit = static_cast<unsigned>(C - '0');
      } else if (C >= 'a' && C <= 'f') {
        Digit = static_cast<unsigned>(C - 'a' + 10);
      } else if (C >= 'A' && C <= 'F') {
        Digit = static_cast<unsigned>(C - 'A' + 10);
      } else {
        return std::nullopt;
      }
      Wide <<= 4;
      Wide |= Digit;
    }
    if (Wide.getActiveBits() > kWordBits) {
      return std::nullopt;
    }
    return Wide.zextOrTrunc(kWordBits);
  }
  llvm::APInt Wide(512, 0);
  const llvm::APInt Ten(512, 10);
  for (char C : Text) {
    if (C < '0' || C > '9') {
      return std::nullopt;
    }
    Wide *= Ten;
    Wide += static_cast<unsigned>(C - '0');
    if (Wide.getActiveBits() > kWordBits) {
      return std::nullopt;
    }
  }
  return Wide.zextOrTrunc(kWordBits);
}

std::optional<unsigned> castTargetBits(llvm::StringRef Name) {
  if (Name == "uint256" || Name == "uint") {
    return 256u;
  }
  if (Name == "address" || Name == "payable") {
    return 160u;
  }
  if (Name.starts_with("uint")) {
    unsigned Bits = 0;
    llvm::StringRef Suffix = Name.drop_front(4);
    if (!Suffix.empty() && !Suffix.getAsInteger(10, Bits) && Bits >= 8 &&
        Bits <= 256 && Bits % 8 == 0) {
      return Bits;
    }
    return std::nullopt;
  }
  if (Name.starts_with("bytes")) {
    unsigned Bytes = 0;
    llvm::StringRef Suffix = Name.drop_front(5);
    if (!Suffix.empty() && !Suffix.getAsInteger(10, Bytes) && Bytes >= 1 &&
        Bytes <= 32) {
      return Bytes * 8;
    }
  }
  return std::nullopt;
}

std::optional<llvm::APInt> evalConstExpr(const ExprPtr &Expr,
                                         unsigned Depth = 0) {
  if (Expr == nullptr || Depth > 64) {
    return std::nullopt;
  }
  if (const auto *Literal = std::get_if<LiteralExpr>(&Expr->Node)) {
    llvm::StringRef Text = llvm::StringRef(Literal->Text).trim();
    if (Text == "true") {
      return llvm::APInt(kWordBits, 1);
    }
    if (Text == "false") {
      return llvm::APInt(kWordBits, 0);
    }
    // formatInteger() renders sign-bit-set words through type(uint256).max.
    if (Text.size() >= 2 && Text.front() == '(' && Text.back() == ')') {
      Text = Text.slice(1, Text.size() - 1).trim();
    }
    if (Text == "type(uint256).max") {
      return llvm::APInt::getAllOnes(kWordBits);
    }
    llvm::StringRef MaxPrefix = "type(uint256).max";
    if (Text.starts_with(MaxPrefix)) {
      llvm::StringRef Rest = Text.drop_front(MaxPrefix.size()).trim();
      if (Rest.starts_with("-")) {
        std::optional<llvm::APInt> Sub =
            parseLinearConstText(Rest.drop_front(1));
        if (!Sub.has_value()) {
          return std::nullopt;
        }
        return llvm::APInt::getAllOnes(kWordBits) - *Sub;
      }
      if (Rest.starts_with("+")) {
        std::optional<llvm::APInt> Add =
            parseLinearConstText(Rest.drop_front(1));
        if (!Add.has_value()) {
          return std::nullopt;
        }
        return llvm::APInt::getAllOnes(kWordBits) + *Add;
      }
      return std::nullopt;
    }
    return parseLinearConstText(Text);
  }
  if (const auto *Member = std::get_if<MemberAccessExpr>(&Expr->Node)) {
    if (Member->Member == "max" && Member->Base != nullptr) {
      if (const auto *Meta =
              std::get_if<MetaTypeExpr>(&Member->Base->Node)) {
        if (Meta->Type.Name == "uint256" || Meta->Type.Name == "uint") {
          return llvm::APInt::getAllOnes(kWordBits);
        }
      }
    }
    return std::nullopt;
  }
  if (const auto *Unary = std::get_if<UnaryExpr>(&Expr->Node)) {
    if (!Unary->Prefix || Unary->Operand == nullptr) {
      return std::nullopt;
    }
    std::optional<llvm::APInt> Value =
        evalConstExpr(Unary->Operand, Depth + 1);
    if (!Value.has_value()) {
      return std::nullopt;
    }
    if (Unary->Operator == "~") {
      return ~*Value;
    }
    if (Unary->Operator == "-") {
      return llvm::APInt(kWordBits, 0) - *Value;
    }
    if (Unary->Operator == "+") {
      return Value;
    }
    return std::nullopt;
  }
  if (const auto *Binary = std::get_if<BinaryExpr>(&Expr->Node)) {
    std::optional<llvm::APInt> LHS =
        evalConstExpr(Binary->Left, Depth + 1);
    std::optional<llvm::APInt> RHS =
        evalConstExpr(Binary->Right, Depth + 1);
    if (!LHS.has_value() || !RHS.has_value()) {
      return std::nullopt;
    }
    const std::string &Op = Binary->Operator;
    if (Op == "+") {
      return *LHS + *RHS;
    }
    if (Op == "-") {
      return *LHS - *RHS;
    }
    if (Op == "*") {
      return *LHS * *RHS;
    }
    if (Op == "&") {
      return *LHS & *RHS;
    }
    if (Op == "|") {
      return *LHS | *RHS;
    }
    if (Op == "^") {
      return *LHS ^ *RHS;
    }
    if (Op == "<<" || Op == ">>") {
      if (RHS->getActiveBits() > 32) {
        return llvm::APInt(kWordBits, 0);
      }
      unsigned Shift = static_cast<unsigned>(RHS->getZExtValue());
      if (Shift >= kWordBits) {
        return llvm::APInt(kWordBits, 0);
      }
      return Op == "<<" ? (*LHS << Shift) : LHS->lshr(Shift);
    }
    return std::nullopt;
  }
  if (const auto *Call = std::get_if<CallExpr>(&Expr->Node)) {
    if (Call->Callee == nullptr || Call->Arguments.size() != 1 ||
        !Call->NamedArguments.empty()) {
      return std::nullopt;
    }
    const auto *Callee = std::get_if<IdentifierExpr>(&Call->Callee->Node);
    if (Callee == nullptr) {
      return std::nullopt;
    }
    std::optional<unsigned> Bits = castTargetBits(Callee->Name);
    std::optional<llvm::APInt> Inner =
        evalConstExpr(Call->Arguments.front(), Depth + 1);
    if (!Bits.has_value() || !Inner.has_value()) {
      return std::nullopt;
    }
    if (*Bits >= kWordBits) {
      return Inner;
    }
    return Inner->trunc(*Bits).zextOrTrunc(kWordBits);
  }
  return std::nullopt;
}

bool isZeroConstExpr(const ExprPtr &Expr) {
  std::optional<llvm::APInt> Value = evalConstExpr(Expr);
  return Value.has_value() && Value->isZero();
}

bool isIdentifierNamed(const ExprPtr &Expr, llvm::StringRef Name) {
  if (Expr == nullptr) {
    return false;
  }
  const auto *Id = std::get_if<IdentifierExpr>(&Expr->Node);
  return Id != nullptr && Id->Name == Name;
}

bool matchAddressWordExpr(const ExprPtr &Expr, llvm::StringRef ArgName,
                          unsigned Depth = 0) {
  if (Expr == nullptr || Depth > 8) {
    return false;
  }
  if (isIdentifierNamed(Expr, ArgName)) {
    return true;
  }
  const auto *Call = std::get_if<CallExpr>(&Expr->Node);
  if (Call != nullptr && Call->Callee != nullptr &&
      Call->Arguments.size() == 1 && Call->NamedArguments.empty()) {
    const auto *Callee = std::get_if<IdentifierExpr>(&Call->Callee->Node);
    if (Callee != nullptr &&
        (Callee->Name == "uint256" || Callee->Name == "uint" ||
         Callee->Name == "uint160" || Callee->Name == "address" ||
         Callee->Name == "payable")) {
      return matchAddressWordExpr(Call->Arguments.front(), ArgName,
                                  Depth + 1);
    }
  }
  return false;
}

bool matchBoolWordExpr(const ExprPtr &Expr, llvm::StringRef ArgName,
                       unsigned Depth = 0) {
  if (Expr == nullptr || Depth > 8) {
    return false;
  }
  if (const auto *Cond = std::get_if<ConditionalExpr>(&Expr->Node)) {
    if (!isIdentifierNamed(Cond->Condition, ArgName)) {
      return false;
    }
    std::optional<llvm::APInt> TrueValue = evalConstExpr(Cond->TrueValue);
    std::optional<llvm::APInt> FalseValue = evalConstExpr(Cond->FalseValue);
    return TrueValue.has_value() && FalseValue.has_value() &&
           TrueValue->isOne() && FalseValue->isZero();
  }
  if (isIdentifierNamed(Expr, ArgName)) {
    return true;
  }
  const auto *Call = std::get_if<CallExpr>(&Expr->Node);
  if (Call != nullptr && Call->Callee != nullptr &&
      Call->Arguments.size() == 1 && Call->NamedArguments.empty()) {
    const auto *Callee = std::get_if<IdentifierExpr>(&Call->Callee->Node);
    if (Callee != nullptr &&
        (Callee->Name == "uint256" || Callee->Name == "uint" ||
         Callee->Name == "uint8" || Callee->Name == "bool")) {
      return matchBoolWordExpr(Call->Arguments.front(), ArgName, Depth + 1);
    }
  }
  return false;
}

bool matchNarrowUintWordExpr(const ExprPtr &Expr, llvm::StringRef ArgName,
                             unsigned Width, unsigned Depth = 0) {
  if (Expr == nullptr || Depth > 8) {
    return false;
  }
  if (isIdentifierNamed(Expr, ArgName)) {
    return true;
  }
  const auto *Call = std::get_if<CallExpr>(&Expr->Node);
  if (Call != nullptr && Call->Callee != nullptr &&
      Call->Arguments.size() == 1 && Call->NamedArguments.empty()) {
    const auto *Callee = std::get_if<IdentifierExpr>(&Call->Callee->Node);
    if (Callee != nullptr) {
      std::optional<unsigned> Bits = castTargetBits(Callee->Name);
      if (Bits.has_value() && *Bits >= Width &&
          llvm::StringRef(Callee->Name).starts_with("uint")) {
        return matchNarrowUintWordExpr(Call->Arguments.front(), ArgName, Width,
                                       Depth + 1);
      }
    }
  }
  return false;
}

bool matchBytesWordExpr(const ExprPtr &Expr, llvm::StringRef ArgName,
                        unsigned Bytes, unsigned Depth = 0) {
  if (Expr == nullptr || Depth > 8) {
    return false;
  }
  if (isIdentifierNamed(Expr, ArgName)) {
    return true;
  }
  const auto *Call = std::get_if<CallExpr>(&Expr->Node);
  if (Call != nullptr && Call->Callee != nullptr &&
      Call->Arguments.size() == 1 && Call->NamedArguments.empty()) {
    const auto *Callee = std::get_if<IdentifierExpr>(&Call->Callee->Node);
    if (Callee != nullptr) {
      if (Callee->Name == "uint256" || Callee->Name == "uint" ||
          Callee->Name == "bytes32" || Callee->Name == "bytes") {
        return matchBytesWordExpr(Call->Arguments.front(), ArgName, Bytes,
                                  Depth + 1);
      }
      if (llvm::StringRef(Callee->Name).starts_with("bytes")) {
        std::optional<unsigned> Bits = castTargetBits(Callee->Name);
        if (Bits.has_value() && *Bits >= Bytes * 8) {
          return matchBytesWordExpr(Call->Arguments.front(), ArgName, Bytes,
                                    Depth + 1);
        }
      }
    }
  }
  return false;
}

enum class AbiFormalKind { Unknown, Address, Bool, NarrowUint, FixedBytes };

struct AbiFormalGuardType {
  AbiFormalKind Kind = AbiFormalKind::Unknown;
  unsigned Width = 0;  // bits for address/bool/uintN; bytes count for bytesN
};

AbiFormalGuardType parseGuardType(llvm::StringRef Type) {
  if (Type == "address") {
    return {AbiFormalKind::Address, 160};
  }
  if (Type == "bool") {
    return {AbiFormalKind::Bool, 1};
  }
  if (Type.starts_with("uint") && Type != "uint256" && Type != "uint") {
    unsigned Bits = 0;
    llvm::StringRef Suffix = Type.drop_front(4);
    if (!Suffix.empty() && !Suffix.getAsInteger(10, Bits) && Bits >= 8 &&
        Bits <= 248 && Bits % 8 == 0) {
      return {AbiFormalKind::NarrowUint, Bits};
    }
    return {};
  }
  if (Type.starts_with("bytes") && Type != "bytes32" &&
      Type != "bytes") {
    unsigned Bytes = 0;
    llvm::StringRef Suffix = Type.drop_front(5);
    if (!Suffix.empty() && !Suffix.getAsInteger(10, Bytes) && Bytes >= 1 &&
        Bytes <= 31) {
      return {AbiFormalKind::FixedBytes, Bytes};
    }
  }
  return {};
}

llvm::APInt allowedBitsMask(const AbiFormalGuardType &Type) {
  switch (Type.Kind) {
  case AbiFormalKind::Address:
    return llvm::APInt::getLowBitsSet(kWordBits, 160);
  case AbiFormalKind::Bool:
    return llvm::APInt::getLowBitsSet(kWordBits, 1);
  case AbiFormalKind::NarrowUint:
    return llvm::APInt::getLowBitsSet(kWordBits, Type.Width);
  case AbiFormalKind::FixedBytes:
    return llvm::APInt::getHighBitsSet(kWordBits, Type.Width * 8);
  case AbiFormalKind::Unknown:
    break;
  }
  return llvm::APInt(kWordBits, 0);
}

bool matchesArgWord(const ExprPtr &Expr, llvm::StringRef ArgName,
                    const AbiFormalGuardType &Type) {
  switch (Type.Kind) {
  case AbiFormalKind::Address:
    return matchAddressWordExpr(Expr, ArgName);
  case AbiFormalKind::Bool:
    return matchBoolWordExpr(Expr, ArgName);
  case AbiFormalKind::NarrowUint:
    return matchNarrowUintWordExpr(Expr, ArgName, Type.Width);
  case AbiFormalKind::FixedBytes:
    return matchBytesWordExpr(Expr, ArgName, Type.Width);
  case AbiFormalKind::Unknown:
    return false;
  }
  return false;
}

bool isTautologicalConditionForArg(const ExprPtr &Condition,
                                   llvm::StringRef ArgName,
                                   const AbiFormalGuardType &Type) {
  if (Condition == nullptr || Type.Kind == AbiFormalKind::Unknown) {
    return false;
  }
  const auto *Cmp = std::get_if<BinaryExpr>(&Condition->Node);
  if (Cmp == nullptr) {
    return false;
  }
  const std::string &Op = Cmp->Operator;
  const ExprPtr &LHS = Cmp->Left;
  const ExprPtr &RHS = Cmp->Right;
  const llvm::APInt AllowedMask = allowedBitsMask(Type);
  const llvm::APInt ZeroMask = ~AllowedMask;

  auto MatchMaskedZero = [&](const ExprPtr &Expr) -> bool {
    const auto *And = Expr == nullptr
                          ? nullptr
                          : std::get_if<BinaryExpr>(&Expr->Node);
    if (And == nullptr || And->Operator != "&") {
      return false;
    }
    if (matchesArgWord(And->Left, ArgName, Type)) {
      std::optional<llvm::APInt> Mask = evalConstExpr(And->Right);
      return Mask.has_value() && *Mask == ZeroMask;
    }
    if (matchesArgWord(And->Right, ArgName, Type)) {
      std::optional<llvm::APInt> Mask = evalConstExpr(And->Left);
      return Mask.has_value() && *Mask == ZeroMask;
    }
    return false;
  };
  auto MatchWordAndAllowedMask = [&](const ExprPtr &Expr) -> bool {
    const auto *And = Expr == nullptr
                          ? nullptr
                          : std::get_if<BinaryExpr>(&Expr->Node);
    if (And == nullptr || And->Operator != "&") {
      return false;
    }
    if (matchesArgWord(And->Left, ArgName, Type)) {
      std::optional<llvm::APInt> Mask = evalConstExpr(And->Right);
      return Mask.has_value() && *Mask == AllowedMask;
    }
    if (matchesArgWord(And->Right, ArgName, Type)) {
      std::optional<llvm::APInt> Mask = evalConstExpr(And->Left);
      return Mask.has_value() && *Mask == AllowedMask;
    }
    return false;
  };
  auto MatchShiftZero = [&](const ExprPtr &Expr) -> bool {
    const auto *Shift = Expr == nullptr
                            ? nullptr
                            : std::get_if<BinaryExpr>(&Expr->Node);
    if (Shift == nullptr || Shift->Operator != ">>" ||
        !matchesArgWord(Shift->Left, ArgName, Type)) {
      return false;
    }
    std::optional<llvm::APInt> ShiftValue = evalConstExpr(Shift->Right);
    if (!ShiftValue.has_value()) {
      return false;
    }
    if (Type.Kind == AbiFormalKind::FixedBytes) {
      return false;
    }
    if (ShiftValue->getActiveBits() > 32) {
      return true;
    }
    uint64_t ShiftAmount = ShiftValue->getZExtValue();
    return ShiftAmount >= Type.Width;
  };

  if (Op == "==") {
    if (isZeroConstExpr(LHS) && MatchMaskedZero(RHS)) {
      return true;
    }
    if (isZeroConstExpr(RHS) && MatchMaskedZero(LHS)) {
      return true;
    }
    if (isZeroConstExpr(LHS) && MatchShiftZero(RHS)) {
      return true;
    }
    if (isZeroConstExpr(RHS) && MatchShiftZero(LHS)) {
      return true;
    }
    if (matchesArgWord(LHS, ArgName, Type) &&
        MatchWordAndAllowedMask(RHS)) {
      return true;
    }
    if (matchesArgWord(RHS, ArgName, Type) &&
        MatchWordAndAllowedMask(LHS)) {
      return true;
    }
    return false;
  }
  if (Type.Kind == AbiFormalKind::FixedBytes) {
    return false;
  }
  if (Op == "<" || Op == "<=" || Op == ">" || Op == ">=") {
    const bool ArgOnLeft = matchesArgWord(LHS, ArgName, Type);
    const bool ArgOnRight = matchesArgWord(RHS, ArgName, Type);
    if (ArgOnLeft == ArgOnRight) {
      return false;
    }
    std::optional<llvm::APInt> Bound =
        evalConstExpr(ArgOnLeft ? RHS : LHS);
    if (!Bound.has_value()) {
      return false;
    }
    const llvm::APInt Limit = llvm::APInt::getOneBitSet(kWordBits, Type.Width);
    const llvm::APInt MaxValue = Limit - 1;
    if (ArgOnLeft) {
      if (Op == "<") {
        return Bound->uge(Limit);
      }
      if (Op == "<=") {
        return Bound->uge(MaxValue);
      }
      return false;
    }
    if (Op == ">") {
      return Bound->uge(Limit);
    }
    if (Op == ">=") {
      return Bound->uge(MaxValue);
    }
    return false;
  }
  return false;
}

// True only for a plain "require(cond);" (no message/custom error) whose
// condition is a tautological width/mask re-check of an already typed formal
// ABI parameter on a public/external entry.  Solidity's ABI decoder has
// already enforced that invariant on the formal parameter.
bool isTautologicalAbiParamGuard(const RequireStatement &Req) {
  if (!Req.Arguments.empty() || Req.Condition == nullptr) {
    return false;
  }
  const BodyBuilderContext &Context = currentContext();
  if (!Context.IsAbiEntry || Context.ArgumentNames == nullptr ||
      Context.ParameterTypes == nullptr) {
    return false;
  }
  const std::vector<std::string> &ArgNames = *Context.ArgumentNames;
  for (const std::string &Name : ArgNames) {
    if (Name.empty()) {
      continue;
    }
    auto It = Context.ParameterTypes->find(Name);
    if (It == Context.ParameterTypes->end()) {
      continue;
    }
    AbiFormalGuardType Type = parseGuardType(It->second);
    if (Type.Kind == AbiFormalKind::Unknown) {
      continue;
    }
    if (isTautologicalConditionForArg(Req.Condition, Name, Type)) {
      return true;
    }
  }
  return false;
}

} // namespace


void renderStructuredNode(const StructuredTree &Tree,
                          const std::vector<BodyBuilder::Payload> &Payloads,
                          structuring::NodeId Id,
                          Block &Out,
                          RenderControlContext Ctx) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return;
  }

  switch (Node->Kind) {
  case StructuredNodeKind::Sequence:
    for (structuring::NodeId Child : Node->Children) {
      renderStructuredNode(Tree, Payloads, Child, Out, Ctx);
    }
    break;
  case StructuredNodeKind::Label:
    Out.Statements.push_back(commentStmt("// block_" +
                                         std::to_string(Node->Block) + ":"));
    break;
  case StructuredNodeKind::BasicBlock:
    for (PayloadRef Ref : Node->Statements) {
      if (const Statement *Stmt = payloadStatement(Payloads, Ref)) {
        Out.Statements.push_back(*Stmt);
      }
    }
    break;
  case StructuredNodeKind::If:
  {
    IfStatement If;
    If.Condition =
        structuredConditionExpr(Payloads, *Node, Ctx.IndicatorNames);
    If.Then = makeBlock(Block{});
    if (Node->Children.empty() &&
        (Node->Then != InvalidNodeId || Node->Else != InvalidNodeId)) {
      renderStructuredNode(Tree, Payloads, Node->Then, *If.Then, Ctx);
      if (Node->Else != InvalidNodeId) {
        If.Else = makeBlock(Block{});
        renderStructuredNode(Tree, Payloads, Node->Else, *If.Else, Ctx);
      }
    } else {
      for (structuring::NodeId Child : Node->Children) {
        renderStructuredNode(Tree, Payloads, Child, *If.Then, Ctx);
      }
    }

    // "if (cond) { revert(); } else { body }" is the recovered form of
    // "require(!cond); body".  Fold it when exactly one branch is a pure guard
    // revert, so the guard reads like the original Solidity instead of an if
    // with an empty continuation branch.
    std::optional<RequireStatement> ThenGuard =
        guardRevertRequire(If.Then, If.Condition);
    // "if (cond) { body } else { revert(); }" is "require(cond); body": the
    // guard helper negates the condition it is given, so hand it the negated
    // condition to get the un-negated require back.
    std::optional<RequireStatement> ElseGuard =
        guardRevertRequire(If.Else, negateConditionExpr(If.Condition));
    if (ThenGuard.has_value() && !ElseGuard.has_value()) {
      if (!isTautologicalAbiParamGuard(*ThenGuard)) {
        Out.Statements.push_back(makeStmt(std::move(*ThenGuard)));
      }
      if (If.Else != nullptr) {
        for (const Statement &Stmt : If.Else->Statements) {
          Out.Statements.push_back(Stmt);
        }
      }
      break;
    }
    if (ElseGuard.has_value() && !ThenGuard.has_value()) {
      if (!isTautologicalAbiParamGuard(*ElseGuard)) {
        Out.Statements.push_back(makeStmt(std::move(*ElseGuard)));
      }
      for (const Statement &Stmt : If.Then->Statements) {
        Out.Statements.push_back(Stmt);
      }
      break;
    }
    // A rendered empty continuation branch (`else { }`) carries no statements
    // and no block/goto anchors; omit it instead of printing a no-op else.
    if (If.Else != nullptr && If.Else->Statements.empty()) {
      If.Else.reset();
    }
    Out.Statements.push_back(makeStmt(std::move(If)));
    break;
  }
  case StructuredNodeKind::Switch:
  {
    RenderControlContext SwitchCtx = Ctx;
    SwitchCtx.InSwitch = true;
    bool isBoolValuedExpr(const ExprPtr &Expr);
    auto ClonePayloadExpr = [](const Expression &Source, PayloadRef Ref) {
      ExprPtr Result = std::make_shared<Expression>(Source);
      if (currentContext().ExprRoles != nullptr) {
        currentContext().ExprRoles->erase(Result.get());
        if (currentContext().PayloadRootRoles != nullptr) {
          auto It = currentContext().PayloadRootRoles->find(Ref.Id);
          if (It != currentContext().PayloadRootRoles->end()) {
            currentContext().ExprRoles->emplace(Result.get(), It->second);
          }
        }
      }
      return Result;
    };
    if (Node->Children.empty() &&
        (!Node->StructuredCases.empty() || Node->Default != InvalidNodeId)) {
      const Expression *CondExpr =
          payloadExpression(Payloads, Node->Condition);
      ExprPtr CondBase;
      if (CondExpr != nullptr) {
        CondBase = ClonePayloadExpr(*CondExpr, Node->Condition);
      }
      if (CondExpr != nullptr &&
          !std::holds_alternative<TodoConditionExpr>(CondExpr->Node) &&
          !containsUnresolvedValue(CondBase)) {
        if (Node->StructuredCases.empty()) {
          renderStructuredNode(Tree, Payloads, Node->Default, Out,
                               SwitchCtx);
          break;
        }
        const bool CondIsBool = isBoolValuedExpr(CondBase);
        bool AllCasesResolvable = true;
        for (const auto &Case : Node->StructuredCases) {
          const Expression *CaseVal =
              payloadExpression(Payloads, Case.Value);
          if (CaseVal == nullptr ||
              containsUnresolvedValue(
                  ClonePayloadExpr(*CaseVal, Case.Value))) {
            AllCasesResolvable = false;
            break;
          }
          if (CondIsBool) {
            const auto *Lit =
                std::get_if<LiteralExpr>(&CaseVal->Node);
            if (Lit == nullptr ||
                (Lit->Text != "0" && Lit->Text != "false" &&
                 Lit->Text != "1" && Lit->Text != "true")) {
              AllCasesResolvable = false;
              break;
            }
          }
        }
        if (AllCasesResolvable) {
          IfStatement Chain;
          bool HasChain = false;
          for (std::size_t I = Node->StructuredCases.size(); I-- > 0;) {
            const auto &Case = Node->StructuredCases[I];
            const Expression *CaseVal =
                payloadExpression(Payloads, Case.Value);
            ExprPtr CaseExpr = ClonePayloadExpr(*CaseVal, Case.Value);
            if (CondIsBool) {
              const auto *Lit =
                  std::get_if<LiteralExpr>(&CaseVal->Node);
              const bool IsTrue =
                  Lit != nullptr &&
                  (Lit->Text == "1" || Lit->Text == "true");
              CaseExpr = makeExpr(
                  LiteralExpr{IsTrue ? "true" : "false", ""});
            }
            IfStatement If;
            If.Condition = makeExpr(BinaryExpr{
                CondBase, "==", CaseExpr, 100});
            If.Then = makeBlock(Block{});
            renderStructuredNode(Tree, Payloads, Case.Body, *If.Then,
                                 SwitchCtx);
            if (I + 1 == Node->StructuredCases.size()) {
              if (Node->Default != InvalidNodeId) {
                If.Else = makeBlock(Block{});
                renderStructuredNode(Tree, Payloads, Node->Default,
                                     *If.Else, SwitchCtx);
                if (If.Else != nullptr && If.Else->Statements.empty()) {
                  If.Else.reset();
                }
              }
            } else {
              If.Else = makeBlock(Block{});
              If.Else->Statements.push_back(
                  makeStmt(std::move(Chain)));
            }
            Chain = std::move(If);
            HasChain = true;
          }
          if (HasChain) {
            Out.Statements.push_back(makeStmt(std::move(Chain)));
            break;
          }
        }
      }
    }
    Block Inner;
    Inner.Statements.push_back(commentStmt("/* TODO: switch " +
                                           payloadDebugText(Payloads, Node->Condition) +
                                           " */"));
    if (Node->Children.empty() &&
        (!Node->StructuredCases.empty() || Node->Default != InvalidNodeId)) {
      for (const auto &Case : Node->StructuredCases) {
        Inner.Statements.push_back(commentStmt("/* case " +
                                               payloadDebugText(Payloads, Case.Value) +
                                               " */"));
        renderStructuredNode(Tree, Payloads, Case.Body, Inner,
                             SwitchCtx);
      }
      if (Node->Default != InvalidNodeId) {
        Inner.Statements.push_back(commentStmt("/* default */"));
        renderStructuredNode(Tree, Payloads, Node->Default, Inner,
                             SwitchCtx);
      }
    } else {
      for (structuring::NodeId Child : Node->Children) {
        renderStructuredNode(Tree, Payloads, Child, Inner, SwitchCtx);
      }
    }
    Out.Statements.push_back(makeStmt(BlockStatement{makeBlock(std::move(Inner))}));
    break;
  }
  case StructuredNodeKind::Goto:
    Out.Statements.push_back(commentStmt("// goto block_" +
                                         std::to_string(Node->Target)));
    break;
  case StructuredNodeKind::SetIndicator: {
    ExprPtr Target = makeExpr(IdentifierExpr{
        indicatorVarName(Ctx.IndicatorNames, Node->IndicatorVar)});
    ExprPtr Value =
        makeExpr(LiteralExpr{std::to_string(Node->IndicatorValue), ""});
    Out.Statements.push_back(makeStmt(ExpressionStatement{
        makeExpr(AssignmentExpr{std::move(Target), "=", std::move(Value)})}));
    break;
  }
  case StructuredNodeKind::Return: {
    // A non-void function must never receive a synthesized bare `return;`
    // (empty ret void blocks, SAILR synthetic Return nodes, ...).
    if (!isVoidSolidityFunction(currentContext().ReturnTypes)) {
      break;
    }
    const Statement *Last = nullptr;
    for (auto It = Out.Statements.rbegin(); It != Out.Statements.rend();
         ++It) {
      if (!std::holds_alternative<CommentStatement>(It->Node)) {
        Last = &*It;
        break;
      }
    }
    if (Last == nullptr || !isUnconditionalExitStatement(*Last)) {
      Out.Statements.push_back(makeStmt(ReturnStatement{nullptr}));
    }
    break;
  }
  case StructuredNodeKind::Unreachable:
    if (Ctx.InIndicatorFallback) {
      const Statement *Last = nullptr;
      for (auto It = Out.Statements.rbegin(); It != Out.Statements.rend();
           ++It) {
        if (!std::holds_alternative<CommentStatement>(It->Node)) {
          Last = &*It;
          break;
        }
      }
      if (Last == nullptr || !isUnconditionalExitStatement(*Last)) {
        Out.Statements.push_back(makeStmt(RevertStatement{nullptr, {}, ""}));
      }
    }
    break;
  case StructuredNodeKind::Break: {
    if (Ctx.InSwitch) {
      // Solidity renders switches as if/else chains (or plain blocks): a
      // plain break that exits the switch is a natural arm exit, and emitting
      // `break;` here would break an enclosing loop instead.
      if (Node->Target != structuring::InvalidBlockId) {
        Out.Statements.push_back(commentStmt(
            "// goto block_" + std::to_string(Node->Target)));
      }
      break;
    }
    if (Ctx.InLoop &&
        (Node->Target == structuring::InvalidBlockId ||
         Ctx.LoopBreakTarget == structuring::InvalidBlockId ||
         Node->Target == Ctx.LoopBreakTarget)) {
      Out.Statements.push_back(makeStmt(BreakStatement{}));
    } else if (Node->Target != structuring::InvalidBlockId) {
      // A distinct targeted break is a goto in C/Wasm/CF-GKAT.  Solidity has
      // no goto, so keep the target explicit instead of folding it into a
      // plain break (which would target the wrong exit).
      Out.Statements.push_back(commentStmt(
          "// goto block_" + std::to_string(Node->Target)));
    }
    break;
  }
  case StructuredNodeKind::Continue:
    if (Ctx.InLoop) {
      Out.Statements.push_back(makeStmt(ContinueStatement{}));
    } else if (Node->Target != structuring::InvalidBlockId) {
      // A Continue outside any loop is a CF-GKAT goto; never drop it silently
      // when the fallback could not lower it.
      Out.Statements.push_back(commentStmt(
          "// goto block_" + std::to_string(Node->Target)));
    }
    break;
  case StructuredNodeKind::While:
  {
    RenderControlContext LoopCtx = Ctx;
    LoopCtx.InLoop = true;
    LoopCtx.InSwitch = false;
    LoopCtx.LoopBreakTarget = Node->BreakTarget;
    WhileStatement While;
    While.Condition =
        structuredConditionExpr(Payloads, *Node, Ctx.IndicatorNames);
    While.Body = makeBlock(Block{});
    if (Node->Body != InvalidNodeId) {
      renderStructuredNode(Tree, Payloads, Node->Body, *While.Body, LoopCtx);
    } else {
      for (structuring::NodeId Child : Node->Children) {
        renderStructuredNode(Tree, Payloads, Child, *While.Body, LoopCtx);
      }
    }
    Out.Statements.push_back(makeStmt(std::move(While)));
    break;
  }
  case StructuredNodeKind::DoWhile:
  {
    RenderControlContext LoopCtx = Ctx;
    LoopCtx.InLoop = true;
    LoopCtx.InSwitch = false;
    LoopCtx.LoopBreakTarget = Node->BreakTarget;
    DoWhileStatement DoWhile;
    Block Body;
    if (Node->Body != InvalidNodeId) {
      renderStructuredNode(Tree, Payloads, Node->Body, Body, LoopCtx);
    } else {
      for (structuring::NodeId Child : Node->Children) {
        renderStructuredNode(Tree, Payloads, Child, Body, LoopCtx);
      }
    }
    DoWhile.Body = std::make_shared<Statement>(
        makeStmt(BlockStatement{makeBlock(std::move(Body))}));
    DoWhile.Condition =
        structuredConditionExpr(Payloads, *Node, Ctx.IndicatorNames);
    Out.Statements.push_back(makeStmt(std::move(DoWhile)));
    break;
  }
  case StructuredNodeKind::InfiniteLoop:
  {
    RenderControlContext LoopCtx = Ctx;
    LoopCtx.InLoop = true;
    LoopCtx.InSwitch = false;
    LoopCtx.LoopBreakTarget = Node->BreakTarget;
    if (Node->IsIndicatorFallback) {
      Out.Statements.push_back(commentStmt("// notdec: cfg-indicator-fallback"));
      LoopCtx.InIndicatorFallback = true;
    }
    WhileStatement While;
    While.Condition = makeExpr(LiteralExpr{"true", ""});
    While.Body = makeBlock(Block{});
    if (Node->Body != InvalidNodeId) {
      renderStructuredNode(Tree, Payloads, Node->Body, *While.Body, LoopCtx);
    } else {
      for (structuring::NodeId Child : Node->Children) {
        renderStructuredNode(Tree, Payloads, Child, *While.Body, LoopCtx);
      }
    }
    Out.Statements.push_back(makeStmt(std::move(While)));
    break;
  }
  }
}

void renderStructuredNode(const StructuredTree &Tree,
                          const std::vector<BodyBuilder::Payload> &Payloads,
                          structuring::NodeId Id,
                          Block &Out,
                          bool InLoop,
                          const IndicatorVarNameMap *IndicatorNames) {
  RenderControlContext Ctx;
  Ctx.InLoop = InLoop;
  Ctx.IndicatorNames = IndicatorNames;
  renderStructuredNode(Tree, Payloads, Id, Out, Ctx);
}

} // namespace notdec::backend::solidity::detail
