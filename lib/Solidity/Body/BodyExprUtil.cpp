#include "BodyBuilderInternal.h"

namespace notdec::backend::solidity::detail {



PayloadRef addPayload(std::vector<BodyBuilder::Payload> &Payloads,
                      BodyBuilder::Payload Payload) {
  Payloads.push_back(std::move(Payload));
  return PayloadRef{Payloads.size() - 1};
}


ExprPtr makeExpr(ExpressionNode Node) {
  ExprPtr Result = std::make_shared<Expression>(Expression{std::move(Node)});
  // A recycled heap address must not inherit a role from a freed expression.
  if (currentContext().ExprRoles != nullptr) {
    currentContext().ExprRoles->erase(Result.get());
  }
  return Result;
}


BlockPtr makeBlock(Block BlockValue) {
  return std::make_shared<Block>(std::move(BlockValue));
}


Statement makeStmt(StatementNode Node) { return Statement{std::move(Node)}; }


Statement commentStmt(std::string Text) {
  return makeStmt(CommentStatement{std::move(Text)});
}


bool isIdentifierChar(char C) {
  return std::isalnum(static_cast<unsigned char>(C)) || C == '_';
}


// A name the Solidity printer can emit verbatim.  LLVM SSA names may start
// with a digit or contain '.', and those are left to the by-name fallbacks
// instead of being declared as locals.
bool isIdentifierName(llvm::StringRef Name) {
  if (Name.empty() ||
      std::isdigit(static_cast<unsigned char>(Name.front()))) {
    return false;
  }
  for (char C : Name) {
    if (!isIdentifierChar(C)) {
      return false;
    }
  }
  return true;
}


std::string copiedVVarName(llvm::StringRef SourceName, VVarId Copy) {
  return (SourceName + "_copy" + std::to_string(Copy)).str();
}


std::string replaceIdentifierText(
    std::string Text,
    const std::vector<std::pair<std::string, std::string>> &Copies) {
  for (const auto &Copy : Copies) {
    llvm::StringRef From = Copy.first;
    llvm::StringRef To = Copy.second;
    if (From.empty() || From == To) {
      continue;
    }
    std::size_t Pos = 0;
    while ((Pos = Text.find(From.str(), Pos)) != std::string::npos) {
      bool HasLeft = Pos > 0 && isIdentifierChar(Text[Pos - 1]);
      std::size_t End = Pos + From.size();
      bool HasRight = End < Text.size() && isIdentifierChar(Text[End]);
      if (HasLeft || HasRight) {
        Pos = End;
        continue;
      }
      Text.replace(Pos, From.size(), To.str());
      Pos += To.size();
    }
  }
  return Text;
}


NamedArgument rewriteNamedArgument(
    const NamedArgument &Arg,
    const std::vector<std::pair<std::string, std::string>> &Copies) {
  return NamedArgument{Arg.Name, rewriteExpr(Arg.Value, Copies)};
}


std::vector<ExprPtr> rewriteExprs(
    const std::vector<ExprPtr> &Exprs,
    const std::vector<std::pair<std::string, std::string>> &Copies) {
  std::vector<ExprPtr> Result;
  Result.reserve(Exprs.size());
  for (const ExprPtr &Expr : Exprs) {
    Result.push_back(rewriteExpr(Expr, Copies));
  }
  return Result;
}


std::vector<NamedArgument> rewriteNamedArguments(
    const std::vector<NamedArgument> &Args,
    const std::vector<std::pair<std::string, std::string>> &Copies) {
  std::vector<NamedArgument> Result;
  Result.reserve(Args.size());
  for (const NamedArgument &Arg : Args) {
    Result.push_back(rewriteNamedArgument(Arg, Copies));
  }
  return Result;
}


Expression rewriteExpression(
    const Expression &Expr,
    const std::vector<std::pair<std::string, std::string>> &Copies) {
  return std::visit([&](const auto &Node) -> Expression {
    using T = std::decay_t<decltype(Node)>;
    if constexpr (std::is_same_v<T, IdentifierExpr>) {
      std::string Name = Node.Name;
      for (const auto &Copy : Copies) {
        if (Name == Copy.first) {
          Name = Copy.second;
          break;
        }
      }
      return Expression{IdentifierExpr{std::move(Name)}};
    } else if constexpr (std::is_same_v<T, UnresolvedValueExpr>) {
      return Expression{UnresolvedValueExpr{
          replaceIdentifierText(Node.Text, Copies)}};
    } else if constexpr (std::is_same_v<T, TodoConditionExpr>) {
      return Expression{TodoConditionExpr{
          replaceIdentifierText(Node.Text, Copies)}};
    } else if constexpr (std::is_same_v<T, MemberAccessExpr>) {
      return Expression{MemberAccessExpr{rewriteExpr(Node.Base, Copies),
                                         Node.Member}};
    } else if constexpr (std::is_same_v<T, IndexAccessExpr>) {
      return Expression{IndexAccessExpr{rewriteExpr(Node.Base, Copies),
                                        rewriteExpr(Node.Index, Copies)}};
    } else if constexpr (std::is_same_v<T, IndexRangeAccessExpr>) {
      return Expression{IndexRangeAccessExpr{rewriteExpr(Node.Base, Copies),
                                             rewriteExpr(Node.Start, Copies),
                                             rewriteExpr(Node.End, Copies)}};
    } else if constexpr (std::is_same_v<T, FunctionCallOptionsExpr>) {
      return Expression{FunctionCallOptionsExpr{
          rewriteExpr(Node.Callee, Copies),
          rewriteNamedArguments(Node.Options, Copies)}};
    } else if constexpr (std::is_same_v<T, UnaryExpr>) {
      return Expression{UnaryExpr{Node.Operator,
                                  rewriteExpr(Node.Operand, Copies),
                                  Node.Prefix, Node.Precedence}};
    } else if constexpr (std::is_same_v<T, BinaryExpr>) {
      return Expression{BinaryExpr{rewriteExpr(Node.Left, Copies),
                                   Node.Operator,
                                   rewriteExpr(Node.Right, Copies),
                                   Node.Precedence,
                                   Node.ParenthesizeLeftOnEqual,
                                   Node.ParenthesizeRightOnEqual}};
    } else if constexpr (std::is_same_v<T, ConditionalExpr>) {
      return Expression{ConditionalExpr{rewriteExpr(Node.Condition, Copies),
                                        rewriteExpr(Node.TrueValue, Copies),
                                        rewriteExpr(Node.FalseValue, Copies)}};
    } else if constexpr (std::is_same_v<T, AssignmentExpr>) {
      return Expression{AssignmentExpr{rewriteExpr(Node.Left, Copies),
                                       Node.Operator,
                                       rewriteExpr(Node.Right, Copies)}};
    } else if constexpr (std::is_same_v<T, CallExpr>) {
      return Expression{CallExpr{rewriteExpr(Node.Callee, Copies),
                                 rewriteExprs(Node.Arguments, Copies),
                                 rewriteNamedArguments(Node.NamedArguments,
                                                       Copies)}};
    } else if constexpr (std::is_same_v<T, TupleExpr>) {
      return Expression{TupleExpr{rewriteExprs(Node.Elements, Copies)}};
    } else if constexpr (std::is_same_v<T, InlineArrayExpr>) {
      return Expression{InlineArrayExpr{rewriteExprs(Node.Elements, Copies)}};
    } else {
      return Expr;
    }
  }, Expr.Node);
}


ExprPtr rewriteExpr(
    const ExprPtr &Expr,
    const std::vector<std::pair<std::string, std::string>> &Copies) {
  if (!Expr) {
    return nullptr;
  }
  ExprPtr Result =
      std::make_shared<Expression>(rewriteExpression(*Expr, Copies));
  if (currentContext().ExprRoles != nullptr) {
    currentContext().ExprRoles->erase(Result.get());
  }
  copyExprRole(Expr.get(), Result.get());
  return Result;
}


BlockPtr rewriteBlockPtr(
    const BlockPtr &Body,
    const std::vector<std::pair<std::string, std::string>> &Copies) {
  if (!Body) {
    return nullptr;
  }
  Block Result;
  Result.Statements.reserve(Body->Statements.size());
  for (const Statement &Stmt : Body->Statements) {
    Result.Statements.push_back(rewriteStatement(Stmt, Copies));
  }
  return makeBlock(std::move(Result));
}


StmtPtr rewriteStmtPtr(
    const StmtPtr &Stmt,
    const std::vector<std::pair<std::string, std::string>> &Copies) {
  if (!Stmt) {
    return nullptr;
  }
  return std::make_shared<Statement>(rewriteStatement(*Stmt, Copies));
}


Statement rewriteStatement(
    const Statement &Stmt,
    const std::vector<std::pair<std::string, std::string>> &Copies) {
  return std::visit([&](const auto &Node) -> Statement {
    using T = std::decay_t<decltype(Node)>;
    if constexpr (std::is_same_v<T, CommentStatement>) {
      return Statement{CommentStatement{
          replaceIdentifierText(Node.Text, Copies)}};
    } else if constexpr (std::is_same_v<T, ReturnStatement>) {
      return makeStmt(ReturnStatement{rewriteExpr(Node.Value, Copies)});
    } else if constexpr (std::is_same_v<T, ExpressionStatement>) {
      return makeStmt(ExpressionStatement{rewriteExpr(Node.Value, Copies)});
    } else if constexpr (std::is_same_v<T, VariableDeclarationStatement>) {
      return makeStmt(VariableDeclarationStatement{
          Node.Variables, rewriteExpr(Node.InitialValue, Copies)});
    } else if constexpr (std::is_same_v<T, RevertStatement>) {
      return makeStmt(RevertStatement{
          rewriteExpr(Node.Error, Copies), rewriteExprs(Node.Arguments, Copies),
          Node.Comment});
    } else if constexpr (std::is_same_v<T, RequireStatement>) {
      return makeStmt(RequireStatement{
          rewriteExpr(Node.Condition, Copies),
          rewriteExprs(Node.Arguments, Copies)});
    } else if constexpr (std::is_same_v<T, EmitStatement>) {
      return makeStmt(EmitStatement{
          rewriteExpr(Node.Event, Copies), rewriteExprs(Node.Arguments, Copies),
          Node.Comment});
    } else if constexpr (std::is_same_v<T, IfStatement>) {
      return makeStmt(IfStatement{
          rewriteExpr(Node.Condition, Copies), rewriteBlockPtr(Node.Then, Copies),
          rewriteBlockPtr(Node.Else, Copies)});
    } else if constexpr (std::is_same_v<T, ForStatement>) {
      return makeStmt(ForStatement{
          rewriteStmtPtr(Node.Init, Copies), rewriteExpr(Node.Condition, Copies),
          rewriteExpr(Node.Loop, Copies), rewriteStmtPtr(Node.Body, Copies)});
    } else if constexpr (std::is_same_v<T, WhileStatement>) {
      return makeStmt(WhileStatement{
          rewriteExpr(Node.Condition, Copies), rewriteBlockPtr(Node.Body, Copies)});
    } else if constexpr (std::is_same_v<T, DoWhileStatement>) {
      return makeStmt(DoWhileStatement{
          rewriteStmtPtr(Node.Body, Copies),
          rewriteExpr(Node.Condition, Copies)});
    } else if constexpr (std::is_same_v<T, TryStatement>) {
      TryStatement Result = Node;
      Result.ExternalCall = rewriteExpr(Node.ExternalCall, Copies);
      Result.Body = rewriteBlockPtr(Node.Body, Copies);
      for (TryCatchClause &Catch : Result.Catches) {
        Catch.Body = rewriteBlockPtr(Catch.Body, Copies);
      }
      return makeStmt(std::move(Result));
    } else if constexpr (std::is_same_v<T, UncheckedBlockStatement>) {
      return makeStmt(UncheckedBlockStatement{
          rewriteBlockPtr(Node.Body, Copies)});
    } else if constexpr (std::is_same_v<T, BlockStatement>) {
      return makeStmt(BlockStatement{rewriteBlockPtr(Node.Body, Copies)});
    } else {
      return Statement{Node};
    }
  }, Stmt.Node);
}


BodyBuilder::Payload replaceIdentifiers(
    const BodyBuilder::Payload &Payload,
    const std::vector<std::pair<std::string, std::string>> &Copies) {
  return std::visit([&](const auto &Node) -> BodyBuilder::Payload {
    using T = std::decay_t<decltype(Node)>;
    if constexpr (std::is_same_v<T, Expression>) {
      return rewriteExpression(Node, Copies);
    } else {
      return rewriteStatement(Node, Copies);
    }
  }, Payload);
}


std::string expressionDebugText(const Expression &Expr) {
  return std::visit([](const auto &Node) -> std::string {
    using T = std::decay_t<decltype(Node)>;
    if constexpr (std::is_same_v<T, IdentifierExpr>) {
      return Node.Name;
    } else if constexpr (std::is_same_v<T, TypeNameExpr>) {
      return Node.Type.Name;
    } else if constexpr (std::is_same_v<T, LiteralExpr>) {
      if (Node.SubDenomination.empty()) {
        return Node.Text;
      }
      return Node.Text + " " + Node.SubDenomination;
    } else if constexpr (std::is_same_v<T, UnresolvedValueExpr>) {
      return "0 /* TODO: unresolved value: " + Node.Text + " */";
    } else if constexpr (std::is_same_v<T, TodoConditionExpr>) {
      return Node.Text;
    } else if constexpr (std::is_same_v<T, MemberAccessExpr>) {
      return exprDebugText(Node.Base) + "." + Node.Member;
    } else if constexpr (std::is_same_v<T, IndexAccessExpr>) {
      return exprDebugText(Node.Base) + "[" + exprDebugText(Node.Index) + "]";
    } else if constexpr (std::is_same_v<T, IndexRangeAccessExpr>) {
      return exprDebugText(Node.Base) + "[" + exprDebugText(Node.Start) + ":" +
             exprDebugText(Node.End) + "]";
    } else if constexpr (std::is_same_v<T, FunctionCallOptionsExpr>) {
      return exprDebugText(Node.Callee) + "{...}";
    } else if constexpr (std::is_same_v<T, UnaryExpr>) {
      if (Node.Prefix) {
        return Node.Operator + exprDebugText(Node.Operand);
      }
      return exprDebugText(Node.Operand) + Node.Operator;
    } else if constexpr (std::is_same_v<T, BinaryExpr>) {
      return exprDebugText(Node.Left) + " " + Node.Operator + " " +
             exprDebugText(Node.Right);
    } else if constexpr (std::is_same_v<T, ConditionalExpr>) {
      return exprDebugText(Node.Condition) + " ? " +
             exprDebugText(Node.TrueValue) + " : " +
             exprDebugText(Node.FalseValue);
    } else if constexpr (std::is_same_v<T, AssignmentExpr>) {
      return exprDebugText(Node.Left) + " " + Node.Operator + " " +
             exprDebugText(Node.Right);
    } else if constexpr (std::is_same_v<T, CallExpr>) {
      return exprDebugText(Node.Callee) + "(...)";
    } else if constexpr (std::is_same_v<T, NewExpr>) {
      return "new " + Node.Type.Name;
    } else if constexpr (std::is_same_v<T, MetaTypeExpr>) {
      return "type(" + Node.Type.Name + ")";
    } else {
      return "expr";
    }
  }, Expr.Node);
}


std::string exprDebugText(const ExprPtr &Expr) {
  if (!Expr) {
    return "expr";
  }
  return expressionDebugText(*Expr);
}


std::string payloadDebugText(const std::vector<BodyBuilder::Payload> &Payloads,
                             PayloadRef Ref) {
  if (!Ref.isValid() || Ref.Id >= Payloads.size()) {
    return "unknown";
  }
  const BodyBuilder::Payload &Payload = Payloads[Ref.Id];
  return std::visit([](const auto &Node) -> std::string {
    using T = std::decay_t<decltype(Node)>;
    if constexpr (std::is_same_v<T, Expression>) {
      return expressionDebugText(Node);
    } else {
      if (const auto *Comment = std::get_if<CommentStatement>(&Node.Node)) {
        return Comment->Text;
      }
      return "stmt";
    }
  }, Payload);
}


const Expression *payloadExpression(
    const std::vector<BodyBuilder::Payload> &Payloads, PayloadRef Ref) {
  if (!Ref.isValid() || Ref.Id >= Payloads.size()) {
    return nullptr;
  }
  return std::get_if<Expression>(&Payloads[Ref.Id]);
}


ExprPtr conditionExpr(const std::vector<BodyBuilder::Payload> &Payloads,
                      const StructuredNode &Node) {
  if (const Expression *Condition =
          payloadExpression(Payloads, Node.Condition)) {
    ExprPtr Result = std::make_shared<Expression>(*Condition);
    if (currentContext().ExprRoles != nullptr) {
      currentContext().ExprRoles->erase(Result.get());
      if (currentContext().PayloadRootRoles != nullptr) {
        auto It = currentContext().PayloadRootRoles->find(Node.Condition.Id);
        if (It != currentContext().PayloadRootRoles->end()) {
          currentContext().ExprRoles->emplace(Result.get(), It->second);
        }
      }
    }
    if (Node.ConditionNegated) {
      Result = makeExpr(
          UnaryExpr{"!", std::move(Result), /*Prefix=*/true, 30});
    }
    return Result;
  }

  std::string Text = payloadDebugText(Payloads, Node.Condition);
  if (Node.ConditionNegated) {
    Text = "!(" + Text + ")";
  }
  std::string Comment = Text;
  std::string::size_type Pos = 0;
  while ((Pos = Comment.find("*/", Pos)) != std::string::npos) {
    Comment.replace(Pos, 2, "* /");
    Pos += 3;
  }
  return makeExpr(TodoConditionExpr{Comment});
}

namespace {

bool exprContainsRoleImpl(const Expression &Expr, ArithExprRole Role,
                          llvm::SmallPtrSet<const Expression *, 32> &Visited) {
  if (!Visited.insert(&Expr).second) {
    return false;
  }
  if (exprRoleOf(&Expr) == Role) {
    return true;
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
          return Node.Base != nullptr &&
                 exprContainsRoleImpl(*Node.Base, Role, Visited);
        } else if constexpr (std::is_same_v<T, IndexAccessExpr>) {
          return (Node.Base != nullptr &&
                  exprContainsRoleImpl(*Node.Base, Role, Visited)) ||
                 (Node.Index != nullptr &&
                  exprContainsRoleImpl(*Node.Index, Role, Visited));
        } else if constexpr (std::is_same_v<T, IndexRangeAccessExpr>) {
          return (Node.Base != nullptr &&
                  exprContainsRoleImpl(*Node.Base, Role, Visited)) ||
                 (Node.Start != nullptr &&
                  exprContainsRoleImpl(*Node.Start, Role, Visited)) ||
                 (Node.End != nullptr &&
                  exprContainsRoleImpl(*Node.End, Role, Visited));
        } else if constexpr (std::is_same_v<T, FunctionCallOptionsExpr>) {
          if (Node.Callee != nullptr &&
              exprContainsRoleImpl(*Node.Callee, Role, Visited)) {
            return true;
          }
          for (const NamedArgument &Option : Node.Options) {
            if (Option.Value != nullptr &&
                exprContainsRoleImpl(*Option.Value, Role, Visited)) {
              return true;
            }
          }
          return false;
        } else if constexpr (std::is_same_v<T, UnaryExpr>) {
          return Node.Operand != nullptr &&
                 exprContainsRoleImpl(*Node.Operand, Role, Visited);
        } else if constexpr (std::is_same_v<T, BinaryExpr>) {
          return (Node.Left != nullptr &&
                  exprContainsRoleImpl(*Node.Left, Role, Visited)) ||
                 (Node.Right != nullptr &&
                  exprContainsRoleImpl(*Node.Right, Role, Visited));
        } else if constexpr (std::is_same_v<T, ConditionalExpr>) {
          return (Node.Condition != nullptr &&
                  exprContainsRoleImpl(*Node.Condition, Role, Visited)) ||
                 (Node.TrueValue != nullptr &&
                  exprContainsRoleImpl(*Node.TrueValue, Role, Visited)) ||
                 (Node.FalseValue != nullptr &&
                  exprContainsRoleImpl(*Node.FalseValue, Role, Visited));
        } else if constexpr (std::is_same_v<T, AssignmentExpr>) {
          return (Node.Left != nullptr &&
                  exprContainsRoleImpl(*Node.Left, Role, Visited)) ||
                 (Node.Right != nullptr &&
                  exprContainsRoleImpl(*Node.Right, Role, Visited));
        } else if constexpr (std::is_same_v<T, CallExpr>) {
          if (Node.Callee != nullptr &&
              exprContainsRoleImpl(*Node.Callee, Role, Visited)) {
            return true;
          }
          for (const ExprPtr &Arg : Node.Arguments) {
            if (Arg != nullptr && exprContainsRoleImpl(*Arg, Role, Visited)) {
              return true;
            }
          }
          for (const NamedArgument &Arg : Node.NamedArguments) {
            if (Arg.Value != nullptr &&
                exprContainsRoleImpl(*Arg.Value, Role, Visited)) {
              return true;
            }
          }
          return false;
        } else if constexpr (std::is_same_v<T, TupleExpr> ||
                             std::is_same_v<T, InlineArrayExpr>) {
          for (const ExprPtr &Element : Node.Elements) {
            if (Element != nullptr &&
                exprContainsRoleImpl(*Element, Role, Visited)) {
              return true;
            }
          }
          return false;
        }
        return false;
      },
      Expr.Node);
}

} // namespace

bool exprContainsRole(const ExprPtr &Expr, ArithExprRole Role) {
  if (Expr == nullptr) {
    return false;
  }
  llvm::SmallPtrSet<const Expression *, 32> Visited;
  return exprContainsRoleImpl(*Expr, Role, Visited);
}


const Statement *payloadStatement(const std::vector<BodyBuilder::Payload> &Payloads,
                                  PayloadRef Ref) {
  if (!Ref.isValid() || Ref.Id >= Payloads.size()) {
    return nullptr;
  }
  return std::get_if<Statement>(&Payloads[Ref.Id]);
}


bool isTerminalStatement(const Statement &Stmt) {
  return std::visit([](const auto &Node) -> bool {
    using T = std::decay_t<decltype(Node)>;
    if constexpr (std::is_same_v<T, ReturnStatement> ||
                  std::is_same_v<T, RevertStatement> ||
                  std::is_same_v<T, RequireStatement>) {
      return true;
    } else if constexpr (std::is_same_v<T, ExpressionStatement>) {
      // __evm_return(offset, length) and __evm_revert(offset, length) execute
      // the EVM RETURN / REVERT opcodes inside their assembly bodies, so a
      // function ending in either escape is terminal and must not get a bogus
      // "recover remaining body" marker.
      if (Node.Value != nullptr) {
        if (const auto *Call = std::get_if<CallExpr>(&Node.Value->Node);
            Call != nullptr && Call->Callee != nullptr) {
          if (const auto *Callee =
                  std::get_if<IdentifierExpr>(&Call->Callee->Node);
              Callee != nullptr) {
            return Callee->Name == "__evm_return" ||
                   Callee->Name == "__evm_revert";
          }
        }
      }
      return false;
    } else if constexpr (std::is_same_v<T, BlockStatement> ||
                         std::is_same_v<T, UncheckedBlockStatement>) {
      return Node.Body != nullptr && !Node.Body->Statements.empty() &&
             isTerminalStatement(Node.Body->Statements.back());
    } else if constexpr (std::is_same_v<T, IfStatement>) {
      return Node.Then != nullptr && Node.Else != nullptr &&
             !Node.Then->Statements.empty() && !Node.Else->Statements.empty() &&
             isTerminalStatement(Node.Then->Statements.back()) &&
             isTerminalStatement(Node.Else->Statements.back());
    } else {
      return false;
    }
  }, Stmt.Node);
}

namespace {

bool identifierIsStorageVariable(const std::string &Name) {
  const StorageSlotMap *Slots = currentContext().StorageSlots;
  if (Slots == nullptr) {
    return false;
  }
  for (const auto &Entry : *Slots) {
    if (Entry.second.Name == Name) {
      return true;
    }
  }
  return false;
}

bool isSideEffectingBuiltinName(const std::string &Name) {
  return Name == "__evm_sstore" || Name == "__evm_call" ||
         Name == "__evm_callcode" || Name == "__evm_delegatecall" ||
         Name == "__evm_staticcall" || Name == "__evm_create" ||
         Name == "__evm_create2" || Name == "__evm_tstore" ||
         Name == "__evm_alloc" || Name == "__evm_finalize_alloc" ||
         Name == "__evm_mstore" || Name == "__evm_mstore8" ||
         Name == "__evm_returndatacopy" || Name == "__evm_codecopy" ||
         Name == "__evm_mcopy" || Name == "__evm_calldatacopy" ||
         Name == "selfdestruct";
}

// Exit duplication copies a straight-line terminal tail into a mutually
// exclusive branch, so duplicating EVM memory-local writes along the taken
// path is safe: only one arm executes.  Observable state effects (storage
// writes, calls, events, helper calls) must still block the copy.
bool isObservableSideEffectingBuiltinName(const std::string &Name) {
  if (!isSideEffectingBuiltinName(Name)) {
    return false;
  }
  return Name != "__evm_alloc" && Name != "__evm_finalize_alloc" &&
         Name != "__evm_mstore" && Name != "__evm_mstore8" &&
         Name != "__evm_returndatacopy" && Name != "__evm_codecopy" &&
         Name != "__evm_mcopy" && Name != "__evm_calldatacopy";
}

bool isSideEffectingMemberCall(const std::string &Member) {
  return Member == "call" || Member == "callcode" ||
         Member == "delegatecall" || Member == "staticcall" ||
         Member == "send" || Member == "transfer";
}

bool isRenderedHelperName(const std::string &Name) {
  const HelperRenderMap *Helpers = currentContext().Helpers;
  if (Helpers == nullptr) {
    return false;
  }
  for (const auto &Entry : *Helpers) {
    if (Entry.second.Name == Name) {
      return true;
    }
  }
  return false;
}

bool isStorageLValue(const ExprPtr &Expr) {
  if (Expr == nullptr) {
    return false;
  }
  // A write through an index always targets container state (or is treated
  // conservatively as observable); a direct identifier is state only when the
  // contract's storage slot map names it.
  if (std::holds_alternative<IndexAccessExpr>(Expr->Node)) {
    return true;
  }
  if (const auto *Identifier = std::get_if<IdentifierExpr>(&Expr->Node)) {
    return identifierIsStorageVariable(Identifier->Name);
  }
  if (const auto *Member = std::get_if<MemberAccessExpr>(&Expr->Node)) {
    return isStorageLValue(Member->Base);
  }
  if (const auto *Tuple = std::get_if<TupleExpr>(&Expr->Node)) {
    return std::any_of(Tuple->Elements.begin(), Tuple->Elements.end(),
                       [](const ExprPtr &Element) {
                         return isStorageLValue(Element);
                       });
  }
  return false;
}

bool isMutatingUnaryOperator(const std::string &Operator) {
  return Operator == "++" || Operator == "--" || Operator == "delete";
}

const Expression *unwrapCallCallee(const Expression *Callee) {
  while (Callee != nullptr) {
    const auto *Options = std::get_if<FunctionCallOptionsExpr>(&Callee->Node);
    if (Options == nullptr) {
      break;
    }
    Callee = Options->Callee.get();
  }
  return Callee;
}

bool expressionHasSideEffectImpl(
    const Expression &Expr,
    llvm::SmallPtrSet<const Expression *, 32> &Visited,
    bool IgnoreMemoryWrites);
bool statementHasSideEffectImpl(
    const Statement &Stmt,
    llvm::SmallPtrSet<const Expression *, 32> &Visited,
    bool IgnoreMemoryWrites);

bool exprPtrHasSideEffect(
    const ExprPtr &Expr,
    llvm::SmallPtrSet<const Expression *, 32> &Visited,
    bool IgnoreMemoryWrites) {
  return Expr != nullptr &&
         expressionHasSideEffectImpl(*Expr, Visited, IgnoreMemoryWrites);
}

bool blockPtrHasSideEffect(
    const BlockPtr &Body,
    llvm::SmallPtrSet<const Expression *, 32> &Visited,
    bool IgnoreMemoryWrites) {
  if (Body == nullptr) {
    return false;
  }
  for (const Statement &Stmt : Body->Statements) {
    if (statementHasSideEffectImpl(Stmt, Visited, IgnoreMemoryWrites)) {
      return true;
    }
  }
  return false;
}

bool callExprHasSideEffect(
    const CallExpr &Node,
    llvm::SmallPtrSet<const Expression *, 32> &Visited,
    bool IgnoreMemoryWrites) {
  const Expression *Callee = unwrapCallCallee(Node.Callee.get());
  if (Callee != nullptr) {
    if (const auto *Identifier = std::get_if<IdentifierExpr>(&Callee->Node)) {
      const bool SideEffecting =
          IgnoreMemoryWrites
              ? isObservableSideEffectingBuiltinName(Identifier->Name)
              : isSideEffectingBuiltinName(Identifier->Name);
      if (SideEffecting ||
          isRenderedHelperName(Identifier->Name)) {
        return true;
      }
    } else if (const auto *Member =
                   std::get_if<MemberAccessExpr>(&Callee->Node)) {
      if (isSideEffectingMemberCall(Member->Member)) {
        return true;
      }
    }
  }
  if (exprPtrHasSideEffect(Node.Callee, Visited, IgnoreMemoryWrites)) {
    return true;
  }
  for (const ExprPtr &Arg : Node.Arguments) {
    if (exprPtrHasSideEffect(Arg, Visited, IgnoreMemoryWrites)) {
      return true;
    }
  }
  for (const NamedArgument &Arg : Node.NamedArguments) {
    if (exprPtrHasSideEffect(Arg.Value, Visited, IgnoreMemoryWrites)) {
      return true;
    }
  }
  return false;
}

bool expressionHasSideEffectImpl(
    const Expression &Expr,
    llvm::SmallPtrSet<const Expression *, 32> &Visited,
    bool IgnoreMemoryWrites) {
  if (!Visited.insert(&Expr).second) {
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
          return exprPtrHasSideEffect(Node.Base, Visited, IgnoreMemoryWrites);
        } else if constexpr (std::is_same_v<T, IndexAccessExpr>) {
          return exprPtrHasSideEffect(Node.Base, Visited,
                                      IgnoreMemoryWrites) ||
                 exprPtrHasSideEffect(Node.Index, Visited,
                                      IgnoreMemoryWrites);
        } else if constexpr (std::is_same_v<T, IndexRangeAccessExpr>) {
          return exprPtrHasSideEffect(Node.Base, Visited,
                                      IgnoreMemoryWrites) ||
                 exprPtrHasSideEffect(Node.Start, Visited,
                                      IgnoreMemoryWrites) ||
                 exprPtrHasSideEffect(Node.End, Visited, IgnoreMemoryWrites);
        } else if constexpr (std::is_same_v<T, FunctionCallOptionsExpr>) {
          if (exprPtrHasSideEffect(Node.Callee, Visited,
                                   IgnoreMemoryWrites)) {
            return true;
          }
          for (const NamedArgument &Option : Node.Options) {
            if (exprPtrHasSideEffect(Option.Value, Visited,
                                     IgnoreMemoryWrites)) {
              return true;
            }
          }
          return false;
        } else if constexpr (std::is_same_v<T, UnaryExpr>) {
          if (isMutatingUnaryOperator(Node.Operator) &&
              isStorageLValue(Node.Operand)) {
            return true;
          }
          return exprPtrHasSideEffect(Node.Operand, Visited,
                                      IgnoreMemoryWrites);
        } else if constexpr (std::is_same_v<T, BinaryExpr>) {
          return exprPtrHasSideEffect(Node.Left, Visited,
                                      IgnoreMemoryWrites) ||
                 exprPtrHasSideEffect(Node.Right, Visited,
                                      IgnoreMemoryWrites);
        } else if constexpr (std::is_same_v<T, ConditionalExpr>) {
          return exprPtrHasSideEffect(Node.Condition, Visited,
                                      IgnoreMemoryWrites) ||
                 exprPtrHasSideEffect(Node.TrueValue, Visited,
                                      IgnoreMemoryWrites) ||
                 exprPtrHasSideEffect(Node.FalseValue, Visited,
                                      IgnoreMemoryWrites);
        } else if constexpr (std::is_same_v<T, AssignmentExpr>) {
          if (isStorageLValue(Node.Left)) {
            return true;
          }
          return exprPtrHasSideEffect(Node.Left, Visited,
                                      IgnoreMemoryWrites) ||
                 exprPtrHasSideEffect(Node.Right, Visited,
                                      IgnoreMemoryWrites);
        } else if constexpr (std::is_same_v<T, CallExpr>) {
          return callExprHasSideEffect(Node, Visited, IgnoreMemoryWrites);
        } else if constexpr (std::is_same_v<T, TupleExpr> ||
                             std::is_same_v<T, InlineArrayExpr>) {
          for (const ExprPtr &Element : Node.Elements) {
            if (exprPtrHasSideEffect(Element, Visited, IgnoreMemoryWrites)) {
              return true;
            }
          }
          return false;
        }
        return false;
      },
      Expr.Node);
}

bool statementHasSideEffectImpl(
    const Statement &Stmt,
    llvm::SmallPtrSet<const Expression *, 32> &Visited,
    bool IgnoreMemoryWrites) {
  return std::visit(
      [&](const auto &Node) -> bool {
        using T = std::decay_t<decltype(Node)>;
        if constexpr (std::is_same_v<T, CommentStatement> ||
                      std::is_same_v<T, BreakStatement> ||
                      std::is_same_v<T, ContinueStatement>) {
          return false;
        } else if constexpr (std::is_same_v<T, EmitStatement> ||
                             std::is_same_v<T, AssemblyStatement>) {
          return true;
        } else if constexpr (std::is_same_v<T, ReturnStatement> ||
                             std::is_same_v<T, ExpressionStatement>) {
          return exprPtrHasSideEffect(Node.Value, Visited,
                                      IgnoreMemoryWrites);
        } else if constexpr (std::is_same_v<T, VariableDeclarationStatement>) {
          return exprPtrHasSideEffect(Node.InitialValue, Visited,
                                      IgnoreMemoryWrites);
        } else if constexpr (std::is_same_v<T, RevertStatement>) {
          if (exprPtrHasSideEffect(Node.Error, Visited, IgnoreMemoryWrites)) {
            return true;
          }
          for (const ExprPtr &Arg : Node.Arguments) {
            if (exprPtrHasSideEffect(Arg, Visited, IgnoreMemoryWrites)) {
              return true;
            }
          }
          return false;
        } else if constexpr (std::is_same_v<T, RequireStatement>) {
          if (exprPtrHasSideEffect(Node.Condition, Visited,
                                   IgnoreMemoryWrites)) {
            return true;
          }
          for (const ExprPtr &Arg : Node.Arguments) {
            if (exprPtrHasSideEffect(Arg, Visited, IgnoreMemoryWrites)) {
              return true;
            }
          }
          return false;
        } else if constexpr (std::is_same_v<T, IfStatement>) {
          return exprPtrHasSideEffect(Node.Condition, Visited,
                                      IgnoreMemoryWrites) ||
                 blockPtrHasSideEffect(Node.Then, Visited,
                                       IgnoreMemoryWrites) ||
                 blockPtrHasSideEffect(Node.Else, Visited,
                                       IgnoreMemoryWrites);
        } else if constexpr (std::is_same_v<T, ForStatement>) {
          if (Node.Init != nullptr &&
              statementHasSideEffectImpl(*Node.Init, Visited,
                                         IgnoreMemoryWrites)) {
            return true;
          }
          if (exprPtrHasSideEffect(Node.Condition, Visited,
                                   IgnoreMemoryWrites) ||
              exprPtrHasSideEffect(Node.Loop, Visited, IgnoreMemoryWrites)) {
            return true;
          }
          return Node.Body != nullptr &&
                 statementHasSideEffectImpl(*Node.Body, Visited,
                                            IgnoreMemoryWrites);
        } else if constexpr (std::is_same_v<T, WhileStatement>) {
          return exprPtrHasSideEffect(Node.Condition, Visited,
                                      IgnoreMemoryWrites) ||
                 blockPtrHasSideEffect(Node.Body, Visited,
                                       IgnoreMemoryWrites);
        } else if constexpr (std::is_same_v<T, DoWhileStatement>) {
          if (Node.Body != nullptr &&
              statementHasSideEffectImpl(*Node.Body, Visited,
                                         IgnoreMemoryWrites)) {
            return true;
          }
          return exprPtrHasSideEffect(Node.Condition, Visited,
                                      IgnoreMemoryWrites);
        } else if constexpr (std::is_same_v<T, TryStatement>) {
          if (exprPtrHasSideEffect(Node.ExternalCall, Visited,
                                   IgnoreMemoryWrites)) {
            return true;
          }
          if (blockPtrHasSideEffect(Node.Body, Visited,
                                    IgnoreMemoryWrites)) {
            return true;
          }
          for (const TryCatchClause &Clause : Node.Catches) {
            if (blockPtrHasSideEffect(Clause.Body, Visited,
                                      IgnoreMemoryWrites)) {
              return true;
            }
          }
          return false;
        } else if constexpr (std::is_same_v<T, UncheckedBlockStatement> ||
                             std::is_same_v<T, BlockStatement>) {
          return blockPtrHasSideEffect(Node.Body, Visited,
                                       IgnoreMemoryWrites);
        }
        return false;
      },
      Stmt.Node);
}

} // namespace

bool payloadExpressionHasSideEffect(const Expression &Expr) {
  llvm::SmallPtrSet<const Expression *, 32> Visited;
  return expressionHasSideEffectImpl(Expr, Visited,
                                     /*IgnoreMemoryWrites=*/false);
}

bool payloadStatementHasSideEffect(const Statement &Stmt) {
  llvm::SmallPtrSet<const Expression *, 32> Visited;
  return statementHasSideEffectImpl(Stmt, Visited,
                                    /*IgnoreMemoryWrites=*/false);
}

bool payloadExpressionHasObservableSideEffect(const Expression &Expr) {
  llvm::SmallPtrSet<const Expression *, 32> Visited;
  return expressionHasSideEffectImpl(Expr, Visited,
                                     /*IgnoreMemoryWrites=*/true);
}

bool payloadStatementHasObservableSideEffect(const Statement &Stmt) {
  llvm::SmallPtrSet<const Expression *, 32> Visited;
  return statementHasSideEffectImpl(Stmt, Visited,
                                    /*IgnoreMemoryWrites=*/true);
}

// Render one SSA value from a dispatcher call site as a Solidity expression.
// Outlined selector bodies can carry extra i256 formals; those are not ABI
// parameters when the body is rendered as a selector entry or as fallback(),
// so the backend materializes the callsite argument as a local initializer.
std::optional<ExprPtr>
renderOutlinedArgumentValue(const llvm::Value *Value,
                            const StorageSlotMap *StorageSlots,
                            const HelperRenderMap *Helpers) {
  if (Value == nullptr) {
    return std::nullopt;
  }
  FunctionRenderScope Scope(StorageSlots, nullptr, nullptr, nullptr, nullptr,
                            nullptr, nullptr, nullptr, nullptr, Helpers);
  auto SavedAllocBases = currentContext().AllocBases;
  const unsigned SavedNextAllocBase = currentContext().NextAllocBase;
  auto SavedIntrinsicUses = currentContext().IntrinsicUses;
  ExprPtr Expr = valueExpr(*Value, "arg");
  if (containsUnresolvedValue(Expr) || containsBareDynamicValue(Expr)) {
    currentContext().AllocBases = std::move(SavedAllocBases);
    currentContext().NextAllocBase = SavedNextAllocBase;
    currentContext().IntrinsicUses = std::move(SavedIntrinsicUses);
    return std::nullopt;
  }
  return Expr;
}

} // namespace notdec::backend::solidity::detail
