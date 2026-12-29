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


bool isUnconditionalExitStatement(const Statement &Stmt) {
  auto BlockExits = [&](const BlockPtr &Body) -> bool {
    if (Body == nullptr) {
      return false;
    }
    for (auto It = Body->Statements.rbegin(); It != Body->Statements.rend();
         ++It) {
      if (!std::holds_alternative<CommentStatement>(It->Node)) {
        return isUnconditionalExitStatement(*It);
      }
    }
    return false;
  };
  return std::visit([&](const auto &Node) -> bool {
    using T = std::decay_t<decltype(Node)>;
    if constexpr (std::is_same_v<T, ReturnStatement> ||
                  std::is_same_v<T, RevertStatement>) {
      return true;
    } else if constexpr (std::is_same_v<T, RequireStatement>) {
      if (Node.Condition == nullptr) {
        return false;
      }
      if (const auto *Literal =
              std::get_if<LiteralExpr>(&Node.Condition->Node)) {
        return Literal->Text == "false";
      }
      if (const auto *Unary =
              std::get_if<UnaryExpr>(&Node.Condition->Node)) {
        if (Unary->Operator == "!" && Unary->Operand != nullptr) {
          const auto *Operand =
              std::get_if<LiteralExpr>(&Unary->Operand->Node);
          return Operand != nullptr && Operand->Text == "true";
        }
      }
      return false;
    } else if constexpr (std::is_same_v<T, ExpressionStatement>) {
      // __evm_return(offset, length), __evm_revert(offset, length) and
      // selfdestruct(...) all halt execution unconditionally, so a block
      // ending in any of them exits.
      if (Node.Value != nullptr) {
        if (const auto *Call = std::get_if<CallExpr>(&Node.Value->Node);
            Call != nullptr && Call->Callee != nullptr) {
          if (const auto *Callee =
                  std::get_if<IdentifierExpr>(&Call->Callee->Node);
              Callee != nullptr) {
            return Callee->Name == "__evm_return" ||
                   Callee->Name == "__evm_revert" ||
                   Callee->Name == "selfdestruct";
          }
        }
      }
      return false;
    } else if constexpr (std::is_same_v<T, BlockStatement> ||
                         std::is_same_v<T, UncheckedBlockStatement>) {
      return BlockExits(Node.Body);
    } else if constexpr (std::is_same_v<T, IfStatement>) {
      return BlockExits(Node.Then) && BlockExits(Node.Else);
    } else {
      return false;
    }
  }, Stmt.Node);
}

bool isTerminalStatement(const Statement &Stmt) {
  return isUnconditionalExitStatement(Stmt);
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
         Name == "__evm_mslice" ||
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

bool isLowBitMaskValue(const llvm::APInt &Mask, unsigned &Width) {
  const unsigned BitWidth = Mask.getBitWidth();
  const unsigned Active = Mask.getActiveBits();
  if (BitWidth == 0 || Active == 0 || Active >= BitWidth) {
    return false;
  }
  if (Mask != llvm::APInt::getLowBitsSet(BitWidth, Active)) {
    return false;
  }
  Width = Active;
  return true;
}

namespace {

constexpr unsigned kMaxExprWidthDepth = 64;

std::optional<unsigned> parseUnsignedTypeWidth(llvm::StringRef Name) {
  if (!Name.consume_front("uint")) {
    return std::nullopt;
  }
  if (Name.empty()) {
    return 256u;
  }
  unsigned Bits = 0;
  if (Name.getAsInteger(10, Bits) || Bits < 8 || Bits > 256 ||
      Bits % 8 != 0) {
    return std::nullopt;
  }
  return Bits;
}

std::optional<unsigned> decimalLiteralBitWidth(llvm::StringRef Text) {
  if (Text.empty()) {
    return std::nullopt;
  }
  if (Text == "true" || Text == "false") {
    return 1u;
  }
  if (Text == "type(uint256).max") {
    return 256u;
  }
  if (Text.front() == '-' || Text.front() == '(') {
    return std::nullopt;
  }
  llvm::APInt Value(512, 0);
  const llvm::APInt Ten(512, 10);
  for (char C : Text) {
    if (C < '0' || C > '9') {
      return std::nullopt;
    }
    Value *= Ten;
    Value += llvm::APInt(512, static_cast<unsigned>(C - '0'));
  }
  return Value.getActiveBits();
}

std::optional<uint64_t> constantUnsignedLiteral(const ExprPtr &Expr) {
  if (Expr == nullptr) {
    return std::nullopt;
  }
  if (const auto *Literal = std::get_if<LiteralExpr>(&Expr->Node)) {
    if (Literal->Text.empty()) {
      return std::nullopt;
    }
    uint64_t Value = 0;
    for (char C : Literal->Text) {
      if (C < '0' || C > '9') {
        return std::nullopt;
      }
      if (Value > (UINT64_MAX - 9) / 10) {
        return std::nullopt;
      }
      Value = Value * 10 + static_cast<uint64_t>(C - '0');
    }
    return Value;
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
    std::optional<unsigned> CastBits;
    if (Callee->Name == "address") {
      CastBits = 160u;
    } else {
      CastBits = parseUnsignedTypeWidth(Callee->Name);
    }
    if (!CastBits.has_value()) {
      return std::nullopt;
    }
    std::optional<uint64_t> Inner =
        constantUnsignedLiteral(Call->Arguments.front());
    if (!Inner.has_value()) {
      return std::nullopt;
    }
    if (*CastBits < 64 && *Inner >= (uint64_t(1) << *CastBits)) {
      return std::nullopt; // truncating cast: do not guess the shifted value
    }
    return Inner;
  }
  return std::nullopt;
}

std::optional<unsigned> exprBitWidthImpl(
    const ExprPtr &Expr, unsigned Depth,
    std::unordered_map<const Expression *, std::optional<unsigned>> &Memo) {
  if (Expr == nullptr || Depth > kMaxExprWidthDepth) {
    return std::nullopt;
  }
  if (auto It = Memo.find(Expr.get()); It != Memo.end()) {
    return It->second;
  }
  std::optional<unsigned> Result;
  if (const auto *Literal = std::get_if<LiteralExpr>(&Expr->Node)) {
    Result = decimalLiteralBitWidth(Literal->Text);
  } else if (const auto *Id = std::get_if<IdentifierExpr>(&Expr->Node)) {
    if (currentContext().ParameterTypes != nullptr) {
      auto It = currentContext().ParameterTypes->find(Id->Name);
      if (It != currentContext().ParameterTypes->end()) {
        if (It->second == "address") {
          Result = 160u;
        } else if (It->second == "bool") {
          Result = 1u;
        } else {
          Result = parseUnsignedTypeWidth(It->second);
        }
      }
    }
  } else if (const auto *Member = std::get_if<MemberAccessExpr>(&Expr->Node)) {
    if (Member->Base != nullptr) {
      if (const auto *Base =
              std::get_if<IdentifierExpr>(&Member->Base->Node)) {
        if ((Base->Name == "msg" && Member->Member == "sender") ||
            (Base->Name == "tx" && Member->Member == "origin") ||
            (Base->Name == "block" && Member->Member == "coinbase")) {
          Result = 160u;
        }
      }
    }
  } else if (const auto *Call = std::get_if<CallExpr>(&Expr->Node)) {
    if (Call->Callee != nullptr && Call->Arguments.size() == 1 &&
        Call->NamedArguments.empty()) {
      if (const auto *Callee =
              std::get_if<IdentifierExpr>(&Call->Callee->Node)) {
        if (Callee->Name == "address" || Callee->Name == "payable") {
          Result = 160u;
        } else if (std::optional<unsigned> Bits =
                       parseUnsignedTypeWidth(Callee->Name)) {
          std::optional<unsigned> Inner = exprBitWidthImpl(
              Call->Arguments.front(), Depth + 1, Memo);
          Result = Inner.has_value() ? std::min(*Bits, *Inner) : *Bits;
        }
      }
    }
  } else if (const auto *Unary = std::get_if<UnaryExpr>(&Expr->Node)) {
    if (Unary->Prefix && Unary->Operator == "!") {
      Result = 1u;
    }
  } else if (const auto *Binary = std::get_if<BinaryExpr>(&Expr->Node)) {
    const std::string &Op = Binary->Operator;
    if (Op == "==" || Op == "!=" || Op == "<" || Op == "<=" || Op == ">" ||
        Op == ">=" || Op == "&&" || Op == "||") {
      Result = 1u;
    } else if (Op == "&") {
      std::optional<unsigned> Left =
          exprBitWidthImpl(Binary->Left, Depth + 1, Memo);
      std::optional<unsigned> Right =
          exprBitWidthImpl(Binary->Right, Depth + 1, Memo);
      if (Left.has_value() && Right.has_value()) {
        Result = std::min(*Left, *Right);
      } else if (Left.has_value()) {
        Result = *Left;
      } else if (Right.has_value()) {
        Result = *Right;
      }
    } else if (Op == "|" || Op == "^") {
      std::optional<unsigned> Left =
          exprBitWidthImpl(Binary->Left, Depth + 1, Memo);
      std::optional<unsigned> Right =
          exprBitWidthImpl(Binary->Right, Depth + 1, Memo);
      if (Left.has_value() && Right.has_value()) {
        Result = std::max(*Left, *Right);
      }
    } else if (Op == ">>") {
      Result = exprBitWidthImpl(Binary->Left, Depth + 1, Memo);
    } else if (Op == "<<") {
      std::optional<unsigned> Left =
          exprBitWidthImpl(Binary->Left, Depth + 1, Memo);
      std::optional<uint64_t> Shift =
          constantUnsignedLiteral(Binary->Right);
      if (Left.has_value() && Shift.has_value() && *Shift <= 256) {
        Result = static_cast<unsigned>(
            std::min<uint64_t>(256, static_cast<uint64_t>(*Left) + *Shift));
      }
    } else if (Op == "+") {
      std::optional<unsigned> Left =
          exprBitWidthImpl(Binary->Left, Depth + 1, Memo);
      std::optional<unsigned> Right =
          exprBitWidthImpl(Binary->Right, Depth + 1, Memo);
      if (Left.has_value() && Right.has_value()) {
        Result = std::min<unsigned>(256, std::max(*Left, *Right) + 1);
      }
    } else if (Op == "*") {
      std::optional<unsigned> Left =
          exprBitWidthImpl(Binary->Left, Depth + 1, Memo);
      std::optional<unsigned> Right =
          exprBitWidthImpl(Binary->Right, Depth + 1, Memo);
      if (Left.has_value() && Right.has_value()) {
        Result = std::min<unsigned>(256, *Left + *Right);
      }
    } else if (Op == "/" || Op == "%") {
      Result = exprBitWidthImpl(Binary->Left, Depth + 1, Memo);
    }
  } else if (const auto *Conditional =
                 std::get_if<ConditionalExpr>(&Expr->Node)) {
    std::optional<unsigned> TrueWidth =
        exprBitWidthImpl(Conditional->TrueValue, Depth + 1, Memo);
    std::optional<unsigned> FalseWidth =
        exprBitWidthImpl(Conditional->FalseValue, Depth + 1, Memo);
    if (TrueWidth.has_value() && FalseWidth.has_value()) {
      Result = std::max(*TrueWidth, *FalseWidth);
    }
  }
  Memo.emplace(Expr.get(), Result);
  return Result;
}

bool isAddressCastCallExpr(const ExprPtr &Expr) {
  if (Expr == nullptr) {
    return false;
  }
  const auto *Call = std::get_if<CallExpr>(&Expr->Node);
  if (Call == nullptr || Call->Callee == nullptr ||
      Call->Arguments.size() != 1 || !Call->NamedArguments.empty()) {
    return false;
  }
  const auto *Callee = std::get_if<IdentifierExpr>(&Call->Callee->Node);
  return Callee != nullptr &&
         (Callee->Name == "address" || Callee->Name == "payable");
}

bool isPayableCastCallExpr(const ExprPtr &Expr) {
  if (Expr == nullptr) {
    return false;
  }
  const auto *Call = std::get_if<CallExpr>(&Expr->Node);
  if (Call == nullptr || Call->Callee == nullptr ||
      Call->Arguments.size() != 1 || !Call->NamedArguments.empty()) {
    return false;
  }
  const auto *Callee = std::get_if<IdentifierExpr>(&Call->Callee->Node);
  return Callee != nullptr && Callee->Name == "payable";
}

// True only when the Solidity static type of Expr is known to be uint256.
// Number literals and conditional expressions such as `c ? 1 : 0` are narrow
// (uint8) in Solidity even when their values fit, so they must be explicitly
// cast before they become the result of a folded low-bit mask.
bool exprStaticTypeIsUint256(const ExprPtr &Expr, unsigned Depth) {
  if (Expr == nullptr || Depth > kMaxExprWidthDepth) {
    return false;
  }
  if (isBoolValuedExpr(Expr) || isAddressValuedExpr(Expr) ||
      isAddressCastCallExpr(Expr)) {
    return false;
  }
  if (const auto *Id = std::get_if<IdentifierExpr>(&Expr->Node)) {
    if (currentContext().ParameterTypes == nullptr) {
      return false;
    }
    auto It = currentContext().ParameterTypes->find(Id->Name);
    if (It == currentContext().ParameterTypes->end()) {
      return false;
    }
    return It->second == "uint256" || It->second == "uint";
  }
  if (std::holds_alternative<LiteralExpr>(Expr->Node)) {
    return false;
  }
  if (const auto *Call = std::get_if<CallExpr>(&Expr->Node)) {
    if (Call->Callee == nullptr) {
      return false;
    }
    if (const auto *Callee = std::get_if<IdentifierExpr>(&Call->Callee->Node)) {
      return Callee->Name == "uint256" || Callee->Name == "uint" ||
             llvm::StringRef(Callee->Name).starts_with("__evm_");
    }
    return false;
  }
  if (const auto *Binary = std::get_if<BinaryExpr>(&Expr->Node)) {
    const std::string &Op = Binary->Operator;
    if (Op == "+" || Op == "-" || Op == "*" || Op == "/" || Op == "%" ||
        Op == "&" || Op == "|" || Op == "^") {
      return exprStaticTypeIsUint256(Binary->Left, Depth + 1) &&
             exprStaticTypeIsUint256(Binary->Right, Depth + 1);
    }
    if (Op == "<<" || Op == ">>" || Op == "**") {
      return exprStaticTypeIsUint256(Binary->Left, Depth + 1);
    }
    return false;
  }
  if (const auto *Unary = std::get_if<UnaryExpr>(&Expr->Node)) {
    if (Unary->Prefix && Unary->Operator == "!") {
      return false;
    }
    if (Unary->Operator == "~" || Unary->Operator == "-" ||
        Unary->Operator == "+") {
      return exprStaticTypeIsUint256(Unary->Operand, Depth + 1);
    }
    return false;
  }
  return false;
}

ExprPtr coerceMaskedWordToUint256Impl(ExprPtr WordValue, unsigned Depth);

ExprPtr coerceMaskedWordToUint256Impl(ExprPtr WordValue, unsigned Depth) {
  if (WordValue == nullptr || Depth > kMaxExprWidthDepth) {
    return WordValue;
  }
  if (isBoolValuedExpr(WordValue)) {
    return makeExpr(ConditionalExpr{
        std::move(WordValue),
        makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint256"}),
                          {makeExpr(LiteralExpr{"1", ""})},
                          {}}),
        makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint256"}),
                          {makeExpr(LiteralExpr{"0", ""})},
                          {}})});
  }
  if (isAddressValuedExpr(WordValue) || isAddressCastCallExpr(WordValue) ||
      isPayableCastCallExpr(WordValue)) {
    WordValue = makeAddressExpr(std::move(WordValue));
    return makeExpr(CallExpr{
        makeExpr(IdentifierExpr{"uint256"}),
        {makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint160"}),
                           {std::move(WordValue)},
                           {}})},
        {}});
  }
  if (const auto *Binary = std::get_if<BinaryExpr>(&WordValue->Node)) {
    const std::string &Op = Binary->Operator;
    const bool ArithmeticOrBitwise =
        Op == "+" || Op == "-" || Op == "*" || Op == "/" || Op == "%" ||
        Op == "&" || Op == "|" || Op == "^" || Op == "<<" || Op == ">>" ||
        Op == "**";
    if (ArithmeticOrBitwise) {
      ExprPtr NewLeft =
          coerceMaskedWordToUint256Impl(Binary->Left, Depth + 1);
      ExprPtr NewRight =
          coerceMaskedWordToUint256Impl(Binary->Right, Depth + 1);
      if (NewLeft.get() != Binary->Left.get() ||
          NewRight.get() != Binary->Right.get()) {
        BinaryExpr NewBinary = *Binary;
        NewBinary.Left = std::move(NewLeft);
        NewBinary.Right = std::move(NewRight);
        ExprPtr Result = makeExpr(std::move(NewBinary));
        copyExprRole(WordValue.get(), Result.get());
        return Result;
      }
    }
  }
  if (const auto *Unary = std::get_if<UnaryExpr>(&WordValue->Node)) {
    if (!(Unary->Prefix && Unary->Operator == "!") &&
        (Unary->Operator == "~" || Unary->Operator == "-" ||
         Unary->Operator == "+")) {
      ExprPtr NewOperand =
          coerceMaskedWordToUint256Impl(Unary->Operand, Depth + 1);
      if (NewOperand.get() != Unary->Operand.get()) {
        UnaryExpr NewUnary = *Unary;
        NewUnary.Operand = std::move(NewOperand);
        ExprPtr Result = makeExpr(std::move(NewUnary));
        copyExprRole(WordValue.get(), Result.get());
        return Result;
      }
    }
  }
  if (exprStaticTypeIsUint256(WordValue, 0)) {
    return WordValue;
  }
  return makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint256"}),
                           {std::move(WordValue)},
                           {}});
}

ExprPtr coerceMaskedWordToUint256(ExprPtr WordValue) {
  return coerceMaskedWordToUint256Impl(std::move(WordValue), 0);
}

} // namespace

std::optional<unsigned> unsignedExprBitWidth(const ExprPtr &Expr) {
  std::unordered_map<const Expression *, std::optional<unsigned>> Memo;
  return exprBitWidthImpl(Expr, 0, Memo);
}

std::optional<ExprPtr>
foldRedundantLowBitMaskExpr(ExprPtr Value, const llvm::APInt &Mask) {
  unsigned MaskBits = 0;
  if (Value == nullptr || !isLowBitMaskValue(Mask, MaskBits)) {
    return std::nullopt;
  }
  ExprPtr WordValue = wordifyOperand(Value);
  std::optional<unsigned> Width = unsignedExprBitWidth(WordValue);
  if (!Width.has_value() || *Width > MaskBits) {
    return std::nullopt;
  }
  // `x & uint256(mask)` is semantically a full-word operation, but folding the
  // mask away exposes the operand's own Solidity static type.  A narrow
  // uint8/uint16/bool/address operand or a conditional such as `c ? 1 : 0`
  // would then truncate a later `<<` or wrap a later `+`, so restore uint256.
  return coerceMaskedWordToUint256(std::move(WordValue));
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
  // Outlined preludes materialize the captured value into a uint256 local.
  // State-variable reads recovered as bool are rendered as bare identifiers,
  // so the renderer needs to know which state variables are bool-typed before
  // wordOperandExpr() can lower them to 0/1.
  ParameterTypeMap NarrowTypes;
  for (const auto &Entry : storageSlotLayouts()) {
    const StorageSlotLayout &Layout = Entry.second;
    if (!Layout.Active) {
      continue;
    }
    if (!Layout.Split) {
      if (Layout.SingleType == "bool") {
        NarrowTypes.emplace(Layout.SingleName, "bool");
      }
    } else {
      for (const StorageFieldLayout &Field : Layout.Fields) {
        if (Field.Type == "bool") {
          NarrowTypes.emplace(Field.Name, "bool");
        }
      }
    }
  }
  FunctionRenderScope Scope(StorageSlots, nullptr, &NarrowTypes, nullptr, nullptr,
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
  return wordOperandExpr(std::move(Expr), *Value);
}

} // namespace notdec::backend::solidity::detail
