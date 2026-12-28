#include "BodyBuilderInternal.h"

namespace notdec::backend::solidity::detail {



PayloadRef addPayload(std::vector<BodyBuilder::Payload> &Payloads,
                      BodyBuilder::Payload Payload) {
  Payloads.push_back(std::move(Payload));
  return PayloadRef{Payloads.size() - 1};
}


ExprPtr makeExpr(ExpressionNode Node) {
  return std::make_shared<Expression>(Expression{std::move(Node)});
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
  return std::make_shared<Expression>(rewriteExpression(*Expr, Copies));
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
    } else if constexpr (std::is_same_v<T, BlockStatement>) {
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

} // namespace notdec::backend::solidity::detail
