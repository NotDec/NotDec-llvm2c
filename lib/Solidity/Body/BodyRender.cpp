#include "BodyBuilderInternal.h"

namespace notdec::backend::solidity::detail {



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


void renderStructuredNode(const StructuredTree &Tree,
                          const std::vector<BodyBuilder::Payload> &Payloads,
                          structuring::NodeId Id,
                          Block &Out,
                          bool InLoop) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return;
  }

  switch (Node->Kind) {
  case StructuredNodeKind::Sequence:
    for (structuring::NodeId Child : Node->Children) {
      renderStructuredNode(Tree, Payloads, Child, Out, InLoop);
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
    If.Condition = conditionExpr(Payloads, *Node);
    If.Then = makeBlock(Block{});
    if (Node->Children.empty() &&
        (Node->Then != InvalidNodeId || Node->Else != InvalidNodeId)) {
      renderStructuredNode(Tree, Payloads, Node->Then, *If.Then, InLoop);
      if (Node->Else != InvalidNodeId) {
        If.Else = makeBlock(Block{});
        renderStructuredNode(Tree, Payloads, Node->Else, *If.Else, InLoop);
      }
    } else {
      for (structuring::NodeId Child : Node->Children) {
        renderStructuredNode(Tree, Payloads, Child, *If.Then, InLoop);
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
      Out.Statements.push_back(makeStmt(std::move(*ThenGuard)));
      if (If.Else != nullptr) {
        for (const Statement &Stmt : If.Else->Statements) {
          Out.Statements.push_back(Stmt);
        }
      }
      break;
    }
    if (ElseGuard.has_value() && !ThenGuard.has_value()) {
      Out.Statements.push_back(makeStmt(std::move(*ElseGuard)));
      for (const Statement &Stmt : If.Then->Statements) {
        Out.Statements.push_back(Stmt);
      }
      break;
    }
    Out.Statements.push_back(makeStmt(std::move(If)));
    break;
  }
  case StructuredNodeKind::Switch:
  {
    bool isBoolValuedExpr(const ExprPtr &Expr);
    if (Node->Children.empty() &&
        (!Node->StructuredCases.empty() || Node->Default != InvalidNodeId)) {
      const Expression *CondExpr =
          payloadExpression(Payloads, Node->Condition);
      if (CondExpr != nullptr &&
          !std::holds_alternative<TodoConditionExpr>(CondExpr->Node) &&
          !containsUnresolvedValue(std::make_shared<Expression>(*CondExpr))) {
        if (Node->StructuredCases.empty()) {
          renderStructuredNode(Tree, Payloads, Node->Default, Out, InLoop);
          break;
        }
        const bool CondIsBool = isBoolValuedExpr(
            std::make_shared<Expression>(*CondExpr));
        bool AllCasesResolvable = true;
        for (const auto &Case : Node->StructuredCases) {
          const Expression *CaseVal =
              payloadExpression(Payloads, Case.Value);
          if (CaseVal == nullptr ||
              containsUnresolvedValue(
                  std::make_shared<Expression>(*CaseVal))) {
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
            ExprPtr CaseExpr = std::make_shared<Expression>(*CaseVal);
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
                std::make_shared<Expression>(*CondExpr), "==",
                CaseExpr, 100});
            If.Then = makeBlock(Block{});
            renderStructuredNode(Tree, Payloads, Case.Body, *If.Then,
                                 InLoop);
            if (I + 1 == Node->StructuredCases.size()) {
              if (Node->Default != InvalidNodeId) {
                If.Else = makeBlock(Block{});
                renderStructuredNode(Tree, Payloads, Node->Default,
                                     *If.Else, InLoop);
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
        renderStructuredNode(Tree, Payloads, Case.Body, Inner, InLoop);
      }
      if (Node->Default != InvalidNodeId) {
        Inner.Statements.push_back(commentStmt("/* default */"));
        renderStructuredNode(Tree, Payloads, Node->Default, Inner, InLoop);
      }
    } else {
      for (structuring::NodeId Child : Node->Children) {
        renderStructuredNode(Tree, Payloads, Child, Inner, InLoop);
      }
    }
    Out.Statements.push_back(makeStmt(BlockStatement{makeBlock(std::move(Inner))}));
    break;
  }
  case StructuredNodeKind::Goto:
    Out.Statements.push_back(commentStmt("// goto block_" +
                                         std::to_string(Node->Target)));
    break;
  case StructuredNodeKind::Return:
    break;
  case StructuredNodeKind::Unreachable:
    break;
  case StructuredNodeKind::Break:
    if (InLoop) {
      Out.Statements.push_back(makeStmt(BreakStatement{}));
    }
    break;
  case StructuredNodeKind::Continue:
    if (InLoop) {
      Out.Statements.push_back(makeStmt(ContinueStatement{}));
    }
    break;
  case StructuredNodeKind::While:
  {
    WhileStatement While;
    While.Condition = conditionExpr(Payloads, *Node);
    While.Body = makeBlock(Block{});
    if (Node->Body != InvalidNodeId) {
      renderStructuredNode(Tree, Payloads, Node->Body, *While.Body,
                           /*InLoop=*/true);
    } else {
      for (structuring::NodeId Child : Node->Children) {
        renderStructuredNode(Tree, Payloads, Child, *While.Body,
                             /*InLoop=*/true);
      }
    }
    Out.Statements.push_back(makeStmt(std::move(While)));
    break;
  }
  case StructuredNodeKind::DoWhile:
  {
    DoWhileStatement DoWhile;
    Block Body;
    if (Node->Body != InvalidNodeId) {
      renderStructuredNode(Tree, Payloads, Node->Body, Body,
                           /*InLoop=*/true);
    } else {
      for (structuring::NodeId Child : Node->Children) {
        renderStructuredNode(Tree, Payloads, Child, Body,
                             /*InLoop=*/true);
      }
    }
    DoWhile.Body = std::make_shared<Statement>(
        makeStmt(BlockStatement{makeBlock(std::move(Body))}));
    DoWhile.Condition = conditionExpr(Payloads, *Node);
    Out.Statements.push_back(makeStmt(std::move(DoWhile)));
    break;
  }
  case StructuredNodeKind::InfiniteLoop:
  {
    WhileStatement While;
    While.Condition = makeExpr(LiteralExpr{"true", ""});
    While.Body = makeBlock(Block{});
    if (Node->Body != InvalidNodeId) {
      renderStructuredNode(Tree, Payloads, Node->Body, *While.Body,
                           /*InLoop=*/true);
    } else {
      for (structuring::NodeId Child : Node->Children) {
        renderStructuredNode(Tree, Payloads, Child, *While.Body,
                             /*InLoop=*/true);
      }
    }
    Out.Statements.push_back(makeStmt(std::move(While)));
    break;
  }
  }
}

} // namespace notdec::backend::solidity::detail
