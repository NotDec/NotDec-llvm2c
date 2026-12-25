#include "notdec-backends/Core/ValueUseAnalysis.h"
#include "notdec-backends/Solidity/BodyBuilder.h"
#include "notdec-backends/Structuring/LLVMFunctionCFGBuilder.h"
#include "notdec-backends/Structuring/RegionSimplifier.h"
#include "notdec-backends/Structuring/StructuralKey.h"
#include "notdec-backends/Structuring/StructurerRegistry.h"

#include <algorithm>
#include <cctype>
#include <cstdlib>
#include <fstream>
#include <map>
#include <memory>
#include <mutex>
#include <optional>
#include <set>
#include <string>
#include <type_traits>
#include <unordered_map>
#include <utility>

#include <llvm/ADT/STLExtras.h>
#include <llvm/ADT/SmallPtrSet.h>
#include <llvm/ADT/SmallString.h>
#include <llvm/ADT/SmallVector.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/Dominators.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/GlobalVariable.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/Metadata.h>
#include <llvm/IR/Module.h>
#include <llvm/Support/FileSystem.h>
#include <llvm/Support/Path.h>

namespace notdec::backend::solidity {

namespace {

using structuring::BlockId;
using structuring::CFGBlock;
using structuring::InvalidNodeId;
using structuring::LLVMFunctionCFGBuilder;
using structuring::PayloadMaterializeContext;
using structuring::PayloadMaterializeKind;
using structuring::PayloadRef;
using structuring::StructuredCFG;
using structuring::StructuredNode;
using structuring::StructuredNodeKind;
using structuring::StructuredTree;
using structuring::TerminatorKind;
using structuring::VVarId;

// Port of the llvm2c C backend's cached-expression map (StructuralAnalysis.cpp
// cacheExpr): a value the backend cannot fold into its use sites is stored in a
// local variable and every later reference goes through the local's name.
using MaterializedValueMap = std::map<const llvm::Value *, std::string>;

// Phi merges are rendered through dephication variables: LLVMFunctionCFGBuilder
// turns every incoming edge into an assignment to the phi's variable and the
// merge reads that variable back.  This map reserves the declared local name
// for each such phi so the assignments, the read and the declaration agree.
using PhiValueNameMap = std::map<const llvm::Value *, std::string>;

// A call to a helper that returns several words (a struct of i256 in the IR):
// Solidity cannot project a tuple inside an expression, so the call is emitted
// as a destructuring assignment to locals at the call position and each
// extractvalue use reads the matching local.
using StructReturnValueMap =
    std::map<const llvm::Value *, std::vector<std::string>>;

// demoteSSA() (lib/notdec-llvm2c/Utils.cpp, DemotePHIToStack2) rewrites every phi
// into an i256 stack slot plus "<name>.reload" loads, so a value that crossed a
// merge point only survives as a load from an alloca.  Those slots are rendered
// as ordinary Solidity locals: the slot's stores become assignments and its
// loads become references.
using DemotedValueMap = std::map<const llvm::Value *, std::string>;

// Active contract-level slot map while one Solidity function body is being
// built.  The Solidity backend currently reads/writes one module at a time;
// thread_local keeps parallel backend invocations from sharing slot state.
thread_local const StorageSlotMap *ActiveStorageSlots = nullptr;
thread_local const std::vector<std::string> *ActiveArgumentNames = nullptr;
thread_local const ParameterTypeMap *ActiveParameterTypes = nullptr;
thread_local const std::vector<std::string> *ActiveReturnTypes = nullptr;
thread_local const EventParamTypeMap *ActiveEventParamTypes = nullptr;
thread_local const MaterializedValueMap *ActiveMaterializedValues = nullptr;
thread_local const llvm::Value *SkipMaterializedValue = nullptr;
thread_local const PhiValueNameMap *ActivePhiValueNames = nullptr;
thread_local const StructReturnValueMap *ActiveStructReturns = nullptr;
thread_local const DemotedValueMap *ActiveDemotedValues = nullptr;
thread_local const HelperRenderMap *ActiveHelpers = nullptr;
thread_local std::unordered_map<const llvm::Value *, ExprPtr>
    *ActiveValueExprCache = nullptr;

// Intrinsic helpers the current contract's bodies referenced.  See
// BodyBuilder::usedIntrinsics().
thread_local std::set<std::string> ActiveIntrinsicUses;

void recordIntrinsicUse(llvm::StringRef Name) {
  ActiveIntrinsicUses.insert(Name.str());
}

class ActiveStorageSlotsScope {
public:
  ActiveStorageSlotsScope(const StorageSlotMap *StorageSlots,
                          const std::vector<std::string> *ArgumentNames,
                          const ParameterTypeMap *ParameterTypes,
                          const std::vector<std::string> *ReturnTypes,
                          const EventParamTypeMap *EventParamTypes,
                          const MaterializedValueMap *MaterializedValues,
                          const PhiValueNameMap *PhiValueNames,
                          const StructReturnValueMap *StructReturns,
                          const DemotedValueMap *DemotedValues,
                          const HelperRenderMap *Helpers)
      : PreviousStorageSlots(ActiveStorageSlots),
        PreviousArgumentNames(ActiveArgumentNames),
        PreviousParameterTypes(ActiveParameterTypes),
        PreviousReturnTypes(ActiveReturnTypes),
        PreviousEventParamTypes(ActiveEventParamTypes),
        PreviousMaterializedValues(ActiveMaterializedValues),
        PreviousPhiValueNames(ActivePhiValueNames),
        PreviousStructReturns(ActiveStructReturns),
        PreviousDemotedValues(ActiveDemotedValues),
        PreviousHelpers(ActiveHelpers) {
    ActiveStorageSlots = StorageSlots;
    ActiveArgumentNames = ArgumentNames;
    ActiveParameterTypes = ParameterTypes;
    ActiveReturnTypes = ReturnTypes;
    ActiveEventParamTypes = EventParamTypes;
    ActiveMaterializedValues = MaterializedValues;
    ActivePhiValueNames = PhiValueNames;
    ActiveStructReturns = StructReturns;
    ActiveDemotedValues = DemotedValues;
    ActiveHelpers = Helpers;
  }

  ~ActiveStorageSlotsScope() {
    ActiveStorageSlots = PreviousStorageSlots;
    ActiveArgumentNames = PreviousArgumentNames;
    ActiveParameterTypes = PreviousParameterTypes;
    ActiveReturnTypes = PreviousReturnTypes;
    ActiveEventParamTypes = PreviousEventParamTypes;
    ActiveMaterializedValues = PreviousMaterializedValues;
    ActivePhiValueNames = PreviousPhiValueNames;
    ActiveStructReturns = PreviousStructReturns;
    ActiveDemotedValues = PreviousDemotedValues;
    ActiveHelpers = PreviousHelpers;
  }

private:
  const StorageSlotMap *PreviousStorageSlots;
  const std::vector<std::string> *PreviousArgumentNames;
  const ParameterTypeMap *PreviousParameterTypes;
  const std::vector<std::string> *PreviousReturnTypes;
  const EventParamTypeMap *PreviousEventParamTypes;
  const MaterializedValueMap *PreviousMaterializedValues;
  const PhiValueNameMap *PreviousPhiValueNames;
  const StructReturnValueMap *PreviousStructReturns;
  const DemotedValueMap *PreviousDemotedValues;
  const HelperRenderMap *PreviousHelpers;
};

class SkipMaterializedValueScope {
public:
  explicit SkipMaterializedValueScope(const llvm::Value *Value)
      : Previous(SkipMaterializedValue) {
    SkipMaterializedValue = Value;
  }
  ~SkipMaterializedValueScope() { SkipMaterializedValue = Previous; }
  SkipMaterializedValueScope(const SkipMaterializedValueScope &) = delete;
  SkipMaterializedValueScope &
  operator=(const SkipMaterializedValueScope &) = delete;

private:
  const llvm::Value *Previous;
};

class ActiveValueExprCacheScope {
public:
  explicit ActiveValueExprCacheScope(
      std::unordered_map<const llvm::Value *, ExprPtr> *Cache)
      : Previous(ActiveValueExprCache) {
    ActiveValueExprCache = Cache;
  }
  ~ActiveValueExprCacheScope() { ActiveValueExprCache = Previous; }
  ActiveValueExprCacheScope(const ActiveValueExprCacheScope &) = delete;
  ActiveValueExprCacheScope &
  operator=(const ActiveValueExprCacheScope &) = delete;

private:
  std::unordered_map<const llvm::Value *, ExprPtr> *Previous;
};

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

ExprPtr rewriteExpr(const ExprPtr &Expr,
                    const std::vector<std::pair<std::string, std::string>> &Copies);
Statement rewriteStatement(
    const Statement &Stmt,
    const std::vector<std::pair<std::string, std::string>> &Copies);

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

std::string exprDebugText(const ExprPtr &Expr);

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

bool containsUnresolvedValue(const ExprPtr &Expr);
bool containsBareDynamicValue(const ExprPtr &Expr);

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

// The trailing "recover remaining body" marker means the rendered statements
// may not cover the whole function.  Control reaches the exit when the last
// rendered block's CFG terminator is Return/Unreachable on every path, and the
// structurer emits a Goto node for branches it could not structure.  Use those
// two facts instead of the last printed statement, because a recovered
// assignment is not terminal even though the implicit Solidity return after it
// is.
struct BodyCompletion {
  bool HasGoto = false;
  bool ReachesExit = false;
};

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
                          bool InLoop = false) {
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

// Raw LLVM value name for diagnostics/TODO comments.  This intentionally keeps
// characters such as '.' so the comment still points at the original IR value.
std::string llvmValueDebugName(const llvm::Value &V, llvm::StringRef Prefix) {
  if (V.hasName()) {
    return V.getName().str();
  }
  return Prefix.str();
}

std::optional<llvm::APInt> constantIntValue(const llvm::Value *V) {
  if (const auto *Int = llvm::dyn_cast_or_null<llvm::ConstantInt>(V)) {
    return Int->getValue();
  }
  return std::nullopt;
}

bool isAllOnesConstant(const llvm::Value *V) {
  std::optional<llvm::APInt> Int = constantIntValue(V);
  return Int.has_value() && Int->isAllOnes();
}

bool isZeroConstant(const llvm::Value *V) {
  std::optional<llvm::APInt> Int = constantIntValue(V);
  return Int.has_value() && Int->isZero();
}

std::optional<llvm::APInt> constantIntToPtrValue(const llvm::Value *V) {
  if (const auto *Inst = llvm::dyn_cast_or_null<llvm::IntToPtrInst>(V)) {
    return constantIntValue(Inst->getOperand(0));
  }
  if (const auto *Expr = llvm::dyn_cast_or_null<llvm::ConstantExpr>(V);
      Expr != nullptr && Expr->getOpcode() == llvm::Instruction::IntToPtr &&
      Expr->getNumOperands() == 1) {
    return constantIntValue(Expr->getOperand(0));
  }
  return std::nullopt;
}

std::optional<ExprPtr> evmEnvBuiltinExpr(llvm::StringRef Name) {
  if (Name == "evm_basefee") {
    return makeExpr(MemberAccessExpr{makeExpr(IdentifierExpr{"block"}),
                                     "basefee"});
  }
  if (Name == "evm_blobbasefee") {
    return makeExpr(MemberAccessExpr{makeExpr(IdentifierExpr{"block"}),
                                     "blobbasefee"});
  }
  if (Name == "evm_gas") {
    return makeExpr(CallExpr{makeExpr(IdentifierExpr{"gasleft"}), {}, {}});
  }
  if (Name == "evm_caller") {
    return makeExpr(MemberAccessExpr{makeExpr(IdentifierExpr{"msg"}),
                                     "sender"});
  }
  if (Name == "evm_calldatasize") {
    return makeExpr(MemberAccessExpr{
        makeExpr(MemberAccessExpr{makeExpr(IdentifierExpr{"msg"}), "data"}),
        "length"});
  }
  if (Name == "evm_callvalue") {
    // msg.value is only legal in a payable function (solc 0.8), and the
    // generated entries are non-payable, so read the call value through the
    // assembly escape instead of dropping the whole expression that uses it.
    recordIntrinsicUse("__evm_callvalue");
    return makeExpr(CallExpr{makeExpr(IdentifierExpr{"__evm_callvalue"}),
                             {}, {}});
  }
  // Other environment builtins map to a single Solidity member access.  The
  // address-valued ones (tx.origin, block.coinbase, address(this)) are handled
  // by wordCastAddressExpr() at arithmetic/comparison sites.
  if (Name == "evm_gasprice") {
    return makeExpr(
        MemberAccessExpr{makeExpr(IdentifierExpr{"tx"}), "gasprice"});
  }
  if (Name == "evm_origin") {
    return makeExpr(MemberAccessExpr{makeExpr(IdentifierExpr{"tx"}), "origin"});
  }
  if (Name == "evm_timestamp") {
    return makeExpr(
        MemberAccessExpr{makeExpr(IdentifierExpr{"block"}), "timestamp"});
  }
  if (Name == "evm_number") {
    return makeExpr(
        MemberAccessExpr{makeExpr(IdentifierExpr{"block"}), "number"});
  }
  if (Name == "evm_chainid") {
    return makeExpr(
        MemberAccessExpr{makeExpr(IdentifierExpr{"block"}), "chainid"});
  }
  if (Name == "evm_gaslimit") {
    return makeExpr(
        MemberAccessExpr{makeExpr(IdentifierExpr{"block"}), "gaslimit"});
  }
  if (Name == "evm_prevrandao") {
    return makeExpr(
        MemberAccessExpr{makeExpr(IdentifierExpr{"block"}), "prevrandao"});
  }
  if (Name == "evm_coinbase") {
    return makeExpr(
        MemberAccessExpr{makeExpr(IdentifierExpr{"block"}), "coinbase"});
  }
  if (Name == "evm_address") {
    return makeExpr(CallExpr{makeExpr(IdentifierExpr{"address"}),
                             {makeExpr(IdentifierExpr{"this"})}, {}});
  }
  if (Name == "evm_selfbalance") {
    return makeExpr(MemberAccessExpr{
        makeExpr(CallExpr{makeExpr(IdentifierExpr{"address"}),
                          {makeExpr(IdentifierExpr{"this"})}, {}}),
        "balance"});
  }
  return std::nullopt;
}

std::string formatInteger(const llvm::APInt &Value) {
  // A one-bit value is a Solidity bool.  Emitting 0/1 would make recovered
  // conditions such as "if (0)" or "require(1)" fail to compile.
  if (Value.getBitWidth() == 1) {
    return Value.isZero() ? "false" : "true";
  }
  // Solidity decimal literals cannot express i256 values with the sign bit
  // set (Gigahorse emits masks such as i256 -1 / -256 directly).  Emit them
  // as uint256 arithmetic around type(uint256).max instead of an oversized
  // decimal literal.
  if (Value.getBitWidth() >= 256 && Value.isNegative()) {
    llvm::APInt Complement = ~Value;
    if (Complement.isZero()) {
      return "type(uint256).max";
    }
    llvm::SmallString<64> ComplementText;
    Complement.toString(ComplementText, 10, /*isSigned=*/false);
    return "(type(uint256).max - " + ComplementText.str().str() + ")";
  }
  llvm::SmallString<64> Text;
  Value.toString(Text, 10, /*isSigned=*/false);
  return Text.str().str();
}

std::optional<llvm::StringRef> binaryOperatorText(unsigned Opcode) {
  switch (Opcode) {
  case llvm::Instruction::Add:
    return "+";
  case llvm::Instruction::Sub:
    return "-";
  case llvm::Instruction::Mul:
    return "*";
  case llvm::Instruction::UDiv:
    return "/";
  case llvm::Instruction::URem:
    return "%";
  case llvm::Instruction::Shl:
    return "<<";
  case llvm::Instruction::LShr:
    return ">>";
  case llvm::Instruction::And:
    return "&";
  case llvm::Instruction::Xor:
    return "^";
  case llvm::Instruction::Or:
    return "|";
  default:
    return std::nullopt;
  }
}

std::optional<llvm::StringRef> logicalOperatorText(unsigned Opcode) {
  switch (Opcode) {
  case llvm::Instruction::And:
    return "&&";
  case llvm::Instruction::Or:
    return "||";
  default:
    return std::nullopt;
  }
}

std::optional<llvm::StringRef>
icmpPredicateText(llvm::CmpInst::Predicate Predicate) {
  switch (Predicate) {
  case llvm::CmpInst::ICMP_EQ:
    return "==";
  case llvm::CmpInst::ICMP_NE:
    return "!=";
  case llvm::CmpInst::ICMP_ULT:
  case llvm::CmpInst::ICMP_SLT:
    return "<";
  case llvm::CmpInst::ICMP_ULE:
  case llvm::CmpInst::ICMP_SLE:
    return "<=";
  case llvm::CmpInst::ICMP_UGT:
  case llvm::CmpInst::ICMP_SGT:
    return ">";
  case llvm::CmpInst::ICMP_UGE:
  case llvm::CmpInst::ICMP_SGE:
    return ">=";
  default:
    return std::nullopt;
  }
}

unsigned icmpPredicatePrecedence(llvm::CmpInst::Predicate Predicate) {
  switch (Predicate) {
  case llvm::CmpInst::ICMP_EQ:
  case llvm::CmpInst::ICMP_NE:
    return 3;
  default:
    return 4;
  }
}

std::optional<unsigned> logicalOperatorPrecedence(unsigned Opcode) {
  switch (Opcode) {
  case llvm::Instruction::Or:
    return 1;
  case llvm::Instruction::And:
    return 2;
  default:
    return std::nullopt;
  }
}

std::optional<unsigned> binaryOperatorPrecedence(unsigned Opcode) {
  switch (Opcode) {
  case llvm::Instruction::Add:
  case llvm::Instruction::Sub:
    return 10;
  case llvm::Instruction::Mul:
  case llvm::Instruction::UDiv:
  case llvm::Instruction::URem:
    return 20;
  case llvm::Instruction::Shl:
  case llvm::Instruction::LShr:
    return 8;
  case llvm::Instruction::And:
    return 7;
  case llvm::Instruction::Xor:
    return 6;
  case llvm::Instruction::Or:
    return 5;
  default:
    return std::nullopt;
  }
}

std::optional<llvm::StringRef> evmBinaryOperatorText(llvm::StringRef Name) {
  if (Name == "evm_div") {
    return "/";
  }
  if (Name == "evm_sdiv") {
    return "/";
  }
  if (Name == "evm_mod") {
    return "%";
  }
  if (Name == "evm_smod") {
    return "%";
  }
  if (Name == "evm_exp") {
    return "**";
  }
  return std::nullopt;
}

unsigned evmBinaryOperatorPrecedence(llvm::StringRef Name) {
  if (Name == "evm_exp") {
    return 25;
  }
  return 20;
}

std::optional<llvm::StringRef> evmShiftOperatorText(llvm::StringRef Name) {
  if (Name == "evm_shl") {
    return "<<";
  }
  if (Name == "evm_shr") {
    return ">>";
  }
  if (Name == "evm_sar") {
    return ">>";
  }
  return std::nullopt;
}

std::optional<std::string> evmSignExtendType(const llvm::Value *ByteIndex) {
  std::optional<llvm::APInt> Index = constantIntValue(ByteIndex);
  if (!Index.has_value() || Index->ugt(31)) {
    return std::nullopt;
  }
  return "int" + std::to_string((Index->getZExtValue() + 1) * 8);
}

std::optional<llvm::StringRef> evmTernaryBuiltinName(llvm::StringRef Name) {
  if (Name == "evm_addmod") {
    return "addmod";
  }
  if (Name == "evm_mulmod") {
    return "mulmod";
  }
  return std::nullopt;
}

const llvm::Value *bitwiseNotOperand(const llvm::BinaryOperator &Op) {
  if (Op.getOpcode() != llvm::Instruction::Xor) {
    return nullptr;
  }
  if (isAllOnesConstant(Op.getOperand(0))) {
    return Op.getOperand(1);
  }
  if (isAllOnesConstant(Op.getOperand(1))) {
    return Op.getOperand(0);
  }
  return nullptr;
}

bool rightOperandNeedsSamePrecedenceParentheses(llvm::StringRef Operator) {
  return Operator == "-" || Operator == "*" || Operator == "/" ||
         Operator == "%" ||
         Operator == "<<" || Operator == ">>";
}

bool leftOperandNeedsSamePrecedenceParentheses(llvm::StringRef Operator) {
  return Operator == "**";
}

ExprPtr valueExpr(const llvm::Value &V, llvm::StringRef FallbackName = "ret0");
ExprPtr wordCastAddressExpr(ExprPtr Expr);
ExprPtr wordOperandExpr(ExprPtr Expr, const llvm::Value &Operand,
                        bool AllowSigned = false);
ExprPtr makeBinaryExpr(ExprPtr Left, llvm::StringRef Operator, ExprPtr Right,
                       unsigned Precedence);
std::optional<unsigned> signedIntegerTypeWidth(llvm::StringRef Name);
std::optional<unsigned> signedIntegerExprWidth(const ExprPtr &Expr);
bool isSignedIntegerExpr(const ExprPtr &Expr);
bool containsUnresolvedValue(const ExprPtr &Expr);
bool containsBareDynamicValue(const ExprPtr &Expr);
bool isUnresolvedExpr(const ExprPtr &Expr);
// A struct of words: what evm2llvm's private helpers return for a multi-value
// source function.
bool isMultiWordStructType(const llvm::Type *Type);
// The local a demoted-SSA slot is rendered as, or null when the slot is not
// rendered (see DemotedValueMap).
const std::string *demotedSlotName(const llvm::Value *Pointer);

// --- Fold-versus-local decision -------------------------------------------
// The use predicates themselves are shared with the llvm2c C backend
// (notdec-backends/Core/ValueUseAnalysis.h), so the two backends cannot drift.
// Here the decision is applied to the values whose duplication would be
// observable: calls to helper functions that the backend renders as real
// functions, since a call may read or write storage.  Pure arithmetic and evm
// builtin expressions keep their earlier folded rendering (printing the same
// value at each use is not observable for them).
bool isRenderedHelperCall(const llvm::CallBase &Call) {
  if (ActiveHelpers == nullptr) {
    return false;
  }
  const llvm::Function *Callee = Call.getCalledFunction();
  return Callee != nullptr && ActiveHelpers->count(Callee) != 0;
}

std::optional<ExprPtr> renderedHelperCallExpr(const llvm::CallBase &Call);

// The C backend caches when a value has no single same-block use (the LoadInst
// rule is a separate case and does not apply to the helper-call path here).
bool valueNeedsMaterialization(const llvm::Value &V) {
  const auto *Inst = llvm::dyn_cast<llvm::Instruction>(&V);
  if (Inst == nullptr) {
    return false;
  }
  const auto *Call = llvm::dyn_cast<llvm::CallBase>(Inst);
  if (Call == nullptr) {
    return false;
  }
  bool IsRenderedHelper = false;
  {
    std::unordered_map<const llvm::Value *, ExprPtr> Cache;
    ActiveValueExprCacheScope CacheScope(&Cache);
    IsRenderedHelper = renderedHelperCallExpr(*Call).has_value();
  }
  if (!IsRenderedHelper) {
    return false;
  }
  // A multi-word result is destructured into locals at the call position, not
  // cached as a single value.
  if (isMultiWordStructType(V.getType())) {
    return false;
  }
  if (V.getNumUses() == 0) {
    return false; // side effect only; emitted as a call statement
  }
  return !core::onlyUsedInCurrentBlock(*Inst);
}

bool hasRewriteHiddenMetadata(const llvm::Instruction &I) {
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I)) {
    const llvm::Function *Callee = Call->getCalledFunction();
    if (Callee != nullptr &&
        Callee->getName() == "notdec_solidity_rewrite_hidden") {
      return true;
    }
  }
  llvm::SmallVector<std::pair<unsigned, llvm::MDNode *>, 4> Metadata;
  I.getAllMetadataOtherThanDebugLoc(Metadata);
  if (Metadata.empty()) {
    return false;
  }
  llvm::SmallVector<llvm::StringRef, 16> KindNames;
  I.getContext().getMDKindNames(KindNames);
  for (const auto &Entry : Metadata) {
    if (Entry.first < KindNames.size() &&
        KindNames[Entry.first].starts_with(
            "notdec.solidity.rewrite_hidden")) {
      return true;
    }
  }
  return false;
}

bool isPureArithmeticMaterializationCall(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr) {
    return false;
  }
  llvm::StringRef Name = Callee->getName();
  return Name == "evm_shl" || Name == "evm_shr" || Name == "evm_sar" ||
         Name == "evm_add" || Name == "evm_sub" || Name == "evm_mul" ||
         Name == "evm_and" || Name == "evm_or" || Name == "evm_xor" ||
         Name == "evm_signextend" || Name == "evm_byte" ||
         Name == "llvm.usub.sat.i256" || Name == "llvm.umin.i256" ||
         Name == "llvm.umax.i256" || Name == "llvm.smin.i256" ||
         Name == "llvm.smax.i256";
}

bool isDoubleWeightMaterializationCall(const llvm::Instruction &I) {
  if (!I.getType()->isIntegerTy(256)) {
    return false;
  }
  const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
  if (Call == nullptr || Call->arg_size() < 2) {
    return false;
  }
  const llvm::Function *Callee = Call->getCalledFunction();
  if (Callee == nullptr) {
    return false;
  }
  llvm::StringRef Name = Callee->getName();
  return Name == "llvm.usub.sat.i256" || Name == "llvm.umin.i256" ||
         Name == "llvm.umax.i256" || Name == "llvm.smin.i256" ||
         Name == "llvm.smax.i256";
}

// A struct of words: what evm2llvm's private helpers return when the source
// function returns more than one value.
bool isMultiWordStructType(const llvm::Type *Type) {
  const auto *Struct = llvm::dyn_cast_or_null<llvm::StructType>(Type);
  if (Struct == nullptr || Struct->getNumElements() < 2) {
    return false;
  }
  return llvm::all_of(Struct->elements(), [](const llvm::Type *Element) {
    return Element->isIntegerTy(256);
  });
}

// Renders an SSA helper call as a Solidity call expression.  evm2llvm passes
// the four runtime pointers first; Solidity has them as implicit globals, so
// the matching arguments are dropped here and in the helper signature.
std::optional<ExprPtr> renderedHelperCallExpr(const llvm::CallBase &Call) {
  if (ActiveHelpers == nullptr) {
    return std::nullopt;
  }
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr) {
    return std::nullopt;
  }
  auto It = ActiveHelpers->find(Callee);
  if (It == ActiveHelpers->end()) {
    return std::nullopt;
  }
  std::vector<ExprPtr> Arguments;
  for (unsigned I = It->second.RuntimeArgCount; I < Call.arg_size(); ++I) {
    // Helper formals are uint256 words, so address- and bool-valued operands
    // need the same coercion the backend applies at return/arithmetic sites.
    ExprPtr Argument = wordOperandExpr(valueExpr(*Call.getArgOperand(I)),
                                       *Call.getArgOperand(I));
    // A call whose arguments were not recovered is left unresolved: the
    // previous call-site TODO is kept instead of a call with placeholder
    // arguments.
    if (containsUnresolvedValue(Argument) ||
        containsBareDynamicValue(Argument)) {
      return std::nullopt;
    }
    Arguments.push_back(std::move(Argument));
  }
  return makeExpr(CallExpr{makeExpr(IdentifierExpr{It->second.Name}),
                           std::move(Arguments), {}});
}

const StorageSlotInfo *storageSlotInfoForValue(const llvm::Value &V) {
  if (ActiveStorageSlots == nullptr) {
    return nullptr;
  }
  const auto *Slot = llvm::dyn_cast<llvm::ConstantInt>(&V);
  if (Slot == nullptr || Slot->getValue().getActiveBits() > 64) {
    return nullptr;
  }
  auto It = ActiveStorageSlots->find(Slot->getZExtValue());
  return It == ActiveStorageSlots->end() ? nullptr : &It->second;
}

const StorageSlotInfo *storageSlotInfoForRef(const llvm::Value &V) {
  if (const StorageSlotInfo *Info = storageSlotInfoForValue(V)) {
    return Info;
  }
  const auto *Call = llvm::dyn_cast<llvm::CallBase>(&V);
  const llvm::Function *Callee =
      Call == nullptr ? nullptr : Call->getCalledFunction();
  if (Callee != nullptr && Callee->getName() == "evm.storage.slot" &&
      Call->arg_size() >= 1) {
    return storageSlotInfoForValue(*Call->getArgOperand(0));
  }
  return nullptr;
}

struct StorageContainerShape {
  bool IsMapping = false;
  bool IsArray = false;
};

StorageContainerShape storageContainerShapeForRef(const llvm::Value &V) {
  const auto *Call = llvm::dyn_cast<llvm::CallBase>(&V);
  const llvm::Function *Callee =
      Call == nullptr ? nullptr : Call->getCalledFunction();
  if (Callee == nullptr) {
    return {};
  }
  llvm::StringRef Name = Callee->getName();
  if ((Name == "evm.storage.slot" || Name == "evm_sload") &&
      Call->arg_size() >= 1) {
    if (const StorageSlotInfo *Info =
            storageSlotInfoForValue(*Call->getArgOperand(0))) {
      return {Info->IsMapping, Info->IsArray};
    }
    return {};
  }
  // Nested map.value / array.elem results are not necessarily indexable by the
  // declaration we emitted (mapping values are often flattened to uint256 by
  // TypePrinter).  Only a direct slot carries reliable container shape.
  return {};
}

// A recovered expression that is exactly a container-typed state variable
// (mapping/array) cannot be used as a word.  The unknown-shape fallbacks below
// keep the base expression readable, so they have to reject that case.
bool rendersAsContainerStateVariable(const ExprPtr &Expr) {
  const auto *Identifier = std::get_if<IdentifierExpr>(&Expr->Node);
  if (Identifier == nullptr || ActiveStorageSlots == nullptr) {
    return false;
  }
  for (const auto &Entry : *ActiveStorageSlots) {
    if (Entry.second.Name == Identifier->Name) {
      return Entry.second.IsMapping || Entry.second.IsArray;
    }
  }
  return false;
}

std::optional<ExprPtr> storageRefExpr(const llvm::Value &V);

std::optional<ExprPtr> storageSlotAddressExpr(const llvm::Value &V) {
  const auto *Call = llvm::dyn_cast<llvm::CallBase>(&V);
  if (Call == nullptr || Call->getCalledFunction() == nullptr) {
    return std::nullopt;
  }
  llvm::StringRef Name = Call->getCalledFunction()->getName();
  if (Name == "evm.storage.slot" && Call->arg_size() >= 1) {
    ExprPtr Slot = wordOperandExpr(valueExpr(*Call->getArgOperand(0)),
                                   *Call->getArgOperand(0));
    if (containsUnresolvedValue(Slot) || containsBareDynamicValue(Slot)) {
      return std::nullopt;
    }
    return Slot;
  }
  if (Name == "evm.storage.map.value" && Call->arg_size() >= 2) {
    std::optional<ExprPtr> BaseAddr =
        storageSlotAddressExpr(*Call->getArgOperand(0));
    if (!BaseAddr.has_value()) {
      return std::nullopt;
    }
    ExprPtr Key = wordOperandExpr(valueExpr(*Call->getArgOperand(1)),
                                  *Call->getArgOperand(1));
    if (containsUnresolvedValue(Key) || containsBareDynamicValue(Key)) {
      return std::nullopt;
    }
    ExprPtr Encoded = makeExpr(CallExpr{
        makeExpr(MemberAccessExpr{makeExpr(IdentifierExpr{"abi"}), "encode"}),
        {std::move(Key), std::move(*BaseAddr)},
        {}});
    ExprPtr Hash = makeExpr(CallExpr{
        makeExpr(IdentifierExpr{"keccak256"}), {std::move(Encoded)}, {}});
    return makeExpr(CallExpr{
        makeExpr(IdentifierExpr{"uint256"}), {std::move(Hash)}, {}});
  }
  if (Name == "evm.storage.dynamic_array.elem" && Call->arg_size() >= 2) {
    std::optional<ExprPtr> BaseAddr =
        storageSlotAddressExpr(*Call->getArgOperand(0));
    if (!BaseAddr.has_value()) {
      return std::nullopt;
    }
    ExprPtr Idx = wordOperandExpr(valueExpr(*Call->getArgOperand(1)),
                                  *Call->getArgOperand(1));
    if (containsUnresolvedValue(Idx) || containsBareDynamicValue(Idx)) {
      return std::nullopt;
    }
    ExprPtr Encoded = makeExpr(CallExpr{
        makeExpr(MemberAccessExpr{makeExpr(IdentifierExpr{"abi"}), "encode"}),
        {std::move(*BaseAddr)},
        {}});
    ExprPtr Hash = makeExpr(CallExpr{
        makeExpr(IdentifierExpr{"keccak256"}), {std::move(Encoded)}, {}});
    ExprPtr DataBase = makeExpr(CallExpr{
        makeExpr(IdentifierExpr{"uint256"}), {std::move(Hash)}, {}});
    return makeBinaryExpr(std::move(DataBase), "+", std::move(Idx), 11);
  }
  if (Name == "evm.storage.static_array.elem" && Call->arg_size() >= 2) {
    std::optional<ExprPtr> BaseAddr =
        storageSlotAddressExpr(*Call->getArgOperand(0));
    if (!BaseAddr.has_value()) {
      return std::nullopt;
    }
    ExprPtr Idx = wordOperandExpr(valueExpr(*Call->getArgOperand(1)),
                                  *Call->getArgOperand(1));
    if (containsUnresolvedValue(Idx) || containsBareDynamicValue(Idx)) {
      return std::nullopt;
    }
    return makeBinaryExpr(std::move(*BaseAddr), "+", std::move(Idx), 11);
  }
  if (Name == "evm.storage.field" && Call->arg_size() >= 1) {
    std::optional<ExprPtr> BaseAddr =
        storageSlotAddressExpr(*Call->getArgOperand(0));
    if (!BaseAddr.has_value()) {
      return std::nullopt;
    }
    if (Call->arg_size() >= 2) {
      ExprPtr Off = wordOperandExpr(valueExpr(*Call->getArgOperand(1)),
                                    *Call->getArgOperand(1));
      if (containsUnresolvedValue(Off) || containsBareDynamicValue(Off)) {
        return std::nullopt;
      }
      return makeBinaryExpr(std::move(*BaseAddr), "+", std::move(Off), 11);
    }
    return BaseAddr;
  }
  return std::nullopt;
}

struct PackedBitRange {
  unsigned Offset = 0;
  unsigned Width = 0;
};

std::optional<PackedBitRange> parsePackedBitRange(const llvm::CallBase &Call) {
  if (Call.arg_size() < 3) {
    return std::nullopt;
  }
  const auto *Offset =
      llvm::dyn_cast<llvm::ConstantInt>(Call.getArgOperand(1));
  const auto *Width = llvm::dyn_cast<llvm::ConstantInt>(Call.getArgOperand(2));
  if (Offset == nullptr || Width == nullptr) {
    return std::nullopt;
  }
  const llvm::APInt &OffsetValue = Offset->getValue();
  const llvm::APInt &WidthValue = Width->getValue();
  if (OffsetValue.getActiveBits() > 64 || WidthValue.getActiveBits() > 64) {
    return std::nullopt;
  }
  uint64_t OffsetBits = OffsetValue.getZExtValue();
  uint64_t WidthBits = WidthValue.getZExtValue();
  if (OffsetBits >= 256 || WidthBits == 0 || WidthBits > 256 ||
      OffsetBits + WidthBits > 256) {
    return std::nullopt;
  }
  return PackedBitRange{static_cast<unsigned>(OffsetBits),
                        static_cast<unsigned>(WidthBits)};
}

ExprPtr makePackedLoadExpr(ExprPtr Load, PackedBitRange Range) {
  if (Range.Offset > 0) {
    Load = makeBinaryExpr(
        std::move(Load), ">>",
        makeExpr(LiteralExpr{formatInteger(llvm::APInt(256, Range.Offset)), ""}),
        8);
  }
  if (Range.Width < 256) {
    llvm::APInt Mask = llvm::APInt::getLowBitsSet(256, Range.Width);
    Load = makeBinaryExpr(std::move(Load), "&",
                          makeExpr(LiteralExpr{formatInteger(Mask), ""}), 7);
  }
  return Load;
}

std::optional<ExprPtr> makeEvmSloadExpr(const llvm::Value &SlotRef) {
  std::optional<ExprPtr> Addr = storageSlotAddressExpr(SlotRef);
  if (!Addr.has_value()) {
    return std::nullopt;
  }
  recordIntrinsicUse("__evm_sload");
  return makeExpr(CallExpr{makeExpr(IdentifierExpr{"__evm_sload"}),
                           {std::move(*Addr)}, {}});
}

std::optional<ExprPtr> storageHelperExpr(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr) {
    return std::nullopt;
  }
  llvm::StringRef Name = Callee->getName();

  if ((Name == "evm.storage.slot" || Name == "evm_sload") &&
      Call.arg_size() >= 1) {
    if (const StorageSlotInfo *Info =
            storageSlotInfoForValue(*Call.getArgOperand(0))) {
      // A mapping or array slot cannot be read as a whole word in Solidity:
      // the state variable has a container type, so the only expressible uses
      // are indexed accesses, which the dedicated storage helpers below match.
      if (Info->IsMapping || Info->IsArray) {
        return std::nullopt;
      }
      return makeExpr(IdentifierExpr{Info->Name});
    }
    return std::nullopt;
  }

  if ((Name == "evm.storage.load" || Name == "evm.storage.packed.load" ||
       Name == "evm.storage.field") &&
      Call.arg_size() >= 1) {
    std::optional<ExprPtr> Base = storageRefExpr(*Call.getArgOperand(0));
    StorageContainerShape Shape =
        storageContainerShapeForRef(*Call.getArgOperand(0));
    bool BaseIsContainer =
        Shape.IsArray || Shape.IsMapping ||
        (Base.has_value() && rendersAsContainerStateVariable(*Base));

    if (Name == "evm.storage.load") {
      if (!Base.has_value()) {
        if (std::optional<ExprPtr> Load =
                makeEvmSloadExpr(*Call.getArgOperand(0))) {
          return *Load;
        }
        return std::nullopt;
      }
      // A plain storage load on a dynamic-array slot reads its length word.
      if (Shape.IsArray) {
        return makeExpr(MemberAccessExpr{*Base, "length"});
      }
      // A whole mapping slot has no word-valued Solidity expression; only an
      // indexed access (evm.storage.map.value) can express it.
      if (Shape.IsMapping || rendersAsContainerStateVariable(*Base)) {
        return std::nullopt;
      }
      return *Base;
    }

    if (Name == "evm.storage.packed.load") {
      std::optional<PackedBitRange> Range = parsePackedBitRange(Call);
      if (Base.has_value() && !BaseIsContainer) {
        if (Range.has_value()) {
          return makePackedLoadExpr(*Base, *Range);
        }
        return *Base;
      }
      // A container-typed state variable cannot be read as a word by name, and
      // an unnamed slot reference still has a concrete storage address.  Fall
      // back to the raw sload escape, extracting packed bits when known.
      if (std::optional<ExprPtr> Load =
              makeEvmSloadExpr(*Call.getArgOperand(0))) {
        if (Range.has_value()) {
          return makePackedLoadExpr(*Load, *Range);
        }
        return *Load;
      }
      return std::nullopt;
    }

    // evm.storage.field: a non-zero or dynamic word offset is not a plain
    // struct member access here, so read the computed slot address directly.
    bool HasOffset = false;
    bool NonZeroOrDynamicOffset = false;
    if (Call.arg_size() >= 2) {
      HasOffset = true;
      const auto *Offset =
          llvm::dyn_cast<llvm::ConstantInt>(Call.getArgOperand(1));
      NonZeroOrDynamicOffset = Offset == nullptr || !Offset->isZero();
    }
    if (Base.has_value() && !BaseIsContainer && !NonZeroOrDynamicOffset) {
      return *Base;
    }
    std::optional<ExprPtr> Addr;
    if (HasOffset && NonZeroOrDynamicOffset) {
      Addr = storageSlotAddressExpr(Call);
    } else {
      Addr = storageSlotAddressExpr(*Call.getArgOperand(0));
      if (!Addr.has_value()) {
        Addr = storageSlotAddressExpr(Call);
      }
    }
    if (!Addr.has_value()) {
      return std::nullopt;
    }
    recordIntrinsicUse("__evm_sload");
    return makeExpr(CallExpr{makeExpr(IdentifierExpr{"__evm_sload"}),
                             {std::move(*Addr)}, {}});
  }

  if (Name == "evm.storage.map.value" && Call.arg_size() >= 2) {
    std::optional<ExprPtr> Base = storageRefExpr(*Call.getArgOperand(0));
    if (!Base.has_value()) {
      return std::nullopt;
    }
    if (storageContainerShapeForRef(*Call.getArgOperand(0)).IsMapping) {
      // State-variable types recovered by TypePrinter are always integer or
      // array keyed, so an address-valued index (msg.sender / an address ABI
      // parameter) needs the explicit uint256(uint160(...)) conversion.
      return makeExpr(IndexAccessExpr{
          *Base, wordCastAddressExpr(valueExpr(*Call.getArgOperand(1)))});
    }
    // The declared slot type is not known to be indexable; keep a readable
    // base expression instead of emitting an undeclared SSA name.  A bare
    // container name is not a word, so that case stays unresolved.
    if (rendersAsContainerStateVariable(*Base)) {
      return std::nullopt;
    }
    return *Base;
  }

  if (Name == "evm.storage.dynamic_array.elem" ||
      Name == "evm.storage.static_array.elem") {
    if (Call.arg_size() < 2) {
      return std::nullopt;
    }
    std::optional<ExprPtr> Base = storageRefExpr(*Call.getArgOperand(0));
    if (!Base.has_value()) {
      return std::nullopt;
    }
    if (storageContainerShapeForRef(*Call.getArgOperand(0)).IsArray) {
      return makeExpr(IndexAccessExpr{
          *Base, wordCastAddressExpr(valueExpr(*Call.getArgOperand(1)))});
    }
    if (rendersAsContainerStateVariable(*Base)) {
      return std::nullopt;
    }
    return *Base;
  }

  if (Name == "evm.storage.dynamic_array.length.load" &&
      Call.arg_size() >= 1) {
    std::optional<ExprPtr> Base = storageRefExpr(*Call.getArgOperand(0));
    if (!Base.has_value()) {
      return std::nullopt;
    }
    if (storageContainerShapeForRef(*Call.getArgOperand(0)).IsArray) {
      return makeExpr(MemberAccessExpr{*Base, "length"});
    }
    return *Base;
  }

  if (Name.starts_with("evm.storage.bytes.") && Call.arg_size() >= 1) {
    std::optional<ExprPtr> Base = storageRefExpr(*Call.getArgOperand(0));
    StorageContainerShape Shape =
        storageContainerShapeForRef(*Call.getArgOperand(0));
    if (Base.has_value() && !Shape.IsArray && !Shape.IsMapping &&
        !rendersAsContainerStateVariable(*Base)) {
      return *Base;
    }
    if (std::optional<ExprPtr> Load =
            makeEvmSloadExpr(*Call.getArgOperand(0))) {
      return *Load;
    }
    return std::nullopt;
  }

  return std::nullopt;
}

std::optional<ExprPtr> storageRefExpr(const llvm::Value &V) {
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&V)) {
    // A storage reference is also used as the base of a mapping/array access,
    // which is exactly the shape the whole-word read guard in
    // storageHelperExpr() rejects.  Resolve the base name directly.
    const llvm::Function *Callee = Call->getCalledFunction();
    if (Callee != nullptr && Call->arg_size() >= 1 &&
        (Callee->getName() == "evm.storage.slot" ||
         Callee->getName() == "evm_sload")) {
      if (const StorageSlotInfo *Info =
              storageSlotInfoForValue(*Call->getArgOperand(0))) {
        return makeExpr(IdentifierExpr{Info->Name});
      }
    }
    return storageHelperExpr(*Call);
  }
  return std::nullopt;
}

// Recognize the canonical checked-calldata word load produced by
// EvmCalldataAccessPass:
//   %checked = call ptr @notdec_evm_calldata_min_size(calldata, min_size)
//   %addr    = add (ptrtoint %checked), 4 + 32*i
//   %load    = load i256, inttoptr %addr
// and map it back to the i-th Solidity ABI argument.
std::optional<unsigned>
matchCalldataArgumentIndex(const llvm::Value &V) {
  const auto *Load = llvm::dyn_cast<llvm::LoadInst>(&V);
  const auto *ITP = Load == nullptr
                        ? nullptr
                        : llvm::dyn_cast<llvm::IntToPtrInst>(
                              Load->getPointerOperand());
  const auto *Add = ITP == nullptr
                        ? nullptr
                        : llvm::dyn_cast<llvm::BinaryOperator>(ITP->getOperand(0));
  if (Add == nullptr || Add->getOpcode() != llvm::Instruction::Add) {
    return std::nullopt;
  }
  const auto *Offset = llvm::dyn_cast<llvm::ConstantInt>(Add->getOperand(1));
  const auto *Base = Add->getOperand(0);
  if (Offset == nullptr) {
    Offset = llvm::dyn_cast<llvm::ConstantInt>(Add->getOperand(0));
    Base = Add->getOperand(1);
  }
  const auto *PTI = llvm::dyn_cast<llvm::PtrToIntInst>(Base);
  const auto *Call = PTI == nullptr
                         ? nullptr
                         : llvm::dyn_cast<llvm::CallBase>(PTI->getOperand(0));
  if (Offset == nullptr || Call == nullptr ||
      Call->getCalledFunction() == nullptr ||
      Call->getCalledFunction()->getName() !=
          "notdec_evm_calldata_min_size") {
    return std::nullopt;
  }
  if (Offset->getValue().getActiveBits() > 64) {
    return std::nullopt;
  }
  std::uint64_t ByteOffset = Offset->getZExtValue();
  if (ByteOffset < 4 || (ByteOffset - 4) % 32 != 0) {
    return std::nullopt;
  }
  return static_cast<unsigned>((ByteOffset - 4) / 32);
}

// Metadata written by EvmCalldataAccessPass carries the ABI argument index as
// a decimal MDString.  Keep the parser strict so a malformed annotation falls
// back to the IR shape matcher instead of naming the wrong parameter.
std::optional<unsigned> parseUnsignedDecimal(llvm::StringRef Text) {
  if (Text.empty()) {
    return std::nullopt;
  }
  unsigned Value = 0;
  for (char C : Text) {
    if (C < '0' || C > '9') {
      return std::nullopt;
    }
    Value = Value * 10 + static_cast<unsigned>(C - '0');
    if (Value > 4096) {
      return std::nullopt;
    }
  }
  return Value;
}

// A raw calldata word can only stand in for an ABI parameter whose Solidity
// type is word-like.  bool/bytesN/bytes/string/array parameters need explicit
// lowering (bool -> x ? 1 : 0, bytesN -> uintN(x), ...), so keep the unresolved
// placeholder until that exists.  Address is integer-valued and is already cast
// by wordCastAddressExpr() at arithmetic/comparison/index sites.
bool isWordLikeParameter(llvm::StringRef Name) {
  if (ActiveParameterTypes == nullptr) {
    return true;
  }
  auto It = ActiveParameterTypes->find(Name.str());
  if (It == ActiveParameterTypes->end()) {
    return true;
  }
  llvm::StringRef Type = It->second;
  if (Type == "address") {
    return true;
  }
  if (!Type.starts_with("uint") && !Type.starts_with("int")) {
    return false;
  }
  return Type.find('[') == llvm::StringRef::npos;
}

// Resolve a pass-provided "notdec.solidity.calldata.index" annotation to the
// Solidity parameter identifier.  Shared by direct calldata loads and the
// results of outlined ABI decoder helpers.
std::optional<ExprPtr> annotatedAbiArgumentExpr(const llvm::Instruction &I) {
  std::optional<std::string> ArgumentIndex =
      BodyBuilder::getStringMetadata(I, "notdec.solidity.calldata.index");
  if (!ArgumentIndex.has_value()) {
    return std::nullopt;
  }
  std::optional<unsigned> Parsed = parseUnsignedDecimal(*ArgumentIndex);
  if (!Parsed.has_value()) {
    return std::nullopt;
  }
  constexpr unsigned kRuntimeArgs = 4;
  const unsigned NameIndex = kRuntimeArgs + *Parsed;
  if (ActiveArgumentNames == nullptr ||
      NameIndex >= ActiveArgumentNames->size()) {
    return std::nullopt;
  }
  const std::string &Name = (*ActiveArgumentNames)[NameIndex];
  if (Name.empty() || !isWordLikeParameter(Name)) {
    return std::nullopt;
  }
  return makeExpr(IdentifierExpr{Name});
}

bool containsBareDynamicValue(const ExprPtr &Expr);

// Resolve the length word of a dynamic calldata argument (the load the pass
// annotates at "head + 4").  The ABI tail length is a byte count, which is
// exactly .length for bytes and string.  Dynamic arrays measure elements, so
// they stay unresolved until the element width is known.
std::optional<ExprPtr> annotatedAbiLengthExpr(const llvm::Instruction &I) {
  std::optional<std::string> ArgumentIndex =
      BodyBuilder::getStringMetadata(I, "notdec.solidity.calldata.length");
  if (!ArgumentIndex.has_value()) {
    return std::nullopt;
  }
  std::optional<unsigned> Parsed = parseUnsignedDecimal(*ArgumentIndex);
  if (!Parsed.has_value() || ActiveArgumentNames == nullptr ||
      ActiveParameterTypes == nullptr) {
    return std::nullopt;
  }
  constexpr unsigned kRuntimeArgs = 4;
  const unsigned NameIndex = kRuntimeArgs + *Parsed;
  if (NameIndex >= ActiveArgumentNames->size()) {
    return std::nullopt;
  }
  const std::string &Name = (*ActiveArgumentNames)[NameIndex];
  if (Name.empty()) {
    return std::nullopt;
  }
  auto It = ActiveParameterTypes->find(Name);
  if (It == ActiveParameterTypes->end()) {
    return std::nullopt;
  }
  if (It->second == "bytes") {
    return makeExpr(MemberAccessExpr{makeExpr(IdentifierExpr{Name}), "length"});
  }
  if (It->second == "string") {
    // string has no .length member in Solidity; the calldata byte count is
    // bytes(s).length.
    ExprPtr AsBytes = makeExpr(CallExpr{makeExpr(IdentifierExpr{"bytes"}),
                                        {makeExpr(IdentifierExpr{Name})}, {}});
    return makeExpr(MemberAccessExpr{std::move(AsBytes), "length"});
  }
  return std::nullopt;
}

// A pointer that stands for calldata byte 0: the entry/helper "%calldata"
// argument, or the view/min-size calls EvmCalldataAccessPass inserts.
bool isCalldataBasePointer(const llvm::Value &V) {
  if (const auto *Arg = llvm::dyn_cast<llvm::Argument>(&V)) {
    return Arg->getType()->isPointerTy() &&
           (Arg->getName() == "calldata" ||
            (Arg->getArgNo() == 1 && Arg->getParent() != nullptr));
  }
  const auto *Call = llvm::dyn_cast<llvm::CallBase>(&V);
  if (Call == nullptr) {
    return false;
  }
  const llvm::Function *Callee = Call->getCalledFunction();
  if (Callee == nullptr) {
    return false;
  }
  llvm::StringRef Name = Callee->getName();
  return Name == "notdec_evm_calldata_view" ||
         Name == "notdec_evm_calldata_min_size";
}

// True when the value's definition chain reaches a ptrtoint or another
// pointer-to-word conversion.  The EVM memory model addresses memory with a
// plain i256 byte offset (inttoptr of a word), while calldata and returndata
// buffers are real pointers that are converted with ptrtoint; an offset whose
// chain contains one of those describes a pointer access, not a memory offset.
bool dependsOnPointerAddress(const llvm::Value &V) {
  llvm::SmallVector<const llvm::Value *, 16> Worklist{&V};
  llvm::SmallPtrSet<const llvm::Value *, 32> Seen;
  unsigned Budget = 64;
  while (!Worklist.empty()) {
    if (Budget-- == 0) {
      // Too deep to classify: stay conservative and do not claim the offset
      // refers to EVM memory.
      return true;
    }
    const llvm::Value *Current = Worklist.pop_back_val();
    if (Current == nullptr || !Seen.insert(Current).second) {
      continue;
    }
    if (llvm::isa<llvm::PtrToIntInst>(Current)) {
      return true;
    }
    if (const auto *Expr = llvm::dyn_cast<llvm::ConstantExpr>(Current)) {
      if (Expr->getOpcode() == llvm::Instruction::PtrToInt) {
        return true;
      }
      continue;
    }
    const auto *Inst = llvm::dyn_cast<llvm::Instruction>(Current);
    if (Inst == nullptr) {
      continue;
    }
    for (const llvm::Use &Operand : Inst->operands()) {
      Worklist.push_back(Operand.get());
    }
  }
  return false;
}

// The EVM byte offset word behind a lowered memory pointer: the memory model
// either converts the offset directly (inttoptr) or indexes the module's
// memory array.  Every other pointer shape (calldata views, calloc-backed
// return buffers, helper formals) yields null.
const llvm::Value *memoryOffsetOfPointer(const llvm::Value *Pointer) {
  if (Pointer == nullptr) {
    return nullptr;
  }
  if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(Pointer)) {
    return ITP->getOperand(0);
  }
  if (const auto *Expr = llvm::dyn_cast<llvm::ConstantExpr>(Pointer);
      Expr != nullptr && Expr->getOpcode() == llvm::Instruction::IntToPtr) {
    return Expr->getOperand(0);
  }
  if (const auto *GEP = llvm::dyn_cast<llvm::GetElementPtrInst>(Pointer);
      GEP != nullptr && GEP->getNumOperands() == 3) {
    const auto *Base =
        llvm::dyn_cast<llvm::GlobalVariable>(GEP->getPointerOperand());
    if (Base != nullptr && Base->getName().starts_with("notdec_evm_memory")) {
      return GEP->getOperand(2);
    }
  }
  return nullptr;
}

// MemoryBufferAnalysis rewrites a dynamic buffer's base from an EVM memory
// address into ptrtoint(calloc(...)): a host pointer word, which neither
// Solidity nor Yul can produce.  Render it as a stable symbolic base per
// allocation so the offset arithmetic built on it (the free-memory-pointer
// bookkeeping and everything derived from it) stays expressible.
std::map<const llvm::Value *, unsigned> ActiveAllocBases;
unsigned NextAllocBase = 0;

bool isHostAllocationPointer(const llvm::Value *V) {
  const auto *Call = llvm::dyn_cast_or_null<llvm::CallBase>(V);
  const llvm::Function *Callee =
      Call == nullptr ? nullptr : Call->getCalledFunction();
  if (Callee == nullptr) {
    return false;
  }
  return Callee->getName() == "calloc" ||
         Callee->getName() == "calloc_unbounded";
}

std::optional<ExprPtr> allocBaseForPointer(const llvm::Value *Ptr) {
  if (Ptr == nullptr || !isHostAllocationPointer(Ptr)) {
    return std::nullopt;
  }
  // The same pointer always maps to the same index, so a helper body that
  // is re-rendered during the emittability fixed point stays identical.
  auto It = ActiveAllocBases.find(Ptr);
  unsigned Index = 0;
  if (It == ActiveAllocBases.end()) {
    Index = NextAllocBase++;
    ActiveAllocBases.emplace(Ptr, Index);
  } else {
    Index = It->second;
  }
  recordIntrinsicUse("__evm_alloc_base");
  return makeExpr(CallExpr{
      makeExpr(IdentifierExpr{"__evm_alloc_base"}),
      {makeExpr(LiteralExpr{std::to_string(Index), ""})}, {}});
}

std::optional<ExprPtr> allocBaseExpr(const llvm::Value &V) {
  const auto *PtrToInt = llvm::dyn_cast<llvm::PtrToIntInst>(&V);
  if (PtrToInt == nullptr) {
    return std::nullopt;
  }
  return allocBaseForPointer(PtrToInt->getOperand(0));
}

// Low-level escapes for the remaining environment/state opcodes that have no
// high-level Solidity form.  evm2llvm passes the EVM pop order straight through
// and each of these mirrors a same-named Yul builtin argument for argument, so
// the table only needs the word-argument count: everything before it is one of
// the runtime handles the generated Solidity does not declare.
struct EvmBuiltinEscape {
  llvm::StringRef Callee;
  llvm::StringRef Intrinsic;
  unsigned Words;
};

const EvmBuiltinEscape kEvmBuiltinEscapes[] = {
    {"evm_returndatasize", "__evm_returndatasize", 0},
    {"evm_codesize", "__evm_codesize", 0},
    {"evm_extcodesize", "__evm_extcodesize", 1},
    {"evm_extcodehash", "__evm_extcodehash", 1},
    {"evm_byte", "__evm_byte", 2},
    {"evm_tload", "__evm_tload", 1},
    {"evm_blockhash", "__evm_blockhash", 1},
    {"evm_create", "__evm_create", 3},
    {"evm_tstore", "__evm_tstore", 2},
};

std::optional<ExprPtr> evmBuiltinEscapeExpr(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr || Call.arg_size() < 1) {
    return std::nullopt;
  }
  for (const EvmBuiltinEscape &Spec : kEvmBuiltinEscapes) {
    if (Callee->getName() != Spec.Callee ||
        Call.arg_size() < Spec.Words) {
      continue;
    }
    unsigned Leading = Call.arg_size() - Spec.Words;
    for (unsigned I = 0; I < Leading; ++I) {
      if (!Call.getArgOperand(I)->getType()->isPointerTy()) {
        return std::nullopt;
      }
    }
    std::vector<ExprPtr> Args;
    Args.reserve(Spec.Words);
    for (unsigned I = Leading; I < Call.arg_size(); ++I) {
      const llvm::Value *Operand = Call.getArgOperand(I);
      ExprPtr Arg = wordOperandExpr(valueExpr(*Operand), *Operand);
      if (containsUnresolvedValue(Arg) || containsBareDynamicValue(Arg)) {
        return std::nullopt;
      }
      Args.push_back(std::move(Arg));
    }
    recordIntrinsicUse(Spec.Intrinsic.str());
    return makeExpr(CallExpr{makeExpr(IdentifierExpr{Spec.Intrinsic.str()}),
                             std::move(Args), {}});
  }
  return std::nullopt;
}

// Low-level escape: the EVM CALL family.  Once the call data lives in memory
// there is no high-level Solidity form for it, so the opcode is rendered through
// the assembly prelude; the first three IR arguments are the mem/returndata/env
// runtime pointers, which the generated Solidity does not declare.
std::optional<ExprPtr> evmCallEscapeExpr(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr) {
    return std::nullopt;
  }
  llvm::StringRef Name = Callee->getName();
  llvm::StringRef Intrinsic;
  unsigned WordArgs = 0;
  if (Name == "evm_call") {
    Intrinsic = "__evm_call";
    WordArgs = 7;
  } else if (Name == "evm_callcode") {
    Intrinsic = "__evm_callcode";
    WordArgs = 7;
  } else if (Name == "evm_delegatecall") {
    Intrinsic = "__evm_delegatecall";
    WordArgs = 6;
  } else if (Name == "evm_staticcall") {
    Intrinsic = "__evm_staticcall";
    WordArgs = 6;
  } else {
    return std::nullopt;
  }
  constexpr unsigned kRuntimeArgs = 3;
  if (Call.arg_size() != kRuntimeArgs + WordArgs) {
    return std::nullopt;
  }
  std::vector<ExprPtr> Args;
  Args.reserve(WordArgs);
  for (unsigned I = 0; I < WordArgs; ++I) {
    const llvm::Value *Operand = Call.getArgOperand(kRuntimeArgs + I);
    ExprPtr Arg = wordOperandExpr(valueExpr(*Operand), *Operand);
    if (containsUnresolvedValue(Arg) || containsBareDynamicValue(Arg)) {
      return std::nullopt;
    }
    Args.push_back(std::move(Arg));
  }
  recordIntrinsicUse(Intrinsic.str());
  return makeExpr(CallExpr{makeExpr(IdentifierExpr{Intrinsic.str()}),
                           std::move(Args), {}});
}

// Low-level escape: a word read from EVM memory.  The backend does not
// materialize memory as Solidity variables, so such a read has no high-level
// expression, but it is still a real value; render it as the __evm_mload
// intrinsic instead of collapsing it to an unresolved placeholder.
std::optional<ExprPtr> allocPointerAddressExpr(const llvm::Value *Ptr,
                                               unsigned Depth = 0);

std::optional<ExprPtr> rawMemoryLoadExpr(const llvm::LoadInst &Load) {
  if (!Load.getType()->isIntegerTy(256)) {
    return std::nullopt;
  }
  if (llvm::isa<llvm::ConstantPointerNull>(Load.getPointerOperand())) {
    recordIntrinsicUse("__evm_mload");
    return makeExpr(CallExpr{makeExpr(IdentifierExpr{"__evm_mload"}),
                             {makeExpr(LiteralExpr{"0", ""})},
                             {}});
  }
  const llvm::Value *Pointer = Load.getPointerOperand();
  const llvm::Value *Offset = memoryOffsetOfPointer(Pointer);
  if (Offset == nullptr) {
    // A direct calloc-backed pointer (or a GEP off one) has no EVM memory
    // offset; render its load through the symbolic allocation base.  Never
    // reinterpret a demoted-slot load as an allocation address here.
    if (demotedSlotName(Pointer) != nullptr) {
      return std::nullopt;
    }
    auto AllocAddr = allocPointerAddressExpr(Pointer);
    if (!AllocAddr || containsBareDynamicValue(*AllocAddr) ||
        containsUnresolvedValue(*AllocAddr)) {
      return std::nullopt;
    }
    recordIntrinsicUse("__evm_mload");
    return makeExpr(CallExpr{makeExpr(IdentifierExpr{"__evm_mload"}),
                             {std::move(*AllocAddr)}, {}});
  }
  if (dependsOnPointerAddress(*Offset)) {
    return std::nullopt;
  }
  ExprPtr OffsetExpr = valueExpr(*Offset);
  // An escape is only an improvement while its operands are recovered: an
  // unresolved offset would repeat (and multiply) the same placeholder instead
  // of keeping the single, compact one for the load itself.
  if (containsBareDynamicValue(OffsetExpr) || containsUnresolvedValue(OffsetExpr)) {
    return std::nullopt;
  }
  recordIntrinsicUse("__evm_mload");
  return makeExpr(CallExpr{
      makeExpr(IdentifierExpr{"__evm_mload"}),
      {wordOperandExpr(std::move(OffsetExpr), *Offset)}, {}});
}

ExprPtr makeEvmMloadExpr(ExprPtr OffsetExpr, std::uint64_t ByteOff) {
  ExprPtr Addr = std::move(OffsetExpr);
  if (ByteOff != 0) {
    Addr = makeBinaryExpr(std::move(Addr), "+",
                          makeExpr(LiteralExpr{std::to_string(ByteOff), ""}),
                          11);
  }
  recordIntrinsicUse("__evm_mload");
  return makeExpr(CallExpr{makeExpr(IdentifierExpr{"__evm_mload"}),
                           {std::move(Addr)}, {}});
}

std::optional<ExprPtr> allocPointerAddressExpr(const llvm::Value *Ptr,
                                               unsigned Depth) {
  if (Depth > 8) {
    return std::nullopt;
  }
  if (Ptr == nullptr) {
    return std::nullopt;
  }
  Ptr = Ptr->stripPointerCasts();
  if (auto Base = allocBaseForPointer(Ptr)) {
    return Base;
  }
  if (const auto *PtrLoad = llvm::dyn_cast<llvm::LoadInst>(Ptr)) {
    if (const std::string *Slot =
            demotedSlotName(PtrLoad->getPointerOperand())) {
      return makeExpr(IdentifierExpr{*Slot});
    }
    return std::nullopt;
  }
  if (const auto *GEP = llvm::dyn_cast<llvm::GetElementPtrInst>(Ptr)) {
    auto Base = allocPointerAddressExpr(GEP->getPointerOperand(), Depth + 1);
    if (!Base) {
      return std::nullopt;
    }
    llvm::APInt ConstOff(64, 0);
    if (GEP->accumulateConstantOffset(GEP->getModule()->getDataLayout(),
                                     ConstOff) &&
        !ConstOff.isNegative()) {
      if (ConstOff == 0) {
        return Base;
      }
      return makeExpr(BinaryExpr{
          std::move(*Base), "+",
          makeExpr(LiteralExpr{
              std::to_string(ConstOff.getZExtValue()), ""})});
    }
    if (GEP->getNumIndices() == 1 &&
        GEP->getSourceElementType()->isIntegerTy(8)) {
      ExprPtr OffExpr = valueExpr(*GEP->getOperand(1));
      if (!containsBareDynamicValue(OffExpr) &&
          !containsUnresolvedValue(OffExpr)) {
        return makeExpr(BinaryExpr{
            std::move(*Base), "+",
            wordOperandExpr(std::move(OffExpr), *GEP->getOperand(1))});
      }
    }
    return std::nullopt;
  }
  if (const auto *IntToPtr = llvm::dyn_cast<llvm::IntToPtrInst>(Ptr)) {
    const llvm::Value *IntVal = IntToPtr->getOperand(0);
    ExprPtr OffExpr = valueExpr(*IntVal);
    if (!containsBareDynamicValue(OffExpr) &&
        !containsUnresolvedValue(OffExpr)) {
      return wordOperandExpr(std::move(OffExpr), *IntVal);
    }
    return std::nullopt;
  }
  return std::nullopt;
}

std::optional<ExprPtr> rawAllocLoadExpr(const llvm::LoadInst &Load) {
  if (!Load.getType()->isIntegerTy(256)) {
    return std::nullopt;
  }
  auto Addr = allocPointerAddressExpr(Load.getPointerOperand());
  if (!Addr) {
    return std::nullopt;
  }
  recordIntrinsicUse("__evm_mload");
  return makeExpr(
      CallExpr{makeExpr(IdentifierExpr{"__evm_mload"}), {std::move(*Addr)}, {}});
}

// Low-level escape: a calldata word read the pass marked raw.  The rewritten
// shape is inttoptr(add(ptrtoint(<calldata base>), offset)); render it as the
// __evm_calldataload intrinsic so the value stays representable (and
// compilable through the assembly prelude) instead of becoming unresolved.
std::optional<ExprPtr> rawCalldataLoadExpr(const llvm::LoadInst &Load) {
  if (!BodyBuilder::getStringMetadata(Load, "notdec.solidity.calldata.raw")
           .has_value()) {
    return std::nullopt;
  }
  if (isCalldataBasePointer(*Load.getPointerOperand())) {
    recordIntrinsicUse("__evm_calldataload");
    return makeExpr(CallExpr{makeExpr(IdentifierExpr{"__evm_calldataload"}),
                             {makeExpr(LiteralExpr{"0", ""})},
                             {}});
  }
  if (const auto *GEP =
          llvm::dyn_cast<llvm::GetElementPtrInst>(Load.getPointerOperand())) {
    if (isCalldataBasePointer(*GEP->getPointerOperand()) &&
        GEP->getNumIndices() == 1 &&
        GEP->getSourceElementType()->isIntegerTy(8)) {
      ExprPtr OffsetExpr = valueExpr(*GEP->getOperand(1));
      if (!containsBareDynamicValue(OffsetExpr) &&
          !containsUnresolvedValue(OffsetExpr)) {
        recordIntrinsicUse("__evm_calldataload");
        return makeExpr(CallExpr{
            makeExpr(IdentifierExpr{"__evm_calldataload"}),
            {wordOperandExpr(std::move(OffsetExpr), *GEP->getOperand(1))},
            {}});
      }
    }
  }
  const auto *IntToPtr =
      llvm::dyn_cast<llvm::IntToPtrInst>(Load.getPointerOperand());
  if (IntToPtr == nullptr) {
    return std::nullopt;
  }
  const auto *Add =
      llvm::dyn_cast<llvm::BinaryOperator>(IntToPtr->getOperand(0));
  if (Add == nullptr || Add->getOpcode() != llvm::Instruction::Add) {
    return std::nullopt;
  }
  const llvm::Value *Offset = nullptr;
  for (unsigned I = 0; I < 2; ++I) {
    const auto *BaseInt = llvm::dyn_cast<llvm::PtrToIntInst>(Add->getOperand(I));
    if (BaseInt != nullptr && isCalldataBasePointer(*BaseInt->getOperand(0))) {
      Offset = Add->getOperand(1 - I);
      break;
    }
  }
  if (Offset == nullptr) {
    return std::nullopt;
  }
  ExprPtr OffsetExpr = valueExpr(*Offset);
  // A word formal can shadow a dynamic ABI parameter name (both spelled
  // "argN"): using the bare name in arithmetic/serialization is invalid
  // Solidity.  Keep the load unresolved instead of emitting invalid code.
  if (containsBareDynamicValue(OffsetExpr)) {
    return std::nullopt;
  }
  recordIntrinsicUse("__evm_calldataload");
  return makeExpr(CallExpr{
      makeExpr(IdentifierExpr{"__evm_calldataload"}),
      {wordOperandExpr(std::move(OffsetExpr), *Offset)}, {}});
}

bool isMsgSenderExpr(const ExprPtr &Expr) {
  const auto *Member =
      Expr == nullptr ? nullptr : std::get_if<MemberAccessExpr>(&Expr->Node);
  if (Member == nullptr || Member->Member != "sender" || !Member->Base) {
    return false;
  }
  const auto *Base = std::get_if<IdentifierExpr>(&Member->Base->Node);
  return Base != nullptr && Base->Name == "msg";
}

bool isAddressTypedIdentifier(const ExprPtr &Expr) {
  const auto *Id =
      Expr == nullptr ? nullptr : std::get_if<IdentifierExpr>(&Expr->Node);
  if (Id == nullptr || ActiveParameterTypes == nullptr) {
    return false;
  }
  auto It = ActiveParameterTypes->find(Id->Name);
  return It != ActiveParameterTypes->end() && It->second == "address";
}

// Address-valued expressions need an explicit uint conversion before they can
// take part in arithmetic/comparison against the word-typed recovered state.
bool isAddressValuedExpr(const ExprPtr &Expr) {
  if (Expr == nullptr) {
    return false;
  }
  if (isMsgSenderExpr(Expr) || isAddressTypedIdentifier(Expr)) {
    return true;
  }
  if (const auto *Member = std::get_if<MemberAccessExpr>(&Expr->Node)) {
    const auto *Base =
        Member->Base == nullptr
            ? nullptr
            : std::get_if<IdentifierExpr>(&Member->Base->Node);
    if (Base == nullptr) {
      return false;
    }
    return (Base->Name == "tx" && Member->Member == "origin") ||
           (Base->Name == "block" && Member->Member == "coinbase");
  }
  // address(this)
  const auto *Call = std::get_if<CallExpr>(&Expr->Node);
  if (Call == nullptr || Call->Callee == nullptr ||
      Call->Arguments.size() != 1) {
    return false;
  }
  const auto *Callee = std::get_if<IdentifierExpr>(&Call->Callee->Node);
  const auto *Argument =
      Call->Arguments.front() == nullptr
          ? nullptr
          : std::get_if<IdentifierExpr>(&Call->Arguments.front()->Node);
  return Callee != nullptr && Argument != nullptr && Callee->Name == "address" &&
         Argument->Name == "this";
}

// block.coinbase is address payable, and uint160() only accepts a plain
// address, so it needs one extra address() conversion first.
bool isAddressPayableValuedExpr(const ExprPtr &Expr) {
  if (Expr == nullptr) {
    return false;
  }
  const auto *Member = std::get_if<MemberAccessExpr>(&Expr->Node);
  const auto *Base =
      Member == nullptr || Member->Base == nullptr
          ? nullptr
          : std::get_if<IdentifierExpr>(&Member->Base->Node);
  return Base != nullptr && Base->Name == "block" &&
         Member->Member == "coinbase";
}

bool isBoolReturnType() {
  return ActiveReturnTypes != nullptr && !ActiveReturnTypes->empty() &&
         ActiveReturnTypes->front() == "bool";
}

// valueExpr() unwraps zext i1, so a word stored from a comparison still prints
// as a Solidity bool.  Contexts that need a word (multi-word ABI returns) have
// to lower such expressions to 0/1.
bool isBoolValuedExpr(const ExprPtr &Expr) {
  if (Expr == nullptr) {
    return false;
  }
  if (const auto *Id = std::get_if<IdentifierExpr>(&Expr->Node)) {
    if (ActiveParameterTypes == nullptr) {
      return false;
    }
    auto It = ActiveParameterTypes->find(Id->Name);
    return It != ActiveParameterTypes->end() && It->second == "bool";
  }
  if (const auto *Binary = std::get_if<BinaryExpr>(&Expr->Node)) {
    const std::string &Op = Binary->Operator;
    return Op == "==" || Op == "!=" || Op == "<" || Op == "<=" ||
           Op == ">" || Op == ">=" || Op == "&&" || Op == "||";
  }
  if (const auto *Unary = std::get_if<UnaryExpr>(&Expr->Node)) {
    return Unary->Prefix && Unary->Operator == "!";
  }
  if (const auto *Literal = std::get_if<LiteralExpr>(&Expr->Node)) {
    return Literal->Text == "true" || Literal->Text == "false";
  }
  if (const auto *Conditional = std::get_if<ConditionalExpr>(&Expr->Node)) {
    return isBoolValuedExpr(Conditional->TrueValue) &&
           isBoolValuedExpr(Conditional->FalseValue);
  }
  return false;
}

ExprPtr wordCastAddressExpr(ExprPtr Expr) {
  if (!isAddressValuedExpr(Expr)) {
    return Expr;
  }
  if (isAddressPayableValuedExpr(Expr)) {
    Expr = makeExpr(CallExpr{makeExpr(IdentifierExpr{"address"}),
                             {std::move(Expr)}, {}});
  }
  return makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint256"}),
                           {makeExpr(CallExpr{
                               makeExpr(IdentifierExpr{"uint160"}),
                               {std::move(Expr)}, {}})},
                           {}});
}

// ABI returns are declared from the recovered return words; everything except a
// single bool word is uint256.  A bool-valued expression therefore has to be
// lowered to 0/1 before it can be returned as a word.
ExprPtr wordReturnExpr(ExprPtr Expr, const llvm::Value &Stored) {
  Expr = wordCastAddressExpr(std::move(Expr));
  if (isBoolReturnType()) {
    // An unresolved word prints as an integer placeholder, which Solidity
    // rejects as a bool return.  Comparing it with zero keeps the placeholder
    // (and its debug name) while making the expression bool-typed.
    if (isUnresolvedExpr(Expr)) {
      return makeBinaryExpr(std::move(Expr), "!=",
                            makeExpr(LiteralExpr{"0", ""}), 3);
    }
    return Expr;
  }
  if (Stored.getType()->isIntegerTy(1) || isBoolValuedExpr(Expr)) {
    return makeExpr(ConditionalExpr{std::move(Expr),
                                    makeExpr(LiteralExpr{"1", ""}),
                                    makeExpr(LiteralExpr{"0", ""})});
  }
  const bool SignedReturn =
      ActiveReturnTypes != nullptr && ActiveReturnTypes->size() == 1 &&
      signedIntegerTypeWidth(ActiveReturnTypes->front()).has_value();
  if (!SignedReturn && isSignedIntegerExpr(Expr)) {
    return wordOperandExpr(std::move(Expr), Stored, /*AllowSigned=*/false);
  }
  return Expr;
}

std::optional<std::vector<ExprPtr>>
multiWordReturnElements(const llvm::Value &V, std::size_t Count,
                        unsigned Depth = 0) {
  if (Depth > 8) {
    return std::nullopt;
  }
  if (const auto *Select = llvm::dyn_cast<llvm::SelectInst>(&V)) {
    ExprPtr Cond = valueExpr(*Select->getCondition());
    if (containsUnresolvedValue(Cond) || containsBareDynamicValue(Cond)) {
      return std::nullopt;
    }
    if (!isBoolValuedExpr(Cond)) {
      Cond = makeBinaryExpr(std::move(Cond), "!=",
                            makeExpr(LiteralExpr{"0", ""}), 3);
    }
    auto TrueElems =
        multiWordReturnElements(*Select->getTrueValue(), Count, Depth + 1);
    auto FalseElems =
        multiWordReturnElements(*Select->getFalseValue(), Count, Depth + 1);
    if (!TrueElems || !FalseElems) {
      return std::nullopt;
    }
    std::vector<ExprPtr> Values;
    Values.reserve(Count);
    for (std::size_t I = 0; I < Count; ++I) {
      Values.push_back(makeExpr(ConditionalExpr{
          Cond, std::move((*TrueElems)[I]), std::move((*FalseElems)[I])}));
    }
    return Values;
  }
  std::vector<const llvm::Value *> Elements(Count, nullptr);
  const llvm::Value *Current = &V;
  while (const auto *Insert = llvm::dyn_cast<llvm::InsertValueInst>(Current)) {
    if (Insert->getNumIndices() != 1) {
      return std::nullopt;
    }
    unsigned Index = Insert->getIndices().front();
    if (Index >= Count) {
      return std::nullopt;
    }
    // Walking outwards in, the first insert of an index is its final value:
    // every later insert into the same index overwrote it.
    if (Elements[Index] == nullptr) {
      Elements[Index] = Insert->getInsertedValueOperand();
    }
    Current = Insert->getAggregateOperand();
  }
  if (const auto *ConstStruct = llvm::dyn_cast<llvm::ConstantStruct>(Current)) {
    if (ConstStruct->getNumOperands() != Count) {
      return std::nullopt;
    }
    for (unsigned I = 0; I < Count; ++I) {
      if (Elements[I] == nullptr) {
        const llvm::Constant *Field = ConstStruct->getOperand(I);
        if (!llvm::isa<llvm::UndefValue, llvm::PoisonValue>(Field)) {
          Elements[I] = Field;
        }
      }
    }
  } else if (!llvm::isa<llvm::UndefValue, llvm::PoisonValue,
                        llvm::ConstantAggregateZero>(Current)) {
    return std::nullopt;
  }
  std::vector<ExprPtr> Values;
  Values.reserve(Count);
  for (const llvm::Value *Element : Elements) {
    if (Element == nullptr) {
      // A field the source never set stays zero.
      Values.push_back(makeExpr(LiteralExpr{"0", ""}));
      continue;
    }
    ExprPtr Expr = wordOperandExpr(valueExpr(*Element), *Element);
    if (containsUnresolvedValue(Expr) || containsBareDynamicValue(Expr)) {
      return std::nullopt;
    }
    Values.push_back(std::move(Expr));
  }
  return Values;
}

// A helper that returns several words returns a Solidity tuple: rebuild the
// insertvalue/select chain the frontend builds for the aggregate into "(a, b, ...)".
std::optional<ExprPtr> multiWordReturnExpr(const llvm::Value &V) {
  const auto *Struct = llvm::dyn_cast<llvm::StructType>(V.getType());
  if (Struct == nullptr || !isMultiWordStructType(V.getType())) {
    return std::nullopt;
  }
  const std::size_t Count = Struct->getNumElements();
  if (ActiveReturnTypes == nullptr || ActiveReturnTypes->size() != Count) {
    return std::nullopt;
  }
  std::optional<std::vector<ExprPtr>> Values =
      multiWordReturnElements(V, Count);
  if (!Values) {
    return std::nullopt;
  }
  return makeExpr(TupleExpr{std::move(*Values)});
}

// Word-level operator operands and helper arguments must be word-typed.  An
// address-valued operand needs uint256(uint160(...)); a bool-valued one (an i1
// comparison that LLVM zero-extended to a word) needs the explicit 0/1
// conversion; a signed operand needs uint256(...) (through int256(...) when it
// is narrower than 256 bits).  Solidity has no implicit conversion for any of
// these, and all shapes show up once helper bodies are rendered.
std::optional<unsigned> signedIntegerTypeWidth(llvm::StringRef Name) {
  if (!Name.consume_front("int") || Name.empty()) {
    return std::nullopt;
  }
  unsigned Bits = 0;
  if (Name.getAsInteger(10, Bits) || Bits < 8 || Bits > 256 ||
      Bits % 8 != 0) {
    return std::nullopt;
  }
  return Bits;
}

struct SignedExprState {
  std::unordered_map<const Expression *, std::optional<unsigned>> Widths;
  std::unordered_map<const Expression *, bool> Signed;
};

bool isSignedIntegerExprImpl(const ExprPtr &Expr, SignedExprState &State);

std::optional<unsigned> combineSignedWidths(const ExprPtr &Left,
                                            std::optional<unsigned> LeftWidth,
                                            const ExprPtr &Right,
                                            std::optional<unsigned> RightWidth) {
  if (LeftWidth && RightWidth) {
    return std::max(*LeftWidth, *RightWidth);
  }
  const bool LeftLiteral =
      Left != nullptr && std::holds_alternative<LiteralExpr>(Left->Node);
  const bool RightLiteral =
      Right != nullptr && std::holds_alternative<LiteralExpr>(Right->Node);
  if (LeftWidth && RightLiteral) {
    return *LeftWidth;
  }
  if (RightWidth && LeftLiteral) {
    return *RightWidth;
  }
  return 256;
}

std::optional<unsigned> signedIntegerExprWidthImpl(const ExprPtr &Expr,
                                                   SignedExprState &State) {
  if (Expr == nullptr) {
    return std::nullopt;
  }
  if (auto It = State.Widths.find(Expr.get()); It != State.Widths.end()) {
    return It->second;
  }
  std::optional<unsigned> Result;
  if (const auto *Call = std::get_if<CallExpr>(&Expr->Node)) {
    if (Call->Callee != nullptr) {
      if (const auto *Callee =
              std::get_if<IdentifierExpr>(&Call->Callee->Node)) {
        Result = signedIntegerTypeWidth(Callee->Name);
      }
    }
  } else if (const auto *Id = std::get_if<IdentifierExpr>(&Expr->Node)) {
    if (ActiveParameterTypes != nullptr) {
      auto It = ActiveParameterTypes->find(Id->Name);
      if (It != ActiveParameterTypes->end()) {
        std::optional<unsigned> Width = signedIntegerTypeWidth(It->second);
        if (Width && *Width != 256) {
          Result = Width;
        }
      }
    }
  } else if (const auto *Unary = std::get_if<UnaryExpr>(&Expr->Node)) {
    if (Unary->Prefix &&
        (Unary->Operator == "-" || Unary->Operator == "~") &&
        isSignedIntegerExprImpl(Unary->Operand, State)) {
      Result = signedIntegerExprWidthImpl(Unary->Operand, State).value_or(256);
    }
  } else if (const auto *Binary = std::get_if<BinaryExpr>(&Expr->Node)) {
    const std::string &Op = Binary->Operator;
    if (Op == ">>" || Op == "<<") {
      if (isSignedIntegerExprImpl(Binary->Left, State)) {
        Result =
            signedIntegerExprWidthImpl(Binary->Left, State).value_or(256);
      }
    } else if (Op == "+" || Op == "-" || Op == "*" || Op == "/" ||
               Op == "%" || Op == "&" || Op == "|" || Op == "^" ||
               Op == "**") {
      const bool LeftSigned = isSignedIntegerExprImpl(Binary->Left, State);
      const bool RightSigned = isSignedIntegerExprImpl(Binary->Right, State);
      if (LeftSigned || RightSigned) {
        std::optional<unsigned> LeftWidth =
            signedIntegerExprWidthImpl(Binary->Left, State);
        std::optional<unsigned> RightWidth =
            signedIntegerExprWidthImpl(Binary->Right, State);
        Result = combineSignedWidths(Binary->Left, LeftWidth, Binary->Right,
                                     RightWidth);
      }
    }
  } else if (const auto *Conditional =
                 std::get_if<ConditionalExpr>(&Expr->Node)) {
    const bool TrueSigned =
        isSignedIntegerExprImpl(Conditional->TrueValue, State);
    const bool FalseSigned =
        isSignedIntegerExprImpl(Conditional->FalseValue, State);
    if (TrueSigned || FalseSigned) {
      std::optional<unsigned> TrueWidth =
          signedIntegerExprWidthImpl(Conditional->TrueValue, State);
      std::optional<unsigned> FalseWidth =
          signedIntegerExprWidthImpl(Conditional->FalseValue, State);
      Result = combineSignedWidths(Conditional->TrueValue, TrueWidth,
                                   Conditional->FalseValue, FalseWidth);
    }
  }
  State.Widths.emplace(Expr.get(), Result);
  return Result;
}

bool isSignedIntegerExprImpl(const ExprPtr &Expr, SignedExprState &State) {
  if (Expr == nullptr) {
    return false;
  }
  if (auto It = State.Signed.find(Expr.get()); It != State.Signed.end()) {
    return It->second;
  }
  bool Result = signedIntegerExprWidthImpl(Expr, State).has_value();
  if (!Result) {
    if (const auto *Id = std::get_if<IdentifierExpr>(&Expr->Node)) {
      if (ActiveParameterTypes != nullptr) {
        auto It = ActiveParameterTypes->find(Id->Name);
        Result = It != ActiveParameterTypes->end() &&
                 signedIntegerTypeWidth(It->second).has_value();
      }
    }
  }
  State.Signed.emplace(Expr.get(), Result);
  return Result;
}

// Recognizes expressions whose Solidity value needs bridging to a word type:
// an explicit intN(...) conversion (such as the one evm_signextend emits), a
// narrow intN parameter, or a signed binary/unary expression.  A bare int256
// identifier is left out of the width query because its use in signed
// division/comparison/shift must keep its signed type; isSignedIntegerExpr()
// still treats it as signed.
std::optional<unsigned> signedIntegerExprWidth(const ExprPtr &Expr) {
  SignedExprState State;
  return signedIntegerExprWidthImpl(Expr, State);
}

bool isSignedIntegerExpr(const ExprPtr &Expr) {
  SignedExprState State;
  return isSignedIntegerExprImpl(Expr, State);
}

bool isPlainDecimalLiteralExpr(const ExprPtr &Expr) {
  if (Expr == nullptr) {
    return false;
  }
  const auto *Literal = std::get_if<LiteralExpr>(&Expr->Node);
  if (Literal == nullptr || Literal->Text.empty()) {
    return false;
  }
  for (std::size_t I = 0; I < Literal->Text.size(); ++I) {
    const char C = Literal->Text[I];
    if (I == 0 && C == '-' && Literal->Text.size() > 1) {
      continue;
    }
    if (C < '0' || C > '9') {
      return false;
    }
  }
  return true;
}

// Signed EVM arithmetic operands must be int256 in Solidity.  Keep an already
// signed expression intact (especially the bare int256 ABI parameters the
// golden tests depend on), widen narrow signed values, and bridge unsigned
// word expressions through uint256 before converting their bit pattern.
ExprPtr signedWordExpr(ExprPtr Expr, const llvm::Value &Operand,
                       bool KeepPlainDecimalLiteral = false) {
  Expr = wordOperandExpr(std::move(Expr), Operand, /*AllowSigned=*/true);
  if (isSignedIntegerExpr(Expr)) {
    if (std::optional<unsigned> Bits = signedIntegerExprWidth(Expr);
        Bits && *Bits < 256) {
      return makeExpr(CallExpr{makeExpr(IdentifierExpr{"int256"}),
                               {std::move(Expr)}, {}});
    }
    return Expr;
  }
  if (KeepPlainDecimalLiteral && isPlainDecimalLiteralExpr(Expr)) {
    return Expr;
  }
  Expr = makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint256"}),
                           {std::move(Expr)}, {}});
  return makeExpr(CallExpr{makeExpr(IdentifierExpr{"int256"}),
                           {std::move(Expr)}, {}});
}

ExprPtr wordOperandExpr(ExprPtr Expr, const llvm::Value &Operand,
                        bool AllowSigned) {
  Expr = wordCastAddressExpr(std::move(Expr));
  if (isBoolValuedExpr(Expr)) {
    return makeExpr(ConditionalExpr{std::move(Expr),
                                    makeExpr(LiteralExpr{"1", ""}),
                                    makeExpr(LiteralExpr{"0", ""})});
  }
  if (Operand.getType()->isIntegerTy(1)) {
    if (std::optional<llvm::APInt> Int = constantIntValue(&Operand)) {
      return makeExpr(LiteralExpr{Int->isZero() ? "0" : "1", ""});
    }
    return makeExpr(ConditionalExpr{std::move(Expr),
                                    makeExpr(LiteralExpr{"1", ""}),
                                    makeExpr(LiteralExpr{"0", ""})});
  }
  if (!AllowSigned) {
    if (std::optional<unsigned> Bits = signedIntegerExprWidth(Expr)) {
      if (*Bits < 256) {
        Expr = makeExpr(CallExpr{makeExpr(IdentifierExpr{"int256"}),
                                 {std::move(Expr)}, {}});
      }
      return makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint256"}),
                               {std::move(Expr)}, {}});
    }
    if (isSignedIntegerExpr(Expr)) {
      return makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint256"}),
                               {std::move(Expr)}, {}});
    }
  }
  return Expr;
}

bool isComparisonOperator(llvm::StringRef Operator) {
  return Operator == "==" || Operator == "!=" || Operator == "<" ||
         Operator == "<=" || Operator == ">" || Operator == ">=";
}

bool needsWordOperandCast(llvm::StringRef Operator) {
  // Address-valued expressions such as msg.sender are only valid in
  // comparisons/arithmetic after an explicit uint conversion.  Slot state is
  // currently emitted as uint256, so casting the address side keeps generated
  // comparisons compilable.
  return Operator == "+" || Operator == "-" || Operator == "*" ||
         Operator == "/" || Operator == "%" || Operator == "&" ||
         Operator == "|" || Operator == "^" || Operator == "<<" ||
         Operator == ">>" || Operator == "**" || Operator == "==" ||
         Operator == "!=" || Operator == "<" || Operator == "<=" ||
         Operator == ">" || Operator == ">=";
}

bool isUnresolvedExpr(const ExprPtr &Expr) {
  return Expr != nullptr &&
         std::holds_alternative<UnresolvedValueExpr>(Expr->Node);
}

// Recursively make arithmetic/bitwise operands word-typed.  Solidity's
// arbitrary-precision int_const arithmetic can otherwise turn an EVM mask
// such as `0 - (1 << 160)` into a negative int_const and reject `uint256 &`.
ExprPtr wordifyOperandImpl(ExprPtr Expr,
                           std::unordered_map<const Expression *, ExprPtr> &Memo) {
  if (Expr == nullptr) {
    return Expr;
  }
  if (auto It = Memo.find(Expr.get()); It != Memo.end()) {
    return It->second;
  }
  if (auto *Binary = std::get_if<BinaryExpr>(&Expr->Node)) {
    ExprPtr NewLeft = wordifyOperandImpl(Binary->Left, Memo);
    ExprPtr NewRight = wordifyOperandImpl(Binary->Right, Memo);
    ExprPtr Result = Expr;
    if (NewLeft != Binary->Left || NewRight != Binary->Right) {
      BinaryExpr NewBinary = *Binary;
      NewBinary.Left = std::move(NewLeft);
      NewBinary.Right = std::move(NewRight);
      Result = makeExpr(std::move(NewBinary));
    }
    Memo[Expr.get()] = Result;
    return Result;
  }
  if (std::holds_alternative<LiteralExpr>(Expr->Node)) {
    const Expression *Key = Expr.get();
    ExprPtr Result = makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint256"}),
                                       {std::move(Expr)}, {}});
    Memo[Key] = Result;
    return Result;
  }
  Memo[Expr.get()] = Expr;
  return Expr;
}

ExprPtr wordifyOperand(ExprPtr Expr) {
  std::unordered_map<const Expression *, ExprPtr> Memo;
  return wordifyOperandImpl(std::move(Expr), Memo);
}

bool containsUnresolvedValue(const ExprPtr &Expr);
bool containsBareDynamicValue(const ExprPtr &Expr);

bool containsUnresolvedValueImpl(
    const ExprPtr &Expr,
    llvm::SmallPtrSet<const Expression *, 32> &Visited);

bool expressionContainsUnresolvedValue(
    const Expression &Expr,
    llvm::SmallPtrSet<const Expression *, 32> &Visited) {
  return std::visit(
      [&Visited](const auto &Node) -> bool {
        using T = std::decay_t<decltype(Node)>;
        if constexpr (std::is_same_v<T, UnresolvedValueExpr> ||
                      std::is_same_v<T, TodoConditionExpr>) {
          return true;
        } else if constexpr (std::is_same_v<T, MemberAccessExpr>) {
          return containsUnresolvedValueImpl(Node.Base, Visited);
        } else if constexpr (std::is_same_v<T, IndexAccessExpr>) {
          return containsUnresolvedValueImpl(Node.Base, Visited) ||
                 containsUnresolvedValueImpl(Node.Index, Visited);
        } else if constexpr (std::is_same_v<T, IndexRangeAccessExpr>) {
          return containsUnresolvedValueImpl(Node.Base, Visited) ||
                 containsUnresolvedValueImpl(Node.Start, Visited) ||
                 containsUnresolvedValueImpl(Node.End, Visited);
        } else if constexpr (std::is_same_v<T, FunctionCallOptionsExpr>) {
          if (containsUnresolvedValueImpl(Node.Callee, Visited)) {
            return true;
          }
          for (const NamedArgument &Arg : Node.Options) {
            if (containsUnresolvedValueImpl(Arg.Value, Visited)) {
              return true;
            }
          }
          return false;
        } else if constexpr (std::is_same_v<T, UnaryExpr>) {
          return containsUnresolvedValueImpl(Node.Operand, Visited);
        } else if constexpr (std::is_same_v<T, BinaryExpr>) {
          return containsUnresolvedValueImpl(Node.Left, Visited) ||
                 containsUnresolvedValueImpl(Node.Right, Visited);
        } else if constexpr (std::is_same_v<T, ConditionalExpr>) {
          return containsUnresolvedValueImpl(Node.Condition, Visited) ||
                 containsUnresolvedValueImpl(Node.TrueValue, Visited) ||
                 containsUnresolvedValueImpl(Node.FalseValue, Visited);
        } else if constexpr (std::is_same_v<T, AssignmentExpr>) {
          return containsUnresolvedValueImpl(Node.Left, Visited) ||
                 containsUnresolvedValueImpl(Node.Right, Visited);
        } else if constexpr (std::is_same_v<T, CallExpr>) {
          if (containsUnresolvedValueImpl(Node.Callee, Visited)) {
            return true;
          }
          for (const ExprPtr &Arg : Node.Arguments) {
            if (containsUnresolvedValueImpl(Arg, Visited)) {
              return true;
            }
          }
          for (const NamedArgument &Arg : Node.NamedArguments) {
            if (containsUnresolvedValueImpl(Arg.Value, Visited)) {
              return true;
            }
          }
          return false;
        } else if constexpr (std::is_same_v<T, NewExpr>) {
          return false;
        } else if constexpr (std::is_same_v<T, TupleExpr>) {
          for (const ExprPtr &Element : Node.Elements) {
            if (containsUnresolvedValueImpl(Element, Visited)) {
              return true;
            }
          }
          return false;
        } else if constexpr (std::is_same_v<T, InlineArrayExpr>) {
          for (const ExprPtr &Element : Node.Elements) {
            if (containsUnresolvedValueImpl(Element, Visited)) {
              return true;
            }
          }
          return false;
        } else {
          return false;
        }
      },
      Expr.Node);
}

bool containsUnresolvedValueImpl(
    const ExprPtr &Expr,
    llvm::SmallPtrSet<const Expression *, 32> &Visited) {
  if (Expr == nullptr || !Visited.insert(Expr.get()).second) {
    return false;
  }
  return expressionContainsUnresolvedValue(*Expr, Visited);
}

bool expressionContainsUnresolvedValue(const Expression &Expr) {
  llvm::SmallPtrSet<const Expression *, 32> Visited;
  return expressionContainsUnresolvedValue(Expr, Visited);
}

bool containsUnresolvedValue(const ExprPtr &Expr) {
  llvm::SmallPtrSet<const Expression *, 32> Visited;
  return containsUnresolvedValueImpl(Expr, Visited);
}

// NOTDEC_COND_DEBUG=1 diagnostic: collect the unresolved placeholders inside a
// rendered expression.  A condition containing one collapses to a single
// whole-condition TODO, so without this the blocking leaf never shows up in the
// generated source.
void collectUnresolvedTexts(const ExprPtr &Expr,
                            std::vector<std::string> &Out) {
  if (Expr == nullptr) {
    return;
  }
  std::visit(
      [&Out](const auto &Node) {
        using T = std::decay_t<decltype(Node)>;
        if constexpr (std::is_same_v<T, UnresolvedValueExpr> ||
                      std::is_same_v<T, TodoConditionExpr>) {
          Out.push_back(Node.Text);
        } else if constexpr (std::is_same_v<T, MemberAccessExpr>) {
          collectUnresolvedTexts(Node.Base, Out);
        } else if constexpr (std::is_same_v<T, IndexAccessExpr>) {
          collectUnresolvedTexts(Node.Base, Out);
          collectUnresolvedTexts(Node.Index, Out);
        } else if constexpr (std::is_same_v<T, IndexRangeAccessExpr>) {
          collectUnresolvedTexts(Node.Base, Out);
          collectUnresolvedTexts(Node.Start, Out);
          collectUnresolvedTexts(Node.End, Out);
        } else if constexpr (std::is_same_v<T, UnaryExpr>) {
          collectUnresolvedTexts(Node.Operand, Out);
        } else if constexpr (std::is_same_v<T, BinaryExpr>) {
          collectUnresolvedTexts(Node.Left, Out);
          collectUnresolvedTexts(Node.Right, Out);
        } else if constexpr (std::is_same_v<T, ConditionalExpr>) {
          collectUnresolvedTexts(Node.Condition, Out);
          collectUnresolvedTexts(Node.TrueValue, Out);
          collectUnresolvedTexts(Node.FalseValue, Out);
        } else if constexpr (std::is_same_v<T, AssignmentExpr>) {
          collectUnresolvedTexts(Node.Left, Out);
          collectUnresolvedTexts(Node.Right, Out);
        } else if constexpr (std::is_same_v<T, CallExpr>) {
          collectUnresolvedTexts(Node.Callee, Out);
          for (const ExprPtr &Arg : Node.Arguments) {
            collectUnresolvedTexts(Arg, Out);
          }
          for (const NamedArgument &Arg : Node.NamedArguments) {
            collectUnresolvedTexts(Arg.Value, Out);
          }
        } else if constexpr (std::is_same_v<T, TupleExpr> ||
                             std::is_same_v<T, InlineArrayExpr>) {
          for (const ExprPtr &Element : Node.Elements) {
            collectUnresolvedTexts(Element, Out);
          }
        }
      },
      Expr->Node);
}
// A helper body is only emitted when every value in it could be recovered;
// otherwise the call site keeps its explicit TODO instead of moving the same
// unresolved value into a generated function.
bool payloadBlockHasRecoveryGap(const Block &Body);

bool payloadStatementHasRecoveryGap(const Statement &Stmt) {
  auto reportGap = [](const char *Kind, const std::string &Detail) -> bool {
    if (std::getenv("NOTDEC_HELPER_DEBUG") != nullptr) {
      llvm::errs() << "  [gap] " << Kind << ": " << Detail << "\n";
    }
    return true;
  };
  auto checkExpr = [&](const char *Kind, const ExprPtr &E) -> bool {
    if (!containsUnresolvedValue(E)) {
      return false;
    }
    if (std::getenv("NOTDEC_HELPER_DEBUG") != nullptr) {
      std::vector<std::string> Texts;
      collectUnresolvedTexts(E, Texts);
      std::string Joined;
      for (const std::string &T : Texts) {
        if (!Joined.empty()) Joined += ", ";
        Joined += T;
      }
      llvm::errs() << "  [gap] " << Kind << ": " << Joined << "\n";
    }
    return true;
  };
  return std::visit(
      [&](const auto &Node) -> bool {
        using T = std::decay_t<decltype(Node)>;
        if constexpr (std::is_same_v<T, CommentStatement>) {
          // Goto/switch/body TODOs mark control flow the structurer could not
          // recover; a helper body containing one is not emitted.
          if (Node.Text.find("goto") != std::string::npos ||
              Node.Text.find("TODO") != std::string::npos) {
            return reportGap("comment", Node.Text);
          }
          return false;
        } else if constexpr (std::is_same_v<T, AssemblyStatement> ||
                             std::is_same_v<T, BreakStatement> ||
                             std::is_same_v<T, ContinueStatement>) {
          return false;
        } else if constexpr (std::is_same_v<T, VariableDeclarationStatement>) {
          return checkExpr("vardecl", Node.InitialValue);
        } else if constexpr (std::is_same_v<T, ReturnStatement> ||
                             std::is_same_v<T, ExpressionStatement>) {
          return checkExpr("ret/expr", Node.Value);
        } else if constexpr (std::is_same_v<T, RevertStatement>) {
          if (containsUnresolvedValue(Node.Error)) {
            return true;
          }
          return std::any_of(Node.Arguments.begin(), Node.Arguments.end(),
                             [](const ExprPtr &Arg) {
                               return containsUnresolvedValue(Arg);
                             });
        } else if constexpr (std::is_same_v<T, RequireStatement>) {
          if (containsUnresolvedValue(Node.Condition)) {
            return true;
          }
          return std::any_of(Node.Arguments.begin(), Node.Arguments.end(),
                             [](const ExprPtr &Arg) {
                               return containsUnresolvedValue(Arg);
                             });
        } else if constexpr (std::is_same_v<T, EmitStatement>) {
          if (containsUnresolvedValue(Node.Event)) {
            return true;
          }
          return std::any_of(Node.Arguments.begin(), Node.Arguments.end(),
                             [](const ExprPtr &Arg) {
                               return containsUnresolvedValue(Arg);
                             });
        } else if constexpr (std::is_same_v<T, IfStatement>) {
          if (containsUnresolvedValue(Node.Condition)) {
            return true;
          }
          if (Node.Then != nullptr && payloadBlockHasRecoveryGap(*Node.Then)) {
            return true;
          }
          return Node.Else != nullptr &&
                 payloadBlockHasRecoveryGap(*Node.Else);
        } else if constexpr (std::is_same_v<T, ForStatement>) {
          if (Node.Init != nullptr &&
              payloadStatementHasRecoveryGap(*Node.Init)) {
            return true;
          }
          if (containsUnresolvedValue(Node.Condition) ||
              containsUnresolvedValue(Node.Loop)) {
            return true;
          }
          return Node.Body != nullptr &&
                 payloadStatementHasRecoveryGap(*Node.Body);
        } else if constexpr (std::is_same_v<T, WhileStatement>) {
          if (containsUnresolvedValue(Node.Condition)) {
            return true;
          }
          return Node.Body != nullptr && payloadBlockHasRecoveryGap(*Node.Body);
        } else if constexpr (std::is_same_v<T, DoWhileStatement>) {
          if (Node.Body != nullptr &&
              payloadStatementHasRecoveryGap(*Node.Body)) {
            return true;
          }
          return containsUnresolvedValue(Node.Condition);
        } else if constexpr (std::is_same_v<T, TryStatement>) {
          if (containsUnresolvedValue(Node.ExternalCall)) {
            return true;
          }
          if (Node.Body != nullptr && payloadBlockHasRecoveryGap(*Node.Body)) {
            return true;
          }
          for (const TryCatchClause &Clause : Node.Catches) {
            if (Clause.Body != nullptr &&
                payloadBlockHasRecoveryGap(*Clause.Body)) {
              return true;
            }
          }
          return false;
        } else if constexpr (std::is_same_v<T, UncheckedBlockStatement> ||
                             std::is_same_v<T, BlockStatement>) {
          return Node.Body != nullptr && payloadBlockHasRecoveryGap(*Node.Body);
        }
        return false;
      },
      Stmt.Node);
}

bool payloadBlockHasRecoveryGap(const Block &Body) {
  for (const Statement &Stmt : Body.Statements) {
    if (payloadStatementHasRecoveryGap(Stmt)) {
      return true;
    }
  }
  return false;
}

// A dynamic parameter (bytes/string/array) cannot stand in for a value by
// itself, but ".length" and element/field accesses on it are word-typed and
// valid in a condition.  Only the bare uses need the TODO fallback.
bool containsBareDynamicValueImpl(
    const ExprPtr &Expr,
    llvm::SmallPtrSet<const Expression *, 32> &Visited) {
  if (Expr == nullptr || !Visited.insert(Expr.get()).second) {
    return false;
  }
  auto IsDynamic = [&](llvm::StringRef Name) {
    if (ActiveParameterTypes != nullptr) {
      auto It = ActiveParameterTypes->find(Name.str());
      if (It != ActiveParameterTypes->end()) {
        const std::string &Type = It->second;
        if (Type == "bytes" || Type == "string" ||
            Type.find('[') != std::string::npos) {
          return true;
        }
      }
    }
    if (ActiveStorageSlots != nullptr) {
      for (const auto &Entry : *ActiveStorageSlots) {
        if (Entry.second.Name == Name &&
            (Entry.second.IsMapping || Entry.second.IsArray)) {
          return true;
        }
      }
    }
    return false;
  };
  if (const auto *Id = std::get_if<IdentifierExpr>(&Expr->Node)) {
    return IsDynamic(Id->Name);
  }
  if (std::get_if<MemberAccessExpr>(&Expr->Node) != nullptr ||
      std::get_if<IndexAccessExpr>(&Expr->Node) != nullptr) {
    return false;
  }
  if (const auto *Unary = std::get_if<UnaryExpr>(&Expr->Node)) {
    return containsBareDynamicValueImpl(Unary->Operand, Visited);
  }
  if (const auto *Binary = std::get_if<BinaryExpr>(&Expr->Node)) {
    return containsBareDynamicValueImpl(Binary->Left, Visited) ||
           containsBareDynamicValueImpl(Binary->Right, Visited);
  }
  if (const auto *Cond = std::get_if<ConditionalExpr>(&Expr->Node)) {
    return containsBareDynamicValueImpl(Cond->Condition, Visited) ||
           containsBareDynamicValueImpl(Cond->TrueValue, Visited) ||
           containsBareDynamicValueImpl(Cond->FalseValue, Visited);
  }
  if (const auto *Assign = std::get_if<AssignmentExpr>(&Expr->Node)) {
    return containsBareDynamicValueImpl(Assign->Left, Visited) ||
           containsBareDynamicValueImpl(Assign->Right, Visited);
  }
  return false;
}

bool containsBareDynamicValue(const ExprPtr &Expr) {
  llvm::SmallPtrSet<const Expression *, 32> Visited;
  return containsBareDynamicValueImpl(Expr, Visited);
}

ExprPtr makeBinaryExpr(ExprPtr Left, llvm::StringRef Operator, ExprPtr Right,
                       unsigned Precedence) {
  if (needsWordOperandCast(Operator)) {
    if (isComparisonOperator(Operator)) {
      Left = wordCastAddressExpr(std::move(Left));
      Right = wordCastAddressExpr(std::move(Right));
    } else {
      Left = wordCastAddressExpr(wordifyOperand(std::move(Left)));
      Right = wordCastAddressExpr(wordifyOperand(std::move(Right)));
    }
  }
  if ((Operator == "/" || Operator == "%") && isUnresolvedExpr(Right)) {
    return makeExpr(UnresolvedValueExpr{"unresolved divisor"});
  }
  return makeExpr(BinaryExpr{std::move(Left), Operator.str(), std::move(Right),
                             Precedence,
                             leftOperandNeedsSamePrecedenceParentheses(Operator),
                             rightOperandNeedsSamePrecedenceParentheses(Operator)});
}

ExprPtr makeZeroCompareExpr(const llvm::Value &V, llvm::StringRef Operator) {
  return makeBinaryExpr(valueExpr(V), Operator, makeExpr(LiteralExpr{"0", ""}),
                        3);
}

std::vector<ExprPtr> callArgExprs(const llvm::CallBase &Call) {
  std::vector<ExprPtr> Args;
  Args.reserve(Call.arg_size());
  for (const llvm::Use &Arg : Call.args()) {
    Args.push_back(valueExpr(*Arg.get()));
  }
  return Args;
}

std::optional<llvm::APInt> evalConstantWord(const llvm::Value *V,
                                            unsigned Depth = 0) {
  if (V == nullptr || Depth > 8) {
    return std::nullopt;
  }
  if (const auto *C = llvm::dyn_cast<llvm::ConstantInt>(V)) {
    return C->getValue();
  }
  const auto *Op = llvm::dyn_cast<llvm::BinaryOperator>(V);
  if (Op == nullptr) {
    return std::nullopt;
  }
  std::optional<llvm::APInt> L = evalConstantWord(Op->getOperand(0), Depth + 1);
  std::optional<llvm::APInt> R = evalConstantWord(Op->getOperand(1), Depth + 1);
  if (!L.has_value() || !R.has_value() ||
      L->getBitWidth() != R->getBitWidth()) {
    return std::nullopt;
  }
  const unsigned Width = L->getBitWidth();
  switch (Op->getOpcode()) {
  case llvm::Instruction::Add:
    return *L + *R;
  case llvm::Instruction::Sub:
    return *L - *R;
  case llvm::Instruction::Mul:
    return *L * *R;
  case llvm::Instruction::And:
    return *L & *R;
  case llvm::Instruction::Or:
    return *L | *R;
  case llvm::Instruction::Xor:
    return *L ^ *R;
  case llvm::Instruction::Shl: {
    if (R->uge(Width)) return std::nullopt;
    return L->shl(R->getZExtValue());
  }
  case llvm::Instruction::LShr: {
    if (R->uge(Width)) return std::nullopt;
    return L->lshr(R->getZExtValue());
  }
  case llvm::Instruction::AShr: {
    if (R->uge(Width)) return std::nullopt;
    return L->ashr(R->getZExtValue());
  }
  case llvm::Instruction::UDiv:
    if (R->isZero()) return std::nullopt;
    return L->udiv(*R);
  case llvm::Instruction::URem:
    if (R->isZero()) return std::nullopt;
    return L->urem(*R);
  default:
    return std::nullopt;
  }
}

// evm_signextend narrows to a signed type.  Solidity allows an explicit
// conversion between different integer widths only when both sides are signed,
// and between different signedness only when the widths match.  A word operand
// therefore has to be routed through the same-size signed type, while an
// operand whose recovered type already matches the target (or is signed)
// converts directly.
bool needsSignedWidthBridge(const ExprPtr &Expr, llvm::StringRef TargetType) {
  unsigned TargetBits = 0;
  if (TargetType.consume_front("int")) {
    if (TargetType.getAsInteger(10, TargetBits)) {
      return true;
    }
  }
  if (Expr == nullptr || ActiveParameterTypes == nullptr) {
    return true;
  }
  const auto *Id = std::get_if<IdentifierExpr>(&Expr->Node);
  if (Id == nullptr) {
    return true;
  }
  auto It = ActiveParameterTypes->find(Id->Name);
  if (It == ActiveParameterTypes->end()) {
    return true;
  }
  llvm::StringRef Type = It->second;
  const bool Signed = Type.consume_front("int");
  if (!Signed && !Type.consume_front("uint")) {
    return true;
  }
  unsigned Bits = 0;
  if (Type.getAsInteger(10, Bits)) {
    return true;
  }
  return !Signed && Bits != TargetBits;
}

ExprPtr valueExprImpl(const llvm::Value &V, llvm::StringRef FallbackName) {
  // A value that was cached in a local variable is referenced by its name.
  if (ActiveMaterializedValues != nullptr && &V != SkipMaterializedValue) {
    if (auto It = ActiveMaterializedValues->find(&V);
        It != ActiveMaterializedValues->end()) {
      return makeExpr(IdentifierExpr{It->second});
    }
  }
  // A phi that the CFG builder turned into a dephication variable is read
  // through its declared local, not left as an unresolved SSA name.
  if (ActivePhiValueNames != nullptr) {
    if (auto It = ActivePhiValueNames->find(&V);
        It != ActivePhiValueNames->end()) {
      return makeExpr(IdentifierExpr{It->second});
    }
  }
  // A rewritten dynamic-buffer base is a symbolic allocation, not a word.
  if (std::optional<ExprPtr> AllocBase = allocBaseExpr(V)) {
    return *AllocBase;
  }
  if (V.getType()->isPointerTy() && isHostAllocationPointer(&V)) {
    if (std::optional<ExprPtr> Base = allocBaseForPointer(&V)) {
      return *Base;
    }
  }
  if (const auto *CE = llvm::dyn_cast<llvm::ConstantExpr>(&V);
      CE != nullptr && CE->getOpcode() == llvm::Instruction::IntToPtr) {
    if (const auto *CI =
            llvm::dyn_cast_or_null<llvm::ConstantInt>(CE->getOperand(0));
        CI != nullptr && CI->getBitWidth() > 1 && CI->getBitWidth() <= 256) {
      return makeExpr(LiteralExpr{formatInteger(CI->getValue()), ""});
    }
  }
  if (std::optional<llvm::APInt> Int = constantIntValue(&V)) {
    return makeExpr(LiteralExpr{formatInteger(*Int), ""});
  }
  if (const auto *Cast = llvm::dyn_cast<llvm::ZExtInst>(&V);
      Cast != nullptr && Cast->getSrcTy()->isIntegerTy(1)) {
    return valueExpr(*Cast->getOperand(0), FallbackName);
  }
  if (const auto *Freeze = llvm::dyn_cast<llvm::FreezeInst>(&V)) {
    const llvm::Value *Operand = Freeze->getOperand(0);
    const bool OperandIsMaterialized =
        ActiveMaterializedValues != nullptr &&
        ActiveMaterializedValues->find(Operand) !=
            ActiveMaterializedValues->end();
    if (!Freeze->hasNUsesOrMore(2) ||
        !llvm::isa<llvm::CallBase>(Operand) || OperandIsMaterialized) {
      return valueExpr(*Operand, FallbackName);
    }
  }
  if (const auto *SExt = llvm::dyn_cast<llvm::SExtInst>(&V);
      SExt != nullptr && SExt->getSrcTy()->isIntegerTy(1)) {
    ExprPtr Cond = valueExpr(*SExt->getOperand(0));
    if (!containsUnresolvedValue(Cond) && !containsBareDynamicValue(Cond)) {
      if (!isBoolValuedExpr(Cond)) {
        Cond = makeBinaryExpr(std::move(Cond), "!=",
                              makeExpr(LiteralExpr{"0", ""}), 3);
      }
      return makeExpr(ConditionalExpr{
          std::move(Cond),
          makeExpr(LiteralExpr{"type(uint256).max", ""}),
          makeExpr(LiteralExpr{"0", ""})});
    }
  }
  if (const auto *Trunc = llvm::dyn_cast<llvm::TruncInst>(&V)) {
    ExprPtr Src = valueExpr(*Trunc->getOperand(0));
    if (!containsUnresolvedValue(Src) && !containsBareDynamicValue(Src)) {
      unsigned DstBits = Trunc->getType()->getIntegerBitWidth();
      ExprPtr WordSrc = wordOperandExpr(std::move(Src), *Trunc->getOperand(0));
      if (DstBits == 1) {
        ExprPtr Masked = makeBinaryExpr(std::move(WordSrc), "&",
                                        makeExpr(LiteralExpr{"1", ""}), 7);
        return makeBinaryExpr(std::move(Masked), "!=",
                              makeExpr(LiteralExpr{"0", ""}), 3);
      }
      if (DstBits > 1 && DstBits < 256) {
        llvm::APInt Mask = llvm::APInt::getLowBitsSet(256, DstBits);
        return makeBinaryExpr(std::move(WordSrc), "&",
                              makeExpr(LiteralExpr{formatInteger(Mask), ""}), 7);
      }
    }
  }
  if (const auto *Cmp = llvm::dyn_cast<llvm::ICmpInst>(&V)) {
    if (Cmp->getPredicate() == llvm::CmpInst::ICMP_EQ ||
        Cmp->getPredicate() == llvm::CmpInst::ICMP_NE) {
      // EVM zero checks around OR represent all-zero / any-nonzero bools.
      const llvm::Value *Compared = nullptr;
      if (isZeroConstant(Cmp->getOperand(0))) {
        Compared = Cmp->getOperand(1);
      } else if (isZeroConstant(Cmp->getOperand(1))) {
        Compared = Cmp->getOperand(0);
      }
      const auto *Or = llvm::dyn_cast_or_null<llvm::BinaryOperator>(Compared);
      if (Or != nullptr && Or->getOpcode() == llvm::Instruction::Or) {
        unsigned LogicalPrecedence = Cmp->getPredicate() ==
                                             llvm::CmpInst::ICMP_EQ
                                         ? 2
                                         : 1;
        llvm::StringRef CompareOp =
            Cmp->getPredicate() == llvm::CmpInst::ICMP_EQ ? "==" : "!=";
        llvm::StringRef LogicalOp =
            Cmp->getPredicate() == llvm::CmpInst::ICMP_EQ ? "&&" : "||";
        return makeBinaryExpr(makeZeroCompareExpr(*Or->getOperand(0), CompareOp),
                              LogicalOp,
                              makeZeroCompareExpr(*Or->getOperand(1), CompareOp),
                              LogicalPrecedence);
      }
    }
    if (std::optional<llvm::StringRef> Operator =
            icmpPredicateText(Cmp->getPredicate())) {
      unsigned Precedence = icmpPredicatePrecedence(Cmp->getPredicate());
      ExprPtr Left = valueExpr(*Cmp->getOperand(0));
      ExprPtr Right = valueExpr(*Cmp->getOperand(1));
      if (needsWordOperandCast(*Operator)) {
        if (Cmp->isSigned() &&
            (isSignedIntegerExpr(Left) || isSignedIntegerExpr(Right))) {
          Left = signedWordExpr(std::move(Left), *Cmp->getOperand(0),
                                /*KeepPlainDecimalLiteral=*/true);
          Right = signedWordExpr(std::move(Right), *Cmp->getOperand(1),
                                 /*KeepPlainDecimalLiteral=*/true);
        } else {
          Left = wordOperandExpr(std::move(Left), *Cmp->getOperand(0), false);
          Right = wordOperandExpr(std::move(Right), *Cmp->getOperand(1), false);
        }
      }
      return makeExpr(BinaryExpr{std::move(Left), Operator->str(),
                                 std::move(Right), Precedence, false, true});
    }
  }
  if (const auto *Select = llvm::dyn_cast<llvm::SelectInst>(&V)) {
    ExprPtr Cond = valueExpr(*Select->getCondition());
    ExprPtr TrueVal = valueExpr(*Select->getTrueValue());
    ExprPtr FalseVal = valueExpr(*Select->getFalseValue());
    if (!containsUnresolvedValue(Cond) && !containsBareDynamicValue(Cond) &&
        !containsUnresolvedValue(TrueVal) && !containsBareDynamicValue(TrueVal) &&
        !containsUnresolvedValue(FalseVal) && !containsBareDynamicValue(FalseVal)) {
      if (!isBoolValuedExpr(Cond)) {
        Cond = makeBinaryExpr(std::move(Cond), "!=",
                              makeExpr(LiteralExpr{"0", ""}), 3);
      }
      if (Select->getType()->isIntegerTy(1)) {
        if (const auto *TC = llvm::dyn_cast<llvm::ConstantInt>(Select->getTrueValue());
            TC != nullptr && TC->isOne()) {
          return makeBinaryExpr(std::move(Cond), "||", std::move(FalseVal), 1);
        }
        if (const auto *FC = llvm::dyn_cast<llvm::ConstantInt>(Select->getFalseValue());
            FC != nullptr && FC->isZero()) {
          return makeBinaryExpr(std::move(Cond), "&&", std::move(TrueVal), 2);
        }
        return makeExpr(ConditionalExpr{std::move(Cond), std::move(TrueVal),
                                        std::move(FalseVal)});
      }
      if (Select->getType()->isIntegerTy(256)) {
        return makeExpr(ConditionalExpr{
            std::move(Cond),
            wordOperandExpr(std::move(TrueVal), *Select->getTrueValue()),
            wordOperandExpr(std::move(FalseVal), *Select->getFalseValue())});
      }
    }
  }
  if (const auto *Op = llvm::dyn_cast<llvm::BinaryOperator>(&V)) {
    if (std::optional<llvm::APInt> Folded = evalConstantWord(Op)) {
      return makeExpr(LiteralExpr{formatInteger(*Folded), ""});
    }
    if ((Op->getOpcode() == llvm::Instruction::SDiv ||
         Op->getOpcode() == llvm::Instruction::UDiv ||
         Op->getOpcode() == llvm::Instruction::SRem ||
         Op->getOpcode() == llvm::Instruction::URem)) {
      if (const auto *Divisor =
              llvm::dyn_cast<llvm::ConstantInt>(Op->getOperand(1));
          Divisor != nullptr && Divisor->isZero()) {
        return makeExpr(UnresolvedValueExpr{"division by zero"});
      }
    }
    if (const llvm::Value *Operand = bitwiseNotOperand(*Op)) {
      if (Op->getType()->isIntegerTy(1)) {
        return makeExpr(UnaryExpr{"!", valueExpr(*Operand), true, 30});
      }
      // Solidity's `~` on an int_const produces a signed literal and then
      // fails when combined with uint256 operands.  Wordify the operand tree
      // (literals become uint256(...)) while keeping identifier arithmetic
      // readable, e.g. `~(arg0 + arg1)`.
      ExprPtr OperandExpr = wordifyOperand(valueExpr(*Operand));
      return makeExpr(UnaryExpr{"~", std::move(OperandExpr), true, 30});
    }
    if (Op->getType()->isIntegerTy(1) &&
        Op->getOpcode() == llvm::Instruction::Xor) {
      // Solidity has no bool ^ bool; an i1 xor is boolean inequality.  Both
      // sides are usually comparisons at the same precedence, so they need
      // explicit parentheses.
      return makeExpr(BinaryExpr{valueExpr(*Op->getOperand(0)), "!=",
                                 valueExpr(*Op->getOperand(1)), 3,
                                 /*ParenthesizeLeftOnEqual=*/true,
                                 /*ParenthesizeRightOnEqual=*/true});
    }
    if (std::optional<llvm::StringRef> Operator =
            logicalOperatorText(Op->getOpcode());
        Op->getType()->isIntegerTy(1) && Operator.has_value()) {
      // LLVM keeps pure bool connectives as i1 and/or.
      unsigned Precedence = *logicalOperatorPrecedence(Op->getOpcode());
      return makeBinaryExpr(valueExpr(*Op->getOperand(0)), *Operator,
                            valueExpr(*Op->getOperand(1)), Precedence);
    }
    if (std::optional<llvm::StringRef> Operator =
            binaryOperatorText(Op->getOpcode())) {
      unsigned Precedence = *binaryOperatorPrecedence(Op->getOpcode());
      bool AllowSigned = Op->getOpcode() == llvm::Instruction::SDiv ||
                         Op->getOpcode() == llvm::Instruction::SRem ||
                         Op->getOpcode() == llvm::Instruction::AShr;
      return makeBinaryExpr(
          wordOperandExpr(valueExpr(*Op->getOperand(0)), *Op->getOperand(0),
                          AllowSigned),
          *Operator,
          wordOperandExpr(valueExpr(*Op->getOperand(1)), *Op->getOperand(1),
                          AllowSigned),
          Precedence);
    }
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&V)) {
    if (std::optional<ExprPtr> StorageExpr = storageHelperExpr(*Call)) {
      return *StorageExpr;
    }
    const llvm::Function *Callee = Call->getCalledFunction();
    // A storage read whose slot the contract-level recovery could not name is
    // still a real slot word read; keep it representable through the prelude
    // instead of collapsing it to an unresolved placeholder.  Named slots were
    // already turned into their state variable by storageHelperExpr() above.
    if (Callee != nullptr && Callee->getName() == "evm_sload" &&
        Call->arg_size() >= 1) {
      ExprPtr SlotExpr = valueExpr(*Call->getArgOperand(0));
      if (!containsBareDynamicValue(SlotExpr) &&
          !containsUnresolvedValue(SlotExpr)) {
        recordIntrinsicUse("__evm_sload");
        return makeExpr(CallExpr{
            makeExpr(IdentifierExpr{"__evm_sload"}),
            {wordOperandExpr(std::move(SlotExpr), *Call->getArgOperand(0))},
            {}});
      }
    }
    if (std::optional<ExprPtr> CallEscape = evmCallEscapeExpr(*Call)) {
      return *CallEscape;
    }
    if (std::optional<ExprPtr> BuiltinEscape = evmBuiltinEscapeExpr(*Call)) {
      return *BuiltinEscape;
    }
    if (Callee != nullptr && Call->arg_size() == 2 &&
        Call->getType()->isIntegerTy(256)) {
      llvm::StringRef Name = Callee->getName();
      if (Name == "llvm.abs.i256") {
        ExprPtr U = wordOperandExpr(valueExpr(*Call->getArgOperand(0)),
                                    *Call->getArgOperand(0),
                                    /*AllowSigned=*/false);
        if (!containsUnresolvedValue(U) && !containsBareDynamicValue(U)) {
          bool IsUint256Call = false;
          if (const auto *CallExprNode =
                  U == nullptr ? nullptr : std::get_if<CallExpr>(&U->Node)) {
            if (CallExprNode->Callee != nullptr) {
              if (const auto *Callee =
                      std::get_if<IdentifierExpr>(
                          &CallExprNode->Callee->Node)) {
                IsUint256Call = Callee->Name == "uint256";
              }
            }
          }
          if (!IsUint256Call) {
            U = makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint256"}),
                                  {U}, {}});
          }
          ExprPtr SignedU = makeExpr(CallExpr{
              makeExpr(IdentifierExpr{"int256"}), {U}, {}});
          ExprPtr IsNegative = makeBinaryExpr(
              std::move(SignedU), "<", makeExpr(LiteralExpr{"0", ""}), 4);
          ExprPtr Complement =
              makeExpr(UnaryExpr{"~", U, /*Prefix=*/true, 30});
          ExprPtr Negated = makeBinaryExpr(
              std::move(Complement), "+",
              makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint256"}),
                                {makeExpr(LiteralExpr{"1", ""})}, {}}),
              11);
          return makeExpr(ConditionalExpr{std::move(IsNegative),
                                          std::move(Negated), U});
        }
      }
      if (Name == "llvm.umin.i256" || Name == "llvm.umax.i256" ||
          Name == "llvm.smin.i256" || Name == "llvm.smax.i256" ||
          Name == "llvm.usub.sat.i256") {
        ExprPtr L = wordOperandExpr(valueExpr(*Call->getArgOperand(0)),
                                    *Call->getArgOperand(0));
        ExprPtr R = wordOperandExpr(valueExpr(*Call->getArgOperand(1)),
                                    *Call->getArgOperand(1));
        if (!containsUnresolvedValue(L) && !containsBareDynamicValue(L) &&
            !containsUnresolvedValue(R) && !containsBareDynamicValue(R)) {
          if (Name == "llvm.umin.i256" || Name == "llvm.umax.i256") {
            const char *CmpOp = (Name == "llvm.umin.i256") ? "<" : ">";
            return makeExpr(ConditionalExpr{
                makeBinaryExpr(L, CmpOp, R, 4), L, R});
          }
          if (Name == "llvm.smin.i256" || Name == "llvm.smax.i256") {
            const char *CmpOp = (Name == "llvm.smin.i256") ? "<" : ">";
            ExprPtr SignedL = makeExpr(CallExpr{
                makeExpr(IdentifierExpr{"int256"}), {L}, {}});
            ExprPtr SignedR = makeExpr(CallExpr{
                makeExpr(IdentifierExpr{"int256"}), {R}, {}});
            return makeExpr(ConditionalExpr{
                makeBinaryExpr(std::move(SignedL), CmpOp, std::move(SignedR), 4),
                L, R});
          }
          // llvm.usub.sat.i256
          return makeExpr(ConditionalExpr{
              makeBinaryExpr(L, ">", R, 4),
              makeBinaryExpr(L, "-", R, 11),
              makeExpr(LiteralExpr{"0", ""})});
        }
      }
    }
    if (Callee != nullptr && Call->arg_size() == 1) {
      if (std::optional<ExprPtr> Builtin =
              evmEnvBuiltinExpr(Callee->getName())) {
        return *Builtin;
      }
      if (Callee->getName() == "evm_msize") {
        // The memory handle argument is one of the four runtime pointers the
        // generated Solidity does not declare.
        recordIntrinsicUse("__evm_msize");
        return makeExpr(
            CallExpr{makeExpr(IdentifierExpr{"__evm_msize"}), {}, {}});
      }
    }
    if (Callee != nullptr && Call->arg_size() == 3) {
      if (Callee->getName() == "evm_sha3") {
        // evm_sha3(mem, offset, size) -> the keccak256 escape; the memory
        // handle is one of the implicit runtime pointers.
        ExprPtr OffsetExpr = valueExpr(*Call->getArgOperand(1));
        ExprPtr SizeExpr = valueExpr(*Call->getArgOperand(2));
        if (!containsBareDynamicValue(OffsetExpr) &&
            !containsBareDynamicValue(SizeExpr) &&
            !containsUnresolvedValue(OffsetExpr) &&
            !containsUnresolvedValue(SizeExpr)) {
          recordIntrinsicUse("__evm_sha3");
          return makeExpr(CallExpr{
              makeExpr(IdentifierExpr{"__evm_sha3"}),
              {wordOperandExpr(std::move(OffsetExpr), *Call->getArgOperand(1)),
               wordOperandExpr(std::move(SizeExpr), *Call->getArgOperand(2))},
              {}});
        }
      }
      if (std::optional<llvm::StringRef> Builtin =
              evmTernaryBuiltinName(Callee->getName())) {
        return makeExpr(CallExpr{makeExpr(IdentifierExpr{Builtin->str()}),
                                 callArgExprs(*Call), {}});
      }
    }
    if (Callee != nullptr && Call->arg_size() == 2) {
      if (Callee->getName() == "evm_balance") {
        // evm_balance(env, addr) -> address(uint160(addr)).balance
        ExprPtr Address =
            makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint160"}),
                              {valueExpr(*Call->getArgOperand(1))}, {}});
        Address = makeExpr(CallExpr{makeExpr(IdentifierExpr{"address"}),
                                    {std::move(Address)}, {}});
        return makeExpr(MemberAccessExpr{std::move(Address), "balance"});
      }
      if (Callee->getName() == "evm_signextend") {
        if (std::optional<std::string> Type =
                evmSignExtendType(Call->getArgOperand(0))) {
          // Solidity only allows explicit conversions between same-size
          // integers or within one signedness, so a narrow signed type cannot
          // be applied to a word operand directly.  Route through the
          // same-size signed type; the narrow cast still truncates and
          // sign-extends, which is exactly evm_signextend's semantics.
          ExprPtr Operand =
              wordCastAddressExpr(valueExpr(*Call->getArgOperand(1)));
          if (needsSignedWidthBridge(Operand, *Type)) {
            Operand = makeExpr(CallExpr{makeExpr(IdentifierExpr{"int256"}),
                                        {std::move(Operand)}, {}});
          }
          return makeExpr(CallExpr{makeExpr(IdentifierExpr{std::move(*Type)}),
                                   {std::move(Operand)}, {}});
        }
      }
      if (Callee->getName() == "evm_calldataload") {
        // A calldata word read the access pass did not rewrite (no calldata
        // view in scope): keep it representable through the assembly prelude.
        recordIntrinsicUse("__evm_calldataload");
        return makeExpr(CallExpr{
            makeExpr(IdentifierExpr{"__evm_calldataload"}),
            {wordOperandExpr(valueExpr(*Call->getArgOperand(1)),
                             *Call->getArgOperand(1))},
            {}});
      }
      if (std::optional<llvm::StringRef> Operator =
              evmShiftOperatorText(Callee->getName())) {
        constexpr unsigned Precedence = 8;
        bool SignedShift = Callee->getName() == "evm_sar";
        ExprPtr Left =
            SignedShift
                ? signedWordExpr(valueExpr(*Call->getArgOperand(1)),
                                 *Call->getArgOperand(1))
                : wordOperandExpr(valueExpr(*Call->getArgOperand(1)),
                                  *Call->getArgOperand(1), /*AllowSigned=*/false);
        ExprPtr Right =
            wordOperandExpr(valueExpr(*Call->getArgOperand(0)),
                            *Call->getArgOperand(0), /*AllowSigned=*/false);
        return makeBinaryExpr(
            std::move(Left), *Operator, std::move(Right),
            Precedence);
      }
      if (std::optional<llvm::StringRef> Operator =
              evmBinaryOperatorText(Callee->getName())) {
        unsigned Precedence = evmBinaryOperatorPrecedence(Callee->getName());
        bool SignedOp = Callee->getName() == "evm_sdiv" ||
                        Callee->getName() == "evm_smod";
        ExprPtr Left =
            SignedOp
                ? signedWordExpr(valueExpr(*Call->getArgOperand(0)),
                                 *Call->getArgOperand(0))
                : wordOperandExpr(valueExpr(*Call->getArgOperand(0)),
                                  *Call->getArgOperand(0), /*AllowSigned=*/false);
        ExprPtr Right =
            SignedOp
                ? signedWordExpr(valueExpr(*Call->getArgOperand(1)),
                                 *Call->getArgOperand(1))
                : wordOperandExpr(valueExpr(*Call->getArgOperand(1)),
                                  *Call->getArgOperand(1), /*AllowSigned=*/false);
        return makeBinaryExpr(
            std::move(Left), *Operator, std::move(Right),
            Precedence);
      }
    }
    if (!Call->getType()->isVoidTy()) {
      // Scalar ABI decoder results carry the same argument-index annotation as
      // the extractvalue path.
      if (std::optional<ExprPtr> Argument =
              annotatedAbiArgumentExpr(*Call)) {
        return *Argument;
      }
      if (std::optional<ExprPtr> HelperCall = renderedHelperCallExpr(*Call)) {
        return *HelperCall;
      }
      std::string Text =
          Callee == nullptr ? std::string("<indirect call>")
                            : Callee->getName().str();
      return makeExpr(UnresolvedValueExpr{std::move(Text)});
    }
  }
  if (const auto *Extract = llvm::dyn_cast<llvm::ExtractValueInst>(&V)) {
    if (std::optional<ExprPtr> Argument =
            annotatedAbiArgumentExpr(*Extract)) {
      return *Argument;
    }
    // A word destructured out of a multi-word helper call reads its local.
    if (ActiveStructReturns != nullptr && Extract->getNumIndices() == 1) {
      if (const auto *Call =
              llvm::dyn_cast_or_null<llvm::CallBase>(Extract->getAggregateOperand())) {
        auto It = ActiveStructReturns->find(Call);
        if (It != ActiveStructReturns->end()) {
          unsigned Index = Extract->getIndices().front();
          if (Index < It->second.size()) {
            return makeExpr(IdentifierExpr{It->second[Index]});
          }
        }
      }
    }
    llvm::StringRef Name = Extract->getName();
    return makeExpr(UnresolvedValueExpr{
        Name.empty() ? std::string("extractvalue") : Name.str()});
  }
  if (const auto *Load = llvm::dyn_cast<llvm::LoadInst>(&V)) {
    // A demoted SSA value: read the local its slot was rendered as.
    if (const std::string *Slot = demotedSlotName(Load->getPointerOperand())) {
      if (Load->getType()->isIntegerTy(1)) {
        return makeBinaryExpr(makeExpr(IdentifierExpr{*Slot}), "!=",
                              makeExpr(LiteralExpr{"0", ""}), 3);
      }
      return makeExpr(IdentifierExpr{*Slot});
    }
    // A dynamic argument's ABI tail length is "<arg>.length"; this also feeds
    // the stores that build the return value, so it must run before the
    // unresolved-load fallback.
    if (std::optional<ExprPtr> Length = annotatedAbiLengthExpr(*Load)) {
      return *Length;
    }
    // Prefer the pass-provided ABI argument index: it also covers plain
    // calldata loads and helper offsets the local shape matcher cannot see.
    if (std::optional<ExprPtr> Argument =
            annotatedAbiArgumentExpr(*Load)) {
      return *Argument;
    }
    if (std::optional<ExprPtr> Raw = rawCalldataLoadExpr(*Load)) {
      return *Raw;
    }
    if (std::optional<ExprPtr> Raw = rawMemoryLoadExpr(*Load)) {
      return *Raw;
    }
    if (std::optional<ExprPtr> Raw = rawAllocLoadExpr(*Load)) {
      return *Raw;
    }
    if (std::optional<unsigned> ArgIndex = matchCalldataArgumentIndex(*Load)) {
      constexpr unsigned kRuntimeArgs = 4;
      const unsigned NameIndex = kRuntimeArgs + *ArgIndex;
      if (ActiveArgumentNames != nullptr &&
          NameIndex < ActiveArgumentNames->size() &&
          !(*ActiveArgumentNames)[NameIndex].empty() &&
          isWordLikeParameter((*ActiveArgumentNames)[NameIndex])) {
        return makeExpr(IdentifierExpr{(*ActiveArgumentNames)[NameIndex]});
      }
    }
    // Loads without a recovered variable/materialized payload are fallback
    // values; do not leak the raw SSA name into Solidity.
    llvm::StringRef Name = Load->getName();
    return makeExpr(UnresolvedValueExpr{
        Name.empty() ? std::string("load") : Name.str()});
  }
  if (const auto *Arg = llvm::dyn_cast<llvm::Argument>(&V)) {
    if (const llvm::Function *Parent = Arg->getParent();
        Parent != nullptr && Parent->getName().starts_with("public_") &&
        Arg->getArgNo() >= 4 && Arg->getType()->isIntegerTy(256)) {
      bool HasUser = false;
      bool AllConstantCalls = true;
      std::optional<llvm::APInt> CommonConst;
      for (const llvm::User *U : Parent->users()) {
        HasUser = true;
        const auto *CB = llvm::dyn_cast<const llvm::CallBase>(U);
        if (CB == nullptr || CB->getCalledFunction() != Parent ||
            Arg->getArgNo() >= CB->arg_size()) {
          AllConstantCalls = false;
          break;
        }
        const auto *CI = llvm::dyn_cast<const llvm::ConstantInt>(
            CB->getArgOperand(Arg->getArgNo()));
        if (CI == nullptr) {
          AllConstantCalls = false;
          break;
        }
        if (!CommonConst) {
          CommonConst = CI->getValue().zextOrTrunc(256);
        } else if (*CommonConst != CI->getValue().zextOrTrunc(256)) {
          AllConstantCalls = false;
          break;
        }
      }
      if (HasUser && AllConstantCalls && CommonConst) {
        return makeExpr(LiteralExpr{formatInteger(*CommonConst), ""});
      }
    }
    if (ActiveArgumentNames != nullptr &&
        Arg->getArgNo() < ActiveArgumentNames->size()) {
      const std::string &Name = (*ActiveArgumentNames)[Arg->getArgNo()];
      // A trailing word formal may reuse a dynamic ABI parameter's name; the
      // bare identifier is not a word expression in that case (member accesses
      // like ".length" are built explicitly elsewhere).
      if (!Name.empty() &&
          !containsBareDynamicValue(makeExpr(IdentifierExpr{Name}))) {
        return makeExpr(IdentifierExpr{Name});
      }
    }
  }

  // Any remaining SSA name is not declared in the generated Solidity: the
  // backend does not materialize locals.  Emit an explicit unresolved
  // placeholder instead of an undeclared identifier, and let condition
  // recovery fall back to TODO when such a value reaches a branch.
  std::string Name = V.hasName() ? V.getName().str() : FallbackName.str();
  if (ActiveParameterTypes != nullptr &&
      ActiveParameterTypes->count(Name) != 0 &&
      !containsBareDynamicValue(makeExpr(IdentifierExpr{Name}))) {
    return makeExpr(IdentifierExpr{std::move(Name)});
  }
  if (ActiveStorageSlots != nullptr) {
    for (const auto &[Slot, Info] : *ActiveStorageSlots) {
      (void)Slot;
      if (Info.Name == Name) {
        return makeExpr(IdentifierExpr{std::move(Name)});
      }
    }
  }
  return makeExpr(UnresolvedValueExpr{std::move(Name)});
}

ExprPtr valueExpr(const llvm::Value &V, llvm::StringRef FallbackName) {
  const bool UseCache = ActiveValueExprCache != nullptr &&
                        SkipMaterializedValue == nullptr &&
                        FallbackName == "ret0";
  if (UseCache) {
    if (auto It = ActiveValueExprCache->find(&V);
        It != ActiveValueExprCache->end()) {
      return It->second;
    }
  }
  ExprPtr Result = valueExprImpl(V, FallbackName);
  if (UseCache) {
    (*ActiveValueExprCache)[&V] = Result;
  }
  return Result;
}

const llvm::Value *ptrToIntPointerValue(const llvm::Value *V) {
  if (const auto *Inst = llvm::dyn_cast_or_null<llvm::PtrToIntInst>(V)) {
    return Inst->getOperand(0);
  }
  if (const auto *Expr = llvm::dyn_cast_or_null<llvm::ConstantExpr>(V);
      Expr != nullptr && Expr->getOpcode() == llvm::Instruction::PtrToInt &&
      Expr->getNumOperands() == 1) {
    return Expr->getOperand(0);
  }
  return nullptr;
}

const llvm::Value *findStoredValueBeforeReturn(const llvm::CallBase &Call,
                                               const llvm::Value *StorePointer) {
  if (StorePointer == nullptr) {
    return nullptr;
  }
  for (auto It = llvm::BasicBlock::const_iterator(&Call), Begin =
                                                      Call.getParent()->begin();
       It != Begin;) {
    --It;
    const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&*It);
    if (Store != nullptr && Store->getPointerOperand() == StorePointer) {
      return Store->getValueOperand();
    }
  }
  return nullptr;
}

const llvm::Value *findAllocatedSingleWordReturnValue(const llvm::CallBase &Call) {
  // MemoryBufferAnalysis rewrites dynamic ABI buffers to calloc-backed
  // pointers before Solidity printing.  For one-word returns, the returned
  // pointer and preceding store identify the high-level return expression.
  const llvm::Value *StorePointer = ptrToIntPointerValue(Call.getArgOperand(1));
  return findStoredValueBeforeReturn(Call, StorePointer);
}

// Offset of a store pointer inside the return buffer, expressed in bytes from
// the buffer base.  The base is known both as a pointer (the calloc allocation)
// and as the i256 address the ABI return passes to evm_return; stores may use
// either form plus a constant add.
std::optional<std::uint64_t>
storeOffsetFromReturnBase(const llvm::Value *Pointer, const llvm::Value *BasePtr,
                          const llvm::Value *BaseInt) {
  if (Pointer == nullptr) {
    return std::nullopt;
  }
  if (Pointer == BasePtr) {
    return 0;
  }
  const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(Pointer);
  if (ITP == nullptr) {
    return std::nullopt;
  }
  const llvm::Value *Address = ITP->getOperand(0);
  if (Address == BaseInt) {
    return 0;
  }
  const auto *Add = llvm::dyn_cast<llvm::BinaryOperator>(Address);
  if (Add == nullptr || Add->getOpcode() != llvm::Instruction::Add) {
    return std::nullopt;
  }
  const llvm::Value *Base = Add->getOperand(0);
  const auto *Offset = llvm::dyn_cast<llvm::ConstantInt>(Add->getOperand(1));
  if (Offset == nullptr) {
    Offset = llvm::dyn_cast<llvm::ConstantInt>(Add->getOperand(0));
    Base = Add->getOperand(1);
  }
  if (Offset == nullptr || Offset->getValue().getActiveBits() > 64) {
    return std::nullopt;
  }
  const llvm::Value *BaseAddress = Base;
  if (const auto *PTI = llvm::dyn_cast<llvm::PtrToIntInst>(Base)) {
    BaseAddress = PTI->getOperand(0);
  }
  if (BaseAddress != BaseInt && BaseAddress != BasePtr) {
    return std::nullopt;
  }
  return Offset->getZExtValue();
}

// Find the value stored at BufferOffset bytes into the ABI return buffer
// written before Call in the same basic block.
const llvm::Value *findReturnBufferStoreBefore(const llvm::CallBase &Call,
                                               const llvm::Value *BasePtr,
                                               const llvm::Value *BaseInt,
                                               std::uint64_t BufferOffset) {
  for (auto It = llvm::BasicBlock::const_iterator(&Call), Begin =
                                                      Call.getParent()->begin();
       It != Begin;) {
    --It;
    const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&*It);
    if (Store == nullptr) {
      continue;
    }
    if (std::optional<std::uint64_t> Offset = storeOffsetFromReturnBase(
            Store->getPointerOperand(), BasePtr, BaseInt);
        Offset.has_value() && *Offset == BufferOffset) {
      return Store->getValueOperand();
    }
  }
  return nullptr;
}

std::optional<Statement> formatSingleWordReturn(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr || Callee->getName() != "evm_return" ||
      Call.arg_size() < 3) {
    return std::nullopt;
  }
  std::optional<llvm::APInt> ReturnOffset =
      constantIntValue(Call.getArgOperand(1));
  std::optional<llvm::APInt> ReturnLength =
      constantIntValue(Call.getArgOperand(2));
  if (!ReturnLength.has_value()) {
    return std::nullopt;
  }
  if (*ReturnLength != 32) {
    return std::nullopt;
  }
  if (!ReturnOffset.has_value()) {
    // The buffer base may be a calloc pointer, a pointer loaded from an
    // outlined formal, or another i256 address; match stores against the exact
    // base value, not just the calloc shape.
    const llvm::Value *BasePtr = ptrToIntPointerValue(Call.getArgOperand(1));
    const llvm::Value *Stored = findReturnBufferStoreBefore(
        Call, BasePtr, Call.getArgOperand(1), 0);
    if (Stored == nullptr) {
      Stored = findAllocatedSingleWordReturnValue(Call);
    }
    if (Stored != nullptr) {
      return makeStmt(ReturnStatement{wordReturnExpr(valueExpr(*Stored), *Stored)});
    }
    return std::nullopt;
  }

  // Solidity ABI returns a single static word by storing it in memory and
  // returning that 32-byte range. Keep this first rule local to the same block.
  for (auto It = llvm::BasicBlock::const_iterator(&Call), Begin =
                                                      Call.getParent()->begin();
       It != Begin;) {
    --It;
    const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&*It);
    if (Store == nullptr) {
      continue;
    }
    std::optional<llvm::APInt> StoreOffset =
        constantIntToPtrValue(Store->getPointerOperand());
    if (!StoreOffset.has_value() || *StoreOffset != *ReturnOffset) {
      continue;
    }
    return makeStmt(ReturnStatement{
        wordReturnExpr(valueExpr(*Store->getValueOperand()),
                       *Store->getValueOperand())});
  }

  return std::nullopt;
}

// Multiple ABI return words: a complete set of stores at 0, 32, ... maps back
// to the declared ret0..retN-1 order.  A partial buffer keeps the previous
// behavior (no return statement) instead of guessing.
std::optional<Statement> formatMultiWordReturn(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr || Callee->getName() != "evm_return" ||
      Call.arg_size() < 3) {
    return std::nullopt;
  }
  std::optional<llvm::APInt> ReturnLength =
      constantIntValue(Call.getArgOperand(2));
  if (!ReturnLength.has_value() || ReturnLength->getActiveBits() > 16) {
    return std::nullopt;
  }
  std::uint64_t Bytes = ReturnLength->getZExtValue();
  if (Bytes < 64 || Bytes % 32 != 0) {
    return std::nullopt;
  }
  unsigned Count = static_cast<unsigned>(Bytes / 32);
  // Deeper tuples can exceed solc's stack limit in a plain (non-viaIR)
  // compile, so keep the previous behavior for them instead of emitting a
  // function that no longer compiles.
  if (Count > 4) {
    return std::nullopt;
  }

  std::optional<llvm::APInt> ReturnOffset =
      constantIntValue(Call.getArgOperand(1));
  const llvm::Value *BasePtr = ptrToIntPointerValue(Call.getArgOperand(1));
  std::vector<const llvm::Value *> Stored(Count, nullptr);

  if (ReturnOffset.has_value()) {
    // Static frame: every word uses its own inttoptr(constant) address.
    for (auto It = llvm::BasicBlock::const_iterator(&Call),
              Begin = Call.getParent()->begin();
         It != Begin;) {
      --It;
      const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&*It);
      if (Store == nullptr) {
        continue;
      }
      std::optional<llvm::APInt> PointerOffset =
          constantIntToPtrValue(Store->getPointerOperand());
      if (!PointerOffset.has_value()) {
        continue;
      }
      for (unsigned I = 0; I < Count; ++I) {
        if (*PointerOffset == *ReturnOffset + 32 * I) {
          Stored[I] = Store->getValueOperand();
        }
      }
    }
  } else {
    for (auto It = llvm::BasicBlock::const_iterator(&Call),
              Begin = Call.getParent()->begin();
         It != Begin;) {
      --It;
      const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&*It);
      if (Store == nullptr) {
        continue;
      }
      std::optional<std::uint64_t> Offset = storeOffsetFromReturnBase(
          Store->getPointerOperand(), BasePtr, Call.getArgOperand(1));
      if (!Offset.has_value() || *Offset % 32 != 0) {
        continue;
      }
      std::uint64_t Index = *Offset / 32;
      if (Index < Count) {
        Stored[Index] = Store->getValueOperand();
      }
    }
  }

  for (const llvm::Value *Value : Stored) {
    if (Value == nullptr) {
      return std::nullopt;
    }
  }
  std::vector<ExprPtr> Values;
  Values.reserve(Count);
  for (const llvm::Value *Value : Stored) {
    Values.push_back(wordReturnExpr(valueExpr(*Value), *Value));
  }
  return makeStmt(ReturnStatement{makeExpr(TupleExpr{std::move(Values)})});
}

std::optional<Statement>
formatPackedStorageStore(const llvm::CallBase &Call) {
  if (Call.arg_size() < 4) {
    return std::nullopt;
  }
  std::optional<PackedBitRange> Range = parsePackedBitRange(Call);
  if (!Range.has_value()) {
    return std::nullopt;
  }
  ExprPtr Value = wordOperandExpr(valueExpr(*Call.getArgOperand(3)),
                                  *Call.getArgOperand(3));
  if (containsUnresolvedValue(Value) || containsBareDynamicValue(Value)) {
    return std::nullopt;
  }

  llvm::APInt WidthMask = llvm::APInt::getLowBitsSet(256, Range->Width);
  llvm::APInt ClearMask = ~(WidthMask.shl(Range->Offset));
  auto BuildShiftedValue = [&]() -> ExprPtr {
    ExprPtr Shifted = Value;
    if (Range->Width < 256) {
      Shifted = makeBinaryExpr(
          std::move(Shifted), "&",
          makeExpr(LiteralExpr{formatInteger(WidthMask), ""}), 7);
    }
    if (Range->Offset > 0) {
      Shifted = makeBinaryExpr(
          std::move(Shifted), "<<",
          makeExpr(LiteralExpr{
              formatInteger(llvm::APInt(256, Range->Offset)), ""}),
          8);
    }
    return Shifted;
  };
  auto BuildUpdatedSlot = [&](ExprPtr Slot) -> ExprPtr {
    if (Range->Offset == 0 && Range->Width == 256) {
      return Value;
    }
    ExprPtr Cleared = makeBinaryExpr(
        std::move(Slot), "&",
        makeExpr(LiteralExpr{formatInteger(ClearMask), ""}), 7);
    return makeBinaryExpr(std::move(Cleared), "|", BuildShiftedValue(), 5);
  };

  // Scalar slot: named state variable directly.
  if (const StorageSlotInfo *Info =
          storageSlotInfoForRef(*Call.getArgOperand(0));
      Info != nullptr && !Info->IsMapping && !Info->IsArray) {
    ExprPtr Left = makeExpr(IdentifierExpr{Info->Name});
    ExprPtr Right = BuildUpdatedSlot(Left);
    return makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
        std::move(Left), "=", std::move(Right)})});
  }

  // Mapping/array element: keep the indexed Solidity lvalue.
  const auto *RefCall =
      llvm::dyn_cast<llvm::CallBase>(Call.getArgOperand(0));
  if (RefCall != nullptr) {
    if (std::optional<ExprPtr> LValue = storageHelperExpr(*RefCall);
        LValue.has_value() &&
        std::get_if<IndexAccessExpr>(&(*LValue)->Node) != nullptr &&
        !containsUnresolvedValue(*LValue) &&
        !containsBareDynamicValue(*LValue)) {
      ExprPtr Left = *LValue;
      ExprPtr Right = BuildUpdatedSlot(std::move(Left));
      return makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
          std::move(*LValue), "=", std::move(Right)})});
    }
  }

  // Unknown storage shape: emit a raw read-modify-write through the escapes.
  std::optional<ExprPtr> Addr = storageSlotAddressExpr(*Call.getArgOperand(0));
  if (!Addr.has_value()) {
    return std::nullopt;
  }
  recordIntrinsicUse("__evm_sload");
  recordIntrinsicUse("__evm_sstore");
  ExprPtr Loaded = makeExpr(CallExpr{makeExpr(IdentifierExpr{"__evm_sload"}),
                                     {*Addr}, {}});
  return makeStmt(ExpressionStatement{makeExpr(CallExpr{
      makeExpr(IdentifierExpr{"__evm_sstore"}),
      {*Addr, BuildUpdatedSlot(std::move(Loaded))}, {}})});
}

std::optional<Statement>
formatStorageStore(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr) {
    return std::nullopt;
  }
  llvm::StringRef Name = Callee->getName();
  if (Name == "evm.storage.packed.store") {
    return formatPackedStorageStore(Call);
  }
  if ((Name != "evm.storage.store" && Name != "evm_sstore") ||
      Call.arg_size() < 2) {
    return std::nullopt;
  }

  const StorageSlotInfo *Info =
      Name == "evm_sstore" ? storageSlotInfoForValue(*Call.getArgOperand(0))
                           : storageSlotInfoForRef(*Call.getArgOperand(0));
  if (Name == "evm.storage.store" &&
      (Info == nullptr || Info->IsMapping || Info->IsArray)) {
    // Mapping/array element stores have an indexed Solidity lvalue.
    const auto *RefCall =
        llvm::dyn_cast<llvm::CallBase>(Call.getArgOperand(0));
    if (RefCall != nullptr) {
      if (std::optional<ExprPtr> LValue = storageHelperExpr(*RefCall);
          LValue.has_value()) {
        if (std::get_if<IndexAccessExpr>(&(*LValue)->Node) != nullptr &&
            !containsUnresolvedValue(*LValue) &&
            !containsBareDynamicValue(*LValue)) {
          ExprPtr Value = wordOperandExpr(valueExpr(*Call.getArgOperand(1)),
                                          *Call.getArgOperand(1));
          if (!containsUnresolvedValue(Value) &&
              !containsBareDynamicValue(Value)) {
            return makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
                std::move(*LValue), "=", std::move(Value)})});
          }
        }
      }
    }
  }
  if (Info == nullptr) {
    return std::nullopt;
  }
  if (Info->IsMapping || Info->IsArray) {
    return std::nullopt;
  }

  // Address-valued right-hand sides need the uint256(uint160(...)) conversion;
  // recovered state variables are word typed.
  ExprPtr Value = wordCastAddressExpr(valueExpr(*Call.getArgOperand(1)));
  if (containsUnresolvedValue(Value)) {
    return std::nullopt;
  }

  return makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
      makeExpr(IdentifierExpr{Info->Name}), "=", std::move(Value)})});
}

// A raw SSTORE whose slot the contract-level recovery could not name is still
// a real state change.  Emitting it through the escape keeps the write in the
// output instead of dropping it silently; the operands have to be recovered
// first, because a placeholder slot would make the escape meaningless.
std::optional<Statement> formatStorageStoreEscape(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr || Call.arg_size() < 2) {
    return std::nullopt;
  }
  llvm::StringRef Name = Callee->getName();
  if (Name != "evm_sstore" && Name != "evm.storage.store") {
    return std::nullopt;
  }
  ExprPtr Slot;
  if (Name == "evm.storage.store") {
    std::optional<ExprPtr> Addr =
        storageSlotAddressExpr(*Call.getArgOperand(0));
    if (!Addr.has_value()) {
      return std::nullopt;
    }
    Slot = std::move(*Addr);
  } else {
    Slot = wordOperandExpr(valueExpr(*Call.getArgOperand(0)),
                           *Call.getArgOperand(0));
  }
  ExprPtr Value =
      wordOperandExpr(valueExpr(*Call.getArgOperand(1)), *Call.getArgOperand(1));
  if (containsUnresolvedValue(Slot) || containsUnresolvedValue(Value) ||
      containsBareDynamicValue(Slot) || containsBareDynamicValue(Value)) {
    return std::nullopt;
  }
  recordIntrinsicUse("__evm_sstore");
  return makeStmt(ExpressionStatement{makeExpr(CallExpr{
      makeExpr(IdentifierExpr{"__evm_sstore"}),
      {std::move(Slot), std::move(Value)}, {}})});
}

// EVM SELFDESTRUCT was previously dropped, which silently removed the call
// from the generated Solidity.  The beneficiary is a word, so cast it through
// uint160 to the address payable selfdestruct expects.
std::optional<Statement> formatSelfDestruct(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr || Callee->getName() != "evm_selfdestruct" ||
      Call.arg_size() < 2) {
    return std::nullopt;
  }
  ExprPtr Beneficiary = valueExpr(*Call.getArgOperand(1));
  if (isAddressValuedExpr(Beneficiary)) {
    Beneficiary = makeExpr(CallExpr{makeExpr(IdentifierExpr{"payable"}),
                                    {std::move(Beneficiary)}, {}});
  } else {
    Beneficiary = makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint160"}),
                                    {std::move(Beneficiary)}, {}});
    Beneficiary = makeExpr(CallExpr{makeExpr(IdentifierExpr{"address"}),
                                    {std::move(Beneficiary)}, {}});
    Beneficiary = makeExpr(CallExpr{makeExpr(IdentifierExpr{"payable"}),
                                    {std::move(Beneficiary)}, {}});
  }
  return makeStmt(ExpressionStatement{makeExpr(CallExpr{
      makeExpr(IdentifierExpr{"selfdestruct"}), {std::move(Beneficiary)}, {}})});
}

// Locals the backend materializes must not collide with ABI parameter names,
// recovered storage variables, or the function's parameter table.
bool nameIsTaken(llvm::StringRef Name,
                 const ParameterTypeMap *ParameterTypes,
                 const std::vector<std::string> *ArgumentNames,
                 const StorageSlotMap *StorageSlots) {
  if (ParameterTypes != nullptr && ParameterTypes->count(Name.str()) != 0) {
    return true;
  }
  if (ArgumentNames != nullptr &&
      std::find(ArgumentNames->begin(), ArgumentNames->end(), Name) !=
          ArgumentNames->end()) {
    return true;
  }
  if (StorageSlots != nullptr) {
    for (const auto &Entry : *StorageSlots) {
      if (Entry.second.Name == Name) {
        return true;
      }
    }
  }
  return false;
}

// The local a demoted-slot address refers to, when the current function renders
// it (see DemotedValueMap).
const std::string *demotedSlotName(const llvm::Value *Pointer) {
  if (ActiveDemotedValues == nullptr) {
    return nullptr;
  }
  const auto *Alloca = llvm::dyn_cast_or_null<llvm::AllocaInst>(Pointer);
  if (Alloca == nullptr) {
    return nullptr;
  }
  auto It = ActiveDemotedValues->find(Alloca);
  return It == ActiveDemotedValues->end() ? nullptr : &It->second;
}

// A slot is only rendered as a local while every store into it is recovered: a
// half-recovered slot would turn its reads into a silent reference to an
// unassigned local instead of the explicit unresolved placeholder.
bool demotedSlotStoresRecovered(const llvm::Value &Slot) {
  bool HasStore = false;
  bool HasConcreteStore = false;
  for (const llvm::User *User : Slot.users()) {
    const auto *Store = llvm::dyn_cast<llvm::StoreInst>(User);
    if (Store == nullptr) {
      continue;
    }
    HasStore = true;
    const llvm::Value *Val = Store->getValueOperand();
    if (llvm::isa<llvm::UndefValue, llvm::PoisonValue>(Val)) {
      continue;
    }
    HasConcreteStore = true;
    ExprPtr Value;
    if (Val->getType()->isPointerTy()) {
      auto Addr = allocPointerAddressExpr(Val);
      Value = Addr ? std::move(*Addr)
                   : makeExpr(UnresolvedValueExpr{"ptr"});
    } else {
      Value = valueExpr(*Val);
    }
    if (containsUnresolvedValue(Value) || containsBareDynamicValue(Value)) {
      if (std::getenv("NOTDEC_SLOT_DEBUG") != nullptr) {
        std::vector<std::string> Texts;
        collectUnresolvedTexts(Value, Texts);
        llvm::errs() << "[slot-taint] " << Slot.getName() << " <- "
                     << Store->getValueOperand()->getName() << " :";
        for (const std::string &Text : Texts) {
          llvm::errs() << " " << Text;
        }
        llvm::errs() << "\n";
      }
      return false;
    }
  }
  return !HasStore || HasConcreteStore;
}

// Only a slot the SSA demotion owns: an i256 alloca whose uses are plain loads
// and stores.  Anything else (byte buffers, GEP-indexed or address-taken
// storage) keeps the previous rendering.
bool isDemotedSlotCandidate(const llvm::AllocaInst &Alloca) {
  if (!Alloca.getAllocatedType()->isIntegerTy(256) &&
      !Alloca.getAllocatedType()->isIntegerTy(1) &&
      !Alloca.getAllocatedType()->isPointerTy()) {
    return false;
  }
  for (const llvm::User *User : Alloca.users()) {
    if (const auto *Store = llvm::dyn_cast<llvm::StoreInst>(User)) {
      if (Store->getPointerOperand() != &Alloca) {
        return false;
      }
      continue;
    }
    if (llvm::isa<llvm::LoadInst>(User)) {
      continue;
    }
    return false;
  }
  return true;
}

// The local name for a demoted slot: the demotion pass names the slot after the
// value it replaces ("<name>.reg2mem"), so strip that suffix and keep the name
// when it is a usable identifier; otherwise fall back to the temp_N counter.
std::string demotedSlotLocalName(const llvm::AllocaInst &Alloca,
                                 unsigned &TempCount,
                                 const ParameterTypeMap *ParameterTypes,
                                 const std::vector<std::string> *ArgumentNames,
                                 const StorageSlotMap *StorageSlots,
                                 std::set<std::string> &ReservedNames) {
  llvm::StringRef Base = Alloca.getName();
  Base.consume_back(".reg2mem");
  std::string Name = Base.str();
  if (!Name.empty() && isIdentifierName(Name) &&
      !nameIsTaken(Name, ParameterTypes, ArgumentNames, StorageSlots) &&
      ReservedNames.insert(Name).second) {
    return Name;
  }
  do {
    Name = "temp_" + std::to_string(TempCount++);
  } while (nameIsTaken(Name, ParameterTypes, ArgumentNames, StorageSlots) ||
           !ReservedNames.insert(Name).second);
  return Name;
}

} // namespace

namespace {

// NOTDEC_STRUCT_DEBUG=1 dump of the structuring result, in tree order.  The
// rendered "// block_N" comments cannot show nodes whose statements were
// dropped or re-nested, which is exactly what a mis-fold looks like.
void dumpStructuredTree(const structuring::StructuredTree &Tree,
                        structuring::NodeId Id, unsigned Depth) {
  const structuring::StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return;
  }
  static const char *Kinds[] = {
      "Sequence",   "BasicBlock", "If",       "Switch", "Label",
      "Goto",       "Break",      "Continue", "While",  "DoWhile",
      "InfiniteLoop", "Return",   "Unreachable"};
  llvm::errs() << std::string(Depth * 2, ' ')
               << Kinds[static_cast<int>(Node->Kind)];
  if (Node->Block != structuring::InvalidBlockId) {
    llvm::errs() << " block=" << Node->Block;
  }
  if (Node->Kind == structuring::StructuredNodeKind::Goto ||
      Node->Kind == structuring::StructuredNodeKind::Break ||
      Node->Kind == structuring::StructuredNodeKind::Continue) {
    llvm::errs() << " target=" << Node->Target;
  }
  if (Node->ConditionNegated) {
    llvm::errs() << " negated";
  }
  llvm::errs() << "\n";
  for (structuring::NodeId Child : Node->Children) {
    dumpStructuredTree(Tree, Child, Depth + 1);
  }
  for (structuring::NodeId Child :
       {Node->Then, Node->Else, Node->Body, Node->Default}) {
    if (Child != structuring::InvalidNodeId) {
      dumpStructuredTree(Tree, Child, Depth + 1);
    }
  }
  for (const structuring::StructuredSwitchCase &Case : Node->StructuredCases) {
    dumpStructuredTree(Tree, Case.Body, Depth + 1);
  }
}

} // namespace

Block BodyBuilder::readBody(const llvm::Function &F,
                            const StorageSlotMap *StorageSlots,
                            const std::vector<std::string> *ArgumentNames,
                            const ParameterTypeMap *ParameterTypes,
                            const std::vector<std::string> *ReturnTypes,
                            const EventParamTypeMap *EventParamTypes,
                            const HelperRenderMap *Helpers) {
  // Decide up front which helper call results have to be cached in a local
  // variable, and reserve a stable name for each.  The C backend puts every
  // cache declaration at the beginning of the function and assigns at the
  // definition position (StructuralAnalysis.h: 'put all var decl at the
  // beginning'); doing the same keeps declarations out of branch scopes and
  // out of dephication block copies.
  MaterializedValueMap MaterializedValues;
  PhiValueNameMap PhiValueNames;
  StructReturnValueMap StructReturns;
  DemotedValueMap DemotedValues;
  std::vector<std::string> HoistedNames;
  ActiveStorageSlotsScope StorageScope(
      StorageSlots, ArgumentNames, ParameterTypes, ReturnTypes,
      EventParamTypes, &MaterializedValues, &PhiValueNames, &StructReturns,
      &DemotedValues, Helpers);
  {
    unsigned TempCount = 0;
    for (const llvm::BasicBlock &BB : F) {
      for (const llvm::Instruction &I : BB) {
        if (!valueNeedsMaterialization(I)) {
          continue;
        }
        std::string Name;
        do {
          Name = "temp_" + std::to_string(TempCount++);
        } while (nameIsTaken(Name, ParameterTypes, ArgumentNames, StorageSlots));
        MaterializedValues.emplace(&I, Name);
        HoistedNames.push_back(std::move(Name));
      }
    }

    // Materialize shared pure i256 expression DAG nodes conservatively so a
    // subexpression used many times is rendered once instead of being fully
    // re-expanded at every use.
    llvm::DominatorTree DT(const_cast<llvm::Function &>(F));
    auto IsMaterializationCandidate =
        [&](const llvm::Instruction &I) -> bool {
      if (I.isTerminator() || llvm::isa<llvm::PHINode>(I) ||
          llvm::isa<llvm::AllocaInst>(I) ||
          MaterializedValues.count(&I) != 0) {
        return false;
      }
      if (!I.getType()->isIntegerTy(256) || hasRewriteHiddenMetadata(I)) {
        return false;
      }
      if (const auto *BinOp = llvm::dyn_cast<llvm::BinaryOperator>(&I)) {
        switch (BinOp->getOpcode()) {
        case llvm::Instruction::UDiv:
        case llvm::Instruction::SDiv:
        case llvm::Instruction::URem:
        case llvm::Instruction::SRem:
          return false;
        default:
          return true;
        }
      }
      if (llvm::isa<llvm::SelectInst>(I) || llvm::isa<llvm::CastInst>(I)) {
        return true;
      }
      if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I)) {
        return isPureArithmeticMaterializationCall(*Call);
      }
      return false;
    };
    auto DominatesAllUsers = [&](const llvm::Instruction &I) -> bool {
      if (!DT.isReachableFromEntry(I.getParent())) {
        return false;
      }
      for (const llvm::User *User : I.users()) {
        const auto *UserInst = llvm::dyn_cast<llvm::Instruction>(User);
        if (UserInst == nullptr ||
            !DT.isReachableFromEntry(UserInst->getParent()) ||
            !DT.dominates(&I, UserInst)) {
          return false;
        }
      }
      return true;
    };
    constexpr std::uint64_t WeightCap = 1000000;
    auto SaturatingAdd = [](std::uint64_t A, std::uint64_t B) {
      if (A >= WeightCap || B >= WeightCap || A > WeightCap - B) {
        return WeightCap;
      }
      return A + B;
    };
    auto DoubleWeight = [](std::uint64_t Weight) {
      return Weight > WeightCap / 2 ? WeightCap : Weight * 2;
    };
    std::unordered_map<const llvm::Value *, std::uint64_t> Weights;
    llvm::SmallPtrSet<const llvm::Value *, 32> Blocked;
    llvm::SmallPtrSet<const llvm::Value *, 32> InProgress;
    auto EnsureWeight = [&](const llvm::Value *Root) {
      if (Weights.find(Root) != Weights.end()) {
        return;
      }
      auto LeafWeight =
          [&](const llvm::Value *V) -> std::optional<std::uint64_t> {
        if (!llvm::isa<llvm::Instruction>(V)) {
          return 1;
        }
        const auto &Inst = llvm::cast<llvm::Instruction>(*V);
        if (llvm::isa<llvm::PHINode>(Inst) ||
            llvm::isa<llvm::AllocaInst>(Inst) ||
            MaterializedValues.count(&Inst) != 0) {
          return 1;
        }
        return std::nullopt;
      };
      struct Frame {
        const llvm::Instruction *Inst;
        unsigned NextOperand;
        std::uint64_t Weight;
        bool DoubleOperands;
      };
      std::vector<Frame> Stack;
      const auto *RootInst = llvm::cast<llvm::Instruction>(Root);
      Stack.push_back({RootInst, 0, 1,
                       isDoubleWeightMaterializationCall(*RootInst)});
      InProgress.insert(RootInst);
      while (!Stack.empty()) {
        Frame &Top = Stack.back();
        const llvm::Instruction &Inst = *Top.Inst;
        const unsigned Limit =
            Top.DoubleOperands ? 2 : Inst.getNumOperands();
        if (Top.NextOperand < Limit) {
          const llvm::Value *Op = Inst.getOperand(Top.NextOperand++);
          std::uint64_t OpWeight = 0;
          if (std::optional<std::uint64_t> Leaf = LeafWeight(Op)) {
            OpWeight = *Leaf;
          } else if (auto It = Weights.find(Op); It != Weights.end()) {
            OpWeight = It->second;
          } else if (InProgress.count(Op) != 0) {
            OpWeight = 1;
          } else {
            const auto *OpInst = llvm::cast<llvm::Instruction>(Op);
            Stack.push_back({OpInst, 0, 1,
                             isDoubleWeightMaterializationCall(*OpInst)});
            InProgress.insert(OpInst);
            continue;
          }
          if (Top.DoubleOperands) {
            OpWeight = DoubleWeight(OpWeight);
          }
          Top.Weight = SaturatingAdd(Top.Weight, OpWeight);
          continue;
        }
        const llvm::Instruction *Done = Top.Inst;
        std::uint64_t Weight =
            std::min<std::uint64_t>(WeightCap, Top.Weight);
        Stack.pop_back();
        InProgress.erase(Done);
        if (IsMaterializationCandidate(*Done)) {
          // Once a subexpression is known to contain unresolved values or a
          // bare dynamic value it stays unmaterialized, so every ancestor's
          // valueExpr preview would re-expand the whole subtree.  Propagate
          // the verdict bottom-up and skip ancestors conservatively instead.
          bool OperandBlocked = false;
          for (const llvm::Value *Op : Done->operands()) {
            const auto *OpInst = llvm::dyn_cast<llvm::Instruction>(Op);
            if (OpInst != nullptr && Blocked.count(OpInst) != 0) {
              OperandBlocked = true;
              break;
            }
          }
          if (OperandBlocked) {
            Blocked.insert(Done);
          } else if (!Done->use_empty() &&
                     ((Done->getNumUses() >= 2 && Weight >= 16) ||
                      Weight >= 64) &&
                     DominatesAllUsers(*Done)) {
            // Do not materialize an expression containing unresolved values
            // or a bare dynamic value: it would assign bytes memory to
            // uint256 or mask a condition TODO.  High-weight children are
            // already materialized, so this preview stays constant-time.
            ExprPtr Preview = valueExpr(*Done);
            if (!containsUnresolvedValue(Preview) &&
                !containsBareDynamicValue(Preview)) {
              std::string Name;
              do {
                Name = "temp_" + std::to_string(TempCount++);
              } while (nameIsTaken(Name, ParameterTypes, ArgumentNames,
                                   StorageSlots));
              MaterializedValues.emplace(Done, Name);
              HoistedNames.push_back(std::move(Name));
              Weight = 1;
            } else {
              Blocked.insert(Done);
            }
          }
        }
        Weights[Done] = Weight;
        if (!Stack.empty()) {
          Frame &Parent = Stack.back();
          std::uint64_t Contribution = Weight;
          if (Parent.DoubleOperands) {
            Contribution = DoubleWeight(Contribution);
          }
          Parent.Weight = SaturatingAdd(Parent.Weight, Contribution);
        }
      }
    };
    for (const llvm::BasicBlock &BB : F) {
      for (const llvm::Instruction &I : BB) {
        if (IsMaterializationCandidate(I)) {
          EnsureWeight(&I);
        }
      }
    }

    // Each phi merge gets a dephication variable (see PhiValueNameMap).  The
    // assignment targets and the merge's read both go through this name, so it
    // has to be declared like a materialized temporary.  Phis whose SSA name is
    // not a usable identifier, or that collide with an argument, a parameter or
    // a recovered storage variable, keep the previous by-name rendering.
    std::set<std::string> ReservedNames(HoistedNames.begin(),
                                        HoistedNames.end());
    for (const llvm::BasicBlock &BB : F) {
      for (const llvm::Instruction &I : BB) {
        const auto *Phi = llvm::dyn_cast<llvm::PHINode>(&I);
        if (Phi == nullptr) {
          break;
        }
        if (!Phi->hasName()) {
          continue;
        }
        std::string Name = Phi->getName().str();
        if (!isIdentifierName(Name) ||
            nameIsTaken(Name, ParameterTypes, ArgumentNames, StorageSlots) ||
            !ReservedNames.insert(Name).second) {
          continue;
        }
        HoistedNames.push_back(Name);
        PhiValueNames.emplace(Phi, std::move(Name));
      }
    }

    // SSA values demoted back to memory by demoteSSA(): the value lives in an
    // i256 alloca and every read is a "<name>.reload" load.  Render the slot as
    // a local so values that crossed a merge point stay expressible.  Every
    // candidate starts addressable; the joint fixed point below drops slots
    // whose stores stay unresolved, propagating to the slots whose stores read
    // them (mutually dependent loop slots survive together).
    std::vector<std::pair<const llvm::Value *, std::string>> Pending;
    for (const llvm::BasicBlock &BB : F) {
      for (const llvm::Instruction &I : BB) {
        const auto *Alloca = llvm::dyn_cast<llvm::AllocaInst>(&I);
        if (Alloca == nullptr || !isDemotedSlotCandidate(*Alloca)) {
          continue;
        }
        std::string Name = demotedSlotLocalName(
            *Alloca, TempCount, ParameterTypes, ArgumentNames, StorageSlots,
            ReservedNames);
        DemotedValues.emplace(Alloca, Name);
        Pending.emplace_back(Alloca, std::move(Name));
      }
    }

    // A call to a helper that returns several words is destructured into locals
    // at the call position ("(t0, t1) = helper(...);"): Solidity cannot project
    // a tuple inside an expression, so the extractvalue uses read the locals.
    // A helper call whose pointer arguments pass through a demoted slot only
    // becomes renderable once the demoted slots are known; collect every such
    // call while all slots are provisionally addressable, but defer its names
    // until the joint fixed point decides which entries survive.
    std::vector<std::pair<const llvm::Value *, std::vector<std::string>>>
        PendingStructReturns;
    for (const llvm::BasicBlock &BB : F) {
      for (const llvm::Instruction &I : BB) {
        const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
        if (Call == nullptr || !isMultiWordStructType(Call->getType()) ||
            !renderedHelperCallExpr(*Call).has_value()) {
          continue;
        }
        bool Destructured = false;
        for (const llvm::User *User : Call->users()) {
          if (llvm::isa<llvm::ExtractValueInst>(User)) {
            Destructured = true;
            break;
          }
        }
        if (!Destructured) {
          continue;
        }
        unsigned Count =
            llvm::cast<llvm::StructType>(Call->getType())->getNumElements();
        std::vector<std::string> Names;
        for (unsigned Index = 0; Index < Count; ++Index) {
          std::string Name;
          do {
            Name = "temp_" + std::to_string(TempCount++);
          } while (nameIsTaken(Name, ParameterTypes, ArgumentNames,
                               StorageSlots) ||
                   !ReservedNames.insert(Name).second);
          Names.push_back(std::move(Name));
        }
        auto &PendingEntry =
            PendingStructReturns.emplace_back(Call, std::move(Names));
        StructReturns.emplace(Call, PendingEntry.second);
      }
    }

    // Start with every slot addressable and every collected struct return
    // present, then shrink both tables jointly to a fixed point.  Dropping a
    // slot taints slots whose stores read it and calls whose arguments pass
    // through it; dropping a struct return can taint a slot whose store reads
    // the call's extractvalue.  Both tables only shrink, so this terminates with
    // the greatest mutually consistent subset.
    bool Changed = true;
    while (Changed) {
      Changed = false;
      for (auto It = DemotedValues.begin(); It != DemotedValues.end();) {
        if (demotedSlotStoresRecovered(*It->first)) {
          ++It;
          continue;
        }
        It = DemotedValues.erase(It);
        Changed = true;
      }
      for (auto It = StructReturns.begin(); It != StructReturns.end();) {
        const auto *Call = llvm::cast<llvm::CallBase>(It->first);
        if (renderedHelperCallExpr(*Call).has_value()) {
          ++It;
          continue;
        }
        It = StructReturns.erase(It);
        Changed = true;
      }
    }
    for (const auto &Entry : PendingStructReturns) {
      if (StructReturns.count(Entry.first) == 0) {
        continue;
      }
      for (const std::string &Name : Entry.second) {
        HoistedNames.push_back(Name);
      }
    }
    for (const auto &Entry : Pending) {
      if (DemotedValues.count(Entry.first) != 0) {
        HoistedNames.push_back(Entry.second);
      }
    }
  }
  std::unordered_map<const llvm::Value *, ExprPtr> ValueExprCache;
  ActiveValueExprCacheScope CacheScope(&ValueExprCache);
  std::vector<Payload> Payloads;
  // Every payload a block produces for one instruction inherits that
  // instruction's structural key, including the statements that take one of the
  // "continue" paths below: the destructor runs on all of them, so the tagging
  // does not have to be repeated at each addPayload() call site.
  class InstructionPayloadKeys {
  public:
    InstructionPayloadKeys(std::vector<PayloadRef> &Out,
                           std::map<std::size_t, std::size_t> &Keys,
                           structuring::StructuralKeyCache &Cache,
                           const llvm::Value *V)
        : Out(Out), Keys(Keys), Cache(Cache), V(V), Start(Out.size()) {}

    ~InstructionPayloadKeys() {
      if (V == nullptr) {
        return;
      }
      for (std::size_t I = Start; I < Out.size(); ++I) {
        Keys.emplace(Out[I].Id, Cache.key(V));
      }
    }

  private:
    std::vector<PayloadRef> &Out;
    std::map<std::size_t, std::size_t> &Keys;
    structuring::StructuralKeyCache &Cache;
    const llvm::Value *V;
    std::size_t Start;
  };

  class SolidityPayloadProvider : public LLVMFunctionCFGBuilder::PayloadProvider {
  public:
    SolidityPayloadProvider(std::vector<Payload> &Payloads,
                            const llvm::BasicBlock &EntryBlock,
                            const std::vector<std::string> &HoistedNames,
                            const MaterializedValueMap &MaterializedValues,
                            const PhiValueNameMap &PhiValueNames,
                            const StructReturnValueMap &StructReturns)
        : Payloads(Payloads), EntryBlock(EntryBlock),
          HoistedNames(HoistedNames), MaterializedValues(MaterializedValues),
          PhiValueNames(PhiValueNames), StructReturns(StructReturns) {}

    void collectStatements(const llvm::BasicBlock &BB,
                           std::vector<PayloadRef> &Out) override {
      // Cached values are declared at the top of the function (see readBody)
      // so their scope covers every later block and dephication copy.
      if (&BB == &EntryBlock) {
        for (const std::string &Name : HoistedNames) {
          Out.push_back(addPayload(
              Payloads,
              makeStmt(VariableDeclarationStatement{
                  std::vector<std::optional<VariableDeclaration>>{
                      VariableDeclaration{TypeRef{"uint256"}, "", Name}},
                  nullptr})));
        }
      }
      for (const llvm::Instruction &I : BB) {
        InstructionPayloadKeys PayloadKeysScope(Out, PayloadKeys, StructKeys, &I);
        // A multi-word helper call is destructured where it is evaluated; the
        // extractvalue uses below read the locals it assigned.
        if (const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&I)) {
          // A write into a demoted SSA slot is an ordinary assignment to the
          // local that slot was rendered as.  Every other store is left to the
          // dedicated matchers (return buffers, ABI decode, escapes).
          if (const std::string *Slot =
                  demotedSlotName(Store->getPointerOperand())) {
            if (llvm::isa<llvm::UndefValue, llvm::PoisonValue>(
                    Store->getValueOperand())) {
              continue;
            }
            ExprPtr Value;
            if (Store->getValueOperand()->getType()->isPointerTy()) {
              auto Addr = allocPointerAddressExpr(Store->getValueOperand());
              Value = Addr ? std::move(*Addr)
                           : makeExpr(UnresolvedValueExpr{"ptr"});
            } else {
              Value = wordOperandExpr(valueExpr(*Store->getValueOperand()),
                                      *Store->getValueOperand());
            }
            Out.push_back(addPayload(
                Payloads,
                makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
                    makeExpr(IdentifierExpr{*Slot}), "=", std::move(Value)})})));
          }
          continue;
        }
        if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I)) {
          auto StructIt = StructReturns.find(Call);
          if (StructIt != StructReturns.end()) {
            if (std::optional<ExprPtr> CallExpr =
                    renderedHelperCallExpr(*Call)) {
              std::vector<ExprPtr> Targets;
              Targets.reserve(StructIt->second.size());
              for (const std::string &Name : StructIt->second) {
                Targets.push_back(makeExpr(IdentifierExpr{Name}));
              }
              Out.push_back(addPayload(
                  Payloads,
                  makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
                      makeExpr(TupleExpr{std::move(Targets)}), "=",
                      std::move(*CallExpr)})})));
              continue;
            }
          }
        }
        // A cached helper call is assigned to its local at the definition
        // position; the call is not repeated at its use sites.  The
        // initializer must be the call itself: valueExpr() would return the
        // local that is being assigned.
        if (auto It = MaterializedValues.find(&I);
            It != MaterializedValues.end()) {
          ExprPtr Initializer;
          bool RenderedHelper = false;
          if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I)) {
            if (std::optional<ExprPtr> CallExpr = renderedHelperCallExpr(*Call)) {
              Initializer = std::move(*CallExpr);
              RenderedHelper = true;
            }
          }
          if (!RenderedHelper) {
            SkipMaterializedValueScope SkipScope(&I);
            Initializer = wordOperandExpr(valueExpr(I), I);
          }
          Out.push_back(addPayload(
              Payloads,
              makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
                  makeExpr(IdentifierExpr{It->second}), "=",
                  std::move(Initializer)})})));
          continue;
        }
        if (const auto *Ret = llvm::dyn_cast<llvm::ReturnInst>(&I)) {
          if (const llvm::Value *Value = Ret->getReturnValue()) {
            if (std::optional<ExprPtr> Tuple = multiWordReturnExpr(*Value)) {
              Out.push_back(addPayload(
                  Payloads, makeStmt(ReturnStatement{std::move(*Tuple)})));
            } else {
              Out.push_back(addPayload(
                  Payloads,
                  makeStmt(ReturnStatement{
                      wordReturnExpr(valueExpr(*Value, "ret"), *Value)})));
            }
          }
          continue;
        }
        if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I)) {
          if (std::optional<Statement> Destroy = formatSelfDestruct(*Call)) {
            Out.push_back(addPayload(Payloads, std::move(*Destroy)));
            continue;
          }
          if (std::optional<Statement> Store = formatStorageStore(*Call)) {
            Out.push_back(addPayload(Payloads, std::move(*Store)));
            continue;
          }
          if (std::optional<Statement> Store =
                  formatStorageStoreEscape(*Call)) {
            Out.push_back(addPayload(Payloads, std::move(*Store)));
            continue;
          }
          // A CALL whose success flag nobody reads still has side effects; emit
          // it as a statement instead of dropping the call.
          if (std::optional<ExprPtr> CallEscape = evmCallEscapeExpr(*Call);
              CallEscape.has_value() && Call->use_empty()) {
            Out.push_back(addPayload(
                Payloads, makeStmt(ExpressionStatement{std::move(*CallEscape)})));
            continue;
          }
          if (std::optional<ExprPtr> BuiltinEscape = evmBuiltinEscapeExpr(*Call);
              BuiltinEscape.has_value() && Call->use_empty()) {
            Out.push_back(addPayload(
                Payloads,
                makeStmt(ExpressionStatement{std::move(*BuiltinEscape)})));
            continue;
          }
          if (std::optional<Statement> Return =
                  formatMultiWordReturn(*Call)) {
            Out.push_back(addPayload(Payloads, std::move(*Return)));
            continue;
          }
          if (std::optional<Statement> Return =
                  formatSingleWordReturn(*Call)) {
            Out.push_back(addPayload(Payloads, std::move(*Return)));
            continue;
          }
          // Side-effect-only helper calls (void result, or a result nobody
          // reads) still have to be emitted as a statement.
          if (std::optional<ExprPtr> HelperCall = renderedHelperCallExpr(*Call);
              HelperCall.has_value() &&
              (Call->getType()->isVoidTy() || Call->use_empty())) {
            Out.push_back(addPayload(
                Payloads, makeStmt(ExpressionStatement{std::move(*HelperCall)})));
            continue;
          }
        }
        if (std::optional<std::string> Kind =
                BodyBuilder::getStringMetadata(I, "notdec.solidity.revert")) {
          Out.push_back(addPayload(
              Payloads, BodyBuilder::formatRevertStatement(I, *Kind)));
          continue;
        }
        if (std::optional<std::string> Kind =
                BodyBuilder::getStringMetadata(I, "notdec.solidity.event")) {
          Out.push_back(addPayload(
              Payloads, BodyBuilder::formatEventStatement(I, *Kind)));
        }
      }
    }

    PayloadRef getCondition(const llvm::Value &V,
                            llvm::StringRef FallbackName) override {
      if (ExprPtr Condition = valueExpr(V)) {
        if (!containsUnresolvedValue(Condition) &&
            !containsBareDynamicValue(Condition)) {
          PayloadRef Ref = addPayload(Payloads, Expression{*Condition});
          PayloadKeys.emplace(Ref.Id, StructKeys.key(&V));
          return Ref;
        }
        if (std::getenv("NOTDEC_COND_DEBUG") != nullptr) {
          std::vector<std::string> Texts;
          collectUnresolvedTexts(Condition, Texts);
          llvm::errs() << "[condition-todo] " << llvmValueDebugName(V, FallbackName)
                       << " <-";
          for (const std::string &Text : Texts) {
            llvm::errs() << " " << Text;
          }
          llvm::errs() << "\n";
        }
      }
      PayloadRef Ref = addPayload(
          Payloads,
          Expression{TodoConditionExpr{llvmValueDebugName(V, FallbackName)}});
      PayloadKeys.emplace(Ref.Id, StructKeys.key(&V));
      return Ref;
    }

    PayloadRef getSwitchCase(const llvm::ConstantInt &V) override {
      llvm::SmallString<32> Text;
      V.getValue().toString(Text, 10, /*isSigned=*/false);
      PayloadRef Ref =
          addPayload(Payloads, Expression{LiteralExpr{Text.str().str(), ""}});
      PayloadKeys.emplace(Ref.Id, StructKeys.key(&V));
      return Ref;
    }

    PayloadRef getPhiAssignment(const llvm::PHINode &Phi,
                                const llvm::Value &IncomingValue,
                                llvm::StringRef PhiName,
                                llvm::StringRef IncomingName) override {
      (void)IncomingValue;
      // The target is the phi's declared dephication variable when one was
      // reserved; otherwise keep the raw SSA name exactly as before.
      auto Target = PhiValueNames.find(&Phi);
      std::string TargetName =
          Target == PhiValueNames.end() ? PhiName.str() : Target->second;
      return addPayload(
          Payloads,
          makeStmt(ExpressionStatement{
              makeExpr(AssignmentExpr{
                  makeExpr(IdentifierExpr{TargetName}), "=",
                  makeExpr(IdentifierExpr{IncomingName.str()})})}));
    }

  private:
    std::vector<Payload> &Payloads;
    const llvm::BasicBlock &EntryBlock;
    const std::vector<std::string> &HoistedNames;
    const MaterializedValueMap &MaterializedValues;
    const PhiValueNameMap &PhiValueNames;
    const StructReturnValueMap &StructReturns;
    // Structural keys for the payloads this function rendered, handed to the
    // CFG so the deoptimization passes can match copies by structure.
    structuring::StructuralKeyCache StructKeys;
    std::map<std::size_t, std::size_t> PayloadKeys;
  };

  SolidityPayloadProvider Provider(Payloads, F.getEntryBlock(), HoistedNames,
                                   MaterializedValues, PhiValueNames,
                                   StructReturns);
  StructuredCFG Cfg = LLVMFunctionCFGBuilder::build(F, Provider);
  std::map<VVarId, std::string> DephicationVVarNames;
  for (const structuring::DephicationVVar &VVar : Cfg.dephicationVVars()) {
    DephicationVVarNames.emplace(VVar.Id, VVar.Name);
  }

  Cfg.setPayloadMaterializeHook(
      [&Payloads, &DephicationVVarNames](const PayloadMaterializeContext &Context,
                  PayloadMaterializeKind, PayloadRef Payload,
                  std::size_t) -> std::optional<PayloadRef> {
        if (!Payload.isValid()) {
          return Payload;
        }
        std::vector<std::pair<std::string, std::string>> Copies;
        for (const auto &Copy : Context.DephicationVVarCopies) {
          auto SourceIt = DephicationVVarNames.find(Copy.first);
          if (SourceIt == DephicationVVarNames.end()) {
            continue;
          }
          Copies.push_back(
              {SourceIt->second, copiedVVarName(SourceIt->second, Copy.second)});
        }
        Payloads.push_back(
            BodyBuilder::rewriteCopiedDephicationVVars(Payloads[Payload.Id],
                                                       Copies));
        return PayloadRef{Payloads.size() - 1};
      },
      /*SupportsPredecessorRewrite=*/true,
      /*SupportsGroupedPredecessorRewrite=*/true);

  // A region simplifier may copy a payload (exit duplication).  Copying a
  // recovery gap would duplicate its TODO text, and the compile ratchet counts
  // TODO occurrences, so the predicates that already decide whether a payload
  // is a gap are handed to the CFG.
  Cfg.setPayloadTodoHook([&Payloads](PayloadRef Ref) -> bool {
    if (!Ref.isValid() || Ref.Id >= Payloads.size()) {
      return false;
    }
    const BodyBuilder::Payload &Payload = Payloads[Ref.Id];
    return std::visit(
        [](const auto &Node) -> bool {
          using T = std::decay_t<decltype(Node)>;
          if constexpr (std::is_same_v<T, Expression>) {
            return expressionContainsUnresolvedValue(Node);
          } else {
            // A statement payload is a Statement wrapper; the event renderer
            // keeps its recovery TODO in a field of the inner EmitStatement,
            // which the shared predicate does not look at.
            const auto *Emit = std::get_if<EmitStatement>(&Node.Node);
            if (Emit != nullptr && !Emit->Comment.empty()) {
              return true;
            }
            return payloadStatementHasRecoveryGap(Node);
          }
        },
        Payload);
  });

  // Diagnostic A/B hook (default preserves the registered default): the
  // Solidity render path otherwise hard-codes the structurer, so --algo cannot
  // select it.  NOTDEC_STRUCTURER=structured-phoenix|structured-goto|sailr.
  std::string_view StructurerName = structuring::DefaultStructurerName;
  if (const char *EnvStructurer = std::getenv("NOTDEC_STRUCTURER");
      EnvStructurer != nullptr && EnvStructurer[0] != '\0') {
    StructurerName = EnvStructurer;
  }
  if (const char *StructDebug = std::getenv("NOTDEC_STRUCT_DEBUG");
      StructDebug != nullptr && StructDebug[0] != '\0' &&
      std::string(StructDebug) != "0") {
    llvm::errs() << "[struct-fn] " << F.getName() << "\n";
  }
  std::unique_ptr<structuring::Structurer> Structurer =
      structuring::createStructurer(StructurerName);
  StructuredTree Tree = Structurer->structure(Cfg);
  structuring::runRegionSimplifiers(Cfg, Tree, Tree.root());
  if (const char *StructDebug = std::getenv("NOTDEC_STRUCT_DEBUG");
      StructDebug != nullptr && StructDebug[0] != '\0' &&
      std::string(StructDebug) != "0") {
    llvm::errs() << "[struct-tree] " << F.getName() << "\n";
    dumpStructuredTree(Tree, Tree.root(), 0);
  }
  Block Result = renderStructuredBody(Tree, Payloads);

  if (Payloads.empty()) {
    return Result;
  }
  if (!Result.Statements.empty() &&
      !isTerminalStatement(Result.Statements.back())) {
    BodyCompletion Completion =
        analyzeBodyCompletion(Cfg, Tree, Tree.root());
    if (Completion.HasGoto || !Completion.ReachesExit) {
      Result.Statements.push_back(
          commentStmt("// TODO: recover remaining body"));
    }
  }
  return Result;
}

bool BodyBuilder::blockIsFullyRecovered(const Block &Body) {
  return !payloadBlockHasRecoveryGap(Body);
}

BodyBuilder::Payload BodyBuilder::rewriteCopiedDephicationVVars(
    const Payload &Payload,
    const std::vector<std::pair<std::string, std::string>> &Copies) {
  return replaceIdentifiers(Payload, Copies);
}

Block
BodyBuilder::renderStructuredBody(const structuring::StructuredTree &Tree,
                                  const std::vector<Payload> &Payloads) {
  Block Result;
  if (Tree.root() != InvalidNodeId) {
    renderStructuredNode(Tree, Payloads, Tree.root(), Result);
  }

  if (Result.Statements.empty()) {
    Result.Statements.push_back(commentStmt("/* TODO: recover body */"));
  }
  return Result;
}

std::optional<std::string>
BodyBuilder::getStringMetadata(const llvm::Instruction &I,
                               llvm::StringRef Kind) {
  const llvm::MDNode *Node = I.getMetadata(Kind);
  if (Node == nullptr || Node->getNumOperands() != 1) {
    return std::nullopt;
  }
  const auto *Value = llvm::dyn_cast<llvm::MDString>(Node->getOperand(0));
  if (Value == nullptr) {
    return std::nullopt;
  }
  return Value->getString().str();
}

void BodyBuilder::clearUsedIntrinsics() { ActiveIntrinsicUses.clear(); }

const std::set<std::string> &BodyBuilder::usedIntrinsics() {
  return ActiveIntrinsicUses;
}

namespace {

std::string resolveEventSignaturesPath() {
  if (const char *EnvPath = std::getenv("NOTDEC_EVENT_SIGNATURES");
      EnvPath != nullptr) {
    std::string Value(EnvPath);
    std::size_t Begin = 0;
    while (Begin < Value.size() &&
           std::isspace(static_cast<unsigned char>(Value[Begin]))) {
      ++Begin;
    }
    std::size_t End = Value.size();
    while (End > Begin &&
           std::isspace(static_cast<unsigned char>(Value[End - 1]))) {
      --End;
    }
    std::string Trimmed = Value.substr(Begin, End - Begin);
    if (!Trimmed.empty()) {
      std::string Lower;
      Lower.reserve(Trimmed.size());
      for (unsigned char C : Trimmed) {
        Lower.push_back(static_cast<char>(std::tolower(C)));
      }
      if (Lower == "0" || Lower == "off" || Lower == "false" ||
          Lower == "none") {
        return std::string();
      }
      return Trimmed;
    }
  }
  std::string ExePath = llvm::sys::fs::getMainExecutable(
      nullptr, reinterpret_cast<void *>(&resolveEventSignaturesPath));
  if (ExePath.empty()) {
    return std::string();
  }
  llvm::StringRef ExeDir = llvm::sys::path::parent_path(ExePath);
  llvm::SmallString<256> Candidate(ExeDir);
  llvm::sys::path::append(Candidate, "EventSignature.facts");
  if (llvm::sys::fs::is_regular_file(Candidate)) {
    return std::string(Candidate.str());
  }
  llvm::SmallString<256> ShareCandidate(ExeDir);
  llvm::sys::path::append(ShareCandidate, "..", "share", "notdec",
                          "EventSignature.facts");
  if (llvm::sys::fs::is_regular_file(ShareCandidate)) {
    return std::string(ShareCandidate.str());
  }
  return std::string();
}

} // namespace

std::optional<BodyBuilder::KnownEventSpec>
BodyBuilder::lookupKnownEvent(const llvm::Instruction &I) {
  const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
  if (Call == nullptr || !Call->getCalledFunction() ||
      !Call->getCalledFunction()->getName().starts_with("evm_log") ||
      Call->getCalledFunction()->getName().size() != 8 ||
      Call->arg_size() < 4) {
    return std::nullopt;
  }
  const auto *Topic0 =
      llvm::dyn_cast<llvm::ConstantInt>(Call->getArgOperand(3));
  if (Topic0 == nullptr) {
    return std::nullopt;
  }
  std::optional<unsigned> ConstDataWords;
  if (const auto *LenCI =
          llvm::dyn_cast<llvm::ConstantInt>(Call->getArgOperand(2))) {
    if (LenCI->getValue().ugt(512)) {
      return std::nullopt;
    }
    std::uint64_t Len = LenCI->getZExtValue();
    if (Len % 32 != 0) {
      return std::nullopt;
    }
    ConstDataWords = static_cast<unsigned>(Len / 32);
  }
  unsigned IndexedCount = Call->arg_size() - 4;

  llvm::SmallString<64> Hex;
  Topic0->getValue().toString(Hex, 16, /*isSigned=*/false);
  std::string TopicHex(Hex.size() < 64 ? 64 - Hex.size() : 0, '0');
  for (char C : Hex) {
    TopicHex.push_back(static_cast<char>(std::toupper(static_cast<unsigned char>(C))));
  }

  struct Entry {
    const char *TopicHex;
    unsigned IndexedCount;
    unsigned DataWords;
    const char *Name;
    std::initializer_list<KnownEventParam> Params;
  };
  static const Entry kKnownEvents[] = {
      {"DDF252AD1BE2C89B69C2B068FC378DAA952BA7F163C4A11628F55A4DF523B3EF", 2, 1,
       "Transfer",
       {{"address", "from", true}, {"address", "to", true}, {"uint256", "value", false}}},
      {"DDF252AD1BE2C89B69C2B068FC378DAA952BA7F163C4A11628F55A4DF523B3EF", 3, 0,
       "Transfer",
       {{"address", "from", true}, {"address", "to", true}, {"uint256", "tokenId", true}}},
      {"8C5BE1E5EBEC7D5BD14F71427D1E84F3DD0314C0F7B2291E5B200AC8C7C3B925", 2, 1,
       "Approval",
       {{"address", "owner", true}, {"address", "spender", true}, {"uint256", "value", false}}},
      {"8C5BE1E5EBEC7D5BD14F71427D1E84F3DD0314C0F7B2291E5B200AC8C7C3B925", 3, 0,
       "Approval",
       {{"address", "owner", true}, {"address", "approved", true}, {"uint256", "tokenId", true}}},
      {"17307EAB39AB6107E8899845AD3D59BD9653F200F220920489CA2B5937696C31", 2, 1,
       "ApprovalForAll",
       {{"address", "owner", true}, {"address", "operator", true}, {"bool", "approved", false}}},
      {"8BE0079C531659141344CD1FD0A4F28419497F9722A3DAAFE3B4186F6B6457E0", 2, 0,
       "OwnershipTransferred",
       {{"address", "previousOwner", true}, {"address", "newOwner", true}}},
      {"38D16B8CAC22D99FC7C124B9CD0DE2D3FA1FAEF420BFE791D8C362D765E22700", 2, 0,
       "OwnershipTransferStarted",
       {{"address", "previousOwner", true}, {"address", "newOwner", true}}},
      {"C7F505B2F371AE2175EE4913F4499E1F2633A7B5936321EED1CDAEB6115181D2", 0, 1,
       "Initialized",
       {{"uint64", "version", false}}},
      {"7F26B83FF96E1F2B6A682F133852F6798A09C465DA95921460CEFB3847402498", 0, 1,
       "Initialized",
       {{"uint8", "version", false}}},
      {"BC7CD75A20EE27FD9ADEBAB32041F755214DBC6BFFA90CC0225B39DA2E5C2D3B", 1, 0,
       "Upgraded",
       {{"address", "implementation", true}}},
      {"1CF3B03A6CF19FA2BABA4DF148E9DCABEDEA7F8A5C07840E207E5C089BE95D3E", 1, 0,
       "BeaconUpgraded",
       {{"address", "beacon", true}}},
      {"7E644D79422F17C01E4894B5F4F588D331EBFA28653D42AE832DC59E38C9798F", 0, 2,
       "AdminChanged",
       {{"address", "previousAdmin", false}, {"address", "newAdmin", false}}},
      {"62E78CEA01BEE320CD4E420270B5EA74000D11B0C9F74754EBDBFC544B05A258", 0, 1,
       "Paused",
       {{"address", "account", false}}},
      {"5DB9EE0A495BF2E6FF9C91A7834C1BA4FDD244A5E8AA4E537BD38AEAE4B073AA", 0, 1,
       "Unpaused",
       {{"address", "account", false}}},
      {"2F8788117E7EFF1D82E926EC794901D17C78024A50270940304540A733656F0D", 3, 0,
       "RoleGranted",
       {{"bytes32", "role", true}, {"address", "account", true}, {"address", "sender", true}}},
      {"F6391F5C32D9C69D2A47EA670B442974B53935D1EDC7FD64EB21E047A839171B", 3, 0,
       "RoleRevoked",
       {{"bytes32", "role", true}, {"address", "account", true}, {"address", "sender", true}}},
      {"BD79B86FFE0AB8E8776151514217CD7CACD52C909F66475C3AF44E129F0B00FF", 3, 0,
       "RoleAdminChanged",
       {{"bytes32", "role", true}, {"bytes32", "previousAdminRole", true}, {"bytes32", "newAdminRole", true}}},
      {"C3D58168C5AE7397731D063D5BBF3D657854427343F4C083240F7AACAA2D0F62", 3, 2,
       "TransferSingle",
       {{"address", "operator", true}, {"address", "from", true}, {"address", "to", true}, {"uint256", "id", false}, {"uint256", "value", false}}},
      {"9D8F7706EA1113D1A167B526ECA956215946DD36CC7DF39EB16180222D8B5DF7", 1, 1,
       "ExcludeFromFees",
       {{"address", "account", true}, {"bool", "isExcluded", false}}},
      {"17BBFB9A6069321B6DED73BD96327C9E6B7212A5CD51FF219CD61370ACAFB561", 0, 3,
       "SwapAndLiquify",
       {{"uint256", "tokensSwapped", false}, {"uint256", "ethReceived", false}, {"uint256", "tokensIntoLiqudity", false}}},
      {"E1FFFCC4923D04B559F4D29A8BFC6CDA04EB5B0D3C460751C2402C5C5CC9109C", 1, 1,
       "Deposit",
       {{"address", "dst", true}, {"uint256", "wad", false}}},
      {"7FCF532C15F0A6DB0BD6D0E038BEA71D30D808C7D98CB3BF7268A95BF5081B65", 1, 1,
       "Withdrawal",
       {{"address", "src", true}, {"uint256", "wad", false}}},
      {"FFA9187BF1F18BF477BD0EA1BCBB64E93B6A98132473929EDFCE215CD9B16FAB", 2, 0,
       "SetAutomatedMarketMakerPair",
       {{"address", "pair", true}, {"bool", "value", true}}},
      {"53726DFCAF90650AA7EB35524F4D3220F07413C8D6CB404CC8C18BF5591BC159", 0, 1,
       "SwapAndLiquifyEnabledUpdated",
       {{"bool", "enabled", false}}},
      {"D78AD95FA46C994B6551D0DA85FC275FE613CE37657FB8D5E3D130840159D822", 2, 4,
       "Swap",
       {{"address", "sender", true}, {"uint256", "amount0In", false}, {"uint256", "amount1In", false}, {"uint256", "amount0Out", false}, {"uint256", "amount1Out", false}, {"address", "to", true}}},
      {"1C411E9A96E071241C2F21F7726B17AE89E3CAB4C78BE50E062B03A9FFFBBAD1", 0, 2,
       "Sync",
       {{"uint112", "reserve0", false}, {"uint112", "reserve1", false}}},
      {"4C209B5FC8AD50758F13E2E1088BA56A560DFF690A1C6FEF26394F4C03821C4F", 1, 2,
       "Mint",
       {{"address", "sender", true}, {"uint256", "amount0", false}, {"uint256", "amount1", false}}},
      {"DCCD412F0B1252819CB1FD330B93224CA42612892BB3F4F789976E6D81936496", 2, 2,
       "Burn",
       {{"address", "sender", true}, {"uint256", "amount0", false}, {"uint256", "amount1", false}, {"address", "to", true}}},
      {"0D3648BD0F6BA80134A33BA9275AC585D9D315F0AD8355CDDEFDE31AFA28D0E9", 2, 2,
       "PairCreated",
       {{"address", "token0", true}, {"address", "token1", true}, {"address", "pair", false}, {"uint256", "index", false}}},
      {"3134E8A2E6D97E929A7E54011EA5485D7D196DD5F0BA4D4EF95803E8E3FC257F", 3, 0,
       "DelegateChanged",
       {{"address", "delegator", true}, {"address", "fromDelegate", true}, {"address", "toDelegate", true}}},
      {"DEC2BACDD2F05B59DE34DA9B523DFF8BE42E5E38E818C82FDB0BAE774387A724", 1, 2,
       "DelegateVotesChanged",
       {{"address", "delegate", true}, {"uint256", "previousBalance", false}, {"uint256", "newBalance", false}}},
      {"F39E6E1EB0EDCF53C221607B54B00CD28F3196FED0A24994DC308B8F611B682D", 1, 0,
       "OwnerAddition",
       {{"address", "owner", true}}},
      {"8001553A916EF2F495D26A907CC54D96ED840D7BDA71E73194BF5A9DF7A76B90", 1, 0,
       "OwnerRemoval",
       {{"address", "owner", true}}},
      {"4A504A94899432A9846E1AA406DCEB1BCFD538BB839071D49D1E5E23F5BE30EF", 2, 0,
       "Confirmation",
       {{"address", "sender", true}, {"uint256", "transactionId", true}}},
      {"F6A317157440607F36269043EB55F1287A5A19BA2216AFEAB88CD46CBCFB88E9", 2, 0,
       "Revocation",
       {{"address", "sender", true}, {"uint256", "transactionId", true}}},
      {"C0BA8FE4B176C1714197D43B9CC6BCF797A4A7461C5FE8D0EF6E184AE7601E51", 1, 0,
       "Submission",
       {{"uint256", "transactionId", true}}},
      {"33E13ECB54C3076D8E8BB8C2881800A4D972B792045FFAE98FDF46DF365FED75", 1, 0,
       "Execution",
       {{"uint256", "transactionId", true}}},
      {"526441BB6C1ABA3C9A4A6CA1D6545DA9C2333C8C48343EF398EB858D72B79236", 1, 0,
       "ExecutionFailure",
       {{"uint256", "transactionId", true}}},
      {"A3F1EE9126A074D9326C682F561767F710E927FAA811F7A99829D49DC421797A", 0, 1,
       "RequirementChange",
       {{"uint256", "required", false}}},
      {"95BA64C95D85E67AC83A0476C4A62AC2CF8AB2D0407545B8C9D79C3EEFA62829", 3, 0,
       "LogForbid",
       {{"bytes32", "src", true}, {"bytes32", "dst", true}, {"bytes32", "sig", true}}},
      {"6F50375045128971C5469D343039BA7B8E30A5B190453737B28BDA6F7A306771", 3, 0,
       "LogPermit",
       {{"bytes32", "src", true}, {"bytes32", "dst", true}, {"bytes32", "sig", true}}},
      {"04DBA622D284ED0014EE4B9A6A68386BE1A4C08A4913AE272DE89199CC686163", 0, 1,
       "OwnershipTransferred",
       {{"address", "newOwner", false}}},
      {"DCBC1C05240F31FF3AD067EF1EE35CE4997762752E3A095284754544F4C709D7", 2, 2,
       "Deposit",
       {{"address", "sender", true}, {"address", "owner", true}, {"uint256", "assets", false}, {"uint256", "shares", false}}},
      {"FBDE797D201C681B91056529119E0B02407C7BB96A4A2C75C01FC9667232C8DB", 3, 2,
       "Withdraw",
       {{"address", "sender", true}, {"address", "receiver", true}, {"address", "owner", true}, {"uint256", "assets", false}, {"uint256", "shares", false}}},
      {"F8E1A15ABA9398E019F0B49DF1A4FDE98EE17AE345CB5F6B5E2C27F5033E8CE7", 0, 1,
       "MetadataUpdate",
       {{"uint256", "_tokenId", false}}},
      {"6BD5C950A8D8DF17F772F5AF37CB3655737899CBF903264B9795592DA439661C", 0, 2,
       "BatchMetadataUpdate",
       {{"uint256", "_fromTokenId", false}, {"uint256", "_toTokenId", false}}},
      {"9CDCF2F7714CCA3508C7F0110B04A90A80A3A8DD0E35DE99689DB74D28C5383E", 0, 4,
       "Claimed",
       {{"address", "account", false}, {"uint256", "amount0", false}, {"uint256", "amount1", false}, {"uint256", "amount2", false}}},
      {"454C91AE84FCC766DDDA0DCB289F26B3D0176EFEACF4061FC219FA6CA8C3048D", 0, 0,
       "AutoNukeLP",
       {}},
      {"49926BBEBE8474393F434DFA4F78694C0923EFA07D19F2284518BFABD06EB737", 1, 4,
       "Swap",
       {{"address", "sender", true}, {"uint256", "amount0In", false}, {"uint256", "amount1In", false}, {"uint256", "amount0Out", false}, {"uint256", "amount1Out", false}}},
      {"8462566617872A3FBAB94534675218431FF9E204063EE3F4F43D965626A39ABB", 0, 0,
       "ManualNukeLP",
       {}},
      {"EBEDB8B3C678666E7F36970BC8F57ABF6D8FA2E828C0DA91EA5B75BF68ED101A", 1, 1,
       "Stake",
       {{"address", "user", true}, {"uint256", "amount", false}}},
      {"9A5A8A32AFD899E7F95003C6E21C9FAB2D50E11992439D14472229180C60C7AA", 0, 1,
       "RemoveLiquidity",
       {{"uint256", "amount", false}}},
      {"F7EDD1A72D399EB95C56C07C5A26F00A9096735269C96C75CAA8FC4E15BCD5D2", 0, 1,
       "SwapAndLiquifyAmountUpdated",
       {{"uint256", "amount", false}}},
      {"5A272403B402D892977DF56625F4164CCAF70CA3863991C43ECFE76A6905B0A1", 0, 1,
       "SetAdmin",
       {{"address", "admin", false}}},
      {"55678E47D0A699D3AB99B0184C4FF14F2246BA80522DEB921AA0C8823578C44A", 0, 1,
       "CaughtEarlyBuyer",
       {{"address", "sniper", false}}},
      {"D7F28048575EEAD8851D024EAD087913957DFB4FD1A02B4D1573F5352A5A2BE3", 0, 3,
       "LiquidityAdded",
       {{"uint256", "amount0", false}, {"uint256", "amount1", false}, {"uint256", "liquidity", false}}},
      {"2F658B440C35314F52658EA8A740E05B284CDC84DC9AE01E891F21B8933E7CAD", 0, 1,
       "AuthorityUpdated",
       {{"address", "authority", false}}},
      {"A751787977EEB3902E30E1D19CA00C6AD274A1F622C31A206E32366700B05674", 2, 0,
       "marketingWalletUpdated",
       {{"address", "newWallet", true}, {"address", "oldWallet", true}}},
      {"C052130BC4EF84580DB505783484B067EA8B71B3BCA78A7E12DB7AEA8658F004", 3, 2,
       "RewardsClaimed",
       {{"address", "user", true}, {"address", "reward", true}, {"address", "to", true}, {"address", "claimer", false}, {"uint256", "amount", false}}},
      {"90B8024C4923D3873FF5B9FCB43D0360D4B9217FA41225D07BA379993552E743", 2, 0,
       "devWalletUpdated",
       {{"address", "newWallet", true}, {"address", "oldWallet", true}}},
      {"AC1777479F07F3E7C34DA8402139D54027A6A260CAAAE168BDEE825CA5580DC5", 2, 5,
       "AssetConfigUpdated",
       {{"address", "asset", true}, {"address", "reward", true}, {"uint256", "oldEmission", false}, {"uint256", "newEmission", false}, {"uint256", "oldDistributionEnd", false}, {"uint256", "newDistributionEnd", false}, {"uint256", "assetIndex", false}}},
      {"FAF1B77ED79F6E898C44DD8AB36B330C7B2FD39BCAAB05ED6362480DF8703965", 2, 0,
       "developmentWalletUpdated",
       {{"address", "newWallet", true}, {"address", "oldWallet", true}}},
      {"CA4F2F25D0898EDD99413412FB94012F9E54EC8142F9B093E7720646A95B16A9", 0, 2,
       "NewPendingAdmin",
       {{"address", "oldPendingAdmin", false}, {"address", "newPendingAdmin", false}}},
      {"E945CCEE5D701FC83F9B8AA8CA94EA4219EC1FCBD4F4CAB4F0EA57C5C3E1D815", 0, 2,
       "NewPendingImplementation",
       {{"address", "oldPendingImplementation", false}, {"address", "newPendingImplementation", false}}},
      {"1A1CD5483E52E60B9FF7F3B9D1DB3BBD9E9D21C6324AD3A8C79DBA9B75E62F4D", 2, 0,
       "RewardOracleUpdated",
       {{"address", "reward", true}, {"address", "rewardOracle", true}}},
      {"8CA1D928F1D72493A6B78C4F74AABDE976BC37FFE2570F2A1CE5A8ABD3DDE0AA", 2, 0,
       "TransferStrategyInstalled",
       {{"address", "reward", true}, {"address", "transferStrategy", true}}},
      {"390B1276974B9463E5D66AB10DF69B6F3D7B930EB066A0E66DF327EDD2CC811C", 2, 1,
       "Unstake",
       {{"address", "user", true}, {"address", "token", true}, {"uint256", "amount", false}}},
      {"FBBC329437E8C79F847E170730AD6DD04106B7511CAD70D06D635886D92DE83C", 2, 0,
       "devAddressUpdated",
       {{"address", "newWallet", true}, {"address", "oldWallet", true}}},
      {"A64373A629BC0C09EACF8A9CC2C7B070FA0A8B7E2E9B8AAEE408A3C02EB1676B", 2, 0,
       "marketingAddressUpdated",
       {{"address", "newWallet", true}, {"address", "oldWallet", true}}},
      {"47C33AA230EB5FD181505AA7BEFEADDD9B8A6F983989CEA73A7868448C3A9ED9", 2, 1,
       "tokensRescued",
       {{"address", "token", true}, {"address", "to", true}, {"uint256", "amount", false}}},
      {"45B96FE442630264581B197E84BBADA861235052C5A1AADFFF9EA4E40A969AA0", 0, 3,
       "Failure",
       {{"uint256", "error", false}, {"uint256", "info", false}, {"uint256", "detail", false}}},
      {"947F344D56E1E8C70DC492FB94C4DDDDD490C016AAB685F5E7E47B2E85CB44CF", 0, 1,
       "MaxTxAmountUpdated",
       {{"uint256", "maxTxAmount", false}}},
      {"F9FFABCA9C8276E99321725BCB43FB076A6C66A54B7F21C4E8146D8519B417DC", 0, 2,
       "NewAdmin",
       {{"address", "oldAdmin", false}, {"address", "newAdmin", false}}},
      {"D604DE94D45953F9138079EC1B82D533CB2160C906D1076D1F7ED54BEFBCA97A", 0, 2,
       "NewImplementation",
       {{"address", "oldImplementation", false}, {"address", "newImplementation", false}}},
      {"891AFE029C75C4F8C5855FC3480598BC5A53739344F6AE575BDB7EA2A79F56B3", 3, 2,
       "WithdrawalFinalized",
       {{"address", "l1Token", false}, {"address", "from", true}, {"address", "to", true}, {"uint256", "exitNum", true}, {"uint256", "amount", false}}},
  };
  for (const Entry &E : kKnownEvents) {
    if (E.IndexedCount == IndexedCount &&
        (!ConstDataWords.has_value() || E.DataWords == *ConstDataWords) &&
        TopicHex == E.TopicHex) {
      return KnownEventSpec{
          E.Name, std::vector<KnownEventParam>(E.Params.begin(), E.Params.end()),
          E.DataWords};
    }
  }

  // Optional external event signature DB (Gigahorse EventSignature.facts
  // format: "0x<64hex>\tEventName(type1,type2,...)"). Resolved from
  // NOTDEC_EVENT_SIGNATURES (with explicit OFF semantics) or auto-detected
  // relative to the executable. Cached per resolved path with a mutex.
  if (ConstDataWords.has_value()) {
    struct ExternalEventSignaturesCache {
      std::mutex Mutex;
      std::string Path;
      std::unordered_map<std::string, std::string> Signatures;
    };
    static ExternalEventSignaturesCache Cache;
    std::string ResolvedPath = resolveEventSignaturesPath();
    std::string Sig;
    bool Found = false;
    bool PathMatches = false;
    {
      std::lock_guard<std::mutex> Lock(Cache.Mutex);
      PathMatches = (Cache.Path == ResolvedPath);
      if (PathMatches) {
        auto It = Cache.Signatures.find(TopicHex);
        if (It != Cache.Signatures.end()) {
          Sig = It->second;
          Found = true;
        }
      }
    }
    if (!PathMatches) {
      std::unordered_map<std::string, std::string> Loaded;
      if (!ResolvedPath.empty()) {
        std::ifstream In(ResolvedPath);
        std::string Line;
        while (std::getline(In, Line)) {
          std::size_t Tab = Line.find('\t');
          if (Tab == std::string::npos) {
            continue;
          }
          std::string Key = Line.substr(0, Tab);
          if (Key.size() >= 2 && Key[0] == '0' &&
              (Key[1] == 'x' || Key[1] == 'X')) {
            Key = Key.substr(2);
          }
          if (Key.size() > 64) {
            continue;
          }
          std::string Padded(64 - Key.size(), '0');
          for (char C : Key) {
            Padded.push_back(static_cast<char>(
                std::toupper(static_cast<unsigned char>(C))));
          }
          std::string EntrySig = Line.substr(Tab + 1);
          while (!EntrySig.empty() &&
                 (EntrySig.back() == '\r' || EntrySig.back() == '\n' ||
                  EntrySig.back() == ' ')) {
            EntrySig.pop_back();
          }
          Loaded.emplace(std::move(Padded), std::move(EntrySig));
        }
      }
      std::lock_guard<std::mutex> Lock(Cache.Mutex);
      Cache.Signatures = std::move(Loaded);
      Cache.Path = ResolvedPath;
      auto It = Cache.Signatures.find(TopicHex);
      if (It != Cache.Signatures.end()) {
        Sig = It->second;
        Found = true;
      }
    }
    if (Found) {
      llvm::StringRef SigRef(Sig);
      std::size_t LParen = SigRef.find('(');
      if (LParen != llvm::StringRef::npos && SigRef.ends_with(")")) {
        llvm::StringRef EvName = SigRef.take_front(LParen);
        llvm::StringRef ArgList = SigRef.slice(LParen + 1, SigRef.size() - 1);
        // Require PascalCase identifier to avoid colliding with camelCase functions.
        bool ValidName = !EvName.empty() &&
                         std::isupper(static_cast<unsigned char>(EvName.front())) &&
                         llvm::all_of(EvName, [](char C) {
                           return std::isalnum(static_cast<unsigned char>(C)) ||
                                  C == '_';
                         });
        if (ValidName) {
          llvm::SmallVector<llvm::StringRef, 8> RawTypes;
          if (!ArgList.empty()) {
            ArgList.split(RawTypes, ',');
          }
          auto isFixedScalarAbiType = [](llvm::StringRef T) -> bool {
            if (T == "address" || T == "bool") {
              return true;
            }
            if (T.starts_with("uint") || T.starts_with("int")) {
              llvm::StringRef Suffix =
                  T.starts_with("uint") ? T.drop_front(4) : T.drop_front(3);
              unsigned Bits = 0;
              return !Suffix.empty() && !Suffix.getAsInteger(10, Bits) &&
                     Bits >= 8 && Bits <= 256 && Bits % 8 == 0;
            }
            if (T.starts_with("bytes")) {
              llvm::StringRef Suffix = T.drop_front(5);
              unsigned N = 0;
              return !Suffix.empty() && !Suffix.getAsInteger(10, N) &&
                     N >= 1 && N <= 32;
            }
            return false;
          };
          if (RawTypes.size() == IndexedCount + *ConstDataWords &&
              llvm::all_of(RawTypes, isFixedScalarAbiType)) {
            std::vector<KnownEventParam> Params;
            Params.reserve(RawTypes.size());
            for (std::size_t P = 0; P < RawTypes.size(); ++P) {
              Params.push_back(KnownEventParam{
                  RawTypes[P].str(), "arg" + std::to_string(P),
                  P < IndexedCount});
            }
            return KnownEventSpec{EvName.str(), std::move(Params),
                                  *ConstDataWords};
          }
        }
      }
    }
  }
  return std::nullopt;
}

std::optional<BodyBuilder::KnownCustomErrorSpec>
BodyBuilder::lookupKnownCustomError(const llvm::Instruction &I) {
  if (getStringMetadata(I, "notdec.solidity.revert") !=
      "custom_error_candidate") {
    return std::nullopt;
  }
  std::optional<std::string> Selector =
      getStringMetadata(I, "notdec.solidity_revert.selector");
  if (!Selector.has_value()) {
    return std::nullopt;
  }
  llvm::StringRef Raw(*Selector);
  if (Raw.starts_with("0x") || Raw.starts_with("0X")) {
    Raw = Raw.drop_front(2);
  }
  if (Raw.empty() || Raw.size() > 8) {
    return std::nullopt;
  }
  std::string Normalized(8 - Raw.size(), '0');
  for (char C : Raw) {
    if (!std::isxdigit(static_cast<unsigned char>(C))) {
      return std::nullopt;
    }
    Normalized.push_back(
        static_cast<char>(std::tolower(static_cast<unsigned char>(C))));
  }

  struct Entry {
    const char *Selector;
    const char *Name;
    std::initializer_list<KnownCustomErrorParam> Params;
  };
  static const Entry kKnownCustomErrors[] = {
      {"118cdaa7", "OwnableUnauthorizedAccount",
       {{"address", "account"}}},
      {"1e4fbdf7", "OwnableInvalidOwner", {{"address", "owner"}}},
      {"e450d38c", "ERC20InsufficientBalance",
       {{"address", "sender"}, {"uint256", "balance"}, {"uint256", "needed"}}},
      {"96c6fd1e", "ERC20InvalidSender", {{"address", "sender"}}},
      {"ec442f05", "ERC20InvalidReceiver", {{"address", "receiver"}}},
      {"fb8f41b2", "ERC20InsufficientAllowance",
       {{"address", "spender"}, {"uint256", "allowance"}, {"uint256", "needed"}}},
      {"e602df05", "ERC20InvalidApprover", {{"address", "approver"}}},
      {"94280d62", "ERC20InvalidSpender", {{"address", "spender"}}},
      {"89c62b64", "ERC721InvalidOwner", {{"address", "owner"}}},
      {"7e273289", "ERC721NonexistentToken", {{"uint256", "tokenId"}}},
      {"64283d7b", "ERC721IncorrectOwner",
       {{"address", "sender"}, {"uint256", "tokenId"}, {"address", "owner"}}},
      {"73c6ac6e", "ERC721InvalidSender", {{"address", "sender"}}},
      {"64a0ae92", "ERC721InvalidReceiver", {{"address", "receiver"}}},
      {"177e802f", "ERC721InsufficientApproval",
       {{"address", "operator"}, {"uint256", "tokenId"}}},
      {"a9fbf51f", "ERC721InvalidApprover", {{"address", "approver"}}},
      {"5b08ba18", "ERC721InvalidOperator", {{"address", "operator"}}},
      {"9996b315", "AddressEmptyCode", {{"address", "target"}}},
      {"cd786059", "AddressInsufficientBalance", {{"address", "account"}}},
      {"1425ea42", "FailedInnerCall", {}},
      {"5274afe7", "SafeERC20FailedOperation", {{"address", "token"}}},
      {"f92ee8a9", "InvalidInitialization", {}},
      {"d7e6bcf8", "NotInitializing", {}},
      {"e07c8dba", "UUPSUnauthorizedCallContext", {}},
      {"aa1d49a4", "UUPSUnsupportedProxiableUUID", {{"bytes32", "slot"}}},
      {"4c9c8ce3", "ERC1967InvalidImplementation",
       {{"address", "implementation"}}},
      {"b398979f", "ERC1967NonPayable", {}},
      {"e2517d3f", "AccessControlUnauthorizedAccount",
       {{"address", "account"}, {"bytes32", "neededRole"}}},
      {"6697b232", "AccessControlBadConfirmation", {}},
      {"d93c0665", "EnforcedPause", {}},
      {"8dfc202b", "ExpectedPause", {}},
      {"3ee5aeb5", "ReentrancyGuardReentrantCall", {}},
      {"f645eedf", "ECDSAInvalidSignature", {}},
      {"fce698f7", "ECDSAInvalidSignatureLength", {{"uint256", "length"}}},
      {"d78bce0c", "ECDSAInvalidSignatureS", {{"bytes32", "s"}}},
      {"09bde339", "InvalidProof", {}},
      {"1f2a2005", "ZeroAmount", {}},
      {"62791302", "ERC2612ExpiredSignature", {{"uint256", "deadline"}}},
      {"4b800e46", "ERC2612InvalidSigner",
       {{"address", "signer"}, {"address", "owner"}}},
      {"b3512b0c", "InvalidShortString", {}},
  };
  const Entry *Matched = nullptr;
  for (const Entry &E : kKnownCustomErrors) {
    if (Normalized == E.Selector) {
      Matched = &E;
      break;
    }
  }
  if (Matched == nullptr) {
    return std::nullopt;
  }
  KnownCustomErrorSpec Spec{
      Matched->Name,
      std::vector<KnownCustomErrorParam>(Matched->Params.begin(),
                                         Matched->Params.end())};

  if (std::optional<std::string> CountStr = getStringMetadata(
          I, "notdec.solidity_revert.custom_error_arg_count")) {
    std::uint64_t Count = 0;
    if (llvm::StringRef(*CountStr).getAsInteger(10, Count) ||
        Count != Spec.Params.size()) {
      return std::nullopt;
    }
  } else if (!Spec.Params.empty()) {
    const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
    if (Call == nullptr || Call->arg_size() < 3) {
      return std::nullopt;
    }
    const llvm::Value *OffsetVal = Call->getArgOperand(1);
    const llvm::Value *Size = Call->getArgOperand(2);
    const std::uint64_t Expected = 4 + 32 * Spec.Params.size();
    bool SizeMatches = false;
    if (const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(Size)) {
      SizeMatches = CI->getValue() == Expected;
    } else if (const auto *Sub = llvm::dyn_cast<llvm::BinaryOperator>(Size);
               Sub != nullptr &&
               Sub->getOpcode() == llvm::Instruction::Sub &&
               Sub->getOperand(1) == OffsetVal) {
      const auto *Add =
          llvm::dyn_cast<llvm::BinaryOperator>(Sub->getOperand(0));
      if (Add != nullptr && Add->getOpcode() == llvm::Instruction::Add) {
        for (unsigned K = 0; K < 2; ++K) {
          if (Add->getOperand(K) == OffsetVal) {
            if (const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(
                    Add->getOperand(1 - K));
                CI != nullptr && CI->getValue() == Expected) {
              SizeMatches = true;
            }
          }
        }
      }
    }
    if (!SizeMatches) {
      return std::nullopt;
    }
  }
  return Spec;
}

std::optional<std::string>
BodyBuilder::getEventName(const llvm::Instruction &I, llvm::StringRef Kind) {
  const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
  if (Call == nullptr || !Call->getCalledFunction() ||
      !Call->getCalledFunction()->getName().starts_with("evm_log") ||
      Call->getCalledFunction()->getName().size() != 8 ||
      Call->arg_size() < 3) {
    return std::nullopt;
  }
  if (Kind.empty()) {
    return std::nullopt;
  }
  if (std::optional<KnownEventSpec> Known = lookupKnownEvent(I)) {
    return std::string(Known->Name);
  }

  std::string Name = ("Event_" + Kind).str();
  if (Call->arg_size() >= 4) {
    const auto *Topic0 =
        llvm::dyn_cast<llvm::ConstantInt>(Call->getArgOperand(3));
    if (Topic0 != nullptr) {
      llvm::SmallString<64> Text;
      Topic0->getValue().toString(Text, 16, /*isSigned=*/false);
      Name = "Event_0x" + Text.str().str();
    }
  }
  return sanitizeIdentifier(Name);
}

std::vector<ExprPtr>
BodyBuilder::getEventTopicArguments(const llvm::Instruction &I) {
  const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
  if (Call == nullptr || !Call->getCalledFunction() ||
      !Call->getCalledFunction()->getName().starts_with("evm_log") ||
      Call->arg_size() <= 4) {
    return {};
  }

  std::vector<ExprPtr> Args;
  for (unsigned Arg = 4; Arg < Call->arg_size(); ++Arg) {
    Args.push_back(valueExpr(*Call->getArgOperand(Arg)));
  }
  return Args;
}

Statement BodyBuilder::formatRevertStatement(const llvm::Instruction &I,
                                             llvm::StringRef Kind) {
  if (Kind == "error_string") {
    if (std::optional<std::string> Literal = getStringMetadata(
            I, "notdec.solidity_revert.error_string_literal")) {
      return makeStmt(RequireStatement{
          makeExpr(LiteralExpr{"false", ""}),
          {makeExpr(LiteralExpr{solidityStringLiteral(*Literal), ""})}});
    }

    auto extractConstWord256 =
        [](const llvm::Value *V) -> std::optional<llvm::APInt> {
      if (const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(V)) {
        return CI->getValue().zextOrTrunc(256);
      }
      const auto *C = llvm::dyn_cast<llvm::CallBase>(V);
      if (C == nullptr || C->getCalledFunction() == nullptr ||
          C->getCalledFunction()->getName() != "evm_shl" ||
          C->arg_size() != 2) {
        return std::nullopt;
      }
      const auto *Amount = llvm::dyn_cast<llvm::ConstantInt>(C->getArgOperand(0));
      const auto *Payload = llvm::dyn_cast<llvm::ConstantInt>(C->getArgOperand(1));
      if (Amount == nullptr || Payload == nullptr ||
          Amount->getValue().getActiveBits() > 8) {
        return std::nullopt;
      }
      const std::uint64_t Shift = Amount->getValue().getZExtValue();
      if (Shift > 255) {
        return std::nullopt;
      }
      return Payload->getValue().zextOrTrunc(256).shl(Shift);
    };

    auto decodeAsciiErrorString =
        [](const std::vector<llvm::APInt> &Words,
           std::uint64_t Len) -> std::optional<std::string> {
      std::string Text;
      Text.reserve(static_cast<std::size_t>(Len));
      for (std::uint64_t Pos = 0; Pos < Len; ++Pos) {
        const unsigned W = static_cast<unsigned>(Pos / 32);
        if (W >= Words.size()) {
          return std::nullopt;
        }
        const unsigned ByteInWord = static_cast<unsigned>(Pos % 32);
        const unsigned char C = static_cast<unsigned char>(
            Words[W].extractBits(8, (31 - ByteInWord) * 8).getZExtValue());
        if (!((C >= 0x20 && C <= 0x7e) || C == '\t' || C == '\n' ||
              C == '\r')) {
          return std::nullopt;
        }
        Text.push_back(static_cast<char>(C));
      }
      return Text;
    };

    auto matchMemStoreOffset = [](const llvm::Value *Ptr,
                                  const llvm::Value *BaseInt,
                                  const llvm::Value *BasePtr,
                                  std::uint64_t ByteOff) -> bool {
      Ptr = Ptr->stripPointerCasts();
      if (ByteOff == 0) {
        if (BasePtr != nullptr && Ptr == BasePtr) {
          return true;
        }
        if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(Ptr);
            ITP != nullptr && BaseInt != nullptr &&
            ITP->getOperand(0) == BaseInt) {
          return true;
        }
      }
      if (const auto *GEP = llvm::dyn_cast<llvm::GetElementPtrInst>(Ptr);
          GEP != nullptr && BasePtr != nullptr &&
          GEP->getPointerOperand()->stripPointerCasts() == BasePtr &&
          GEP->getNumIndices() == 1 &&
          GEP->getSourceElementType()->isIntegerTy(8)) {
        if (const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(GEP->getOperand(1));
            CI != nullptr && CI->getValue() == ByteOff) {
          return true;
        }
      }
      if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(Ptr);
          ITP != nullptr && BaseInt != nullptr) {
        if (const auto *Add =
                llvm::dyn_cast<llvm::BinaryOperator>(ITP->getOperand(0));
            Add != nullptr && Add->getOpcode() == llvm::Instruction::Add) {
          for (unsigned K = 0; K < 2; ++K) {
            if (Add->getOperand(K) == BaseInt) {
              if (const auto *CI =
                      llvm::dyn_cast<llvm::ConstantInt>(Add->getOperand(1 - K));
                  CI != nullptr && CI->getValue() == ByteOff) {
                return true;
              }
            }
          }
        }
      }
      return false;
    };

    auto findStoredConstWord =
        [&](const llvm::Instruction *Anchor, const llvm::Value *BaseInt,
            const llvm::Value *BasePtr,
            std::uint64_t ByteOff) -> std::optional<llvm::APInt> {
      unsigned Steps = 0;
      for (const llvm::Instruction *Prev = Anchor->getPrevNode();
           Prev != nullptr && Steps < 48; Prev = Prev->getPrevNode(), ++Steps) {
        const auto *Store = llvm::dyn_cast<llvm::StoreInst>(Prev);
        if (Store == nullptr ||
            !Store->getValueOperand()->getType()->isIntegerTy(256)) {
          continue;
        }
        if (!matchMemStoreOffset(Store->getPointerOperand(), BaseInt, BasePtr,
                                 ByteOff)) {
          continue;
        }
        return extractConstWord256(Store->getValueOperand());
      }
      return std::nullopt;
    };

    auto findStoredConstInt =
        [&](const llvm::Instruction *Anchor, const llvm::Value *BaseInt,
            const llvm::Value *BasePtr,
            std::uint64_t ByteOff) -> std::optional<llvm::APInt> {
      unsigned Steps = 0;
      for (const llvm::Instruction *Prev = Anchor->getPrevNode();
           Prev != nullptr && Steps < 48; Prev = Prev->getPrevNode(), ++Steps) {
        const auto *Store = llvm::dyn_cast<llvm::StoreInst>(Prev);
        if (Store == nullptr) {
          continue;
        }
        if (!matchMemStoreOffset(Store->getPointerOperand(), BaseInt, BasePtr,
                                 ByteOff)) {
          continue;
        }
        if (const auto *CI =
                llvm::dyn_cast<llvm::ConstantInt>(Store->getValueOperand())) {
          return CI->getValue().zextOrTrunc(256);
        }
        return std::nullopt;
      }
      return std::nullopt;
    };

    auto extractDecodedString =
        [&](const llvm::Instruction *Anchor, const llvm::Value *BaseInt,
            const llvm::Value *BasePtr,
            std::uint64_t Len) -> std::optional<std::string> {
      const unsigned NumWords = static_cast<unsigned>((Len + 31) / 32);
      std::vector<llvm::APInt> Words;
      Words.reserve(NumWords);
      for (unsigned W = 0; W < NumWords; ++W) {
        const std::uint64_t ByteOff = 68 + static_cast<std::uint64_t>(W) * 32;
        std::optional<llvm::APInt> Word =
            findStoredConstWord(Anchor, BaseInt, BasePtr, ByteOff);
        if (!Word) {
          return std::nullopt;
        }
        Words.push_back(std::move(*Word));
      }
      return decodeAsciiErrorString(Words, Len);
    };

    if (std::optional<std::string> LengthStr =
            getStringMetadata(I, "notdec.solidity_revert.error_string_length")) {
      const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
      std::uint64_t Len = 0;
      if (Call != nullptr && Call->arg_size() >= 3 &&
          !llvm::StringRef(*LengthStr).getAsInteger(10, Len) && Len >= 1 &&
          Len <= 256) {
        const llvm::Value *OffsetVal = Call->getArgOperand(1);
        const llvm::Value *BasePtr = nullptr;
        if (const auto *P2I = llvm::dyn_cast<llvm::PtrToIntInst>(OffsetVal)) {
          BasePtr = P2I->getOperand(0)->stripPointerCasts();
        }
        if (std::optional<std::string> Text =
                extractDecodedString(&I, OffsetVal, BasePtr, Len)) {
          return makeStmt(RequireStatement{
              makeExpr(LiteralExpr{"false", ""}),
              {makeExpr(LiteralExpr{solidityStringLiteral(*Text), ""})}});
        }
        if (const auto *Sub =
                llvm::dyn_cast<llvm::BinaryOperator>(Call->getArgOperand(2));
            Sub != nullptr && Sub->getOpcode() == llvm::Instruction::Sub &&
            Sub->getOperand(1) == OffsetVal) {
          const auto *Add =
              llvm::dyn_cast<llvm::BinaryOperator>(Sub->getOperand(0));
          const llvm::Value *StoreBase = nullptr;
          if (Add != nullptr &&
              Add->getOpcode() == llvm::Instruction::Add) {
            const llvm::ConstantInt *EndOffCI = nullptr;
            if (const auto *CI =
                    llvm::dyn_cast<llvm::ConstantInt>(Add->getOperand(0))) {
              EndOffCI = CI;
              StoreBase = Add->getOperand(1);
            } else if (const auto *CI =
                           llvm::dyn_cast<llvm::ConstantInt>(
                               Add->getOperand(1))) {
              EndOffCI = CI;
              StoreBase = Add->getOperand(0);
            }
            if (EndOffCI == nullptr ||
                EndOffCI->getValue() !=
                    68 + ((Len + 31) / 32) * 32) {
              StoreBase = nullptr;
            }
          }
          if (StoreBase != nullptr) {
            const llvm::Value *StoreBasePtr = nullptr;
            if (const auto *P2I =
                    llvm::dyn_cast<llvm::PtrToIntInst>(StoreBase)) {
              StoreBasePtr = P2I->getOperand(0)->stripPointerCasts();
            }
            std::optional<llvm::APInt> Hdr32 =
                findStoredConstInt(&I, StoreBase, StoreBasePtr, 4);
            std::optional<llvm::APInt> HdrLen =
                findStoredConstInt(&I, StoreBase, StoreBasePtr, 36);
            if (Hdr32 && *Hdr32 == 32 && HdrLen && *HdrLen == Len) {
              if (std::optional<std::string> Text =
                      extractDecodedString(&I, StoreBase, StoreBasePtr, Len)) {
                return makeStmt(RequireStatement{
                    makeExpr(LiteralExpr{"false", ""}),
                    {makeExpr(LiteralExpr{
                        solidityStringLiteral(*Text), ""})}});
              }
            }
          }
        }
      }
    }

    const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
    if (Call != nullptr && Call->arg_size() >= 3) {
      const llvm::Value *OffsetVal = Call->getArgOperand(1);
      const llvm::Value *BasePtr = nullptr;
      if (const auto *P2I = llvm::dyn_cast<llvm::PtrToIntInst>(OffsetVal)) {
        BasePtr = P2I->getOperand(0)->stripPointerCasts();
      }
      const auto *Sub =
          llvm::dyn_cast<llvm::BinaryOperator>(Call->getArgOperand(2));
      const auto *HelperCall =
          (Sub != nullptr && Sub->getOpcode() == llvm::Instruction::Sub &&
           Sub->getOperand(1) == OffsetVal)
              ? llvm::dyn_cast<llvm::CallBase>(Sub->getOperand(0))
              : nullptr;
      bool InterveningSideEffect = false;
      if (HelperCall != nullptr &&
          HelperCall->getParent() == Call->getParent()) {
        for (const llvm::Instruction *Cur = HelperCall->getNextNode();
             Cur != nullptr && Cur != Call; Cur = Cur->getNextNode()) {
          if (llvm::isa<llvm::StoreInst>(Cur) ||
              llvm::isa<llvm::CallBase>(Cur)) {
            InterveningSideEffect = true;
            break;
          }
        }
      }
      if (HelperCall != nullptr && !InterveningSideEffect &&
          HelperCall->getParent() == Call->getParent()) {
        llvm::Function *Callee = HelperCall->getCalledFunction();
        if (Callee != nullptr && !Callee->isDeclaration() &&
            (Callee->hasLocalLinkage() ||
             Callee->getName().starts_with("private_")) &&
            Callee->size() == 1) {
          const llvm::Argument *ArgBase = nullptr;
          for (unsigned Idx = 0;
               Idx < HelperCall->arg_size() && Idx < Callee->arg_size();
               ++Idx) {
            const llvm::Value *ArgVal = HelperCall->getArgOperand(Idx);
            if (!ArgVal->getType()->isIntegerTy(256)) {
              continue;
            }
            bool Matched = false;
            if (const auto *Add =
                    llvm::dyn_cast<llvm::BinaryOperator>(ArgVal);
                Add != nullptr && Add->getOpcode() == llvm::Instruction::Add) {
              for (unsigned K = 0; K < 2; ++K) {
                if (Add->getOperand(K) == OffsetVal) {
                  if (const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(
                          Add->getOperand(1 - K));
                      CI != nullptr && CI->getValue() == 4) {
                    Matched = true;
                  }
                }
              }
            } else if (const auto *P2I =
                           llvm::dyn_cast<llvm::PtrToIntInst>(ArgVal)) {
              Matched = matchMemStoreOffset(P2I->getOperand(0), OffsetVal,
                                            BasePtr, 4);
            }
            if (Matched) {
              ArgBase = Callee->getArg(Idx);
              break;
            }
          }
          if (ArgBase != nullptr) {
            auto analyzeCallee = [&]() -> std::optional<Statement> {
              std::map<std::uint64_t, const llvm::Value *> Stores;
              const llvm::CallBase *SubCall = nullptr;
              auto matchAddConstant =
                  [](const llvm::Value *Value, const llvm::Value *Base,
                     std::uint64_t Expected) -> bool {
                const auto *Add =
                    llvm::dyn_cast<llvm::BinaryOperator>(Value);
                if (Add == nullptr ||
                    Add->getOpcode() != llvm::Instruction::Add) {
                  return false;
                }
                for (unsigned K = 0; K < 2; ++K) {
                  if (Add->getOperand(K) != Base) {
                    continue;
                  }
                  const auto *CI =
                      llvm::dyn_cast<llvm::ConstantInt>(Add->getOperand(1 - K));
                  return CI != nullptr && CI->getValue() == Expected;
                }
                return false;
              };
              for (const llvm::Instruction &Inst : Callee->getEntryBlock()) {
                if (const auto *CB = llvm::dyn_cast<llvm::CallBase>(&Inst)) {
                  const llvm::Function *Called = CB->getCalledFunction();
                  if (Called != nullptr &&
                      Called->getName() == "evm_shl") {
                    continue;
                  }
                  // One nested single-block helper may perform the length
                  // store at ArgBase + 32 and return ArgBase + 64.
                  if (SubCall != nullptr || Called == nullptr ||
                      Called->isDeclaration() ||
                      !(Called->hasLocalLinkage() ||
                        Called->getName().starts_with("private_")) ||
                      Called->size() != 1 ||
                      !CB->getType()->isIntegerTy(256)) {
                    return std::nullopt;
                  }
                  const llvm::BasicBlock &SubBlock = Called->getEntryBlock();
                  const llvm::StoreInst *SubStore = nullptr;
                  bool SubValid = true;
                  for (const llvm::Instruction &SubInst : SubBlock) {
                    if (llvm::isa<llvm::CallBase>(&SubInst)) {
                      SubValid = false;
                      break;
                    }
                    if (const auto *Store =
                            llvm::dyn_cast<llvm::StoreInst>(&SubInst)) {
                      if (SubStore != nullptr) {
                        SubValid = false;
                        break;
                      }
                      SubStore = Store;
                    }
                  }
                  if (!SubValid || SubStore == nullptr ||
                      !SubStore->getValueOperand()->getType()->isIntegerTy(
                          256)) {
                    return std::nullopt;
                  }
                  const llvm::Value *SubPtr =
                      SubStore->getPointerOperand()->stripPointerCasts();
                  const auto *SubITP =
                      llvm::dyn_cast<llvm::IntToPtrInst>(SubPtr);
                  const auto *DstParam =
                      SubITP != nullptr
                          ? llvm::dyn_cast<llvm::Argument>(
                                SubITP->getOperand(0))
                          : nullptr;
                  const auto *LenParam = llvm::dyn_cast<llvm::Argument>(
                      SubStore->getValueOperand());
                  if (DstParam == nullptr || LenParam == nullptr ||
                      DstParam->getParent() != Called ||
                      LenParam->getParent() != Called ||
                      DstParam->getArgNo() >= CB->arg_size() ||
                      DstParam->getArgNo() >= Called->arg_size() ||
                      LenParam->getArgNo() >= CB->arg_size() ||
                      LenParam->getArgNo() >= Called->arg_size()) {
                    return std::nullopt;
                  }
                  if (!matchAddConstant(
                          CB->getArgOperand(DstParam->getArgNo()), ArgBase,
                          32)) {
                    return std::nullopt;
                  }
                  const auto *LenCI = llvm::dyn_cast<llvm::ConstantInt>(
                      CB->getArgOperand(LenParam->getArgNo()));
                  if (LenCI == nullptr ||
                      LenCI->getValue().getActiveBits() > 64) {
                    return std::nullopt;
                  }
                  const std::uint64_t SubLen =
                      LenCI->getValue().getZExtValue();
                  if (SubLen < 1 || SubLen > 256) {
                    return std::nullopt;
                  }
                  const auto *SubRet = llvm::dyn_cast<llvm::ReturnInst>(
                      SubBlock.getTerminator());
                  if (SubRet == nullptr ||
                      !matchAddConstant(SubRet->getReturnValue(), DstParam,
                                        32)) {
                    return std::nullopt;
                  }
                  SubCall = CB;
                  Stores[32] = LenCI;
                  continue;
                }
                const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&Inst);
                if (Store == nullptr) {
                  continue;
                }
                if (!Store->getValueOperand()->getType()->isIntegerTy(256)) {
                  return std::nullopt;
                }
                const llvm::Value *Ptr =
                    Store->getPointerOperand()->stripPointerCasts();
                std::uint64_t ConstOff = 0;
                bool Matched = false;
                if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(Ptr)) {
                  const llvm::Value *Addr = ITP->getOperand(0);
                  auto matchBase = [&](const llvm::Value *Base,
                                       std::uint64_t BaseOff) -> bool {
                    if (Addr == Base) {
                      ConstOff = BaseOff;
                      return true;
                    }
                    const auto *Add =
                        llvm::dyn_cast<llvm::BinaryOperator>(Addr);
                    if (Add == nullptr ||
                        Add->getOpcode() != llvm::Instruction::Add) {
                      return false;
                    }
                    for (unsigned K = 0; K < 2; ++K) {
                      if (Add->getOperand(K) != Base) {
                        continue;
                      }
                      const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(
                          Add->getOperand(1 - K));
                      if (CI == nullptr ||
                          CI->getValue().getActiveBits() > 64) {
                        return false;
                      }
                      const std::uint64_t Delta =
                          CI->getValue().getZExtValue();
                      if (BaseOff != 0 &&
                          Delta > ~std::uint64_t{0} - BaseOff) {
                        return false;
                      }
                      ConstOff = BaseOff + Delta;
                      return true;
                    }
                    return false;
                  };
                  if (matchBase(ArgBase, 0) ||
                      (SubCall != nullptr && matchBase(SubCall, 64))) {
                    Matched = true;
                  }
                }
                if (!Matched) {
                  return std::nullopt;
                }
                Stores[ConstOff] = Store->getValueOperand();
              }
              auto It0 = Stores.find(0);
              auto ItLen = Stores.find(32);
              if (It0 == Stores.end() || ItLen == Stores.end()) {
                return std::nullopt;
              }
              const auto *Hdr =
                  llvm::dyn_cast<llvm::ConstantInt>(It0->second);
              const auto *LenVal =
                  llvm::dyn_cast<llvm::ConstantInt>(ItLen->second);
              if (Hdr == nullptr || LenVal == nullptr ||
                  !(Hdr->getValue() == 32)) {
                return std::nullopt;
              }
              if (LenVal->getValue().getActiveBits() > 64) {
                return std::nullopt;
              }
              const std::uint64_t Len = LenVal->getValue().getZExtValue();
              if (Len < 1 || Len > 256) {
                return std::nullopt;
              }
              const auto *Ret = llvm::dyn_cast<llvm::ReturnInst>(
                  Callee->getEntryBlock().getTerminator());
              if (Ret == nullptr) {
                return std::nullopt;
              }
              const auto *RetAdd =
                  llvm::dyn_cast_or_null<llvm::BinaryOperator>(
                      Ret->getReturnValue());
              if (RetAdd == nullptr ||
                  RetAdd->getOpcode() != llvm::Instruction::Add) {
                return std::nullopt;
              }
              const std::uint64_t Padded =
                  ((Len + 31) / 32) * 32;
              auto matchReturnBase =
                  [&](const llvm::Value *Base,
                      std::uint64_t ExpectedOff) -> bool {
                for (unsigned K = 0; K < 2; ++K) {
                  if (RetAdd->getOperand(K) != Base) {
                    continue;
                  }
                  const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(
                      RetAdd->getOperand(1 - K));
                  if (CI != nullptr &&
                      CI->getValue() == ExpectedOff) {
                    return true;
                  }
                }
                return false;
              };
              const bool RetMatched =
                  matchReturnBase(ArgBase, 64 + Padded) ||
                  (SubCall != nullptr &&
                   matchReturnBase(SubCall, Padded));
              if (!RetMatched) {
                return std::nullopt;
              }
              const unsigned NumWords =
                  static_cast<unsigned>((Len + 31) / 32);
              std::vector<llvm::APInt> Words;
              Words.reserve(NumWords);
              for (unsigned W = 0; W < NumWords; ++W) {
                const std::uint64_t Off =
                    64 + static_cast<std::uint64_t>(W) * 32;
                auto It = Stores.find(Off);
                if (It == Stores.end()) {
                  return std::nullopt;
                }
                std::optional<llvm::APInt> Word =
                    extractConstWord256(It->second);
                if (!Word) {
                  return std::nullopt;
                }
                Words.push_back(std::move(*Word));
              }
              std::optional<std::string> Text =
                  decodeAsciiErrorString(Words, Len);
              if (!Text) {
                return std::nullopt;
              }
              return makeStmt(RequireStatement{
                  makeExpr(LiteralExpr{"false", ""}),
                  {makeExpr(LiteralExpr{solidityStringLiteral(*Text), ""})}});
            };
            if (std::optional<Statement> Recovered = analyzeCallee()) {
              return std::move(*Recovered);
            }
          }
        }
      }
    }
  }

  if (Kind == "custom_error_candidate") {
    if (std::optional<KnownCustomErrorSpec> Spec = lookupKnownCustomError(I)) {
      const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
      if (Call != nullptr && Call->arg_size() >= 3) {
        const llvm::Value *OffsetVal = Call->getArgOperand(1);
        const llvm::Value *BasePtr = nullptr;
        if (const auto *P2I = llvm::dyn_cast<llvm::PtrToIntInst>(OffsetVal)) {
          BasePtr = P2I->getOperand(0)->stripPointerCasts();
        }
        auto getConstOffsetFrom =
            [&](const llvm::Value *V,
                const llvm::Value *Base) -> std::optional<std::uint64_t> {
          std::uint64_t Total = 0;
          for (unsigned Depth = 0; Depth < 8; ++Depth) {
            if (V == Base) {
              return Total;
            }
            const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V);
            if (BO == nullptr || BO->getOpcode() != llvm::Instruction::Add) {
              return std::nullopt;
            }
            const llvm::Value *Next = BO->getOperand(0);
            const auto *CI =
                llvm::dyn_cast<llvm::ConstantInt>(BO->getOperand(1));
            if (CI == nullptr) {
              Next = BO->getOperand(1);
              CI = llvm::dyn_cast<llvm::ConstantInt>(BO->getOperand(0));
            }
            if (CI == nullptr || CI->getValue().getActiveBits() > 64) {
              return std::nullopt;
            }
            Total += CI->getValue().getZExtValue();
            V = Next;
          }
          return std::nullopt;
        };
        auto matchStoreOffset = [&](const llvm::Value *Ptr,
                                    std::uint64_t ByteOff) -> bool {
          Ptr = Ptr->stripPointerCasts();
          if (const auto *GEP = llvm::dyn_cast<llvm::GetElementPtrInst>(Ptr);
              GEP != nullptr && BasePtr != nullptr &&
              GEP->getPointerOperand()->stripPointerCasts() == BasePtr &&
              GEP->getNumIndices() == 1 &&
              GEP->getSourceElementType()->isIntegerTy(8)) {
            if (const auto *CI =
                    llvm::dyn_cast<llvm::ConstantInt>(GEP->getOperand(1));
                CI != nullptr && CI->getValue() == ByteOff) {
              return true;
            }
          }
          if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(Ptr)) {
            if (std::optional<std::uint64_t> Off =
                    getConstOffsetFrom(ITP->getOperand(0), OffsetVal);
                Off.has_value() && *Off == ByteOff) {
              return true;
            }
          }
          if (ByteOff == 0 && BasePtr != nullptr && Ptr == BasePtr) {
            return true;
          }
          return false;
        };
        auto toWord = [](ExprPtr E) -> ExprPtr {
          E = wordCastAddressExpr(std::move(E));
          if (isBoolValuedExpr(E)) {
            E = makeExpr(ConditionalExpr{
                std::move(E), makeExpr(LiteralExpr{"1", ""}),
                makeExpr(LiteralExpr{"0", ""})});
          }
          return E;
        };

        ExprPtr OffsetExpr =
            wordOperandExpr(valueExpr(*OffsetVal), *OffsetVal);
        bool OffsetResolved = !containsUnresolvedValue(OffsetExpr) &&
                              !containsBareDynamicValue(OffsetExpr);
        bool AllRendered = true;
        std::vector<ExprPtr> Args;
        Args.reserve(Spec->Params.size());
        for (std::size_t W = 0; W < Spec->Params.size(); ++W) {
          const std::uint64_t ByteOff = 4 + 32 * W;
          bool FoundStore = false;
          bool StoreUnresolved = false;
          ExprPtr Arg;
          unsigned Steps = 0;
          for (const llvm::Instruction *Prev = I.getPrevNode();
               Prev != nullptr && Steps < 48;
               Prev = Prev->getPrevNode(), ++Steps) {
            const auto *Store = llvm::dyn_cast<llvm::StoreInst>(Prev);
            if (Store == nullptr ||
                !matchStoreOffset(Store->getPointerOperand(), ByteOff)) {
              continue;
            }
            FoundStore = true;
            Arg = valueExpr(*Store->getValueOperand());
            if (containsUnresolvedValue(Arg) ||
                containsBareDynamicValue(Arg)) {
              StoreUnresolved = true;
            }
            break;
          }
          if (StoreUnresolved) {
            AllRendered = false;
            break;
          }
          if (!FoundStore) {
            if (!OffsetResolved) {
              AllRendered = false;
              break;
            }
            Arg = makeEvmMloadExpr(OffsetExpr, ByteOff);
          }
          llvm::StringRef Type(Spec->Params[W].Type);
          if (Type == "address") {
            if (!isMsgSenderExpr(Arg)) {
              Arg = toWord(std::move(Arg));
              Arg = makeExpr(CallExpr{
                  makeExpr(IdentifierExpr{"address"}),
                  {makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint160"}),
                                     {std::move(Arg)}, {}})},
                  {}});
            }
          } else if (Type == "uint256") {
            Arg = toWord(std::move(Arg));
          } else {
            Arg = toWord(std::move(Arg));
            if (Type == "bytes32" || Type == "uint8") {
              Arg = makeExpr(CallExpr{
                  makeExpr(IdentifierExpr{"uint256"}), {std::move(Arg)}, {}});
            }
            Arg = makeExpr(CallExpr{
                makeExpr(IdentifierExpr{Type.str()}), {std::move(Arg)}, {}});
          }
          Args.push_back(std::move(Arg));
        }
        if (AllRendered) {
          return makeStmt(RevertStatement{
              makeExpr(IdentifierExpr{Spec->Name}), std::move(Args), ""});
        }
      }
    }
  }

  std::string Comment = Kind.str();

  if (std::optional<std::string> Code =
          getStringMetadata(I, "notdec.solidity_revert.panic_code")) {
    Comment += ", panic=" + *Code;
  }
  if (std::optional<std::string> Selector =
          getStringMetadata(I, "notdec.solidity_revert.selector")) {
    Comment += ", selector=0x" + *Selector;
  }
  if (std::optional<std::string> Count = getStringMetadata(
          I, "notdec.solidity_revert.custom_error_arg_count")) {
    Comment += ", args=" + *Count;
  }
  if (std::optional<std::string> Length =
          getStringMetadata(I, "notdec.solidity_revert.error_string_length")) {
    Comment += ", string_length=" + *Length;
  }

  return makeStmt(RevertStatement{nullptr, {}, std::move(Comment)});
}

Statement BodyBuilder::formatEventStatement(const llvm::Instruction &I,
                                            llvm::StringRef Kind) {
  if (std::optional<KnownEventSpec> Known = lookupKnownEvent(I)) {
    const auto *Call = llvm::cast<llvm::CallBase>(&I);
    std::vector<ExprPtr> TopicArgs = getEventTopicArguments(I);
    std::vector<ExprPtr> DataArgs;
    bool DataUnresolved = false;
    if (Known->DataWords > 0) {
      const llvm::Value *OffsetVal = Call->getArgOperand(1);
      const llvm::Value *BasePtr = nullptr;
      if (const auto *P2I = llvm::dyn_cast<llvm::PtrToIntInst>(OffsetVal)) {
        BasePtr = P2I->getOperand(0)->stripPointerCasts();
      }
      auto findStoredWord = [&](unsigned WordIdx) -> std::optional<ExprPtr> {
        const std::uint64_t ByteOff = static_cast<std::uint64_t>(WordIdx) * 32;
        unsigned Steps = 0;
        for (const llvm::Instruction *Prev = Call->getPrevNode();
             Prev != nullptr && Steps < 32; Prev = Prev->getPrevNode(), ++Steps) {
          const auto *Store = llvm::dyn_cast<llvm::StoreInst>(Prev);
          if (Store == nullptr || !Store->getValueOperand()->getType()->isIntegerTy(256)) {
            continue;
          }
          const llvm::Value *Ptr = Store->getPointerOperand()->stripPointerCasts();
          bool Matched = false;
          if (ByteOff == 0) {
            if (BasePtr != nullptr && Ptr == BasePtr) {
              Matched = true;
            } else if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(Ptr);
                       ITP != nullptr && ITP->getOperand(0) == OffsetVal) {
              Matched = true;
            } else if (llvm::isa<llvm::ConstantPointerNull>(Ptr)) {
              if (const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(OffsetVal);
                  CI != nullptr && CI->isZero()) {
                Matched = true;
              }
            }
          } else {
            if (const auto *GEP = llvm::dyn_cast<llvm::GetElementPtrInst>(Ptr);
                GEP != nullptr && BasePtr != nullptr &&
                GEP->getPointerOperand()->stripPointerCasts() == BasePtr &&
                GEP->getNumIndices() == 1 &&
                GEP->getSourceElementType()->isIntegerTy(8)) {
              if (const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(GEP->getOperand(1));
                  CI != nullptr && CI->getValue() == ByteOff) {
                Matched = true;
              }
            } else if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(Ptr)) {
              if (const auto *Add = llvm::dyn_cast<llvm::BinaryOperator>(ITP->getOperand(0));
                  Add != nullptr && Add->getOpcode() == llvm::Instruction::Add) {
                for (unsigned K = 0; K < 2; ++K) {
                  if (Add->getOperand(K) == OffsetVal) {
                    if (const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(Add->getOperand(1 - K));
                        CI != nullptr && CI->getValue() == ByteOff) {
                      Matched = true;
                    }
                  }
                }
              }
            }
          }
          if (Matched) {
            ExprPtr ValExpr = valueExpr(*Store->getValueOperand());
            if (!containsUnresolvedValue(ValExpr) &&
                !containsBareDynamicValue(ValExpr)) {
              return ValExpr;
            }
            return std::nullopt;
          }
        }
        return std::nullopt;
      };

      ExprPtr OffsetExpr = wordOperandExpr(valueExpr(*OffsetVal), *OffsetVal);
      bool OffsetResolved = !containsUnresolvedValue(OffsetExpr) &&
                            !containsBareDynamicValue(OffsetExpr);
      for (unsigned W = 0; W < Known->DataWords; ++W) {
        if (std::optional<ExprPtr> Stored = findStoredWord(W)) {
          DataArgs.push_back(std::move(*Stored));
        } else if (OffsetResolved) {
          recordIntrinsicUse("__evm_mload");
          ExprPtr WordOff =
              W == 0 ? OffsetExpr
                     : makeBinaryExpr(
                           OffsetExpr, "+",
                           makeExpr(LiteralExpr{std::to_string(W * 32), ""}),
                           11);
          DataArgs.push_back(makeExpr(CallExpr{
              makeExpr(IdentifierExpr{"__evm_mload"}), {std::move(WordOff)}, {}}));
        } else {
          DataUnresolved = true;
          DataArgs.push_back(makeExpr(LiteralExpr{"0", ""}));
        }
      }
    }
    auto toWord = [](ExprPtr E) -> ExprPtr {
      E = wordCastAddressExpr(std::move(E));
      if (isBoolValuedExpr(E)) {
        E = makeExpr(ConditionalExpr{std::move(E), makeExpr(LiteralExpr{"1", ""}),
                                     makeExpr(LiteralExpr{"0", ""})});
      }
      return E;
    };
    std::vector<ExprPtr> Args;
    Args.reserve(Known->Params.size());
    std::size_t TopicIdx = 0;
    std::size_t DataIdx = 0;
    for (const KnownEventParam &Param : Known->Params) {
      ExprPtr Arg = Param.Indexed ? TopicArgs[TopicIdx++] : DataArgs[DataIdx++];
      llvm::StringRef Type(Param.Type);
      if (Type == "address") {
        if (!isMsgSenderExpr(Arg)) {
          Arg = toWord(std::move(Arg));
          Arg = makeExpr(CallExpr{
              makeExpr(IdentifierExpr{"address"}),
              {makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint160"}),
                                 {std::move(Arg)}, {}})},
              {}});
        }
      } else if (Type == "uint256") {
        Arg = toWord(std::move(Arg));
      } else if (Type == "bool") {
        if (!isBoolValuedExpr(Arg)) {
          Arg = toWord(std::move(Arg));
          Arg = makeBinaryExpr(std::move(Arg), "!=",
                               makeExpr(LiteralExpr{"0", ""}), 3);
        }
      } else if (Type.starts_with("int") && Type != "int256") {
        Arg = toWord(std::move(Arg));
        Arg = makeExpr(CallExpr{makeExpr(IdentifierExpr{"int256"}),
                                {std::move(Arg)}, {}});
        Arg = makeExpr(CallExpr{makeExpr(IdentifierExpr{Type.str()}),
                                {std::move(Arg)}, {}});
      } else if (Type.starts_with("bytes") && Type != "bytes32") {
        Arg = toWord(std::move(Arg));
        Arg = makeExpr(CallExpr{makeExpr(IdentifierExpr{"bytes32"}),
                                {std::move(Arg)}, {}});
        Arg = makeExpr(CallExpr{makeExpr(IdentifierExpr{Type.str()}),
                                {std::move(Arg)}, {}});
      } else {
        Arg = toWord(std::move(Arg));
        Arg = makeExpr(CallExpr{makeExpr(IdentifierExpr{Type.str()}),
                                {std::move(Arg)}, {}});
      }
      Args.push_back(std::move(Arg));
    }
    return makeStmt(EmitStatement{
        makeExpr(IdentifierExpr{std::string(Known->Name)}), std::move(Args),
        DataUnresolved ? "TODO: recover event signature" : ""});
  }

  std::string Name =
      getEventName(I, Kind).value_or(sanitizeIdentifier(("Event_" + Kind).str()));
  std::vector<ExprPtr> Args = getEventTopicArguments(I);
  if (ActiveEventParamTypes != nullptr) {
    auto It = ActiveEventParamTypes->find(Name);
    if (It != ActiveEventParamTypes->end()) {
      const std::vector<std::string> &Types = It->second;
      for (std::size_t Arg = 0; Arg < Args.size() && Arg < Types.size();
           ++Arg) {
        const std::string &Type = Types[Arg];
        if (Type == "address" && !isMsgSenderExpr(Args[Arg])) {
          Args[Arg] = makeExpr(CallExpr{
              makeExpr(IdentifierExpr{"address"}),
              {makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint160"}),
                                 {Args[Arg]}, {}})},
              {}});
        } else if (Type == "uint256") {
          Args[Arg] = wordCastAddressExpr(std::move(Args[Arg]));
          // Solidity has no implicit bool -> word conversion, and the generic
          // (signature-not-yet-recovered) event declarations type every
          // argument as uint256.  A bool-valued topic or data word has to be
          // lowered to 0/1 rather than passed as a comparison result.
          if (isBoolValuedExpr(Args[Arg])) {
            Args[Arg] = makeExpr(ConditionalExpr{
                std::move(Args[Arg]), makeExpr(LiteralExpr{"1", ""}),
                makeExpr(LiteralExpr{"0", ""})});
          }
        }
      }
    }
  }
  return makeStmt(EmitStatement{makeExpr(IdentifierExpr{std::move(Name)}),
                                std::move(Args),
                                "TODO: recover event signature"});
}

std::string BodyBuilder::sanitizeIdentifier(llvm::StringRef Name) {
  std::string Result;
  Result.reserve(Name.size());
  for (char C : Name) {
    unsigned char UC = static_cast<unsigned char>(C);
    if (std::isalnum(UC) || C == '_') {
      Result.push_back(C);
    } else {
      Result.push_back('_');
    }
  }
  if (Result.empty()) {
    return "public_unknown";
  }
  if (std::isdigit(static_cast<unsigned char>(Result.front()))) {
    Result.insert(Result.begin(), '_');
  }
  return Result;
}

} // namespace notdec::backend::solidity
