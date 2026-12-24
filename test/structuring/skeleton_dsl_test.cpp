#include "notdec-backends/Structuring/SkeletonDSL.h"

#include <cstddef>
#include <initializer_list>
#include <iostream>
#include <optional>
#include <set>
#include <string>
#include <utility>
#include <vector>

using namespace notdec::backend::structuring;
using namespace notdec::backend::structuring::skeleton;

namespace {

int Checks = 0;
int Failures = 0;

void reportFailure(int Line, const std::string &Message) {
  ++Failures;
  std::cerr << "  FAIL (line " << Line << "): " << Message << "\n";
}

void checkTrue(bool Value, const char *Expr, int Line) {
  ++Checks;
  if (!Value) {
    reportFailure(Line, Expr);
  }
}

template <typename A, typename B>
void checkEqual(const A &Actual, const B &Expected, const char *Expr, int Line) {
  ++Checks;
  if (!(Actual == Expected)) {
    reportFailure(Line, std::string("expected equality: ") + Expr);
  }
}

#define CHECK(Expr) checkTrue(static_cast<bool>(Expr), #Expr, __LINE__)
#define CHECK_EQ(Actual, Expected)                                             \
  checkEqual((Actual), (Expected), #Actual " == " #Expected, __LINE__)

SkeletonProgram parseOkay(const std::string &Source, int Line,
                          const SkeletonValidationOptions &Options = {}) {
  ++Checks;
  SkeletonParseResult Result = parseSkeleton(Source, Options);
  if (Result.ok()) {
    return Result.Program;
  }
  std::string Details;
  for (const SkeletonDiagnostic &Diagnostic : Result.Diagnostics) {
    if (!Details.empty()) {
      Details += "; ";
    }
    Details += Diagnostic.toString();
  }
  reportFailure(Line, "parse failed: " + Details);
  return {};
}

#define PARSE_OK(Source) parseOkay((Source), __LINE__)
#define PARSE_OK_OPTS(Source, Options)                                         \
  parseOkay((Source), __LINE__, (Options))

void expectParseError(const std::string &Source,
                      const SkeletonValidationOptions &Options,
                      std::size_t ExpectedLine, std::size_t ExpectedColumn,
                      const std::string &ExpectedMessage, int Line) {
  ++Checks;
  SkeletonParseResult Result = parseSkeleton(Source, Options);
  if (Result.ok()) {
    reportFailure(Line, "expected failure but parse succeeded: " + Source);
    return;
  }
  if (Result.Diagnostics.empty()) {
    reportFailure(Line, "parse failed without diagnostics");
    return;
  }
  const SkeletonDiagnostic &Diagnostic = Result.Diagnostics.front();
  if (Diagnostic.Loc.Line == 0 || Diagnostic.Loc.Column == 0) {
    reportFailure(Line, "diagnostic has invalid line:col: " +
                            Diagnostic.toString());
  }
  if (Diagnostic.Loc.Line != ExpectedLine ||
      Diagnostic.Loc.Column != ExpectedColumn) {
    reportFailure(Line, "diagnostic " + Diagnostic.toString() + " expected at " +
                            std::to_string(ExpectedLine) + ":" +
                            std::to_string(ExpectedColumn));
  }
  if (Diagnostic.Message.find(ExpectedMessage) == std::string::npos) {
    reportFailure(Line, "diagnostic '" + Diagnostic.Message +
                            "' does not contain '" + ExpectedMessage + "'");
  }
  const std::string Text = Diagnostic.toString();
  const std::string Prefix =
      std::to_string(Diagnostic.Loc.Line) + ":" +
      std::to_string(Diagnostic.Loc.Column) + ":";
  if (Text.rfind(Prefix, 0) != 0) {
    reportFailure(Line, "diagnostic string lacks line:col prefix: " + Text);
  }
}

#define EXPECT_ERROR(Source, Options, Line, Column, Message)                    \
  expectParseError((Source), (Options), (Line), (Column), (Message), __LINE__)

CFGBlock makeCfgBlock(BlockId Id,
                      std::initializer_list<PayloadId> Payloads = {}) {
  CFGBlock Block;
  Block.Id = Id;
  for (PayloadId Payload : Payloads) {
    Block.Statements.push_back(PayloadRef{Payload});
  }
  return Block;
}

template <typename Map>
std::size_t countIn(const Map &Values, typename Map::key_type Key) {
  auto It = Values.find(Key);
  return It == Values.end() ? 0 : It->second;
}

const Statement *statementAt(const SkeletonProgram &Program,
                             std::size_t Index) {
  if (Index >= Program.Statements.size()) {
    return nullptr;
  }
  return Program.Statements[Index].get();
}

void testParsePrecedence() {
  SkeletonProgram Program = PARSE_OK("if (!c1 && c2 || c3) B1;");
  CHECK_EQ(Program.Statements.size(), std::size_t{1});
  const Statement *Stmt = statementAt(Program, 0);
  CHECK(Stmt != nullptr);
  if (Stmt == nullptr) {
    return;
  }
  CHECK(Stmt->Kind == StatementKind::If);
  CHECK(Stmt->Condition != nullptr);
  if (!Stmt->Condition) {
    return;
  }
  const Condition &Cond = *Stmt->Condition;
  CHECK(Cond.Kind == ConditionKind::Or);
  CHECK(Cond.Left != nullptr);
  CHECK(Cond.Right != nullptr);
  if (!Cond.Left || !Cond.Right) {
    return;
  }
  CHECK(Cond.Left->Kind == ConditionKind::And);
  CHECK(Cond.Left->Left != nullptr);
  CHECK(Cond.Left->Left->Kind == ConditionKind::Not);
  CHECK(Cond.Left->Left->Left != nullptr);
  CHECK(Cond.Left->Left->Left->Kind == ConditionKind::CondRef);
  CHECK_EQ(Cond.Left->Left->Left->Cond, CondId{1});
  CHECK_EQ(Cond.Left->Right->Cond, CondId{2});
  CHECK_EQ(Cond.Right->Cond, CondId{3});

  SkeletonProgram AndRight = PARSE_OK("if (c1 || c2 && c3) B2;");
  const Statement *AndStmt = statementAt(AndRight, 0);
  CHECK(AndStmt != nullptr);
  if (AndStmt && AndStmt->Condition && AndStmt->Condition->Right) {
    CHECK(AndStmt->Condition->Kind == ConditionKind::Or);
    CHECK(AndStmt->Condition->Right->Kind == ConditionKind::And);
  }

  SkeletonProgram NegatedParen = PARSE_OK("if (!(c1 && c2 || c3)) B3;");
  const Statement *NegStmt = statementAt(NegatedParen, 0);
  CHECK(NegStmt != nullptr);
  if (NegStmt && NegStmt->Condition && NegStmt->Condition->Left) {
    CHECK(NegStmt->Condition->Kind == ConditionKind::Not);
    CHECK(NegStmt->Condition->Left->Kind == ConditionKind::Or);
  }
}

void testParseNestedIfElseIfElse() {
  const std::string Source = "if (c1) {\n"
                             "  B1;\n"
                             "} else if (c2) {\n"
                             "  B2;\n"
                             "} else {\n"
                             "  B3;\n"
                             "}\n";
  SkeletonProgram Program = PARSE_OK(Source);
  CHECK_EQ(Program.Statements.size(), std::size_t{1});
  const Statement *Outer = statementAt(Program, 0);
  CHECK(Outer != nullptr);
  if (Outer == nullptr) {
    return;
  }
  CHECK(Outer->Kind == StatementKind::If);
  CHECK(Outer->Body != nullptr && Outer->Body->Kind == StatementKind::Block);
  CHECK(Outer->Else != nullptr && Outer->Else->Kind == StatementKind::If);
  if (Outer->Body && Outer->Body->Statements.size() == 1) {
    const Statement *Leaf = Outer->Body->Statements[0].get();
    CHECK(Leaf != nullptr && Leaf->Kind == StatementKind::BasicBlock &&
          Leaf->Block == 1);
  }
  if (Outer->Else) {
    CHECK(Outer->Else->Body != nullptr &&
          Outer->Else->Body->Kind == StatementKind::Block);
    CHECK(Outer->Else->Else != nullptr &&
          Outer->Else->Else->Kind == StatementKind::Block);
    if (Outer->Else->Body && Outer->Else->Body->Statements.size() == 1) {
      const Statement *Leaf = Outer->Else->Body->Statements[0].get();
      CHECK(Leaf != nullptr && Leaf->Block == 2);
    }
    if (Outer->Else->Else && Outer->Else->Else->Statements.size() == 1) {
      const Statement *Leaf = Outer->Else->Else->Statements[0].get();
      CHECK(Leaf != nullptr && Leaf->Block == 3);
    }
  }
}

void testParseWhileTrueBreak() {
  const std::string Source =
      "while (true) { B1; if (!c1) break; B2; }";
  SkeletonProgram Program = PARSE_OK(Source);
  const Statement *Loop = statementAt(Program, 0);
  CHECK(Loop != nullptr);
  if (Loop == nullptr) {
    return;
  }
  CHECK(Loop->Kind == StatementKind::While);
  CHECK(Loop->Condition != nullptr &&
        Loop->Condition->Kind == ConditionKind::Constant &&
        Loop->Condition->ConstantValue);
  CHECK(Loop->Body != nullptr && Loop->Body->Kind == StatementKind::Block);
  if (Loop->Body) {
    CHECK_EQ(Loop->Body->Statements.size(), std::size_t{3});
    if (Loop->Body->Statements.size() == 3) {
      CHECK(Loop->Body->Statements[0]->Kind == StatementKind::BasicBlock);
      CHECK_EQ(Loop->Body->Statements[0]->Block, BlockId{1});
      const Statement *Branch = Loop->Body->Statements[1].get();
      CHECK(Branch->Kind == StatementKind::If);
      CHECK(Branch->Condition != nullptr &&
            Branch->Condition->Kind == ConditionKind::Not);
      CHECK(Branch->Body != nullptr &&
            Branch->Body->Kind == StatementKind::Break);
      CHECK(Loop->Body->Statements[2]->Kind == StatementKind::BasicBlock);
      CHECK_EQ(Loop->Body->Statements[2]->Block, BlockId{2});
    }
  }

  SkeletonProgram NumericTrue = PARSE_OK("while (1) B1;");
  const Statement *NumericLoop = statementAt(NumericTrue, 0);
  CHECK(NumericLoop != nullptr &&
        NumericLoop->Condition != nullptr &&
        NumericLoop->Condition->Kind == ConditionKind::Constant &&
        NumericLoop->Condition->ConstantValue);
}

void testParseDoWhile() {
  SkeletonProgram Program = PARSE_OK("do { B1; } while (c1);");
  const Statement *Loop = statementAt(Program, 0);
  CHECK(Loop != nullptr);
  if (Loop == nullptr) {
    return;
  }
  CHECK(Loop->Kind == StatementKind::DoWhile);
  CHECK(Loop->Body != nullptr && Loop->Body->Kind == StatementKind::Block);
  CHECK(Loop->Condition != nullptr &&
        Loop->Condition->Kind == ConditionKind::CondRef);
  if (Loop->Condition) {
    CHECK_EQ(Loop->Condition->Cond, CondId{1});
  }

  SkeletonProgram SingleBody = PARSE_OK("do B2; while (!c2);");
  const Statement *Single = statementAt(SingleBody, 0);
  CHECK(Single != nullptr && Single->Kind == StatementKind::DoWhile);
  if (Single) {
    CHECK(Single->Body != nullptr &&
          Single->Body->Kind == StatementKind::BasicBlock);
    if (Single->Body) {
      CHECK_EQ(Single->Body->Block, BlockId{2});
    }
    CHECK(Single->Condition != nullptr &&
          Single->Condition->Kind == ConditionKind::Not);
  }
}

void testParseSwitchFallthrough() {
  const std::string Source = "switch (s0) { case 0: case 1: B1; break; "
                             "default: B2; }";
  SkeletonProgram Program = PARSE_OK(Source);
  const Statement *SwitchStmt = statementAt(Program, 0);
  CHECK(SwitchStmt != nullptr);
  if (SwitchStmt == nullptr) {
    return;
  }
  CHECK(SwitchStmt->Kind == StatementKind::Switch);
  CHECK_EQ(SwitchStmt->Switch, SwitchId{0});
  CHECK_EQ(SwitchStmt->Groups.size(), std::size_t{2});
  if (SwitchStmt->Groups.size() != 2) {
    return;
  }
  const SwitchGroup &First = SwitchStmt->Groups[0];
  CHECK_EQ(First.Labels.size(), std::size_t{2});
  if (First.Labels.size() == 2) {
    CHECK(First.Labels[0].Value.has_value());
    CHECK(First.Labels[1].Value.has_value());
    if (First.Labels[0].Value && First.Labels[1].Value) {
      CHECK_EQ(*First.Labels[0].Value, std::int64_t{0});
      CHECK_EQ(*First.Labels[1].Value, std::int64_t{1});
    }
  }
  CHECK_EQ(First.Body.size(), std::size_t{2});
  if (First.Body.size() == 2) {
    CHECK(First.Body[0]->Kind == StatementKind::BasicBlock);
    CHECK_EQ(First.Body[0]->Block, BlockId{1});
    CHECK(First.Body[1]->Kind == StatementKind::Break);
  }
  const SwitchGroup &Second = SwitchStmt->Groups[1];
  CHECK_EQ(Second.Labels.size(), std::size_t{1});
  if (!Second.Labels.empty()) {
    CHECK(Second.Labels[0].isDefault());
  }
  CHECK_EQ(Second.Body.size(), std::size_t{1});
  if (!Second.Body.empty()) {
    CHECK(Second.Body[0]->Kind == StatementKind::BasicBlock);
    CHECK_EQ(Second.Body[0]->Block, BlockId{2});
  }

  SkeletonProgram NegativeCase =
      PARSE_OK("switch (s1) { case -2: break; case 0: break; }");
  const Statement *NegSwitch = statementAt(NegativeCase, 0);
  CHECK(NegSwitch != nullptr && NegSwitch->Kind == StatementKind::Switch);
  if (NegSwitch && !NegSwitch->Groups.empty() &&
      !NegSwitch->Groups[0].Labels.empty() &&
      NegSwitch->Groups[0].Labels[0].Value) {
    CHECK_EQ(*NegSwitch->Groups[0].Labels[0].Value, std::int64_t{-2});
  }
}

void testParseUnreachableAndWideCaseValues() {
  SkeletonProgram Unreachable = PARSE_OK("B1;\nunreachable;\n");
  CHECK_EQ(Unreachable.Statements.size(), std::size_t{2});
  if (Unreachable.Statements.size() == 2) {
    CHECK(Unreachable.Statements[1]->Kind == StatementKind::Unreachable);
  }
  const std::string UnreachableText = formatSkeleton(Unreachable);
  CHECK(UnreachableText.find("unreachable;") != std::string::npos);
  CHECK(PARSE_OK(UnreachableText) == Unreachable);

  EXPECT_ERROR("unreachable", SkeletonValidationOptions{}, 1, 12,
               "expected ';'");

  SkeletonProgram Wide = PARSE_OK(
      "switch (s0) {\n"
      "  case -9223372036854775808:\n"
      "    unreachable;\n"
      "  case -1:\n"
      "    B1;\n"
      "    unreachable;\n"
      "  case 9223372036854775807:\n"
      "    B1;\n"
      "    break;\n"
      "  default:\n"
      "    B1;\n"
      "    break;\n"
      "}\n");
  const Statement *WideSwitch = statementAt(Wide, 0);
  CHECK(WideSwitch != nullptr && WideSwitch->Kind == StatementKind::Switch);
  if (WideSwitch != nullptr && WideSwitch->Groups.size() == 4) {
    const SwitchGroup &IntMinGroup = WideSwitch->Groups[0];
    const SwitchGroup &NegativeGroup = WideSwitch->Groups[1];
    const SwitchGroup &IntMaxGroup = WideSwitch->Groups[2];
    CHECK(IntMinGroup.Labels.size() == 1 &&
          IntMinGroup.Labels[0].Value ==
              std::optional<std::int64_t>{
                  std::numeric_limits<std::int64_t>::min()});
    CHECK(NegativeGroup.Labels.size() == 1 &&
          NegativeGroup.Labels[0].Value == std::optional<std::int64_t>{-1});
    CHECK(IntMaxGroup.Labels.size() == 1 &&
          IntMaxGroup.Labels[0].Value ==
              std::optional<std::int64_t>{
                  std::numeric_limits<std::int64_t>::max()});
    if (!IntMinGroup.Body.empty()) {
      CHECK(IntMinGroup.Body[0]->Kind == StatementKind::Unreachable);
    }
  }
  const std::string WideText = formatSkeleton(Wide);
  CHECK(WideText.find("case -9223372036854775808:") != std::string::npos);
  CHECK(WideText.find("case -1:") != std::string::npos);
  CHECK(WideText.find("case 9223372036854775807:") != std::string::npos);
  CHECK(PARSE_OK(WideText) == Wide);

  EXPECT_ERROR("switch (s0) { case 9223372036854775808: break; }",
               SkeletonValidationOptions{}, 1, 20,
               "integer constant out of range");
}

void testParseIndicators() {
  const std::string Source = "int x = 0;\n"
                             "int _flag = true;\n"
                             "_flag = false;\n"
                             "x = -3;\n"
                             "x = 1;\n"
                             "if (x == -3) B1;\n"
                             "if (_flag != 0) B2;\n";
  SkeletonProgram Program = PARSE_OK(Source);
  CHECK_EQ(Program.Statements.size(), std::size_t{7});
  if (Program.Statements.size() != 7) {
    return;
  }
  const Statement *DeclX = Program.Statements[0].get();
  CHECK(DeclX->Kind == StatementKind::IndicatorDeclaration);
  CHECK_EQ(DeclX->Name, std::string("x"));
  CHECK_EQ(DeclX->Value, std::int64_t{0});
  const Statement *DeclFlag = Program.Statements[1].get();
  CHECK(DeclFlag->Kind == StatementKind::IndicatorDeclaration);
  CHECK_EQ(DeclFlag->Name, std::string("_flag"));
  CHECK_EQ(DeclFlag->Value, std::int64_t{1});
  const Statement *AssignFlag = Program.Statements[2].get();
  CHECK(AssignFlag->Kind == StatementKind::IndicatorAssignment);
  CHECK_EQ(AssignFlag->Value, std::int64_t{0});
  const Statement *AssignNeg = Program.Statements[3].get();
  CHECK(AssignNeg->Kind == StatementKind::IndicatorAssignment);
  CHECK_EQ(AssignNeg->Value, std::int64_t{-3});
  const Statement *IfEqual = Program.Statements[5].get();
  CHECK(IfEqual->Condition != nullptr &&
        IfEqual->Condition->Kind == ConditionKind::IndicatorCompare);
  if (IfEqual->Condition) {
    CHECK_EQ(IfEqual->Condition->Indicator, std::string("x"));
    CHECK(IfEqual->Condition->Compare == CompareKind::Equal);
    CHECK_EQ(IfEqual->Condition->Value, std::int64_t{-3});
  }
  const Statement *IfNotEqual = Program.Statements[6].get();
  CHECK(IfNotEqual->Condition != nullptr &&
        IfNotEqual->Condition->Kind == ConditionKind::IndicatorCompare);
  if (IfNotEqual->Condition) {
    CHECK_EQ(IfNotEqual->Condition->Indicator, std::string("_flag"));
    CHECK(IfNotEqual->Condition->Compare == CompareKind::NotEqual);
    CHECK_EQ(IfNotEqual->Condition->Value, std::int64_t{0});
  }
}

void testParseBlockCopiesRegionsAndComments() {
  const std::string Source = "// B99; ignored\n"
                             "B5; /* B8; also ignored */\n"
                             "R2;\n"
                             "B5; // trailing\n";
  SkeletonProgram Program = PARSE_OK(Source);
  CHECK_EQ(Program.Statements.size(), std::size_t{3});
  if (Program.Statements.size() != 3) {
    return;
  }
  CHECK(Program.Statements[0]->Kind == StatementKind::BasicBlock);
  CHECK_EQ(Program.Statements[0]->Block, BlockId{5});
  CHECK(Program.Statements[1]->Kind == StatementKind::Region);
  CHECK_EQ(Program.Statements[1]->Region, RegionId{2});
  CHECK(Program.Statements[2]->Kind == StatementKind::BasicBlock);
  CHECK_EQ(Program.Statements[2]->Block, BlockId{5});

  SkeletonProgram Empty = PARSE_OK("// only comment\n/* and block */\n");
  CHECK(Empty.Statements.empty());
}

void testParseCommentsAndLineTracking() {
  const std::string Source = "// line 1\n"
                             "/* multi\n"
                             "   line */\n"
                             "B1;\n"
                             "if (c9) goto missing;\n";
  const std::size_t MissingPos = Source.rfind("missing");
  const std::size_t Column =
      MissingPos - Source.rfind('\n', MissingPos);
  EXPECT_ERROR(Source, SkeletonValidationOptions{}, 5, Column,
               "goto to undefined label 'missing'");
}

void testParseLabelsGotoTransfers() {
  const std::string Source = "start: B1;\n"
                             "if (c1) goto start;\n"
                             "goto later;\n"
                             "B2;\n"
                             "later: B3;\n"
                             "while (c2) {\n"
                             "  continue;\n"
                             "}\n"
                             "return;\n";
  SkeletonProgram Program = PARSE_OK(Source);
  CHECK_EQ(Program.Statements.size(), std::size_t{7});
  if (Program.Statements.size() != 7) {
    return;
  }
  const Statement *Start = Program.Statements[0].get();
  CHECK(Start->Kind == StatementKind::Label);
  CHECK_EQ(Start->Name, std::string("start"));
  CHECK(Start->Body != nullptr &&
        Start->Body->Kind == StatementKind::BasicBlock);
  if (Start->Body) {
    CHECK_EQ(Start->Body->Block, BlockId{1});
  }
  const Statement *IfGoto = Program.Statements[1].get();
  CHECK(IfGoto->Kind == StatementKind::If && IfGoto->Body != nullptr &&
        IfGoto->Body->Kind == StatementKind::Goto);
  if (IfGoto->Body) {
    CHECK_EQ(IfGoto->Body->Name, std::string("start"));
  }
  const Statement *Forward = Program.Statements[2].get();
  CHECK(Forward->Kind == StatementKind::Goto);
  CHECK_EQ(Forward->Name, std::string("later"));
  const Statement *Later = Program.Statements[4].get();
  CHECK(Later->Kind == StatementKind::Label);
  CHECK_EQ(Later->Name, std::string("later"));
  CHECK(Later->Body != nullptr && Later->Body->Block == 3);
  const Statement *Loop = Program.Statements[5].get();
  CHECK(Loop->Kind == StatementKind::While);
  if (Loop->Body && !Loop->Body->Statements.empty()) {
    CHECK(Loop->Body->Statements[0]->Kind == StatementKind::Continue);
  }
  CHECK(Program.Statements[6]->Kind == StatementKind::Return);

  SkeletonProgram WithReturn = PARSE_OK("while (c1) { break; }\nreturn;");
  CHECK(WithReturn.Statements.size() == 2);
  if (WithReturn.Statements.size() == 2) {
    CHECK(WithReturn.Statements[1]->Kind == StatementKind::Return);
  }
}

void testRoundTripComplexProgram() {
  const std::string Source = "int mode = 0;\n"
                             "mode = true;\n"
                             "start:\n"
                             "while (mode == 1 && c1 || !c2) {\n"
                             "  if (!c1) {\n"
                             "    B1;\n"
                             "    break;\n"
                             "  } else if (mode != 0) {\n"
                             "    R2;\n"
                             "  } else {\n"
                             "    B2;\n"
                             "  }\n"
                             "  B1;\n"
                             "}\n"
                             "do {\n"
                             "  B3;\n"
                             "} while (c2);\n"
                             "switch (s3) {\n"
                             "  case -1:\n"
                             "  case 0:\n"
                             "    B4;\n"
                             "    break;\n"
                             "  default:\n"
                             "    return;\n"
                             "}\n"
                             "if (c3) goto start;\n";
  SkeletonProgram Program = PARSE_OK(Source);
  const std::string Formatted = formatSkeleton(Program);
  CHECK(!Formatted.empty());
  CHECK(Formatted.back() == '\n');
  SkeletonParseResult Reparsed = parseSkeleton(Formatted);
  CHECK(Reparsed.ok());
  if (!Reparsed.ok()) {
    for (const SkeletonDiagnostic &Diagnostic : Reparsed.Diagnostics) {
      std::cerr << "    reparse diag: " << Diagnostic.toString() << "\n";
    }
    return;
  }
  CHECK(Reparsed.Program == Program);
  CHECK_EQ(formatSkeleton(Reparsed.Program), Formatted);
}

void testRoundTripConditionPrecedence() {
  const std::string Source = "if (!(c1 || c2 && c3)) B1;\n"
                             "if (c1 && (c2 || !c3)) B2;\n"
                             "if ((c1 || c2) && c3) B3;\n"
                             "if (c1 || (c2 || c3)) B4;\n";
  SkeletonProgram Program = PARSE_OK(Source);
  const std::string Formatted = formatSkeleton(Program);
  CHECK(Formatted.find("if (!(c1 || c2 && c3))") != std::string::npos);
  CHECK(Formatted.find("if (c1 && (c2 || !c3))") != std::string::npos);
  CHECK(Formatted.find("if ((c1 || c2) && c3)") != std::string::npos);
  CHECK(Formatted.find("if (c1 || (c2 || c3))") != std::string::npos);
  SkeletonParseResult Reparsed = parseSkeleton(Formatted);
  CHECK(Reparsed.ok());
  if (Reparsed.ok()) {
    CHECK(Reparsed.Program == Program);
  }
  const Statement *First = statementAt(Program, 0);
  if (First && First->Condition) {
    const std::string CondText = formatCondition(*First->Condition);
    CHECK_EQ(CondText, std::string("!(c1 || c2 && c3)"));
  }
}

void testErrorIllegalBusinessStatement() {
  EXPECT_ERROR("x = y + 1;", SkeletonValidationOptions{}, 1, 5,
               "expected integer constant");
  EXPECT_ERROR("x = 1 + 2;", SkeletonValidationOptions{}, 1, 7,
               "expected ';'");
  EXPECT_ERROR("foo();", SkeletonValidationOptions{}, 1, 4,
               "expected '=' or ':'");
  EXPECT_ERROR("B1; B2", SkeletonValidationOptions{}, 1, 7, "expected ';'");
}

void testErrorAllowedBlock() {
  SkeletonValidationOptions Options;
  Options.AllowedBlocks = std::set<BlockId>{1, 2};
  EXPECT_ERROR("B1;\nB3;\n", Options, 2, 1, "block id 3 is not allowed");
  SkeletonProgram Program =
      PARSE_OK_OPTS("B1;\nB2;\n", Options);
  CHECK_EQ(Program.Statements.size(), std::size_t{2});
}

void testErrorAllowedCond() {
  SkeletonValidationOptions Options;
  Options.AllowedConds = std::set<CondId>{1};
  EXPECT_ERROR("if (c2) B1;", Options, 1, 5,
               "condition id 2 is not allowed");
  SkeletonProgram Program = PARSE_OK_OPTS("if (c1) B1;", Options);
  CHECK_EQ(Program.Statements.size(), std::size_t{1});
}

void testErrorAllowedRegionAndSwitch() {
  SkeletonValidationOptions RegionOptions;
  RegionOptions.AllowedRegions = std::set<RegionId>{1};
  EXPECT_ERROR("R2;", RegionOptions, 1, 1, "region id 2 is not allowed");

  SkeletonValidationOptions SwitchOptions;
  SwitchOptions.AllowedSwitches = std::set<SwitchId>{0};
  EXPECT_ERROR("switch (s1) { case 0: break; }", SwitchOptions, 1, 1,
               "switch id 1 is not allowed");
  SkeletonProgram Program =
      PARSE_OK_OPTS("switch (s0) { case 0: break; }", SwitchOptions);
  CHECK_EQ(Program.Statements.size(), std::size_t{1});
}

void testErrorDuplicateLabel() {
  EXPECT_ERROR("L: B1;\nL: B2;\n", SkeletonValidationOptions{}, 2, 1,
               "duplicate label 'L'");
}

void testErrorUndefinedGoto() {
  EXPECT_ERROR("goto missing;", SkeletonValidationOptions{}, 1, 6,
               "goto to undefined label 'missing'");
}

void testErrorBreakOutsideLoop() {
  EXPECT_ERROR("break;", SkeletonValidationOptions{}, 1, 1,
               "'break' outside of loop or switch");
  EXPECT_ERROR("if (c1)\n  break;", SkeletonValidationOptions{}, 2, 3,
               "'break' outside of loop or switch");
  SkeletonProgram SwitchBreak =
      PARSE_OK("switch (s0) { case 0: break; }");
  CHECK_EQ(SwitchBreak.Statements.size(), std::size_t{1});
}

void testErrorContinueInSwitchNotLoop() {
  EXPECT_ERROR("switch (s0) {\n"
               "  case 0:\n"
               "    continue;\n"
               "}\n",
               SkeletonValidationOptions{}, 3, 5,
               "'continue' outside of loop");
  SkeletonProgram Valid =
      PARSE_OK("while (c1) {\n"
               "  switch (s0) {\n"
               "    case 0:\n"
               "      continue;\n"
               "  }\n"
               "}\n");
  CHECK_EQ(Valid.Statements.size(), std::size_t{1});
}

void testErrorUndeclaredIndicator() {
  EXPECT_ERROR("if (x == 1) B1;", SkeletonValidationOptions{}, 1, 5,
               "use of undeclared indicator variable 'x'");
  EXPECT_ERROR("y = 2;", SkeletonValidationOptions{}, 1, 1,
               "assignment to undeclared indicator variable 'y'");
  EXPECT_ERROR("{ int x = 1; }\nif (x == 2) B1;",
               SkeletonValidationOptions{}, 2, 5,
               "use of undeclared indicator variable 'x'");
  EXPECT_ERROR("int x = 0;\nint x = 1;", SkeletonValidationOptions{}, 2, 5,
               "redeclaration of indicator variable 'x'");
}

void testErrorMaxBlockCopies() {
  SkeletonValidationOptions One;
  One.MaxBlockCopies = 1;
  EXPECT_ERROR("B5;\nB5;\n", One, 2, 1, "exceeding MaxBlockCopies (1)");
  SkeletonProgram Allowed =
      PARSE_OK_OPTS("B5;\n", One);
  CHECK_EQ(Allowed.Statements.size(), std::size_t{1});

  SkeletonValidationOptions Two;
  Two.MaxBlockCopies = 2;
  SkeletonProgram TwoCopies =
      PARSE_OK_OPTS("B5;\nB5;\n", Two);
  CHECK_EQ(TwoCopies.Statements.size(), std::size_t{2});
  EXPECT_ERROR("B5;\nB5;\nB5;\n", Two, 3, 1,
               "exceeding MaxBlockCopies (2)");
}

void testErrorSyntaxAndLocations() {
  EXPECT_ERROR("int B0 = 1;", SkeletonValidationOptions{}, 1, 5,
               "expected indicator variable name");
  EXPECT_ERROR("int R1 = 1;", SkeletonValidationOptions{}, 1, 5,
               "expected indicator variable name");
  EXPECT_ERROR("int c0 = 1;", SkeletonValidationOptions{}, 1, 5,
               "expected indicator variable name");
  EXPECT_ERROR("int s0 = 1;", SkeletonValidationOptions{}, 1, 5,
               "expected indicator variable name");
  EXPECT_ERROR("/* unterminated\n", SkeletonValidationOptions{}, 1, 1,
               "unterminated block comment");
  EXPECT_ERROR("/* a\nb */\n@", SkeletonValidationOptions{}, 3, 1,
               "unexpected character '@'");
  EXPECT_ERROR("if (2) B1;", SkeletonValidationOptions{}, 1, 5,
               "boolean constant must be 0 or 1");
  EXPECT_ERROR("switch (x) { case 0: break; }", SkeletonValidationOptions{}, 1,
               9, "expected switch reference");
}

void testErrorDuplicateSwitchLabels() {
  const std::string DupCase =
      "switch (s0) { case 1: B1; break; case 1: B2; break; }";
  const std::size_t SecondCase = DupCase.rfind("case 1") + 1;
  EXPECT_ERROR(DupCase, SkeletonValidationOptions{}, 1, SecondCase,
               "duplicate case value 1");

  const std::string DupDefault =
      "switch (s0) { default: B1; default: B2; }";
  const std::size_t SecondDefault = DupDefault.rfind("default") + 1;
  EXPECT_ERROR(DupDefault, SkeletonValidationOptions{}, 1, SecondDefault,
               "duplicate 'default' label");
}

void testBuildStructuredTreeBasics() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeCfgBlock(1, {10, 11}));
  Cfg.addBlock(makeCfgBlock(2, {20}));
  SkeletonProgram Program = PARSE_OK("B1; B2;");
  StructuredTreeBuildResult Result =
      buildStructuredTree(Program, Cfg);
  CHECK(Result.ok());
  CHECK(Result.Diagnostics.empty());
  CHECK(Result.Root != InvalidNodeId);
  CHECK_EQ(Result.Tree.root(), Result.Root);
  const StructuredNode *Root = Result.Tree.getNode(Result.Root);
  CHECK(Root != nullptr);
  if (Root == nullptr) {
    return;
  }
  CHECK(Root->Kind == StructuredNodeKind::Sequence);
  CHECK_EQ(Root->Children.size(), std::size_t{2});
  if (Root->Children.size() == 2) {
    const StructuredNode *First = Result.Tree.getNode(Root->Children[0]);
    const StructuredNode *Second = Result.Tree.getNode(Root->Children[1]);
    CHECK(First != nullptr && First->Kind == StructuredNodeKind::BasicBlock);
    CHECK(Second != nullptr && Second->Kind == StructuredNodeKind::BasicBlock);
    if (First) {
      CHECK_EQ(First->Block, BlockId{1});
      CHECK_EQ(First->Statements.size(), std::size_t{2});
      if (First->Statements.size() == 2) {
        CHECK_EQ(First->Statements[0].Id, PayloadId{10});
        CHECK_EQ(First->Statements[1].Id, PayloadId{11});
      }
    }
    if (Second) {
      CHECK_EQ(Second->Block, BlockId{2});
      CHECK_EQ(Second->Statements.size(), std::size_t{1});
      if (!Second->Statements.empty()) {
        CHECK_EQ(Second->Statements[0].Id, PayloadId{20});
      }
    }
  }
  CHECK_EQ(Result.BlockReferenceCounts.size(), std::size_t{2});
  CHECK_EQ(countIn(Result.BlockReferenceCounts, BlockId{1}), std::size_t{1});
  CHECK_EQ(countIn(Result.BlockReferenceCounts, BlockId{2}), std::size_t{1});
  CHECK(Result.MaterializationRequests.empty());

  SkeletonProgram UnreachableProgram = PARSE_OK("B1;\nunreachable;\n");
  StructuredTreeBuildResult UnreachableResult =
      buildStructuredTree(UnreachableProgram, Cfg);
  CHECK(UnreachableResult.ok());
  const StructuredNode *UnreachableRoot =
      UnreachableResult.Tree.getNode(UnreachableResult.Root);
  CHECK(UnreachableRoot != nullptr &&
        UnreachableRoot->Children.size() == 2);
  if (UnreachableRoot != nullptr &&
      UnreachableRoot->Children.size() == 2) {
    const StructuredNode *Terminal =
        UnreachableResult.Tree.getNode(UnreachableRoot->Children[1]);
    CHECK(Terminal != nullptr &&
          Terminal->Kind == StructuredNodeKind::Unreachable);
  }
}

void testBuildIfConditionNegated() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeCfgBlock(1));
  Cfg.addBlock(makeCfgBlock(2));
  SkeletonProgram Program =
      PARSE_OK("if (!c1) { B1; } else { B2; }");
  StructuredTreeBuildResult Result =
      buildStructuredTree(Program, Cfg);
  CHECK(Result.ok());
  const StructuredNode *Root = Result.Tree.getNode(Result.Root);
  CHECK(Root != nullptr && Root->Kind == StructuredNodeKind::Sequence);
  if (Root == nullptr || Root->Children.size() != 1) {
    return;
  }
  const StructuredNode *IfNode = Result.Tree.getNode(Root->Children[0]);
  CHECK(IfNode != nullptr && IfNode->Kind == StructuredNodeKind::If);
  if (IfNode == nullptr) {
    return;
  }
  CHECK_EQ(IfNode->Condition.Id, PayloadId{1});
  CHECK(IfNode->ConditionNegated);
  CHECK(IfNode->Then != InvalidNodeId);
  CHECK(IfNode->Else != InvalidNodeId);
  const StructuredNode *ThenNode = Result.Tree.getNode(IfNode->Then);
  const StructuredNode *ElseNode = Result.Tree.getNode(IfNode->Else);
  CHECK(ThenNode != nullptr && ThenNode->Kind == StructuredNodeKind::Sequence);
  CHECK(ElseNode != nullptr && ElseNode->Kind == StructuredNodeKind::Sequence);
  if (ThenNode && ThenNode->Children.size() == 1) {
    const StructuredNode *Leaf = Result.Tree.getNode(ThenNode->Children[0]);
    CHECK(Leaf != nullptr && Leaf->Kind == StructuredNodeKind::BasicBlock &&
          Leaf->Block == 1);
  }
  if (ElseNode && ElseNode->Children.size() == 1) {
    const StructuredNode *Leaf = Result.Tree.getNode(ElseNode->Children[0]);
    CHECK(Leaf != nullptr && Leaf->Kind == StructuredNodeKind::BasicBlock &&
          Leaf->Block == 2);
  }
  CHECK_EQ(countIn(Result.ConditionReferenceCounts, CondId{1}),
           std::size_t{1});
  CHECK_EQ(countIn(Result.BlockReferenceCounts, BlockId{1}), std::size_t{1});
  CHECK_EQ(countIn(Result.BlockReferenceCounts, BlockId{2}), std::size_t{1});
}

void testBuildLoopsAndSwitch() {
  StructuredCFG Cfg;
  for (BlockId Id = 1; Id <= 5; ++Id) {
    Cfg.addBlock(makeCfgBlock(Id));
  }
  const std::string Source =
      "while (true) {\n"
      "  B1;\n"
      "  if (!c1) break;\n"
      "  B2;\n"
      "}\n"
      "do {\n"
      "  B3;\n"
      "} while (c2);\n"
      "switch (s0) {\n"
      "  case 0:\n"
      "  case 1:\n"
      "    B4;\n"
      "    break;\n"
      "  default:\n"
      "    B5;\n"
      "}\n";
  SkeletonProgram Program = PARSE_OK(Source);
  StructuredTreeBuildOptions Options;
  Options.ConditionPayload = [](CondId Id, const StructuredCFG &) {
    return PayloadRef{1000 + static_cast<PayloadId>(Id)};
  };
  Options.SwitchPayload = [](SwitchId Id, const StructuredCFG &) {
    return PayloadRef{2000 + static_cast<PayloadId>(Id)};
  };
  Options.SwitchCasePayload = [](SwitchId, std::int64_t Value,
                                 const StructuredCFG &) {
    return PayloadRef{3000 + static_cast<PayloadId>(Value)};
  };
  StructuredTreeBuildResult Result =
      buildStructuredTree(Program, Cfg, Options);
  CHECK(Result.ok());
  CHECK(Result.MaterializationRequests.empty());
  const StructuredNode *Root = Result.Tree.getNode(Result.Root);
  CHECK(Root != nullptr && Root->Kind == StructuredNodeKind::Sequence);
  if (Root == nullptr) {
    return;
  }
  CHECK_EQ(Root->Children.size(), std::size_t{3});
  if (Root->Children.size() != 3) {
    return;
  }

  const StructuredNode *Infinite =
      Result.Tree.getNode(Root->Children[0]);
  CHECK(Infinite != nullptr &&
        Infinite->Kind == StructuredNodeKind::InfiniteLoop);
  if (Infinite != nullptr) {
    CHECK(!Infinite->Condition.isValid());
    const StructuredNode *Body = Result.Tree.getNode(Infinite->Body);
    CHECK(Body != nullptr && Body->Kind == StructuredNodeKind::Sequence);
    if (Body && Body->Children.size() == 3) {
      const StructuredNode *First = Result.Tree.getNode(Body->Children[0]);
      const StructuredNode *Branch = Result.Tree.getNode(Body->Children[1]);
      const StructuredNode *Last = Result.Tree.getNode(Body->Children[2]);
      CHECK(First != nullptr && First->Kind == StructuredNodeKind::BasicBlock &&
            First->Block == 1);
      CHECK(Branch != nullptr && Branch->Kind == StructuredNodeKind::If);
      if (Branch) {
        CHECK_EQ(Branch->Condition.Id, PayloadId{1001});
        CHECK(Branch->ConditionNegated);
        const StructuredNode *BreakNode =
            Result.Tree.getNode(Branch->Then);
        CHECK(BreakNode != nullptr &&
              BreakNode->Kind == StructuredNodeKind::Break);
      }
      CHECK(Last != nullptr && Last->Kind == StructuredNodeKind::BasicBlock &&
            Last->Block == 2);
    }
  }

  const StructuredNode *DoWhile =
      Result.Tree.getNode(Root->Children[1]);
  CHECK(DoWhile != nullptr && DoWhile->Kind == StructuredNodeKind::DoWhile);
  if (DoWhile != nullptr) {
    CHECK_EQ(DoWhile->Condition.Id, PayloadId{1002});
    CHECK(!DoWhile->ConditionNegated);
    const StructuredNode *Body = Result.Tree.getNode(DoWhile->Body);
    CHECK(Body != nullptr && Body->Kind == StructuredNodeKind::Sequence);
    if (Body && Body->Children.size() == 1) {
      const StructuredNode *Leaf = Result.Tree.getNode(Body->Children[0]);
      CHECK(Leaf != nullptr && Leaf->Kind == StructuredNodeKind::BasicBlock &&
            Leaf->Block == 3);
    }
  }

  const StructuredNode *SwitchNode =
      Result.Tree.getNode(Root->Children[2]);
  CHECK(SwitchNode != nullptr &&
        SwitchNode->Kind == StructuredNodeKind::Switch);
  if (SwitchNode != nullptr) {
    CHECK_EQ(SwitchNode->Condition.Id, PayloadId{2000});
    CHECK_EQ(SwitchNode->StructuredCases.size(), std::size_t{2});
    if (SwitchNode->StructuredCases.size() == 2) {
      const StructuredSwitchCase &Case0 = SwitchNode->StructuredCases[0];
      const StructuredSwitchCase &Case1 = SwitchNode->StructuredCases[1];
      CHECK_EQ(Case0.Value.Id, PayloadId{3000});
      CHECK_EQ(Case1.Value.Id, PayloadId{3001});
      CHECK_EQ(Case0.Target, BlockId{4});
      CHECK_EQ(Case1.Target, BlockId{4});
      CHECK(Case0.Body != InvalidNodeId);
      CHECK_EQ(Case0.Body, Case1.Body);
      const StructuredNode *CaseBody =
          Result.Tree.getNode(Case0.Body);
      CHECK(CaseBody != nullptr &&
            CaseBody->Kind == StructuredNodeKind::Sequence);
      if (CaseBody && CaseBody->Children.size() == 2) {
        const StructuredNode *Leaf =
            Result.Tree.getNode(CaseBody->Children[0]);
        const StructuredNode *BreakNode =
            Result.Tree.getNode(CaseBody->Children[1]);
        CHECK(Leaf != nullptr && Leaf->Kind == StructuredNodeKind::BasicBlock &&
              Leaf->Block == 4);
        CHECK(BreakNode != nullptr &&
              BreakNode->Kind == StructuredNodeKind::Break);
      }
    }
    CHECK(SwitchNode->Default != InvalidNodeId);
    CHECK_EQ(SwitchNode->DefaultTarget, BlockId{5});
    const StructuredNode *DefaultBody =
        Result.Tree.getNode(SwitchNode->Default);
    CHECK(DefaultBody != nullptr &&
          DefaultBody->Kind == StructuredNodeKind::Sequence);
    if (DefaultBody && DefaultBody->Children.size() == 1) {
      const StructuredNode *Leaf =
          Result.Tree.getNode(DefaultBody->Children[0]);
      CHECK(Leaf != nullptr && Leaf->Kind == StructuredNodeKind::BasicBlock &&
            Leaf->Block == 5);
    }
  }

  CHECK_EQ(countIn(Result.BlockReferenceCounts, BlockId{1}), std::size_t{1});
  CHECK_EQ(countIn(Result.BlockReferenceCounts, BlockId{2}), std::size_t{1});
  CHECK_EQ(countIn(Result.BlockReferenceCounts, BlockId{3}), std::size_t{1});
  CHECK_EQ(countIn(Result.BlockReferenceCounts, BlockId{4}), std::size_t{1});
  CHECK_EQ(countIn(Result.BlockReferenceCounts, BlockId{5}), std::size_t{1});
  CHECK_EQ(countIn(Result.ConditionReferenceCounts, CondId{1}),
           std::size_t{1});
  CHECK_EQ(countIn(Result.ConditionReferenceCounts, CondId{2}),
           std::size_t{1});
  CHECK_EQ(countIn(Result.SwitchReferenceCounts, SwitchId{0}), std::size_t{1});
}

void testBuildBlockCopiesAndRegion() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeCfgBlock(5));
  SkeletonProgram Program = PARSE_OK("B5;\nR2;\nB5;\n");
  StructuredTreeBuildResult Result =
      buildStructuredTree(Program, Cfg);
  CHECK(Result.ok());
  const StructuredNode *Root = Result.Tree.getNode(Result.Root);
  CHECK(Root != nullptr && Root->Kind == StructuredNodeKind::Sequence);
  if (Root == nullptr) {
    return;
  }
  CHECK_EQ(Root->Children.size(), std::size_t{3});
  if (Root->Children.size() != 3) {
    return;
  }
  const StructuredNode *First = Result.Tree.getNode(Root->Children[0]);
  const StructuredNode *Middle = Result.Tree.getNode(Root->Children[1]);
  const StructuredNode *Last = Result.Tree.getNode(Root->Children[2]);
  CHECK(First != nullptr && First->Kind == StructuredNodeKind::BasicBlock &&
        First->Block == 5);
  CHECK(Middle != nullptr && Middle->Kind == StructuredNodeKind::Sequence);
  CHECK(Last != nullptr && Last->Kind == StructuredNodeKind::BasicBlock &&
        Last->Block == 5);
  CHECK_EQ(countIn(Result.BlockReferenceCounts, BlockId{5}), std::size_t{2});
  CHECK_EQ(countIn(Result.RegionReferenceCounts, RegionId{2}),
           std::size_t{1});
  CHECK_EQ(Result.MaterializationRequests.size(), std::size_t{1});
  if (!Result.MaterializationRequests.empty()) {
    const MaterializationRequest &Request = Result.MaterializationRequests[0];
    CHECK(Request.Kind == MaterializationKind::FoldedRegion);
    CHECK_EQ(Request.Region, RegionId{2});
    CHECK_EQ(Request.Text, std::string("R2;"));
    CHECK(!Request.Resolved);
    CHECK_EQ(Request.RegionNode, Root->Children[1]);
  }

  StructuredTreeBuildOptions Options;
  Options.BuildRegion = [](RegionId Id, StructuredTree &Tree,
                           const StructuredCFG &) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::BasicBlock;
    Node.Block = Id;
    return Tree.addNode(std::move(Node));
  };
  StructuredTreeBuildResult Expanded =
      buildStructuredTree(Program, Cfg, Options);
  CHECK(Expanded.ok());
  const StructuredNode *ExpandedRoot =
      Expanded.Tree.getNode(Expanded.Root);
  CHECK(ExpandedRoot != nullptr && ExpandedRoot->Children.size() == 3);
  if (ExpandedRoot != nullptr && ExpandedRoot->Children.size() == 3) {
    const StructuredNode *RegionNode =
        Expanded.Tree.getNode(ExpandedRoot->Children[1]);
    CHECK(RegionNode != nullptr &&
          RegionNode->Kind == StructuredNodeKind::BasicBlock);
    if (RegionNode) {
      CHECK_EQ(RegionNode->Block, BlockId{2});
    }
    CHECK_EQ(Expanded.MaterializationRequests.size(), std::size_t{1});
    if (!Expanded.MaterializationRequests.empty()) {
      CHECK(Expanded.MaterializationRequests[0].Resolved);
      CHECK_EQ(Expanded.MaterializationRequests[0].RegionNode,
               ExpandedRoot->Children[1]);
    }
  }
}

void testBuildUnsupportedConditionsAndIndicators() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeCfgBlock(1));
  Cfg.addBlock(makeCfgBlock(2));
  Cfg.addBlock(makeCfgBlock(3));
  const std::string Source = "int x = 0;\n"
                             "x = 1;\n"
                             "if (x == 1) B1;\n"
                             "if (c1 && c2) B2;\n"
                             "if (!(x == 1)) B3;\n";
  SkeletonProgram Program = PARSE_OK(Source);

  StructuredTreeBuildResult Plain = buildStructuredTree(Program, Cfg);
  CHECK(Plain.ok());
  CHECK_EQ(Plain.MaterializationRequests.size(), std::size_t{5});
  if (Plain.MaterializationRequests.size() == 5) {
    const MaterializationRequest &Decl = Plain.MaterializationRequests[0];
    CHECK(Decl.Kind == MaterializationKind::IndicatorDeclaration);
    CHECK_EQ(Decl.Indicator, std::string("x"));
    CHECK_EQ(Decl.Value, std::int64_t{0});
    CHECK_EQ(Decl.Text, std::string("int x = 0;"));
    CHECK(!Decl.Resolved);
    const MaterializationRequest &Assign = Plain.MaterializationRequests[1];
    CHECK(Assign.Kind == MaterializationKind::IndicatorAssignment);
    CHECK_EQ(Assign.Value, std::int64_t{1});
    CHECK_EQ(Assign.Text, std::string("x = 1;"));
    const MaterializationRequest &Compare = Plain.MaterializationRequests[2];
    CHECK(Compare.Kind == MaterializationKind::IndicatorCondition);
    CHECK_EQ(Compare.Indicator, std::string("x"));
    CHECK_EQ(Compare.Value, std::int64_t{1});
    CHECK(Compare.Condition != nullptr &&
          Compare.Condition->Kind == ConditionKind::IndicatorCompare);
    CHECK(!Compare.Negated);
    const MaterializationRequest &Compound = Plain.MaterializationRequests[3];
    CHECK(Compound.Kind == MaterializationKind::CompoundCondition);
    CHECK(Compound.Condition != nullptr &&
          Compound.Condition->Kind == ConditionKind::And);
    CHECK_EQ(Compound.Text, std::string("c1 && c2"));
    const MaterializationRequest &NegatedCompare =
        Plain.MaterializationRequests[4];
    CHECK(NegatedCompare.Kind == MaterializationKind::IndicatorCondition);
    CHECK(NegatedCompare.Negated);
    CHECK_EQ(NegatedCompare.Text, std::string("!(x == 1)"));
    CHECK(NegatedCompare.Condition != nullptr &&
          NegatedCompare.Condition->Kind == ConditionKind::IndicatorCompare);
  }
  const StructuredNode *PlainRoot =
      Plain.Tree.getNode(Plain.Root);
  CHECK(PlainRoot != nullptr && PlainRoot->Kind == StructuredNodeKind::Sequence);
  if (PlainRoot) {
    CHECK_EQ(PlainRoot->Children.size(), std::size_t{3});
    for (NodeId Child : PlainRoot->Children) {
      const StructuredNode *Node = Plain.Tree.getNode(Child);
      CHECK(Node != nullptr && Node->Kind == StructuredNodeKind::If);
      if (Node) {
        CHECK(!Node->Condition.isValid());
      }
    }
    if (PlainRoot->Children.size() == 3) {
      const StructuredNode *Third =
          Plain.Tree.getNode(PlainRoot->Children[2]);
      CHECK(Third != nullptr && Third->ConditionNegated);
    }
  }
  CHECK_EQ(countIn(Plain.BlockReferenceCounts, BlockId{1}), std::size_t{1});
  CHECK_EQ(countIn(Plain.BlockReferenceCounts, BlockId{2}), std::size_t{1});
  CHECK_EQ(countIn(Plain.BlockReferenceCounts, BlockId{3}), std::size_t{1});
  CHECK_EQ(countIn(Plain.ConditionReferenceCounts, CondId{1}),
           std::size_t{1});
  CHECK_EQ(countIn(Plain.ConditionReferenceCounts, CondId{2}),
           std::size_t{1});

  StructuredTreeBuildOptions Options;
  std::size_t NextPayload = 500;
  Options.Materialize = [&NextPayload](const MaterializationRequest &)
      -> std::optional<PayloadRef> {
    return PayloadRef{NextPayload++};
  };
  StructuredTreeBuildResult Materialized =
      buildStructuredTree(Program, Cfg, Options);
  CHECK(Materialized.ok());
  CHECK_EQ(Materialized.MaterializationRequests.size(), std::size_t{5});
  for (std::size_t I = 0; I < Materialized.MaterializationRequests.size(); ++I) {
    const MaterializationRequest &Request =
        Materialized.MaterializationRequests[I];
    CHECK(Request.Resolved);
    CHECK_EQ(Request.Payload.Id, PayloadId{500 + I});
  }
  const StructuredNode *Root =
      Materialized.Tree.getNode(Materialized.Root);
  CHECK(Root != nullptr && Root->Kind == StructuredNodeKind::Sequence);
  if (Root == nullptr) {
    return;
  }
  CHECK_EQ(Root->Children.size(), std::size_t{5});
  if (Root->Children.size() != 5) {
    return;
  }
  const StructuredNode *DeclNode =
      Materialized.Tree.getNode(Root->Children[0]);
  const StructuredNode *AssignNode =
      Materialized.Tree.getNode(Root->Children[1]);
  CHECK(DeclNode != nullptr &&
        DeclNode->Kind == StructuredNodeKind::BasicBlock);
  CHECK(AssignNode != nullptr &&
        AssignNode->Kind == StructuredNodeKind::BasicBlock);
  if (DeclNode && DeclNode->Statements.size() == 1) {
    CHECK_EQ(DeclNode->Statements[0].Id, PayloadId{500});
  }
  if (AssignNode && AssignNode->Statements.size() == 1) {
    CHECK_EQ(AssignNode->Statements[0].Id, PayloadId{501});
  }
  const StructuredNode *If1 =
      Materialized.Tree.getNode(Root->Children[2]);
  const StructuredNode *If2 =
      Materialized.Tree.getNode(Root->Children[3]);
  const StructuredNode *If3 =
      Materialized.Tree.getNode(Root->Children[4]);
  CHECK(If1 != nullptr && If1->Kind == StructuredNodeKind::If);
  CHECK(If2 != nullptr && If2->Kind == StructuredNodeKind::If);
  CHECK(If3 != nullptr && If3->Kind == StructuredNodeKind::If);
  if (If1 && If2 && If3) {
    CHECK_EQ(If1->Condition.Id, PayloadId{502});
    CHECK(!If1->ConditionNegated);
    CHECK_EQ(If2->Condition.Id, PayloadId{503});
    CHECK(!If2->ConditionNegated);
    CHECK_EQ(If3->Condition.Id, PayloadId{504});
    CHECK(If3->ConditionNegated);
  }
}

void testBuildLabelGotoAndCFGValidation() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeCfgBlock(1));
  SkeletonProgram Program = PARSE_OK("start: B1;\ngoto start;");
  StructuredTreeBuildResult Result =
      buildStructuredTree(Program, Cfg);
  CHECK(Result.ok());
  const StructuredNode *Root = Result.Tree.getNode(Result.Root);
  CHECK(Root != nullptr && Root->Kind == StructuredNodeKind::Sequence);
  if (Root != nullptr) {
    CHECK_EQ(Root->Children.size(), std::size_t{2});
    if (Root->Children.size() == 2) {
      const StructuredNode *LabelWrapper =
          Result.Tree.getNode(Root->Children[0]);
      const StructuredNode *GotoNode =
          Result.Tree.getNode(Root->Children[1]);
      CHECK(LabelWrapper != nullptr &&
            LabelWrapper->Kind == StructuredNodeKind::Sequence);
      CHECK(GotoNode != nullptr &&
            GotoNode->Kind == StructuredNodeKind::Goto);
      if (GotoNode) {
        CHECK_EQ(GotoNode->Target, BlockId{1});
      }
      if (LabelWrapper && LabelWrapper->Children.size() == 2) {
        const StructuredNode *LabelNode =
            Result.Tree.getNode(LabelWrapper->Children[0]);
        const StructuredNode *BodyNode =
            Result.Tree.getNode(LabelWrapper->Children[1]);
        CHECK(LabelNode != nullptr &&
              LabelNode->Kind == StructuredNodeKind::Label);
        if (LabelNode) {
          CHECK_EQ(LabelNode->Block, BlockId{1});
        }
        CHECK(BodyNode != nullptr &&
              BodyNode->Kind == StructuredNodeKind::BasicBlock);
      }
    }
  }
  CHECK_EQ(countIn(Result.BlockReferenceCounts, BlockId{1}),
           std::size_t{1});

  StructuredCFG EmptyCfg;
  SkeletonProgram MissingBlock = PARSE_OK("B9;");
  StructuredTreeBuildResult Missing =
      buildStructuredTree(MissingBlock, EmptyCfg);
  CHECK(!Missing.ok());
  CHECK(!Missing.Diagnostics.empty());
  if (!Missing.Diagnostics.empty()) {
    const SkeletonDiagnostic &Diagnostic = Missing.Diagnostics.front();
    CHECK_EQ(Diagnostic.Loc.Line, std::size_t{1});
    CHECK_EQ(Diagnostic.Loc.Column, std::size_t{1});
    CHECK(Diagnostic.Message.find("block id 9 is not defined in StructuredCFG") !=
          std::string::npos);
  }

  StructuredTreeBuildOptions Options;
  Options.RequireBlockInCFG = false;
  StructuredTreeBuildResult Unchecked =
      buildStructuredTree(MissingBlock, EmptyCfg, Options);
  CHECK(Unchecked.ok());
  const StructuredNode *UncheckedRoot =
      Unchecked.Tree.getNode(Unchecked.Root);
  CHECK(UncheckedRoot != nullptr && UncheckedRoot->Children.size() == 1);
  if (UncheckedRoot != nullptr && UncheckedRoot->Children.size() == 1) {
    const StructuredNode *Leaf =
        Unchecked.Tree.getNode(UncheckedRoot->Children[0]);
    CHECK(Leaf != nullptr && Leaf->Kind == StructuredNodeKind::BasicBlock &&
          Leaf->Block == 9);
  }
  CHECK_EQ(countIn(Unchecked.BlockReferenceCounts, BlockId{9}),
           std::size_t{1});
}

void testErrorGotoScopeAndDeclarationSkip() {
  EXPECT_ERROR("goto L;\n"
               "int x = 0;\n"
               "L: x = 1;\n",
               SkeletonValidationOptions{}, 1, 6,
               "skips declaration of indicator variable 'x'");

  EXPECT_ERROR("goto L;\n"
               "{\n"
               "  int x = 0;\n"
               "  L: B1;\n"
               "}\n",
               SkeletonValidationOptions{}, 1, 6,
               "jumps into a deeper or different scope");

  EXPECT_ERROR("switch (s0) {\n"
               "  case 0:\n"
               "    L: B1;\n"
               "    break;\n"
               "  case 1:\n"
               "    goto L;\n"
               "    break;\n"
               "}\n",
               SkeletonValidationOptions{}, 6, 10,
               "jumps into a deeper or different scope");

  EXPECT_ERROR("switch (s0) {\n"
               "  case 0:\n"
               "    int x = 0;\n"
               "    B1;\n"
               "    break;\n"
               "  case 1:\n"
               "    x = 1;\n"
               "    break;\n"
               "}\n",
               SkeletonValidationOptions{}, 7, 5,
               "assignment to undeclared indicator variable 'x'");
}

void testLegalGotoAfterIndicatorDeclaration() {
  SkeletonProgram Forward = PARSE_OK("int x = 0;\n"
                                     "goto L;\n"
                                     "L: x = 1;\n");
  CHECK_EQ(Forward.Statements.size(), std::size_t{3});

  SkeletonProgram Backward = PARSE_OK("int x = 0;\n"
                                      "L:\n"
                                      "  x = 1;\n"
                                      "goto L;\n");
  CHECK_EQ(Backward.Statements.size(), std::size_t{3});

  SkeletonProgram SkipNestedBlock = PARSE_OK("goto L;\n"
                                             "{\n"
                                             "  int x = 0;\n"
                                             "}\n"
                                             "L: B1;\n");
  CHECK_EQ(SkipNestedBlock.Statements.size(), std::size_t{3});
}

void testErrorSentinelIdsAndMaxValidIds() {
  EXPECT_ERROR("B4294967295;", SkeletonValidationOptions{}, 1, 1,
               "id out of range");
  EXPECT_ERROR("R4294967295;", SkeletonValidationOptions{}, 1, 1,
               "id out of range");
  EXPECT_ERROR("if (c4294967295) B1;", SkeletonValidationOptions{}, 1, 5,
               "id out of range");
  EXPECT_ERROR("switch (s4294967295) { case 0: break; }",
               SkeletonValidationOptions{}, 1, 9, "id out of range");

  constexpr BlockId MaxValidBlock = 4294967294u;
  constexpr RegionId MaxValidRegion = 4294967294u;
  constexpr CondId MaxValidCond = 4294967294u;
  constexpr SwitchId MaxValidSwitch = 4294967294u;

  SkeletonProgram BlockProgram = PARSE_OK("B4294967294;");
  const Statement *BlockStmt = statementAt(BlockProgram, 0);
  CHECK(BlockStmt != nullptr && BlockStmt->Kind == StatementKind::BasicBlock);
  if (BlockStmt != nullptr) {
    CHECK_EQ(BlockStmt->Block, MaxValidBlock);
  }

  SkeletonProgram RegionProgram = PARSE_OK("R4294967294;");
  const Statement *RegionStmt = statementAt(RegionProgram, 0);
  CHECK(RegionStmt != nullptr && RegionStmt->Kind == StatementKind::Region);
  if (RegionStmt != nullptr) {
    CHECK_EQ(RegionStmt->Region, MaxValidRegion);
  }

  SkeletonProgram CondProgram = PARSE_OK("if (c4294967294) B1;");
  const Statement *CondStmt = statementAt(CondProgram, 0);
  CHECK(CondStmt != nullptr &&
        CondStmt->Condition != nullptr &&
        CondStmt->Condition->Kind == ConditionKind::CondRef);
  if (CondStmt != nullptr && CondStmt->Condition != nullptr) {
    CHECK_EQ(CondStmt->Condition->Cond, MaxValidCond);
  }

  SkeletonProgram SwitchProgram =
      PARSE_OK("switch (s4294967294) { case 0: break; }");
  const Statement *SwitchStmt = statementAt(SwitchProgram, 0);
  CHECK(SwitchStmt != nullptr &&
        SwitchStmt->Kind == StatementKind::Switch);
  if (SwitchStmt != nullptr) {
    CHECK_EQ(SwitchStmt->Switch, MaxValidSwitch);
  }
}

void testBuildSwitchCasePayloadValidation() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeCfgBlock(1));
  SkeletonProgram NegativeProgram = PARSE_OK("switch (s0) {\n"
                                             "  case -1:\n"
                                             "    B1;\n"
                                             "    break;\n"
                                             "  default:\n"
                                             "    B1;\n"
                                             "}\n");

  StructuredTreeBuildResult DefaultMapped =
      buildStructuredTree(NegativeProgram, Cfg);
  CHECK(!DefaultMapped.ok());
  CHECK(!DefaultMapped.Diagnostics.empty());
  if (!DefaultMapped.Diagnostics.empty()) {
    const SkeletonDiagnostic &Diagnostic = DefaultMapped.Diagnostics.front();
    CHECK_EQ(Diagnostic.Loc.Line, std::size_t{2});
    CHECK_EQ(Diagnostic.Loc.Column, std::size_t{3});
    CHECK(Diagnostic.Message.find("negative switch case value -1") !=
          std::string::npos);
    CHECK(Diagnostic.Message.find("default payload mapping") !=
          std::string::npos);
  }
  const StructuredNode *DefaultRoot =
      DefaultMapped.Tree.getNode(DefaultMapped.Root);
  CHECK(DefaultRoot != nullptr && DefaultRoot->Children.size() == 1);
  if (DefaultRoot != nullptr && DefaultRoot->Children.size() == 1) {
    const StructuredNode *SwitchNode =
        DefaultMapped.Tree.getNode(DefaultRoot->Children[0]);
    CHECK(SwitchNode != nullptr &&
          SwitchNode->Kind == StructuredNodeKind::Switch);
    if (SwitchNode != nullptr) {
      CHECK_EQ(SwitchNode->StructuredCases.size(), std::size_t{1});
      if (!SwitchNode->StructuredCases.empty()) {
        CHECK(!SwitchNode->StructuredCases[0].Value.isValid());
      }
    }
  }

  bool SawNegativeValue = false;
  StructuredTreeBuildOptions CustomOptions;
  CustomOptions.SwitchCasePayload =
      [&SawNegativeValue](SwitchId, std::int64_t Value,
                          const StructuredCFG &) {
        if (Value == -1) {
          SawNegativeValue = true;
        }
        return PayloadRef{7000};
      };
  StructuredTreeBuildResult CustomMapped =
      buildStructuredTree(NegativeProgram, Cfg, CustomOptions);
  CHECK(CustomMapped.ok());
  CHECK(SawNegativeValue);
  bool SawNegativeCaseValue = false;
  const StructuredNode *CustomRoot =
      CustomMapped.Tree.getNode(CustomMapped.Root);
  CHECK(CustomRoot != nullptr && CustomRoot->Children.size() == 1);
  if (CustomRoot != nullptr && CustomRoot->Children.size() == 1) {
    const StructuredNode *SwitchNode =
        CustomMapped.Tree.getNode(CustomRoot->Children[0]);
    CHECK(SwitchNode != nullptr &&
          SwitchNode->Kind == StructuredNodeKind::Switch);
    if (SwitchNode != nullptr &&
        SwitchNode->StructuredCases.size() == 1) {
      CHECK_EQ(SwitchNode->StructuredCases[0].Value.Id, PayloadId{7000});
      CHECK_EQ(SwitchNode->StructuredCases[0].Target, BlockId{1});
      CHECK_EQ(SwitchNode->DefaultTarget, BlockId{1});
      if (SwitchNode->Cases.size() == 1 &&
          SwitchNode->Cases[0].CaseValue.has_value()) {
        SawNegativeCaseValue = *SwitchNode->Cases[0].CaseValue == -1;
      }
    }
  }
  CHECK(SawNegativeCaseValue);

  StructuredTreeBuildOptions InvalidOptions;
  InvalidOptions.SwitchCasePayload =
      [](SwitchId, std::int64_t, const StructuredCFG &) {
        return PayloadRef{};
      };
  StructuredTreeBuildResult InvalidMapped =
      buildStructuredTree(NegativeProgram, Cfg, InvalidOptions);
  CHECK(!InvalidMapped.ok());
  if (!InvalidMapped.Diagnostics.empty()) {
    const SkeletonDiagnostic &Diagnostic = InvalidMapped.Diagnostics.front();
    CHECK(Diagnostic.Message.find("invalid payload") != std::string::npos);
    CHECK(Diagnostic.Message.find("case -1") != std::string::npos);
  }

  SkeletonProgram PositiveProgram =
      PARSE_OK("switch (s0) { case 2: B1; break; }");
  StructuredTreeBuildResult PositiveMapped =
      buildStructuredTree(PositiveProgram, Cfg);
  CHECK(PositiveMapped.ok());
  const StructuredNode *PositiveRoot =
      PositiveMapped.Tree.getNode(PositiveMapped.Root);
  CHECK(PositiveRoot != nullptr && PositiveRoot->Children.size() == 1);
  if (PositiveRoot != nullptr && PositiveRoot->Children.size() == 1) {
    const StructuredNode *SwitchNode =
        PositiveMapped.Tree.getNode(PositiveRoot->Children[0]);
    CHECK(SwitchNode != nullptr &&
          SwitchNode->Kind == StructuredNodeKind::Switch);
    if (SwitchNode != nullptr &&
        SwitchNode->StructuredCases.size() == 1) {
      CHECK_EQ(SwitchNode->StructuredCases[0].Value.Id, PayloadId{2});
      CHECK_EQ(SwitchNode->StructuredCases[0].Target, BlockId{1});
    }
  }
}

void testBuildSyntheticLabelAndSwitchTargets() {
  StructuredCFG Cfg;
  Cfg.addBlock(makeCfgBlock(1));
  Cfg.addBlock(makeCfgBlock(2));

  SkeletonProgram BranchLabel = PARSE_OK("L:\n"
                                         "  if (c1) B1; else B2;\n"
                                         "  goto L;\n");
  StructuredTreeBuildResult BranchResult =
      buildStructuredTree(BranchLabel, Cfg);
  CHECK(BranchResult.ok());
  CHECK_EQ(BranchResult.SyntheticLabelBlocks.size(), std::size_t{1});
  auto LabelIt = BranchResult.SyntheticLabelBlocks.find("L");
  CHECK(LabelIt != BranchResult.SyntheticLabelBlocks.end());
  if (LabelIt != BranchResult.SyntheticLabelBlocks.end()) {
    CHECK_EQ(LabelIt->second, BlockId{3});
    CHECK(LabelIt->second != InvalidBlockId);
    const StructuredNode *Root =
        BranchResult.Tree.getNode(BranchResult.Root);
    CHECK(Root != nullptr && Root->Children.size() == 2);
    if (Root != nullptr && Root->Children.size() == 2) {
      const StructuredNode *LabelWrapper =
          BranchResult.Tree.getNode(Root->Children[0]);
      const StructuredNode *GotoNode =
          BranchResult.Tree.getNode(Root->Children[1]);
      CHECK(LabelWrapper != nullptr &&
            LabelWrapper->Kind == StructuredNodeKind::Sequence);
      CHECK(GotoNode != nullptr &&
            GotoNode->Kind == StructuredNodeKind::Goto);
      if (LabelWrapper != nullptr &&
          LabelWrapper->Children.size() == 2) {
        const StructuredNode *LabelNode =
            BranchResult.Tree.getNode(LabelWrapper->Children[0]);
        const StructuredNode *IfNode =
            BranchResult.Tree.getNode(LabelWrapper->Children[1]);
        CHECK(LabelNode != nullptr &&
              LabelNode->Kind == StructuredNodeKind::Label);
        if (LabelNode != nullptr) {
          CHECK_EQ(LabelNode->Block, LabelIt->second);
          CHECK(LabelNode->Block != BlockId{1});
          CHECK(LabelNode->Block != BlockId{2});
        }
        if (GotoNode != nullptr && LabelNode != nullptr) {
          CHECK_EQ(GotoNode->Target, LabelNode->Block);
        }
        CHECK(IfNode != nullptr && IfNode->Kind == StructuredNodeKind::If);
        if (IfNode != nullptr) {
          const StructuredNode *ThenNode =
              BranchResult.Tree.getNode(IfNode->Then);
          const StructuredNode *ElseNode =
              BranchResult.Tree.getNode(IfNode->Else);
          CHECK(ThenNode != nullptr &&
                ThenNode->Kind == StructuredNodeKind::BasicBlock &&
                ThenNode->Block == 1);
          CHECK(ElseNode != nullptr &&
                ElseNode->Kind == StructuredNodeKind::BasicBlock &&
                ElseNode->Block == 2);
        }
      }
    }
  }
  CHECK_EQ(countIn(BranchResult.BlockReferenceCounts, BlockId{1}),
           std::size_t{1});
  CHECK_EQ(countIn(BranchResult.BlockReferenceCounts, BlockId{2}),
           std::size_t{1});

  SkeletonProgram ReturnLabel = PARSE_OK("L: return;\n"
                                         "goto L;\n");
  StructuredTreeBuildResult ReturnResult =
      buildStructuredTree(ReturnLabel, Cfg);
  CHECK(ReturnResult.ok());
  CHECK_EQ(ReturnResult.SyntheticLabelBlocks.size(), std::size_t{1});
  auto ReturnIt = ReturnResult.SyntheticLabelBlocks.find("L");
  CHECK(ReturnIt != ReturnResult.SyntheticLabelBlocks.end());
  if (ReturnIt != ReturnResult.SyntheticLabelBlocks.end()) {
    CHECK_EQ(ReturnIt->second, BlockId{3});
    const StructuredNode *Root =
        ReturnResult.Tree.getNode(ReturnResult.Root);
    CHECK(Root != nullptr && Root->Children.size() == 2);
    if (Root != nullptr && Root->Children.size() == 2) {
      const StructuredNode *LabelWrapper =
          ReturnResult.Tree.getNode(Root->Children[0]);
      const StructuredNode *GotoNode =
          ReturnResult.Tree.getNode(Root->Children[1]);
      CHECK(LabelWrapper != nullptr &&
            LabelWrapper->Children.size() == 2);
      if (LabelWrapper != nullptr &&
          LabelWrapper->Children.size() == 2) {
        const StructuredNode *LabelNode =
            ReturnResult.Tree.getNode(LabelWrapper->Children[0]);
        CHECK(LabelNode != nullptr &&
              LabelNode->Kind == StructuredNodeKind::Label);
        if (LabelNode != nullptr) {
          CHECK_EQ(LabelNode->Block, ReturnIt->second);
        }
        if (GotoNode != nullptr && LabelNode != nullptr) {
          CHECK_EQ(GotoNode->Target, LabelNode->Block);
        }
      }
    }
  }

  SkeletonProgram BlockLabel = PARSE_OK("L: { B1; }\n"
                                        "goto L;\n");
  StructuredTreeBuildResult BlockResult =
      buildStructuredTree(BlockLabel, Cfg);
  CHECK(BlockResult.ok());
  CHECK(BlockResult.SyntheticLabelBlocks.empty());
  const StructuredNode *BlockRoot =
      BlockResult.Tree.getNode(BlockResult.Root);
  CHECK(BlockRoot != nullptr && BlockRoot->Children.size() == 2);
  if (BlockRoot != nullptr && BlockRoot->Children.size() == 2) {
    const StructuredNode *LabelWrapper =
        BlockResult.Tree.getNode(BlockRoot->Children[0]);
    const StructuredNode *GotoNode =
        BlockResult.Tree.getNode(BlockRoot->Children[1]);
    CHECK(GotoNode != nullptr &&
          GotoNode->Kind == StructuredNodeKind::Goto &&
          GotoNode->Target == BlockId{1});
    if (LabelWrapper != nullptr &&
        LabelWrapper->Children.size() == 2) {
      const StructuredNode *LabelNode =
          BlockResult.Tree.getNode(LabelWrapper->Children[0]);
      CHECK(LabelNode != nullptr &&
            LabelNode->Kind == StructuredNodeKind::Label &&
            LabelNode->Block == BlockId{1});
    }
  }

  SkeletonProgram Combined = PARSE_OK("L: return;\n"
                                      "switch (s0) {\n"
                                      "  case 0:\n"
                                      "    if (c1) B1; else B2;\n"
                                      "    break;\n"
                                      "  default:\n"
                                      "    B1;\n"
                                      "}\n");
  StructuredTreeBuildResult CombinedResult =
      buildStructuredTree(Combined, Cfg);
  CHECK(CombinedResult.ok());
  auto CombinedLabelIt = CombinedResult.SyntheticLabelBlocks.find("L");
  CHECK(CombinedLabelIt != CombinedResult.SyntheticLabelBlocks.end());
  if (CombinedLabelIt != CombinedResult.SyntheticLabelBlocks.end()) {
    CHECK_EQ(CombinedLabelIt->second, BlockId{3});
  }
  const StructuredNode *CombinedRoot =
      CombinedResult.Tree.getNode(CombinedResult.Root);
  CHECK(CombinedRoot != nullptr && CombinedRoot->Children.size() == 2);
  if (CombinedRoot != nullptr && CombinedRoot->Children.size() == 2) {
    const StructuredNode *SwitchNode =
        CombinedResult.Tree.getNode(CombinedRoot->Children[1]);
    CHECK(SwitchNode != nullptr &&
          SwitchNode->Kind == StructuredNodeKind::Switch);
    if (SwitchNode != nullptr) {
      CHECK_EQ(SwitchNode->StructuredCases.size(), std::size_t{1});
      if (!SwitchNode->StructuredCases.empty()) {
        const BlockId Target = SwitchNode->StructuredCases[0].Target;
        CHECK(Target != InvalidBlockId);
        CHECK(Target != BlockId{1});
        CHECK(Target != BlockId{2});
        CHECK(Target != BlockId{3});
        CHECK_EQ(Target, BlockId{4});
      }
      CHECK_EQ(SwitchNode->DefaultTarget, BlockId{1});
    }
  }
}

void testErrorSwitchNonFinalGroupTermination() {
  EXPECT_ERROR("switch (s0) {\n"
               "  case 0:\n"
               "    B1;\n"
               "  case 1:\n"
               "    B2;\n"
               "    break;\n"
               "}\n",
               SkeletonValidationOptions{}, 2, 3,
               "non-final switch group must end with");

  EXPECT_ERROR("switch (s0) {\n"
               "  case 0:\n"
               "    if (c1) break;\n"
               "  case 1:\n"
               "    break;\n"
               "}\n",
               SkeletonValidationOptions{}, 2, 3,
               "non-final switch group must end with");

  SkeletonProgram SharedLabels = PARSE_OK("switch (s0) {\n"
                                          "  case 0:\n"
                                          "  case 1:\n"
                                          "    B1;\n"
                                          "    break;\n"
                                          "  default:\n"
                                          "    B2;\n"
                                          "}\n");
  CHECK_EQ(SharedLabels.Statements.size(), std::size_t{1});

  SkeletonProgram TerminatingIfElse = PARSE_OK("switch (s0) {\n"
                                               "  case 0:\n"
                                               "    if (c1) break; else return;\n"
                                               "  case 1:\n"
                                               "    B1;\n"
                                               "    break;\n"
                                               "}\n");
  CHECK_EQ(TerminatingIfElse.Statements.size(), std::size_t{1});

  SkeletonProgram TerminatingGoto = PARSE_OK("switch (s0) {\n"
                                             "  case 0:\n"
                                             "    goto done;\n"
                                             "  case 1:\n"
                                             "    break;\n"
                                             "}\n"
                                             "done: B1;\n");
  CHECK_EQ(TerminatingGoto.Statements.size(), std::size_t{2});

  SkeletonProgram TerminatingContinue =
      PARSE_OK("while (c1) {\n"
               "  switch (s0) {\n"
               "    case 0:\n"
               "      continue;\n"
               "    case 1:\n"
               "      break;\n"
               "  }\n"
               "}\n");
  CHECK_EQ(TerminatingContinue.Statements.size(), std::size_t{1});

  SkeletonProgram TerminatingUnreachable =
      PARSE_OK("switch (s0) {\n"
               "  case 0:\n"
               "    B1;\n"
               "    unreachable;\n"
               "  case 1:\n"
               "    B2;\n"
               "    break;\n"
               "}\n");
  CHECK_EQ(TerminatingUnreachable.Statements.size(), std::size_t{1});

  SkeletonProgram TerminatingInfiniteLoop =
      PARSE_OK("switch (s0) {\n"
               "  case 0:\n"
               "    while (1) {\n"
               "      B1;\n"
               "      switch (s1) {\n"
               "        case 0:\n"
               "          break;\n"
               "      }\n"
               "    }\n"
               "  case 1:\n"
               "    B2;\n"
               "    break;\n"
               "}\n");
  CHECK_EQ(TerminatingInfiniteLoop.Statements.size(), std::size_t{1});

  SkeletonProgram TerminatingDoWhileTrue =
      PARSE_OK("switch (s0) {\n"
               "  case 0:\n"
               "    do {\n"
               "      B1;\n"
               "    } while (true);\n"
               "  case 1:\n"
               "    B2;\n"
               "    break;\n"
               "}\n");
  CHECK_EQ(TerminatingDoWhileTrue.Statements.size(), std::size_t{1});

  SkeletonProgram TerminatingInfiniteLoopInternalGoto =
      PARSE_OK("switch (s0) {\n"
               "  case 0:\n"
               "    while (1) {\n"
               "      if (c1) goto IN;\n"
               "      IN: B1;\n"
               "    }\n"
               "  case 1:\n"
               "    B2;\n"
               "    break;\n"
               "}\n");
  CHECK_EQ(TerminatingInfiniteLoopInternalGoto.Statements.size(),
           std::size_t{1});

  // A goto out of an otherwise statically infinite loop may escape it.
  EXPECT_ERROR("switch (s0) {\n"
               "  case 0:\n"
               "    while (1) {\n"
               "      if (c1) goto L;\n"
               "    }\n"
               "    L: B1;\n"
               "  case 1:\n"
               "    B2;\n"
               "    break;\n"
               "}\n",
               SkeletonValidationOptions{}, 2, 3,
               "non-final switch group must end with");

  EXPECT_ERROR("switch (s0) {\n"
               "  case 0:\n"
               "    while (1) {\n"
               "      if (c1) goto L;\n"
               "    }\n"
               "  case 1:\n"
               "    B2;\n"
               "    break;\n"
               "}\n"
               "L: B1;\n",
               SkeletonValidationOptions{}, 2, 3,
               "non-final switch group must end with");

  EXPECT_ERROR("switch (s0) {\n"
               "  case 0:\n"
               "    do {\n"
               "      if (c1) goto L;\n"
               "    } while (1);\n"
               "    L: B1;\n"
               "  case 1:\n"
               "    B2;\n"
               "    break;\n"
               "}\n",
               SkeletonValidationOptions{}, 2, 3,
               "non-final switch group must end with");

  EXPECT_ERROR("switch (s0) {\n"
               "  case 0:\n"
               "    do {\n"
               "      if (c1) goto L;\n"
               "    } while (1);\n"
               "  case 1:\n"
               "    B2;\n"
               "    break;\n"
               "}\n"
               "L: B1;\n",
               SkeletonValidationOptions{}, 2, 3,
               "non-final switch group must end with");

  // A label after an unconditional transfer is a possible goto target, so
  // the following non-terminating statement keeps the group fall-through-able.
  EXPECT_ERROR("switch (s0) {\n"
               "  case 0:\n"
               "    goto L;\n"
               "    L: B1;\n"
               "  case 1:\n"
               "    B2;\n"
               "    break;\n"
               "}\n",
               SkeletonValidationOptions{}, 2, 3,
               "non-final switch group must end with");

  EXPECT_ERROR("switch (s0) {\n"
               "  case 0:\n"
               "    while (true) {\n"
               "      if (c1) break;\n"
               "    }\n"
               "  case 1:\n"
               "    B2;\n"
               "    break;\n"
               "}\n",
               SkeletonValidationOptions{}, 2, 3,
               "non-final switch group must end with");

  EXPECT_ERROR("switch (s0) {\n"
               "  case 0:\n"
               "    while (c1) {\n"
               "      B1;\n"
               "    }\n"
               "  case 1:\n"
               "    B2;\n"
               "    break;\n"
               "}\n",
               SkeletonValidationOptions{}, 2, 3,
               "non-final switch group must end with");
}

struct TestCase {
  const char *Name;
  void (*Fn)();
};

} // namespace

int main() {
  const std::vector<TestCase> Tests = {
      {"parse_precedence", testParsePrecedence},
      {"parse_nested_if_else_if_else", testParseNestedIfElseIfElse},
      {"parse_while_true_break", testParseWhileTrueBreak},
      {"parse_do_while", testParseDoWhile},
      {"parse_switch_fallthrough", testParseSwitchFallthrough},
      {"parse_unreachable_and_wide_case_values",
       testParseUnreachableAndWideCaseValues},
      {"parse_indicators", testParseIndicators},
      {"parse_block_copies_regions_comments",
       testParseBlockCopiesRegionsAndComments},
      {"parse_comments_line_tracking", testParseCommentsAndLineTracking},
      {"parse_labels_goto_transfers", testParseLabelsGotoTransfers},
      {"roundtrip_complex_program", testRoundTripComplexProgram},
      {"roundtrip_condition_precedence", testRoundTripConditionPrecedence},
      {"error_illegal_business_statement",
       testErrorIllegalBusinessStatement},
      {"error_allowed_block", testErrorAllowedBlock},
      {"error_allowed_cond", testErrorAllowedCond},
      {"error_allowed_region_switch", testErrorAllowedRegionAndSwitch},
      {"error_duplicate_label", testErrorDuplicateLabel},
      {"error_undefined_goto", testErrorUndefinedGoto},
      {"error_break_outside_loop", testErrorBreakOutsideLoop},
      {"error_continue_in_switch", testErrorContinueInSwitchNotLoop},
      {"error_undeclared_indicator", testErrorUndeclaredIndicator},
      {"error_max_block_copies", testErrorMaxBlockCopies},
      {"error_syntax_locations", testErrorSyntaxAndLocations},
      {"error_duplicate_switch_labels", testErrorDuplicateSwitchLabels},
      {"build_tree_basics", testBuildStructuredTreeBasics},
      {"build_if_condition_negated", testBuildIfConditionNegated},
      {"build_loops_and_switch", testBuildLoopsAndSwitch},
      {"build_block_copies_region", testBuildBlockCopiesAndRegion},
      {"build_unsupported_conditions_indicators",
       testBuildUnsupportedConditionsAndIndicators},
      {"build_label_goto_cfg_validation",
       testBuildLabelGotoAndCFGValidation},
      {"error_goto_scope_and_declaration_skip",
       testErrorGotoScopeAndDeclarationSkip},
      {"legal_goto_after_indicator_declaration",
       testLegalGotoAfterIndicatorDeclaration},
      {"error_sentinel_ids_and_max_valid_ids",
       testErrorSentinelIdsAndMaxValidIds},
      {"build_switch_case_payload_validation",
       testBuildSwitchCasePayloadValidation},
      {"build_synthetic_label_and_switch_targets",
       testBuildSyntheticLabelAndSwitchTargets},
      {"error_switch_non_final_group_termination",
       testErrorSwitchNonFinalGroupTermination},
  };

  int Passed = 0;
  for (const TestCase &Test : Tests) {
    const int FailuresBefore = Failures;
    Test.Fn();
    if (Failures == FailuresBefore) {
      ++Passed;
      std::cout << "[PASS] " << Test.Name << "\n";
    } else {
      std::cout << "[FAIL] " << Test.Name << "\n";
    }
  }
  std::cout << "Summary: " << Passed << "/" << Tests.size()
            << " tests passed, checks=" << Checks
            << ", failures=" << Failures << "\n";
  return Failures == 0 ? 0 : 1;
}
