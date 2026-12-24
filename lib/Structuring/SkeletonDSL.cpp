#include "notdec-backends/Structuring/SkeletonDSL.h"

#include <algorithm>
#include <cctype>
#include <cstdint>
#include <limits>
#include <string>
#include <utility>

namespace notdec::backend::structuring::skeleton {

namespace {

bool equalConditionPtr(const ConditionPtr &Lhs, const ConditionPtr &Rhs);
bool equalStatementPtr(const StatementPtr &Lhs, const StatementPtr &Rhs);
bool equalStatementList(const std::vector<StatementPtr> &Lhs,
                        const std::vector<StatementPtr> &Rhs);

std::string conditionText(const Condition &Condition);

std::string indentText(int Indent) {
  return std::string(static_cast<std::size_t>(Indent < 0 ? 0 : Indent) * 2,
                     ' ');
}

std::string simpleStatementText(const Statement &Stmt);

} // namespace

std::string SkeletonDiagnostic::toString() const {
  return std::to_string(Loc.Line) + ":" + std::to_string(Loc.Column) + ": " +
         Message;
}

ConditionPtr makeConditionConstant(bool Value) {
  auto Result = std::make_shared<Condition>();
  Result->Kind = ConditionKind::Constant;
  Result->ConstantValue = Value;
  return Result;
}

ConditionPtr makeConditionRef(CondId Cond) {
  auto Result = std::make_shared<Condition>();
  Result->Kind = ConditionKind::CondRef;
  Result->Cond = Cond;
  return Result;
}

ConditionPtr makeConditionIndicatorCompare(std::string Indicator,
                                           CompareKind Compare,
                                           std::int64_t Value) {
  auto Result = std::make_shared<Condition>();
  Result->Kind = ConditionKind::IndicatorCompare;
  Result->Indicator = std::move(Indicator);
  Result->Compare = Compare;
  Result->Value = Value;
  return Result;
}

ConditionPtr makeConditionNot(ConditionPtr Operand) {
  auto Result = std::make_shared<Condition>();
  Result->Kind = ConditionKind::Not;
  Result->Left = std::move(Operand);
  return Result;
}

ConditionPtr makeConditionAnd(ConditionPtr Lhs, ConditionPtr Rhs) {
  auto Result = std::make_shared<Condition>();
  Result->Kind = ConditionKind::And;
  Result->Left = std::move(Lhs);
  Result->Right = std::move(Rhs);
  return Result;
}

ConditionPtr makeConditionOr(ConditionPtr Lhs, ConditionPtr Rhs) {
  auto Result = std::make_shared<Condition>();
  Result->Kind = ConditionKind::Or;
  Result->Left = std::move(Lhs);
  Result->Right = std::move(Rhs);
  return Result;
}

bool Condition::operator==(const Condition &Other) const {
  return Kind == Other.Kind && ConstantValue == Other.ConstantValue &&
         Cond == Other.Cond && Indicator == Other.Indicator &&
         Compare == Other.Compare && Value == Other.Value &&
         equalConditionPtr(Left, Other.Left) &&
         equalConditionPtr(Right, Other.Right);
}

bool SwitchGroup::operator==(const SwitchGroup &Other) const {
  return Labels == Other.Labels && equalStatementList(Body, Other.Body);
}

bool Statement::operator==(const Statement &Other) const {
  return Kind == Other.Kind && Block == Other.Block &&
         Region == Other.Region && Switch == Other.Switch &&
         Name == Other.Name && Value == Other.Value &&
         equalConditionPtr(Condition, Other.Condition) &&
         equalStatementPtr(Body, Other.Body) &&
         equalStatementPtr(Else, Other.Else) &&
         equalStatementList(Statements, Other.Statements) &&
         Groups == Other.Groups;
}

bool SkeletonProgram::operator==(const SkeletonProgram &Other) const {
  return equalStatementList(Statements, Other.Statements);
}

namespace {

bool equalConditionPtr(const ConditionPtr &Lhs, const ConditionPtr &Rhs) {
  if (!Lhs || !Rhs) {
    return !Lhs && !Rhs;
  }
  return *Lhs == *Rhs;
}

bool equalStatementPtr(const StatementPtr &Lhs, const StatementPtr &Rhs) {
  if (!Lhs || !Rhs) {
    return !Lhs && !Rhs;
  }
  return *Lhs == *Rhs;
}

bool equalStatementList(const std::vector<StatementPtr> &Lhs,
                        const std::vector<StatementPtr> &Rhs) {
  if (Lhs.size() != Rhs.size()) {
    return false;
  }
  for (std::size_t I = 0; I < Lhs.size(); ++I) {
    if (!equalStatementPtr(Lhs[I], Rhs[I])) {
      return false;
    }
  }
  return true;
}

// ---------------------------------------------------------------------------
// Lexer
// ---------------------------------------------------------------------------

enum class TokenKind {
  End,
  Identifier,
  Number,
  BlockRef,
  RegionRef,
  CondRef,
  SwitchRef,
  KwInt,
  KwTrue,
  KwFalse,
  KwIf,
  KwElse,
  KwWhile,
  KwDo,
  KwSwitch,
  KwCase,
  KwDefault,
  KwBreak,
  KwContinue,
  KwReturn,
  KwUnreachable,
  KwGoto,
  LParen,
  RParen,
  LBrace,
  RBrace,
  Colon,
  Semicolon,
  Assign,
  EqEq,
  NotEq,
  Bang,
  AndAnd,
  OrOr,
  Minus,
  Plus,
};

struct Token {
  TokenKind Kind = TokenKind::End;
  std::string Text;
  SourceLocation Loc;
};

const char *tokenKindName(TokenKind Kind) {
  switch (Kind) {
  case TokenKind::End:
    return "end of input";
  case TokenKind::Identifier:
    return "identifier";
  case TokenKind::Number:
    return "integer";
  case TokenKind::BlockRef:
    return "block reference";
  case TokenKind::RegionRef:
    return "region reference";
  case TokenKind::CondRef:
    return "condition reference";
  case TokenKind::SwitchRef:
    return "switch reference";
  case TokenKind::KwInt:
    return "'int'";
  case TokenKind::KwTrue:
    return "'true'";
  case TokenKind::KwFalse:
    return "'false'";
  case TokenKind::KwIf:
    return "'if'";
  case TokenKind::KwElse:
    return "'else'";
  case TokenKind::KwWhile:
    return "'while'";
  case TokenKind::KwDo:
    return "'do'";
  case TokenKind::KwSwitch:
    return "'switch'";
  case TokenKind::KwCase:
    return "'case'";
  case TokenKind::KwDefault:
    return "'default'";
  case TokenKind::KwBreak:
    return "'break'";
  case TokenKind::KwContinue:
    return "'continue'";
  case TokenKind::KwReturn:
    return "'return'";
  case TokenKind::KwUnreachable:
    return "'unreachable'";
  case TokenKind::KwGoto:
    return "'goto'";
  case TokenKind::LParen:
    return "'('";
  case TokenKind::RParen:
    return "')'";
  case TokenKind::LBrace:
    return "'{'";
  case TokenKind::RBrace:
    return "'}'";
  case TokenKind::Colon:
    return "':'";
  case TokenKind::Semicolon:
    return "';'";
  case TokenKind::Assign:
    return "'='";
  case TokenKind::EqEq:
    return "'=='";
  case TokenKind::NotEq:
    return "'!='";
  case TokenKind::Bang:
    return "'!'";
  case TokenKind::AndAnd:
    return "'&&'";
  case TokenKind::OrOr:
    return "'||'";
  case TokenKind::Minus:
    return "'-'";
  case TokenKind::Plus:
    return "'+'";
  }
  return "token";
}

std::string describeToken(const Token &Tok) {
  if (Tok.Text.empty()) {
    return tokenKindName(Tok.Kind);
  }
  return "'" + Tok.Text + "'";
}

bool isIdentStart(char C) {
  return std::isalpha(static_cast<unsigned char>(C)) != 0 || C == '_';
}

bool isIdentContinue(char C) {
  return std::isalnum(static_cast<unsigned char>(C)) != 0 || C == '_';
}

std::optional<TokenKind> referenceKind(const std::string &Text) {
  if (Text.size() < 2) {
    return std::nullopt;
  }
  TokenKind Kind = TokenKind::Identifier;
  switch (Text[0]) {
  case 'B':
    Kind = TokenKind::BlockRef;
    break;
  case 'R':
    Kind = TokenKind::RegionRef;
    break;
  case 'c':
    Kind = TokenKind::CondRef;
    break;
  case 's':
    Kind = TokenKind::SwitchRef;
    break;
  default:
    return std::nullopt;
  }
  for (std::size_t I = 1; I < Text.size(); ++I) {
    if (Text[I] < '0' || Text[I] > '9') {
      return std::nullopt;
    }
  }
  return Kind;
}

std::optional<TokenKind> keywordKind(const std::string &Text) {
  if (Text == "int")
    return TokenKind::KwInt;
  if (Text == "true")
    return TokenKind::KwTrue;
  if (Text == "false")
    return TokenKind::KwFalse;
  if (Text == "if")
    return TokenKind::KwIf;
  if (Text == "else")
    return TokenKind::KwElse;
  if (Text == "while")
    return TokenKind::KwWhile;
  if (Text == "do")
    return TokenKind::KwDo;
  if (Text == "switch")
    return TokenKind::KwSwitch;
  if (Text == "case")
    return TokenKind::KwCase;
  if (Text == "default")
    return TokenKind::KwDefault;
  if (Text == "break")
    return TokenKind::KwBreak;
  if (Text == "continue")
    return TokenKind::KwContinue;
  if (Text == "return")
    return TokenKind::KwReturn;
  if (Text == "unreachable")
    return TokenKind::KwUnreachable;
  if (Text == "goto")
    return TokenKind::KwGoto;
  return std::nullopt;
}

class Lexer {
public:
  explicit Lexer(std::string_view Source) : Source(Source) {}

  bool tokenize(std::vector<Token> &Out, SkeletonDiagnostic &Error) {
    while (true) {
      if (!skipTrivia(Error)) {
        return false;
      }
      if (atEnd()) {
        Token EndToken;
        EndToken.Kind = TokenKind::End;
        EndToken.Loc = {Line, Column};
        Out.push_back(std::move(EndToken));
        return true;
      }

      const SourceLocation StartLoc{Line, Column};
      const std::size_t Start = Pos;
      const char C = peek();

      if (isIdentStart(C)) {
        while (!atEnd() && isIdentContinue(peek())) {
          advance();
        }
        std::string Text = currentText(Start);
        TokenKind Kind = TokenKind::Identifier;
        if (auto Keyword = keywordKind(Text)) {
          Kind = *Keyword;
        } else if (auto Ref = referenceKind(Text)) {
          Kind = *Ref;
        }
        Token Tok;
        Tok.Kind = Kind;
        Tok.Text = std::move(Text);
        Tok.Loc = StartLoc;
        Out.push_back(std::move(Tok));
        continue;
      }

      if (C >= '0' && C <= '9') {
        while (!atEnd() && peek() >= '0' && peek() <= '9') {
          advance();
        }
        Token Tok;
        Tok.Kind = TokenKind::Number;
        Tok.Text = currentText(Start);
        Tok.Loc = StartLoc;
        Out.push_back(std::move(Tok));
        continue;
      }

      TokenKind Kind = TokenKind::End;
      switch (C) {
      case '(':
        advance();
        Kind = TokenKind::LParen;
        break;
      case ')':
        advance();
        Kind = TokenKind::RParen;
        break;
      case '{':
        advance();
        Kind = TokenKind::LBrace;
        break;
      case '}':
        advance();
        Kind = TokenKind::RBrace;
        break;
      case ':':
        advance();
        Kind = TokenKind::Colon;
        break;
      case ';':
        advance();
        Kind = TokenKind::Semicolon;
        break;
      case '+':
        advance();
        Kind = TokenKind::Plus;
        break;
      case '-':
        advance();
        Kind = TokenKind::Minus;
        break;
      case '=':
        advance();
        if (!atEnd() && peek() == '=') {
          advance();
          Kind = TokenKind::EqEq;
        } else {
          Kind = TokenKind::Assign;
        }
        break;
      case '!':
        advance();
        if (!atEnd() && peek() == '=') {
          advance();
          Kind = TokenKind::NotEq;
        } else {
          Kind = TokenKind::Bang;
        }
        break;
      case '&':
        if (peek(1) == '&') {
          advance();
          advance();
          Kind = TokenKind::AndAnd;
          break;
        }
        Error = {StartLoc, "unexpected character '&' (use '&&')"};
        return false;
      case '|':
        if (peek(1) == '|') {
          advance();
          advance();
          Kind = TokenKind::OrOr;
          break;
        }
        Error = {StartLoc, "unexpected character '|' (use '||')"};
        return false;
      default: {
        std::string Message = "unexpected character '";
        Message += C;
        Message += "'";
        Error = {StartLoc, std::move(Message)};
        return false;
      }
      }

      Token Tok;
      Tok.Kind = Kind;
      Tok.Text = currentText(Start);
      Tok.Loc = StartLoc;
      Out.push_back(std::move(Tok));
    }
  }

private:
  bool atEnd() const { return Pos >= Source.size(); }

  char peek(std::size_t Offset = 0) const {
    if (Pos + Offset >= Source.size()) {
      return '\0';
    }
    return Source[Pos + Offset];
  }

  char advance() {
    char C = Source[Pos++];
    if (C == '\n') {
      ++Line;
      Column = 1;
    } else {
      ++Column;
    }
    return C;
  }

  std::string currentText(std::size_t Start) const {
    return std::string(Source.substr(Start, Pos - Start));
  }

  bool skipTrivia(SkeletonDiagnostic &Error) {
    while (!atEnd()) {
      const char C = peek();
      if (C == ' ' || C == '\t' || C == '\r' || C == '\n' || C == '\f' ||
          C == '\v') {
        advance();
        continue;
      }
      if (C == '/' && peek(1) == '/') {
        advance();
        advance();
        while (!atEnd() && peek() != '\n') {
          advance();
        }
        continue;
      }
      if (C == '/' && peek(1) == '*') {
        const SourceLocation StartLoc{Line, Column};
        advance();
        advance();
        bool Closed = false;
        while (!atEnd()) {
          if (peek() == '*' && peek(1) == '/') {
            advance();
            advance();
            Closed = true;
            break;
          }
          advance();
        }
        if (!Closed) {
          Error = {StartLoc, "unterminated block comment"};
          return false;
        }
        continue;
      }
      break;
    }
    return true;
  }

  std::string_view Source;
  std::size_t Pos = 0;
  std::size_t Line = 1;
  std::size_t Column = 1;
};

// ---------------------------------------------------------------------------
// Parser
// ---------------------------------------------------------------------------

class Parser {
public:
  explicit Parser(std::vector<Token> Tokens) : Tokens(std::move(Tokens)) {}

  bool parse(SkeletonProgram &Out, SkeletonDiagnostic &OutError) {
    while (!check(TokenKind::End) && !HasError) {
      StatementPtr Stmt = parseStatement();
      if (!Stmt || HasError) {
        break;
      }
      Out.Statements.push_back(std::move(Stmt));
    }
    if (!HasError && !check(TokenKind::End)) {
      fail(peek(), "unexpected token at top level");
    }
    if (HasError) {
      OutError = Error;
      return false;
    }
    return true;
  }

private:
  const Token &peek(std::size_t Offset = 0) const {
    const std::size_t Index = Pos + Offset;
    if (Index >= Tokens.size()) {
      return Tokens.back();
    }
    return Tokens[Index];
  }

  Token advance() {
    Token Tok = peek();
    if (Pos + 1 < Tokens.size()) {
      ++Pos;
    }
    return Tok;
  }

  bool check(TokenKind Kind) const { return peek().Kind == Kind; }

  bool match(TokenKind Kind) {
    if (!check(Kind)) {
      return false;
    }
    advance();
    return true;
  }

  bool fail(const Token &Tok, const std::string &Message) {
    if (!HasError) {
      Error = {Tok.Loc, Message};
      HasError = true;
    }
    return false;
  }

  bool expect(TokenKind Kind, const char *What) {
    if (check(Kind)) {
      advance();
      return true;
    }
    return fail(peek(), std::string("expected ") + What + ", got " +
                            describeToken(peek()));
  }

  bool parseDecimal(const Token &Tok, std::string_view Digits,
                    std::uint64_t &Out) {
    if (Digits.empty()) {
      return fail(Tok, "expected decimal digits");
    }
    std::uint64_t Value = 0;
    constexpr std::uint64_t Max = std::numeric_limits<std::uint64_t>::max();
    for (char C : Digits) {
      if (C < '0' || C > '9') {
        return fail(Tok, "invalid decimal literal");
      }
      const std::uint64_t Digit = static_cast<std::uint64_t>(C - '0');
      if (Value > (Max - Digit) / 10) {
        return fail(Tok, "integer literal out of range");
      }
      Value = Value * 10 + Digit;
    }
    Out = Value;
    return true;
  }

  bool parseIdToken(const Token &Tok, std::uint32_t &Out) {
    if (Tok.Text.size() < 2) {
      return fail(Tok, "expected numeric id");
    }
    std::uint64_t Value = 0;
    if (!parseDecimal(Tok, std::string_view(Tok.Text).substr(1), Value)) {
      return false;
    }
    if (Value >= std::numeric_limits<std::uint32_t>::max()) {
      return fail(Tok, "id out of range");
    }
    Out = static_cast<std::uint32_t>(Value);
    return true;
  }

  bool parseSignedInt(std::int64_t &Out) {
    bool Negative = false;
    if (match(TokenKind::Minus)) {
      Negative = true;
    } else if (match(TokenKind::Plus)) {
      Negative = false;
    }
    if (!check(TokenKind::Number)) {
      return fail(peek(), "expected integer constant, got " +
                              describeToken(peek()));
    }
    const Token Tok = advance();
    std::uint64_t Magnitude = 0;
    if (!parseDecimal(Tok, Tok.Text, Magnitude)) {
      return false;
    }
    const std::uint64_t MaxPositive =
        static_cast<std::uint64_t>(std::numeric_limits<std::int64_t>::max());
    if (Negative) {
      const std::uint64_t MaxNegative = MaxPositive + 1;
      if (Magnitude > MaxNegative) {
        return fail(Tok, "integer constant out of range");
      }
      if (Magnitude == MaxNegative) {
        Out = std::numeric_limits<std::int64_t>::min();
      } else {
        Out = -static_cast<std::int64_t>(Magnitude);
      }
    } else {
      if (Magnitude > MaxPositive) {
        return fail(Tok, "integer constant out of range");
      }
      Out = static_cast<std::int64_t>(Magnitude);
    }
    return true;
  }

  bool parseIndicatorValue(std::int64_t &Out) {
    if (match(TokenKind::KwTrue)) {
      Out = 1;
      return true;
    }
    if (match(TokenKind::KwFalse)) {
      Out = 0;
      return true;
    }
    if (!check(TokenKind::Minus) && !check(TokenKind::Plus) &&
        !check(TokenKind::Number)) {
      return fail(peek(),
                  "expected integer constant or 'true'/'false', got " +
                      describeToken(peek()));
    }
    return parseSignedInt(Out);
  }

  ConditionPtr parseCondition() { return parseOr(); }

  ConditionPtr parseOr() {
    ConditionPtr Lhs = parseAnd();
    if (!Lhs) {
      return nullptr;
    }
    while (check(TokenKind::OrOr)) {
      const Token Op = advance();
      (void)Op;
      ConditionPtr Rhs = parseAnd();
      if (!Rhs) {
        return nullptr;
      }
      ConditionPtr Node = std::make_shared<Condition>();
      Node->Kind = ConditionKind::Or;
      Node->Loc = Lhs->Loc;
      Node->Left = std::move(Lhs);
      Node->Right = std::move(Rhs);
      Lhs = std::move(Node);
    }
    return Lhs;
  }

  ConditionPtr parseAnd() {
    ConditionPtr Lhs = parseComparison();
    if (!Lhs) {
      return nullptr;
    }
    while (check(TokenKind::AndAnd)) {
      const Token Op = advance();
      (void)Op;
      ConditionPtr Rhs = parseComparison();
      if (!Rhs) {
        return nullptr;
      }
      ConditionPtr Node = std::make_shared<Condition>();
      Node->Kind = ConditionKind::And;
      Node->Loc = Lhs->Loc;
      Node->Left = std::move(Lhs);
      Node->Right = std::move(Rhs);
      Lhs = std::move(Node);
    }
    return Lhs;
  }

  ConditionPtr parseComparison() {
    if (check(TokenKind::Identifier) &&
        (peek(1).Kind == TokenKind::EqEq || peek(1).Kind == TokenKind::NotEq)) {
      const Token NameTok = advance();
      const Token OpTok = advance();
      std::int64_t Value = 0;
      if (!parseSignedInt(Value)) {
        return nullptr;
      }
      ConditionPtr Node = std::make_shared<Condition>();
      Node->Kind = ConditionKind::IndicatorCompare;
      Node->Loc = NameTok.Loc;
      Node->Indicator = NameTok.Text;
      Node->Compare = OpTok.Kind == TokenKind::EqEq ? CompareKind::Equal
                                                     : CompareKind::NotEqual;
      Node->Value = Value;
      return Node;
    }
    return parseUnary();
  }

  ConditionPtr parseUnary() {
    if (check(TokenKind::Bang)) {
      const Token BangTok = advance();
      ConditionPtr Operand = parseUnary();
      if (!Operand) {
        return nullptr;
      }
      ConditionPtr Node = std::make_shared<Condition>();
      Node->Kind = ConditionKind::Not;
      Node->Loc = BangTok.Loc;
      Node->Left = std::move(Operand);
      return Node;
    }
    return parsePrimary();
  }

  ConditionPtr parsePrimary() {
    const Token Tok = peek();
    switch (Tok.Kind) {
    case TokenKind::KwTrue: {
      advance();
      ConditionPtr Node = makeConditionConstant(true);
      Node->Loc = Tok.Loc;
      return Node;
    }
    case TokenKind::KwFalse: {
      advance();
      ConditionPtr Node = makeConditionConstant(false);
      Node->Loc = Tok.Loc;
      return Node;
    }
    case TokenKind::Number: {
      advance();
      std::uint64_t Value = 0;
      if (!parseDecimal(Tok, Tok.Text, Value)) {
        return nullptr;
      }
      if (Value > 1) {
        fail(Tok, "boolean constant must be 0 or 1");
        return nullptr;
      }
      ConditionPtr Node = makeConditionConstant(Value != 0);
      Node->Loc = Tok.Loc;
      return Node;
    }
    case TokenKind::CondRef: {
      advance();
      CondId Id = InvalidCondId;
      if (!parseIdToken(Tok, Id)) {
        return nullptr;
      }
      ConditionPtr Node = makeConditionRef(Id);
      Node->Loc = Tok.Loc;
      return Node;
    }
    case TokenKind::LParen: {
      advance();
      ConditionPtr Inner = parseOr();
      if (!Inner) {
        return nullptr;
      }
      if (!expect(TokenKind::RParen, "')'")) {
        return nullptr;
      }
      return Inner;
    }
    default:
      fail(Tok, "expected boolean condition, got " + describeToken(Tok));
      return nullptr;
    }
  }

  StatementPtr parseStatement() {
    const Token Tok = peek();
    switch (Tok.Kind) {
    case TokenKind::LBrace:
      return parseBlock();
    case TokenKind::BlockRef: {
      advance();
      BlockId Id = InvalidBlockId;
      if (!parseIdToken(Tok, Id)) {
        return nullptr;
      }
      if (!expect(TokenKind::Semicolon, "';'")) {
        return nullptr;
      }
      auto Stmt = std::make_shared<Statement>();
      Stmt->Kind = StatementKind::BasicBlock;
      Stmt->Loc = Tok.Loc;
      Stmt->Block = Id;
      return Stmt;
    }
    case TokenKind::RegionRef: {
      advance();
      RegionId Id = InvalidRegionId;
      if (!parseIdToken(Tok, Id)) {
        return nullptr;
      }
      if (!expect(TokenKind::Semicolon, "';'")) {
        return nullptr;
      }
      auto Stmt = std::make_shared<Statement>();
      Stmt->Kind = StatementKind::Region;
      Stmt->Loc = Tok.Loc;
      Stmt->Region = Id;
      return Stmt;
    }
    case TokenKind::KwInt:
      return parseIndicatorDeclaration();
    case TokenKind::Identifier:
      return parseIdentifierStatement();
    case TokenKind::KwIf:
      return parseIf();
    case TokenKind::KwWhile:
      return parseWhile();
    case TokenKind::KwDo:
      return parseDoWhile();
    case TokenKind::KwSwitch:
      return parseSwitch();
    case TokenKind::KwBreak: {
      advance();
      if (!expect(TokenKind::Semicolon, "';'")) {
        return nullptr;
      }
      auto Stmt = std::make_shared<Statement>();
      Stmt->Kind = StatementKind::Break;
      Stmt->Loc = Tok.Loc;
      return Stmt;
    }
    case TokenKind::KwContinue: {
      advance();
      if (!expect(TokenKind::Semicolon, "';'")) {
        return nullptr;
      }
      auto Stmt = std::make_shared<Statement>();
      Stmt->Kind = StatementKind::Continue;
      Stmt->Loc = Tok.Loc;
      return Stmt;
    }
    case TokenKind::KwReturn: {
      advance();
      if (!expect(TokenKind::Semicolon, "';'")) {
        return nullptr;
      }
      auto Stmt = std::make_shared<Statement>();
      Stmt->Kind = StatementKind::Return;
      Stmt->Loc = Tok.Loc;
      return Stmt;
    }
    case TokenKind::KwUnreachable: {
      advance();
      if (!expect(TokenKind::Semicolon, "';'")) {
        return nullptr;
      }
      auto Stmt = std::make_shared<Statement>();
      Stmt->Kind = StatementKind::Unreachable;
      Stmt->Loc = Tok.Loc;
      return Stmt;
    }
    case TokenKind::KwGoto: {
      advance();
      if (!check(TokenKind::Identifier)) {
        fail(peek(), "expected label name after 'goto', got " +
                         describeToken(peek()));
        return nullptr;
      }
      const Token NameTok = advance();
      if (!expect(TokenKind::Semicolon, "';'")) {
        return nullptr;
      }
      auto Stmt = std::make_shared<Statement>();
      Stmt->Kind = StatementKind::Goto;
      Stmt->Loc = NameTok.Loc;
      Stmt->Name = NameTok.Text;
      return Stmt;
    }
    default:
      fail(Tok, "expected statement, got " + describeToken(Tok));
      return nullptr;
    }
  }

  StatementPtr parseBlock() {
    const Token Open = advance();
    auto Stmt = std::make_shared<Statement>();
    Stmt->Kind = StatementKind::Block;
    Stmt->Loc = Open.Loc;
    while (!check(TokenKind::RBrace) && !check(TokenKind::End) && !HasError) {
      StatementPtr Child = parseStatement();
      if (!Child || HasError) {
        return nullptr;
      }
      Stmt->Statements.push_back(std::move(Child));
    }
    if (!expect(TokenKind::RBrace, "'}'")) {
      return nullptr;
    }
    return Stmt;
  }

  StatementPtr parseIndicatorDeclaration() {
    const Token IntTok = advance();
    if (!check(TokenKind::Identifier)) {
      fail(peek(), "expected indicator variable name after 'int', got " +
                       describeToken(peek()));
      return nullptr;
    }
    const Token NameTok = advance();
    if (!expect(TokenKind::Assign, "'='")) {
      return nullptr;
    }
    std::int64_t Value = 0;
    if (!parseIndicatorValue(Value)) {
      return nullptr;
    }
    if (!expect(TokenKind::Semicolon, "';'")) {
      return nullptr;
    }
    auto Stmt = std::make_shared<Statement>();
    Stmt->Kind = StatementKind::IndicatorDeclaration;
    (void)IntTok;
    Stmt->Loc = NameTok.Loc;
    Stmt->Name = NameTok.Text;
    Stmt->Value = Value;
    return Stmt;
  }

  StatementPtr parseIdentifierStatement() {
    const Token NameTok = advance();
    if (match(TokenKind::Colon)) {
      StatementPtr Body = parseStatement();
      if (!Body) {
        return nullptr;
      }
      auto Stmt = std::make_shared<Statement>();
      Stmt->Kind = StatementKind::Label;
      Stmt->Loc = NameTok.Loc;
      Stmt->Name = NameTok.Text;
      Stmt->Body = std::move(Body);
      return Stmt;
    }
    if (!match(TokenKind::Assign)) {
      fail(peek(), "expected '=' or ':' after identifier '" + NameTok.Text +
                       "', got " + describeToken(peek()));
      return nullptr;
    }
    std::int64_t Value = 0;
    if (!parseIndicatorValue(Value)) {
      return nullptr;
    }
    if (!expect(TokenKind::Semicolon, "';'")) {
      return nullptr;
    }
    auto Stmt = std::make_shared<Statement>();
    Stmt->Kind = StatementKind::IndicatorAssignment;
    Stmt->Loc = NameTok.Loc;
    Stmt->Name = NameTok.Text;
    Stmt->Value = Value;
    return Stmt;
  }

  StatementPtr parseIf() {
    const Token IfTok = advance();
    if (!expect(TokenKind::LParen, "'('")) {
      return nullptr;
    }
    ConditionPtr Cond = parseCondition();
    if (!Cond) {
      return nullptr;
    }
    if (!expect(TokenKind::RParen, "')'")) {
      return nullptr;
    }
    StatementPtr ThenStmt = parseStatement();
    if (!ThenStmt) {
      return nullptr;
    }
    StatementPtr ElseStmt;
    if (match(TokenKind::KwElse)) {
      ElseStmt = parseStatement();
      if (!ElseStmt) {
        return nullptr;
      }
    }
    auto Stmt = std::make_shared<Statement>();
    Stmt->Kind = StatementKind::If;
    Stmt->Loc = IfTok.Loc;
    Stmt->Condition = std::move(Cond);
    Stmt->Body = std::move(ThenStmt);
    Stmt->Else = std::move(ElseStmt);
    return Stmt;
  }

  StatementPtr parseWhile() {
    const Token WhileTok = advance();
    if (!expect(TokenKind::LParen, "'('")) {
      return nullptr;
    }
    ConditionPtr Cond = parseCondition();
    if (!Cond) {
      return nullptr;
    }
    if (!expect(TokenKind::RParen, "')'")) {
      return nullptr;
    }
    StatementPtr Body = parseStatement();
    if (!Body) {
      return nullptr;
    }
    auto Stmt = std::make_shared<Statement>();
    Stmt->Kind = StatementKind::While;
    Stmt->Loc = WhileTok.Loc;
    Stmt->Condition = std::move(Cond);
    Stmt->Body = std::move(Body);
    return Stmt;
  }

  StatementPtr parseDoWhile() {
    const Token DoTok = advance();
    StatementPtr Body = parseStatement();
    if (!Body) {
      return nullptr;
    }
    if (!expect(TokenKind::KwWhile, "'while'")) {
      return nullptr;
    }
    if (!expect(TokenKind::LParen, "'('")) {
      return nullptr;
    }
    ConditionPtr Cond = parseCondition();
    if (!Cond) {
      return nullptr;
    }
    if (!expect(TokenKind::RParen, "')'")) {
      return nullptr;
    }
    if (!expect(TokenKind::Semicolon, "';'")) {
      return nullptr;
    }
    auto Stmt = std::make_shared<Statement>();
    Stmt->Kind = StatementKind::DoWhile;
    Stmt->Loc = DoTok.Loc;
    Stmt->Condition = std::move(Cond);
    Stmt->Body = std::move(Body);
    return Stmt;
  }

  StatementPtr parseSwitch() {
    const Token SwitchTok = advance();
    if (!expect(TokenKind::LParen, "'('")) {
      return nullptr;
    }
    if (!check(TokenKind::SwitchRef)) {
      fail(peek(), "expected switch reference 's<id>', got " +
                       describeToken(peek()));
      return nullptr;
    }
    const Token RefTok = advance();
    SwitchId Id = InvalidSwitchId;
    if (!parseIdToken(RefTok, Id)) {
      return nullptr;
    }
    if (!expect(TokenKind::RParen, "')'")) {
      return nullptr;
    }
    if (!expect(TokenKind::LBrace, "'{'")) {
      return nullptr;
    }
    auto Stmt = std::make_shared<Statement>();
    Stmt->Kind = StatementKind::Switch;
    Stmt->Loc = SwitchTok.Loc;
    Stmt->Switch = Id;

    while (!check(TokenKind::RBrace) && !check(TokenKind::End) && !HasError) {
      SwitchGroup Group;
      Group.Loc = peek().Loc;
      while (check(TokenKind::KwCase) || check(TokenKind::KwDefault)) {
        const Token LabelTok = advance();
        if (LabelTok.Kind == TokenKind::KwCase) {
          std::int64_t Value = 0;
          if (!parseSignedInt(Value)) {
            return nullptr;
          }
          if (!expect(TokenKind::Colon, "':'")) {
            return nullptr;
          }
          SwitchLabel Label;
          Label.Value = Value;
          Label.Loc = LabelTok.Loc;
          Group.Labels.push_back(std::move(Label));
        } else {
          if (!expect(TokenKind::Colon, "':'")) {
            return nullptr;
          }
          SwitchLabel Label;
          Label.Loc = LabelTok.Loc;
          Group.Labels.push_back(std::move(Label));
        }
      }
      if (Group.Labels.empty()) {
        fail(peek(), "expected 'case' or 'default' in switch body, got " +
                         describeToken(peek()));
        return nullptr;
      }
      while (!check(TokenKind::RBrace) && !check(TokenKind::KwCase) &&
             !check(TokenKind::KwDefault) && !check(TokenKind::End) &&
             !HasError) {
        StatementPtr Child = parseStatement();
        if (!Child || HasError) {
          return nullptr;
        }
        Group.Body.push_back(std::move(Child));
      }
      Stmt->Groups.push_back(std::move(Group));
    }
    if (!expect(TokenKind::RBrace, "'}'")) {
      return nullptr;
    }
    return Stmt;
  }

  std::vector<Token> Tokens;
  std::size_t Pos = 0;
  SkeletonDiagnostic Error;
  bool HasError = false;
};

// ---------------------------------------------------------------------------
// Static validation
// ---------------------------------------------------------------------------

class Validator {
public:
  Validator(const SkeletonProgram &Program,
            const SkeletonValidationOptions &Options)
      : Program(Program), Options(Options) {}

  std::vector<SkeletonDiagnostic> run() {
    ScopeNodes.emplace_back();
    ScopeStack.push_back(0);
    walkStatements(Program.Statements);
    checkGotos();
    return std::move(Diagnostics);
  }

private:
  struct Scope {
    std::map<std::string, SourceLocation> Names;
    // (declaration index, indicator name) for declarations in this scope.
    std::vector<std::pair<std::size_t, std::string>> Declarations;
  };

  struct LabelRecord {
    SourceLocation Loc;
    std::vector<int> ScopePath;
    std::size_t DeclarationIndex = 0;
  };

  struct GotoRecord {
    SourceLocation Loc;
    std::string Name;
    std::vector<int> ScopePath;
    std::size_t DeclarationIndex = 0;
  };

  void addDiagnostic(SourceLocation Loc, std::string Message) {
    Diagnostics.push_back({Loc, std::move(Message)});
  }

  int currentScope() const {
    return ScopeStack.empty() ? 0 : ScopeStack.back();
  }

  std::vector<int> currentScopePath() const { return ScopeStack; }

  void pushScope() {
    ScopeNodes.emplace_back();
    ScopeStack.push_back(static_cast<int>(ScopeNodes.size()) - 1);
  }

  void popScope() {
    if (ScopeStack.size() > 1) {
      ScopeStack.pop_back();
    }
  }

  bool isDeclared(const std::string &Name) const {
    for (auto It = ScopeStack.rbegin(); It != ScopeStack.rend(); ++It) {
      if (ScopeNodes[*It].Names.count(Name) != 0) {
        return true;
      }
    }
    return false;
  }

  void declare(const std::string &Name, SourceLocation Loc) {
    auto &Names = ScopeNodes[currentScope()].Names;
    if (Names.count(Name) != 0) {
      addDiagnostic(Loc, "redeclaration of indicator variable '" + Name + "'");
      return;
    }
    Names.emplace(Name, Loc);
  }

  void checkGotos() {
    for (const GotoRecord &Goto : Gotos) {
      auto It = Labels.find(Goto.Name);
      if (It == Labels.end()) {
        addDiagnostic(Goto.Loc,
                      "goto to undefined label '" + Goto.Name + "'");
        continue;
      }
      const LabelRecord &Label = It->second;
      bool IsPrefix = Label.ScopePath.size() <= Goto.ScopePath.size();
      for (std::size_t I = 0;
           IsPrefix && I < Label.ScopePath.size(); ++I) {
        if (Label.ScopePath[I] != Goto.ScopePath[I]) {
          IsPrefix = false;
        }
      }
      if (!IsPrefix) {
        addDiagnostic(Goto.Loc, "goto to label '" + Goto.Name +
                                    "' jumps into a deeper or different scope");
        continue;
      }
      bool Reported = false;
      for (int ScopeId : Label.ScopePath) {
        for (const auto &Decl : ScopeNodes[ScopeId].Declarations) {
          if (Decl.first > Goto.DeclarationIndex &&
              Decl.first <= Label.DeclarationIndex) {
            addDiagnostic(Goto.Loc,
                          "goto to label '" + Goto.Name +
                              "' skips declaration of indicator variable '" +
                              Decl.second + "'");
            Reported = true;
            break;
          }
        }
        if (Reported) {
          break;
        }
      }
    }
  }

  void walkStatements(const std::vector<StatementPtr> &Stmts) {
    for (const StatementPtr &Stmt : Stmts) {
      if (Stmt) {
        walk(*Stmt);
      }
    }
  }

  void walkCondition(const ConditionPtr &Condition) {
    if (!Condition) {
      return;
    }
    switch (Condition->Kind) {
    case ConditionKind::Constant:
      break;
    case ConditionKind::CondRef:
      if (Options.AllowedConds &&
          Options.AllowedConds->count(Condition->Cond) == 0) {
        addDiagnostic(Condition->Loc, "condition id " +
                                          std::to_string(Condition->Cond) +
                                          " is not allowed");
      }
      break;
    case ConditionKind::IndicatorCompare:
      if (!isDeclared(Condition->Indicator)) {
        addDiagnostic(Condition->Loc,
                      "use of undeclared indicator variable '" +
                          Condition->Indicator + "'");
      }
      break;
    case ConditionKind::Not:
      walkCondition(Condition->Left);
      break;
    case ConditionKind::And:
    case ConditionKind::Or:
      walkCondition(Condition->Left);
      walkCondition(Condition->Right);
      break;
    }
  }

  bool statementListTerminates(
      const std::vector<StatementPtr> &Stmts) const {
    bool Reachable = true;
    for (const StatementPtr &Stmt : Stmts) {
      if (!Stmt) {
        continue;
      }
      if (Stmt->Kind == StatementKind::Label) {
        // A label may be entered by a goto even after an unconditional
        // control transfer, so it re-opens reachability for its body and
        // following statements.
        Reachable = true;
      } else if (!Reachable) {
        continue;
      }
      if (statementTerminates(Stmt)) {
        Reachable = false;
      }
    }
    return !Reachable;
  }

  static std::optional<bool>
  staticConditionValue(const ConditionPtr &Condition) {
    if (!Condition) {
      return std::nullopt;
    }
    switch (Condition->Kind) {
    case ConditionKind::Constant:
      return Condition->ConstantValue;
    case ConditionKind::Not: {
      std::optional<bool> Inner = staticConditionValue(Condition->Left);
      if (!Inner.has_value()) {
        return std::nullopt;
      }
      return !*Inner;
    }
    case ConditionKind::And: {
      std::optional<bool> Lhs = staticConditionValue(Condition->Left);
      if (Lhs.has_value() && !*Lhs) {
        return false;
      }
      std::optional<bool> Rhs = staticConditionValue(Condition->Right);
      if (Rhs.has_value() && !*Rhs) {
        return false;
      }
      if (Lhs.has_value() && Rhs.has_value()) {
        return true;
      }
      return std::nullopt;
    }
    case ConditionKind::Or: {
      std::optional<bool> Lhs = staticConditionValue(Condition->Left);
      if (Lhs.has_value() && *Lhs) {
        return true;
      }
      std::optional<bool> Rhs = staticConditionValue(Condition->Right);
      if (Rhs.has_value() && *Rhs) {
        return true;
      }
      if (Lhs.has_value() && Rhs.has_value()) {
        return false;
      }
      return std::nullopt;
    }
    case ConditionKind::CondRef:
    case ConditionKind::IndicatorCompare:
      return std::nullopt;
    }
    return std::nullopt;
  }

  // A break escapes the current loop only when it is not nested inside a
  // deeper loop or a switch (both introduce their own break target).
  bool hasBreakForCurrentLoop(const StatementPtr &Stmt) const {
    if (!Stmt) {
      return false;
    }
    switch (Stmt->Kind) {
    case StatementKind::Break:
      return true;
    case StatementKind::Block:
      return statementListHasBreakForCurrentLoop(Stmt->Statements);
    case StatementKind::If:
      return hasBreakForCurrentLoop(Stmt->Body) ||
             hasBreakForCurrentLoop(Stmt->Else);
    case StatementKind::Label:
      return hasBreakForCurrentLoop(Stmt->Body);
    case StatementKind::While:
    case StatementKind::DoWhile:
    case StatementKind::Switch:
      return false;
    default:
      return false;
    }
  }

  bool statementListHasBreakForCurrentLoop(
      const std::vector<StatementPtr> &Stmts) const {
    for (const StatementPtr &Stmt : Stmts) {
      if (hasBreakForCurrentLoop(Stmt)) {
        return true;
      }
    }
    return false;
  }

  static void collectLoopLabels(const StatementPtr &Stmt,
                                std::set<std::string> &Labels) {
    if (!Stmt) {
      return;
    }
    switch (Stmt->Kind) {
    case StatementKind::Label:
      Labels.insert(Stmt->Name);
      collectLoopLabels(Stmt->Body, Labels);
      break;
    case StatementKind::Block:
      collectLoopLabels(Stmt->Statements, Labels);
      break;
    case StatementKind::If:
      collectLoopLabels(Stmt->Body, Labels);
      collectLoopLabels(Stmt->Else, Labels);
      break;
    case StatementKind::While:
    case StatementKind::DoWhile:
      collectLoopLabels(Stmt->Body, Labels);
      break;
    case StatementKind::Switch:
      for (const SwitchGroup &Group : Stmt->Groups) {
        collectLoopLabels(Group.Body, Labels);
      }
      break;
    default:
      break;
    }
  }

  static void collectLoopLabels(const std::vector<StatementPtr> &Stmts,
                                std::set<std::string> &Labels) {
    for (const StatementPtr &Stmt : Stmts) {
      collectLoopLabels(Stmt, Labels);
    }
  }

  static bool hasEscapingGoto(const StatementPtr &Stmt,
                              const std::set<std::string> &Labels) {
    if (!Stmt) {
      return false;
    }
    switch (Stmt->Kind) {
    case StatementKind::Goto:
      return Labels.count(Stmt->Name) == 0;
    case StatementKind::Block:
      return hasEscapingGoto(Stmt->Statements, Labels);
    case StatementKind::If:
      return hasEscapingGoto(Stmt->Body, Labels) ||
             hasEscapingGoto(Stmt->Else, Labels);
    case StatementKind::Label:
      return hasEscapingGoto(Stmt->Body, Labels);
    case StatementKind::While:
    case StatementKind::DoWhile:
      return hasEscapingGoto(Stmt->Body, Labels);
    case StatementKind::Switch:
      for (const SwitchGroup &Group : Stmt->Groups) {
        if (hasEscapingGoto(Group.Body, Labels)) {
          return true;
        }
      }
      return false;
    default:
      return false;
    }
  }

  static bool hasEscapingGoto(const std::vector<StatementPtr> &Stmts,
                              const std::set<std::string> &Labels) {
    for (const StatementPtr &Stmt : Stmts) {
      if (hasEscapingGoto(Stmt, Labels)) {
        return true;
      }
    }
    return false;
  }

  // A statically infinite loop terminates (never falls through) only when
  // nothing inside its body may escape the loop: no break targeting this
  // loop and no goto targeting a label defined outside the loop body.
  bool loopBodyMayEscape(const StatementPtr &Body) const {
    if (!Body) {
      return false;
    }
    if (hasBreakForCurrentLoop(Body)) {
      return true;
    }
    std::set<std::string> LoopLabels;
    collectLoopLabels(Body, LoopLabels);
    return hasEscapingGoto(Body, LoopLabels);
  }

  bool statementTerminates(const StatementPtr &Stmt) const {
    if (!Stmt) {
      return false;
    }
    switch (Stmt->Kind) {
    case StatementKind::Break:
    case StatementKind::Continue:
    case StatementKind::Return:
    case StatementKind::Unreachable:
    case StatementKind::Goto:
      return true;
    case StatementKind::Block:
      return statementListTerminates(Stmt->Statements);
    case StatementKind::If:
      return Stmt->Body && Stmt->Else &&
             statementTerminates(Stmt->Body) &&
             statementTerminates(Stmt->Else);
    case StatementKind::While:
    case StatementKind::DoWhile: {
      std::optional<bool> Cond = staticConditionValue(Stmt->Condition);
      return Cond.has_value() && *Cond &&
             !loopBodyMayEscape(Stmt->Body);
    }
    case StatementKind::Label:
      return statementTerminates(Stmt->Body);
    default:
      return false;
    }
  }

  void walkSwitch(const Statement &Stmt) {
    if (Options.AllowedSwitches &&
        Options.AllowedSwitches->count(Stmt.Switch) == 0) {
      addDiagnostic(Stmt.Loc, "switch id " + std::to_string(Stmt.Switch) +
                                  " is not allowed");
    }
    bool HasDefault = false;
    std::set<std::int64_t> CaseValues;
    for (const SwitchGroup &Group : Stmt.Groups) {
      for (const SwitchLabel &Label : Group.Labels) {
        if (Label.isDefault()) {
          if (HasDefault) {
            addDiagnostic(Label.Loc, "duplicate 'default' label in switch");
          }
          HasDefault = true;
        } else if (!CaseValues.insert(*Label.Value).second) {
          addDiagnostic(Label.Loc, "duplicate case value " +
                                       std::to_string(*Label.Value) +
                                       " in switch");
        }
      }
    }
    const bool OldInsideSwitch = InsideSwitch;
    InsideSwitch = true;
    pushScope();
    for (std::size_t I = 0; I < Stmt.Groups.size(); ++I) {
      const SwitchGroup &Group = Stmt.Groups[I];
      pushScope();
      walkStatements(Group.Body);
      popScope();
      if (I + 1 < Stmt.Groups.size() &&
          !statementListTerminates(Group.Body)) {
        addDiagnostic(
            Group.Loc,
            "non-final switch group must end with an explicit control "
            "transfer (break, return, goto, continue, unreachable, "
            "non-escaping infinite loop, or terminating if/else)");
      }
    }
    popScope();
    InsideSwitch = OldInsideSwitch;
  }

  void walk(const Statement &Stmt) {
    switch (Stmt.Kind) {
    case StatementKind::Block:
      pushScope();
      walkStatements(Stmt.Statements);
      popScope();
      break;
    case StatementKind::BasicBlock: {
      if (Options.AllowedBlocks &&
          Options.AllowedBlocks->count(Stmt.Block) == 0) {
        addDiagnostic(Stmt.Loc, "block id " + std::to_string(Stmt.Block) +
                                    " is not allowed");
      }
      const std::size_t Count = ++BlockCounts[Stmt.Block];
      if (Options.MaxBlockCopies && Count > *Options.MaxBlockCopies) {
        addDiagnostic(Stmt.Loc,
                      "block id " + std::to_string(Stmt.Block) +
                          " referenced " + std::to_string(Count) +
                          " times, exceeding MaxBlockCopies (" +
                          std::to_string(*Options.MaxBlockCopies) + ")");
      }
      break;
    }
    case StatementKind::Region:
      if (Options.AllowedRegions &&
          Options.AllowedRegions->count(Stmt.Region) == 0) {
        addDiagnostic(Stmt.Loc, "region id " + std::to_string(Stmt.Region) +
                                    " is not allowed");
      }
      break;
    case StatementKind::IndicatorDeclaration:
      ++DeclarationCount;
      ScopeNodes[currentScope()].Declarations.emplace_back(
          DeclarationCount, Stmt.Name);
      declare(Stmt.Name, Stmt.Loc);
      break;
    case StatementKind::IndicatorAssignment:
      if (!isDeclared(Stmt.Name)) {
        addDiagnostic(Stmt.Loc, "assignment to undeclared indicator variable '" +
                                    Stmt.Name + "'");
      }
      break;
    case StatementKind::If:
      walkCondition(Stmt.Condition);
      pushScope();
      if (Stmt.Body) {
        walk(*Stmt.Body);
      }
      popScope();
      if (Stmt.Else) {
        pushScope();
        walk(*Stmt.Else);
        popScope();
      }
      break;
    case StatementKind::While:
    case StatementKind::DoWhile: {
      walkCondition(Stmt.Condition);
      const bool OldInsideLoop = InsideLoop;
      InsideLoop = true;
      pushScope();
      if (Stmt.Body) {
        walk(*Stmt.Body);
      }
      popScope();
      InsideLoop = OldInsideLoop;
      break;
    }
    case StatementKind::Switch:
      walkSwitch(Stmt);
      break;
    case StatementKind::Break:
      if (!InsideLoop && !InsideSwitch) {
        addDiagnostic(Stmt.Loc, "'break' outside of loop or switch");
      }
      break;
    case StatementKind::Continue:
      if (!InsideLoop) {
        addDiagnostic(Stmt.Loc, "'continue' outside of loop");
      }
      break;
    case StatementKind::Return:
      break;
    case StatementKind::Unreachable:
      break;
    case StatementKind::Goto:
      Gotos.push_back(
          GotoRecord{Stmt.Loc, Stmt.Name, currentScopePath(), DeclarationCount});
      break;
    case StatementKind::Label: {
      if (Labels.count(Stmt.Name) != 0) {
        addDiagnostic(Stmt.Loc, "duplicate label '" + Stmt.Name + "'");
      } else {
        Labels.emplace(
            Stmt.Name,
            LabelRecord{Stmt.Loc, currentScopePath(), DeclarationCount});
      }
      if (Stmt.Body) {
        walk(*Stmt.Body);
      }
      break;
    }
    }
  }

  const SkeletonProgram &Program;
  const SkeletonValidationOptions &Options;
  std::vector<SkeletonDiagnostic> Diagnostics;
  std::map<std::string, LabelRecord> Labels;
  std::vector<GotoRecord> Gotos;
  std::vector<Scope> ScopeNodes;
  std::vector<int> ScopeStack;
  std::size_t DeclarationCount = 0;
  std::map<BlockId, std::size_t> BlockCounts;
  bool InsideLoop = false;
  bool InsideSwitch = false;
};

// ---------------------------------------------------------------------------
// Formatting
// ---------------------------------------------------------------------------

std::string conditionText(const Condition &Condition) {
  switch (Condition.Kind) {
  case ConditionKind::Constant:
    return Condition.ConstantValue ? "true" : "false";
  case ConditionKind::CondRef:
    return "c" + std::to_string(Condition.Cond);
  case ConditionKind::IndicatorCompare:
    return Condition.Indicator +
           (Condition.Compare == CompareKind::Equal ? " == " : " != ") +
           std::to_string(Condition.Value);
  case ConditionKind::Not: {
    std::string Operand =
        Condition.Left ? conditionText(*Condition.Left) : "true";
    if (Condition.Left &&
        (Condition.Left->Kind == ConditionKind::And ||
         Condition.Left->Kind == ConditionKind::Or ||
         Condition.Left->Kind == ConditionKind::IndicatorCompare)) {
      Operand = "(" + Operand + ")";
    }
    return "!" + Operand;
  }
  case ConditionKind::And:
  case ConditionKind::Or: {
    const bool IsAnd = Condition.Kind == ConditionKind::And;
    std::string Lhs = Condition.Left ? conditionText(*Condition.Left) : "true";
    std::string Rhs =
        Condition.Right ? conditionText(*Condition.Right) : "true";
    if (Condition.Left && IsAnd &&
        Condition.Left->Kind == ConditionKind::Or) {
      Lhs = "(" + Lhs + ")";
    }
    if (Condition.Right) {
      if (IsAnd) {
        if (Condition.Right->Kind == ConditionKind::Or ||
            Condition.Right->Kind == ConditionKind::And) {
          Rhs = "(" + Rhs + ")";
        }
      } else if (Condition.Right->Kind == ConditionKind::Or) {
        Rhs = "(" + Rhs + ")";
      }
    }
    return Lhs + (IsAnd ? " && " : " || ") + Rhs;
  }
  }
  return "true";
}

std::string simpleStatementText(const Statement &Stmt) {
  switch (Stmt.Kind) {
  case StatementKind::BasicBlock:
    return "B" + std::to_string(Stmt.Block) + ";";
  case StatementKind::Region:
    return "R" + std::to_string(Stmt.Region) + ";";
  case StatementKind::IndicatorDeclaration:
    return "int " + Stmt.Name + " = " + std::to_string(Stmt.Value) + ";";
  case StatementKind::IndicatorAssignment:
    return Stmt.Name + " = " + std::to_string(Stmt.Value) + ";";
  case StatementKind::Break:
    return "break;";
  case StatementKind::Continue:
    return "continue;";
  case StatementKind::Return:
    return "return;";
  case StatementKind::Unreachable:
    return "unreachable;";
  case StatementKind::Goto:
    return "goto " + Stmt.Name + ";";
  default:
    return {};
  }
}

bool isSimpleStatement(const StatementKind Kind) {
  switch (Kind) {
  case StatementKind::BasicBlock:
  case StatementKind::Region:
  case StatementKind::IndicatorDeclaration:
  case StatementKind::IndicatorAssignment:
  case StatementKind::Break:
  case StatementKind::Continue:
  case StatementKind::Return:
  case StatementKind::Unreachable:
  case StatementKind::Goto:
    return true;
  default:
    return false;
  }
}

void formatStatementInto(const Statement &Stmt, int Indent, std::string &Out);

void formatBraceBlock(const Statement &BlockStmt, int Indent, std::string &Out,
                      bool TrailingNewline) {
  Out += "{\n";
  for (const StatementPtr &Child : BlockStmt.Statements) {
    if (Child) {
      formatStatementInto(*Child, Indent + 1, Out);
    }
  }
  Out += indentText(Indent);
  Out += "}";
  if (TrailingNewline) {
    Out += "\n";
  }
}

void formatIfInto(const Statement &Stmt, int Indent, bool LeadingIndent,
                  std::string &Out) {
  if (LeadingIndent) {
    Out += indentText(Indent);
  }
  Out += "if (" + (Stmt.Condition ? conditionText(*Stmt.Condition) : "false") +
         ")";
  const bool ThenIsBlock =
      Stmt.Body && Stmt.Body->Kind == StatementKind::Block;
  if (ThenIsBlock) {
    Out += " ";
    formatBraceBlock(*Stmt.Body, Indent, Out, false);
  } else {
    Out += "\n";
    if (Stmt.Body) {
      formatStatementInto(*Stmt.Body, Indent + 1, Out);
    }
  }
  if (Stmt.Else) {
    if (ThenIsBlock) {
      Out += " ";
    } else {
      Out += indentText(Indent);
    }
    Out += "else";
    if (Stmt.Else->Kind == StatementKind::If) {
      Out += " ";
      formatIfInto(*Stmt.Else, Indent, false, Out);
    } else if (Stmt.Else->Kind == StatementKind::Block) {
      Out += " ";
      formatBraceBlock(*Stmt.Else, Indent, Out, true);
    } else {
      Out += "\n";
      formatStatementInto(*Stmt.Else, Indent + 1, Out);
    }
  } else if (ThenIsBlock) {
    Out += "\n";
  }
}

void formatSwitchInto(const Statement &Stmt, int Indent, std::string &Out) {
  Out += indentText(Indent) + "switch (s" + std::to_string(Stmt.Switch) +
         ") {\n";
  for (const SwitchGroup &Group : Stmt.Groups) {
    for (const SwitchLabel &Label : Group.Labels) {
      if (Label.isDefault()) {
        Out += indentText(Indent + 1) + "default:\n";
      } else {
        Out += indentText(Indent + 1) + "case " +
               std::to_string(*Label.Value) + ":\n";
      }
    }
    for (const StatementPtr &Child : Group.Body) {
      if (Child) {
        formatStatementInto(*Child, Indent + 2, Out);
      }
    }
  }
  Out += indentText(Indent) + "}\n";
}

void formatStatementInto(const Statement &Stmt, int Indent, std::string &Out) {
  if (isSimpleStatement(Stmt.Kind)) {
    Out += indentText(Indent) + simpleStatementText(Stmt) + "\n";
    return;
  }
  switch (Stmt.Kind) {
  case StatementKind::Block:
    Out += indentText(Indent);
    formatBraceBlock(Stmt, Indent, Out, true);
    break;
  case StatementKind::If:
    formatIfInto(Stmt, Indent, true, Out);
    break;
  case StatementKind::While: {
    Out += indentText(Indent) + "while (" +
           (Stmt.Condition ? conditionText(*Stmt.Condition) : "false") + ")";
    if (Stmt.Body && Stmt.Body->Kind == StatementKind::Block) {
      Out += " ";
      formatBraceBlock(*Stmt.Body, Indent, Out, true);
    } else {
      Out += "\n";
      if (Stmt.Body) {
        formatStatementInto(*Stmt.Body, Indent + 1, Out);
      }
    }
    break;
  }
  case StatementKind::DoWhile: {
    const std::string Cond =
        Stmt.Condition ? conditionText(*Stmt.Condition) : "false";
    Out += indentText(Indent) + "do";
    if (Stmt.Body && Stmt.Body->Kind == StatementKind::Block) {
      Out += " ";
      formatBraceBlock(*Stmt.Body, Indent, Out, false);
      Out += " while (" + Cond + ");\n";
    } else {
      Out += "\n";
      if (Stmt.Body) {
        formatStatementInto(*Stmt.Body, Indent + 1, Out);
      }
      Out += indentText(Indent) + "while (" + Cond + ");\n";
    }
    break;
  }
  case StatementKind::Switch:
    formatSwitchInto(Stmt, Indent, Out);
    break;
  case StatementKind::Label:
    Out += indentText(Indent) + Stmt.Name + ":";
    if (Stmt.Body && Stmt.Body->Kind == StatementKind::Block) {
      Out += " ";
      formatBraceBlock(*Stmt.Body, Indent, Out, true);
    } else if (Stmt.Body && isSimpleStatement(Stmt.Body->Kind)) {
      Out += " " + simpleStatementText(*Stmt.Body) + "\n";
    } else {
      Out += "\n";
      if (Stmt.Body) {
        formatStatementInto(*Stmt.Body, Indent + 1, Out);
      }
    }
    break;
  default:
    break;
  }
}

// ---------------------------------------------------------------------------
// StructuredTree builder
// ---------------------------------------------------------------------------

// Returns the directly leading BasicBlock of a statement. Only blocks (their
// first statement) and nested labels are descended into; control-flow
// statements are opaque so labels never guess a block inside a branch, loop,
// or switch.
BlockId firstDirectBlockInStatement(const StatementPtr &Stmt);

BlockId firstDirectBlockInStatements(
    const std::vector<StatementPtr> &Stmts) {
  if (Stmts.empty()) {
    return InvalidBlockId;
  }
  return firstDirectBlockInStatement(Stmts.front());
}

BlockId firstDirectBlockInStatement(const StatementPtr &Stmt) {
  if (!Stmt) {
    return InvalidBlockId;
  }
  switch (Stmt->Kind) {
  case StatementKind::BasicBlock:
    return Stmt->Block;
  case StatementKind::Block:
    return firstDirectBlockInStatements(Stmt->Statements);
  case StatementKind::Label:
    return firstDirectBlockInStatement(Stmt->Body);
  default:
    return InvalidBlockId;
  }
}

class TreeBuilder {
public:
  TreeBuilder(const SkeletonProgram &Program, const StructuredCFG &Cfg,
              const StructuredTreeBuildOptions &Options,
              StructuredTreeBuildResult &Result)
      : Program(Program), Cfg(Cfg), Options(Options), Result(Result) {}

  void run() {
    Result.Diagnostics = validateSkeleton(Program, Options.Validation);
    initSyntheticBlockIds();
    collectLabels(Program.Statements);
    const NodeId Root = buildStatementList(Program.Statements);
    Result.Root = Root;
    Result.Tree.setRoot(Root);
  }

private:
  struct MappedCondition {
    PayloadRef Payload;
    bool Negated = false;
    bool HasConstant = false;
    bool EffectiveConstant = false;
  };

  NodeId addNode(StructuredNode Node) {
    return Result.Tree.addNode(std::move(Node));
  }

  void addDiagnostic(SourceLocation Loc, std::string Message) {
    Result.Diagnostics.push_back({Loc, std::move(Message)});
  }

  void initSyntheticBlockIds() {
    NextSyntheticBlockId = 1;
    bool HasBlock = false;
    BlockId MaxId = 0;
    for (const CFGBlock &Block : Cfg.blocks()) {
      if (Block.Id == InvalidBlockId) {
        continue;
      }
      if (!HasBlock || Block.Id > MaxId) {
        MaxId = Block.Id;
        HasBlock = true;
      }
    }
    if (HasBlock) {
      NextSyntheticBlockId = MaxId + 1;
    }
  }

  BlockId allocateSyntheticBlock(SourceLocation Loc,
                                 const std::string &Description) {
    if (NextSyntheticBlockId == InvalidBlockId) {
      addDiagnostic(Loc, "no available synthetic block id for " +
                             Description);
      return InvalidBlockId;
    }
    return NextSyntheticBlockId++;
  }

  BlockId labelTarget(const std::string &Name) const {
    auto It = LabelTargets.find(Name);
    return It == LabelTargets.end() ? InvalidBlockId : It->second;
  }

  void collectLabels(const std::vector<StatementPtr> &Stmts) {
    for (const StatementPtr &Stmt : Stmts) {
      if (Stmt) {
        collectLabels(*Stmt);
      }
    }
  }

  void collectLabels(const Statement &Stmt) {
    switch (Stmt.Kind) {
    case StatementKind::Label:
      if (LabelTargets.count(Stmt.Name) == 0) {
        BlockId Target = firstDirectBlockInStatement(Stmt.Body);
        if (Target == InvalidBlockId) {
          Target = allocateSyntheticBlock(Stmt.Loc,
                                          "label '" + Stmt.Name + "'");
          if (Target != InvalidBlockId) {
            Result.SyntheticLabelBlocks.emplace(Stmt.Name, Target);
          }
        }
        LabelTargets.emplace(Stmt.Name, Target);
      }
      if (Stmt.Body) {
        collectLabels(*Stmt.Body);
      }
      break;
    case StatementKind::Block:
      collectLabels(Stmt.Statements);
      break;
    case StatementKind::If:
      if (Stmt.Body) {
        collectLabels(*Stmt.Body);
      }
      if (Stmt.Else) {
        collectLabels(*Stmt.Else);
      }
      break;
    case StatementKind::While:
    case StatementKind::DoWhile:
      if (Stmt.Body) {
        collectLabels(*Stmt.Body);
      }
      break;
    case StatementKind::Switch:
      for (const SwitchGroup &Group : Stmt.Groups) {
        collectLabels(Group.Body);
      }
      break;
    default:
      break;
    }
  }

  void collectConditionRefs(const ConditionPtr &Condition) {
    if (!Condition) {
      return;
    }
    switch (Condition->Kind) {
    case ConditionKind::CondRef:
      ++Result.ConditionReferenceCounts[Condition->Cond];
      break;
    case ConditionKind::Not:
      collectConditionRefs(Condition->Left);
      break;
    case ConditionKind::And:
    case ConditionKind::Or:
      collectConditionRefs(Condition->Left);
      collectConditionRefs(Condition->Right);
      break;
    default:
      break;
    }
  }

  bool resolveRequest(MaterializationRequest &Request) {
    if (!Options.Materialize) {
      return false;
    }
    std::optional<PayloadRef> Payload = Options.Materialize(Request);
    if (Payload && Payload->isValid()) {
      Request.Payload = *Payload;
      Request.Resolved = true;
      return true;
    }
    return false;
  }

  MappedCondition mapCondition(const ConditionPtr &Condition,
                               bool SuppressConstantTrue) {
    MappedCondition Mapped;
    collectConditionRefs(Condition);
    if (!Condition) {
      return Mapped;
    }

    bool Negated = false;
    ConditionPtr Core = Condition;
    while (Core && Core->Kind == ConditionKind::Not) {
      Negated = !Negated;
      Core = Core->Left;
    }
    if (!Core) {
      return Mapped;
    }
    Mapped.Negated = Negated;

    if (Core->Kind == ConditionKind::Constant) {
      Mapped.HasConstant = true;
      Mapped.EffectiveConstant = Core->ConstantValue != Negated;
      if (SuppressConstantTrue && Mapped.EffectiveConstant) {
        return Mapped;
      }
      MaterializationRequest Request;
      Request.Kind = MaterializationKind::ConstantCondition;
      Request.Loc = Core->Loc;
      Request.Text = conditionText(*Condition);
      Request.Condition = Core;
      Request.Negated = Negated;
      if (resolveRequest(Request)) {
        Mapped.Payload = Request.Payload;
      }
      Result.MaterializationRequests.push_back(std::move(Request));
      return Mapped;
    }

    if (Core->Kind == ConditionKind::CondRef) {
      Mapped.Payload =
          Options.ConditionPayload
              ? Options.ConditionPayload(Core->Cond, Cfg)
              : PayloadRef{static_cast<PayloadId>(Core->Cond)};
      return Mapped;
    }

    MaterializationRequest Request;
    switch (Core->Kind) {
    case ConditionKind::IndicatorCompare:
      Request.Kind = MaterializationKind::IndicatorCondition;
      Request.Indicator = Core->Indicator;
      Request.Value = Core->Value;
      break;
    case ConditionKind::And:
    case ConditionKind::Or:
    default:
      Request.Kind = MaterializationKind::CompoundCondition;
      break;
    }
    Request.Loc = Core->Loc;
    Request.Text = conditionText(*Condition);
    Request.Condition = Core;
    Request.Negated = Negated;
    if (resolveRequest(Request)) {
      Mapped.Payload = Request.Payload;
    }
    Result.MaterializationRequests.push_back(std::move(Request));
    return Mapped;
  }

  NodeId buildStatementList(const std::vector<StatementPtr> &Stmts) {
    StructuredNode Sequence;
    Sequence.Kind = StructuredNodeKind::Sequence;
    const NodeId SeqId = addNode(std::move(Sequence));
    std::vector<NodeId> Children;
    for (const StatementPtr &Stmt : Stmts) {
      if (!Stmt) {
        continue;
      }
      const NodeId Child = buildStatement(*Stmt);
      if (Child != InvalidNodeId) {
        Children.push_back(Child);
      }
    }
    Result.Tree.nodes()[SeqId].Children = std::move(Children);
    return SeqId;
  }

  NodeId buildBasicBlock(const Statement &Stmt) {
    ++Result.BlockReferenceCounts[Stmt.Block];
    if (Options.RequireBlockInCFG && Cfg.getBlock(Stmt.Block) == nullptr) {
      addDiagnostic(Stmt.Loc, "block id " + std::to_string(Stmt.Block) +
                                  " is not defined in StructuredCFG");
    }
    std::vector<PayloadRef> Payloads;
    if (Options.BlockPayloads) {
      Payloads = Options.BlockPayloads(Stmt.Block, Cfg);
    } else if (const CFGBlock *Block = Cfg.getBodyBlock(Stmt.Block)) {
      Payloads = Block->Statements;
    } else if (const CFGBlock *Block = Cfg.getBlock(Stmt.Block)) {
      Payloads = Block->Statements;
    }
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::BasicBlock;
    Node.Block = Stmt.Block;
    Node.Statements = std::move(Payloads);
    return addNode(std::move(Node));
  }

  NodeId buildRegion(const Statement &Stmt) {
    ++Result.RegionReferenceCounts[Stmt.Region];
    MaterializationRequest Request;
    Request.Kind = MaterializationKind::FoldedRegion;
    Request.Loc = Stmt.Loc;
    Request.Text = "R" + std::to_string(Stmt.Region) + ";";
    Request.Region = Stmt.Region;
    NodeId Node = InvalidNodeId;
    bool Resolved = false;
    if (Options.BuildRegion) {
      Node = Options.BuildRegion(Stmt.Region, Result.Tree, Cfg);
      Resolved = Node != InvalidNodeId;
    }
    if (Node == InvalidNodeId) {
      StructuredNode Placeholder;
      Placeholder.Kind = StructuredNodeKind::Sequence;
      Node = addNode(std::move(Placeholder));
    }
    Request.RegionNode = Node;
    Request.Resolved = Resolved;
    Result.MaterializationRequests.push_back(std::move(Request));
    return Node;
  }

  NodeId buildIndicator(const Statement &Stmt) {
    MaterializationRequest Request;
    Request.Kind = Stmt.Kind == StatementKind::IndicatorDeclaration
                       ? MaterializationKind::IndicatorDeclaration
                       : MaterializationKind::IndicatorAssignment;
    Request.Loc = Stmt.Loc;
    Request.Text = simpleStatementText(Stmt);
    Request.Indicator = Stmt.Name;
    Request.Value = Stmt.Value;
    const bool Resolved = resolveRequest(Request);
    const PayloadRef Payload = Request.Payload;
    Result.MaterializationRequests.push_back(std::move(Request));
    if (!Resolved) {
      return InvalidNodeId;
    }
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::BasicBlock;
    Node.Block = InvalidBlockId;
    Node.Statements.push_back(Payload);
    return addNode(std::move(Node));
  }

  NodeId buildIf(const Statement &Stmt) {
    MappedCondition Mapped = mapCondition(Stmt.Condition, false);
    BlockId CondBlock = InvalidBlockId;
    if (Options.ResolveCondBlock && Stmt.Condition) {
      const Condition *Core = Stmt.Condition.get();
      while (Core != nullptr && Core->Kind == ConditionKind::Not) {
        Core = Core->Left.get();
      }
      if (Core != nullptr && Core->Kind == ConditionKind::CondRef) {
        CondBlock = Options.ResolveCondBlock(Core->Cond);
      }
    }
    const NodeId ThenId =
        Stmt.Body ? buildStatement(*Stmt.Body) : InvalidNodeId;
    const NodeId ElseId =
        Stmt.Else ? buildStatement(*Stmt.Else) : InvalidNodeId;
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::If;
    Node.Block = CondBlock;
    Node.Condition = Mapped.Payload;
    Node.ConditionNegated = Mapped.Negated;
    Node.Then = ThenId;
    Node.Else = ElseId;
    return addNode(std::move(Node));
  }

  NodeId buildWhile(const Statement &Stmt) {
    MappedCondition Mapped = mapCondition(Stmt.Condition, true);
    const NodeId BodyId =
        Stmt.Body ? buildStatement(*Stmt.Body) : InvalidNodeId;
    StructuredNode Node;
    if (Mapped.HasConstant && Mapped.EffectiveConstant) {
      Node.Kind = StructuredNodeKind::InfiniteLoop;
      Node.Condition = PayloadRef{};
      Node.ConditionNegated = false;
    } else {
      Node.Kind = StructuredNodeKind::While;
      Node.Condition = Mapped.Payload;
      Node.ConditionNegated = Mapped.Negated;
    }
    Node.Body = BodyId;
    return addNode(std::move(Node));
  }

  NodeId buildDoWhile(const Statement &Stmt) {
    MappedCondition Mapped = mapCondition(Stmt.Condition, false);
    const NodeId BodyId =
        Stmt.Body ? buildStatement(*Stmt.Body) : InvalidNodeId;
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::DoWhile;
    Node.Condition = Mapped.Payload;
    Node.ConditionNegated = Mapped.Negated;
    Node.Body = BodyId;
    return addNode(std::move(Node));
  }

  NodeId buildSwitch(const Statement &Stmt) {
    ++Result.SwitchReferenceCounts[Stmt.Switch];
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::Switch;
    if (Options.ResolveSwitchBlock) {
      Node.Block = Options.ResolveSwitchBlock(Stmt.Switch);
    }
    Node.Condition =
        Options.SwitchPayload
            ? Options.SwitchPayload(Stmt.Switch, Cfg)
            : PayloadRef{static_cast<PayloadId>(Stmt.Switch)};
    for (const SwitchGroup &Group : Stmt.Groups) {
      const NodeId BodyId = buildStatementList(Group.Body);
      BlockId Target = firstDirectBlockInStatements(Group.Body);
      if (Target == InvalidBlockId) {
        Target = allocateSyntheticBlock(Group.Loc, "switch group");
      }
      for (const SwitchLabel &Label : Group.Labels) {
        if (Label.isDefault()) {
          Node.Default = BodyId;
          Node.DefaultTarget = Target;
        } else {
          const bool UsingDefaultMapper = !Options.SwitchCasePayload;
          PayloadRef Value;
          if (Options.SwitchCasePayload) {
            Value =
                Options.SwitchCasePayload(Stmt.Switch, *Label.Value, Cfg);
          } else if (*Label.Value >= 0) {
            Value = PayloadRef{static_cast<PayloadId>(*Label.Value)};
          }
          if (!Value.isValid()) {
            if (!UsingDefaultMapper) {
              addDiagnostic(
                  Label.Loc,
                  "switch case payload mapper returned an invalid payload "
                  "for case " +
                      std::to_string(*Label.Value));
            } else if (*Label.Value < 0) {
              addDiagnostic(
                  Label.Loc,
                  "negative switch case value " +
                      std::to_string(*Label.Value) +
                      " has no valid default payload mapping");
            } else {
              addDiagnostic(
                  Label.Loc,
                  "switch case value " + std::to_string(*Label.Value) +
                      " has no valid default payload mapping");
            }
          }
          Node.StructuredCases.push_back(
              StructuredSwitchCase{Value, Target, BodyId});
          Node.Cases.push_back(SwitchCase{Value, Target, *Label.Value});
        }
      }
    }
    return addNode(std::move(Node));
  }

  NodeId buildLabel(const Statement &Stmt) {
    const BlockId Target = labelTarget(Stmt.Name);
    StructuredNode LabelNode;
    LabelNode.Kind = StructuredNodeKind::Label;
    LabelNode.Block = Target;
    const NodeId LabelId = addNode(std::move(LabelNode));
    const NodeId BodyId =
        Stmt.Body ? buildStatement(*Stmt.Body) : InvalidNodeId;
    StructuredNode Sequence;
    Sequence.Kind = StructuredNodeKind::Sequence;
    Sequence.Children.push_back(LabelId);
    if (BodyId != InvalidNodeId) {
      Sequence.Children.push_back(BodyId);
    }
    return addNode(std::move(Sequence));
  }

  NodeId buildStatement(const Statement &Stmt) {
    switch (Stmt.Kind) {
    case StatementKind::Block:
      return buildStatementList(Stmt.Statements);
    case StatementKind::BasicBlock:
      return buildBasicBlock(Stmt);
    case StatementKind::Region:
      return buildRegion(Stmt);
    case StatementKind::IndicatorDeclaration:
    case StatementKind::IndicatorAssignment:
      return buildIndicator(Stmt);
    case StatementKind::If:
      return buildIf(Stmt);
    case StatementKind::While:
      return buildWhile(Stmt);
    case StatementKind::DoWhile:
      return buildDoWhile(Stmt);
    case StatementKind::Switch:
      return buildSwitch(Stmt);
    case StatementKind::Break: {
      StructuredNode Node;
      Node.Kind = StructuredNodeKind::Break;
      return addNode(std::move(Node));
    }
    case StatementKind::Continue: {
      StructuredNode Node;
      Node.Kind = StructuredNodeKind::Continue;
      return addNode(std::move(Node));
    }
    case StatementKind::Return: {
      StructuredNode Node;
      Node.Kind = StructuredNodeKind::Return;
      return addNode(std::move(Node));
    }
    case StatementKind::Unreachable: {
      StructuredNode Node;
      Node.Kind = StructuredNodeKind::Unreachable;
      return addNode(std::move(Node));
    }
    case StatementKind::Goto: {
      StructuredNode Node;
      Node.Kind = StructuredNodeKind::Goto;
      Node.Target = labelTarget(Stmt.Name);
      return addNode(std::move(Node));
    }
    case StatementKind::Label:
      return buildLabel(Stmt);
    }
    return InvalidNodeId;
  }

  const SkeletonProgram &Program;
  const StructuredCFG &Cfg;
  const StructuredTreeBuildOptions &Options;
  StructuredTreeBuildResult &Result;
  std::map<std::string, BlockId> LabelTargets;
  BlockId NextSyntheticBlockId = InvalidBlockId;
};

} // namespace

// ---------------------------------------------------------------------------
// Public driver functions
// ---------------------------------------------------------------------------

SkeletonParseResult
parseSkeleton(std::string_view Source,
              const SkeletonValidationOptions &Options) {
  SkeletonParseResult Result;
  std::vector<Token> Tokens;
  SkeletonDiagnostic Error;
  Lexer Lex(Source);
  if (!Lex.tokenize(Tokens, Error)) {
    Result.Diagnostics.push_back(std::move(Error));
    return Result;
  }
  Parser Parse(std::move(Tokens));
  if (!Parse.parse(Result.Program, Error)) {
    Result.Program = {};
    Result.Diagnostics.push_back(std::move(Error));
    return Result;
  }
  Result.Diagnostics = validateSkeleton(Result.Program, Options);
  return Result;
}

std::vector<SkeletonDiagnostic>
validateSkeleton(const SkeletonProgram &Program,
                 const SkeletonValidationOptions &Options) {
  Validator Check(Program, Options);
  return Check.run();
}

std::string formatCondition(const Condition &Condition) {
  return conditionText(Condition);
}

std::string formatSkeleton(const SkeletonProgram &Program) {
  std::string Out;
  for (const StatementPtr &Stmt : Program.Statements) {
    if (Stmt) {
      formatStatementInto(*Stmt, 0, Out);
    }
  }
  return Out;
}

StructuredTreeBuildResult
buildStructuredTree(const SkeletonProgram &Program, const StructuredCFG &Cfg,
                    const StructuredTreeBuildOptions &Options) {
  StructuredTreeBuildResult Result;
  TreeBuilder Builder(Program, Cfg, Options, Result);
  Builder.run();
  return Result;
}

} // namespace notdec::backend::structuring::skeleton
