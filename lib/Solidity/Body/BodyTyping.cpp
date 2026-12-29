#include "BodyBuilderInternal.h"

namespace notdec::backend::solidity::detail {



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
  if (Id == nullptr || currentContext().ParameterTypes == nullptr) {
    return false;
  }
  auto It = currentContext().ParameterTypes->find(Id->Name);
  return It != currentContext().ParameterTypes->end() && It->second == "address";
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
  if (const auto *Index = std::get_if<IndexAccessExpr>(&Expr->Node)) {
    const auto *Base =
        Index->Base == nullptr
            ? nullptr
            : std::get_if<IdentifierExpr>(&Index->Base->Node);
    if (Base == nullptr || currentContext().ParameterTypes == nullptr) {
      return false;
    }
    auto It = currentContext().ParameterTypes->find(Base->Name);
    return It != currentContext().ParameterTypes->end() &&
           It->second == "address[]";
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
  return currentContext().ReturnTypes != nullptr && !currentContext().ReturnTypes->empty() &&
         currentContext().ReturnTypes->front() == "bool";
}


// valueExpr() unwraps zext i1, so a word stored from a comparison still prints
// as a Solidity bool.  Contexts that need a word (multi-word ABI returns) have
// to lower such expressions to 0/1.
bool isBoolValuedExpr(const ExprPtr &Expr) {
  if (Expr == nullptr) {
    return false;
  }
  if (const auto *Id = std::get_if<IdentifierExpr>(&Expr->Node)) {
    if (currentContext().ParameterTypes == nullptr) {
      return false;
    }
    auto It = currentContext().ParameterTypes->find(Id->Name);
    return It != currentContext().ParameterTypes->end() && It->second == "bool";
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


bool isAddressStorageIdentifierExpr(const ExprPtr &Expr) {
  const auto *Id =
      Expr == nullptr ? nullptr : std::get_if<IdentifierExpr>(&Expr->Node);
  if (Id == nullptr) {
    return false;
  }
  for (const auto &Entry : storageSlotLayouts()) {
    const StorageSlotLayout &Layout = Entry.second;
    if (!Layout.Active) {
      continue;
    }
    if (!Layout.Split) {
      if (Layout.SingleName == Id->Name && Layout.SingleType == "address") {
        return true;
      }
    } else {
      for (const StorageFieldLayout &Field : Layout.Fields) {
        if (Field.Name == Id->Name && Field.Type == "address") {
          return true;
        }
      }
    }
  }
  return false;
}

bool isAddressValuedForReturn(const ExprPtr &Expr) {
  return isAddressValuedExpr(Expr) || isAddressStorageIdentifierExpr(Expr);
}

bool isSingleArgCallExprNamed(const ExprPtr &Expr, llvm::StringRef Name,
                              ExprPtr *ArgOut = nullptr) {
  const auto *Call =
      Expr == nullptr ? nullptr : std::get_if<CallExpr>(&Expr->Node);
  if (Call == nullptr || Call->Callee == nullptr ||
      Call->Arguments.size() != 1) {
    return false;
  }
  const auto *Callee =
      std::get_if<IdentifierExpr>(&Call->Callee->Node);
  if (Callee == nullptr || Callee->Name != Name) {
    return false;
  }
  if (ArgOut != nullptr) {
    *ArgOut = Call->Arguments.front();
  }
  return true;
}

bool isAddressLikeConditionalBranch(const ExprPtr &Expr) {
  if (Expr == nullptr) {
    return false;
  }
  if (isAddressValuedForReturn(Expr)) {
    return true;
  }
  if (isSingleArgCallExprNamed(Expr, "address") ||
      isSingleArgCallExprNamed(Expr, "payable") ||
      isSingleArgCallExprNamed(Expr, "uint160")) {
    return true;
  }
  ExprPtr Inner;
  return isSingleArgCallExprNamed(Expr, "uint256", &Inner) &&
         isSingleArgCallExprNamed(Inner, "uint160");
}

// Address-typed contexts need an address expression.  Keep already-address-
// valued values (msg.sender, address parameters/storage, tx.origin, ...)
// unwrapped, peel redundant uint160()/uint256(uint160())/address() wrappers,
// and otherwise safely narrow the recovered word through uint160.  Constant
// zero prints as address(0).  Reusing this helper avoids nested fourfold casts
// such as address(uint160(uint256(uint160(x)))).
ExprPtr makeAddressExpr(ExprPtr Expr) {
  auto Address0 = []() {
    return makeExpr(CallExpr{makeExpr(IdentifierExpr{"address"}),
                             {makeExpr(LiteralExpr{"0", ""})}, {}});
  };
  if (Expr == nullptr) {
    return Address0();
  }
  if (const auto *Literal = std::get_if<LiteralExpr>(&Expr->Node)) {
    if (Literal->Text == "0") {
      return Address0();
    }
    return makeExpr(CallExpr{
        makeExpr(IdentifierExpr{"address"}),
        {makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint160"}),
                           {std::move(Expr)}, {}})},
        {}});
  }
  if (isBoolValuedExpr(Expr)) {
    ExprPtr Cond = makeExpr(ConditionalExpr{
        std::move(Expr), makeExpr(LiteralExpr{"1", ""}),
        makeExpr(LiteralExpr{"0", ""})});
    return makeAddressExpr(std::move(Cond));
  }
  if (const auto *Cond = std::get_if<ConditionalExpr>(&Expr->Node)) {
    if (isAddressLikeConditionalBranch(Cond->TrueValue) ||
        isAddressLikeConditionalBranch(Cond->FalseValue)) {
      ConditionalExpr New = *Cond;
      New.TrueValue = makeAddressExpr(std::move(New.TrueValue));
      New.FalseValue = makeAddressExpr(std::move(New.FalseValue));
      return makeExpr(std::move(New));
    }
    // A numeric conditional such as `arg0 ? 1 : 0` stays a compact word
    // inside the outer address(uint160(...)) wrap.
  }
  if (isAddressValuedForReturn(Expr)) {
    if (isAddressPayableValuedExpr(Expr)) {
      return makeExpr(CallExpr{makeExpr(IdentifierExpr{"address"}),
                               {std::move(Expr)}, {}});
    }
    return Expr;
  }
  ExprPtr Inner;
  if (isSingleArgCallExprNamed(Expr, "address", &Inner)) {
    ExprPtr InnerArg;
    if (isSingleArgCallExprNamed(Inner, "uint160", &InnerArg)) {
      return makeAddressExpr(std::move(InnerArg));
    }
    if (isAddressValuedForReturn(Inner) ||
        isAddressLikeConditionalBranch(Inner)) {
      return makeAddressExpr(std::move(Inner));
    }
    return Expr;
  }
  if (isSingleArgCallExprNamed(Expr, "payable", &Inner)) {
    return makeAddressExpr(std::move(Inner));
  }
  if (isSingleArgCallExprNamed(Expr, "uint160", &Inner)) {
    return makeAddressExpr(std::move(Inner));
  }
  if (isSingleArgCallExprNamed(Expr, "uint256", &Inner)) {
    ExprPtr InnerArg;
    if (isSingleArgCallExprNamed(Inner, "uint160", &InnerArg)) {
      return makeAddressExpr(std::move(InnerArg));
    }
    if (isAddressValuedForReturn(Inner)) {
      return makeAddressExpr(std::move(Inner));
    }
  }
  return makeExpr(CallExpr{
      makeExpr(IdentifierExpr{"address"}),
      {makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint160"}),
                         {std::move(Expr)}, {}})},
      {}});
}

// selfdestruct requires address payable.  Keep payable values (block.coinbase,
// payable(...)) untouched and add exactly one payable() wrapper otherwise.
ExprPtr makeAddressPayableExpr(ExprPtr Expr) {
  if (Expr != nullptr) {
    if (isAddressPayableValuedExpr(Expr) ||
        isSingleArgCallExprNamed(Expr, "payable")) {
      return Expr;
    }
  }
  ExprPtr Address = makeAddressExpr(std::move(Expr));
  if (isAddressPayableValuedExpr(Address) ||
      isSingleArgCallExprNamed(Address, "payable")) {
    return Address;
  }
  return makeExpr(CallExpr{makeExpr(IdentifierExpr{"payable"}),
                           {std::move(Address)}, {}});
}

ExprPtr makeAddressReturnExpr(ExprPtr Expr) {
  return makeAddressExpr(std::move(Expr));
}

ExprPtr makeBoolReturnExpr(ExprPtr Expr, const llvm::Value &Stored) {
  if (std::optional<llvm::APInt> C = constantIntValue(&Stored)) {
    if (C->isZero()) {
      return makeExpr(LiteralExpr{"false", ""});
    }
    if (C->isOne()) {
      return makeExpr(LiteralExpr{"true", ""});
    }
  }
  if (Expr != nullptr) {
    if (const auto *Literal = std::get_if<LiteralExpr>(&Expr->Node)) {
      if (Literal->Text == "0") {
        return makeExpr(LiteralExpr{"false", ""});
      }
      if (Literal->Text == "1") {
        return makeExpr(LiteralExpr{"true", ""});
      }
      if (Literal->Text == "false" || Literal->Text == "true") {
        return Expr;
      }
    }
  }
  if (isUnresolvedExpr(Expr)) {
    // An unresolved word prints as an integer placeholder, which Solidity
    // rejects as a bool return.  Comparing it with zero keeps the placeholder
    // (and its debug name) while making the expression bool-typed.
    return makeBinaryExpr(std::move(Expr), "!=",
                          makeExpr(LiteralExpr{"0", ""}), 3);
  }
  if (isBoolValuedExpr(Expr)) {
    return Expr;
  }
  if (const auto *Cond =
          Expr == nullptr ? nullptr : std::get_if<ConditionalExpr>(&Expr->Node)) {
    ConditionalExpr New = *Cond;
    New.TrueValue = makeBoolReturnExpr(std::move(New.TrueValue), Stored);
    New.FalseValue = makeBoolReturnExpr(std::move(New.FalseValue), Stored);
    return makeExpr(std::move(New));
  }
  return makeBinaryExpr(std::move(Expr), "!=",
                        makeExpr(LiteralExpr{"0", ""}), 3);
}

// ABI returns are declared per recovered slot (address, bool, intN or
// uint256).  Render each slot value so the returned expression matches its
// declared Solidity type.
ExprPtr wordReturnExpr(ExprPtr Expr, const llvm::Value &Stored,
                       unsigned SlotIndex) {
  const std::vector<std::string> *ReturnTypes =
      currentContext().ReturnTypes;
  const std::string SlotType =
      (ReturnTypes != nullptr && SlotIndex < ReturnTypes->size())
          ? (*ReturnTypes)[SlotIndex]
          : std::string("uint256");
  if (SlotType == "address") {
    return makeAddressReturnExpr(std::move(Expr));
  }
  if (SlotType == "bool") {
    return makeBoolReturnExpr(std::move(Expr), Stored);
  }
  Expr = wordCastAddressExpr(std::move(Expr));
  if (Stored.getType()->isIntegerTy(1) || isBoolValuedExpr(Expr)) {
    return makeExpr(ConditionalExpr{std::move(Expr),
                                    makeExpr(LiteralExpr{"1", ""}),
                                    makeExpr(LiteralExpr{"0", ""})});
  }
  const bool SignedReturn =
      signedIntegerTypeWidth(SlotType).has_value();
  if (!SignedReturn && isSignedIntegerExpr(Expr)) {
    return wordOperandExpr(std::move(Expr), Stored, /*AllowSigned=*/false);
  }
  return Expr;
}


std::optional<std::vector<ExprPtr>>
multiWordReturnElements(const llvm::Value &V, std::size_t Count,
                        unsigned Depth) {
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
  // Fields the source never overrode can come from an aggregate base that is
  // not a literal constant: a multi-word helper call, a demoted struct slot
  // load, or a select over those.  Those bases already yield word-typed
  // expressions, so they are kept separate from the insertvalue operands that
  // still need wordOperandExpr().
  std::vector<ExprPtr> BaseValues(Count, nullptr);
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
  } else if (llvm::isa<llvm::UndefValue, llvm::PoisonValue,
                        llvm::ConstantAggregateZero>(Current)) {
    // A field the source never set stays zero.
  } else if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(Current)) {
    if (currentContext().StructReturns == nullptr) {
      return std::nullopt;
    }
    auto It = currentContext().StructReturns->find(Call);
    const auto *Struct = llvm::dyn_cast<llvm::StructType>(Call->getType());
    if (It == currentContext().StructReturns->end() || Struct == nullptr ||
        Struct->getNumElements() != Count || It->second.size() != Count) {
      return std::nullopt;
    }
    for (std::size_t I = 0; I < Count; ++I) {
      if (Elements[I] == nullptr) {
        BaseValues[I] = makeExpr(IdentifierExpr{It->second[I]});
      }
    }
  } else if (const auto *Load = llvm::dyn_cast<llvm::LoadInst>(Current)) {
    const std::vector<std::string> *Names =
        demotedStructSlotNames(Load->getPointerOperand());
    if (Names == nullptr || Names->size() != Count) {
      return std::nullopt;
    }
    for (std::size_t I = 0; I < Count; ++I) {
      if (Elements[I] == nullptr) {
        BaseValues[I] = makeExpr(IdentifierExpr{(*Names)[I]});
      }
    }
  } else if (llvm::isa<llvm::SelectInst>(Current)) {
    auto Base = multiWordReturnElements(*Current, Count, Depth + 1);
    if (!Base) {
      return std::nullopt;
    }
    for (std::size_t I = 0; I < Count; ++I) {
      if (Elements[I] == nullptr) {
        BaseValues[I] = std::move((*Base)[I]);
      }
    }
  } else {
    return std::nullopt;
  }
  std::vector<ExprPtr> Values;
  Values.reserve(Count);
  for (std::size_t I = 0; I < Count; ++I) {
    if (Elements[I] != nullptr) {
      ExprPtr Expr = wordOperandExpr(valueExpr(*Elements[I]), *Elements[I]);
      if (containsUnresolvedValue(Expr) || containsBareDynamicValue(Expr)) {
        return std::nullopt;
      }
      Values.push_back(std::move(Expr));
    } else if (BaseValues[I] != nullptr) {
      if (containsUnresolvedValue(BaseValues[I]) ||
          containsBareDynamicValue(BaseValues[I])) {
        return std::nullopt;
      }
      Values.push_back(std::move(BaseValues[I]));
    } else {
      Values.push_back(makeExpr(LiteralExpr{"0", ""}));
    }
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
  if (currentContext().ReturnTypes == nullptr || currentContext().ReturnTypes->size() != Count) {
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
        if (!Result.has_value() &&
            (Callee->Name == "__evm_sdiv" || Callee->Name == "__evm_smod")) {
          Result = 256;
        }
      }
    }
  } else if (const auto *Id = std::get_if<IdentifierExpr>(&Expr->Node)) {
    if (currentContext().ParameterTypes != nullptr) {
      auto It = currentContext().ParameterTypes->find(Id->Name);
      if (It != currentContext().ParameterTypes->end()) {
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
      if (currentContext().ParameterTypes != nullptr) {
        auto It = currentContext().ParameterTypes->find(Id->Name);
        Result = It != currentContext().ParameterTypes->end() &&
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
                       bool KeepPlainDecimalLiteral) {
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
      copyExprRole(Expr.get(), Result.get());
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

// A helper body is only emitted when every value in it could be recovered;
// otherwise the call site keeps its explicit TODO instead of moving the same
// unresolved value into a generated function.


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
    if (currentContext().ParameterTypes != nullptr) {
      auto It = currentContext().ParameterTypes->find(Name.str());
      if (It != currentContext().ParameterTypes->end()) {
        const std::string &Type = It->second;
        if (Type == "bytes" || Type == "string" ||
            Type.find('[') != std::string::npos) {
          return true;
        }
      }
    }
    if (currentContext().StorageSlots != nullptr) {
      for (const auto &Entry : *currentContext().StorageSlots) {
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
  ExprPtr Expr = valueExpr(V);
  if (isBoolValuedExpr(Expr)) {
    // Solidity rejects `bool != 0`; convert a bool-valued operand to its
    // 0/1 word representation before the zero comparison.
    Expr = wordOperandExpr(std::move(Expr), V);
  }
  return makeBinaryExpr(std::move(Expr), Operator,
                        makeExpr(LiteralExpr{"0", ""}), 3);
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
                                            unsigned Depth) {
  if (V == nullptr || Depth > 8) {
    return std::nullopt;
  }
  if (const auto *C = llvm::dyn_cast<llvm::ConstantInt>(V)) {
    return C->getValue();
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V)) {
    const llvm::Function *Callee = Call->getCalledFunction();
    if (Callee == nullptr) {
      return std::nullopt;
    }
    const llvm::StringRef Name = Callee->getName();
    auto EvalArg = [&](unsigned Index) -> std::optional<llvm::APInt> {
      if (Index >= Call->arg_size()) {
        return std::nullopt;
      }
      return evalConstantWord(Call->getArgOperand(Index), Depth + 1);
    };
    if (Name == "evm_shl" || Name == "evm_shr" || Name == "evm_sar") {
      if (Call->arg_size() != 2) {
        return std::nullopt;
      }
      std::optional<llvm::APInt> Shift = EvalArg(0);
      std::optional<llvm::APInt> Value = EvalArg(1);
      if (!Shift.has_value() || !Value.has_value()) {
        return std::nullopt;
      }
      const unsigned Width = Value->getBitWidth();
      if (Shift->uge(Width)) {
        if (Name == "evm_shl" || Name == "evm_shr") {
          return llvm::APInt(Width, 0);
        }
        return Value->isNegative() ? llvm::APInt::getAllOnes(Width)
                                   : llvm::APInt(Width, 0);
      }
      const unsigned Amount = Shift->getZExtValue();
      if (Name == "evm_shl") {
        return Value->shl(Amount);
      }
      if (Name == "evm_shr") {
        return Value->lshr(Amount);
      }
      return Value->ashr(Amount);
    }
    if (Name == "evm_exp" || Name == "evm_div" || Name == "evm_mod" ||
        Name == "evm_sdiv" || Name == "evm_smod") {
      if (Call->arg_size() != 2) {
        return std::nullopt;
      }
      std::optional<llvm::APInt> L = EvalArg(0);
      std::optional<llvm::APInt> R = EvalArg(1);
      if (!L.has_value() || !R.has_value() ||
          L->getBitWidth() != R->getBitWidth()) {
        return std::nullopt;
      }
      const unsigned Width = L->getBitWidth();
      if (Name == "evm_exp") {
        llvm::APInt Result(Width, 1);
        llvm::APInt Base = *L;
        llvm::APInt Exponent = *R;
        while (!Exponent.isZero()) {
          if (Exponent[0]) {
            Result *= Base;
          }
          Exponent.lshrInPlace(1);
          if (!Exponent.isZero()) {
            Base *= Base;
          }
        }
        return Result;
      }
      if (Name == "evm_div") {
        return R->isZero() ? llvm::APInt(Width, 0) : L->udiv(*R);
      }
      if (Name == "evm_mod") {
        return R->isZero() ? llvm::APInt(Width, 0) : L->urem(*R);
      }
      const llvm::APInt SignedMin = llvm::APInt::getSignedMinValue(Width);
      const llvm::APInt MinusOne = llvm::APInt::getAllOnes(Width);
      if (Name == "evm_sdiv") {
        if (R->isZero()) {
          return llvm::APInt(Width, 0);
        }
        if (*L == SignedMin && *R == MinusOne) {
          return *L;
        }
        return L->sdiv(*R);
      }
      if (R->isZero()) {
        return llvm::APInt(Width, 0);
      }
      if (*L == SignedMin && *R == MinusOne) {
        return llvm::APInt(Width, 0);
      }
      return L->srem(*R);
    }
    if (Name == "evm_signextend") {
      if (Call->arg_size() != 2) {
        return std::nullopt;
      }
      std::optional<llvm::APInt> ByteIndex = EvalArg(0);
      std::optional<llvm::APInt> Value = EvalArg(1);
      if (!ByteIndex.has_value() || !Value.has_value()) {
        return std::nullopt;
      }
      const unsigned Width = Value->getBitWidth();
      if (Width <= 8) {
        return *Value;
      }
      const unsigned MaxSignExtendIndex = Width / 8 - 1;
      if (ByteIndex->uge(MaxSignExtendIndex)) {
        return *Value;
      }
      const unsigned SignBit = (ByteIndex->getZExtValue() + 1) * 8 - 1;
      const unsigned KeptBits = SignBit + 1;
      const llvm::APInt LowMask = llvm::APInt::getLowBitsSet(Width, KeptBits);
      if ((*Value)[SignBit]) {
        return *Value | llvm::APInt::getHighBitsSet(Width, Width - KeptBits);
      }
      return *Value & LowMask;
    }
    return std::nullopt;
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
  if (Expr == nullptr || currentContext().ParameterTypes == nullptr) {
    return true;
  }
  const auto *Id = std::get_if<IdentifierExpr>(&Expr->Node);
  if (Id == nullptr) {
    return true;
  }
  auto It = currentContext().ParameterTypes->find(Id->Name);
  if (It == currentContext().ParameterTypes->end()) {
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

} // namespace notdec::backend::solidity::detail
