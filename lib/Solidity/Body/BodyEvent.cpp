#include "BodyBuilderInternal.h"

namespace notdec::backend::solidity::detail {



Statement formatEventStatement(const llvm::Instruction &I,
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
  if (currentContext().EventParamTypes != nullptr) {
    auto It = currentContext().EventParamTypes->find(Name);
    if (It != currentContext().EventParamTypes->end()) {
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


std::string sanitizeIdentifier(llvm::StringRef Name) {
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

} // namespace notdec::backend::solidity::detail
