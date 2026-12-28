#include "BodyBuilderInternal.h"

namespace notdec::backend::solidity::detail {

namespace {

struct EventDataRecovery {
  std::vector<ExprPtr> Args;
  bool Unresolved = false;
};

class EventRenderStateSnapshot {
public:
  EventRenderStateSnapshot()
      : IntrinsicUses(currentContext().IntrinsicUses),
        AllocBases(currentContext().AllocBases),
        NextAllocBase(currentContext().NextAllocBase),
        AllocState(saveAllocLocalState()) {}

  void restore() {
    currentContext().IntrinsicUses = IntrinsicUses;
    currentContext().AllocBases = AllocBases;
    currentContext().NextAllocBase = NextAllocBase;
    restoreAllocLocalState(std::move(AllocState));
  }

private:
  std::set<std::string> IntrinsicUses;
  std::map<const llvm::Value *, unsigned> AllocBases;
  unsigned NextAllocBase = 0;
  AllocLocalStateSnapshot AllocState;
};

EventDataRecovery recoverEventDataWords(const llvm::CallBase &Call,
                                        unsigned DataWords,
                                        std::set<const llvm::StoreInst *>
                                            *ConsumedStores) {
  EventDataRecovery Result;
  if (DataWords == 0) {
    return Result;
  }
  const llvm::Value *OffsetVal = Call.getArgOperand(1);
  const llvm::Value *BasePtr = nullptr;
  if (const auto *P2I = llvm::dyn_cast<llvm::PtrToIntInst>(OffsetVal)) {
    BasePtr = P2I->getOperand(0)->stripPointerCasts();
  }
  auto findStoredWord =
      [&](unsigned WordIdx,
          const llvm::StoreInst **OutStore = nullptr) -> std::optional<ExprPtr> {
    const std::uint64_t ByteOff = static_cast<std::uint64_t>(WordIdx) * 32;
    unsigned Steps = 0;
    for (const llvm::Instruction *Prev = Call.getPrevNode();
         Prev != nullptr && Steps < 32; Prev = Prev->getPrevNode(), ++Steps) {
      const auto *Store = llvm::dyn_cast<llvm::StoreInst>(Prev);
      if (Store == nullptr ||
          !Store->getValueOperand()->getType()->isIntegerTy(256)) {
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
          if (const auto *CI =
                  llvm::dyn_cast<llvm::ConstantInt>(GEP->getOperand(1));
              CI != nullptr && CI->getValue() == ByteOff) {
            Matched = true;
          }
        } else if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(Ptr)) {
          if (const auto *Add =
                  llvm::dyn_cast<llvm::BinaryOperator>(ITP->getOperand(0));
              Add != nullptr && Add->getOpcode() == llvm::Instruction::Add) {
            for (unsigned K = 0; K < 2; ++K) {
              if (Add->getOperand(K) == OffsetVal) {
                if (const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(
                        Add->getOperand(1 - K));
                    CI != nullptr && CI->getValue() == ByteOff) {
                  Matched = true;
                }
              }
            }
          }
        }
      }
      if (Matched) {
        EventRenderStateSnapshot Snapshot;
        ExprPtr ValExpr = valueExpr(*Store->getValueOperand());
        if (!containsUnresolvedValue(ValExpr) &&
            !containsBareDynamicValue(ValExpr)) {
          if (OutStore != nullptr) {
            *OutStore = Store;
          }
          return ValExpr;
        }
        Snapshot.restore();
        return std::nullopt;
      }
    }
    return std::nullopt;
  };

  std::vector<std::optional<ExprPtr>> StoredWords(DataWords);
  std::vector<const llvm::StoreInst *> StoredStores(DataWords, nullptr);
  bool NeedMemoryRead = false;
  for (unsigned W = 0; W < DataWords; ++W) {
    StoredWords[W] = findStoredWord(W, &StoredStores[W]);
    if (StoredWords[W].has_value() && ConsumedStores != nullptr &&
        StoredStores[W] != nullptr) {
      ConsumedStores->insert(StoredStores[W]);
    }
    if (!StoredWords[W].has_value()) {
      NeedMemoryRead = true;
    }
  }
  ExprPtr OffsetExpr;
  bool OffsetResolved = false;
  if (NeedMemoryRead) {
    EventRenderStateSnapshot OffsetSnapshot;
    OffsetExpr = wordOperandExpr(valueExpr(*OffsetVal), *OffsetVal);
    OffsetResolved = !containsUnresolvedValue(OffsetExpr) &&
                     !containsBareDynamicValue(OffsetExpr);
    if (!OffsetResolved) {
      OffsetSnapshot.restore();
    }
  }
  for (unsigned W = 0; W < DataWords; ++W) {
    if (StoredWords[W].has_value()) {
      Result.Args.push_back(std::move(*StoredWords[W]));
    } else if (OffsetResolved) {
      recordIntrinsicUse("__evm_mload");
      ExprPtr WordOff =
          W == 0 ? OffsetExpr
                 : makeBinaryExpr(
                       OffsetExpr, "+",
                       makeExpr(LiteralExpr{std::to_string(W * 32), ""}), 11);
      Result.Args.push_back(makeExpr(CallExpr{
          makeExpr(IdentifierExpr{"__evm_mload"}), {std::move(WordOff)}, {}}));
    } else {
      Result.Unresolved = true;
      Result.Args.push_back(makeExpr(LiteralExpr{"0", ""}));
    }
  }
  return Result;
}

ExprPtr toEventWord(ExprPtr E) {
  E = wordCastAddressExpr(std::move(E));
  if (isBoolValuedExpr(E)) {
    E = makeExpr(ConditionalExpr{std::move(E), makeExpr(LiteralExpr{"1", ""}),
                                 makeExpr(LiteralExpr{"0", ""})});
  }
  return E;
}

ExprPtr convertEventArgument(ExprPtr Arg, llvm::StringRef Type) {
  if (Type == "address") {
    if (!isMsgSenderExpr(Arg)) {
      Arg = toEventWord(std::move(Arg));
      Arg = makeExpr(CallExpr{
          makeExpr(IdentifierExpr{"address"}),
          {makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint160"}),
                             {std::move(Arg)}, {}})},
          {}});
    }
  } else if (Type == "uint256") {
    Arg = toEventWord(std::move(Arg));
  } else if (Type == "bool") {
    if (!isBoolValuedExpr(Arg)) {
      Arg = toEventWord(std::move(Arg));
      Arg = makeBinaryExpr(std::move(Arg), "!=",
                           makeExpr(LiteralExpr{"0", ""}), 3);
    }
  } else if (Type.starts_with("int")) {
    Arg = toEventWord(std::move(Arg));
    Arg = makeExpr(CallExpr{makeExpr(IdentifierExpr{"int256"}),
                            {std::move(Arg)}, {}});
    if (Type != "int256") {
      Arg = makeExpr(CallExpr{makeExpr(IdentifierExpr{Type.str()}),
                              {std::move(Arg)}, {}});
    }
  } else if (Type.starts_with("uint")) {
    Arg = toEventWord(std::move(Arg));
    if (Type != "uint256") {
      Arg = makeExpr(CallExpr{makeExpr(IdentifierExpr{Type.str()}),
                              {std::move(Arg)}, {}});
    }
  } else if (Type.starts_with("bytes") && Type != "bytes32") {
    Arg = toEventWord(std::move(Arg));
    Arg = makeExpr(CallExpr{makeExpr(IdentifierExpr{"bytes32"}),
                            {std::move(Arg)}, {}});
    Arg = makeExpr(CallExpr{makeExpr(IdentifierExpr{Type.str()}),
                            {std::move(Arg)}, {}});
  } else {
    Arg = toEventWord(std::move(Arg));
    Arg = makeExpr(CallExpr{makeExpr(IdentifierExpr{Type.str()}),
                            {std::move(Arg)}, {}});
  }
  return Arg;
}

} // namespace

Statement formatEventStatement(
    const llvm::Instruction &I, llvm::StringRef Kind,
    std::set<const llvm::StoreInst *> *ConsumedStores) {
  if (std::optional<KnownEventSpec> Known = lookupKnownEvent(I)) {
    const auto *Call = llvm::cast<llvm::CallBase>(&I);
    std::vector<ExprPtr> TopicArgs = getEventTopicArguments(I);
    EventDataRecovery Data;
    if (Known->DataWords > 0) {
      Data = recoverEventDataWords(*Call, Known->DataWords, ConsumedStores);
    }
    std::vector<ExprPtr> Args;
    Args.reserve(Known->Params.size());
    std::size_t TopicIdx = 0;
    std::size_t DataIdx = 0;
    for (const KnownEventParam &Param : Known->Params) {
      ExprPtr Arg =
          Param.Indexed ? TopicArgs[TopicIdx++] : Data.Args[DataIdx++];
      Args.push_back(convertEventArgument(std::move(Arg), Param.Type));
    }
    return makeStmt(EmitStatement{
        makeExpr(IdentifierExpr{std::string(Known->Name)}), std::move(Args),
        Data.Unresolved ? "TODO: recover event signature" : ""});
  }

  std::string Name =
      getEventName(I, Kind).value_or(sanitizeIdentifier(("Event_" + Kind).str()));
  const auto *Call = llvm::cast<llvm::CallBase>(&I);
  std::vector<ExprPtr> Args = getEventTopicArguments(I);
  std::vector<std::string> Types;
  bool HasTypes = false;
  if (currentContext().EventParamTypes != nullptr) {
    auto It = currentContext().EventParamTypes->find(Name);
    if (It != currentContext().EventParamTypes->end()) {
      Types = It->second;
      HasTypes = true;
    }
  }
  if (HasTypes) {
    const std::size_t TopicCount = Args.size();
    if (Types.size() > TopicCount) {
      EventDataRecovery Data = recoverEventDataWords(
          *Call, static_cast<unsigned>(Types.size() - TopicCount),
          ConsumedStores);
      for (ExprPtr &DataArg : Data.Args) {
        Args.push_back(std::move(DataArg));
      }
    } else if (Args.size() > Types.size()) {
      Args.resize(Types.size());
    }
    while (Args.size() < Types.size()) {
      Args.push_back(makeExpr(LiteralExpr{"0", ""}));
    }
  }
  for (std::size_t ArgIdx = 0; ArgIdx < Args.size(); ++ArgIdx) {
    const llvm::StringRef Type =
        (HasTypes && ArgIdx < Types.size())
            ? llvm::StringRef(Types[ArgIdx])
            : llvm::StringRef("uint256");
    Args[ArgIdx] = convertEventArgument(std::move(Args[ArgIdx]), Type);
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
