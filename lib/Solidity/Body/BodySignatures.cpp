#include "BodyBuilderInternal.h"

namespace notdec::backend::solidity::detail {

namespace {

bool sameMemorySlotPointer(const llvm::Value *A, const llvm::Value *B) {
  if (A == nullptr || B == nullptr) {
    return false;
  }
  A = A->stripPointerCasts();
  B = B->stripPointerCasts();
  if (A == B) {
    return true;
  }
  std::optional<llvm::APInt> CA = constantIntToPtrValue(A);
  std::optional<llvm::APInt> CB = constantIntToPtrValue(B);
  return CA.has_value() && CB.has_value() && *CA == *CB;
}

bool equivalentMemoryLoads(const llvm::LoadInst *A,
                           const llvm::LoadInst *B) {
  if (A == nullptr || B == nullptr || A->getType() != B->getType() ||
      A->getFunction() != B->getFunction() ||
      A->getParent() != B->getParent()) {
    return false;
  }
  if (!sameMemorySlotPointer(A->getPointerOperand(),
                            B->getPointerOperand())) {
    return false;
  }
  const llvm::Instruction *Earlier =
      A->comesBefore(B) ? static_cast<const llvm::Instruction *>(A)
                        : static_cast<const llvm::Instruction *>(B);
  const llvm::Instruction *Later =
      Earlier == A ? static_cast<const llvm::Instruction *>(B)
                   : static_cast<const llvm::Instruction *>(A);
  for (const llvm::Instruction *Cur = Earlier->getNextNode();
       Cur != nullptr && Cur != Later; Cur = Cur->getNextNode()) {
    if (const auto *Store = llvm::dyn_cast<llvm::StoreInst>(Cur)) {
      if (sameMemorySlotPointer(Store->getPointerOperand(),
                                A->getPointerOperand())) {
        return false;
      }
    }
  }
  return true;
}

bool equivalentLengthBase(const llvm::Value *A, const llvm::Value *B) {
  if (A == B) {
    return true;
  }
  if (const auto *LA = llvm::dyn_cast_or_null<llvm::LoadInst>(A)) {
    if (const auto *LB = llvm::dyn_cast_or_null<llvm::LoadInst>(B)) {
      return equivalentMemoryLoads(LA, LB);
    }
  }
  return false;
}

struct AffineWord {
  const llvm::Value *Base = nullptr;
  bool IsConst = false;
  llvm::APInt Const = llvm::APInt(256, 0);
  std::uint64_t Offset = 0;
  bool Valid = false;
};

std::optional<AffineWord>
extractAffineWord(
    const llvm::Value *V,
    const std::map<const llvm::Value *, const llvm::Value *> &Subst,
    unsigned Depth) {
  if (V == nullptr || Depth > 12) {
    return std::nullopt;
  }
  for (unsigned Guard = 0; Guard < 12; ++Guard) {
    auto It = Subst.find(V);
    if (It == Subst.end() || It->second == V) {
      break;
    }
    V = It->second;
  }
  if (std::optional<llvm::APInt> C = evalConstantWord(V)) {
    AffineWord W;
    W.IsConst = true;
    W.Const = *C;
    W.Offset = 0;
    W.Valid = true;
    return W;
  }
  auto CombineAdd =
      [&](const llvm::APInt &ConstValue,
          const llvm::Value *OtherSide) -> std::optional<AffineWord> {
    if (ConstValue.getActiveBits() > 64) {
      return std::nullopt;
    }
    std::optional<AffineWord> Other =
        extractAffineWord(OtherSide, Subst, Depth + 1);
    if (!Other.has_value() || !Other->Valid) {
      return std::nullopt;
    }
    const std::uint64_t C = ConstValue.getZExtValue();
    if (Other->IsConst) {
      Other->Const += llvm::APInt(Other->Const.getBitWidth(), C);
    } else {
      if (C > ~std::uint64_t{0} - Other->Offset) {
        return std::nullopt;
      }
      Other->Offset += C;
    }
    return Other;
  };
  if (const auto *Bin = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    if (Bin->getOpcode() == llvm::Instruction::Add) {
      std::optional<llvm::APInt> CL = evalConstantWord(Bin->getOperand(0));
      std::optional<llvm::APInt> CR = evalConstantWord(Bin->getOperand(1));
      if (CL.has_value() && !CR.has_value()) {
        return CombineAdd(*CL, Bin->getOperand(1));
      }
      if (CR.has_value() && !CL.has_value()) {
        return CombineAdd(*CR, Bin->getOperand(0));
      }
      return std::nullopt;
    }
    return std::nullopt;
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V)) {
    const llvm::Function *Callee = Call->getCalledFunction();
    llvm::StringRef Name =
        Callee == nullptr ? llvm::StringRef() : Callee->getName();
    if (Name == "evm_add" && Call->arg_size() >= 2) {
      std::optional<llvm::APInt> CL =
          evalConstantWord(Call->getArgOperand(0));
      std::optional<llvm::APInt> CR =
          evalConstantWord(Call->getArgOperand(1));
      if (CL.has_value() && !CR.has_value()) {
        return CombineAdd(*CL, Call->getArgOperand(1));
      }
      if (CR.has_value() && !CL.has_value()) {
        return CombineAdd(*CR, Call->getArgOperand(0));
      }
      return std::nullopt;
    }
    if (Callee != nullptr && !Callee->isDeclaration() &&
        Callee->size() == 1 && Callee->getReturnType()->isIntegerTy(256)) {
      const auto *Ret = llvm::dyn_cast<llvm::ReturnInst>(
          Callee->getEntryBlock().getTerminator());
      if (Ret != nullptr && Ret->getReturnValue() != nullptr) {
        std::map<const llvm::Value *, const llvm::Value *> Combined = Subst;
        for (unsigned I = 0;
             I < Call->arg_size() && I < Callee->arg_size(); ++I) {
          Combined[Callee->getArg(I)] = Call->getArgOperand(I);
        }
        return extractAffineWord(Ret->getReturnValue(), Combined,
                                 Depth + 1);
      }
    }
    return std::nullopt;
  }
  AffineWord W;
  W.Base = V;
  W.IsConst = false;
  W.Offset = 0;
  W.Valid = true;
  return W;
}

std::optional<unsigned> eventDataWordCount(const llvm::CallBase &Call) {
  if (Call.arg_size() < 3) {
    return std::nullopt;
  }
  const llvm::Value *LengthVal = Call.getArgOperand(2);
  if (std::optional<llvm::APInt> C = constantIntValue(LengthVal)) {
    if (C->ugt(512) || (C->getZExtValue() % 32) != 0) {
      return std::nullopt;
    }
    return static_cast<unsigned>(C->getZExtValue() / 32);
  }
  const auto *Sub = llvm::dyn_cast<llvm::BinaryOperator>(LengthVal);
  if (Sub == nullptr ||
      Sub->getOpcode() != llvm::Instruction::Sub) {
    return std::nullopt;
  }
  const std::map<const llvm::Value *, const llvm::Value *> Empty;
  std::optional<AffineWord> End =
      extractAffineWord(Sub->getOperand(0), Empty, 0);
  std::optional<AffineWord> Start =
      extractAffineWord(Sub->getOperand(1), Empty, 0);
  if (!End.has_value() || !Start.has_value() || !End->Valid ||
      !Start->Valid) {
    return std::nullopt;
  }
  std::uint64_t Diff = 0;
  if (End->IsConst && Start->IsConst) {
    if (End->Const.getBitWidth() != Start->Const.getBitWidth()) {
      return std::nullopt;
    }
    llvm::APInt D = End->Const - Start->Const;
    if (D.getActiveBits() > 64) {
      return std::nullopt;
    }
    Diff = D.getZExtValue();
  } else if (!End->IsConst && !Start->IsConst) {
    if (!equivalentLengthBase(End->Base, Start->Base) ||
        End->Offset < Start->Offset) {
      return std::nullopt;
    }
    Diff = End->Offset - Start->Offset;
  } else {
    return std::nullopt;
  }
  if (Diff > 512 || Diff % 32 != 0) {
    return std::nullopt;
  }
  return static_cast<unsigned>(Diff / 32);
}

} // namespace




std::optional<BodyBuilder::KnownEventSpec>
lookupKnownEvent(const llvm::Instruction &I) {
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
  std::optional<unsigned> ConstDataWords = eventDataWordCount(*Call);
  unsigned IndexedCount = Call->arg_size() - 4;

  llvm::SmallString<64> Hex;
  Topic0->getValue().toString(Hex, 16, /*isSigned=*/false);
  std::string TopicHex(Hex.size() < 64 ? 64 - Hex.size() : 0, '0');
  for (char C : Hex) {
    TopicHex.push_back(static_cast<char>(std::toupper(static_cast<unsigned char>(C))));
  }

  auto FinalizeKnownEvent =
      [&](BodyBuilder::KnownEventSpec Known)
      -> std::optional<BodyBuilder::KnownEventSpec> {
    if (Known.Params.size() == IndexedCount + 1 &&
        !Known.Params.empty() && !Known.Params.back().Indexed &&
        (Known.Params.back().Type == "string" ||
         Known.Params.back().Type == "bytes")) {
      // External single-dynamic events are only restored when the payload is
      // a safely decoded constant literal; otherwise keep Event_0x... so the
      // declaration and emit sites remain consistent and compilable.
      std::optional<std::string> Payload =
          decodeConstSingleDynamicEventLiteral(I, ConstDataWords);
      if (!Payload.has_value()) {
        return std::nullopt;
      }
      if (Known.Params.back().Type == "string" &&
          !isPrintableUtf8EventString(*Payload)) {
        return std::nullopt;
      }
    }
    return Known;
  };

  if (std::optional<BodyBuilder::KnownEventSpec> Known =
          lookupKnownEventTable(TopicHex, IndexedCount, ConstDataWords)) {
    return FinalizeKnownEvent(std::move(*Known));
  }

  if (std::optional<BodyBuilder::KnownEventSpec> Known =
          lookupExternalEventSignature(TopicHex, IndexedCount,
                                       ConstDataWords)) {
    return FinalizeKnownEvent(std::move(*Known));
  }

  return std::nullopt;
}


std::optional<BodyBuilder::KnownCustomErrorSpec>
lookupKnownCustomError(const llvm::Instruction &I) {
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

  std::optional<KnownCustomErrorSpec> MatchedSpec =
      lookupKnownCustomErrorTable(Normalized);
  if (!MatchedSpec.has_value()) {
    return std::nullopt;
  }
  KnownCustomErrorSpec Spec = std::move(*MatchedSpec);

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
getEventName(const llvm::Instruction &I, llvm::StringRef Kind) {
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
getEventTopicArguments(const llvm::Instruction &I) {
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

} // namespace notdec::backend::solidity::detail
