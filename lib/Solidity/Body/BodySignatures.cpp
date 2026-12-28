#include "BodyBuilderInternal.h"

namespace notdec::backend::solidity::detail {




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

  if (std::optional<BodyBuilder::KnownEventSpec> Known =
          lookupKnownEventTable(TopicHex, IndexedCount, ConstDataWords)) {
    return Known;
  }

  if (std::optional<BodyBuilder::KnownEventSpec> Known =
          lookupExternalEventSignature(TopicHex, IndexedCount, ConstDataWords)) {
    return Known;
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
