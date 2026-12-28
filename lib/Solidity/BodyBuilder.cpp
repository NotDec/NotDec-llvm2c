#include "BodyBuilderInternal.h"

namespace notdec::backend::solidity {

Block BodyBuilder::readBody(const llvm::Function &F,
                            const StorageSlotMap *StorageSlots,
                            const std::vector<std::string> *ArgumentNames,
                            const ParameterTypeMap *ParameterTypes,
                            const std::vector<std::string> *ReturnTypes,
                            const EventParamTypeMap *EventParamTypes,
                            const HelperRenderMap *Helpers, bool IsPayable) {
  return detail::readBody(F, StorageSlots, ArgumentNames, ParameterTypes,
                          ReturnTypes, EventParamTypes, Helpers, IsPayable);
}

bool BodyBuilder::blockIsFullyRecovered(const Block &Body) {
  return detail::blockIsFullyRecovered(Body);
}

Block
BodyBuilder::renderStructuredBody(const structuring::StructuredTree &Tree,
                                  const std::vector<Payload> &Payloads) {
  return detail::renderStructuredBody(Tree, Payloads);
}

BodyBuilder::Payload BodyBuilder::rewriteCopiedDephicationVVars(
    const Payload &Payload,
    const std::vector<std::pair<std::string, std::string>> &Copies) {
  return detail::rewriteCopiedDephicationVVars(Payload, Copies);
}

std::optional<std::string>
BodyBuilder::getStringMetadata(const llvm::Instruction &I,
                               llvm::StringRef Kind) {
  return detail::getStringMetadata(I, Kind);
}

std::optional<BodyBuilder::KnownEventSpec>
BodyBuilder::lookupKnownEvent(const llvm::Instruction &I) {
  return detail::lookupKnownEvent(I);
}

std::optional<BodyBuilder::KnownCustomErrorSpec>
BodyBuilder::lookupKnownCustomError(const llvm::Instruction &I) {
  return detail::lookupKnownCustomError(I);
}

std::optional<std::string>
BodyBuilder::getEventName(const llvm::Instruction &I, llvm::StringRef Kind) {
  return detail::getEventName(I, Kind);
}

std::vector<ExprPtr>
BodyBuilder::getEventTopicArguments(const llvm::Instruction &I) {
  return detail::getEventTopicArguments(I);
}

Statement BodyBuilder::formatRevertStatement(const llvm::Instruction &I,
                                             llvm::StringRef Kind) {
  return detail::formatRevertStatement(I, Kind);
}

Statement BodyBuilder::formatEventStatement(const llvm::Instruction &I,
                                            llvm::StringRef Kind) {
  return detail::formatEventStatement(I, Kind);
}

std::string BodyBuilder::sanitizeIdentifier(llvm::StringRef Name) {
  return detail::sanitizeIdentifier(Name);
}

void BodyBuilder::clearUsedIntrinsics() {
  detail::BodyBuilderContext &Context = detail::currentContext();
  Context.IntrinsicUses.clear();
  Context.AllocBases.clear();
  Context.NextAllocBase = 0;
}

const std::set<std::string> &BodyBuilder::usedIntrinsics() {
  return detail::currentContext().IntrinsicUses;
}

} // namespace notdec::backend::solidity
