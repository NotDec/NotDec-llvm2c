#include "BodyBuilderInternal.h"

namespace notdec::backend::solidity::detail {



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
  if (currentContext().ParameterTypes == nullptr) {
    return true;
  }
  auto It = currentContext().ParameterTypes->find(Name.str());
  if (It == currentContext().ParameterTypes->end()) {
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
      getStringMetadata(I, "notdec.solidity.calldata.index");
  if (!ArgumentIndex.has_value()) {
    return std::nullopt;
  }
  std::optional<unsigned> Parsed = parseUnsignedDecimal(*ArgumentIndex);
  if (!Parsed.has_value()) {
    return std::nullopt;
  }
  constexpr unsigned kRuntimeArgs = 4;
  const unsigned NameIndex = kRuntimeArgs + *Parsed;
  if (currentContext().ArgumentNames == nullptr ||
      NameIndex >= currentContext().ArgumentNames->size()) {
    return std::nullopt;
  }
  const std::string &Name = (*currentContext().ArgumentNames)[NameIndex];
  if (Name.empty() || !isWordLikeParameter(Name)) {
    return std::nullopt;
  }
  return makeExpr(IdentifierExpr{Name});
}


// Resolve the length word of a dynamic calldata argument (the load the pass
// annotates at "head + 4").  The ABI tail length is a byte count, which is
// exactly .length for bytes and string.  Dynamic arrays measure elements, so
// they stay unresolved until the element width is known.
std::optional<ExprPtr> annotatedAbiLengthExpr(const llvm::Instruction &I) {
  std::optional<std::string> ArgumentIndex =
      getStringMetadata(I, "notdec.solidity.calldata.length");
  if (!ArgumentIndex.has_value()) {
    return std::nullopt;
  }
  std::optional<unsigned> Parsed = parseUnsignedDecimal(*ArgumentIndex);
  if (!Parsed.has_value() || currentContext().ArgumentNames == nullptr ||
      currentContext().ParameterTypes == nullptr) {
    return std::nullopt;
  }
  constexpr unsigned kRuntimeArgs = 4;
  const unsigned NameIndex = kRuntimeArgs + *Parsed;
  if (NameIndex >= currentContext().ArgumentNames->size()) {
    return std::nullopt;
  }
  const std::string &Name = (*currentContext().ArgumentNames)[NameIndex];
  if (Name.empty()) {
    return std::nullopt;
  }
  auto It = currentContext().ParameterTypes->find(Name);
  if (It == currentContext().ParameterTypes->end()) {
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
  auto It = currentContext().AllocBases.find(Ptr);
  unsigned Index = 0;
  if (It == currentContext().AllocBases.end()) {
    Index = currentContext().NextAllocBase++;
    currentContext().AllocBases.emplace(Ptr, Index);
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


const EvmBuiltinEscape kEvmBuiltinEscapes[] = {
    {"evm_returndatasize", "__evm_returndatasize", 0},
    {"evm_codesize", "__evm_codesize", 0},
    {"evm_extcodesize", "__evm_extcodesize", 1},
    {"evm_extcodehash", "__evm_extcodehash", 1},
    {"evm_byte", "__evm_byte", 2},
    {"evm_tload", "__evm_tload", 1},
    {"evm_blockhash", "__evm_blockhash", 1},
    {"evm_create", "__evm_create", 3},
    {"evm_create2", "__evm_create2", 4},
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
  if (!getStringMetadata(Load, "notdec.solidity.calldata.raw")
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

} // namespace notdec::backend::solidity::detail
