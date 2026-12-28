#include "BodyBuilderInternal.h"

#include <limits>
#include <llvm/IR/Operator.h>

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
  Pointer = Pointer->stripPointerCasts();
  if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(Pointer)) {
    return ITP->getOperand(0);
  }
  if (const auto *Expr = llvm::dyn_cast<llvm::ConstantExpr>(Pointer);
      Expr != nullptr && Expr->getOpcode() == llvm::Instruction::IntToPtr &&
      Expr->getNumOperands() == 1) {
    return Expr->getOperand(0);
  }
  if (const auto *GEP = llvm::dyn_cast<llvm::GEPOperator>(Pointer)) {
    const auto *Base = llvm::dyn_cast<llvm::GlobalVariable>(
        GEP->getPointerOperand()->stripPointerCasts());
    if (Base != nullptr && Base->getName().starts_with("notdec_evm_memory")) {
      const unsigned NumIndices = GEP->getNumIndices();
      if (NumIndices == 2) {
        return GEP->getOperand(2);
      }
      if (NumIndices == 1 && GEP->getSourceElementType()->isIntegerTy(8)) {
        return GEP->getOperand(1);
      }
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
  const auto *AllocCall = llvm::dyn_cast<llvm::CallBase>(Ptr);
  const bool IsUnbounded =
      AllocCall != nullptr && AllocCall->getCalledFunction() != nullptr &&
      AllocCall->getCalledFunction()->getName() == "calloc_unbounded";
  // When the current function's alloc-local scope is active, every referenced
  // allocation gets one function-level local ("mem_N") that is assigned once
  // at the allocation's definition point with __evm_alloc(size).  All uses of
  // the same allocation base share that local instead of advancing the EVM
  // free-memory pointer again.
  if (currentContext().AllocLocals != nullptr &&
      currentContext().AllocReservedNames != nullptr &&
      currentContext().AllocLocalNames != nullptr &&
      currentContext().NextAllocLocalIndex != nullptr) {
    AllocLocalMap &Locals = *currentContext().AllocLocals;
    auto It = Locals.find(Ptr);
    if (It != Locals.end()) {
      recordIntrinsicUse(IsUnbounded ? "__evm_mload" : "__evm_alloc");
      return makeExpr(IdentifierExpr{It->second});
    }
    const auto *Call = llvm::dyn_cast<llvm::CallBase>(Ptr);
    if (Call != nullptr) {
      auto SavedIntrinsicUses = currentContext().IntrinsicUses;
      auto SavedAllocBases = currentContext().AllocBases;
      const unsigned SavedNextAllocBase = currentContext().NextAllocBase;
      auto SavedAllocState = saveAllocLocalState();
      std::optional<ExprPtr> SizeExpr = allocationSizeExpr(*Call);
      bool SizeOk = SizeExpr.has_value() &&
                    !containsUnresolvedValue(*SizeExpr) &&
                    !containsBareDynamicValue(*SizeExpr);
      if (SizeOk) {
        std::string Name;
        unsigned &Next = *currentContext().NextAllocLocalIndex;
        std::set<std::string> &Reserved =
            *currentContext().AllocReservedNames;
        do {
          Name = "mem_" + std::to_string(Next++);
        } while (nameIsTaken(Name, currentContext().ParameterTypes,
                             currentContext().ArgumentNames,
                             currentContext().StorageSlots) ||
                 !Reserved.insert(Name).second);
        Locals.emplace(Ptr, Name);
        currentContext().AllocLocalNames->push_back(Name);
        recordIntrinsicUse(IsUnbounded ? "__evm_mload" : "__evm_alloc");
        (void)SavedAllocState;
        return makeExpr(IdentifierExpr{Name});
      }
      // The size expression could not be rendered safely; roll back the
      // speculative preview and fall back to the legacy symbolic base.
      restoreAllocLocalState(std::move(SavedAllocState));
      currentContext().IntrinsicUses = std::move(SavedIntrinsicUses);
      currentContext().AllocBases = std::move(SavedAllocBases);
      currentContext().NextAllocBase = SavedNextAllocBase;
    }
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
    auto SavedIntrinsicUses = currentContext().IntrinsicUses;
    auto SavedAllocBases = currentContext().AllocBases;
    const unsigned SavedNextAllocBase = currentContext().NextAllocBase;
    auto SavedAllocState = saveAllocLocalState();
    auto Rollback = [&]() {
      restoreAllocLocalState(std::move(SavedAllocState));
      currentContext().IntrinsicUses = std::move(SavedIntrinsicUses);
      currentContext().AllocBases = std::move(SavedAllocBases);
      currentContext().NextAllocBase = SavedNextAllocBase;
    };
    std::vector<ExprPtr> Args;
    Args.reserve(Spec.Words);
    for (unsigned I = Leading; I < Call.arg_size(); ++I) {
      const llvm::Value *Operand = Call.getArgOperand(I);
      ExprPtr Arg = wordOperandExpr(valueExpr(*Operand), *Operand);
      if (containsUnresolvedValue(Arg) || containsBareDynamicValue(Arg)) {
        Rollback();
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
  auto SavedIntrinsicUses = currentContext().IntrinsicUses;
  auto SavedAllocBases = currentContext().AllocBases;
  const unsigned SavedNextAllocBase = currentContext().NextAllocBase;
  auto SavedAllocState = saveAllocLocalState();
  auto Rollback = [&]() {
    restoreAllocLocalState(std::move(SavedAllocState));
    currentContext().IntrinsicUses = std::move(SavedIntrinsicUses);
    currentContext().AllocBases = std::move(SavedAllocBases);
    currentContext().NextAllocBase = SavedNextAllocBase;
  };
  std::vector<ExprPtr> Args;
  Args.reserve(WordArgs);
  for (unsigned I = 0; I < WordArgs; ++I) {
    const llvm::Value *Operand = Call.getArgOperand(kRuntimeArgs + I);
    ExprPtr Arg = wordOperandExpr(valueExpr(*Operand), *Operand);
    if (containsUnresolvedValue(Arg) || containsBareDynamicValue(Arg)) {
      Rollback();
      return std::nullopt;
    }
    Args.push_back(std::move(Arg));
  }
  recordIntrinsicUse(Intrinsic.str());
  return makeExpr(CallExpr{makeExpr(IdentifierExpr{Intrinsic.str()}),
                           std::move(Args), {}});
}


const std::string *allocLocalName(const llvm::Value *Ptr) {
  if (Ptr == nullptr || currentContext().AllocLocals == nullptr) {
    return nullptr;
  }
  auto It = currentContext().AllocLocals->find(Ptr);
  return It == currentContext().AllocLocals->end() ? nullptr : &It->second;
}


namespace {

void collectMemoryBaseRootsImpl(
    const llvm::Value *V,
    llvm::SmallPtrSetImpl<const llvm::Value *> &Out,
    llvm::SmallPtrSetImpl<const llvm::Value *> &Visited,
    unsigned Depth) {
  if (V == nullptr || Depth > 32) {
    return;
  }
  V = V->stripPointerCasts();
  if (!Visited.insert(V).second) {
    return;
  }
  if (const auto *CE = llvm::dyn_cast<llvm::ConstantExpr>(V)) {
    switch (CE->getOpcode()) {
    case llvm::Instruction::IntToPtr:
    case llvm::Instruction::PtrToInt:
    case llvm::Instruction::BitCast:
    case llvm::Instruction::GetElementPtr:
      for (const llvm::Use &Op : CE->operands()) {
        collectMemoryBaseRootsImpl(Op.get(), Out, Visited, Depth + 1);
      }
      break;
    default:
      break;
    }
    return;
  }
  if (llvm::isa<llvm::Constant>(V)) {
    return;
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V)) {
    if (isHostAllocationPointer(Call)) {
      Out.insert(Call);
      return;
    }
    if (isRenderedHelperCall(*Call) && !Call->getType()->isVoidTy()) {
      Out.insert(Call);
    }
    return;
  }
  if (const auto *Arg = llvm::dyn_cast<llvm::Argument>(V)) {
    if (Arg->getArgNo() >= 4) {
      Out.insert(Arg);
    }
    return;
  }
  if (const auto *Cast = llvm::dyn_cast<llvm::CastInst>(V)) {
    collectMemoryBaseRootsImpl(Cast->getOperand(0), Out, Visited, Depth + 1);
    return;
  }
  if (const auto *GEP = llvm::dyn_cast<llvm::GetElementPtrInst>(V)) {
    collectMemoryBaseRootsImpl(GEP->getPointerOperand(), Out, Visited,
                               Depth + 1);
    return;
  }
  if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    collectMemoryBaseRootsImpl(BO->getOperand(0), Out, Visited, Depth + 1);
    collectMemoryBaseRootsImpl(BO->getOperand(1), Out, Visited, Depth + 1);
    return;
  }
  if (const auto *Phi = llvm::dyn_cast<llvm::PHINode>(V)) {
    for (unsigned I = 0; I < Phi->getNumIncomingValues(); ++I) {
      collectMemoryBaseRootsImpl(Phi->getIncomingValue(I), Out, Visited,
                                 Depth + 1);
    }
    return;
  }
  if (const auto *Select = llvm::dyn_cast<llvm::SelectInst>(V)) {
    collectMemoryBaseRootsImpl(Select->getTrueValue(), Out, Visited,
                               Depth + 1);
    collectMemoryBaseRootsImpl(Select->getFalseValue(), Out, Visited,
                               Depth + 1);
    return;
  }
}

std::optional<std::uint64_t>
constantOffsetFromBase(const llvm::Value *V, const llvm::Value *Base,
                       unsigned Depth) {
  if (V == nullptr || Depth > 16) {
    return std::nullopt;
  }
  V = V->stripPointerCasts();
  if (V == Base) {
    return std::uint64_t{0};
  }
  if (const auto *CE = llvm::dyn_cast<llvm::ConstantExpr>(V)) {
    if (CE->getOpcode() == llvm::Instruction::IntToPtr ||
        CE->getOpcode() == llvm::Instruction::PtrToInt ||
        CE->getOpcode() == llvm::Instruction::BitCast) {
      return constantOffsetFromBase(CE->getOperand(0), Base, Depth + 1);
    }
    return std::nullopt;
  }
  if (const auto *PTI = llvm::dyn_cast<llvm::PtrToIntInst>(V)) {
    return constantOffsetFromBase(PTI->getOperand(0), Base, Depth + 1);
  }
  if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(V)) {
    return constantOffsetFromBase(ITP->getOperand(0), Base, Depth + 1);
  }
  if (const auto *GEP = llvm::dyn_cast<llvm::GetElementPtrInst>(V)) {
    std::optional<std::uint64_t> BaseOff =
        constantOffsetFromBase(GEP->getPointerOperand(), Base, Depth + 1);
    if (!BaseOff) {
      return std::nullopt;
    }
    llvm::APInt ConstOff(64, 0);
    if (GEP->accumulateConstantOffset(GEP->getModule()->getDataLayout(),
                                      ConstOff) &&
        !ConstOff.isNegative()) {
      std::uint64_t Add = ConstOff.getZExtValue();
      if (*BaseOff > std::numeric_limits<std::uint64_t>::max() - Add) {
        return std::nullopt;
      }
      return *BaseOff + Add;
    }
    return std::nullopt;
  }
  if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    if (BO->getOpcode() == llvm::Instruction::Add) {
      for (unsigned I = 0; I < 2; ++I) {
        std::optional<std::uint64_t> BaseOff =
            constantOffsetFromBase(BO->getOperand(I), Base, Depth + 1);
        if (!BaseOff) {
          continue;
        }
        std::optional<llvm::APInt> CI =
            constantIntValue(BO->getOperand(1 - I));
        if (!CI || CI->getActiveBits() > 64) {
          return std::nullopt;
        }
        std::uint64_t Add = CI->getZExtValue();
        if (*BaseOff > std::numeric_limits<std::uint64_t>::max() - Add) {
          return std::nullopt;
        }
        return *BaseOff + Add;
      }
    }
    return std::nullopt;
  }
  return std::nullopt;
}

} // namespace


void collectMemoryBaseRoots(
    const llvm::Value *V,
    llvm::SmallPtrSetImpl<const llvm::Value *> &Out,
    unsigned Depth) {
  llvm::SmallPtrSet<const llvm::Value *, 32> Visited;
  collectMemoryBaseRootsImpl(V, Out, Visited, Depth);
}


// A calloc_unbounded() allocation has no size at its definition point.  Keep
// a conservative reserve covering the largest constant offset any use reaches
// from the base (minimum 256 bytes), so later allocations do not overlap the
// buffer's constant writes.
std::uint64_t unboundedReserveBytes(const llvm::CallBase &Call) {
  const llvm::Function *F = Call.getFunction();
  if (F == nullptr || F->getParent() == nullptr) {
    return 256;
  }
  const llvm::DataLayout &DL = F->getParent()->getDataLayout();
  std::uint64_t MaxExtent = 0;
  auto NoteOffset = [&](std::uint64_t Off, std::uint64_t Width) {
    if (Off > std::numeric_limits<std::uint64_t>::max() - Width) {
      MaxExtent = std::numeric_limits<std::uint64_t>::max();
      return;
    }
    MaxExtent = std::max(MaxExtent, Off + Width);
  };
  for (const llvm::BasicBlock &BB : *F) {
    for (const llvm::Instruction &I : BB) {
      if (const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&I)) {
        if (auto Off =
                constantOffsetFromBase(Store->getPointerOperand(), &Call, 0)) {
          llvm::Type *Ty = Store->getValueOperand()->getType();
          std::uint64_t Width =
              Ty->isSized() ? DL.getTypeStoreSize(Ty).getFixedValue() : 32;
          NoteOffset(*Off, Width > 0 ? Width : 32);
        }
        continue;
      }
      if (const auto *Load = llvm::dyn_cast<llvm::LoadInst>(&I)) {
        if (auto Off =
                constantOffsetFromBase(Load->getPointerOperand(), &Call, 0)) {
          llvm::Type *Ty = Load->getType();
          std::uint64_t Width =
              Ty->isSized() ? DL.getTypeStoreSize(Ty).getFixedValue() : 32;
          NoteOffset(*Off, Width > 0 ? Width : 32);
        }
        continue;
      }
      for (const llvm::Value *Op : I.operands()) {
        if (auto Off = constantOffsetFromBase(Op, &Call, 0)) {
          NoteOffset(*Off, 32);
        }
      }
    }
  }
  if (MaxExtent == std::numeric_limits<std::uint64_t>::max()) {
    return 256;
  }
  return std::max<std::uint64_t>(256, MaxExtent);
}


std::optional<ExprPtr> allocationSizeExpr(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr) {
    return std::nullopt;
  }
  llvm::StringRef Name = Callee->getName();
  if (Name == "calloc") {
    if (Call.arg_size() != 2) {
      return std::nullopt;
    }
    const llvm::Value *CountV = Call.getArgOperand(0);
    const llvm::Value *SizeV = Call.getArgOperand(1);
    if (llvm::isa<llvm::UndefValue, llvm::PoisonValue>(CountV) ||
        llvm::isa<llvm::UndefValue, llvm::PoisonValue>(SizeV)) {
      return std::nullopt;
    }
    std::optional<llvm::APInt> CountCI = constantIntValue(CountV);
    std::optional<llvm::APInt> SizeCI = constantIntValue(SizeV);
    if (CountCI.has_value() && SizeCI.has_value()) {
      llvm::APInt Count = CountCI->zextOrTrunc(256);
      llvm::APInt Size = SizeCI->zextOrTrunc(256);
      bool Overflow = false;
      llvm::APInt Product = Count.umul_ov(Size, Overflow);
      if (Overflow) {
        // A wrapped n*s would corrupt slot 0x40; reserve a small safe size
        // instead of emitting a wrapped allocation extent.
        return makeExpr(LiteralExpr{"256", ""});
      }
      return makeExpr(LiteralExpr{formatInteger(Product), ""});
    }
    if (CountCI.has_value() && CountCI->isOne()) {
      ExprPtr SizeExpr = wordOperandExpr(valueExpr(*SizeV), *SizeV);
      if (containsUnresolvedValue(SizeExpr) ||
          containsBareDynamicValue(SizeExpr)) {
        return std::nullopt;
      }
      return SizeExpr;
    }
    ExprPtr CountExpr = wordOperandExpr(valueExpr(*CountV), *CountV);
    ExprPtr SizeExpr = wordOperandExpr(valueExpr(*SizeV), *SizeV);
    if (containsUnresolvedValue(CountExpr) ||
        containsBareDynamicValue(CountExpr) ||
        containsUnresolvedValue(SizeExpr) ||
        containsBareDynamicValue(SizeExpr)) {
      return std::nullopt;
    }
    return makeBinaryExpr(std::move(CountExpr), "*", std::move(SizeExpr), 20);
  }
  if (Name == "calloc_unbounded") {
    return makeExpr(
        LiteralExpr{std::to_string(unboundedReserveBytes(Call)), ""});
  }
  return std::nullopt;
}


std::optional<ExprPtr> memoryAddressExpr(const llvm::Value *Ptr) {
  if (Ptr == nullptr) {
    return std::nullopt;
  }
  const llvm::Value *P = Ptr->stripPointerCasts();
  if (llvm::isa<llvm::ConstantPointerNull>(P)) {
    return makeExpr(LiteralExpr{"0", ""});
  }
  if (const llvm::Value *Offset = memoryOffsetOfPointer(P)) {
    ExprPtr OffsetExpr = valueExpr(*Offset);
    if (containsUnresolvedValue(OffsetExpr) ||
        containsBareDynamicValue(OffsetExpr)) {
      return std::nullopt;
    }
    return wordOperandExpr(std::move(OffsetExpr), *Offset);
  }
  auto Addr = allocPointerAddressExpr(P);
  if (!Addr || containsUnresolvedValue(*Addr) ||
      containsBareDynamicValue(*Addr)) {
    return std::nullopt;
  }
  return *Addr;
}


// Low-level memory copies that create/consume EVM memory side effects.  With
// no high-level Solidity form available, render them through the assembly
// prelude so the effect is not silently dropped.  A hidden-rewrite marker
// suppresses the copy; an unrenderable operand preview rolls back the
// speculative intrinsic/alloc-base state.
std::optional<ExprPtr> evmCopyEscapeExpr(const llvm::CallBase &Call) {
  if (hasRewriteHiddenMetadata(Call)) {
    return std::nullopt;
  }
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr) {
    return std::nullopt;
  }
  llvm::StringRef Name = Callee->getName();
  // EvmCalldataAccessPass lowers evm_calldatacopy to LLVM's memcpy intrinsic
  // with a calldata-view source pointer.  Recover that copy as the same
  // __evm_calldatacopy escape when the source pointer resolves back to the
  // calldata base plus a byte offset.
  if (Name.starts_with("llvm.memcpy.p0.p0.i256")) {
    if (Call.arg_size() != 4) {
      return std::nullopt;
    }
    auto ResolveCalldataOffset =
        [](const llvm::Value *Ptr) -> std::optional<ExprPtr> {
      if (Ptr == nullptr) {
        return std::nullopt;
      }
      const llvm::Value *P = Ptr->stripPointerCasts();
      if (isCalldataBasePointer(*P)) {
        return makeExpr(LiteralExpr{"0", ""});
      }
      if (const auto *GEP = llvm::dyn_cast<llvm::GetElementPtrInst>(P)) {
        if (isCalldataBasePointer(*GEP->getPointerOperand()) &&
            GEP->getNumIndices() == 1 &&
            GEP->getSourceElementType()->isIntegerTy(8)) {
          const llvm::Value *Idx = GEP->getOperand(1);
          ExprPtr OffExpr = wordOperandExpr(valueExpr(*Idx), *Idx);
          if (containsUnresolvedValue(OffExpr) ||
              containsBareDynamicValue(OffExpr)) {
            return std::nullopt;
          }
          return OffExpr;
        }
        return std::nullopt;
      }
      const llvm::Value *Addr = nullptr;
      if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(P)) {
        Addr = ITP->getOperand(0);
      } else if (const auto *CE = llvm::dyn_cast<llvm::ConstantExpr>(P);
                 CE != nullptr &&
                 CE->getOpcode() == llvm::Instruction::IntToPtr) {
        Addr = CE->getOperand(0);
      }
      if (Addr == nullptr) {
        return std::nullopt;
      }
      const auto *Add = llvm::dyn_cast<llvm::BinaryOperator>(Addr);
      if (Add == nullptr || Add->getOpcode() != llvm::Instruction::Add) {
        return std::nullopt;
      }
      for (unsigned I = 0; I < 2; ++I) {
        const llvm::Value *Base = Add->getOperand(I);
        const llvm::Value *Pointed = nullptr;
        if (const auto *PTI = llvm::dyn_cast<llvm::PtrToIntInst>(Base)) {
          Pointed = PTI->getOperand(0);
        } else if (const auto *CE = llvm::dyn_cast<llvm::ConstantExpr>(Base);
                   CE != nullptr &&
                   CE->getOpcode() == llvm::Instruction::PtrToInt) {
          Pointed = CE->getOperand(0);
        }
        if (Pointed == nullptr) {
          continue;
        }
        if (!isCalldataBasePointer(*Pointed->stripPointerCasts())) {
          continue;
        }
        const llvm::Value *Off = Add->getOperand(1 - I);
        ExprPtr OffExpr = wordOperandExpr(valueExpr(*Off), *Off);
        if (containsUnresolvedValue(OffExpr) ||
            containsBareDynamicValue(OffExpr)) {
          return std::nullopt;
        }
        return OffExpr;
      }
      return std::nullopt;
    };
    auto SavedIntrinsicUses = currentContext().IntrinsicUses;
    auto SavedAllocBases = currentContext().AllocBases;
    const unsigned SavedNextAllocBase = currentContext().NextAllocBase;
    auto SavedAllocState = saveAllocLocalState();
    auto Rollback = [&]() {
      restoreAllocLocalState(std::move(SavedAllocState));
      currentContext().IntrinsicUses = std::move(SavedIntrinsicUses);
      currentContext().AllocBases = std::move(SavedAllocBases);
      currentContext().NextAllocBase = SavedNextAllocBase;
    };
    std::optional<ExprPtr> SrcOffset =
        ResolveCalldataOffset(Call.getArgOperand(1));
    if (!SrcOffset) {
      // Not a calldata copy; leave it dropped rather than mis-typing it.
      Rollback();
      return std::nullopt;
    }
    auto DstOffset = memoryAddressExpr(Call.getArgOperand(0));
    if (!DstOffset || containsUnresolvedValue(*DstOffset) ||
        containsBareDynamicValue(*DstOffset)) {
      Rollback();
      return std::nullopt;
    }
    ExprPtr SizeExpr = wordOperandExpr(
        valueExpr(*Call.getArgOperand(2)), *Call.getArgOperand(2));
    if (containsUnresolvedValue(SizeExpr) ||
        containsBareDynamicValue(SizeExpr)) {
      Rollback();
      return std::nullopt;
    }
    recordIntrinsicUse("__evm_calldatacopy");
    return makeExpr(CallExpr{
        makeExpr(IdentifierExpr{"__evm_calldatacopy"}),
        {std::move(*DstOffset), std::move(*SrcOffset), std::move(SizeExpr)},
        {}});
  }
  llvm::StringRef Intrinsic;
  unsigned Leading = 0;
  if (Name == "evm_returndatacopy") {
    Intrinsic = "__evm_returndatacopy";
    Leading = 2;
  } else if (Name == "evm_codecopy") {
    Intrinsic = "__evm_codecopy";
    Leading = 2;
  } else if (Name == "evm_calldatacopy") {
    Intrinsic = "__evm_calldatacopy";
    Leading = 2;
  } else if (Name == "evm_mcopy") {
    Intrinsic = "__evm_mcopy";
    Leading = 1;
  } else {
    return std::nullopt;
  }
  if (Call.arg_size() != Leading + 3) {
    return std::nullopt;
  }
  auto SavedIntrinsicUses = currentContext().IntrinsicUses;
  auto SavedAllocBases = currentContext().AllocBases;
  const unsigned SavedNextAllocBase = currentContext().NextAllocBase;
  auto SavedAllocState = saveAllocLocalState();
  std::vector<ExprPtr> Args;
  Args.reserve(3);
  for (unsigned I = Leading; I < Call.arg_size(); ++I) {
    const llvm::Value *Operand = Call.getArgOperand(I);
    ExprPtr Arg = wordOperandExpr(valueExpr(*Operand), *Operand);
    if (containsUnresolvedValue(Arg) || containsBareDynamicValue(Arg)) {
      restoreAllocLocalState(std::move(SavedAllocState));
      currentContext().IntrinsicUses = std::move(SavedIntrinsicUses);
      currentContext().AllocBases = std::move(SavedAllocBases);
      currentContext().NextAllocBase = SavedNextAllocBase;
      return std::nullopt;
    }
    Args.push_back(std::move(Arg));
  }
  recordIntrinsicUse(Intrinsic.str());
  return makeExpr(CallExpr{makeExpr(IdentifierExpr{Intrinsic.str()}),
                           std::move(Args), {}});
}


// A raw i256 memory load rendered through __evm_mload: not a demoted SSA
// slot, not a calldata load, and not a pointer-derived calldata access.
bool isLowLevelMemoryLoad(const llvm::LoadInst &Load) {
  if (!Load.getType()->isIntegerTy(256)) {
    return false;
  }
  const llvm::Value *Ptr = Load.getPointerOperand();
  if (demotedSlotName(Ptr) != nullptr) {
    return false;
  }
  if (getStringMetadata(Load, "notdec.solidity.calldata.raw").has_value() ||
      getStringMetadata(Load, "notdec.solidity.calldata.index").has_value() ||
      getStringMetadata(Load, "notdec.solidity.calldata.length").has_value()) {
    return false;
  }
  if (llvm::isa<llvm::ConstantPointerNull>(Ptr)) {
    return true;
  }
  if (const llvm::Value *Offset = memoryOffsetOfPointer(Ptr)) {
    if (dependsOnPointerAddress(*Offset)) {
      llvm::SmallPtrSet<const llvm::Value *, 8> Roots;
      collectMemoryBaseRoots(Offset, Roots);
      return !Roots.empty();
    }
    return true;
  }
  if (isHostAllocationPointer(Ptr)) {
    return true;
  }
  if (const auto *GEP = llvm::dyn_cast<llvm::GetElementPtrInst>(Ptr)) {
    if (isHostAllocationPointer(GEP->getPointerOperand())) {
      return true;
    }
  }
  if (const auto *PtrLoad = llvm::dyn_cast<llvm::LoadInst>(Ptr)) {
    if (demotedSlotName(PtrLoad->getPointerOperand()) != nullptr) {
      return true;
    }
  }
  return false;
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
  if (currentContext().MaterializedValues != nullptr &&
      Ptr != currentContext().SkipMaterializedValue) {
    if (auto It = currentContext().MaterializedValues->find(Ptr);
        It != currentContext().MaterializedValues->end()) {
      return makeExpr(IdentifierExpr{It->second});
    }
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
