#include "BodyBuilderInternal.h"

namespace notdec::backend::solidity::detail {



const llvm::Value *ptrToIntPointerValue(const llvm::Value *V) {
  if (const auto *Inst = llvm::dyn_cast_or_null<llvm::PtrToIntInst>(V)) {
    return Inst->getOperand(0);
  }
  if (const auto *Expr = llvm::dyn_cast_or_null<llvm::ConstantExpr>(V);
      Expr != nullptr && Expr->getOpcode() == llvm::Instruction::PtrToInt &&
      Expr->getNumOperands() == 1) {
    return Expr->getOperand(0);
  }
  return nullptr;
}


const llvm::Value *findStoredValueBeforeReturn(const llvm::CallBase &Call,
                                               const llvm::Value *StorePointer,
                                               const llvm::StoreInst **OutStore) {
  if (StorePointer == nullptr) {
    return nullptr;
  }
  for (auto It = llvm::BasicBlock::const_iterator(&Call), Begin =
                                                      Call.getParent()->begin();
       It != Begin;) {
    --It;
    const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&*It);
    if (Store != nullptr && Store->getPointerOperand() == StorePointer) {
      if (OutStore != nullptr) {
        *OutStore = Store;
      }
      return Store->getValueOperand();
    }
  }
  return nullptr;
}


const llvm::Value *findAllocatedSingleWordReturnValue(
    const llvm::CallBase &Call, const llvm::StoreInst **OutStore) {
  // MemoryBufferAnalysis rewrites dynamic ABI buffers to calloc-backed
  // pointers before Solidity printing.  For one-word returns, the returned
  // pointer and preceding store identify the high-level return expression.
  const llvm::Value *StorePointer = ptrToIntPointerValue(Call.getArgOperand(1));
  return findStoredValueBeforeReturn(Call, StorePointer, OutStore);
}


// Offset of a store pointer inside the return buffer, expressed in bytes from
// the buffer base.  The base is known both as a pointer (the calloc allocation)
// and as the i256 address the ABI return passes to evm_return; stores may use
// either form plus a constant add.
std::optional<std::uint64_t>
storeOffsetFromReturnBase(const llvm::Value *Pointer, const llvm::Value *BasePtr,
                          const llvm::Value *BaseInt) {
  if (Pointer == nullptr) {
    return std::nullopt;
  }
  if (Pointer == BasePtr) {
    return 0;
  }
  const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(Pointer);
  if (ITP == nullptr) {
    return std::nullopt;
  }
  const llvm::Value *Address = ITP->getOperand(0);
  if (Address == BaseInt) {
    return 0;
  }
  const auto *Add = llvm::dyn_cast<llvm::BinaryOperator>(Address);
  if (Add == nullptr || Add->getOpcode() != llvm::Instruction::Add) {
    return std::nullopt;
  }
  const llvm::Value *Base = Add->getOperand(0);
  const auto *Offset = llvm::dyn_cast<llvm::ConstantInt>(Add->getOperand(1));
  if (Offset == nullptr) {
    Offset = llvm::dyn_cast<llvm::ConstantInt>(Add->getOperand(0));
    Base = Add->getOperand(1);
  }
  if (Offset == nullptr || Offset->getValue().getActiveBits() > 64) {
    return std::nullopt;
  }
  const llvm::Value *BaseAddress = Base;
  if (const auto *PTI = llvm::dyn_cast<llvm::PtrToIntInst>(Base)) {
    BaseAddress = PTI->getOperand(0);
  }
  if (BaseAddress != BaseInt && BaseAddress != BasePtr) {
    return std::nullopt;
  }
  return Offset->getZExtValue();
}


// Find the value stored at BufferOffset bytes into the ABI return buffer
// written before Call in the same basic block.
const llvm::Value *findReturnBufferStoreBefore(const llvm::CallBase &Call,
                                               const llvm::Value *BasePtr,
                                               const llvm::Value *BaseInt,
                                               std::uint64_t BufferOffset,
                                               const llvm::StoreInst **OutStore) {
  for (auto It = llvm::BasicBlock::const_iterator(&Call), Begin =
                                                      Call.getParent()->begin();
       It != Begin;) {
    --It;
    const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&*It);
    if (Store == nullptr) {
      continue;
    }
    if (std::optional<std::uint64_t> Offset = storeOffsetFromReturnBase(
            Store->getPointerOperand(), BasePtr, BaseInt);
        Offset.has_value() && *Offset == BufferOffset) {
      if (OutStore != nullptr) {
        *OutStore = Store;
      }
      return Store->getValueOperand();
    }
  }
  return nullptr;
}


std::optional<Statement>
formatSingleWordReturn(const llvm::CallBase &Call,
                       std::set<const llvm::StoreInst *> *ConsumedStores) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr || Callee->getName() != "evm_return" ||
      Call.arg_size() < 3) {
    return std::nullopt;
  }
  const std::vector<std::string> *ReturnTypes = currentContext().ReturnTypes;
  if (ReturnTypes != nullptr && ReturnTypes->empty()) {
    // A static `return expr;` is only valid when the function itself declared
    // a return value.  Functions whose return shape is dynamic/forwarded (or a
    // fallback entry) keep the low-level __evm_return escape instead.
    return std::nullopt;
  }
  std::optional<std::string> ReturnKind =
      getStringMetadata(Call, "notdec.solidity.abi_return");
  if (ReturnKind.has_value() && *ReturnKind == "returndata_forward") {
    return std::nullopt;
  }
  std::optional<llvm::APInt> ReturnOffset =
      constantIntValue(Call.getArgOperand(1));
  std::optional<llvm::APInt> ReturnLength =
      constantIntValue(Call.getArgOperand(2));
  if (!ReturnLength.has_value()) {
    return std::nullopt;
  }
  if (*ReturnLength != 32) {
    return std::nullopt;
  }
  if (!ReturnOffset.has_value()) {
    // The buffer base may be a calloc pointer, a pointer loaded from an
    // outlined formal, or another i256 address; match stores against the exact
    // base value, not just the calloc shape.
    const llvm::Value *BasePtr = ptrToIntPointerValue(Call.getArgOperand(1));
    const llvm::StoreInst *MatchStore = nullptr;
    const llvm::Value *Stored = findReturnBufferStoreBefore(
        Call, BasePtr, Call.getArgOperand(1), 0, &MatchStore);
    if (Stored == nullptr) {
      Stored = findAllocatedSingleWordReturnValue(Call, &MatchStore);
    }
    if (Stored != nullptr) {
      if (ConsumedStores != nullptr && MatchStore != nullptr) {
        ConsumedStores->insert(MatchStore);
      }
      return makeStmt(ReturnStatement{
          wordReturnExpr(valueExpr(*Stored), *Stored, 0)});
    }
    return std::nullopt;
  }

  // Solidity ABI returns a single static word by storing it in memory and
  // returning that 32-byte range. Keep this first rule local to the same block.
  for (auto It = llvm::BasicBlock::const_iterator(&Call), Begin =
                                                      Call.getParent()->begin();
       It != Begin;) {
    --It;
    const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&*It);
    if (Store == nullptr) {
      continue;
    }
    std::optional<llvm::APInt> StoreOffset =
        constantIntToPtrValue(Store->getPointerOperand());
    if (!StoreOffset.has_value() || *StoreOffset != *ReturnOffset) {
      continue;
    }
    if (ConsumedStores != nullptr) {
      ConsumedStores->insert(Store);
    }
    return makeStmt(ReturnStatement{
        wordReturnExpr(valueExpr(*Store->getValueOperand()),
                       *Store->getValueOperand(), 0)});
  }

  return std::nullopt;
}


// Multiple ABI return words: a complete set of stores at 0, 32, ... maps back
// to the declared ret0..retN-1 order.  Small tuples stay a single return
// expression so existing output is unchanged.  Larger tuples switch to named
// return variables (`ret0 = ...; ret1 = ...;`) followed by an explicit return
// of those variables, keeping solc's stack usage flat while still making
// early-exit branches terminal; a partial buffer falls through to the
// __evm_return escape instead of silently dropping the return.
std::optional<std::vector<Statement>>
formatMultiWordReturn(const llvm::CallBase &Call,
                      std::set<const llvm::StoreInst *> *ConsumedStores) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr || Callee->getName() != "evm_return" ||
      Call.arg_size() < 3) {
    return std::nullopt;
  }
  std::optional<std::string> ReturnKind =
      getStringMetadata(Call, "notdec.solidity.abi_return");
  if (ReturnKind.has_value() && *ReturnKind == "returndata_forward") {
    return std::nullopt;
  }
  std::optional<llvm::APInt> ReturnLength =
      constantIntValue(Call.getArgOperand(2));
  if (!ReturnLength.has_value() || ReturnLength->getActiveBits() > 16) {
    return std::nullopt;
  }
  std::uint64_t Bytes = ReturnLength->getZExtValue();
  if (Bytes < 64 || Bytes % 32 != 0) {
    return std::nullopt;
  }
  unsigned Count = static_cast<unsigned>(Bytes / 32);
  const std::vector<std::string> *ReturnTypes = currentContext().ReturnTypes;
  if (ReturnTypes != nullptr && ReturnTypes->size() != Count) {
    // The function signature must declare exactly the returned words; both
    // fewer and extra declared values would make the tuple return mismatch the
    // ABI buffer, so keep the low-level escape instead.
    return std::nullopt;
  }
  if (Count > 4 && ReturnTypes == nullptr) {
    // Named retI variables only exist when the signature declared returns.
    // Small tuples keep emitting a direct return expression for callers that
    // did not record ReturnTypes.
    return std::nullopt;
  }
  constexpr unsigned kMaxReturnWords = 64;
  if (Count > kMaxReturnWords) {
    return std::nullopt;
  }

  std::optional<llvm::APInt> ReturnOffset =
      constantIntValue(Call.getArgOperand(1));
  const llvm::Value *BasePtr = ptrToIntPointerValue(Call.getArgOperand(1));
  std::vector<const llvm::Value *> Stored(Count, nullptr);
  std::vector<const llvm::StoreInst *> MatchedStores(Count, nullptr);

  if (ReturnOffset.has_value()) {
    // Static frame: every word uses its own inttoptr(constant) address.
    for (auto It = llvm::BasicBlock::const_iterator(&Call),
              Begin = Call.getParent()->begin();
         It != Begin;) {
      --It;
      const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&*It);
      if (Store == nullptr) {
        continue;
      }
      std::optional<llvm::APInt> PointerOffset =
          constantIntToPtrValue(Store->getPointerOperand());
      if (!PointerOffset.has_value()) {
        continue;
      }
      for (unsigned I = 0; I < Count; ++I) {
        if (*PointerOffset == *ReturnOffset + 32 * I) {
          Stored[I] = Store->getValueOperand();
          MatchedStores[I] = Store;
        }
      }
    }
  } else {
    for (auto It = llvm::BasicBlock::const_iterator(&Call),
              Begin = Call.getParent()->begin();
         It != Begin;) {
      --It;
      const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&*It);
      if (Store == nullptr) {
        continue;
      }
      std::optional<std::uint64_t> Offset = storeOffsetFromReturnBase(
          Store->getPointerOperand(), BasePtr, Call.getArgOperand(1));
      if (!Offset.has_value() || *Offset % 32 != 0) {
        continue;
      }
      std::uint64_t Index = *Offset / 32;
      if (Index < Count) {
        Stored[Index] = Store->getValueOperand();
        MatchedStores[Index] = Store;
      }
    }
  }

  for (const llvm::Value *Value : Stored) {
    if (Value == nullptr) {
      return std::nullopt;
    }
  }
  std::vector<ExprPtr> Values;
  Values.reserve(Count);
  auto SavedAllocBases = currentContext().AllocBases;
  const unsigned SavedNextAllocBase = currentContext().NextAllocBase;
  auto SavedIntrinsicUses = currentContext().IntrinsicUses;
  auto SavedAllocState = saveAllocLocalState();
  for (unsigned I = 0; I < Count; ++I) {
    const llvm::Value *Value = Stored[I];
    Values.push_back(wordReturnExpr(valueExpr(*Value), *Value, I));
  }
  if (Count <= 4) {
    if (ConsumedStores != nullptr) {
      for (const llvm::StoreInst *Store : MatchedStores) {
        if (Store != nullptr) {
          ConsumedStores->insert(Store);
        }
      }
    }
    return std::vector<Statement>{makeStmt(
        ReturnStatement{makeExpr(TupleExpr{std::move(Values)})})};
  }
  for (const ExprPtr &Value : Values) {
    if (containsUnresolvedValue(Value) ||
        containsBareDynamicValue(Value)) {
      // Larger named returns are only a win while every word is recovered;
      // an unresolved word falls through to the low-level return escape so it
      // neither emits TODO placeholders nor silently drops the return.
      currentContext().AllocBases = std::move(SavedAllocBases);
      currentContext().NextAllocBase = SavedNextAllocBase;
      currentContext().IntrinsicUses = std::move(SavedIntrinsicUses);
      restoreAllocLocalState(std::move(SavedAllocState));
      return std::nullopt;
    }
  }
  if (ConsumedStores != nullptr) {
    for (const llvm::StoreInst *Store : MatchedStores) {
      if (Store != nullptr) {
        ConsumedStores->insert(Store);
      }
    }
  }
  std::vector<Statement> Statements;
  Statements.reserve(Count + 1);
  for (unsigned I = 0; I < Count; ++I) {
    Statements.push_back(makeStmt(ExpressionStatement{makeExpr(
        AssignmentExpr{makeExpr(IdentifierExpr{"ret" + std::to_string(I)}),
                       "=", std::move(Values[I])})}));
  }
  std::vector<ExprPtr> ReturnValues;
  ReturnValues.reserve(Count);
  for (unsigned I = 0; I < Count; ++I) {
    ReturnValues.push_back(
        makeExpr(IdentifierExpr{"ret" + std::to_string(I)}));
  }
  Statements.push_back(makeStmt(ReturnStatement{
      makeExpr(TupleExpr{std::move(ReturnValues)})}));
  return Statements;
}

// Single dynamic string/bytes ABI return: the signature already declares
// returns (string memory) / returns (bytes memory) and the original buffer
// construction is kept as-is.  Replace only the backend escape with a helper
// call that decodes the ABI payload into a Solidity memory value (the prelude
// helper safely falls back to the raw buffer bytes if the layout is not a
// single dynamic ABI payload).
std::optional<Statement>
formatDynamicStringBytesReturn(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr || Callee->getName() != "evm_return" ||
      Call.arg_size() < 3) {
    return std::nullopt;
  }
  const std::vector<std::string> *ReturnTypes = currentContext().ReturnTypes;
  if (ReturnTypes == nullptr || ReturnTypes->size() != 1) {
    return std::nullopt;
  }
  const std::string &ReturnType = (*ReturnTypes)[0];
  if (ReturnType != "string" && ReturnType != "bytes") {
    return std::nullopt;
  }
  std::optional<std::string> ReturnKind =
      getStringMetadata(Call, "notdec.solidity.abi_return");
  if (!ReturnKind.has_value() || *ReturnKind != "dynamic_candidate") {
    return std::nullopt;
  }
  auto SavedAllocBases = currentContext().AllocBases;
  const unsigned SavedNextAllocBase = currentContext().NextAllocBase;
  auto SavedIntrinsicUses = currentContext().IntrinsicUses;
  auto SavedAllocState = saveAllocLocalState();
  ExprPtr Offset = wordOperandExpr(valueExpr(*Call.getArgOperand(1)),
                                   *Call.getArgOperand(1));
  ExprPtr Length = wordOperandExpr(valueExpr(*Call.getArgOperand(2)),
                                   *Call.getArgOperand(2));
  if (containsUnresolvedValue(Offset) || containsBareDynamicValue(Offset) ||
      containsUnresolvedValue(Length) || containsBareDynamicValue(Length)) {
    currentContext().AllocBases = std::move(SavedAllocBases);
    currentContext().NextAllocBase = SavedNextAllocBase;
    currentContext().IntrinsicUses = std::move(SavedIntrinsicUses);
    restoreAllocLocalState(std::move(SavedAllocState));
    return std::nullopt;
  }
  const bool IsString = ReturnType == "string";
  const std::string DecodeName =
      IsString ? "__evm_decode_string" : "__evm_decode_bytes";
  recordIntrinsicUse(DecodeName);
  return makeStmt(ReturnStatement{makeExpr(CallExpr{
      makeExpr(IdentifierExpr{DecodeName}),
      {std::move(Offset), std::move(Length)},
      {}})});
}


// Last-resort return escape for every evm_return that the high-level word
// formatters could not represent: dynamic lengths, returndata forwarding,
// partial static buffers, or returns in functions without a static signature.
// Empty-length returns become plain `return;` in void functions and keep
// `__evm_return(0, 0)` when the function declared return values.
std::optional<Statement> formatRawReturnEscape(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr || Callee->getName() != "evm_return" ||
      Call.arg_size() < 3) {
    return std::nullopt;
  }
  std::optional<std::string> ReturnKind =
      getStringMetadata(Call, "notdec.solidity.abi_return");
  std::optional<llvm::APInt> ReturnLength =
      constantIntValue(Call.getArgOperand(2));
  const bool IsEmptyReturn =
      (ReturnLength.has_value() && ReturnLength->isZero()) ||
      (ReturnKind.has_value() && *ReturnKind == "empty");
  if (IsEmptyReturn) {
    const std::vector<std::string> *ReturnTypes = currentContext().ReturnTypes;
    if (ReturnTypes == nullptr || ReturnTypes->empty()) {
      return makeStmt(ReturnStatement{nullptr});
    }
    recordIntrinsicUse("__evm_return");
    return makeStmt(ExpressionStatement{makeExpr(CallExpr{
        makeExpr(IdentifierExpr{"__evm_return"}),
        {makeExpr(LiteralExpr{"0", ""}), makeExpr(LiteralExpr{"0", ""})},
        {}})});
  }
  auto SavedAllocBases = currentContext().AllocBases;
  const unsigned SavedNextAllocBase = currentContext().NextAllocBase;
  auto SavedIntrinsicUses = currentContext().IntrinsicUses;
  auto SavedAllocState = saveAllocLocalState();
  ExprPtr Offset = wordOperandExpr(valueExpr(*Call.getArgOperand(1)),
                                   *Call.getArgOperand(1));
  ExprPtr Length = wordOperandExpr(valueExpr(*Call.getArgOperand(2)),
                                   *Call.getArgOperand(2));
  if (containsUnresolvedValue(Offset) || containsBareDynamicValue(Offset) ||
      containsUnresolvedValue(Length) || containsBareDynamicValue(Length)) {
    // Do not emit an unresolved placeholder into the compile ratchet; the
    // pre-existing drop behavior is safer until type recovery names operands.
    currentContext().AllocBases = std::move(SavedAllocBases);
    currentContext().NextAllocBase = SavedNextAllocBase;
    currentContext().IntrinsicUses = std::move(SavedIntrinsicUses);
    restoreAllocLocalState(std::move(SavedAllocState));
    return std::nullopt;
  }
  recordIntrinsicUse("__evm_return");
  return makeStmt(ExpressionStatement{makeExpr(CallExpr{
      makeExpr(IdentifierExpr{"__evm_return"}),
      {std::move(Offset), std::move(Length)}, {}})});
}

} // namespace notdec::backend::solidity::detail
