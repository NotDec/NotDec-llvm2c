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
                                               const llvm::Value *StorePointer) {
  if (StorePointer == nullptr) {
    return nullptr;
  }
  for (auto It = llvm::BasicBlock::const_iterator(&Call), Begin =
                                                      Call.getParent()->begin();
       It != Begin;) {
    --It;
    const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&*It);
    if (Store != nullptr && Store->getPointerOperand() == StorePointer) {
      return Store->getValueOperand();
    }
  }
  return nullptr;
}


const llvm::Value *findAllocatedSingleWordReturnValue(const llvm::CallBase &Call) {
  // MemoryBufferAnalysis rewrites dynamic ABI buffers to calloc-backed
  // pointers before Solidity printing.  For one-word returns, the returned
  // pointer and preceding store identify the high-level return expression.
  const llvm::Value *StorePointer = ptrToIntPointerValue(Call.getArgOperand(1));
  return findStoredValueBeforeReturn(Call, StorePointer);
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
                                               std::uint64_t BufferOffset) {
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
      return Store->getValueOperand();
    }
  }
  return nullptr;
}


std::optional<Statement> formatSingleWordReturn(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr || Callee->getName() != "evm_return" ||
      Call.arg_size() < 3) {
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
    const llvm::Value *Stored = findReturnBufferStoreBefore(
        Call, BasePtr, Call.getArgOperand(1), 0);
    if (Stored == nullptr) {
      Stored = findAllocatedSingleWordReturnValue(Call);
    }
    if (Stored != nullptr) {
      return makeStmt(ReturnStatement{wordReturnExpr(valueExpr(*Stored), *Stored)});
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
    return makeStmt(ReturnStatement{
        wordReturnExpr(valueExpr(*Store->getValueOperand()),
                       *Store->getValueOperand())});
  }

  return std::nullopt;
}


// Multiple ABI return words: a complete set of stores at 0, 32, ... maps back
// to the declared ret0..retN-1 order.  A partial buffer keeps the previous
// behavior (no return statement) instead of guessing.
std::optional<Statement> formatMultiWordReturn(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr || Callee->getName() != "evm_return" ||
      Call.arg_size() < 3) {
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
  // Deeper tuples can exceed solc's stack limit in a plain (non-viaIR)
  // compile, so keep the previous behavior for them instead of emitting a
  // function that no longer compiles.
  if (Count > 4) {
    return std::nullopt;
  }

  std::optional<llvm::APInt> ReturnOffset =
      constantIntValue(Call.getArgOperand(1));
  const llvm::Value *BasePtr = ptrToIntPointerValue(Call.getArgOperand(1));
  std::vector<const llvm::Value *> Stored(Count, nullptr);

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
  for (const llvm::Value *Value : Stored) {
    Values.push_back(wordReturnExpr(valueExpr(*Value), *Value));
  }
  return makeStmt(ReturnStatement{makeExpr(TupleExpr{std::move(Values)})});
}

} // namespace notdec::backend::solidity::detail
