#include "BodyBuilderInternal.h"

namespace notdec::backend::solidity::detail {

bool isTraceNonClobberingCall(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr || !Callee->isDeclaration()) {
    return false;
  }
  llvm::StringRef Name = Callee->getName();
  if (Name.starts_with("notdec_solidity_") ||
      Name.starts_with("llvm.dbg.") ||
      Name.starts_with("llvm.lifetime.")) {
    return true;
  }
  static const llvm::StringRef WhitelistedEvmCalls[] = {
      "evm_sload",        "evm_sstore",       "evm_tload",
      "evm_tstore",       "evm_shl",          "evm_shr",
      "evm_sar",          "evm_add",          "evm_sub",
      "evm_mul",          "evm_div",          "evm_sdiv",
      "evm_mod",          "evm_smod",         "evm_addmod",
      "evm_mulmod",       "evm_exp",          "evm_signextend",
      "evm_byte",         "evm_clz",          "evm_sha3",
      "evm_caller",       "evm_callvalue",    "evm_calldataload",
      "evm_calldatasize", "evm_returndatasize", "evm_codesize",
      "evm_extcodesize",  "evm_extcodehash",  "evm_balance",
      "evm_selfbalance",  "evm_address",      "evm_origin",
      "evm_gasprice",     "evm_gas",          "evm_timestamp",
      "evm_number",       "evm_chainid",      "evm_basefee",
      "evm_blobbasefee",  "evm_blobhash",     "evm_gaslimit",
      "evm_prevrandao",   "evm_coinbase",     "evm_blockhash",
      "evm_pc",           "evm_msize",        "evm_log0",
      "evm_log1",         "evm_log2",         "evm_log3",
      "evm_log4",
  };
  for (llvm::StringRef Allowed : WhitelistedEvmCalls) {
    if (Name == Allowed) {
      return true;
    }
  }
  return false;
}

namespace {

std::optional<std::uint64_t>
constantPointerAddress64(const llvm::Value *Ptr) {
  std::optional<llvm::APInt> C = constantIntToPtrValue(Ptr);
  if (!C.has_value() && Ptr != nullptr &&
      llvm::isa<llvm::ConstantPointerNull>(Ptr)) {
    C = llvm::APInt(64, 0);
  }
  if (!C.has_value() || C->getActiveBits() > 64) {
    return std::nullopt;
  }
  return C->getZExtValue();
}

std::optional<std::uint64_t>
const64LoadNonNegOffset(const llvm::Value *V, const llvm::Value *Earlier,
                        std::uint64_t MaxTotalOffset, unsigned Depth);
std::optional<std::uint64_t>
basePlusBoundedNonNegOffset(const llvm::Value *V, const llvm::Value *Base,
                            std::uint64_t MaxTotalOffset, unsigned Depth);
bool isSafeSingleBlockFmpEncoderCall(const llvm::CallBase &Call);
const llvm::Value *intToPtrAddressInt(const llvm::Value *Ptr);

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
  std::optional<std::uint64_t> ConstSlotAddr =
      constantPointerAddress64(A->getPointerOperand());
  const bool IsConst64I256Load =
      A->getType()->isIntegerTy(256) && ConstSlotAddr.has_value() &&
      *ConstSlotAddr == 64;
  const llvm::Instruction *Earlier =
      A->comesBefore(B) ? static_cast<const llvm::Instruction *>(A)
                        : static_cast<const llvm::Instruction *>(B);
  const llvm::Instruction *Later =
      Earlier == A ? static_cast<const llvm::Instruction *>(B)
                   : static_cast<const llvm::Instruction *>(A);
  for (const llvm::Instruction *Cur = Earlier->getNextNode();
       Cur != nullptr && Cur != Later; Cur = Cur->getNextNode()) {
    if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(Cur)) {
      if (!isTraceNonClobberingCall(*Call) &&
          !(IsConst64I256Load && isSafeSingleBlockFmpEncoderCall(*Call))) {
        return false;
      }
      continue;
    }
    if (const auto *Store = llvm::dyn_cast<llvm::StoreInst>(Cur)) {
      if (sameMemorySlotPointer(Store->getPointerOperand(),
                                A->getPointerOperand())) {
        return false;
      }
      std::optional<std::uint64_t> SlotAddr =
          constantPointerAddress64(A->getPointerOperand());
      if (!SlotAddr.has_value()) {
        return false;
      }
      if (classifyConstSlotStore(*Store, *SlotAddr, 32) !=
          ConstSlotOverlap::Disjoint) {
        if (!IsConst64I256Load ||
            !Store->getValueOperand()->getType()->isIntegerTy(256)) {
          return false;
        }
        // Relies on the Solidity codegen invariant that the free memory
        // pointer slot 0x40 starts at 0x80 and grows monotonically, so
        // mload(0x40) + [0..4096] never overlaps slot [64, 96).
        if (!const64LoadNonNegOffset(
                        intToPtrAddressInt(Store->getPointerOperand()), Earlier,
                        4096, 0)
                .has_value()) {
          return false;
        }
      }
      continue;
    }
    if (Cur->mayWriteToMemory()) {
      return false;
    }
  }
  return true;
}

bool isConst64MemoryPointer(const llvm::Value *Ptr) {
  std::optional<std::uint64_t> Addr = constantPointerAddress64(Ptr);
  return Addr.has_value() && *Addr == 64;
}

bool isConst64MemoryLoad(const llvm::Value *V) {
  const auto *Load = llvm::dyn_cast_or_null<llvm::LoadInst>(V);
  return Load != nullptr && Load->getType()->isIntegerTy(256) &&
         isConst64MemoryPointer(Load->getPointerOperand());
}

bool isSmallConstantOffset(const llvm::Value *V) {
  std::optional<llvm::APInt> C = constantIntValue(V);
  if (!C.has_value() || C->getActiveBits() > 64) {
    return false;
  }
  return C->getZExtValue() <= 4096;
}

bool isBasePlusSmallConstant(const llvm::Value *V, const llvm::Value *Base,
                             unsigned Depth = 0) {
  if (V == nullptr || Base == nullptr || Depth > 4) {
    return false;
  }
  if (V == Base) {
    return true;
  }
  const auto *Add = llvm::dyn_cast<llvm::BinaryOperator>(V);
  if (Add == nullptr || Add->getOpcode() != llvm::Instruction::Add) {
    return false;
  }
  for (unsigned K = 0; K < 2; ++K) {
    if (isSmallConstantOffset(Add->getOperand(1 - K)) &&
        isBasePlusSmallConstant(Add->getOperand(K), Base, Depth + 1)) {
      return true;
    }
  }
  return false;
}

std::optional<std::uint64_t>
constantAddendFromBase(const llvm::Value *Expr, const llvm::Value *Base,
                       unsigned Depth = 0) {
  if (Expr == nullptr || Base == nullptr || Depth > 4) {
    return std::nullopt;
  }
  if (Expr == Base) {
    return std::uint64_t{0};
  }
  const auto *Add = llvm::dyn_cast<llvm::BinaryOperator>(Expr);
  if (Add == nullptr || Add->getOpcode() != llvm::Instruction::Add) {
    return std::nullopt;
  }
  for (unsigned K = 0; K < 2; ++K) {
    std::optional<llvm::APInt> C =
        constantIntValue(Add->getOperand(1 - K));
    if (!C.has_value() || C->getActiveBits() > 64) {
      continue;
    }
    std::optional<std::uint64_t> Rest =
        constantAddendFromBase(Add->getOperand(K), Base, Depth + 1);
    if (!Rest.has_value()) {
      continue;
    }
    const std::uint64_t Addend = C->getZExtValue();
    if (Addend <= ~std::uint64_t{0} - *Rest) {
      return *Rest + Addend;
    }
  }
  return std::nullopt;
}

const llvm::Value *intToPtrAddressInt(const llvm::Value *Ptr) {
  if (const auto *ITP = llvm::dyn_cast_or_null<llvm::IntToPtrInst>(Ptr)) {
    return ITP->getOperand(0);
  }
  if (const auto *Expr = llvm::dyn_cast_or_null<llvm::ConstantExpr>(Ptr);
      Expr != nullptr && Expr->getOpcode() == llvm::Instruction::IntToPtr &&
      Expr->getNumOperands() == 1) {
    return Expr->getOperand(0);
  }
  return nullptr;
}

std::optional<std::uint64_t>
const64LoadNonNegOffset(const llvm::Value *V, const llvm::Value *Earlier,
                        std::uint64_t MaxTotalOffset = 4096,
                        unsigned Depth = 0) {
  if (V == nullptr || Depth > 4) {
    return std::nullopt;
  }
  if ((Earlier != nullptr && V == Earlier) || isConst64MemoryLoad(V)) {
    return std::uint64_t{0};
  }
  const auto *Add = llvm::dyn_cast<llvm::BinaryOperator>(V);
  if (Add == nullptr || Add->getOpcode() != llvm::Instruction::Add) {
    return std::nullopt;
  }
  for (unsigned K = 0; K < 2; ++K) {
    std::optional<llvm::APInt> C = constantIntValue(Add->getOperand(1 - K));
    if (!C.has_value() || C->getActiveBits() > 64) {
      continue;
    }
    const std::uint64_t Offset = C->getZExtValue();
    if (Offset > MaxTotalOffset) {
      continue;
    }
    std::optional<std::uint64_t> BaseOff =
        const64LoadNonNegOffset(Add->getOperand(K), Earlier, MaxTotalOffset,
                                Depth + 1);
    if (!BaseOff.has_value() || *BaseOff > MaxTotalOffset - Offset) {
      continue;
    }
    return *BaseOff + Offset;
  }
  return std::nullopt;
}

std::optional<std::uint64_t>
basePlusBoundedNonNegOffset(const llvm::Value *V, const llvm::Value *Base,
                            std::uint64_t MaxTotalOffset = 4096,
                            unsigned Depth = 0) {
  if (V == nullptr || Base == nullptr || Depth > 4) {
    return std::nullopt;
  }
  if (V == Base) {
    return std::uint64_t{0};
  }
  const auto *Add = llvm::dyn_cast<llvm::BinaryOperator>(V);
  if (Add == nullptr || Add->getOpcode() != llvm::Instruction::Add) {
    return std::nullopt;
  }
  for (unsigned K = 0; K < 2; ++K) {
    std::optional<llvm::APInt> C = constantIntValue(Add->getOperand(1 - K));
    if (!C.has_value() || C->getActiveBits() > 64) {
      continue;
    }
    const std::uint64_t Offset = C->getZExtValue();
    if (Offset > MaxTotalOffset) {
      continue;
    }
    std::optional<std::uint64_t> BaseOff = basePlusBoundedNonNegOffset(
        Add->getOperand(K), Base, MaxTotalOffset, Depth + 1);
    if (!BaseOff.has_value() || *BaseOff > MaxTotalOffset - Offset) {
      continue;
    }
    return *BaseOff + Offset;
  }
  return std::nullopt;
}

bool isSafeSingleBlockFmpEncoderCall(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr || Callee->isDeclaration() || Callee->size() != 1) {
    return false;
  }
  for (const llvm::Instruction &Inst : Callee->getEntryBlock()) {
    if (const auto *InnerCall = llvm::dyn_cast<llvm::CallBase>(&Inst)) {
      if (!isTraceNonClobberingCall(*InnerCall)) {
        return false;
      }
      continue;
    }
    if (const auto *InnerStore = llvm::dyn_cast<llvm::StoreInst>(&Inst)) {
      if (classifyConstSlotStore(*InnerStore, 64, 32) ==
          ConstSlotOverlap::Disjoint) {
        continue;
      }
      if (!InnerStore->getValueOperand()->getType()->isIntegerTy(256)) {
        return false;
      }
      const llvm::Value *AddrInt =
          intToPtrAddressInt(InnerStore->getPointerOperand());
      if (AddrInt == nullptr) {
        return false;
      }
      bool MatchesFmpArgument = false;
      for (const llvm::Argument &Arg : Callee->args()) {
        if (Arg.getArgNo() >= Call.arg_size()) {
          continue;
        }
        std::optional<std::uint64_t> ArgOff =
            basePlusBoundedNonNegOffset(AddrInt, &Arg, 4096, 0);
        if (!ArgOff.has_value()) {
          continue;
        }
        const llvm::Value *Actual = Call.getArgOperand(Arg.getArgNo());
        std::optional<std::uint64_t> ActualOff =
            const64LoadNonNegOffset(Actual, /*Earlier=*/nullptr, 4096, 0);
        if (!ActualOff.has_value() ||
            *ActualOff > 4096 - *ArgOff) {
          continue;
        }
        MatchesFmpArgument = true;
        break;
      }
      if (!MatchesFmpArgument) {
        return false;
      }
      continue;
    }
    if (!llvm::isa<llvm::LoadInst>(&Inst) && Inst.mayWriteToMemory()) {
      return false;
    }
  }
  return true;
}

bool equivalentLengthBase(const llvm::Value *A, const llvm::Value *B) {
  if (A == B) {
    return true;
  }
  const bool AIsConst64Load = isConst64MemoryLoad(A);
  const bool BIsConst64Load = isConst64MemoryLoad(B);
  if (const auto *LA = llvm::dyn_cast_or_null<llvm::LoadInst>(A)) {
    if (const auto *LB = llvm::dyn_cast_or_null<llvm::LoadInst>(B)) {
      if (equivalentMemoryLoads(LA, LB)) {
        return true;
      }
    }
  }
  if (BIsConst64Load) {
    std::optional<const llvm::Value *> Stored =
        resolveConst64LoadStoredValue(*llvm::cast<llvm::LoadInst>(B));
    if (Stored.has_value()) {
      if (*Stored == A) {
        return true;
      }
      if (AIsConst64Load) {
        std::optional<const llvm::Value *> Other =
            resolveConst64LoadStoredValue(*llvm::cast<llvm::LoadInst>(A));
        if (Other.has_value() && *Other == *Stored) {
          return true;
        }
      }
    }
  }
  if (AIsConst64Load && !BIsConst64Load) {
    std::optional<const llvm::Value *> Stored =
        resolveConst64LoadStoredValue(*llvm::cast<llvm::LoadInst>(A));
    if (Stored.has_value() && *Stored == B) {
      return true;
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
    unsigned Depth,
    const llvm::SmallPtrSetImpl<const llvm::Value *> *Anchors = nullptr) {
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
  std::optional<llvm::APInt> C = evalConstantWord(V);
  if (!C.has_value()) {
    C = constantIntValue(V);
  }
  if (!C.has_value()) {
    C = uniformCallsiteConstantArg(V);
  }
  if (C.has_value()) {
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
        extractAffineWord(OtherSide, Subst, Depth + 1, Anchors);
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
  if (Anchors != nullptr && Anchors->count(V) != 0) {
    AffineWord W;
    W.Base = V;
    W.IsConst = false;
    W.Offset = 0;
    W.Valid = true;
    return W;
  }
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
      if (!CL.has_value() && !CR.has_value()) {
        AffineWord W;
        W.Base = V;
        W.IsConst = false;
        W.Offset = 0;
        W.Valid = true;
        return W;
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
                                 Depth + 1, Anchors);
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

} // namespace

ConstSlotOverlap classifyConstSlotStore(const llvm::StoreInst &Store,
                                        std::uint64_t SlotStart,
                                        std::uint64_t SlotBytes) {
  llvm::Type *StoredTy = Store.getValueOperand()->getType();
  if (!StoredTy->isIntegerTy()) {
    return ConstSlotOverlap::Clobber;
  }
  const unsigned BitWidth = StoredTy->getIntegerBitWidth();
  if (BitWidth < 8 || BitWidth % 8 != 0) {
    return ConstSlotOverlap::Clobber;
  }
  const std::uint64_t StoreBytes = BitWidth / 8;
  std::optional<std::uint64_t> ParsedAddr =
      constantPointerAddress64(Store.getPointerOperand());
  if (!ParsedAddr.has_value()) {
    return ConstSlotOverlap::Clobber;
  }
  const std::uint64_t Addr = *ParsedAddr;
  if (Addr == SlotStart && StoreBytes == SlotBytes &&
      StoredTy->isIntegerTy(256)) {
    return ConstSlotOverlap::ExactMatch;
  }
  if (Addr > ~std::uint64_t{0} - StoreBytes) {
    return ConstSlotOverlap::Clobber;
  }
  if (SlotStart > ~std::uint64_t{0} - SlotBytes) {
    return ConstSlotOverlap::Clobber;
  }
  if (Addr + StoreBytes <= SlotStart ||
      Addr >= SlotStart + SlotBytes) {
    return ConstSlotOverlap::Disjoint;
  }
  return ConstSlotOverlap::Clobber;
}

bool isFreeMemoryPointerDerived(const llvm::Value *V, unsigned Depth) {
  if (V == nullptr || Depth > 4) {
    return false;
  }
  if (isConst64MemoryLoad(V)) {
    return true;
  }
  const auto *Add = llvm::dyn_cast<llvm::BinaryOperator>(V);
  if (Add == nullptr || Add->getOpcode() != llvm::Instruction::Add) {
    return false;
  }
  return isFreeMemoryPointerDerived(Add->getOperand(0), Depth + 1) ||
         isFreeMemoryPointerDerived(Add->getOperand(1), Depth + 1);
}

std::optional<llvm::APInt>
uniformCallsiteConstantArg(const llvm::Value *V) {
  const auto *Arg = llvm::dyn_cast_or_null<llvm::Argument>(V);
  if (Arg == nullptr || !Arg->getType()->isIntegerTy(256)) {
    return std::nullopt;
  }
  const llvm::Function *F = Arg->getParent();
  if (F == nullptr) {
    return std::nullopt;
  }
  const unsigned ArgNo = Arg->getArgNo();
  std::optional<llvm::APInt> Common;
  bool HasCallsite = false;
  for (const llvm::Use &Use : F->uses()) {
    const auto *Call = llvm::dyn_cast<llvm::CallBase>(Use.getUser());
    if (Call == nullptr || Call->getCalledFunction() != F ||
        ArgNo >= Call->arg_size()) {
      return std::nullopt;
    }
    const auto *C =
        llvm::dyn_cast<llvm::ConstantInt>(Call->getArgOperand(ArgNo));
    if (C == nullptr) {
      return std::nullopt;
    }
    llvm::APInt Value = C->getValue().zextOrTrunc(256);
    if (!Common.has_value()) {
      Common = Value;
      HasCallsite = true;
    } else if (*Common != Value) {
      return std::nullopt;
    }
  }
  if (!HasCallsite) {
    return std::nullopt;
  }
  return Common;
}

std::optional<const llvm::Value *>
resolveConst64LoadStoredValue(const llvm::LoadInst &Load) {
  if (!isConst64MemoryLoad(&Load)) {
    return std::nullopt;
  }
  constexpr unsigned MaxInstructions = 128;
  constexpr unsigned MaxPredSteps = 4;
  struct DeferredStore {
    const llvm::StoreInst *Store = nullptr;
    const llvm::Value *AddrInt = nullptr;
  };
  llvm::SmallVector<DeferredStore, 8> DeferredStores;
  const llvm::Value *StoredValue = nullptr;
  unsigned Steps = 0;
  unsigned PredSteps = 0;
  const llvm::BasicBlock *BB = Load.getParent();
  llvm::SmallPtrSet<const llvm::BasicBlock *, 8> Visited;
  Visited.insert(BB);
  const llvm::Instruction *Cur = Load.getPrevNode();
  while (true) {
    while (Cur != nullptr && Steps < MaxInstructions) {
      ++Steps;
      if (const auto *Store = llvm::dyn_cast<llvm::StoreInst>(Cur)) {
        const llvm::Value *Ptr = Store->getPointerOperand();
        const bool HasConstAddr =
            constantIntToPtrValue(Ptr).has_value() ||
            llvm::isa<llvm::ConstantPointerNull>(Ptr);
        if (HasConstAddr) {
          const ConstSlotOverlap Overlap =
              classifyConstSlotStore(*Store, 64, 32);
          if (Overlap == ConstSlotOverlap::ExactMatch) {
            StoredValue = Store->getValueOperand();
            break;
          }
          if (Overlap == ConstSlotOverlap::Clobber) {
            return std::nullopt;
          }
          Cur = Cur->getPrevNode();
          continue;
        }
        const llvm::Value *AddrInt = intToPtrAddressInt(Ptr);
        if (AddrInt == nullptr) {
          return std::nullopt;
        }
        DeferredStores.push_back(DeferredStore{Store, AddrInt});
        Cur = Cur->getPrevNode();
        continue;
      }
      if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(Cur)) {
        if (!isTraceNonClobberingCall(*Call)) {
          return std::nullopt;
        }
      } else if (!llvm::isa<llvm::LoadInst>(Cur) &&
                 Cur->mayWriteToMemory()) {
        return std::nullopt;
      }
      Cur = Cur->getPrevNode();
    }
    if (StoredValue != nullptr) {
      break;
    }
    if (Steps >= MaxInstructions || PredSteps >= MaxPredSteps) {
      return std::nullopt;
    }
    const llvm::BasicBlock *Pred = BB->getSinglePredecessor();
    if (Pred == nullptr || !Visited.insert(Pred).second) {
      return std::nullopt;
    }
    ++PredSteps;
    BB = Pred;
    Cur = BB->getTerminator();
  }
  if (!DeferredStores.empty()) {
    for (const DeferredStore &Deferred : DeferredStores) {
      if (!Deferred.Store->getValueOperand()->getType()->isIntegerTy(256)) {
        return std::nullopt;
      }
      if (!isBasePlusSmallConstant(Deferred.AddrInt, StoredValue)) {
        return std::nullopt;
      }
    }
    if (!isFreeMemoryPointerDerived(StoredValue)) {
      return std::nullopt;
    }
  }
  return StoredValue;
}

std::optional<unsigned> eventDataWordCount(const llvm::CallBase &Call) {
  if (Call.arg_size() < 3) {
    return std::nullopt;
  }
  const llvm::Value *LengthVal = Call.getArgOperand(2);
  std::optional<llvm::APInt> C = constantIntValue(LengthVal);
  if (!C.has_value()) {
    C = uniformCallsiteConstantArg(LengthVal);
  }
  if (C.has_value()) {
    if (C->ugt(512) || (C->getZExtValue() % 32) != 0) {
      return std::nullopt;
    }
    return static_cast<unsigned>(C->getZExtValue() / 32);
  }
  const llvm::Value *LengthExpr = LengthVal;
  std::uint64_t ConstantAddend = 0;
  if (const auto *OuterAdd = llvm::dyn_cast<llvm::BinaryOperator>(LengthVal);
      OuterAdd != nullptr &&
      OuterAdd->getOpcode() == llvm::Instruction::Add) {
    for (unsigned K = 0; K < 2; ++K) {
      std::optional<llvm::APInt> Addend =
          constantIntValue(OuterAdd->getOperand(1 - K));
      if (!Addend.has_value() || Addend->getActiveBits() > 64) {
        continue;
      }
      LengthExpr = OuterAdd->getOperand(K);
      ConstantAddend = Addend->getZExtValue();
      break;
    }
  }
  if (ConstantAddend > 512) {
    return std::nullopt;
  }
  const auto *Sub = llvm::dyn_cast<llvm::BinaryOperator>(LengthExpr);
  if (Sub == nullptr ||
      Sub->getOpcode() != llvm::Instruction::Sub) {
    return std::nullopt;
  }
  llvm::SmallPtrSet<const llvm::Value *, 4> Anchors;
  auto CollectAnchors = [&](auto &&Self, const llvm::Value *V,
                            unsigned Depth) -> void {
    if (V == nullptr || Depth > 8) {
      return;
    }
    if (const auto *Load = llvm::dyn_cast<llvm::LoadInst>(V)) {
      if (std::optional<const llvm::Value *> Stored =
              resolveConst64LoadStoredValue(*Load)) {
        Anchors.insert(*Stored);
      }
      return;
    }
    if (const auto *Bin = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
      for (const llvm::Use &Op : Bin->operands()) {
        Self(Self, Op.get(), Depth + 1);
      }
    }
  };
  CollectAnchors(CollectAnchors, Sub->getOperand(0), 0);
  CollectAnchors(CollectAnchors, Sub->getOperand(1), 0);
  const std::map<const llvm::Value *, const llvm::Value *> Empty;
  std::optional<AffineWord> End =
      extractAffineWord(Sub->getOperand(0), Empty, 0, &Anchors);
  std::optional<AffineWord> Start =
      extractAffineWord(Sub->getOperand(1), Empty, 0, &Anchors);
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
    if (equivalentLengthBase(End->Base, Start->Base)) {
      if (End->Offset < Start->Offset) {
        return std::nullopt;
      }
      Diff = End->Offset - Start->Offset;
    } else {
      std::optional<const llvm::Value *> Stored;
      if (const auto *StartLoad =
              llvm::dyn_cast<llvm::LoadInst>(Start->Base)) {
        Stored = resolveConst64LoadStoredValue(*StartLoad);
      }
      if (!Stored.has_value()) {
        return std::nullopt;
      }
      std::optional<std::uint64_t> OffsetDelta =
          constantAddendFromBase(*Stored, End->Base);
      if (!OffsetDelta.has_value() || End->Offset < Start->Offset ||
          *OffsetDelta > End->Offset - Start->Offset) {
        return std::nullopt;
      }
      Diff = End->Offset - Start->Offset - *OffsetDelta;
    }
  } else {
    return std::nullopt;
  }
  if (Diff > 512 - ConstantAddend) {
    return std::nullopt;
  }
  Diff += ConstantAddend;
  if (Diff % 32 != 0) {
    return std::nullopt;
  }
  return static_cast<unsigned>(Diff / 32);
}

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
    // A dynamic type must never be marked indexed: a topic only stores the
    // keccak256 hash of a dynamic value, so emitting the decoded data
    // parameter as indexed would silently change the event ABI.
    unsigned KnownIndexedCount = 0;
    for (const BodyBuilder::KnownEventParam &Param : Known.Params) {
      if (Param.Indexed) {
        ++KnownIndexedCount;
      }
      if (Param.Indexed && isDynamicAbiType(Param.Type)) {
        return std::nullopt;
      }
    }
    if (knownEventHasDynamicData(Known) &&
        KnownIndexedCount != IndexedCount) {
      return std::nullopt;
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
