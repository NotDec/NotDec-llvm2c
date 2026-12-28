#include "BodyBuilderInternal.h"

namespace notdec::backend::solidity::detail {


// Render an un-restored non-empty evm_revert as the __evm_revert(offset, size)
// escape, keeping the payload memory writes that precede it in the body.  An
// empty revert (kind "empty" or a constant zero size) returns nullopt so the
// caller keeps `revert(); // empty`, whose require() folding depends on the
// comment.  Unresolved operands also return nullopt: the conservative fallback
// comment never adds a new unresolved value to the compile ratchet.
std::optional<Statement> formatEvmRevertEscape(const llvm::CallBase &Call,
                                               bool EmptyKind) {
  if (EmptyKind || Call.arg_size() < 3) {
    return std::nullopt;
  }
  if (std::optional<llvm::APInt> Size =
          constantIntValue(Call.getArgOperand(2));
      Size.has_value() && Size->isZero()) {
    return std::nullopt;
  }
  auto SavedAllocBases = currentContext().AllocBases;
  const unsigned SavedNextAllocBase = currentContext().NextAllocBase;
  auto SavedIntrinsicUses = currentContext().IntrinsicUses;
  auto SavedAllocState = saveAllocLocalState();
  ExprPtr Offset = wordOperandExpr(valueExpr(*Call.getArgOperand(1)),
                                   *Call.getArgOperand(1));
  ExprPtr Size = wordOperandExpr(valueExpr(*Call.getArgOperand(2)),
                                 *Call.getArgOperand(2));
  if (containsUnresolvedValue(Offset) || containsBareDynamicValue(Offset) ||
      containsUnresolvedValue(Size) || containsBareDynamicValue(Size)) {
    currentContext().AllocBases = std::move(SavedAllocBases);
    currentContext().NextAllocBase = SavedNextAllocBase;
    currentContext().IntrinsicUses = std::move(SavedIntrinsicUses);
    restoreAllocLocalState(std::move(SavedAllocState));
    return std::nullopt;
  }
  recordIntrinsicUse("__evm_revert");
  return makeStmt(ExpressionStatement{makeExpr(CallExpr{
      makeExpr(IdentifierExpr{"__evm_revert"}),
      {std::move(Offset), std::move(Size)}, {}})});
}



Statement formatRevertStatement(
    const llvm::Instruction &I, llvm::StringRef Kind,
    std::set<const llvm::StoreInst *> *ConsumedStores) {
  if (Kind == "error_string") {
    auto extractConstWord256 =
        [](const llvm::Value *V) -> std::optional<llvm::APInt> {
      if (const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(V)) {
        return CI->getValue().zextOrTrunc(256);
      }
      const auto *C = llvm::dyn_cast<llvm::CallBase>(V);
      if (C == nullptr || C->getCalledFunction() == nullptr ||
          C->getCalledFunction()->getName() != "evm_shl" ||
          C->arg_size() != 2) {
        return std::nullopt;
      }
      const auto *Amount = llvm::dyn_cast<llvm::ConstantInt>(C->getArgOperand(0));
      const auto *Payload = llvm::dyn_cast<llvm::ConstantInt>(C->getArgOperand(1));
      if (Amount == nullptr || Payload == nullptr ||
          Amount->getValue().getActiveBits() > 8) {
        return std::nullopt;
      }
      const std::uint64_t Shift = Amount->getValue().getZExtValue();
      if (Shift > 255) {
        return std::nullopt;
      }
      return Payload->getValue().zextOrTrunc(256).shl(Shift);
    };

    auto decodeAsciiErrorString =
        [](const std::vector<llvm::APInt> &Words,
           std::uint64_t Len) -> std::optional<std::string> {
      std::string Text;
      Text.reserve(static_cast<std::size_t>(Len));
      for (std::uint64_t Pos = 0; Pos < Len; ++Pos) {
        const unsigned W = static_cast<unsigned>(Pos / 32);
        if (W >= Words.size()) {
          return std::nullopt;
        }
        const unsigned ByteInWord = static_cast<unsigned>(Pos % 32);
        const unsigned char C = static_cast<unsigned char>(
            Words[W].extractBits(8, (31 - ByteInWord) * 8).getZExtValue());
        if (!((C >= 0x20 && C <= 0x7e) || C == '\t' || C == '\n' ||
              C == '\r')) {
          return std::nullopt;
        }
        Text.push_back(static_cast<char>(C));
      }
      return Text;
    };

    auto matchMemStoreOffset = [](const llvm::Value *Ptr,
                                  const llvm::Value *BaseInt,
                                  const llvm::Value *BasePtr,
                                  std::uint64_t ByteOff) -> bool {
      Ptr = Ptr->stripPointerCasts();
      if (ByteOff == 0) {
        if (BasePtr != nullptr && Ptr == BasePtr) {
          return true;
        }
        if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(Ptr);
            ITP != nullptr && BaseInt != nullptr &&
            ITP->getOperand(0) == BaseInt) {
          return true;
        }
      }
      if (const auto *GEP = llvm::dyn_cast<llvm::GetElementPtrInst>(Ptr);
          GEP != nullptr && BasePtr != nullptr &&
          GEP->getPointerOperand()->stripPointerCasts() == BasePtr &&
          GEP->getNumIndices() == 1 &&
          GEP->getSourceElementType()->isIntegerTy(8)) {
        if (const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(GEP->getOperand(1));
            CI != nullptr && CI->getValue() == ByteOff) {
          return true;
        }
      }
      if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(Ptr);
          ITP != nullptr && BaseInt != nullptr) {
        if (const auto *Add =
                llvm::dyn_cast<llvm::BinaryOperator>(ITP->getOperand(0));
            Add != nullptr && Add->getOpcode() == llvm::Instruction::Add) {
          for (unsigned K = 0; K < 2; ++K) {
            if (Add->getOperand(K) == BaseInt) {
              if (const auto *CI =
                      llvm::dyn_cast<llvm::ConstantInt>(Add->getOperand(1 - K));
                  CI != nullptr && CI->getValue() == ByteOff) {
                return true;
              }
            }
          }
        }
      }
      return false;
    };

    auto findStoredConstWord =
        [&](const llvm::Instruction *Anchor, const llvm::Value *BaseInt,
            const llvm::Value *BasePtr,
            std::uint64_t ByteOff,
            const llvm::StoreInst **OutStore) -> std::optional<llvm::APInt> {
      unsigned Steps = 0;
      for (const llvm::Instruction *Prev = Anchor->getPrevNode();
           Prev != nullptr && Steps < 48; Prev = Prev->getPrevNode(), ++Steps) {
        const auto *Store = llvm::dyn_cast<llvm::StoreInst>(Prev);
        if (Store == nullptr ||
            !Store->getValueOperand()->getType()->isIntegerTy(256)) {
          continue;
        }
        if (!matchMemStoreOffset(Store->getPointerOperand(), BaseInt, BasePtr,
                                 ByteOff)) {
          continue;
        }
        if (OutStore != nullptr) {
          *OutStore = Store;
        }
        return extractConstWord256(Store->getValueOperand());
      }
      return std::nullopt;
    };

    auto findStoredConstInt =
        [&](const llvm::Instruction *Anchor, const llvm::Value *BaseInt,
            const llvm::Value *BasePtr,
            std::uint64_t ByteOff,
            const llvm::StoreInst **OutStore) -> std::optional<llvm::APInt> {
      unsigned Steps = 0;
      for (const llvm::Instruction *Prev = Anchor->getPrevNode();
           Prev != nullptr && Steps < 48; Prev = Prev->getPrevNode(), ++Steps) {
        const auto *Store = llvm::dyn_cast<llvm::StoreInst>(Prev);
        if (Store == nullptr) {
          continue;
        }
        if (!matchMemStoreOffset(Store->getPointerOperand(), BaseInt, BasePtr,
                                 ByteOff)) {
          continue;
        }
        if (const auto *CI =
                llvm::dyn_cast<llvm::ConstantInt>(Store->getValueOperand())) {
          if (OutStore != nullptr) {
            *OutStore = Store;
          }
          return CI->getValue().zextOrTrunc(256);
        }
        return std::nullopt;
      }
      return std::nullopt;
    };

    auto extractDecodedString =
        [&](const llvm::Instruction *Anchor, const llvm::Value *BaseInt,
            const llvm::Value *BasePtr,
            std::uint64_t Len,
            std::vector<const llvm::StoreInst *> *StoresOut)
        -> std::optional<std::string> {
      const unsigned NumWords = static_cast<unsigned>((Len + 31) / 32);
      std::vector<llvm::APInt> Words;
      Words.reserve(NumWords);
      for (unsigned W = 0; W < NumWords; ++W) {
        const std::uint64_t ByteOff = 68 + static_cast<std::uint64_t>(W) * 32;
        const llvm::StoreInst *MatchedStore = nullptr;
        std::optional<llvm::APInt> Word =
            findStoredConstWord(Anchor, BaseInt, BasePtr, ByteOff,
                                &MatchedStore);
        if (!Word) {
          return std::nullopt;
        }
        if (StoresOut != nullptr && MatchedStore != nullptr) {
          StoresOut->push_back(MatchedStore);
        }
        Words.push_back(std::move(*Word));
      }
      return decodeAsciiErrorString(Words, Len);
    };

    // Consume every store that builds an Error(string) payload relative to
    // the revert buffer base: selector at 0, ABI offset at 4, length at 36,
    // and the string words starting at 68.
    auto consumeStringBufferStores =
        [&](const llvm::Instruction *Anchor, const llvm::Value *BaseInt,
            const llvm::Value *BasePtr,
            std::uint64_t StringLen) -> bool {
      if (ConsumedStores == nullptr) {
        return false;
      }
      bool MatchedAny = false;
      std::vector<std::uint64_t> Offsets{0, 4, 36};
      const std::uint64_t NumWords =
          (StringLen + 31) / 32;
      for (std::uint64_t W = 0; W < NumWords; ++W) {
        Offsets.push_back(68 + W * 32);
      }
      unsigned Steps = 0;
      for (const llvm::Instruction *Prev = Anchor->getPrevNode();
           Prev != nullptr && Steps < 64;
           Prev = Prev->getPrevNode(), ++Steps) {
        const auto *Store = llvm::dyn_cast<llvm::StoreInst>(Prev);
        if (Store == nullptr) {
          continue;
        }
        for (std::uint64_t Off : Offsets) {
          if (matchMemStoreOffset(Store->getPointerOperand(), BaseInt,
                                  BasePtr, Off)) {
            ConsumedStores->insert(Store);
            MatchedAny = true;
            break;
          }
        }
      }
      return MatchedAny;
    };

    if (std::optional<std::string> Literal = getStringMetadata(
            I, "notdec.solidity_revert.error_string_literal")) {
      const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
      if (Call != nullptr && Call->arg_size() >= 3) {
        const llvm::Value *OffsetVal = Call->getArgOperand(1);
        const llvm::Value *BasePtr = nullptr;
        if (const auto *P2I = llvm::dyn_cast<llvm::PtrToIntInst>(OffsetVal)) {
          BasePtr = P2I->getOperand(0)->stripPointerCasts();
        }
        bool Matched =
            consumeStringBufferStores(&I, OffsetVal, BasePtr, Literal->size());
        if (!Matched && ConsumedStores != nullptr) {
          auto TryBase = [&](const llvm::Value *BaseInt,
                             const llvm::Value *ExplicitPtr) -> bool {
            if (BaseInt == nullptr) {
              return false;
            }
            const llvm::Value *CandidatePtr = ExplicitPtr;
            if (CandidatePtr == nullptr) {
              if (const auto *P2I =
                      llvm::dyn_cast<llvm::PtrToIntInst>(BaseInt)) {
                CandidatePtr = P2I->getOperand(0)->stripPointerCasts();
              }
            }
            return consumeStringBufferStores(&I, BaseInt, CandidatePtr,
                                             Literal->size());
          };
          auto IsFreeMemoryPointerValue =
              [&](const llvm::Value *V) -> bool {
            if (V == nullptr) {
              return false;
            }
            V = V->stripPointerCasts();
            if (const auto *Load = llvm::dyn_cast<llvm::LoadInst>(V)) {
              const llvm::Value *Off = memoryOffsetOfPointer(
                  Load->getPointerOperand()->stripPointerCasts());
              if (Off != nullptr) {
                std::optional<llvm::APInt> CI = constantIntValue(Off);
                if (CI.has_value() && CI->getActiveBits() <= 64 &&
                    CI->getZExtValue() == 64) {
                  return true;
                }
              }
            }
            if (const auto *P2I = llvm::dyn_cast<llvm::PtrToIntInst>(V)) {
              return isHostAllocationPointer(
                  P2I->getOperand(0)->stripPointerCasts());
            }
            return isHostAllocationPointer(V);
          };
          // A reloaded free-memory base leaves the trailing size as
          // `sub (base + tail), reloaded_base`; recover the write base from
          // that subtraction (mirroring SolidityRevertPass's trailing payload
          // base fallback).
          const llvm::Value *AltBase = nullptr;
          if (const auto *Size = llvm::dyn_cast<llvm::BinaryOperator>(
                  Call->getArgOperand(2));
              Size != nullptr &&
              Size->getOpcode() == llvm::Instruction::Sub &&
              (Size->getOperand(1) == OffsetVal ||
               (IsFreeMemoryPointerValue(Size->getOperand(1)) &&
                IsFreeMemoryPointerValue(OffsetVal)))) {
            if (const auto *End = llvm::dyn_cast<llvm::BinaryOperator>(
                    Size->getOperand(0));
                End != nullptr &&
                End->getOpcode() == llvm::Instruction::Add) {
              for (unsigned K = 0; K < 2; ++K) {
                std::optional<llvm::APInt> Tail =
                    constantIntValue(End->getOperand(1 - K));
                if (Tail.has_value() && Tail->getActiveBits() <= 64 &&
                    Tail->getZExtValue() >= 4) {
                  AltBase = End->getOperand(K);
                  break;
                }
              }
            }
          }
          if (TryBase(AltBase, nullptr)) {
            Matched = true;
          }
          // The revert base may be a reload of the free-memory slot (0x40)
          // while the payload stores use an earlier load of the same slot in
          // the same basic block.  Backtrack to that earlier load as the base.
          if (!Matched) {
            const auto *Reload =
                llvm::dyn_cast<llvm::LoadInst>(OffsetVal);
            if (Reload != nullptr) {
              auto SameMemorySlot = [&](const llvm::Value *A,
                                        const llvm::Value *B) -> bool {
                const llvm::Value *PA = A->stripPointerCasts();
                const llvm::Value *PB = B->stripPointerCasts();
                if (PA == PB) {
                  return true;
                }
                const llvm::Value *OA = memoryOffsetOfPointer(PA);
                const llvm::Value *OB = memoryOffsetOfPointer(PB);
                if (OA == nullptr || OB == nullptr) {
                  return false;
                }
                if (OA == OB) {
                  return true;
                }
                std::optional<llvm::APInt> CA = constantIntValue(OA);
                std::optional<llvm::APInt> CB = constantIntValue(OB);
                return CA.has_value() && CB.has_value() && *CA == *CB;
              };
              for (const llvm::Instruction *Prev = I.getPrevNode();
                   Prev != nullptr; Prev = Prev->getPrevNode()) {
                const auto *PrevLoad =
                    llvm::dyn_cast<llvm::LoadInst>(Prev);
                if (PrevLoad == nullptr || PrevLoad == Reload ||
                    PrevLoad->getType() != Reload->getType()) {
                  continue;
                }
                if (!SameMemorySlot(PrevLoad->getPointerOperand(),
                                    Reload->getPointerOperand())) {
                  continue;
                }
                if (TryBase(PrevLoad, nullptr)) {
                  Matched = true;
                  break;
                }
              }
            }
          }
        }
      }
      return makeStmt(RequireStatement{
          makeExpr(LiteralExpr{"false", ""}),
          {makeExpr(LiteralExpr{solidityStringLiteral(*Literal), ""})}});
    }

    if (std::optional<std::string> LengthStr =
            getStringMetadata(I, "notdec.solidity_revert.error_string_length")) {
      const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
      std::uint64_t Len = 0;
      if (Call != nullptr && Call->arg_size() >= 3 &&
          !llvm::StringRef(*LengthStr).getAsInteger(10, Len) && Len >= 1 &&
          Len <= 256) {
        const llvm::Value *OffsetVal = Call->getArgOperand(1);
        const llvm::Value *BasePtr = nullptr;
        if (const auto *P2I = llvm::dyn_cast<llvm::PtrToIntInst>(OffsetVal)) {
          BasePtr = P2I->getOperand(0)->stripPointerCasts();
        }
        std::vector<const llvm::StoreInst *> UsedStores;
        if (std::optional<std::string> Text =
                extractDecodedString(&I, OffsetVal, BasePtr, Len,
                                     &UsedStores)) {
          if (ConsumedStores != nullptr) {
            for (const llvm::StoreInst *Store : UsedStores) {
              ConsumedStores->insert(Store);
            }
          }
          consumeStringBufferStores(&I, OffsetVal, BasePtr, Len);
          return makeStmt(RequireStatement{
              makeExpr(LiteralExpr{"false", ""}),
              {makeExpr(LiteralExpr{solidityStringLiteral(*Text), ""})}});
        }
        if (const auto *Sub =
                llvm::dyn_cast<llvm::BinaryOperator>(Call->getArgOperand(2));
            Sub != nullptr && Sub->getOpcode() == llvm::Instruction::Sub &&
            Sub->getOperand(1) == OffsetVal) {
          const auto *Add =
              llvm::dyn_cast<llvm::BinaryOperator>(Sub->getOperand(0));
          const llvm::Value *StoreBase = nullptr;
          if (Add != nullptr &&
              Add->getOpcode() == llvm::Instruction::Add) {
            const llvm::ConstantInt *EndOffCI = nullptr;
            if (const auto *CI =
                    llvm::dyn_cast<llvm::ConstantInt>(Add->getOperand(0))) {
              EndOffCI = CI;
              StoreBase = Add->getOperand(1);
            } else if (const auto *CI =
                           llvm::dyn_cast<llvm::ConstantInt>(
                               Add->getOperand(1))) {
              EndOffCI = CI;
              StoreBase = Add->getOperand(0);
            }
            if (EndOffCI == nullptr ||
                EndOffCI->getValue() !=
                    68 + ((Len + 31) / 32) * 32) {
              StoreBase = nullptr;
            }
          }
          if (StoreBase != nullptr) {
            const llvm::Value *StoreBasePtr = nullptr;
            if (const auto *P2I =
                    llvm::dyn_cast<llvm::PtrToIntInst>(StoreBase)) {
              StoreBasePtr = P2I->getOperand(0)->stripPointerCasts();
            }
            const llvm::StoreInst *Hdr32Store = nullptr;
            const llvm::StoreInst *HdrLenStore = nullptr;
            std::optional<llvm::APInt> Hdr32 =
                findStoredConstInt(&I, StoreBase, StoreBasePtr, 4,
                                   &Hdr32Store);
            std::optional<llvm::APInt> HdrLen =
                findStoredConstInt(&I, StoreBase, StoreBasePtr, 36,
                                   &HdrLenStore);
            if (Hdr32 && *Hdr32 == 32 && HdrLen && *HdrLen == Len) {
              std::vector<const llvm::StoreInst *> UsedStores;
              if (std::optional<std::string> Text =
                      extractDecodedString(&I, StoreBase, StoreBasePtr, Len,
                                           &UsedStores)) {
                if (ConsumedStores != nullptr) {
                  if (Hdr32Store != nullptr) {
                    ConsumedStores->insert(Hdr32Store);
                  }
                  if (HdrLenStore != nullptr) {
                    ConsumedStores->insert(HdrLenStore);
                  }
                  for (const llvm::StoreInst *Store : UsedStores) {
                    ConsumedStores->insert(Store);
                  }
                }
                consumeStringBufferStores(&I, StoreBase, StoreBasePtr, Len);
                return makeStmt(RequireStatement{
                    makeExpr(LiteralExpr{"false", ""}),
                    {makeExpr(LiteralExpr{
                        solidityStringLiteral(*Text), ""})}});
              }
            }
          }
        }
      }
    }

    const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
    if (Call != nullptr && Call->arg_size() >= 3) {
      const llvm::Value *OffsetVal = Call->getArgOperand(1);
      const llvm::Value *BasePtr = nullptr;
      if (const auto *P2I = llvm::dyn_cast<llvm::PtrToIntInst>(OffsetVal)) {
        BasePtr = P2I->getOperand(0)->stripPointerCasts();
      }
      const auto *Sub =
          llvm::dyn_cast<llvm::BinaryOperator>(Call->getArgOperand(2));
      const auto *HelperCall =
          (Sub != nullptr && Sub->getOpcode() == llvm::Instruction::Sub &&
           Sub->getOperand(1) == OffsetVal)
              ? llvm::dyn_cast<llvm::CallBase>(Sub->getOperand(0))
              : nullptr;
      bool InterveningSideEffect = false;
      if (HelperCall != nullptr &&
          HelperCall->getParent() == Call->getParent()) {
        for (const llvm::Instruction *Cur = HelperCall->getNextNode();
             Cur != nullptr && Cur != Call; Cur = Cur->getNextNode()) {
          if (llvm::isa<llvm::StoreInst>(Cur) ||
              llvm::isa<llvm::CallBase>(Cur)) {
            InterveningSideEffect = true;
            break;
          }
        }
      }
      if (HelperCall != nullptr && !InterveningSideEffect &&
          HelperCall->getParent() == Call->getParent()) {
        llvm::Function *Callee = HelperCall->getCalledFunction();
        if (Callee != nullptr && !Callee->isDeclaration() &&
            (Callee->hasLocalLinkage() ||
             Callee->getName().starts_with("private_")) &&
            Callee->size() == 1) {
          const llvm::Argument *ArgBase = nullptr;
          for (unsigned Idx = 0;
               Idx < HelperCall->arg_size() && Idx < Callee->arg_size();
               ++Idx) {
            const llvm::Value *ArgVal = HelperCall->getArgOperand(Idx);
            if (!ArgVal->getType()->isIntegerTy(256)) {
              continue;
            }
            bool Matched = false;
            if (const auto *Add =
                    llvm::dyn_cast<llvm::BinaryOperator>(ArgVal);
                Add != nullptr && Add->getOpcode() == llvm::Instruction::Add) {
              for (unsigned K = 0; K < 2; ++K) {
                if (Add->getOperand(K) == OffsetVal) {
                  if (const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(
                          Add->getOperand(1 - K));
                      CI != nullptr && CI->getValue() == 4) {
                    Matched = true;
                  }
                }
              }
            } else if (const auto *P2I =
                           llvm::dyn_cast<llvm::PtrToIntInst>(ArgVal)) {
              Matched = matchMemStoreOffset(P2I->getOperand(0), OffsetVal,
                                            BasePtr, 4);
            }
            if (Matched) {
              ArgBase = Callee->getArg(Idx);
              break;
            }
          }
          if (ArgBase != nullptr) {
            auto analyzeCallee = [&]() -> std::optional<Statement> {
              std::map<std::uint64_t, const llvm::Value *> Stores;
              const llvm::CallBase *SubCall = nullptr;
              auto matchAddConstant =
                  [](const llvm::Value *Value, const llvm::Value *Base,
                     std::uint64_t Expected) -> bool {
                const auto *Add =
                    llvm::dyn_cast<llvm::BinaryOperator>(Value);
                if (Add == nullptr ||
                    Add->getOpcode() != llvm::Instruction::Add) {
                  return false;
                }
                for (unsigned K = 0; K < 2; ++K) {
                  if (Add->getOperand(K) != Base) {
                    continue;
                  }
                  const auto *CI =
                      llvm::dyn_cast<llvm::ConstantInt>(Add->getOperand(1 - K));
                  return CI != nullptr && CI->getValue() == Expected;
                }
                return false;
              };
              for (const llvm::Instruction &Inst : Callee->getEntryBlock()) {
                if (const auto *CB = llvm::dyn_cast<llvm::CallBase>(&Inst)) {
                  const llvm::Function *Called = CB->getCalledFunction();
                  if (Called != nullptr &&
                      Called->getName() == "evm_shl") {
                    continue;
                  }
                  // One nested single-block helper may perform the length
                  // store at ArgBase + 32 and return ArgBase + 64.
                  if (SubCall != nullptr || Called == nullptr ||
                      Called->isDeclaration() ||
                      !(Called->hasLocalLinkage() ||
                        Called->getName().starts_with("private_")) ||
                      Called->size() != 1 ||
                      !CB->getType()->isIntegerTy(256)) {
                    return std::nullopt;
                  }
                  const llvm::BasicBlock &SubBlock = Called->getEntryBlock();
                  const llvm::StoreInst *SubStore = nullptr;
                  bool SubValid = true;
                  for (const llvm::Instruction &SubInst : SubBlock) {
                    if (llvm::isa<llvm::CallBase>(&SubInst)) {
                      SubValid = false;
                      break;
                    }
                    if (const auto *Store =
                            llvm::dyn_cast<llvm::StoreInst>(&SubInst)) {
                      if (SubStore != nullptr) {
                        SubValid = false;
                        break;
                      }
                      SubStore = Store;
                    }
                  }
                  if (!SubValid || SubStore == nullptr ||
                      !SubStore->getValueOperand()->getType()->isIntegerTy(
                          256)) {
                    return std::nullopt;
                  }
                  const llvm::Value *SubPtr =
                      SubStore->getPointerOperand()->stripPointerCasts();
                  const auto *SubITP =
                      llvm::dyn_cast<llvm::IntToPtrInst>(SubPtr);
                  const auto *DstParam =
                      SubITP != nullptr
                          ? llvm::dyn_cast<llvm::Argument>(
                                SubITP->getOperand(0))
                          : nullptr;
                  const auto *LenParam = llvm::dyn_cast<llvm::Argument>(
                      SubStore->getValueOperand());
                  if (DstParam == nullptr || LenParam == nullptr ||
                      DstParam->getParent() != Called ||
                      LenParam->getParent() != Called ||
                      DstParam->getArgNo() >= CB->arg_size() ||
                      DstParam->getArgNo() >= Called->arg_size() ||
                      LenParam->getArgNo() >= CB->arg_size() ||
                      LenParam->getArgNo() >= Called->arg_size()) {
                    return std::nullopt;
                  }
                  if (!matchAddConstant(
                          CB->getArgOperand(DstParam->getArgNo()), ArgBase,
                          32)) {
                    return std::nullopt;
                  }
                  const auto *LenCI = llvm::dyn_cast<llvm::ConstantInt>(
                      CB->getArgOperand(LenParam->getArgNo()));
                  if (LenCI == nullptr ||
                      LenCI->getValue().getActiveBits() > 64) {
                    return std::nullopt;
                  }
                  const std::uint64_t SubLen =
                      LenCI->getValue().getZExtValue();
                  if (SubLen < 1 || SubLen > 256) {
                    return std::nullopt;
                  }
                  const auto *SubRet = llvm::dyn_cast<llvm::ReturnInst>(
                      SubBlock.getTerminator());
                  if (SubRet == nullptr ||
                      !matchAddConstant(SubRet->getReturnValue(), DstParam,
                                        32)) {
                    return std::nullopt;
                  }
                  SubCall = CB;
                  Stores[32] = LenCI;
                  continue;
                }
                const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&Inst);
                if (Store == nullptr) {
                  continue;
                }
                if (!Store->getValueOperand()->getType()->isIntegerTy(256)) {
                  return std::nullopt;
                }
                const llvm::Value *Ptr =
                    Store->getPointerOperand()->stripPointerCasts();
                std::uint64_t ConstOff = 0;
                bool Matched = false;
                if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(Ptr)) {
                  const llvm::Value *Addr = ITP->getOperand(0);
                  auto matchBase = [&](const llvm::Value *Base,
                                       std::uint64_t BaseOff) -> bool {
                    if (Addr == Base) {
                      ConstOff = BaseOff;
                      return true;
                    }
                    const auto *Add =
                        llvm::dyn_cast<llvm::BinaryOperator>(Addr);
                    if (Add == nullptr ||
                        Add->getOpcode() != llvm::Instruction::Add) {
                      return false;
                    }
                    for (unsigned K = 0; K < 2; ++K) {
                      if (Add->getOperand(K) != Base) {
                        continue;
                      }
                      const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(
                          Add->getOperand(1 - K));
                      if (CI == nullptr ||
                          CI->getValue().getActiveBits() > 64) {
                        return false;
                      }
                      const std::uint64_t Delta =
                          CI->getValue().getZExtValue();
                      if (BaseOff != 0 &&
                          Delta > ~std::uint64_t{0} - BaseOff) {
                        return false;
                      }
                      ConstOff = BaseOff + Delta;
                      return true;
                    }
                    return false;
                  };
                  if (matchBase(ArgBase, 0) ||
                      (SubCall != nullptr && matchBase(SubCall, 64))) {
                    Matched = true;
                  }
                }
                if (!Matched) {
                  return std::nullopt;
                }
                Stores[ConstOff] = Store->getValueOperand();
              }
              auto It0 = Stores.find(0);
              auto ItLen = Stores.find(32);
              if (It0 == Stores.end() || ItLen == Stores.end()) {
                return std::nullopt;
              }
              const auto *Hdr =
                  llvm::dyn_cast<llvm::ConstantInt>(It0->second);
              const auto *LenVal =
                  llvm::dyn_cast<llvm::ConstantInt>(ItLen->second);
              if (Hdr == nullptr || LenVal == nullptr ||
                  !(Hdr->getValue() == 32)) {
                return std::nullopt;
              }
              if (LenVal->getValue().getActiveBits() > 64) {
                return std::nullopt;
              }
              const std::uint64_t Len = LenVal->getValue().getZExtValue();
              if (Len < 1 || Len > 256) {
                return std::nullopt;
              }
              const auto *Ret = llvm::dyn_cast<llvm::ReturnInst>(
                  Callee->getEntryBlock().getTerminator());
              if (Ret == nullptr) {
                return std::nullopt;
              }
              const auto *RetAdd =
                  llvm::dyn_cast_or_null<llvm::BinaryOperator>(
                      Ret->getReturnValue());
              if (RetAdd == nullptr ||
                  RetAdd->getOpcode() != llvm::Instruction::Add) {
                return std::nullopt;
              }
              const std::uint64_t Padded =
                  ((Len + 31) / 32) * 32;
              auto matchReturnBase =
                  [&](const llvm::Value *Base,
                      std::uint64_t ExpectedOff) -> bool {
                for (unsigned K = 0; K < 2; ++K) {
                  if (RetAdd->getOperand(K) != Base) {
                    continue;
                  }
                  const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(
                      RetAdd->getOperand(1 - K));
                  if (CI != nullptr &&
                      CI->getValue() == ExpectedOff) {
                    return true;
                  }
                }
                return false;
              };
              const bool RetMatched =
                  matchReturnBase(ArgBase, 64 + Padded) ||
                  (SubCall != nullptr &&
                   matchReturnBase(SubCall, Padded));
              if (!RetMatched) {
                return std::nullopt;
              }
              const unsigned NumWords =
                  static_cast<unsigned>((Len + 31) / 32);
              std::vector<llvm::APInt> Words;
              Words.reserve(NumWords);
              for (unsigned W = 0; W < NumWords; ++W) {
                const std::uint64_t Off =
                    64 + static_cast<std::uint64_t>(W) * 32;
                auto It = Stores.find(Off);
                if (It == Stores.end()) {
                  return std::nullopt;
                }
                std::optional<llvm::APInt> Word =
                    extractConstWord256(It->second);
                if (!Word) {
                  return std::nullopt;
                }
                Words.push_back(std::move(*Word));
              }
              std::optional<std::string> Text =
                  decodeAsciiErrorString(Words, Len);
              if (!Text) {
                return std::nullopt;
              }
              consumeStringBufferStores(HelperCall, OffsetVal, BasePtr, Len);
              return makeStmt(RequireStatement{
                  makeExpr(LiteralExpr{"false", ""}),
                  {makeExpr(LiteralExpr{solidityStringLiteral(*Text), ""})}});
            };
            if (std::optional<Statement> Recovered = analyzeCallee()) {
              return std::move(*Recovered);
            }
          }
        }
      }
    }
  }

  if (Kind == "custom_error_candidate") {
    if (std::optional<KnownCustomErrorSpec> Spec = lookupKnownCustomError(I)) {
      const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
      if (Call != nullptr && Call->arg_size() >= 3) {
        const llvm::Value *OffsetVal = Call->getArgOperand(1);
        const llvm::Value *BasePtr = nullptr;
        if (const auto *P2I = llvm::dyn_cast<llvm::PtrToIntInst>(OffsetVal)) {
          BasePtr = P2I->getOperand(0)->stripPointerCasts();
        }
        auto getConstOffsetFrom =
            [&](const llvm::Value *V,
                const llvm::Value *Base) -> std::optional<std::uint64_t> {
          std::uint64_t Total = 0;
          for (unsigned Depth = 0; Depth < 8; ++Depth) {
            if (V == Base) {
              return Total;
            }
            const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V);
            if (BO == nullptr || BO->getOpcode() != llvm::Instruction::Add) {
              return std::nullopt;
            }
            const llvm::Value *Next = BO->getOperand(0);
            const auto *CI =
                llvm::dyn_cast<llvm::ConstantInt>(BO->getOperand(1));
            if (CI == nullptr) {
              Next = BO->getOperand(1);
              CI = llvm::dyn_cast<llvm::ConstantInt>(BO->getOperand(0));
            }
            if (CI == nullptr || CI->getValue().getActiveBits() > 64) {
              return std::nullopt;
            }
            Total += CI->getValue().getZExtValue();
            V = Next;
          }
          return std::nullopt;
        };
        auto matchStoreOffset = [&](const llvm::Value *Ptr,
                                    std::uint64_t ByteOff) -> bool {
          Ptr = Ptr->stripPointerCasts();
          if (const auto *GEP = llvm::dyn_cast<llvm::GetElementPtrInst>(Ptr);
              GEP != nullptr && BasePtr != nullptr &&
              GEP->getPointerOperand()->stripPointerCasts() == BasePtr &&
              GEP->getNumIndices() == 1 &&
              GEP->getSourceElementType()->isIntegerTy(8)) {
            if (const auto *CI =
                    llvm::dyn_cast<llvm::ConstantInt>(GEP->getOperand(1));
                CI != nullptr && CI->getValue() == ByteOff) {
              return true;
            }
          }
          if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(Ptr)) {
            if (std::optional<std::uint64_t> Off =
                    getConstOffsetFrom(ITP->getOperand(0), OffsetVal);
                Off.has_value() && *Off == ByteOff) {
              return true;
            }
          }
          if (ByteOff == 0 && BasePtr != nullptr && Ptr == BasePtr) {
            return true;
          }
          return false;
        };
        auto toWord = [](ExprPtr E) -> ExprPtr {
          E = wordCastAddressExpr(std::move(E));
          if (isBoolValuedExpr(E)) {
            E = makeExpr(ConditionalExpr{
                std::move(E), makeExpr(LiteralExpr{"1", ""}),
                makeExpr(LiteralExpr{"0", ""})});
          }
          return E;
        };

        std::optional<ExprPtr> OffsetExpr;
        bool OffsetComputed = false;
        auto GetOffsetExpr = [&]() -> std::optional<ExprPtr> {
          if (!OffsetComputed) {
            OffsetComputed = true;
            ExprPtr Off =
                wordOperandExpr(valueExpr(*OffsetVal), *OffsetVal);
            if (!containsUnresolvedValue(Off) &&
                !containsBareDynamicValue(Off)) {
              OffsetExpr = std::move(Off);
            }
          }
          return OffsetExpr;
        };
        bool AllRendered = true;
        std::vector<const llvm::StoreInst *> UsedStores;
        std::vector<ExprPtr> Args;
        Args.reserve(Spec->Params.size());
        for (std::size_t W = 0; W < Spec->Params.size(); ++W) {
          const std::uint64_t ByteOff = 4 + 32 * W;
          bool FoundStore = false;
          bool StoreUnresolved = false;
          const llvm::StoreInst *FoundStoreInst = nullptr;
          ExprPtr Arg;
          unsigned Steps = 0;
          for (const llvm::Instruction *Prev = I.getPrevNode();
               Prev != nullptr && Steps < 48;
               Prev = Prev->getPrevNode(), ++Steps) {
            const auto *Store = llvm::dyn_cast<llvm::StoreInst>(Prev);
            if (Store == nullptr ||
                !matchStoreOffset(Store->getPointerOperand(), ByteOff)) {
              continue;
            }
            FoundStore = true;
            FoundStoreInst = Store;
            Arg = valueExpr(*Store->getValueOperand());
            if (containsUnresolvedValue(Arg) ||
                containsBareDynamicValue(Arg)) {
              StoreUnresolved = true;
            }
            break;
          }
          if (StoreUnresolved) {
            AllRendered = false;
            break;
          }
          if (!FoundStore) {
            std::optional<ExprPtr> Offset = GetOffsetExpr();
            if (!Offset) {
              AllRendered = false;
              break;
            }
            Arg = makeEvmMloadExpr(*Offset, ByteOff);
          }
          llvm::StringRef Type(Spec->Params[W].Type);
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
          } else {
            Arg = toWord(std::move(Arg));
            if (Type == "bytes32" || Type == "uint8") {
              Arg = makeExpr(CallExpr{
                  makeExpr(IdentifierExpr{"uint256"}), {std::move(Arg)}, {}});
            }
            Arg = makeExpr(CallExpr{
                makeExpr(IdentifierExpr{Type.str()}), {std::move(Arg)}, {}});
          }
          Args.push_back(std::move(Arg));
          if (FoundStore && FoundStoreInst != nullptr) {
            UsedStores.push_back(FoundStoreInst);
          }
        }
        if (AllRendered) {
          // The selector word at offset 0 is also part of the consumed custom
          // error payload even though the high-level form only reads args.
          unsigned Steps = 0;
          for (const llvm::Instruction *Prev = I.getPrevNode();
               Prev != nullptr && Steps < 48;
               Prev = Prev->getPrevNode(), ++Steps) {
            const auto *Store = llvm::dyn_cast<llvm::StoreInst>(Prev);
            if (Store == nullptr ||
                !matchStoreOffset(Store->getPointerOperand(), 0)) {
              continue;
            }
            UsedStores.push_back(Store);
            break;
          }
          if (ConsumedStores != nullptr) {
            for (const llvm::StoreInst *Store : UsedStores) {
              ConsumedStores->insert(Store);
            }
          }
          return makeStmt(RevertStatement{
              makeExpr(IdentifierExpr{Spec->Name}), std::move(Args), ""});
        }
      }
    }
  }

  std::string Comment = Kind.str();

  if (std::optional<std::string> Code =
          getStringMetadata(I, "notdec.solidity_revert.panic_code")) {
    Comment += ", panic=" + *Code;
  }
  if (std::optional<std::string> Selector =
          getStringMetadata(I, "notdec.solidity_revert.selector")) {
    Comment += ", selector=0x" + *Selector;
  }
  if (std::optional<std::string> Count = getStringMetadata(
          I, "notdec.solidity_revert.custom_error_arg_count")) {
    Comment += ", args=" + *Count;
  }
  if (std::optional<std::string> Length =
          getStringMetadata(I, "notdec.solidity_revert.error_string_length")) {
    Comment += ", string_length=" + *Length;
  }

  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I)) {
    if (std::optional<Statement> Escape =
            formatEvmRevertEscape(*Call, Kind == "empty")) {
      return std::move(*Escape);
    }
  }

  return makeStmt(RevertStatement{nullptr, {}, std::move(Comment)});
}

} // namespace notdec::backend::solidity::detail
