#include "BodyBuilderInternal.h"
#include "notdec-backends/Structuring/CFGKATVerifier.h"
#include "notdec-backends/Structuring/IndicatorFallback.h"
#include "notdec-backends/Structuring/SAILRStructurer.h"

#include <llvm/ADT/DenseMap.h>
#include <functional>
#include <optional>

namespace notdec::backend::solidity::detail {

namespace cfgkat = structuring::cfgkat;

namespace {

bool isExternalCallNeedingProtection(const llvm::CallBase &Call) {
  if (Call.getType()->isVoidTy()) {
    return false;
  }
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr) {
    return false;
  }
  llvm::StringRef Name = Callee->getName();
  return Name == "evm_call" || Name == "evm_callcode" ||
         Name == "evm_delegatecall" || Name == "evm_staticcall" ||
         Name == "evm_create" || Name == "evm_create2";
}

bool isEvmRevertCall(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  return Callee != nullptr && Callee->getName() == "evm_revert";
}

bool isDroppedStoreSoleUser(const llvm::CallBase &Call) {
  if (Call.use_empty()) {
    return false;
  }
  const llvm::Instruction *UseInst = finalUseThroughSingleUseCasts(Call);
  if (UseInst == nullptr) {
    return false;
  }
  const auto *Store = llvm::dyn_cast<llvm::StoreInst>(UseInst);
  if (Store == nullptr) {
    return false;
  }
  return demotedSlotName(Store->getPointerOperand()) == nullptr &&
         demotedStructSlotNames(Store->getPointerOperand()) == nullptr;
}

bool externalCallHasInterveningSideEffect(const llvm::Instruction &Inst,
                                          const llvm::Instruction &UseInst) {
  if (UseInst.getParent() != Inst.getParent()) {
    return true;
  }
  if (&Inst == &UseInst || !Inst.comesBefore(&UseInst)) {
    return true;
  }
  for (const llvm::Instruction *Cur = Inst.getNextNode();
       Cur != nullptr && Cur != &UseInst; Cur = Cur->getNextNode()) {
    if (llvm::isa<llvm::StoreInst>(Cur)) {
      return true;
    }
    const auto *Call = llvm::dyn_cast<llvm::CallBase>(Cur);
    if (Call == nullptr) {
      continue;
    }
    if (isSideEffectingEvmIntrinsic(*Call) ||
        isStateReadIntrinsic(*Call) ||
        isStorageMutatingInstruction(*Cur) ||
        isRenderedHelperCall(*Call)) {
      return true;
    }
  }
  return false;
}

// A side-effecting call can stay folded into an expression only while the
// whole chain of users from the call to the final rendered consumer is linear:
// one single-use instruction after another, in the defining block, with no
// side effect in between, and ending in a real consumer (a terminator, a
// demoted-slot assignment or an explicitly emitted call statement).  A shared
// condition (e.g. one comparison reused by two branches) would otherwise
// re-expand the call expression and execute it more than once.  Be
// conservative: any other consumer (notably evm_return/evm_revert/evm_log*
// which may drop its payload) forces materialization so the call still executes
// exactly once at its definition point.
bool isExternalCallInlineSafe(const llvm::CallBase &Call,
                              const MaterializedValueMap &Materialized) {
  if (Call.use_empty()) {
    return true;
  }
  if (Materialized.count(&Call) != 0) {
    return true;
  }
  auto IsDroppedConsumer = [](const llvm::CallBase &Consumer) {
    const llvm::Function *Callee = Consumer.getCalledFunction();
    if (Callee != nullptr) {
      llvm::StringRef Name = Callee->getName();
      if (Name == "evm_return" || Name == "evm_revert" ||
          Name == "evm_log0" || Name == "evm_log1" ||
          Name == "evm_log2" || Name == "evm_log3" ||
          Name == "evm_log4") {
        return true;
      }
    }
    return getStringMetadata(Consumer, "notdec.solidity.revert").has_value() ||
           getStringMetadata(Consumer, "notdec.solidity.event").has_value();
  };
  const llvm::Instruction *Current = &Call;
  llvm::SmallPtrSet<const llvm::Instruction *, 8> Visited;
  while (true) {
    if (!Visited.insert(Current).second) {
      return false;
    }
    if (Current != &Call && Materialized.count(Current) != 0) {
      return true;
    }
    if (!Current->hasOneUse()) {
      return false;
    }
    const llvm::User *User = *Current->user_begin();
    const auto *UserInst = llvm::dyn_cast<llvm::Instruction>(User);
    if (UserInst == nullptr) {
      return false;
    }
    if (UserInst->getParent() != Call.getParent()) {
      return false;
    }
    if (!Current->comesBefore(UserInst)) {
      return false;
    }
    if (externalCallHasInterveningSideEffect(*Current, *UserInst)) {
      return false;
    }
    if (const auto *Store = llvm::dyn_cast<llvm::StoreInst>(UserInst)) {
      return demotedSlotName(Store->getPointerOperand()) != nullptr ||
             demotedStructSlotNames(Store->getPointerOperand()) != nullptr;
    }
    if (UserInst->isTerminator()) {
      return llvm::isa<llvm::BranchInst>(UserInst) ||
             llvm::isa<llvm::ReturnInst>(UserInst);
    }
    if (const auto *UserCall = llvm::dyn_cast<llvm::CallBase>(UserInst)) {
      if (IsDroppedConsumer(*UserCall)) {
        return false;
      }
      if (UserInst->getType()->isVoidTy()) {
        const llvm::Function *Callee = UserCall->getCalledFunction();
        const llvm::StringRef Name =
            Callee == nullptr ? llvm::StringRef() : Callee->getName();
        if (Name == "evm_sstore" || Name == "evm.storage.store") {
          return true;
        }
        return isRenderedHelperCall(*UserCall);
      }
      // A non-void call consumer is only safe to inline through when the
      // backend renders it as a real helper call; otherwise materialize
      // conservatively.
      if (!isRenderedHelperCall(*UserCall)) {
        return false;
      }
      Current = UserInst;
      continue;
    }
    if (UserInst->getType()->isVoidTy()) {
      return false;
    }
    if (llvm::isa<llvm::CastInst>(UserInst) ||
        llvm::isa<llvm::FreezeInst>(UserInst) ||
        llvm::isa<llvm::BinaryOperator>(UserInst) ||
        llvm::isa<llvm::ICmpInst>(UserInst) ||
        llvm::isa<llvm::SelectInst>(UserInst)) {
      Current = UserInst;
      continue;
    }
    return false;
  }
}

bool rangeHasStorageMutationAfter(const llvm::Instruction &Start) {
  for (const llvm::Instruction *Cur = Start.getNextNode(); Cur != nullptr;
       Cur = Cur->getNextNode()) {
    if (isStorageMutatingInstruction(*Cur)) {
      return true;
    }
  }
  return false;
}

bool blockHasStorageMutationBefore(const llvm::BasicBlock &BB,
                                   const llvm::Instruction &Stop) {
  for (const llvm::Instruction &I : BB) {
    if (&I == &Stop) {
      break;
    }
    if (isStorageMutatingInstruction(I)) {
      return true;
    }
  }
  return false;
}

bool rangeHasStorageMutation(const llvm::Instruction &Begin,
                             const llvm::Instruction &End) {
  for (const llvm::Instruction *Cur = Begin.getNextNode();
       Cur != nullptr && Cur != &End; Cur = Cur->getNextNode()) {
    if (isStorageMutatingInstruction(*Cur)) {
      return true;
    }
  }
  return false;
}

bool crossBlockStorageHazard(
    const llvm::CallBase &Call, const llvm::Instruction &User,
    const llvm::DenseMap<const llvm::BasicBlock *, bool>
        &BlockHasStorageMutation,
    bool AfterDefMutation) {
  const llvm::BasicBlock *DefBB = Call.getParent();
  const llvm::BasicBlock *UserBB = User.getParent();
  auto BlockMutates = [&](const llvm::BasicBlock *BB) {
    auto It = BlockHasStorageMutation.find(BB);
    return It != BlockHasStorageMutation.end() && It->second;
  };
  const bool UserBlockMutatesBefore =
      blockHasStorageMutationBefore(*UserBB, User);
  const bool UserBlockMutatesAfter =
      isStorageMutatingInstruction(User) ||
      rangeHasStorageMutationAfter(User);
  llvm::SmallVector<std::pair<const llvm::BasicBlock *, bool>, 16> Worklist;
  llvm::SmallPtrSet<const llvm::BasicBlock *, 16> VisitedNoMutation;
  llvm::SmallPtrSet<const llvm::BasicBlock *, 16> VisitedMutation;
  auto Enqueue = [&](const llvm::BasicBlock *BB, bool HasMutation) {
    if (HasMutation) {
      if (!VisitedMutation.insert(BB).second) {
        return;
      }
    } else {
      if (!VisitedNoMutation.insert(BB).second) {
        return;
      }
    }
    Worklist.emplace_back(BB, HasMutation);
  };
  const llvm::Instruction *DefTerm = DefBB->getTerminator();
  if (DefTerm != nullptr) {
    for (unsigned I = 0; I < DefTerm->getNumSuccessors(); ++I) {
      Enqueue(DefTerm->getSuccessor(I), AfterDefMutation);
    }
  }
  while (!Worklist.empty()) {
    auto [BB, SawMutation] = Worklist.pop_back_val();
    if (BB == UserBB) {
      if (SawMutation || UserBlockMutatesBefore) {
        return true;
      }
      // Do not stop at UserBB: the use itself or instructions after it in the
      // same block may mutate storage, and a loop back to UserBB would then
      // re-read the mutated slot on the next iteration.
      const bool NextMutation = SawMutation || UserBlockMutatesAfter;
      const llvm::Instruction *Term = BB->getTerminator();
      if (Term != nullptr) {
        for (unsigned I = 0; I < Term->getNumSuccessors(); ++I) {
          Enqueue(Term->getSuccessor(I), NextMutation);
        }
      }
      continue;
    }
    const bool NextHasMutation = SawMutation || BlockMutates(BB);
    const llvm::Instruction *Term = BB->getTerminator();
    if (Term == nullptr) {
      continue;
    }
    for (unsigned I = 0; I < Term->getNumSuccessors(); ++I) {
      Enqueue(Term->getSuccessor(I), NextHasMutation);
    }
  }
  return false;
}

bool storageReadHasHazard(
    const llvm::CallBase &Call, const MaterializedValueMap &Materialized,
    const llvm::DenseMap<const llvm::BasicBlock *, bool>
        &BlockHasStorageMutation) {
  const bool AfterDefMutation = rangeHasStorageMutationAfter(Call);
  auto HasHazardAtSink = [&](const llvm::Instruction &Sink) {
    if (Sink.getParent() == Call.getParent() && Call.comesBefore(&Sink)) {
      return rangeHasStorageMutation(Call, Sink);
    }
    return crossBlockStorageHazard(Call, Sink, BlockHasStorageMutation,
                                   AfterDefMutation);
  };
  // The storage read may be folded through a chain of side-effect-free
  // expression instructions (cast/freeze/binop/icmp/select) before reaching a
  // real evaluation sink.  Walk that chain (bounded) so a mutation between the
  // read and the final consumer is still detected; materialized nodes and all
  // non-expression users are real sinks.
  llvm::SmallPtrSet<const llvm::Instruction *, 32> Visited;
  llvm::SmallVector<const llvm::Instruction *, 16> Worklist;
  Visited.insert(&Call);
  Worklist.push_back(&Call);
  while (!Worklist.empty()) {
    const llvm::Instruction *Current = Worklist.pop_back_val();
    for (const llvm::User *User : Current->users()) {
      const auto *UserInst = llvm::dyn_cast<llvm::Instruction>(User);
      if (UserInst == nullptr) {
        return true;
      }
      if (!Visited.insert(UserInst).second) {
        continue;
      }
      if (Visited.size() > 64) {
        return true;
      }
      if (Materialized.count(UserInst) != 0) {
        if (HasHazardAtSink(*UserInst)) {
          return true;
        }
        continue;
      }
      if (llvm::isa<llvm::CastInst>(UserInst) ||
          llvm::isa<llvm::FreezeInst>(UserInst) ||
          llvm::isa<llvm::BinaryOperator>(UserInst) ||
          llvm::isa<llvm::ICmpInst>(UserInst) ||
          llvm::isa<llvm::GetElementPtrInst>(UserInst) ||
          llvm::isa<llvm::LoadInst>(UserInst) ||
          llvm::isa<llvm::SelectInst>(UserInst)) {
        Worklist.push_back(UserInst);
        continue;
      }
      if (HasHazardAtSink(*UserInst)) {
        return true;
      }
    }
  }
  return false;
}

bool isConcreteStoreToSlot(const llvm::Instruction &I,
                           const llvm::AllocaInst &Slot) {
  const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&I);
  return Store != nullptr && Store->getPointerOperand() == &Slot &&
         !llvm::isa<llvm::UndefValue, llvm::PoisonValue>(
             Store->getValueOperand());
}

bool demotedLoadHasWriteHazard(
    const llvm::LoadInst &Load, const llvm::AllocaInst &Slot,
    const MaterializedValueMap &MaterializedValues,
    const llvm::SmallPtrSetImpl<const llvm::BasicBlock *> &SlotWriteBlocks) {
  auto BlockHasStoreBefore = [&](const llvm::BasicBlock &BB,
                                 const llvm::Instruction &Sink) {
    for (const llvm::Instruction &Cur : BB) {
      if (&Cur == &Sink) {
        break;
      }
      if (isConcreteStoreToSlot(Cur, Slot)) {
        return true;
      }
    }
    return false;
  };
  auto BlockHasStoreAfter = [&](const llvm::Instruction &At) {
    bool Seen = false;
    for (const llvm::Instruction &Cur : *At.getParent()) {
      if (&Cur == &At) {
        Seen = true;
        continue;
      }
      if (Seen && isConcreteStoreToSlot(Cur, Slot)) {
        return true;
      }
    }
    return false;
  };
  const bool AfterLoadStore = BlockHasStoreAfter(Load);
  auto HasHazardAtSink = [&](const llvm::Instruction &Sink) {
    if (&Sink == &Load) {
      return false;
    }
    if (Sink.getParent() == Load.getParent()) {
      if (!Load.comesBefore(&Sink)) {
        return false;
      }
      for (const llvm::Instruction &Cur : *Load.getParent()) {
        if (Load.comesBefore(&Cur) && Cur.comesBefore(&Sink) &&
            isConcreteStoreToSlot(Cur, Slot)) {
          return true;
        }
      }
      return false;
    }
    const llvm::BasicBlock *LoadBB = Load.getParent();
    const llvm::BasicBlock *SinkBB = Sink.getParent();
    const bool SinkBlockStoresBefore = BlockHasStoreBefore(*SinkBB, Sink);
    const bool SinkBlockStoresAtOrAfter =
        isConcreteStoreToSlot(Sink, Slot) || BlockHasStoreAfter(Sink);
    llvm::SmallVector<std::pair<const llvm::BasicBlock *, bool>, 16>
        Worklist;
    llvm::SmallPtrSet<const llvm::BasicBlock *, 16> VisitedNoStore;
    llvm::SmallPtrSet<const llvm::BasicBlock *, 16> VisitedStore;
    // Re-entering the load's block re-executes the load, so the incoming
    // back-edge does not carry the previous dynamic value to the sink.
    VisitedNoStore.insert(LoadBB);
    VisitedStore.insert(LoadBB);
    auto Enqueue = [&](const llvm::BasicBlock *BB, bool HasStore) {
      if (HasStore) {
        if (!VisitedStore.insert(BB).second) {
          return;
        }
      } else {
        if (!VisitedNoStore.insert(BB).second) {
          return;
        }
      }
      Worklist.emplace_back(BB, HasStore);
    };
    const llvm::Instruction *LoadTerm = LoadBB->getTerminator();
    if (LoadTerm != nullptr) {
      for (unsigned I = 0; I < LoadTerm->getNumSuccessors(); ++I) {
        Enqueue(LoadTerm->getSuccessor(I), AfterLoadStore);
      }
    }
    while (!Worklist.empty()) {
      auto [BB, SawStore] = Worklist.pop_back_val();
      if (BB == SinkBB) {
        if (SawStore || SinkBlockStoresBefore) {
          return true;
        }
        const bool NextStore = SawStore || SinkBlockStoresAtOrAfter;
        const llvm::Instruction *Term = BB->getTerminator();
        if (Term != nullptr) {
          for (unsigned I = 0; I < Term->getNumSuccessors(); ++I) {
            Enqueue(Term->getSuccessor(I), NextStore);
          }
        }
        continue;
      }
      const bool NextStore = SawStore || SlotWriteBlocks.count(BB) != 0;
      const llvm::Instruction *Term = BB->getTerminator();
      if (Term == nullptr) {
        continue;
      }
      for (unsigned I = 0; I < Term->getNumSuccessors(); ++I) {
        Enqueue(Term->getSuccessor(I), NextStore);
      }
    }
    return false;
  };
  llvm::SmallPtrSet<const llvm::Instruction *, 32> Visited;
  llvm::SmallVector<const llvm::Instruction *, 16> Worklist;
  Visited.insert(&Load);
  Worklist.push_back(&Load);
  while (!Worklist.empty()) {
    const llvm::Instruction *Current = Worklist.pop_back_val();
    for (const llvm::User *User : Current->users()) {
      const auto *UserInst = llvm::dyn_cast<llvm::Instruction>(User);
      if (UserInst == nullptr) {
        return true;
      }
      if (!Visited.insert(UserInst).second) {
        continue;
      }
      if (Visited.size() > 64) {
        return true;
      }
      if (MaterializedValues.count(UserInst) != 0) {
        if (HasHazardAtSink(*UserInst)) {
          return true;
        }
        continue;
      }
      if (llvm::isa<llvm::CastInst>(UserInst) ||
          llvm::isa<llvm::FreezeInst>(UserInst) ||
          llvm::isa<llvm::BinaryOperator>(UserInst) ||
          llvm::isa<llvm::ICmpInst>(UserInst) ||
          llvm::isa<llvm::GetElementPtrInst>(UserInst) ||
          llvm::isa<llvm::LoadInst>(UserInst) ||
          llvm::isa<llvm::ExtractValueInst>(UserInst) ||
          llvm::isa<llvm::SelectInst>(UserInst)) {
        Worklist.push_back(UserInst);
        continue;
      }
      if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(UserInst)) {
        if (Call->getCalledFunction() != nullptr &&
            !isStorageMutatingInstruction(*Call) &&
            !isSideEffectingEvmIntrinsic(*Call) &&
            !isRenderedHelperCall(*Call)) {
          Worklist.push_back(UserInst);
          continue;
        }
      }
      if (HasHazardAtSink(*UserInst)) {
        return true;
      }
    }
  }
  return false;
}

} // namespace

namespace {

// Which memory bases have a low-level consumer that actually reads the EVM
// linear memory content.  Stores to unescaped bases are dead under the
// recovered high-level semantics and are not emitted as raw mstore/mstore8.
struct EscapedMemoryInfo {
  llvm::SmallPtrSet<const llvm::Value *, 32> EscapedBases;
  llvm::SmallPtrSet<const llvm::Value *, 32> EscapedRawBases;
  llvm::SmallPtrSet<const llvm::Value *, 32> LowLevelEscapedBases;
  llvm::SmallPtrSet<const llvm::Value *, 32> LowLevelEscapedRawBases;
  bool RawMemoryEscaped = false;
  bool LowLevelRawMemoryEscapeUnknownBase = false;
};


// Base identity of a memory region when collectMemoryBaseRoots finds no
// tracked root (calloc/helper/argument).  Strip casts and constant offsets so
// inttoptr(%fmp + 68), %fmp and inttoptr(%fmp) all map to %fmp, while a load
// from the 0x40 slot remains its own base instead of collapsing every
// buffer-relative store onto the free-memory pointer slot.
const llvm::Value *memoryRegionBaseKey(const llvm::Value *V,
                                       unsigned Depth = 0) {
  if (V == nullptr || Depth > 16) {
    return nullptr;
  }
  V = V->stripPointerCasts();
  if (const auto *CE = llvm::dyn_cast<llvm::ConstantExpr>(V)) {
    if (CE->getOpcode() == llvm::Instruction::IntToPtr ||
        CE->getOpcode() == llvm::Instruction::PtrToInt ||
        CE->getOpcode() == llvm::Instruction::BitCast) {
      return memoryRegionBaseKey(CE->getOperand(0), Depth + 1);
    }
    if (CE->getOpcode() == llvm::Instruction::GetElementPtr) {
      return memoryRegionBaseKey(CE->getOperand(0), Depth + 1);
    }
    return V;
  }
  if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(V)) {
    return memoryRegionBaseKey(ITP->getOperand(0), Depth + 1);
  }
  if (const auto *PTI = llvm::dyn_cast<llvm::PtrToIntInst>(V)) {
    return memoryRegionBaseKey(PTI->getOperand(0), Depth + 1);
  }
  if (const auto *GEP = llvm::dyn_cast<llvm::GetElementPtrInst>(V)) {
    return memoryRegionBaseKey(GEP->getPointerOperand(), Depth + 1);
  }
  if (const auto *Cast = llvm::dyn_cast<llvm::CastInst>(V)) {
    return memoryRegionBaseKey(Cast->getOperand(0), Depth + 1);
  }
  if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    if (BO->getOpcode() == llvm::Instruction::Add ||
        BO->getOpcode() == llvm::Instruction::Or) {
      for (unsigned I = 0; I < 2; ++I) {
        if (llvm::isa<llvm::ConstantInt>(BO->getOperand(I)) ||
            llvm::isa<llvm::UndefValue, llvm::PoisonValue>(
                BO->getOperand(I))) {
          return memoryRegionBaseKey(BO->getOperand(1 - I), Depth + 1);
        }
      }
    }
    return nullptr;
  }
  // Canonicalize constant integer addresses and null so a store through
  // `inttoptr(0)`/`ptr null` and a consumer passing integer constant 0 share
  // one base key.
  if (llvm::isa<llvm::ConstantPointerNull>(V)) {
    return llvm::ConstantInt::get(
        llvm::Type::getIntNTy(V->getContext(), 256), 0);
  }
  if (const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(V)) {
    if (CI->getBitWidth() <= 256) {
      return llvm::ConstantInt::get(
          llvm::Type::getIntNTy(CI->getContext(), 256),
          CI->getValue().zextOrTrunc(256));
    }
  }
  return V;
}


bool isHighLevelRevertStatement(const Statement &Stmt) {
  if (std::holds_alternative<RequireStatement>(Stmt.Node)) {
    return true;
  }
  if (const auto *Revert = std::get_if<RevertStatement>(&Stmt.Node)) {
    return Revert->Error != nullptr;
  }
  return false;
}


bool valueMayBeMemoryAddress(const llvm::Value *V, unsigned Depth = 0) {
  if (V == nullptr || Depth > 16) {
    return false;
  }
  if (V->getType()->isPointerTy()) {
    return true;
  }
  V = V->stripPointerCasts();
  if (const auto *CE = llvm::dyn_cast<llvm::ConstantExpr>(V)) {
    return CE->getOpcode() == llvm::Instruction::IntToPtr ||
           CE->getOpcode() == llvm::Instruction::PtrToInt ||
           CE->getOpcode() == llvm::Instruction::GetElementPtr ||
           CE->getOpcode() == llvm::Instruction::BitCast;
  }
  if (llvm::isa<llvm::IntToPtrInst, llvm::PtrToIntInst,
                llvm::GetElementPtrInst>(V)) {
    return true;
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V)) {
    if (isHostAllocationPointer(Call) ||
        (isRenderedHelperCall(*Call) && !Call->getType()->isVoidTy())) {
      return true;
    }
    return false;
  }
  if (llvm::isa<llvm::Argument>(V)) {
    return llvm::cast<llvm::Argument>(V)->getArgNo() >= 4;
  }
  if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    return valueMayBeMemoryAddress(BO->getOperand(0), Depth + 1) ||
           valueMayBeMemoryAddress(BO->getOperand(1), Depth + 1);
  }
  if (const auto *Cast = llvm::dyn_cast<llvm::CastInst>(V)) {
    return valueMayBeMemoryAddress(Cast->getOperand(0), Depth + 1);
  }
  return false;
}


EscapedMemoryInfo computeEscapedMemoryInfo(
    const llvm::Function &F,
    const llvm::SmallPtrSetImpl<const llvm::CallBase *> &HighLevelReturns,
    const llvm::SmallPtrSetImpl<const llvm::CallBase *> &HighLevelReverts) {
  EscapedMemoryInfo Info;
  auto MarkRoots = [&](const llvm::Value *V, bool RawIfEmpty,
                       bool LowLevelConsumer) {
    llvm::SmallPtrSet<const llvm::Value *, 8> Roots;
    collectMemoryBaseRoots(V, Roots);
    if (Roots.empty()) {
      if (RawIfEmpty) {
        Info.RawMemoryEscaped = true;
        const llvm::Value *BaseKey = memoryRegionBaseKey(V);
        if (BaseKey != nullptr) {
          Info.EscapedRawBases.insert(BaseKey);
          if (LowLevelConsumer) {
            Info.LowLevelEscapedRawBases.insert(BaseKey);
          }
        } else if (LowLevelConsumer) {
          Info.LowLevelRawMemoryEscapeUnknownBase = true;
        }
      }
      return;
    }
    for (const llvm::Value *Root : Roots) {
      Info.EscapedBases.insert(Root);
      if (LowLevelConsumer) {
        Info.LowLevelEscapedBases.insert(Root);
      }
    }
  };

  for (const llvm::BasicBlock &BB : F) {
    for (const llvm::Instruction &I : BB) {
      if (const auto *Ret = llvm::dyn_cast<llvm::ReturnInst>(&I)) {
        if (const llvm::Value *RV = Ret->getReturnValue()) {
          MarkRoots(RV, /*RawIfEmpty=*/false, /*LowLevelConsumer=*/false);
        }
        continue;
      }
      if (const auto *Load = llvm::dyn_cast<llvm::LoadInst>(&I)) {
        if (isLowLevelMemoryLoad(*Load)) {
          MarkRoots(Load->getPointerOperand(), /*RawIfEmpty=*/true,
                    /*LowLevelConsumer=*/true);
        }
        continue;
      }
      const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
      if (Call == nullptr) {
        continue;
      }
      const llvm::Function *Callee = Call->getCalledFunction();
      if (Callee == nullptr) {
        continue;
      }
      llvm::StringRef Name = Callee->getName();
      if (isRenderedHelperCall(*Call)) {
        unsigned RuntimeCount = 4;
        if (currentContext().Helpers != nullptr) {
          auto It = currentContext().Helpers->find(Callee);
          if (It != currentContext().Helpers->end()) {
            RuntimeCount = It->second.RuntimeArgCount;
          }
        }
        for (unsigned A = RuntimeCount; A < Call->arg_size(); ++A) {
          const llvm::Value *Arg = Call->getArgOperand(A);
          const bool RawIfEmpty =
              valueMayBeMemoryAddress(Arg) ||
              Arg->getType()->isPointerTy();
          MarkRoots(Arg, RawIfEmpty, /*LowLevelConsumer=*/false);
        }
        continue;
      }
      auto MarkWord = [&](unsigned ArgIndex, bool RawIfEmpty,
                          bool LowLevelConsumer) {
        if (ArgIndex < Call->arg_size()) {
          MarkRoots(Call->getArgOperand(ArgIndex), RawIfEmpty,
                    LowLevelConsumer);
        }
      };
      auto NonZeroLength = [&](unsigned LengthArg) {
        std::optional<llvm::APInt> Len =
            constantIntValue(Call->getArgOperand(LengthArg));
        return !(Len.has_value() && Len->isZero());
      };
      if (Name == "evm_call" || Name == "evm_callcode") {
        if (Call->arg_size() == 10) {
          MarkWord(6, /*RawIfEmpty=*/true, /*LowLevelConsumer=*/true);
          MarkWord(8, /*RawIfEmpty=*/true, /*LowLevelConsumer=*/true);
        }
      } else if (Name == "evm_delegatecall" || Name == "evm_staticcall") {
        if (Call->arg_size() == 9) {
          MarkWord(5, /*RawIfEmpty=*/true, /*LowLevelConsumer=*/true);
          MarkWord(7, /*RawIfEmpty=*/true, /*LowLevelConsumer=*/true);
        }
      } else if (Name == "evm_create") {
        if (Call->arg_size() >= 5) {
          MarkWord(3, /*RawIfEmpty=*/true, /*LowLevelConsumer=*/true);
        }
      } else if (Name == "evm_create2") {
        if (Call->arg_size() >= 6) {
          MarkWord(3, /*RawIfEmpty=*/true, /*LowLevelConsumer=*/true);
        }
      } else if (Name == "evm_sha3") {
        if (Call->arg_size() == 3) {
          MarkWord(1, /*RawIfEmpty=*/true, /*LowLevelConsumer=*/true);
        }
      } else if (Name == "evm_mcopy") {
        if (Call->arg_size() == 4) {
          MarkWord(1, /*RawIfEmpty=*/true, /*LowLevelConsumer=*/true);
          MarkWord(2, /*RawIfEmpty=*/true, /*LowLevelConsumer=*/true);
        }
      } else if (Name == "evm_return") {
        if (!HighLevelReturns.count(Call) && Call->arg_size() >= 3 &&
            NonZeroLength(2)) {
          MarkWord(1, /*RawIfEmpty=*/true, /*LowLevelConsumer=*/true);
        }
      } else if (Name == "evm_revert") {
        if (!HighLevelReverts.count(Call) && Call->arg_size() >= 3 &&
            NonZeroLength(2)) {
          MarkWord(1, /*RawIfEmpty=*/true, /*LowLevelConsumer=*/true);
        }
      } else if (Name.starts_with("evm_log") && Name.size() == 8) {
        if (Call->arg_size() >= 3 && NonZeroLength(2)) {
          MarkWord(1, /*RawIfEmpty=*/true, /*LowLevelConsumer=*/false);
        }
      }
    }
  }
  return Info;
}


bool storeBaseIsEscaped(const llvm::Value *Ptr,
                        const EscapedMemoryInfo &Info) {
  llvm::SmallPtrSet<const llvm::Value *, 8> Roots;
  collectMemoryBaseRoots(Ptr, Roots);
  if (Roots.empty()) {
    return Info.RawMemoryEscaped;
  }
  for (const llvm::Value *Root : Roots) {
    if (Info.EscapedBases.count(Root)) {
      return true;
    }
    if (const auto *Arg = llvm::dyn_cast<llvm::Argument>(Root);
        Arg != nullptr && Arg->getArgNo() >= 4) {
      return true;
    }
    if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(Root);
        Call != nullptr && !isHostAllocationPointer(Call)) {
      return true;
    }
  }
  return false;
}


// Shared-buffer guard for stores also consumed by a high-level formatter: a
// consumed store must still be materialized when one of the low-level memory
// consumers in the same function reads the same base/region.
bool storeSharesLowLevelConsumer(const llvm::Value *Ptr,
                                 const EscapedMemoryInfo &Info) {
  llvm::SmallPtrSet<const llvm::Value *, 8> Roots;
  collectMemoryBaseRoots(Ptr, Roots);
  if (!Roots.empty()) {
    for (const llvm::Value *Root : Roots) {
      if (Info.LowLevelEscapedBases.count(Root)) {
        return true;
      }
    }
    return false;
  }
  const llvm::Value *BaseKey = memoryRegionBaseKey(Ptr);
  if (BaseKey != nullptr) {
    return Info.LowLevelEscapedRawBases.count(BaseKey) != 0 ||
           Info.LowLevelRawMemoryEscapeUnknownBase;
  }
  return Info.LowLevelRawMemoryEscapeUnknownBase;
}

// Narrow hoisted local declarations into an enclosing `if` branch when every
// occurrence of the variable lies inside that branch and the branch itself is
// not nested in a loop.  The legacy Solidity codegen allocates stack slots for
// every local in scope, so an extra allocation local (mem_N) can push an
// already-tight function over the 16-slot DUP/SWAP limit; narrowing
// branch-only temporaries/phis keeps the added local affordable without
// changing semantics.
struct BranchScopeNarrowing {
  struct PathEntry {
    const Block *Owner;
    std::size_t Index;
    int LoopDepth = 0;
    bool operator==(const PathEntry &Other) const {
      return Owner == Other.Owner;
    }
  };
  struct LocalDecl {
    const Block *Owner;
    std::size_t Index;
    VariableDeclaration Var;
    ExprPtr Init;
    std::vector<PathEntry> Path;
    bool Single;
  };
  std::map<std::string, std::vector<std::vector<PathEntry>>> Occurrences;
  std::map<std::string, std::vector<LocalDecl>> Decls;
  std::set<std::string> UnsupportedDecls;
  std::set<const Block *> MovableBlocks;
  std::map<const Block *, int> MovableBlockEnclosingLoopDepth;
};

void collectExprOccurrences(const ExprPtr &Expr,
                            std::vector<BranchScopeNarrowing::PathEntry> &Path,
                            BranchScopeNarrowing &State) {
  if (Expr == nullptr) {
    return;
  }
  auto Visit = [&](const ExprPtr &Child) {
    collectExprOccurrences(Child, Path, State);
  };
  std::visit(
      [&](const auto &Node) {
        using T = std::decay_t<decltype(Node)>;
        if constexpr (std::is_same_v<T, IdentifierExpr>) {
          State.Occurrences[Node.Name].push_back(Path);
        } else if constexpr (std::is_same_v<T, MemberAccessExpr>) {
          Visit(Node.Base);
        } else if constexpr (std::is_same_v<T, IndexAccessExpr>) {
          Visit(Node.Base);
          Visit(Node.Index);
        } else if constexpr (std::is_same_v<T, IndexRangeAccessExpr>) {
          Visit(Node.Base);
          Visit(Node.Start);
          Visit(Node.End);
        } else if constexpr (std::is_same_v<T, FunctionCallOptionsExpr>) {
          Visit(Node.Callee);
          for (const NamedArgument &Arg : Node.Options) {
            Visit(Arg.Value);
          }
        } else if constexpr (std::is_same_v<T, UnaryExpr>) {
          Visit(Node.Operand);
        } else if constexpr (std::is_same_v<T, BinaryExpr>) {
          Visit(Node.Left);
          Visit(Node.Right);
        } else if constexpr (std::is_same_v<T, ConditionalExpr>) {
          Visit(Node.Condition);
          Visit(Node.TrueValue);
          Visit(Node.FalseValue);
        } else if constexpr (std::is_same_v<T, AssignmentExpr>) {
          Visit(Node.Left);
          Visit(Node.Right);
        } else if constexpr (std::is_same_v<T, CallExpr>) {
          Visit(Node.Callee);
          for (const ExprPtr &Arg : Node.Arguments) {
            Visit(Arg);
          }
          for (const NamedArgument &Arg : Node.NamedArguments) {
            Visit(Arg.Value);
          }
        } else if constexpr (std::is_same_v<T, TupleExpr> ||
                             std::is_same_v<T, InlineArrayExpr>) {
          for (const ExprPtr &Element : Node.Elements) {
            Visit(Element);
          }
        }
      },
      Expr->Node);
}

void collectStmtOccurrences(const Statement &Stmt,
                            std::vector<BranchScopeNarrowing::PathEntry> &Path,
                            int LoopDepth,
                            BranchScopeNarrowing &State);

void collectBlockOccurrences(const BlockPtr &Body,
                             std::vector<BranchScopeNarrowing::PathEntry> &Path,
                             int LoopDepth,
                             BranchScopeNarrowing &State) {
  if (Body == nullptr) {
    return;
  }
  for (std::size_t I = 0; I < Body->Statements.size(); ++I) {
    Path.push_back({Body.get(), I, LoopDepth});
    const Statement &Stmt = Body->Statements[I];
    collectStmtOccurrences(Stmt, Path, LoopDepth, State);
    Path.pop_back();
  }
}

void collectStmtOccurrences(const Statement &Stmt,
                            std::vector<BranchScopeNarrowing::PathEntry> &Path,
                            int LoopDepth,
                            BranchScopeNarrowing &State) {
  auto CollectDetachedLoopClause = [&](const Statement &Clause,
                                       int ClauseLoopDepth) {
    if (const auto *Decl =
            std::get_if<VariableDeclarationStatement>(&Clause.Node)) {
      for (const auto &Var : Decl->Variables) {
        if (Var.has_value() && !Var->Name.empty()) {
          State.UnsupportedDecls.insert(Var->Name);
        }
      }
      collectExprOccurrences(Decl->InitialValue, Path, State);
      return;
    }
    collectStmtOccurrences(Clause, Path, ClauseLoopDepth, State);
  };
  std::visit(
      [&](const auto &Node) {
        using T = std::decay_t<decltype(Node)>;
        if constexpr (std::is_same_v<T, ReturnStatement> ||
                      std::is_same_v<T, ExpressionStatement>) {
          collectExprOccurrences(Node.Value, Path, State);
        } else if constexpr (std::is_same_v<T, VariableDeclarationStatement>) {
          if (!Path.empty()) {
            const bool Single =
                Node.Variables.size() == 1 && Node.Variables[0].has_value() &&
                !Node.Variables[0]->Name.empty();
            for (const auto &Var : Node.Variables) {
              if (!Var.has_value() || Var->Name.empty()) {
                continue;
              }
              State.Decls[Var->Name].push_back(
                  {Path.back().Owner, Path.back().Index, *Var,
                   Node.InitialValue, Path, Single});
              if (!Single) {
                State.UnsupportedDecls.insert(Var->Name);
              }
            }
          }
          collectExprOccurrences(Node.InitialValue, Path, State);
        } else if constexpr (std::is_same_v<T, RevertStatement>) {
          collectExprOccurrences(Node.Error, Path, State);
          for (const ExprPtr &Arg : Node.Arguments) {
            collectExprOccurrences(Arg, Path, State);
          }
        } else if constexpr (std::is_same_v<T, RequireStatement>) {
          collectExprOccurrences(Node.Condition, Path, State);
          for (const ExprPtr &Arg : Node.Arguments) {
            collectExprOccurrences(Arg, Path, State);
          }
        } else if constexpr (std::is_same_v<T, EmitStatement>) {
          collectExprOccurrences(Node.Event, Path, State);
          for (const ExprPtr &Arg : Node.Arguments) {
            collectExprOccurrences(Arg, Path, State);
          }
        } else if constexpr (std::is_same_v<T, IfStatement>) {
          collectExprOccurrences(Node.Condition, Path, State);
          if (Node.Then != nullptr) {
            State.MovableBlocks.insert(Node.Then.get());
            State.MovableBlockEnclosingLoopDepth[Node.Then.get()] = LoopDepth;
            collectBlockOccurrences(Node.Then, Path, LoopDepth, State);
          }
          if (Node.Else != nullptr) {
            State.MovableBlocks.insert(Node.Else.get());
            State.MovableBlockEnclosingLoopDepth[Node.Else.get()] = LoopDepth;
            collectBlockOccurrences(Node.Else, Path, LoopDepth, State);
          }
        } else if constexpr (std::is_same_v<T, ForStatement>) {
          if (Node.Init != nullptr) {
            CollectDetachedLoopClause(*Node.Init, LoopDepth);
          }
          collectExprOccurrences(Node.Condition, Path, State);
          collectExprOccurrences(Node.Loop, Path, State);
          if (Node.Body != nullptr) {
            if (const auto *BlockStmt =
                    std::get_if<BlockStatement>(&Node.Body->Node)) {
              collectBlockOccurrences(BlockStmt->Body, Path, LoopDepth + 1,
                                      State);
            } else {
              CollectDetachedLoopClause(*Node.Body, LoopDepth + 1);
            }
          }
        } else if constexpr (std::is_same_v<T, WhileStatement>) {
          collectExprOccurrences(Node.Condition, Path, State);
          collectBlockOccurrences(Node.Body, Path, LoopDepth + 1, State);
        } else if constexpr (std::is_same_v<T, DoWhileStatement>) {
          if (Node.Body != nullptr) {
            if (const auto *BlockStmt =
                    std::get_if<BlockStatement>(&Node.Body->Node)) {
              collectBlockOccurrences(BlockStmt->Body, Path, LoopDepth + 1,
                                      State);
            } else {
              CollectDetachedLoopClause(*Node.Body, LoopDepth + 1);
            }
          }
          collectExprOccurrences(Node.Condition, Path, State);
        } else if constexpr (std::is_same_v<T, TryStatement>) {
          collectExprOccurrences(Node.ExternalCall, Path, State);
          collectBlockOccurrences(Node.Body, Path, LoopDepth, State);
          for (const TryCatchClause &Clause : Node.Catches) {
            collectBlockOccurrences(Clause.Body, Path, LoopDepth, State);
          }
        } else if constexpr (std::is_same_v<T, UncheckedBlockStatement> ||
                             std::is_same_v<T, BlockStatement>) {
          collectBlockOccurrences(Node.Body, Path, LoopDepth, State);
        }
      },
      Stmt.Node);
}

bool stmtContainsName(const Statement &Stmt, const std::string &Name) {
  BranchScopeNarrowing Temp;
  std::vector<BranchScopeNarrowing::PathEntry> Path;
  collectStmtOccurrences(Stmt, Path, 0, Temp);
  return Temp.Occurrences.find(Name) != Temp.Occurrences.end();
}

void narrowBranchLocalScopes(Block &Body,
                             const std::vector<std::string> &HoistedNames) {
  BranchScopeNarrowing State;
  std::vector<BranchScopeNarrowing::PathEntry> Path;
  for (std::size_t I = 0; I < Body.Statements.size(); ++I) {
    Path.push_back({&Body, I, 0});
    const Statement &Stmt = Body.Statements[I];
    collectStmtOccurrences(Stmt, Path, 0, State);
    Path.pop_back();
  }

  std::map<std::string, const Block *> MoveTargets;
  for (const std::string &Name : HoistedNames) {
    auto It = State.Occurrences.find(Name);
    if (It == State.Occurrences.end() || It->second.empty()) {
      continue;
    }
    const auto &Paths = It->second;
    std::size_t Lcp = Paths.front().size();
    for (const auto &OccurrencePath : Paths) {
      std::size_t I = 0;
      while (I < Lcp && I < OccurrencePath.size() &&
             OccurrencePath[I] == Paths.front()[I]) {
        ++I;
      }
      Lcp = I;
    }
    if (Lcp <= 1) {
      continue;
    }
    const Block *Target = nullptr;
    for (std::size_t I = Lcp; I > 1; --I) {
      const Block *Candidate = Paths.front()[I - 1].Owner;
      if (State.MovableBlocks.count(Candidate) == 0) {
        continue;
      }
      auto DepthIt = State.MovableBlockEnclosingLoopDepth.find(Candidate);
      if (DepthIt != State.MovableBlockEnclosingLoopDepth.end() &&
          DepthIt->second == 0) {
        Target = Candidate;
        break;
      }
    }
    if (Target != nullptr && Target != &Body) {
      MoveTargets.emplace(Name, Target);
    }
  }
  if (MoveTargets.empty()) {
    return;
  }

  std::vector<std::tuple<Block *, Statement *, Statement>> PendingMoves;
  std::vector<Statement> NewRoot;
  NewRoot.reserve(Body.Statements.size());
  for (Statement &Stmt : Body.Statements) {
    bool Moved = false;
    if (const auto *Decl =
            std::get_if<VariableDeclarationStatement>(&Stmt.Node);
        Decl != nullptr && Decl->InitialValue == nullptr &&
        Decl->Variables.size() == 1 && Decl->Variables[0].has_value()) {
      auto It = MoveTargets.find(Decl->Variables[0]->Name);
      if (It != MoveTargets.end()) {
        Block *Target = const_cast<Block *>(It->second);
        Statement *Anchor = nullptr;
        for (Statement &Candidate : Target->Statements) {
          if (stmtContainsName(Candidate, Decl->Variables[0]->Name)) {
            Anchor = &Candidate;
            break;
          }
        }
        PendingMoves.emplace_back(
            Target, Anchor != nullptr ? Anchor : Target->Statements.data(),
            Stmt);
        Moved = true;
      }
    }
    if (!Moved) {
      NewRoot.push_back(std::move(Stmt));
    }
  }
  Body.Statements = std::move(NewRoot);
  std::map<Block *, std::vector<std::pair<Statement *, Statement>>> ByTarget;
  for (auto &Move : PendingMoves) {
    ByTarget[std::get<0>(Move)].emplace_back(std::get<1>(Move),
                                             std::move(std::get<2>(Move)));
  }
  for (auto &Entry : ByTarget) {
    Block *Target = Entry.first;
    std::map<Statement *, std::vector<Statement>> Before;
    for (auto &Move : Entry.second) {
      Before[Move.first].push_back(std::move(Move.second));
    }
    std::vector<Statement> NewTarget;
    NewTarget.reserve(Target->Statements.size() + Entry.second.size());
    for (Statement &Candidate : Target->Statements) {
      auto It = Before.find(&Candidate);
      if (It != Before.end()) {
        for (Statement &Decl : It->second) {
          NewTarget.push_back(std::move(Decl));
        }
      }
      NewTarget.push_back(std::move(Candidate));
    }
    Target->Statements = std::move(NewTarget);
  }
}

template <typename Fn>
void forEachChildBlock(Statement &Stmt, Fn &Visit) {
  std::visit(
      [&](auto &Node) {
        using T = std::decay_t<decltype(Node)>;
        if constexpr (std::is_same_v<T, IfStatement>) {
          if (Node.Then != nullptr) Visit(*Node.Then);
          if (Node.Else != nullptr) Visit(*Node.Else);
        } else if constexpr (std::is_same_v<T, WhileStatement>) {
          if (Node.Body != nullptr) Visit(*Node.Body);
        } else if constexpr (std::is_same_v<T, DoWhileStatement> ||
                             std::is_same_v<T, ForStatement>) {
          if (Node.Body != nullptr) {
            if (auto *B = std::get_if<BlockStatement>(&Node.Body->Node);
                B != nullptr && B->Body != nullptr) {
              Visit(*B->Body);
            }
          }
        } else if constexpr (std::is_same_v<T, TryStatement>) {
          if (Node.Body != nullptr) Visit(*Node.Body);
          for (TryCatchClause &Clause : Node.Catches) {
            if (Clause.Body != nullptr) Visit(*Clause.Body);
          }
        } else if constexpr (std::is_same_v<T, UncheckedBlockStatement> ||
                             std::is_same_v<T, BlockStatement>) {
          if (Node.Body != nullptr) Visit(*Node.Body);
        }
      },
      Stmt.Node);
}

void scanRootBlock(Block &Body, BranchScopeNarrowing &State) {
  std::vector<BranchScopeNarrowing::PathEntry> Path;
  for (std::size_t I = 0; I < Body.Statements.size(); ++I) {
    Path.push_back({&Body, I, 0});
    collectStmtOccurrences(Body.Statements[I], Path, 0, State);
    Path.pop_back();
  }
}

void eraseStatements(Block &Body, const std::set<Statement *> &Removals) {
  Body.Statements.erase(
      std::remove_if(Body.Statements.begin(), Body.Statements.end(),
                     [&](Statement &S) { return Removals.count(&S) != 0; }),
      Body.Statements.end());
  for (Statement &Stmt : Body.Statements) {
    auto Visit = [&](Block &Child) { eraseStatements(Child, Removals); };
    forEachChildBlock(Stmt, Visit);
  }
}

void hoistEscapingBlockDecls(Block &Body) {
  BranchScopeNarrowing State;
  scanRootBlock(Body, State);
  std::set<Statement *> Removals;
  std::map<Block *, std::vector<VariableDeclaration>> Inserts;
  auto InScope = [](const std::vector<BranchScopeNarrowing::PathEntry> &Ref,
                    const BranchScopeNarrowing::LocalDecl &D) {
    for (const auto &E : Ref) {
      if (E.Owner == D.Owner) {
        return E.Index > D.Index;
      }
    }
    return false;
  };
  for (auto &[Name, Decls] : State.Decls) {
    if (Decls.empty() || State.UnsupportedDecls.count(Name) != 0) {
      continue;
    }
    bool UniformDeclType = true;
    for (const auto &D : Decls) {
      if (D.Var.Type.Syntax != nullptr || D.Var.DataLocation == "storage" ||
          D.Var.Type.Name != Decls.front().Var.Type.Name ||
          D.Var.DataLocation != Decls.front().Var.DataLocation) {
        UniformDeclType = false;
        break;
      }
    }
    if (!UniformDeclType) {
      continue;
    }
    bool CrossesLoopBackEdge = false;
    bool Hoist = Decls.size() > 1;
    if (!Hoist) {
      auto It = State.Occurrences.find(Name);
      if (It == State.Occurrences.end()) {
        continue;
      }
      for (const auto &Ref : It->second) {
        if (!InScope(Ref, Decls.front())) {
          Hoist = true;
          break;
        }
      }
    }
    if (!Hoist) {
      continue;
    }
    std::vector<BranchScopeNarrowing::PathEntry> Common;
    for (const auto &E : Decls.front().Path) {
      Common.push_back(E);
    }
    auto Shrink = [&](const std::vector<BranchScopeNarrowing::PathEntry> &P) {
      std::size_t N = 0;
      while (N < Common.size() && N < P.size() &&
             Common[N].Owner == P[N].Owner) {
        ++N;
      }
      Common.resize(N);
    };
    for (std::size_t I = 1; I < Decls.size(); ++I) {
      Shrink(Decls[I].Path);
    }
    if (auto It = State.Occurrences.find(Name);
        It != State.Occurrences.end()) {
      for (const auto &Ref : It->second) {
        if (!InScope(Ref, Decls.front()) && !Ref.empty() &&
            Ref.back().LoopDepth > 0) {
          CrossesLoopBackEdge = true;
        }
        Shrink(Ref);
      }
    }
    if (CrossesLoopBackEdge ||
        (!Common.empty() && Common.back().LoopDepth > 0)) {
      while (!Common.empty() && Common.back().LoopDepth > 0) {
        Common.pop_back();
      }
    }
    Block *Target =
        Common.empty() ? &Body : const_cast<Block *>(Common.back().Owner);
    auto &Vars = Inserts[Target];
    for (const auto &D : Decls) {
      Statement &S =
          const_cast<Block *>(D.Owner)->Statements[D.Index];
      if (D.Init != nullptr) {
        S = makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
            makeExpr(IdentifierExpr{Name}), "=", D.Init})});
      } else {
        Removals.insert(&S);
      }
      bool Already = false;
      for (const auto &V : Vars) {
        Already |= V.Name == Name;
      }
      if (!Already) {
        VariableDeclaration V = D.Var;
        V.Name = Name;
        Vars.push_back(std::move(V));
      }
    }
  }
  if (Removals.empty() && Inserts.empty()) {
    return;
  }
  if (!Removals.empty()) {
    eraseStatements(Body, Removals);
  }
  for (auto &[Target, Vars] : Inserts) {
    std::size_t Pos = 0;
    while (Pos < Target->Statements.size() &&
           std::holds_alternative<CommentStatement>(
               Target->Statements[Pos].Node)) {
      ++Pos;
    }
    for (auto &V : Vars) {
      Target->Statements.insert(
          Target->Statements.begin() + Pos++,
          makeStmt(VariableDeclarationStatement{{std::move(V)}, nullptr}));
    }
  }
}

void removeDeadLocalDecls(Block &Body) {
  BranchScopeNarrowing State;
  scanRootBlock(Body, State);
  std::set<Statement *> Removals;
  for (auto &[Name, Decls] : State.Decls) {
    if (State.Occurrences.count(Name) != 0) {
      continue;
    }
    for (const auto &D : Decls) {
      if (D.Single && D.Init == nullptr) {
        Removals.insert(&const_cast<Block *>(D.Owner)->Statements[D.Index]);
      }
    }
  }
  if (!Removals.empty()) {
    eraseStatements(Body, Removals);
  }
}

bool statementUnconditionallyTerminates(const Statement &Stmt);

bool blockUnconditionallyTerminates(const BlockPtr &B) {
  if (B == nullptr) {
    return false;
  }
  for (auto It = B->Statements.rbegin(); It != B->Statements.rend(); ++It) {
    if (!std::holds_alternative<CommentStatement>(It->Node)) {
      return statementUnconditionallyTerminates(*It);
    }
  }
  return false;
}

bool statementUnconditionallyTerminates(const Statement &Stmt) {
  return std::visit(
      [&](const auto &Node) -> bool {
        using T = std::decay_t<decltype(Node)>;
        if constexpr (std::is_same_v<T, ReturnStatement> ||
                      std::is_same_v<T, RevertStatement>) {
          return true;
        } else if constexpr (std::is_same_v<T, RequireStatement>) {
          if (Node.Condition == nullptr) {
            return false;
          }
          const auto *Literal =
              std::get_if<LiteralExpr>(&Node.Condition->Node);
          return Literal != nullptr && Literal->Text == "false";
        } else if constexpr (std::is_same_v<T, ExpressionStatement>) {
          if (Node.Value == nullptr) {
            return false;
          }
          const auto *Call = std::get_if<CallExpr>(&Node.Value->Node);
          if (Call == nullptr || Call->Callee == nullptr) {
            return false;
          }
          const auto *Callee = std::get_if<IdentifierExpr>(&Call->Callee->Node);
          return Callee != nullptr &&
                 (Callee->Name == "__evm_return" ||
                  Callee->Name == "__evm_revert");
        } else if constexpr (std::is_same_v<T, BlockStatement> ||
                             std::is_same_v<T, UncheckedBlockStatement>) {
          return blockUnconditionallyTerminates(Node.Body);
        } else if constexpr (std::is_same_v<T, IfStatement>) {
          return Node.Then != nullptr && Node.Else != nullptr &&
                 blockUnconditionallyTerminates(Node.Then) &&
                 blockUnconditionallyTerminates(Node.Else);
        } else {
          return false;
        }
      },
      Stmt.Node);
}

void flattenTerminalIfElse(Block &Body) {
  std::set<std::string> Declared;
  auto RecordDirectDecls = [&](const Block &B) {
    for (const Statement &S : B.Statements) {
      if (const auto *Decl =
              std::get_if<VariableDeclarationStatement>(&S.Node)) {
        for (const auto &Var : Decl->Variables) {
          if (Var.has_value() && !Var->Name.empty()) {
            Declared.insert(Var->Name);
          }
        }
      }
    }
  };
  RecordDirectDecls(Body);
  std::vector<Statement> Out;
  Out.reserve(Body.Statements.size());
  for (Statement &Stmt : Body.Statements) {
    auto Visit = [&](Block &Child) { flattenTerminalIfElse(Child); };
    forEachChildBlock(Stmt, Visit);
    if (auto *If = std::get_if<IfStatement>(&Stmt.Node);
        If != nullptr && If->Then != nullptr && If->Else != nullptr &&
        !If->Else->Statements.empty() &&
        blockUnconditionallyTerminates(If->Then)) {
      bool Collides = false;
      for (const Statement &ES : If->Else->Statements) {
        if (const auto *Decl =
                std::get_if<VariableDeclarationStatement>(&ES.Node)) {
          for (const auto &Var : Decl->Variables) {
            if (Var.has_value() && !Var->Name.empty() &&
                Declared.count(Var->Name) != 0) {
              Collides = true;
            }
          }
        }
      }
      if (!Collides) {
        BlockPtr ElseBody = If->Else;
        If->Else = nullptr;
        Out.push_back(std::move(Stmt));
        for (Statement &ES : ElseBody->Statements) {
          if (const auto *Decl =
                  std::get_if<VariableDeclarationStatement>(&ES.Node)) {
            for (const auto &Var : Decl->Variables) {
              if (Var.has_value() && !Var->Name.empty()) {
                Declared.insert(Var->Name);
              }
            }
          }
          Out.push_back(std::move(ES));
        }
        continue;
      }
    }
    Out.push_back(std::move(Stmt));
  }
  Body.Statements = std::move(Out);
}

void tightenBlock(Block &Body) {
  for (Statement &Stmt : Body.Statements) {
    auto Visit = [&](Block &Child) { tightenBlock(Child); };
    forEachChildBlock(Stmt, Visit);
  }
  while (true) {
    BranchScopeNarrowing State;
    scanRootBlock(Body, State);
    std::map<std::string, std::size_t> LastUse;
    for (auto &[Name, Paths] : State.Occurrences) {
      for (const auto &P : Paths) {
        if (!P.empty()) {
          LastUse[Name] = std::max(LastUse[Name], P.front().Index);
        }
      }
    }
    bool Wrapped = false;
    for (auto &[Name, Decls] : State.Decls) {
      const BranchScopeNarrowing::LocalDecl *Direct = nullptr;
      for (const auto &D : Decls) {
        if (D.Owner == &Body) {
          Direct = &D;
          break;
        }
      }
      if (Direct == nullptr) {
        continue;
      }
      const std::size_t First = Direct->Index;
      const auto UseIt = LastUse.find(Name);
      const std::size_t Last =
          std::max(First, UseIt != LastUse.end() ? UseIt->second : First);
      if (Last + 1 >= Body.Statements.size()) {
        continue;
      }
      bool Blocked = false;
      for (auto &[OtherName, OtherDecls] : State.Decls) {
        if (OtherName == Name) {
          continue;
        }
        const auto OtherIt = LastUse.find(OtherName);
        for (const auto &D : OtherDecls) {
          if (D.Owner == &Body && D.Index >= First && D.Index <= Last &&
              (OtherIt != LastUse.end() ? OtherIt->second : D.Index) >
                  Last) {
            Blocked = true;
            break;
          }
        }
        if (Blocked) {
          break;
        }
      }
      if (Blocked) {
        continue;
      }
      Block WrappedBlock;
      WrappedBlock.Statements.reserve(Last - First + 1);
      for (std::size_t I = First; I <= Last; ++I) {
        WrappedBlock.Statements.push_back(std::move(Body.Statements[I]));
      }
      Body.Statements.erase(Body.Statements.begin() + First,
                            Body.Statements.begin() + Last + 1);
      tightenBlock(WrappedBlock);
      Body.Statements.insert(
          Body.Statements.begin() + First,
          makeStmt(BlockStatement{makeBlock(std::move(WrappedBlock))}));
      Wrapped = true;
      break;
    }
    if (!Wrapped) {
      break;
    }
  }
}

void simplifyLocalScopes(Block &Body) {
  removeDeadLocalDecls(Body);
  BranchScopeNarrowing State;
  scanRootBlock(Body, State);
  std::size_t Count = 0;
  for (const auto &Entry : State.Decls) {
    Count += Entry.second.size();
  }
  if (Count < 8) {
    return;
  }
  flattenTerminalIfElse(Body);
  tightenBlock(Body);
}

using AllocSlotMap = std::map<std::string, unsigned>;

void rewriteAllocBlock(Block &Body, const AllocSlotMap &Slots,
                       const std::string &FrameName,
                       const std::set<std::string> &ZeroInitOnDecl);

void rewriteAllocExpr(ExprPtr &Expr, const AllocSlotMap &Slots,
                      const std::string &FrameName) {
  if (Expr == nullptr) {
    return;
  }
  if (auto *Id = std::get_if<IdentifierExpr>(&Expr->Node)) {
    auto It = Slots.find(Id->Name);
    if (It != Slots.end()) {
      Expr->Node = IndexAccessExpr{
          makeExpr(IdentifierExpr{FrameName}),
          makeExpr(LiteralExpr{std::to_string(It->second), ""})};
    }
    return;
  }
  std::visit(
      [&](auto &Node) {
        using T = std::decay_t<decltype(Node)>;
        (void)Node;
        if constexpr (std::is_same_v<T, MemberAccessExpr>) {
          rewriteAllocExpr(Node.Base, Slots, FrameName);
        } else if constexpr (std::is_same_v<T, IndexAccessExpr>) {
          rewriteAllocExpr(Node.Base, Slots, FrameName);
          rewriteAllocExpr(Node.Index, Slots, FrameName);
        } else if constexpr (std::is_same_v<T, IndexRangeAccessExpr>) {
          rewriteAllocExpr(Node.Base, Slots, FrameName);
          rewriteAllocExpr(Node.Start, Slots, FrameName);
          rewriteAllocExpr(Node.End, Slots, FrameName);
        } else if constexpr (std::is_same_v<T, FunctionCallOptionsExpr>) {
          rewriteAllocExpr(Node.Callee, Slots, FrameName);
          for (NamedArgument &Arg : Node.Options) {
            rewriteAllocExpr(Arg.Value, Slots, FrameName);
          }
        } else if constexpr (std::is_same_v<T, UnaryExpr>) {
          rewriteAllocExpr(Node.Operand, Slots, FrameName);
        } else if constexpr (std::is_same_v<T, BinaryExpr>) {
          rewriteAllocExpr(Node.Left, Slots, FrameName);
          rewriteAllocExpr(Node.Right, Slots, FrameName);
        } else if constexpr (std::is_same_v<T, ConditionalExpr>) {
          rewriteAllocExpr(Node.Condition, Slots, FrameName);
          rewriteAllocExpr(Node.TrueValue, Slots, FrameName);
          rewriteAllocExpr(Node.FalseValue, Slots, FrameName);
        } else if constexpr (std::is_same_v<T, AssignmentExpr>) {
          rewriteAllocExpr(Node.Left, Slots, FrameName);
          rewriteAllocExpr(Node.Right, Slots, FrameName);
        } else if constexpr (std::is_same_v<T, CallExpr>) {
          rewriteAllocExpr(Node.Callee, Slots, FrameName);
          for (ExprPtr &Arg : Node.Arguments) {
            rewriteAllocExpr(Arg, Slots, FrameName);
          }
          for (NamedArgument &Arg : Node.NamedArguments) {
            rewriteAllocExpr(Arg.Value, Slots, FrameName);
          }
        } else if constexpr (std::is_same_v<T, TupleExpr>) {
          for (ExprPtr &Elem : Node.Elements) {
            rewriteAllocExpr(Elem, Slots, FrameName);
          }
        } else if constexpr (std::is_same_v<T, InlineArrayExpr>) {
          for (ExprPtr &Elem : Node.Elements) {
            rewriteAllocExpr(Elem, Slots, FrameName);
          }
        }
      },
      Expr->Node);
}

bool rewriteAllocStmt(Statement &Stmt, const AllocSlotMap &Slots,
                      const std::string &FrameName,
                      const std::set<std::string> &ZeroInitOnDecl) {
  if (auto *Decl = std::get_if<VariableDeclarationStatement>(&Stmt.Node)) {
    rewriteAllocExpr(Decl->InitialValue, Slots, FrameName);
    if (Decl->Variables.size() == 1 && Decl->Variables[0].has_value()) {
      auto It = Slots.find(Decl->Variables[0]->Name);
      if (It != Slots.end()) {
        ExprPtr Init = std::move(Decl->InitialValue);
        ExprPtr Target = makeExpr(IndexAccessExpr{
            makeExpr(IdentifierExpr{FrameName}),
            makeExpr(LiteralExpr{std::to_string(It->second), ""})});
        if (Init == nullptr) {
          // A declaration without an initializer relies on the local being
          // zero-initialized every time the declaration executes.  At the
          // function top the frame array is already zeroed, so dropping the
          // declaration preserves that.  Inside a loop the declaration can
          // execute more than once, so explicitly clear the slot to keep the
          // per-iteration zero-initialization semantics.
          if (ZeroInitOnDecl.count(Decl->Variables[0]->Name) == 0) {
            return false;
          }
          Stmt = makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
              std::move(Target), "=", makeExpr(LiteralExpr{"0", ""})})});
          return true;
        }
        Stmt = makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
            std::move(Target), "=", std::move(Init)})});
      }
    }
    return true;
  }
  std::visit(
      [&](auto &Node) {
        using T = std::decay_t<decltype(Node)>;
        (void)Node;
        if constexpr (std::is_same_v<T, ReturnStatement>) {
          rewriteAllocExpr(Node.Value, Slots, FrameName);
        } else if constexpr (std::is_same_v<T, ExpressionStatement>) {
          rewriteAllocExpr(Node.Value, Slots, FrameName);
        } else if constexpr (std::is_same_v<T, RevertStatement>) {
          rewriteAllocExpr(Node.Error, Slots, FrameName);
          for (ExprPtr &Arg : Node.Arguments) {
            rewriteAllocExpr(Arg, Slots, FrameName);
          }
        } else if constexpr (std::is_same_v<T, RequireStatement>) {
          rewriteAllocExpr(Node.Condition, Slots, FrameName);
          for (ExprPtr &Arg : Node.Arguments) {
            rewriteAllocExpr(Arg, Slots, FrameName);
          }
        } else if constexpr (std::is_same_v<T, EmitStatement>) {
          rewriteAllocExpr(Node.Event, Slots, FrameName);
          for (ExprPtr &Arg : Node.Arguments) {
            rewriteAllocExpr(Arg, Slots, FrameName);
          }
        } else if constexpr (std::is_same_v<T, IfStatement>) {
          rewriteAllocExpr(Node.Condition, Slots, FrameName);
          if (Node.Then != nullptr) {
            rewriteAllocBlock(*Node.Then, Slots, FrameName, ZeroInitOnDecl);
          }
          if (Node.Else != nullptr) {
            rewriteAllocBlock(*Node.Else, Slots, FrameName, ZeroInitOnDecl);
          }
        } else if constexpr (std::is_same_v<T, ForStatement>) {
          if (Node.Init != nullptr &&
              !rewriteAllocStmt(*Node.Init, Slots, FrameName, ZeroInitOnDecl)) {
            Node.Init.reset();
          }
          rewriteAllocExpr(Node.Condition, Slots, FrameName);
          rewriteAllocExpr(Node.Loop, Slots, FrameName);
          if (Node.Body != nullptr &&
              !rewriteAllocStmt(*Node.Body, Slots, FrameName, ZeroInitOnDecl)) {
            Node.Body.reset();
          }
        } else if constexpr (std::is_same_v<T, WhileStatement>) {
          rewriteAllocExpr(Node.Condition, Slots, FrameName);
          if (Node.Body != nullptr) {
            rewriteAllocBlock(*Node.Body, Slots, FrameName, ZeroInitOnDecl);
          }
        } else if constexpr (std::is_same_v<T, DoWhileStatement>) {
          if (Node.Body != nullptr &&
              !rewriteAllocStmt(*Node.Body, Slots, FrameName, ZeroInitOnDecl)) {
            Node.Body.reset();
          }
          rewriteAllocExpr(Node.Condition, Slots, FrameName);
        } else if constexpr (std::is_same_v<T, TryStatement>) {
          rewriteAllocExpr(Node.ExternalCall, Slots, FrameName);
          if (Node.Body != nullptr) {
            rewriteAllocBlock(*Node.Body, Slots, FrameName, ZeroInitOnDecl);
          }
          for (TryCatchClause &Clause : Node.Catches) {
            if (Clause.Body != nullptr) {
              rewriteAllocBlock(*Clause.Body, Slots, FrameName, ZeroInitOnDecl);
            }
          }
        } else if constexpr (std::is_same_v<T, UncheckedBlockStatement>) {
          if (Node.Body != nullptr) {
            rewriteAllocBlock(*Node.Body, Slots, FrameName, ZeroInitOnDecl);
          }
        } else if constexpr (std::is_same_v<T, BlockStatement>) {
          if (Node.Body != nullptr) {
            rewriteAllocBlock(*Node.Body, Slots, FrameName, ZeroInitOnDecl);
          }
        }
      },
      Stmt.Node);
  return true;
}

void rewriteAllocBlock(Block &Body, const AllocSlotMap &Slots,
                       const std::string &FrameName,
                       const std::set<std::string> &ZeroInitOnDecl) {
  std::vector<Statement> Out;
  Out.reserve(Body.Statements.size());
  for (Statement &Stmt : Body.Statements) {
    if (rewriteAllocStmt(Stmt, Slots, FrameName, ZeroInitOnDecl)) {
      Out.push_back(std::move(Stmt));
    }
  }
  Body.Statements = std::move(Out);
}

void packAllocLocalsIntoFrame(Block &Body,
                              const std::vector<std::string> &AllocLocalNames,
                              const std::set<std::string> &ReservedNames,
                              std::size_t ParamCount,
                              bool HasIndicatorFallback = false) {
  if (!HasIndicatorFallback && AllocLocalNames.size() < 3) {
    return;
  }
  BranchScopeNarrowing State;
  scanRootBlock(Body, State);
  std::size_t TotalDeclVars = 0;
  for (const auto &Entry : State.Decls) {
    TotalDeclVars += Entry.second.size();
  }
  // The indicator fallback collapses a whole local region into a dispatcher
  // loop and can hoist its state variable plus many branch temporaries to the
  // function scope even when the function has no mem_N allocation frame.
  // Only for fallback functions at high stack pressure, bypass the alloc-local
  // preconditions so __cfg_state/temp_* can get a release frame of their own;
  // non-fallback output stays bit-for-bit unchanged.
  const bool HighPressureFallback =
      HasIndicatorFallback && TotalDeclVars + ParamCount >= 16;
  if (!HighPressureFallback) {
    if (AllocLocalNames.size() < 3) {
      return;
    }
    if (AllocLocalNames.size() == 3 && TotalDeclVars + ParamCount < 12) {
      return;
    }
  }
  std::vector<std::string> Packed;
  std::set<std::string> Seen;
  for (const std::string &Name : AllocLocalNames) {
    if (!Seen.insert(Name).second) {
      continue;
    }
    if (State.UnsupportedDecls.count(Name) != 0) {
      continue;
    }
    auto It = State.Decls.find(Name);
    if (It == State.Decls.end() || It->second.empty()) {
      continue;
    }
    bool Ok = true;
    for (const BranchScopeNarrowing::LocalDecl &D : It->second) {
      if (!D.Single || D.Var.Type.Name != "uint256" ||
          D.Var.Type.Syntax != nullptr || !D.Var.DataLocation.empty()) {
        Ok = false;
        break;
      }
    }
    if (Ok) {
      Packed.push_back(Name);
    }
  }
  if (!HighPressureFallback && Packed.size() < 3) {
    return;
  }
  std::map<std::pair<const Block *, std::size_t>, std::size_t> StmtOrder;
  std::size_t NextOrder = 0;
  auto AssignStmtOrder = [&](auto &Self, Block &B) -> void {
    for (std::size_t I = 0; I < B.Statements.size(); ++I) {
      StmtOrder[{&B, I}] = NextOrder++;
      auto Visit = [&](Block &Child) { Self(Self, Child); };
      forEachChildBlock(B.Statements[I], Visit);
    }
  };
  AssignStmtOrder(AssignStmtOrder, Body);
  std::map<std::string, std::pair<std::size_t, std::size_t>> LiveRanges;
  for (const std::string &Name : Packed) {
    std::size_t Lo = StmtOrder.size();
    std::size_t Hi = 0;
    auto Extend = [&](const BranchScopeNarrowing::PathEntry &Entry) {
      auto It = StmtOrder.find({Entry.Owner, Entry.Index});
      if (It == StmtOrder.end()) {
        return;
      }
      Lo = std::min(Lo, It->second);
      Hi = std::max(Hi, It->second);
    };
    for (const auto &D : State.Decls[Name]) {
      if (!D.Path.empty()) {
        Extend(D.Path.back());
      }
    }
    if (auto It = State.Occurrences.find(Name);
        It != State.Occurrences.end()) {
      for (const auto &Ref : It->second) {
        if (!Ref.empty()) {
          Extend(Ref.back());
        }
      }
    }
    LiveRanges[Name] = {Lo, Hi};
  }
  std::size_t PeakOverlap = 0;
  for (const auto &[Name, Range] : LiveRanges) {
    std::size_t Active = 0;
    for (const auto &[Other, OtherRange] : LiveRanges) {
      if (OtherRange.first <= Range.first &&
          Range.first <= OtherRange.second) {
        ++Active;
      }
    }
    PeakOverlap = std::max(PeakOverlap, Active);
  }
  if (!HighPressureFallback && PeakOverlap < 3) {
    return;
  }
  // Packing alloc locals already pays for the frame array pointer's stack
  // slot.  At very high stack pressure (the function is already near or over
  // the 16-slot EVM DUP/SWAP limit), also fold single-declaration scalar
  // `temp_*` locals into the same frame so their individual stack slots are
  // released without adding another frame pointer slot.  This is deliberately
  // gated on both an existing packed frame (PeakOverlap >= 3) and high total
  // stack pressure so ordinary functions keep their original output.
  std::set<std::string> ZeroInitOnDecl;
  {
    if (TotalDeclVars + ParamCount >= 16) {
      for (const auto &Entry : State.Decls) {
        const std::string &Name = Entry.first;
        if (Name.rfind("temp_", 0) != 0 &&
            !(HasIndicatorFallback &&
              Name.rfind("__cfg_state", 0) == 0)) {
          continue;
        }
        if (Seen.count(Name) != 0) {
          continue;
        }
        if (State.UnsupportedDecls.count(Name) != 0) {
          continue;
        }
        if (Entry.second.size() != 1) {
          continue;
        }
        const BranchScopeNarrowing::LocalDecl &D = Entry.second.front();
        if (!D.Single || D.Var.Type.Name != "uint256" ||
            D.Var.Type.Syntax != nullptr || !D.Var.DataLocation.empty()) {
          continue;
        }
        // ReservedNames carries all hoisted temp names (TempNameReserved) as
        // well as external names (args, storage slots, function name,
        // returns), so it cannot reject hoisted temps on its own; the frame
        // name selection below still consults it to stay collision-free.
        // Only candidates that are single-declaration scalar locals of this
        // body are packed, and all expression/statement shapes (including
        // TupleExpr lvalues) are rewritten by rewriteAllocExpr/Stmt.
        if (!D.Path.empty() && D.Path.back().LoopDepth > 0) {
          ZeroInitOnDecl.insert(Name);
        }
        Seen.insert(Name);
        Packed.push_back(Name);
      }
    }
  }
  if (Packed.empty()) {
    return;
  }
  std::string FrameName = "__mem";
  for (unsigned I = 0;; ++I) {
    if (I > 0) {
      FrameName = "__mem_" + std::to_string(I - 1);
    }
    if (ReservedNames.count(FrameName) == 0 &&
        State.Decls.count(FrameName) == 0 &&
        State.Occurrences.count(FrameName) == 0) {
      break;
    }
  }
  AllocSlotMap Slots;
  for (std::size_t I = 0; I < Packed.size(); ++I) {
    Slots.emplace(Packed[I], static_cast<unsigned>(I));
  }
  rewriteAllocBlock(Body, Slots, FrameName, ZeroInitOnDecl);
  VariableDeclaration FrameDecl{
      TypeRef{"uint256[" + std::to_string(Packed.size()) + "]", nullptr},
      "memory", FrameName};
  std::size_t Pos = 0;
  while (Pos < Body.Statements.size() &&
         std::holds_alternative<CommentStatement>(Body.Statements[Pos].Node)) {
    ++Pos;
  }
  Body.Statements.insert(
      Body.Statements.begin() + Pos,
      makeStmt(VariableDeclarationStatement{
          std::vector<std::optional<VariableDeclaration>>{std::move(FrameDecl)},
          nullptr}));
}

struct IndicatorResidualScanContext {
  bool InLoop = false;
  bool InSwitch = false;
  structuring::BlockId LoopBreakTarget = structuring::InvalidBlockId;
};

struct IndicatorResidualCounts {
  std::size_t GotoCount = 0;
  std::size_t UnrenderableBreakCount = 0;
  std::size_t OutsideContinueCount = 0;

  bool Any() const {
    return GotoCount != 0 || UnrenderableBreakCount != 0 ||
           OutsideContinueCount != 0;
  }
};

void scanIndicatorFallbackResiduals(
    const structuring::StructuredTree &Tree, structuring::NodeId Id,
    const IndicatorResidualScanContext &Context,
    IndicatorResidualCounts &Counts) {
  const structuring::StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return;
  }
  if (Node->Kind == structuring::StructuredNodeKind::Goto) {
    ++Counts.GotoCount;
  } else if (Node->Kind == structuring::StructuredNodeKind::Break) {
    bool Unrenderable = false;
    if (Context.InSwitch) {
      Unrenderable = Node->Target != structuring::InvalidBlockId;
    } else if (Context.InLoop) {
      Unrenderable =
          Node->Target != structuring::InvalidBlockId &&
          Context.LoopBreakTarget != structuring::InvalidBlockId &&
          Node->Target != Context.LoopBreakTarget;
    } else {
      Unrenderable = true;
    }
    if (Unrenderable) {
      ++Counts.UnrenderableBreakCount;
    }
  } else if (Node->Kind == structuring::StructuredNodeKind::Continue &&
             !Context.InLoop) {
    ++Counts.OutsideContinueCount;
  }

  IndicatorResidualScanContext ChildContext = Context;
  if (Node->Kind == structuring::StructuredNodeKind::While ||
      Node->Kind == structuring::StructuredNodeKind::DoWhile ||
      Node->Kind == structuring::StructuredNodeKind::InfiniteLoop) {
    ChildContext.InLoop = true;
    ChildContext.InSwitch = false;
    ChildContext.LoopBreakTarget = Node->BreakTarget;
  } else if (Node->Kind == structuring::StructuredNodeKind::Switch) {
    ChildContext.InSwitch = true;
  }

  auto VisitChildren = [&](const std::vector<structuring::NodeId> &Children,
                           const IndicatorResidualScanContext &Ctx) {
    for (structuring::NodeId Child : Children) {
      scanIndicatorFallbackResiduals(Tree, Child, Ctx, Counts);
    }
  };

  switch (Node->Kind) {
  case structuring::StructuredNodeKind::Sequence:
    VisitChildren(Node->Children, Context);
    break;
  case structuring::StructuredNodeKind::If:
    if (Node->Then != structuring::InvalidNodeId ||
        Node->Else != structuring::InvalidNodeId) {
      if (Node->Then != structuring::InvalidNodeId) {
        scanIndicatorFallbackResiduals(Tree, Node->Then, Context, Counts);
      }
      if (Node->Else != structuring::InvalidNodeId) {
        scanIndicatorFallbackResiduals(Tree, Node->Else, Context, Counts);
      }
    } else {
      VisitChildren(Node->Children, Context);
    }
    break;
  case structuring::StructuredNodeKind::Switch:
    if (!Node->StructuredCases.empty() ||
        Node->Default != structuring::InvalidNodeId) {
      for (const structuring::StructuredSwitchCase &Case :
           Node->StructuredCases) {
        scanIndicatorFallbackResiduals(Tree, Case.Body, ChildContext, Counts);
      }
      if (Node->Default != structuring::InvalidNodeId) {
        scanIndicatorFallbackResiduals(Tree, Node->Default, ChildContext,
                                       Counts);
      }
    } else {
      VisitChildren(Node->Children, ChildContext);
    }
    break;
  case structuring::StructuredNodeKind::While:
  case structuring::StructuredNodeKind::DoWhile:
  case structuring::StructuredNodeKind::InfiniteLoop:
    if (Node->Body != structuring::InvalidNodeId) {
      scanIndicatorFallbackResiduals(Tree, Node->Body, ChildContext, Counts);
    } else {
      VisitChildren(Node->Children, ChildContext);
    }
    break;
  default:
    break;
  }
}

} // namespace





// NOTDEC_STRUCT_DEBUG=1 dump of the structuring result, in tree order.  The
// rendered "// block_N" comments cannot show nodes whose statements were
// dropped or re-nested, which is exactly what a mis-fold looks like.
void dumpStructuredTree(const structuring::StructuredTree &Tree,
                        structuring::NodeId Id, unsigned Depth) {
  const structuring::StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return;
  }
  static const char *Kinds[] = {
      "Sequence",   "BasicBlock", "If",       "Switch", "Label",
      "Goto",       "Break",      "Continue", "While",  "DoWhile",
      "InfiniteLoop", "Return",   "Unreachable", "SetIndicator"};
  llvm::errs() << std::string(Depth * 2, ' ')
               << Kinds[static_cast<int>(Node->Kind)];
  if (Node->Block != structuring::InvalidBlockId) {
    llvm::errs() << " block=" << Node->Block;
  }
  if (Node->Kind == structuring::StructuredNodeKind::Goto ||
      Node->Kind == structuring::StructuredNodeKind::Break ||
      Node->Kind == structuring::StructuredNodeKind::Continue) {
    llvm::errs() << " target=" << Node->Target;
  }
  if (Node->Kind == structuring::StructuredNodeKind::SetIndicator) {
    llvm::errs() << " var=" << Node->IndicatorVar
                 << " value=" << Node->IndicatorValue;
  }
  if (Node->IsIndicatorFallback) {
    llvm::errs() << " indicator-fallback";
  }
  if (Node->ConditionNegated) {
    llvm::errs() << " negated";
  }
  llvm::errs() << "\n";
  for (structuring::NodeId Child : Node->Children) {
    dumpStructuredTree(Tree, Child, Depth + 1);
  }
  for (structuring::NodeId Child :
       {Node->Then, Node->Else, Node->Body, Node->Default}) {
    if (Child != structuring::InvalidNodeId) {
      dumpStructuredTree(Tree, Child, Depth + 1);
    }
  }
  for (const structuring::StructuredSwitchCase &Case : Node->StructuredCases) {
    dumpStructuredTree(Tree, Case.Body, Depth + 1);
  }
}



namespace {

bool sameValueOrConstant(const llvm::Value *A, const llvm::Value *B) {
  if (A == B) {
    return true;
  }
  std::optional<llvm::APInt> CA = constantIntValue(A);
  std::optional<llvm::APInt> CB = constantIntValue(B);
  return CA.has_value() && CB.has_value() &&
         CA->getBitWidth() == CB->getBitWidth() && *CA == *CB;
}

bool binaryOpMatchesOperands(const llvm::BinaryOperator &BO, unsigned Opcode,
                             const llvm::Value *LHS, const llvm::Value *RHS) {
  if (BO.getOpcode() != Opcode) {
    return false;
  }
  const llvm::Value *A = BO.getOperand(0);
  const llvm::Value *B = BO.getOperand(1);
  if (sameValueOrConstant(A, LHS) && sameValueOrConstant(B, RHS)) {
    return true;
  }
  const bool Commutative =
      Opcode == llvm::Instruction::Add || Opcode == llvm::Instruction::Mul ||
      Opcode == llvm::Instruction::And;
  return Commutative && sameValueOrConstant(A, RHS) &&
         sameValueOrConstant(B, LHS);
}

bool isSyntheticRewriteValue(const llvm::Value *V) {
  const auto *Inst = llvm::dyn_cast_or_null<llvm::Instruction>(V);
  return Inst != nullptr && Inst->getName().ends_with(".rewrite");
}

bool binaryOpMatchesAddNegConstant(const llvm::BinaryOperator &BO,
                                   const llvm::Value *LHS,
                                   const llvm::APInt &NegC) {
  if (BO.getOpcode() != llvm::Instruction::Add) {
    return false;
  }
  auto Matches = [&](const llvm::Value *MaybeConst,
                     const llvm::Value *MaybeLhs) -> bool {
    std::optional<llvm::APInt> C = constantIntValue(MaybeConst);
    return C.has_value() && C->getBitWidth() == NegC.getBitWidth() &&
           *C == NegC && sameValueOrConstant(MaybeLhs, LHS);
  };
  return Matches(BO.getOperand(0), BO.getOperand(1)) ||
         Matches(BO.getOperand(1), BO.getOperand(0));
}

// CheckedBoundsPass inserts the semantic marker at the end of the guard block
// (just before the rewritten unconditional branch).  Only arithmetic in the
// marker-dominated region belongs to this guard.  A real operation may also
// sit earlier in the same guard block when the guard compares its result; that
// candidate is accepted only when every non-marker use stays in the guarded
// region (or later in the same block), so an unrelated sibling branch can
// never be promoted from unchecked to checked.
bool markerScopesCandidate(const llvm::Instruction &Marker,
                           const llvm::Instruction &Candidate,
                           const llvm::DominatorTree &DT) {
  if (&Marker == &Candidate) {
    return false;
  }
  const llvm::BasicBlock *MarkerBB = Marker.getParent();
  const llvm::BasicBlock *CandidateBB = Candidate.getParent();
  if (MarkerBB == nullptr || CandidateBB == nullptr ||
      !DT.isReachableFromEntry(MarkerBB) ||
      !DT.isReachableFromEntry(CandidateBB)) {
    return false;
  }
  if (DT.dominates(&Marker, &Candidate)) {
    return true;
  }
  if (MarkerBB != CandidateBB) {
    return false;
  }
  if (Marker.comesBefore(&Candidate)) {
    return true;
  }
  // Candidate earlier in the same guard block: keep it only if all real uses
  // are marker-dominated or occur after the marker in the same block.
  bool HasRealUse = false;
  for (const llvm::Use &U : Candidate.uses()) {
    const auto *UserInst = llvm::dyn_cast<llvm::Instruction>(U.getUser());
    if (UserInst == nullptr) {
      return false;
    }
    if (UserInst == &Marker) {
      continue;
    }
    HasRealUse = true;
    if (DT.dominates(&Marker, UserInst)) {
      continue;
    }
    if (UserInst->getParent() == MarkerBB &&
        Marker.comesBefore(UserInst)) {
      continue;
    }
    return false;
  }
  return HasRealUse;
}

CheckedArithValues
collectCheckedArithValues(const llvm::Function &F,
                          const llvm::DominatorTree &DT,
                          CheckedSubAddNegMap &CheckedSubFromAddNeg) {
  CheckedArithValues Out;
  for (const llvm::BasicBlock &BB : F) {
    for (const llvm::Instruction &I : BB) {
      const auto *MarkerCall = llvm::dyn_cast<llvm::CallBase>(&I);
      if (MarkerCall == nullptr) {
        continue;
      }
      const llvm::Function *MarkerCallee = MarkerCall->getCalledFunction();
      if (MarkerCallee == nullptr) {
        continue;
      }
      const llvm::StringRef MarkerName = MarkerCallee->getName();
      constexpr llvm::StringRef Prefix =
          "notdec_solidity_rewrite_checked_";
      if (!MarkerName.starts_with(Prefix)) {
        continue;
      }
      const llvm::StringRef Kind = MarkerName.drop_front(Prefix.size());
      unsigned Opcode = 0;
      if (Kind.starts_with("add")) {
        Opcode = llvm::Instruction::Add;
      } else if (Kind.starts_with("sub")) {
        Opcode = llvm::Instruction::Sub;
      } else if (Kind.starts_with("mul")) {
        Opcode = llvm::Instruction::Mul;
      }
      if (Opcode != 0) {
        if (MarkerCall->arg_size() < 3) {
          continue;
        }
        const llvm::Value *LHS = MarkerCall->getArgOperand(0);
        const llvm::Value *RHS = MarkerCall->getArgOperand(1);
        const llvm::Value *Result = MarkerCall->getArgOperand(2);
        const bool IsSubKind = Kind.starts_with("sub");
        std::optional<llvm::APInt> RHSConst;
        std::optional<llvm::APInt> NegRHSConst;
        if (IsSubKind) {
          RHSConst = constantIntValue(RHS);
          if (RHSConst.has_value() && !RHSConst->isZero()) {
            NegRHSConst = -(*RHSConst);
          }
        }
        auto ClaimSubAddNeg = [&](const llvm::BinaryOperator &BO) -> bool {
          if (!IsSubKind || !RHSConst.has_value() ||
              !NegRHSConst.has_value() ||
              !binaryOpMatchesAddNegConstant(BO, LHS, *NegRHSConst)) {
            return false;
          }
          Out.insert(&BO);
          CheckedSubFromAddNeg[&BO] = *RHSConst;
          return true;
        };

        const auto *ResultInst =
            llvm::dyn_cast_or_null<llvm::Instruction>(Result);
        if (ResultInst == nullptr) {
          // A constant/non-instruction result carries no real arithmetic
          // instruction to claim; never fall back to a function-wide scan.
          continue;
        }
        const bool SyntheticResult =
            ResultInst->getName().ends_with(".rewrite");
        if (!SyntheticResult) {
          // The marker names the real instruction directly.  Claim only that
          // exact instruction, never other same-operand operations.
          const llvm::BinaryOperator *ClaimedResult = nullptr;
          if (const auto *ResultBinOp =
                  llvm::dyn_cast<llvm::BinaryOperator>(ResultInst)) {
            if (ResultBinOp->getOpcode() == Opcode &&
                binaryOpMatchesOperands(*ResultBinOp, Opcode, LHS, RHS)) {
              Out.insert(ResultBinOp);
              ClaimedResult = ResultBinOp;
            } else if (ClaimSubAddNeg(*ResultBinOp)) {
              ClaimedResult = ResultBinOp;
            }
          }
          // A guarded checked subtraction may still be represented by a
          // separate real `add lhs, -C` alias even when the marker carries the
          // Sub instruction; keep the alias scoped to the marker region.
          if (IsSubKind && RHSConst.has_value() &&
              NegRHSConst.has_value()) {
            for (const llvm::BasicBlock &ScanBB : F) {
              for (const llvm::Instruction &ScanI : ScanBB) {
                const auto *BO =
                    llvm::dyn_cast<llvm::BinaryOperator>(&ScanI);
                if (BO == nullptr || isSyntheticRewriteValue(BO) ||
                    BO == ClaimedResult) {
                  continue;
                }
                if (binaryOpMatchesAddNegConstant(*BO, LHS, *NegRHSConst) &&
                    markerScopesCandidate(*MarkerCall, *BO, DT)) {
                  ClaimSubAddNeg(*BO);
                }
              }
            }
          }
          continue;
        }

        // Synthetic `.rewrite` result: the real operation lives in the
        // marker-dominated success region.  Match operands only inside that
        // scope.
        for (const llvm::BasicBlock &ScanBB : F) {
          for (const llvm::Instruction &ScanI : ScanBB) {
            const auto *BO =
                llvm::dyn_cast<llvm::BinaryOperator>(&ScanI);
            if (BO == nullptr || isSyntheticRewriteValue(BO) ||
                !markerScopesCandidate(*MarkerCall, *BO, DT)) {
              continue;
            }
            if (binaryOpMatchesOperands(*BO, Opcode, LHS, RHS)) {
              Out.insert(BO);
            }
            if (IsSubKind) {
              ClaimSubAddNeg(*BO);
            }
          }
        }
        continue;
      }
      if (Kind == "exp") {
        if (MarkerCall->arg_size() < 2) {
          continue;
        }
        const llvm::Value *Base = MarkerCall->getArgOperand(0);
        const llvm::Value *Exponent = MarkerCall->getArgOperand(1);
        for (const llvm::BasicBlock &ScanBB : F) {
          for (const llvm::Instruction &ScanI : ScanBB) {
            const auto *Call = llvm::dyn_cast<llvm::CallBase>(&ScanI);
            if (Call == nullptr || Call->arg_size() != 2 ||
                isSyntheticRewriteValue(Call) ||
                !markerScopesCandidate(*MarkerCall, *Call, DT)) {
              continue;
            }
            const llvm::Function *Callee = Call->getCalledFunction();
            if (Callee == nullptr) {
              continue;
            }
            if (Callee->getName() == "evm_exp" &&
                sameValueOrConstant(Call->getArgOperand(0), Base) &&
                sameValueOrConstant(Call->getArgOperand(1), Exponent)) {
              Out.insert(Call);
            } else if (Callee->getName() == "evm_shl" &&
                       sameValueOrConstant(Call->getArgOperand(0), Exponent) &&
                       constantIntValue(Call->getArgOperand(1)).has_value() &&
                       constantIntValue(Call->getArgOperand(1))->isOne()) {
              Out.insert(Call);
            }
          }
        }
        continue;
      }
      if (Kind == "div" || Kind == "mod") {
        if (MarkerCall->arg_size() == 1) {
          const llvm::Value *Divisor = MarkerCall->getArgOperand(0);
          const auto *DivisorBinOp =
              llvm::dyn_cast_or_null<llvm::BinaryOperator>(Divisor);
          auto DivisorMatches = [&](const llvm::Value *Cand) -> bool {
            if (sameValueOrConstant(Cand, Divisor)) {
              return true;
            }
            if (DivisorBinOp == nullptr) {
              return false;
            }
            const auto *CandBinOp =
                llvm::dyn_cast_or_null<llvm::BinaryOperator>(Cand);
            return CandBinOp != nullptr &&
                   binaryOpMatchesOperands(
                       *CandBinOp, DivisorBinOp->getOpcode(),
                       DivisorBinOp->getOperand(0),
                       DivisorBinOp->getOperand(1));
          };
          for (const llvm::BasicBlock &ScanBB : F) {
            for (const llvm::Instruction &ScanI : ScanBB) {
              const auto *Call = llvm::dyn_cast<llvm::CallBase>(&ScanI);
              if (Call == nullptr || Call->arg_size() != 2 ||
                  isSyntheticRewriteValue(Call) ||
                  !markerScopesCandidate(*MarkerCall, *Call, DT)) {
                continue;
              }
              const llvm::Function *Callee = Call->getCalledFunction();
              if (Callee == nullptr) {
                continue;
              }
              const llvm::StringRef CalleeName = Callee->getName();
              const bool NameMatches =
                  Kind == "div" ? (CalleeName == "evm_div" ||
                                   CalleeName == "evm_sdiv")
                                : (CalleeName == "evm_mod" ||
                                   CalleeName == "evm_smod");
              if (NameMatches &&
                  DivisorMatches(Call->getArgOperand(1))) {
                Out.insert(Call);
              }
            }
          }
        } else if (MarkerCall->arg_size() >= 2) {
          const llvm::Value *LHS = MarkerCall->getArgOperand(0);
          const llvm::Value *RHS = MarkerCall->getArgOperand(1);
          for (const llvm::BasicBlock &ScanBB : F) {
            for (const llvm::Instruction &ScanI : ScanBB) {
              const auto *Call = llvm::dyn_cast<llvm::CallBase>(&ScanI);
              if (Call == nullptr || Call->arg_size() != 2 ||
                  isSyntheticRewriteValue(Call) ||
                  !markerScopesCandidate(*MarkerCall, *Call, DT)) {
                continue;
              }
              const llvm::Function *Callee = Call->getCalledFunction();
              if (Callee == nullptr) {
                continue;
              }
              const llvm::StringRef CalleeName = Callee->getName();
              // A two-operand marker records the signed division/min-value
              // guard operands, so only signed EVM division may be claimed.
              const bool NameMatches =
                  Kind == "div" ? (CalleeName == "evm_sdiv")
                                : (CalleeName == "evm_smod");
              if (NameMatches &&
                  sameValueOrConstant(Call->getArgOperand(0), LHS) &&
                  sameValueOrConstant(Call->getArgOperand(1), RHS)) {
                Out.insert(Call);
              }
            }
          }
        }
        continue;
      }
    }
  }
  return Out;
}

} // namespace

// Public/external ABI entries are the only Solidity functions whose formal
// parameters are validated by the ABI decoder.  Private helpers, fallback and
// receive wrappers keep their raw uint256 formals and must never drop a width
// guard.  Outlined selector clones are named public__...selector_inline... but
// only ever expose synthesized uint256 formals, so they are excluded here too.
static bool isAbiEntryFunction(const llvm::Function &F) {
  if (F.isDeclaration()) {
    return false;
  }
  llvm::StringRef Name = F.getName();
  if (Name.starts_with("private_") || Name.contains("selector_inline")) {
    return false;
  }
  if (Name == "fallback" || Name == "receive" ||
      Name.starts_with("public_fallback") ||
      Name.starts_with("public_receive") ||
      Name.contains("function_selector")) {
    return false;
  }
  return Name.starts_with("public_");
}

// Solidity 0.8.25 rejects any bare `return;` in a function with a returns
// list, even when the return parameter is named.  ReturnTypes is the full
// returns list readBody receives (nullptr means no list, i.e. void).
static bool
isVoidSolidityFunction(const std::vector<std::string> *ReturnTypes) {
  return ReturnTypes == nullptr || ReturnTypes->empty();
}

// A void function's implicit return at the very end of the body needs no
// explicit `return;`.  Strip bare returns only while they remain at the
// function tail (or the tail of a tail-position nested block / if branch), so
// early returns that guard later statements or sibling reverts are preserved.
void stripTrailingVoidReturn(Block &Body) {
  while (true) {
    std::size_t LastIndex = Body.Statements.size();
    for (std::size_t I = Body.Statements.size(); I-- > 0;) {
      if (!std::holds_alternative<CommentStatement>(
              Body.Statements[I].Node)) {
        LastIndex = I;
        break;
      }
    }
    if (LastIndex == Body.Statements.size()) {
      return;
    }
    Statement &Last = Body.Statements[LastIndex];
    if (auto *Ret = std::get_if<ReturnStatement>(&Last.Node)) {
      if (Ret->Value == nullptr) {
        Body.Statements.erase(Body.Statements.begin() + LastIndex);
        continue;
      }
      return;
    }
    if (auto *BlockStmt = std::get_if<BlockStatement>(&Last.Node)) {
      if (BlockStmt->Body != nullptr) {
        stripTrailingVoidReturn(*BlockStmt->Body);
      }
      return;
    }
    if (auto *Unchecked = std::get_if<UncheckedBlockStatement>(&Last.Node)) {
      if (Unchecked->Body != nullptr) {
        stripTrailingVoidReturn(*Unchecked->Body);
      }
      return;
    }
    if (auto *If = std::get_if<IfStatement>(&Last.Node)) {
      if (If->Then != nullptr) {
        stripTrailingVoidReturn(*If->Then);
      }
      if (If->Else != nullptr) {
        stripTrailingVoidReturn(*If->Else);
      }
      return;
    }
    return;
  }
}

Block readBody(const llvm::Function &F,
                            const StorageSlotMap *StorageSlots,
                            const std::vector<std::string> *ArgumentNames,
                            const ParameterTypeMap *ParameterTypes,
                            const std::vector<std::string> *ReturnTypes,
                            const EventParamTypeMap *EventParamTypes,
                            const HelperRenderMap *Helpers,
                            bool IsPayable) {
  if (std::optional<Block> Folded =
          tryFoldStorageBytesReturn(F, ReturnTypes, IsPayable)) {
    if (const char *Env = std::getenv("NOTDEC_VERIFY_STRUCTURING_CFGKAT");
        Env != nullptr && Env[0] != '\0' && std::string(Env) != "0") {
      llvm::errs() << "[cfgkat-verify] SKIP fn=" << F.getName()
                   << " reason=storage_bytes_fold\n";
    }
    return std::move(*Folded);
  }
  // Decide up front which helper call results have to be cached in a local
  // variable, and reserve a stable name for each.  The C backend puts every
  // cache declaration at the beginning of the function and assigns at the
  // definition position (StructuralAnalysis.h: 'put all var decl at the
  // beginning'); doing the same keeps declarations out of branch scopes and
  // out of dephication block copies.
  MaterializedValueMap MaterializedValues;
  PhiValueNameMap PhiValueNames;
  StructReturnValueMap StructReturns;
  DemotedValueMap DemotedValues;
  DemotedStructValueMap DemotedStructValues;
  std::vector<std::string> HoistedNames;
  llvm::DominatorTree DT(const_cast<llvm::Function &>(F));
  CheckedSubAddNegMap CheckedSubFromAddNeg;
  CheckedArithValues CheckedArith =
      collectCheckedArithValues(F, DT, CheckedSubFromAddNeg);
  ExprRoleMap ExprRoles;
  PayloadRootRoleMap PayloadRootRoles;
  FunctionRenderScope StorageScope(
      StorageSlots, ArgumentNames, ParameterTypes, ReturnTypes,
      EventParamTypes, &MaterializedValues, &PhiValueNames, &StructReturns,
      &DemotedValues, &DemotedStructValues, Helpers, &CheckedArith,
      &CheckedSubFromAddNeg, &ExprRoles, &PayloadRootRoles, nullptr, nullptr,
      IsPayable, isAbiEntryFunction(F));
  // Previews during the fixed point / discovery passes may reference
  // intrinsics (notably __evm_alloc_base) that the final rendered body never
  // uses.  Save the contract-level set and restore it before final rendering
  // so only actually emitted intrinsics get a prelude.
  const std::set<std::string> FunctionIntrinsicUsesBefore =
      currentContext().IntrinsicUses;
  {
    unsigned TempCount = 0;
    for (const llvm::BasicBlock &BB : F) {
      for (const llvm::Instruction &I : BB) {
        if (!valueNeedsMaterialization(I)) {
          continue;
        }
        std::string Name;
        do {
          Name = "temp_" + std::to_string(TempCount++);
        } while (nameIsTaken(Name, ParameterTypes, ArgumentNames, StorageSlots));
        MaterializedValues.emplace(&I, Name);
        HoistedNames.push_back(std::move(Name));
      }
    }
    std::set<std::string> ReservedNames(HoistedNames.begin(),
                                        HoistedNames.end());

    // Materialize shared pure i256 expression DAG nodes conservatively so a
    // subexpression used many times is rendered once instead of being fully
    // re-expanded at every use.  The post-fixed-point pass re-runs this with
    // a stricter threshold for nodes whose earlier preview was blocked by a
    // still-unnamed struct-return extractvalue.
    auto IsMaterializationCandidate =
        [&](const llvm::Instruction &I) -> bool {
      if (I.isTerminator() || llvm::isa<llvm::PHINode>(I) ||
          llvm::isa<llvm::AllocaInst>(I) ||
          MaterializedValues.count(&I) != 0) {
        return false;
      }
      if (!I.getType()->isIntegerTy(256) || hasRewriteHiddenMetadata(I)) {
        return false;
      }
      if (const auto *BinOp = llvm::dyn_cast<llvm::BinaryOperator>(&I)) {
        switch (BinOp->getOpcode()) {
        case llvm::Instruction::UDiv:
        case llvm::Instruction::SDiv:
        case llvm::Instruction::URem:
        case llvm::Instruction::SRem:
          return false;
        default:
          return true;
        }
      }
      if (llvm::isa<llvm::SelectInst>(I) || llvm::isa<llvm::CastInst>(I)) {
        return true;
      }
      if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I)) {
        return isPureArithmeticMaterializationCall(*Call);
      }
      return false;
    };
    auto DominatesAllUsers = [&](const llvm::Instruction &I) -> bool {
      if (!DT.isReachableFromEntry(I.getParent())) {
        return false;
      }
      for (const llvm::User *User : I.users()) {
        const auto *UserInst = llvm::dyn_cast<llvm::Instruction>(User);
        if (UserInst == nullptr ||
            !DT.isReachableFromEntry(UserInst->getParent()) ||
            !DT.dominates(&I, UserInst)) {
          return false;
        }
      }
      return true;
    };
    constexpr std::uint64_t WeightCap = 1000000;
    auto SaturatingAdd = [](std::uint64_t A, std::uint64_t B) {
      if (A >= WeightCap || B >= WeightCap || A > WeightCap - B) {
        return WeightCap;
      }
      return A + B;
    };
    auto DoubleWeight = [](std::uint64_t Weight) {
      return Weight > WeightCap / 2 ? WeightCap : Weight * 2;
    };
    auto MaterializePureDAG = [&](std::uint64_t MultiUseMinWeight,
                                  std::uint64_t AnyUseMinWeight) {
      std::unordered_map<const llvm::Value *, std::uint64_t> Weights;
      llvm::SmallPtrSet<const llvm::Value *, 32> Blocked;
      llvm::SmallPtrSet<const llvm::Value *, 32> InProgress;
      auto EnsureWeight = [&](const llvm::Value *Root) {
      if (Weights.find(Root) != Weights.end()) {
        return;
      }
      auto LeafWeight =
          [&](const llvm::Value *V) -> std::optional<std::uint64_t> {
        if (!llvm::isa<llvm::Instruction>(V)) {
          return 1;
        }
        const auto &Inst = llvm::cast<llvm::Instruction>(*V);
        if (llvm::isa<llvm::PHINode>(Inst) ||
            llvm::isa<llvm::AllocaInst>(Inst) ||
            MaterializedValues.count(&Inst) != 0) {
          return 1;
        }
        return std::nullopt;
      };
      struct Frame {
        const llvm::Instruction *Inst;
        unsigned NextOperand;
        std::uint64_t Weight;
        bool DoubleOperands;
      };
      std::vector<Frame> Stack;
      const auto *RootInst = llvm::cast<llvm::Instruction>(Root);
      Stack.push_back({RootInst, 0, 1,
                       isDoubleWeightMaterializationCall(*RootInst)});
      InProgress.insert(RootInst);
      while (!Stack.empty()) {
        Frame &Top = Stack.back();
        const llvm::Instruction &Inst = *Top.Inst;
        const unsigned Limit =
            Top.DoubleOperands ? 2 : Inst.getNumOperands();
        if (Top.NextOperand < Limit) {
          const llvm::Value *Op = Inst.getOperand(Top.NextOperand++);
          std::uint64_t OpWeight = 0;
          if (std::optional<std::uint64_t> Leaf = LeafWeight(Op)) {
            OpWeight = *Leaf;
          } else if (auto It = Weights.find(Op); It != Weights.end()) {
            OpWeight = It->second;
          } else if (InProgress.count(Op) != 0) {
            OpWeight = 1;
          } else {
            const auto *OpInst = llvm::cast<llvm::Instruction>(Op);
            Stack.push_back({OpInst, 0, 1,
                             isDoubleWeightMaterializationCall(*OpInst)});
            InProgress.insert(OpInst);
            continue;
          }
          if (Top.DoubleOperands) {
            OpWeight = DoubleWeight(OpWeight);
          }
          Top.Weight = SaturatingAdd(Top.Weight, OpWeight);
          continue;
        }
        const llvm::Instruction *Done = Top.Inst;
        std::uint64_t Weight =
            std::min<std::uint64_t>(WeightCap, Top.Weight);
        Stack.pop_back();
        InProgress.erase(Done);
        if (IsMaterializationCandidate(*Done)) {
          // Once a subexpression is known to contain unresolved values or a
          // bare dynamic value it stays unmaterialized, so every ancestor's
          // valueExpr preview would re-expand the whole subtree.  Propagate
          // the verdict bottom-up and skip ancestors conservatively instead.
          bool OperandBlocked = false;
          for (const llvm::Value *Op : Done->operands()) {
            const auto *OpInst = llvm::dyn_cast<llvm::Instruction>(Op);
            if (OpInst != nullptr && Blocked.count(OpInst) != 0) {
              OperandBlocked = true;
              break;
            }
          }
          if (OperandBlocked) {
            Blocked.insert(Done);
          } else if (!Done->use_empty() &&
                     ((MultiUseMinWeight != 0 &&
                       Done->getNumUses() >= 2 &&
                       Weight >= MultiUseMinWeight) ||
                      (AnyUseMinWeight != 0 && Weight >= AnyUseMinWeight)) &&
                     DominatesAllUsers(*Done)) {
            // Do not materialize an expression containing unresolved values
            // or a bare dynamic value: it would assign bytes memory to
            // uint256 or mask a condition TODO.  High-weight children are
            // already materialized, so this preview stays constant-time.
            ExprPtr Preview = valueExpr(*Done);
            if (!containsUnresolvedValue(Preview) &&
                !containsBareDynamicValue(Preview)) {
              std::string Name;
              do {
                Name = "temp_" + std::to_string(TempCount++);
              } while (nameIsTaken(Name, ParameterTypes, ArgumentNames,
                                   StorageSlots) ||
                       !ReservedNames.insert(Name).second);
              MaterializedValues.emplace(Done, Name);
              HoistedNames.push_back(std::move(Name));
              Weight = 1;
            } else {
              Blocked.insert(Done);
            }
          }
        }
        Weights[Done] = Weight;
        if (!Stack.empty()) {
          Frame &Parent = Stack.back();
          std::uint64_t Contribution = Weight;
          if (Parent.DoubleOperands) {
            Contribution = DoubleWeight(Contribution);
          }
          Parent.Weight = SaturatingAdd(Parent.Weight, Contribution);
        }
      }
      };
      for (const llvm::BasicBlock &BB : F) {
        for (const llvm::Instruction &I : BB) {
          if (IsMaterializationCandidate(I)) {
            EnsureWeight(&I);
          }
        }
      }
    };
    MaterializePureDAG(16, 64);

    // Each phi merge gets a dephication variable (see PhiValueNameMap).  The
    // assignment targets and the merge's read both go through this name, so it
    // has to be declared like a materialized temporary.  Phis whose SSA name is
    // not a usable identifier, or that collide with an argument, a parameter or
    // a recovered storage variable, keep the previous by-name rendering.
    for (const llvm::BasicBlock &BB : F) {
      for (const llvm::Instruction &I : BB) {
        const auto *Phi = llvm::dyn_cast<llvm::PHINode>(&I);
        if (Phi == nullptr) {
          break;
        }
        if (!Phi->hasName()) {
          continue;
        }
        std::string Name = Phi->getName().str();
        if (!isIdentifierName(Name) ||
            nameIsTaken(Name, ParameterTypes, ArgumentNames, StorageSlots) ||
            !ReservedNames.insert(Name).second) {
          continue;
        }
        HoistedNames.push_back(Name);
        PhiValueNames.emplace(Phi, std::move(Name));
      }
    }

    // SSA values demoted back to memory by demoteSSA(): the value lives in an
    // i256 alloca and every read is a "<name>.reload" load.  Render the slot as
    // a local so values that crossed a merge point stay expressible.  Every
    // candidate starts addressable; the joint fixed point below drops slots
    // whose stores stay unresolved, propagating to the slots whose stores read
    // them (mutually dependent loop slots survive together).
    std::vector<std::pair<const llvm::Value *, std::string>> Pending;
    for (const llvm::BasicBlock &BB : F) {
      for (const llvm::Instruction &I : BB) {
        const auto *Alloca = llvm::dyn_cast<llvm::AllocaInst>(&I);
        if (Alloca == nullptr || !isDemotedSlotCandidate(*Alloca)) {
          continue;
        }
        std::string Name = demotedSlotLocalName(
            *Alloca, TempCount, ParameterTypes, ArgumentNames, StorageSlots,
            ReservedNames);
        DemotedValues.emplace(Alloca, Name);
        Pending.emplace_back(Alloca, std::move(Name));
      }
    }

    // Multi-word struct slots demoted to memory: each field becomes a
    // uint256 local named after the slot ("<base>_0".."<base>_{N-1}"), or a
    // temp_N when that name is unusable or already taken.
    std::vector<std::pair<const llvm::Value *, std::vector<std::string>>>
        PendingDemotedStructs;
    for (const llvm::BasicBlock &BB : F) {
      for (const llvm::Instruction &I : BB) {
        const auto *Alloca = llvm::dyn_cast<llvm::AllocaInst>(&I);
        if (Alloca == nullptr || !isDemotedStructSlotCandidate(*Alloca)) {
          continue;
        }
        const auto *StructTy =
            llvm::dyn_cast<llvm::StructType>(Alloca->getAllocatedType());
        if (StructTy == nullptr) {
          continue;
        }
        const unsigned FieldCount = StructTy->getNumElements();
        llvm::StringRef Base = Alloca->getName();
        Base.consume_back(".reg2mem");
        const std::string BaseStr = Base.str();
        const bool UsableBase =
            !BaseStr.empty() && isIdentifierName(BaseStr);
        std::vector<std::string> Names;
        Names.reserve(FieldCount);
        for (unsigned Index = 0; Index < FieldCount; ++Index) {
          std::string Name;
          if (UsableBase) {
            std::string Candidate = BaseStr + "_" + std::to_string(Index);
            if (isIdentifierName(Candidate) &&
                !nameIsTaken(Candidate, ParameterTypes, ArgumentNames,
                             StorageSlots) &&
                ReservedNames.insert(Candidate).second) {
              Name = std::move(Candidate);
            }
          }
          if (Name.empty()) {
            do {
              Name = "temp_" + std::to_string(TempCount++);
            } while (nameIsTaken(Name, ParameterTypes, ArgumentNames,
                                 StorageSlots) ||
                     !ReservedNames.insert(Name).second);
          }
          Names.push_back(std::move(Name));
        }
        auto &PendingEntry =
            PendingDemotedStructs.emplace_back(Alloca, std::move(Names));
        DemotedStructValues.emplace(Alloca, PendingEntry.second);
      }
    }

    // A call to a helper that returns several words is destructured into locals
    // at the call position ("(t0, t1) = helper(...);"): Solidity cannot project
    // a tuple inside an expression, so the extractvalue uses read the locals.
    // A helper call whose pointer arguments pass through a demoted slot only
    // becomes renderable once the demoted slots are known; collect every such
    // call while all slots are provisionally addressable, but defer its names
    // until the joint fixed point decides which entries survive.
    std::vector<std::pair<const llvm::Value *, std::vector<std::string>>>
        PendingStructReturns;
    for (const llvm::BasicBlock &BB : F) {
      for (const llvm::Instruction &I : BB) {
        const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
        if (Call == nullptr || !isMultiWordStructType(Call->getType()) ||
            !renderedHelperCallExpr(*Call).has_value()) {
          continue;
        }
        bool Destructured = false;
        for (const llvm::User *User : Call->users()) {
          if (llvm::isa<llvm::ExtractValueInst>(User)) {
            Destructured = true;
            break;
          }
        }
        if (!Destructured) {
          continue;
        }
        unsigned Count =
            llvm::cast<llvm::StructType>(Call->getType())->getNumElements();
        std::vector<std::string> Names;
        for (unsigned Index = 0; Index < Count; ++Index) {
          std::string Name;
          do {
            Name = "temp_" + std::to_string(TempCount++);
          } while (nameIsTaken(Name, ParameterTypes, ArgumentNames,
                               StorageSlots) ||
                   !ReservedNames.insert(Name).second);
          Names.push_back(std::move(Name));
        }
        auto &PendingEntry =
            PendingStructReturns.emplace_back(Call, std::move(Names));
        StructReturns.emplace(Call, PendingEntry.second);
      }
    }

    // Start with every slot addressable and every collected struct return
    // present, then shrink both tables jointly to a fixed point.  Dropping a
    // slot taints slots whose stores read it and calls whose arguments pass
    // through it; dropping a struct return can taint a slot whose store reads
    // the call's extractvalue.  Both tables only shrink, so this terminates with
    // the greatest mutually consistent subset.
    bool Changed = true;
    while (Changed) {
      Changed = false;
      for (auto It = DemotedValues.begin(); It != DemotedValues.end();) {
        if (demotedSlotStoresRecovered(*It->first)) {
          ++It;
          continue;
        }
        It = DemotedValues.erase(It);
        Changed = true;
      }
      for (auto It = DemotedStructValues.begin();
           It != DemotedStructValues.end();) {
        if (demotedStructSlotStoresRecovered(*It->first,
                                             It->second.size())) {
          ++It;
          continue;
        }
        It = DemotedStructValues.erase(It);
        Changed = true;
      }
      for (auto It = StructReturns.begin(); It != StructReturns.end();) {
        const auto *Call = llvm::cast<llvm::CallBase>(It->first);
        if (renderedHelperCallExpr(*Call).has_value()) {
          ++It;
          continue;
        }
        It = StructReturns.erase(It);
        Changed = true;
      }
    }
    for (const auto &Entry : PendingStructReturns) {
      if (StructReturns.count(Entry.first) == 0) {
        continue;
      }
      for (const std::string &Name : Entry.second) {
        HoistedNames.push_back(Name);
      }
    }
    for (const auto &Entry : Pending) {
      if (DemotedValues.count(Entry.first) != 0) {
        HoistedNames.push_back(Entry.second);
      }
    }
    for (const auto &Entry : PendingDemotedStructs) {
      if (DemotedStructValues.count(Entry.first) == 0) {
        continue;
      }
      for (const std::string &Name : Entry.second) {
        HoistedNames.push_back(Name);
      }
    }

    // Precompute once per block whether it contains a storage mutation, so the
    // cross-block RAW hazard BFS does not rescan every block on each pop.
    llvm::DenseMap<const llvm::BasicBlock *, bool> BlockHasStorageMutation;
    for (const llvm::BasicBlock &BB : F) {
      bool HasMutation = false;
      for (const llvm::Instruction &I : BB) {
        if (isStorageMutatingInstruction(I)) {
          HasMutation = true;
          break;
        }
      }
      BlockHasStorageMutation.try_emplace(&BB, HasMutation);
    }

    // Post-fixed-point materialization for values whose folding across
    // observable side effects would duplicate, drop or reorder side effects.
    // The previews must not populate the main ValueExprCache (created after
    // this block); a null cache scope guarantees the cache stays untouched.
    {
      ActiveValueExprCacheScope NoCacheScope(nullptr);
      auto AddMaterialized = [&](const llvm::Instruction &Inst) {
        if (MaterializedValues.count(&Inst) != 0) {
          return;
        }
        std::string Name;
        do {
          Name = "temp_" + std::to_string(TempCount++);
        } while (nameIsTaken(Name, ParameterTypes, ArgumentNames,
                             StorageSlots) ||
                 !ReservedNames.insert(Name).second);
        MaterializedValues.emplace(&Inst, Name);
        HoistedNames.push_back(std::move(Name));
      };

      // C1: external calls and CREATE must execute exactly once at their
      // definition point instead of being re-expanded at each use.
      for (const llvm::BasicBlock &BB : F) {
        for (const llvm::Instruction &I : BB) {
          const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
          if (Call == nullptr || !isExternalCallNeedingProtection(*Call) ||
              Call->use_empty() || MaterializedValues.count(Call) != 0) {
            continue;
          }
          if (isExternalCallInlineSafe(*Call, MaterializedValues)) {
            continue;
          }
          const bool CrossOrMultiUse = !core::onlyUsedInCurrentBlock(*Call);
          if (CrossOrMultiUse && !DominatesAllUsers(*Call)) {
            continue;
          }
          auto SavedIntrinsicUses = currentContext().IntrinsicUses;
          auto SavedAllocBases = currentContext().AllocBases;
          const unsigned SavedNextAllocBase =
              currentContext().NextAllocBase;
          ExprPtr Preview = valueExpr(*Call);
          bool PreviewValid = !containsUnresolvedValue(Preview) &&
                              !containsBareDynamicValue(Preview);
          currentContext().IntrinsicUses = std::move(SavedIntrinsicUses);
          currentContext().AllocBases = std::move(SavedAllocBases);
          currentContext().NextAllocBase = SavedNextAllocBase;
          if (!PreviewValid) {
            continue;
          }
          AddMaterialized(*Call);
        }
      }

      // C4: single-word rendered helper calls that would be delayed past an
      // intervening side-effecting intrinsic or rendered helper call.
      for (const llvm::BasicBlock &BB : F) {
        for (const llvm::Instruction &I : BB) {
          const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
          if (Call == nullptr || Call->use_empty() ||
              Call->getType()->isVoidTy() ||
              isMultiWordStructType(Call->getType()) ||
              !isRenderedHelperCall(*Call) ||
              MaterializedValues.count(Call) != 0) {
            continue;
          }
          if (core::onlyUsedInCurrentBlock(*Call) &&
              !hasInterveningSideEffectBeforeSoleUse(*Call) &&
              !isDroppedStoreSoleUser(*Call)) {
            continue;
          }
          const bool CrossOrMultiUse = !core::onlyUsedInCurrentBlock(*Call);
          if (CrossOrMultiUse && !DominatesAllUsers(*Call)) {
            continue;
          }
          auto SavedIntrinsicUses = currentContext().IntrinsicUses;
          auto SavedAllocBases = currentContext().AllocBases;
          const unsigned SavedNextAllocBase =
              currentContext().NextAllocBase;
          ExprPtr Preview = valueExpr(*Call);
          bool PreviewValid = !containsUnresolvedValue(Preview) &&
                              !containsBareDynamicValue(Preview);
          currentContext().IntrinsicUses = std::move(SavedIntrinsicUses);
          currentContext().AllocBases = std::move(SavedAllocBases);
          currentContext().NextAllocBase = SavedNextAllocBase;
          if (!PreviewValid) {
            continue;
          }
          AddMaterialized(*Call);
        }
      }

      // C3: storage reads that can be re-expanded after a storage mutation
      // must cache their value at the definition point.
      for (const llvm::BasicBlock &BB : F) {
        for (const llvm::Instruction &I : BB) {
          const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
          if (Call == nullptr || !isStorageReadCall(*Call) ||
              Call->use_empty() || !Call->getType()->isIntegerTy(256) ||
              MaterializedValues.count(Call) != 0) {
            continue;
          }
          if (!DT.isReachableFromEntry(Call->getParent())) {
            continue;
          }
          if (!storageReadHasHazard(*Call, MaterializedValues,
                                    BlockHasStorageMutation)) {
            continue;
          }
          const bool CrossOrMultiUse = !core::onlyUsedInCurrentBlock(*Call);
          if (CrossOrMultiUse && !DominatesAllUsers(*Call)) {
            continue;
          }
          auto SavedIntrinsicUses = currentContext().IntrinsicUses;
          auto SavedAllocBases = currentContext().AllocBases;
          const unsigned SavedNextAllocBase =
              currentContext().NextAllocBase;
          ExprPtr Preview = valueExpr(*Call);
          bool PreviewValid = !containsUnresolvedValue(Preview) &&
                              !containsBareDynamicValue(Preview);
          currentContext().IntrinsicUses = std::move(SavedIntrinsicUses);
          currentContext().AllocBases = std::move(SavedAllocBases);
          currentContext().NextAllocBase = SavedNextAllocBase;
          if (!PreviewValid) {
            continue;
          }
          AddMaterialized(*Call);
        }
      }

      // C6: a load from a demoted SSA slot whose value flows to a later store
      // to the same slot must snapshot the old slot value at the load point.
      // Otherwise the store clobbers the slot and every rendered use of the
      // load observes the new value (e.g. a do-while double increment or a
      // parallel phi overwrite).
      std::map<const llvm::AllocaInst *,
               llvm::SmallPtrSet<const llvm::BasicBlock *, 8>>
          SlotWriteBlocks;
      for (const auto &Entry : DemotedValues) {
        const auto *Slot = llvm::dyn_cast<llvm::AllocaInst>(Entry.first);
        if (Slot == nullptr) {
          continue;
        }
        for (const llvm::BasicBlock &BB : F) {
          for (const llvm::Instruction &I : BB) {
            if (isConcreteStoreToSlot(I, *Slot)) {
              SlotWriteBlocks[Slot].insert(&BB);
              break;
            }
          }
        }
      }
      for (const llvm::BasicBlock &BB : F) {
        if (!DT.isReachableFromEntry(&BB)) {
          continue;
        }
        for (const llvm::Instruction &I : BB) {
          const auto *Load = llvm::dyn_cast<llvm::LoadInst>(&I);
          if (Load == nullptr) {
            continue;
          }
          const auto *Slot =
              llvm::dyn_cast<llvm::AllocaInst>(Load->getPointerOperand());
          if (Slot == nullptr || DemotedValues.count(Slot) == 0 ||
              Load->use_empty() || MaterializedValues.count(Load) != 0) {
            continue;
          }
          auto WriteIt = SlotWriteBlocks.find(Slot);
          if (WriteIt == SlotWriteBlocks.end() || WriteIt->second.empty()) {
            continue;
          }
          if (!demotedLoadHasWriteHazard(*Load, *Slot, MaterializedValues,
                                         WriteIt->second)) {
            continue;
          }
          const bool CrossOrMultiUse = !core::onlyUsedInCurrentBlock(*Load);
          if (CrossOrMultiUse && !DominatesAllUsers(*Load)) {
            continue;
          }
          auto SavedIntrinsicUses = currentContext().IntrinsicUses;
          auto SavedAllocBases = currentContext().AllocBases;
          const unsigned SavedNextAllocBase =
              currentContext().NextAllocBase;
          auto SavedAllocState = saveAllocLocalState();
          ExprPtr Preview;
          if (Load->getType()->isPointerTy()) {
            if (std::optional<ExprPtr> Addr =
                    allocPointerAddressExpr(Load)) {
              Preview = std::move(*Addr);
            }
          } else {
            Preview = valueExpr(*Load);
          }
          bool PreviewValid =
              Preview != nullptr && !containsUnresolvedValue(Preview) &&
              !containsBareDynamicValue(Preview);
          currentContext().IntrinsicUses = std::move(SavedIntrinsicUses);
          currentContext().AllocBases = std::move(SavedAllocBases);
          currentContext().NextAllocBase = SavedNextAllocBase;
          restoreAllocLocalState(std::move(SavedAllocState));
          if (!PreviewValid) {
            continue;
          }
          AddMaterialized(*Load);
        }
      }

      // C5: the pre-fixed-point pure-DAG pass could not materialize a shared
      // expression whose preview referenced a struct-return extractvalue or a
      // demoted slot (neither was named yet).  Re-run at a high threshold now
      // that StructReturns/DemotedValues are final, so repeated subexpressions
      // are cached once instead of being expanded at every use.
      // Previews may allocate symbolic alloc-base IDs; keep those speculative
      // assignments from renumbering the actual render below.
      auto SavedAllocBases = currentContext().AllocBases;
      const unsigned SavedNextAllocBase = currentContext().NextAllocBase;
      auto SavedIntrinsicUses = currentContext().IntrinsicUses;
      MaterializePureDAG(/*MultiUseMinWeight=*/64, /*AnyUseMinWeight=*/0);
      currentContext().AllocBases = std::move(SavedAllocBases);
      currentContext().NextAllocBase = SavedNextAllocBase;
      currentContext().IntrinsicUses = std::move(SavedIntrinsicUses);
    }
  }
  std::set<std::string> TempNameReserved;
  for (const auto &Entry : MaterializedValues) {
    TempNameReserved.insert(Entry.second);
  }
  for (const auto &Entry : PhiValueNames) {
    TempNameReserved.insert(Entry.second);
  }
  for (const auto &Entry : StructReturns) {
    for (const std::string &Name : Entry.second) {
      TempNameReserved.insert(Name);
    }
  }
  for (const auto &Entry : DemotedValues) {
    TempNameReserved.insert(Entry.second);
  }
  for (const auto &Entry : DemotedStructValues) {
    for (const std::string &Name : Entry.second) {
      TempNameReserved.insert(Name);
    }
  }
  for (const std::string &Name : HoistedNames) {
    TempNameReserved.insert(Name);
  }
  unsigned NextTempIndex = 0;
  currentContext().ReservedTempNames = &TempNameReserved;
  currentContext().NextTempIndex = &NextTempIndex;

  // Function-level allocation locals (mem_N) for calloc/calloc_unbounded
  // bases actually referenced by the rendered body.  The scope stays active
  // through the final render so every use of the same allocation resolves to
  // the same local initialized once at the allocation's definition point.
  AllocLocalMap AllocLocals;
  std::set<std::string> AllocReservedNames(HoistedNames.begin(),
                                           HoistedNames.end());
  std::vector<std::string> AllocLocalNames;
  unsigned NextAllocLocalIndex = 0;
  AllocLocalScope AllocScope(&AllocLocals, &AllocReservedNames,
                             &AllocLocalNames, &NextAllocLocalIndex);

  // Precompute the stores already consumed by high-level return/event/revert
  // formatters.  They must not be re-emitted as raw mstore/mstore8 side
  // effects.  The previews run against throwaway state and are rolled back.
  std::set<const llvm::StoreInst *> ConsumedHighLevelStores;
  llvm::SmallPtrSet<const llvm::CallBase *, 16> HighLevelReturns;
  llvm::SmallPtrSet<const llvm::CallBase *, 16> HighLevelReverts;
  {
    std::unordered_map<const llvm::Value *, ExprPtr> ScratchCache;
    ActiveValueExprCacheScope ScratchScope(&ScratchCache);
    auto SavedIntrinsicUses = currentContext().IntrinsicUses;
    auto SavedAllocBases = currentContext().AllocBases;
    const unsigned SavedNextAllocBase = currentContext().NextAllocBase;
    auto SavedAllocState = saveAllocLocalState();
    for (const llvm::BasicBlock &BB : F) {
      for (const llvm::Instruction &I : BB) {
        const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
        if (Call != nullptr) {
          if (const llvm::Function *Callee = Call->getCalledFunction()) {
            llvm::StringRef Name = Callee->getName();
            if (Name == "evm_return") {
              std::set<const llvm::StoreInst *> Tmp;
              bool HighLevel =
                  formatMultiWordReturn(*Call, &Tmp).has_value();
              if (!HighLevel &&
                  formatSingleWordReturn(*Call, &Tmp).has_value()) {
                HighLevel = true;
              }
              if (HighLevel) {
                HighLevelReturns.insert(Call);
                ConsumedHighLevelStores.insert(Tmp.begin(), Tmp.end());
              }
            }
          }
        }
        if (std::optional<std::string> Kind =
                getStringMetadata(I, "notdec.solidity.revert")) {
          std::set<const llvm::StoreInst *> Tmp;
          Statement Stmt = formatRevertStatement(I, *Kind, &Tmp);
          if (isHighLevelRevertStatement(Stmt)) {
            if (Call != nullptr) {
              HighLevelReverts.insert(Call);
            }
            ConsumedHighLevelStores.insert(Tmp.begin(), Tmp.end());
          }
        }
        if (std::optional<std::string> Kind =
                getStringMetadata(I, "notdec.solidity.event")) {
          std::set<const llvm::StoreInst *> Tmp;
          Statement EventStmt = formatEventStatement(I, *Kind, &Tmp);
          (void)EventStmt;
          ConsumedHighLevelStores.insert(Tmp.begin(), Tmp.end());
        }
      }
    }
    restoreAllocLocalState(std::move(SavedAllocState));
    currentContext().IntrinsicUses = std::move(SavedIntrinsicUses);
    currentContext().AllocBases = std::move(SavedAllocBases);
    currentContext().NextAllocBase = SavedNextAllocBase;
  }
  EscapedMemoryInfo EscapedMemory =
      computeEscapedMemoryInfo(F, HighLevelReturns, HighLevelReverts);
  std::unordered_map<const llvm::Value *, ExprPtr> ValueExprCache;
  ActiveValueExprCacheScope CacheScope(&ValueExprCache);
  std::vector<Payload> Payloads;
  // Every payload a block produces for one instruction inherits that
  // instruction's structural key, including the statements that take one of the
  // "continue" paths below: the destructor runs on all of them, so the tagging
  // does not have to be repeated at each addPayload() call site.
  class InstructionPayloadKeys {
  public:
    InstructionPayloadKeys(std::vector<PayloadRef> &Out,
                           std::map<std::size_t, std::size_t> &Keys,
                           structuring::StructuralKeyCache &Cache,
                           const llvm::Value *V)
        : Out(Out), Keys(Keys), Cache(Cache), V(V), Start(Out.size()) {}

    ~InstructionPayloadKeys() {
      if (V == nullptr) {
        return;
      }
      // A synthesized bare `return;` for `ret void` must not inherit a
      // structural key: StructuralKeyCache has no ReturnInst branch, so a
      // void return key would collide with void StoreInst payloads.  Leave it
      // untagged so consumers fall back to payload-origin equality.
      if (const auto *Ret = llvm::dyn_cast<llvm::ReturnInst>(V);
          Ret != nullptr && Ret->getReturnValue() == nullptr) {
        return;
      }
      for (std::size_t I = Start; I < Out.size(); ++I) {
        Keys.emplace(Out[I].Id, Cache.key(V));
      }
    }

  private:
    std::vector<PayloadRef> &Out;
    std::map<std::size_t, std::size_t> &Keys;
    structuring::StructuralKeyCache &Cache;
    const llvm::Value *V;
    std::size_t Start;
  };

  class SolidityPayloadProvider : public LLVMFunctionCFGBuilder::PayloadProvider {
  public:
    SolidityPayloadProvider(std::vector<Payload> &Payloads,
                            const llvm::BasicBlock &EntryBlock,
                            const std::vector<std::string> &HoistedNames,
                            const MaterializedValueMap &MaterializedValues,
                            const PhiValueNameMap &PhiValueNames,
                            const StructReturnValueMap &StructReturns,
                            const std::set<const llvm::StoreInst *>
                                &ConsumedStoreSet,
                            const EscapedMemoryInfo &EscapedMemory)
        : Payloads(Payloads), EntryBlock(EntryBlock),
          HoistedNames(HoistedNames), MaterializedValues(MaterializedValues),
          PhiValueNames(PhiValueNames), StructReturns(StructReturns),
          ConsumedStoreSet(ConsumedStoreSet), EscapedMemory(EscapedMemory) {}

    void collectStatements(const llvm::BasicBlock &BB,
                           std::vector<PayloadRef> &Out) override {
      // Cached values are declared at the top of the function (see readBody)
      // so their scope covers every later block and dephication copy.
      if (&BB == &EntryBlock) {
        for (const std::string &Name : HoistedNames) {
          Out.push_back(addPayload(
              Payloads,
              makeStmt(VariableDeclarationStatement{
                  std::vector<std::optional<VariableDeclaration>>{
                      VariableDeclaration{TypeRef{"uint256"}, "", Name}},
                  nullptr})));
        }
      }
      for (const llvm::Instruction &I : BB) {
        InstructionPayloadKeys PayloadKeysScope(Out, PayloadKeys, StructKeys, &I);
        if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I)) {
          const llvm::Function *Callee = Call->getCalledFunction();
          if (Callee != nullptr &&
              Callee->getName().starts_with(
                  "notdec_solidity_rewrite_checked_")) {
            continue;
          }
        }
        // A multi-word helper call is destructured where it is evaluated; the
        // extractvalue uses below read the locals it assigned.
        if (const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&I)) {
          // A write into a demoted SSA slot is an ordinary assignment to the
          // local that slot was rendered as.  Every other store is left to the
          // dedicated matchers (return buffers, ABI decode, escapes).
          if (const std::string *Slot =
                  demotedSlotName(Store->getPointerOperand())) {
            if (llvm::isa<llvm::UndefValue, llvm::PoisonValue>(
                    Store->getValueOperand())) {
              continue;
            }
            ExprPtr Value;
            if (Store->getValueOperand()->getType()->isPointerTy()) {
              auto Addr = allocPointerAddressExpr(Store->getValueOperand());
              Value = Addr ? std::move(*Addr)
                           : makeExpr(UnresolvedValueExpr{"ptr"});
            } else {
              Value = wordOperandExpr(valueExpr(*Store->getValueOperand()),
                                      *Store->getValueOperand());
            }
            Out.push_back(addPayload(
                Payloads,
                makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
                    makeExpr(IdentifierExpr{*Slot}), "=", std::move(Value)})})));
            continue;
          }
          // A write into a demoted multi-word struct slot expands to one
          // assignment per field.  Never let it fall through to raw mstore.
          if (const std::vector<std::string> *Names =
                  demotedStructSlotNames(Store->getPointerOperand())) {
            if (!llvm::isa<llvm::UndefValue, llvm::PoisonValue>(
                    Store->getValueOperand())) {
              std::optional<std::vector<ExprPtr>> Values =
                  multiWordReturnElements(*Store->getValueOperand(),
                                          Names->size());
              if (Values) {
                for (std::size_t I = 0; I < Names->size(); ++I) {
                  Out.push_back(addPayload(
                      Payloads,
                      makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
                          makeExpr(IdentifierExpr{(*Names)[I]}), "=",
                          std::move((*Values)[I])})})));
                }
              }
            }
            continue;
          }
          // A low-level memory store with a real consumer (call/create/sha3/
          // copy/return/revert/log/mload/helper argument) is restored as a
          // raw __evm_mstore/__evm_mstore8, unless a high-level formatter
          // already consumed it.  The EVM free-memory pointer slot 0x40 is
          // never replayed: Solidity manages that slot itself.
          if (llvm::isa<llvm::UndefValue, llvm::PoisonValue>(
                  Store->getValueOperand())) {
            continue;
          }
          const llvm::Value *StorePtr = Store->getPointerOperand();
          std::optional<llvm::APInt> ConstPtr =
              constantIntToPtrValue(StorePtr);
          bool WritesFreeMemorySlot =
              ConstPtr.has_value() && ConstPtr->getActiveBits() <= 64 &&
              ConstPtr->getZExtValue() == 64;
          if (!WritesFreeMemorySlot) {
            const llvm::Value *Offset = memoryOffsetOfPointer(
                StorePtr->stripPointerCasts());
            if (Offset != nullptr) {
              std::optional<llvm::APInt> OffsetCI =
                  constantIntValue(Offset);
              WritesFreeMemorySlot =
                  OffsetCI.has_value() &&
                  OffsetCI->getActiveBits() <= 64 &&
                  OffsetCI->getZExtValue() == 64;
            }
          }
          if (WritesFreeMemorySlot) {
            continue;
          }
          if (ConsumedStoreSet.count(Store) != 0 &&
              !storeSharesLowLevelConsumer(StorePtr, EscapedMemory)) {
            continue;
          }
          if (!storeBaseIsEscaped(StorePtr, EscapedMemory)) {
            continue;
          }
          const llvm::Value *StoreValue = Store->getValueOperand();
          const bool IsWordStore = StoreValue->getType()->isIntegerTy(256);
          const bool IsByteStore = StoreValue->getType()->isIntegerTy(8);
          if (!IsWordStore && !IsByteStore) {
            continue;
          }
          {
            auto SavedIntrinsicUses = currentContext().IntrinsicUses;
            auto SavedAllocBases = currentContext().AllocBases;
            const unsigned SavedNextAllocBase =
                currentContext().NextAllocBase;
            auto SavedAllocState = saveAllocLocalState();
            std::optional<ExprPtr> OffsetExpr =
                memoryAddressExpr(StorePtr);
            ExprPtr ValueExpr = wordOperandExpr(
                valueExpr(*StoreValue), *StoreValue);
            bool OffsetIsFreeMemorySlot = false;
            if (OffsetExpr.has_value() && *OffsetExpr != nullptr) {
              if (const auto *Literal =
                      std::get_if<LiteralExpr>(&(*OffsetExpr)->Node)) {
                OffsetIsFreeMemorySlot =
                    Literal->SubDenomination.empty() &&
                    Literal->Text == "64";
              }
            }
            if (!OffsetExpr.has_value() ||
                OffsetIsFreeMemorySlot ||
                containsUnresolvedValue(*OffsetExpr) ||
                containsBareDynamicValue(*OffsetExpr) ||
                containsUnresolvedValue(ValueExpr) ||
                containsBareDynamicValue(ValueExpr)) {
              restoreAllocLocalState(std::move(SavedAllocState));
              currentContext().IntrinsicUses =
                  std::move(SavedIntrinsicUses);
              currentContext().AllocBases = std::move(SavedAllocBases);
              currentContext().NextAllocBase = SavedNextAllocBase;
              continue;
            }
            const char *Intrinsic =
                IsByteStore ? "__evm_mstore8" : "__evm_mstore";
            recordIntrinsicUse(Intrinsic);
            Out.push_back(addPayload(
                Payloads,
                makeStmt(ExpressionStatement{makeExpr(CallExpr{
                    makeExpr(IdentifierExpr{Intrinsic}),
                    {std::move(*OffsetExpr), std::move(ValueExpr)},
                    {}})})));
          }
          continue;
        }
        if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I)) {
          auto StructIt = StructReturns.find(Call);
          if (StructIt != StructReturns.end()) {
            if (std::optional<ExprPtr> CallExpr =
                    renderedHelperCallExpr(*Call)) {
              std::vector<ExprPtr> Targets;
              Targets.reserve(StructIt->second.size());
              for (const std::string &Name : StructIt->second) {
                Targets.push_back(makeExpr(IdentifierExpr{Name}));
              }
              Out.push_back(addPayload(
                  Payloads,
                  makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
                      makeExpr(TupleExpr{std::move(Targets)}), "=",
                      std::move(*CallExpr)})})));
              continue;
            }
          }
        }
        // A cached helper call is assigned to its local at the definition
        // position; the call is not repeated at its use sites.  The
        // initializer must be the call itself: valueExpr() would return the
        // local that is being assigned.
        if (auto It = MaterializedValues.find(&I);
            It != MaterializedValues.end()) {
          ExprPtr Initializer;
          bool RenderedHelper = false;
          if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I)) {
            if (std::optional<ExprPtr> CallExpr = renderedHelperCallExpr(*Call)) {
              Initializer = std::move(*CallExpr);
              RenderedHelper = true;
            }
          }
          if (!RenderedHelper) {
            SkipMaterializedValueScope SkipScope(&I);
            if (llvm::isa<llvm::LoadInst>(&I) &&
                I.getType()->isPointerTy()) {
              if (std::optional<ExprPtr> Addr =
                      allocPointerAddressExpr(&I)) {
                Initializer = std::move(*Addr);
              } else {
                Initializer = makeExpr(UnresolvedValueExpr{"ptr"});
              }
            } else {
              Initializer = wordOperandExpr(valueExpr(I), I);
            }
          }
          Out.push_back(addPayload(
              Payloads,
              makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
                  makeExpr(IdentifierExpr{It->second}), "=",
                  std::move(Initializer)})})));
          continue;
        }
        if (const auto *Ret = llvm::dyn_cast<llvm::ReturnInst>(&I)) {
          if (const llvm::Value *Value = Ret->getReturnValue()) {
            if (std::optional<ExprPtr> Tuple = multiWordReturnExpr(*Value)) {
              Out.push_back(addPayload(
                  Payloads, makeStmt(ReturnStatement{std::move(*Tuple)})));
            } else {
              Out.push_back(addPayload(
                  Payloads,
                  makeStmt(ReturnStatement{
                      wordReturnExpr(valueExpr(*Value, "ret"), *Value)})));
            }
          } else if (isVoidSolidityFunction(currentContext().ReturnTypes)) {
            const Statement *LastStatement = nullptr;
            for (auto It = Out.rbegin(); It != Out.rend(); ++It) {
              const Statement *Candidate = payloadStatement(Payloads, *It);
              if (Candidate != nullptr &&
                  !std::holds_alternative<CommentStatement>(
                      Candidate->Node)) {
                LastStatement = Candidate;
                break;
              }
            }
            if (LastStatement == nullptr ||
                !isUnconditionalExitStatement(*LastStatement)) {
              Out.push_back(addPayload(
                  Payloads, makeStmt(ReturnStatement{nullptr})));
            }
          }
          continue;
        }
        if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I)) {
          if (const llvm::Function *Callee = Call->getCalledFunction()) {
            llvm::StringRef Name = Callee->getName();
            if (Name == "calloc" || Name == "calloc_unbounded") {
              if (const std::string *LocalName = allocLocalName(Call)) {
                if (Name == "calloc_unbounded") {
                  recordIntrinsicUse("__evm_mload");
                  Out.push_back(addPayload(
                      Payloads,
                      makeStmt(VariableDeclarationStatement{
                          std::vector<std::optional<VariableDeclaration>>{
                              VariableDeclaration{TypeRef{"uint256"}, "",
                                                  *LocalName}},
                          makeExpr(CallExpr{
                              makeExpr(IdentifierExpr{"__evm_mload"}),
                              {makeExpr(LiteralExpr{"64", ""})}, {}})})));
                } else {
                  // Recompute the allocation extent at the definition point.
                  // The name only exists when the preview succeeded, so this
                  // must render; on the defensive failure path keep the
                  // declaration zero-initialized rather than emitting invalid
                  // code.
                  std::optional<ExprPtr> SizeExpr =
                      allocationSizeExpr(*Call);
                  ExprPtr SizeInitializer;
                  if (SizeExpr.has_value() &&
                      !containsUnresolvedValue(*SizeExpr) &&
                      !containsBareDynamicValue(*SizeExpr)) {
                    SizeInitializer = std::move(*SizeExpr);
                  } else {
                    SizeInitializer =
                        makeExpr(LiteralExpr{"256", ""});
                  }
                  recordIntrinsicUse("__evm_alloc");
                  Out.push_back(addPayload(
                      Payloads,
                      makeStmt(VariableDeclarationStatement{
                          std::vector<std::optional<VariableDeclaration>>{
                              VariableDeclaration{TypeRef{"uint256"}, "",
                                                  *LocalName}},
                          makeExpr(CallExpr{
                              makeExpr(IdentifierExpr{"__evm_alloc"}),
                              {std::move(SizeInitializer)}, {}})})));
                }
              }
              continue;
            }
            if (Name == "notdec_evm_finalize_alloc" &&
                Call->arg_size() == 2) {
              const llvm::Value *BasePtr = Call->getArgOperand(0);
              if (const auto *PtrToInt =
                      llvm::dyn_cast<llvm::PtrToIntInst>(BasePtr)) {
                BasePtr = PtrToInt->getOperand(0);
              }
              BasePtr = BasePtr->stripPointerCasts();
              if (const std::string *LocalName = allocLocalName(BasePtr)) {
                auto SavedIntrinsicUses = currentContext().IntrinsicUses;
                auto SavedAllocBases = currentContext().AllocBases;
                const unsigned SavedNextAllocBase =
                    currentContext().NextAllocBase;
                auto SavedAllocState = saveAllocLocalState();
                ExprPtr SizeExpr = wordOperandExpr(
                    valueExpr(*Call->getArgOperand(1)),
                    *Call->getArgOperand(1));
                if (!containsUnresolvedValue(SizeExpr) &&
                    !containsBareDynamicValue(SizeExpr)) {
                  recordIntrinsicUse("__evm_finalize_alloc");
                  Out.push_back(addPayload(
                      Payloads,
                      makeStmt(ExpressionStatement{makeExpr(CallExpr{
                          makeExpr(IdentifierExpr{"__evm_finalize_alloc"}),
                          {makeExpr(IdentifierExpr{*LocalName}),
                           std::move(SizeExpr)},
                          {}})})));
                } else {
                  restoreAllocLocalState(std::move(SavedAllocState));
                  currentContext().IntrinsicUses =
                      std::move(SavedIntrinsicUses);
                  currentContext().AllocBases = std::move(SavedAllocBases);
                  currentContext().NextAllocBase = SavedNextAllocBase;
                }
              }
              continue;
            }
            if (std::optional<ExprPtr> Copy =
                    evmCopyEscapeExpr(*Call)) {
              Out.push_back(addPayload(
                  Payloads,
                  makeStmt(ExpressionStatement{std::move(*Copy)})));
              continue;
            }
          }
          if (std::optional<Statement> Destroy = formatSelfDestruct(*Call)) {
            Out.push_back(addPayload(Payloads, std::move(*Destroy)));
            continue;
          }
          if (std::optional<Statement> Store = formatStorageStore(*Call)) {
            Out.push_back(addPayload(Payloads, std::move(*Store)));
            continue;
          }
          if (std::optional<Statement> Store =
                  formatStorageStoreEscape(*Call)) {
            Out.push_back(addPayload(Payloads, std::move(*Store)));
            continue;
          }
          // A CALL whose success flag nobody reads still has side effects; emit
          // it as a statement instead of dropping the call.
          if (std::optional<ExprPtr> CallEscape = evmCallEscapeExpr(*Call);
              CallEscape.has_value() && Call->use_empty()) {
            Out.push_back(addPayload(
                Payloads, makeStmt(ExpressionStatement{std::move(*CallEscape)})));
            continue;
          }
          if (Call->use_empty()) {
            auto SavedIntrinsicUses = currentContext().IntrinsicUses;
            auto SavedAllocBases = currentContext().AllocBases;
            const unsigned SavedNextAllocBase =
                currentContext().NextAllocBase;
            auto SavedAllocState = saveAllocLocalState();
            auto RestorePreviewState = [&]() {
              restoreAllocLocalState(std::move(SavedAllocState));
              currentContext().IntrinsicUses =
                  std::move(SavedIntrinsicUses);
              currentContext().AllocBases = std::move(SavedAllocBases);
              currentContext().NextAllocBase = SavedNextAllocBase;
            };
            if (std::optional<ExprPtr> BuiltinEscape =
                    evmBuiltinEscapeExpr(*Call)) {
              if (isSideEffectingEvmIntrinsic(*Call)) {
                Out.push_back(addPayload(
                    Payloads,
                    makeStmt(ExpressionStatement{std::move(*BuiltinEscape)})));
                continue;
              }
              // A dead read-only builtin query has no observable effect.
              // Omit it and drop any speculative intrinsic/alloc use recorded
              // while previewing it.
              RestorePreviewState();
              continue;
            }
            // Not a dead builtin escape; discard any speculative state from
            // the failed preview and let the remaining formatters run.
            RestorePreviewState();
          }
          if (std::optional<std::vector<Statement>> Returns =
                  formatMultiWordReturn(*Call)) {
            for (Statement &Return : *Returns) {
              Out.push_back(addPayload(Payloads, std::move(Return)));
            }
            continue;
          }
          if (std::optional<Statement> Return =
                  formatSingleWordReturn(*Call)) {
            Out.push_back(addPayload(Payloads, std::move(*Return)));
            continue;
          }
          if (std::optional<Statement> Return =
                  formatDynamicStringBytesReturn(*Call)) {
            Out.push_back(addPayload(Payloads, std::move(*Return)));
            continue;
          }
          if (std::optional<Statement> Return =
                  formatRawReturnEscape(*Call)) {
            Out.push_back(addPayload(Payloads, std::move(*Return)));
            continue;
          }
          // Side-effect-only helper calls (void result, or a result nobody
          // reads) still have to be emitted as a statement.
          {
            auto SavedIntrinsicUses = currentContext().IntrinsicUses;
            auto SavedAllocBases = currentContext().AllocBases;
            const unsigned SavedNextAllocBase = currentContext().NextAllocBase;
            auto SavedAllocState = saveAllocLocalState();
            if (std::optional<ExprPtr> HelperCall =
                    renderedHelperCallExpr(*Call);
                HelperCall.has_value() &&
                (Call->getType()->isVoidTy() || Call->use_empty())) {
              Out.push_back(addPayload(
                  Payloads,
                  makeStmt(ExpressionStatement{std::move(*HelperCall)})));
              continue;
            }
            // The call was only a preview (its result is consumed elsewhere,
            // e.g. as a high-level revert length): discard allocation locals
            // and intrinsic uses it reserved.
            restoreAllocLocalState(std::move(SavedAllocState));
            currentContext().IntrinsicUses = std::move(SavedIntrinsicUses);
            currentContext().AllocBases = std::move(SavedAllocBases);
            currentContext().NextAllocBase = SavedNextAllocBase;
          }
          // A non-void external call whose only user is a dropped store (any
          // store outside the demoted-slot map) must still execute once.
          if (isExternalCallNeedingProtection(*Call) &&
              isDroppedStoreSoleUser(*Call)) {
            std::optional<ExprPtr> Escape = evmCallEscapeExpr(*Call);
            if (!Escape) {
              Escape = evmBuiltinEscapeExpr(*Call);
            }
            if (Escape.has_value()) {
              Out.push_back(addPayload(
                  Payloads,
                  makeStmt(ExpressionStatement{std::move(*Escape)})));
              continue;
            }
          }
        }
        if (std::optional<std::string> Kind =
                getStringMetadata(I, "notdec.solidity.revert")) {
          Out.push_back(addPayload(
              Payloads, formatRevertStatement(I, *Kind)));
          continue;
        }
        if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
            Call != nullptr && isEvmRevertCall(*Call)) {
          if (std::optional<Statement> Escape =
                  formatEvmRevertEscape(*Call)) {
            Out.push_back(addPayload(Payloads, std::move(*Escape)));
          } else {
            Out.push_back(addPayload(
                Payloads,
                makeStmt(RevertStatement{nullptr, {}, "unannotated_revert"})));
          }
          continue;
        }
        if (std::optional<std::string> Kind =
                getStringMetadata(I, "notdec.solidity.event")) {
          Out.push_back(addPayload(
              Payloads, formatEventStatement(I, *Kind)));
        }
      }
    }

    PayloadRef getCondition(const llvm::Value &V,
                            llvm::StringRef FallbackName) override {
      if (ExprPtr Condition = valueExpr(V)) {
        if (!containsUnresolvedValue(Condition) &&
            !containsBareDynamicValue(Condition)) {
          PayloadRef Ref = addPayload(Payloads, Expression{*Condition});
          if (currentContext().PayloadRootRoles != nullptr) {
            (*currentContext().PayloadRootRoles)[Ref.Id] =
                exprRoleOf(Condition.get());
          }
          PayloadKeys.emplace(Ref.Id, StructKeys.key(&V));
          return Ref;
        }
        if (std::getenv("NOTDEC_COND_DEBUG") != nullptr) {
          std::vector<std::string> Texts;
          collectUnresolvedTexts(Condition, Texts);
          llvm::errs() << "[condition-todo] " << llvmValueDebugName(V, FallbackName)
                       << " <-";
          for (const std::string &Text : Texts) {
            llvm::errs() << " " << Text;
          }
          llvm::errs() << "\n";
        }
      }
      PayloadRef Ref = addPayload(
          Payloads,
          Expression{TodoConditionExpr{llvmValueDebugName(V, FallbackName)}});
      PayloadKeys.emplace(Ref.Id, StructKeys.key(&V));
      return Ref;
    }

    PayloadRef getSwitchCase(const llvm::ConstantInt &V) override {
      llvm::SmallString<32> Text;
      V.getValue().toString(Text, 10, /*isSigned=*/false);
      PayloadRef Ref =
          addPayload(Payloads, Expression{LiteralExpr{Text.str().str(), ""}});
      PayloadKeys.emplace(Ref.Id, StructKeys.key(&V));
      return Ref;
    }

    PayloadRef getPhiAssignment(const llvm::PHINode &Phi,
                                const llvm::Value &IncomingValue,
                                llvm::StringRef PhiName,
                                llvm::StringRef IncomingName) override {
      (void)IncomingValue;
      // The target is the phi's declared dephication variable when one was
      // reserved; otherwise keep the raw SSA name exactly as before.
      auto Target = PhiValueNames.find(&Phi);
      std::string TargetName =
          Target == PhiValueNames.end() ? PhiName.str() : Target->second;
      return addPayload(
          Payloads,
          makeStmt(ExpressionStatement{
              makeExpr(AssignmentExpr{
                  makeExpr(IdentifierExpr{TargetName}), "=",
                  makeExpr(IdentifierExpr{IncomingName.str()})})}));
    }

  private:
    std::vector<Payload> &Payloads;
    const llvm::BasicBlock &EntryBlock;
    const std::vector<std::string> &HoistedNames;
    const MaterializedValueMap &MaterializedValues;
    const PhiValueNameMap &PhiValueNames;
    const StructReturnValueMap &StructReturns;
    const std::set<const llvm::StoreInst *> &ConsumedStoreSet;
    const EscapedMemoryInfo &EscapedMemory;
    // Structural keys for the payloads this function rendered, handed to the
    // CFG so the deoptimization passes can match copies by structure.
    structuring::StructuralKeyCache StructKeys;
    std::map<std::size_t, std::size_t> PayloadKeys;
  };

  // Discovery pass: render every block's statements and branch conditions into
  // throwaway payloads so allocBaseForPointer discovers exactly the calloc /
  // calloc_unbounded allocations the final body references.  Transient
  // intrinsic/alloc-base state is rolled back, while the mem_N local mapping
  // persists for the final render (its declarations are hoisted atomically).
  {
    std::vector<Payload> DiscoveryPayloads;
    std::unordered_map<const llvm::Value *, ExprPtr> DiscoveryCache;
    ActiveValueExprCacheScope DiscoveryScope(&DiscoveryCache);
    auto SavedIntrinsicUses = currentContext().IntrinsicUses;
    auto SavedAllocBases = currentContext().AllocBases;
    const unsigned SavedNextAllocBase = currentContext().NextAllocBase;
    SolidityPayloadProvider DiscoveryProvider(
        DiscoveryPayloads, F.getEntryBlock(), HoistedNames,
        MaterializedValues, PhiValueNames, StructReturns,
        ConsumedHighLevelStores, EscapedMemory);
    for (const llvm::BasicBlock &BB : F) {
      if (!DT.isReachableFromEntry(&BB)) {
        continue;
      }
      std::vector<PayloadRef> DummyStatements;
      DiscoveryProvider.collectStatements(BB, DummyStatements);
      const llvm::Instruction *Term = BB.getTerminator();
      if (const auto *Br = llvm::dyn_cast_or_null<llvm::BranchInst>(Term);
          Br != nullptr && Br->isConditional()) {
        (void)DiscoveryProvider.getCondition(*Br->getCondition(), "cond");
      } else if (const auto *Sw =
                     llvm::dyn_cast_or_null<llvm::SwitchInst>(Term)) {
        (void)DiscoveryProvider.getCondition(*Sw->getCondition(), "switch");
      }
    }
    currentContext().IntrinsicUses = std::move(SavedIntrinsicUses);
    currentContext().AllocBases = std::move(SavedAllocBases);
    currentContext().NextAllocBase = SavedNextAllocBase;
  }
  currentContext().IntrinsicUses = FunctionIntrinsicUsesBefore;
  SolidityPayloadProvider Provider(Payloads, F.getEntryBlock(), HoistedNames,
                                   MaterializedValues, PhiValueNames,
                                   StructReturns, ConsumedHighLevelStores,
                                   EscapedMemory);
  StructuredCFG Cfg = LLVMFunctionCFGBuilder::build(F, Provider);
  std::map<VVarId, std::string> DephicationVVarNames;
  for (const structuring::DephicationVVar &VVar : Cfg.dephicationVVars()) {
    DephicationVVarNames.emplace(VVar.Id, VVar.Name);
  }

  Cfg.setPayloadMaterializeHook(
      [&Payloads, &DephicationVVarNames, &PayloadRootRoles](
                  const PayloadMaterializeContext &Context,
                  PayloadMaterializeKind, PayloadRef Payload,
                  std::size_t) -> std::optional<PayloadRef> {
        if (!Payload.isValid()) {
          return Payload;
        }
        std::vector<std::pair<std::string, std::string>> Copies;
        for (const auto &Copy : Context.DephicationVVarCopies) {
          auto SourceIt = DephicationVVarNames.find(Copy.first);
          if (SourceIt == DephicationVVarNames.end()) {
            continue;
          }
          Copies.push_back(
              {SourceIt->second, copiedVVarName(SourceIt->second, Copy.second)});
        }
        Payloads.push_back(
            rewriteCopiedDephicationVVars(Payloads[Payload.Id],
                                                       Copies));
        PayloadRef NewRef{Payloads.size() - 1};
        if (auto It = PayloadRootRoles.find(Payload.Id);
            It != PayloadRootRoles.end()) {
          PayloadRootRoles[NewRef.Id] = It->second;
        }
        return NewRef;
      },
      /*SupportsPredecessorRewrite=*/true,
      /*SupportsGroupedPredecessorRewrite=*/true);

  // A region simplifier may copy a payload (exit duplication).  Copying a
  // recovery gap would duplicate its TODO text, and the compile ratchet counts
  // TODO occurrences, so the predicates that already decide whether a payload
  // is a gap are handed to the CFG.
  Cfg.setPayloadTodoHook([&Payloads](PayloadRef Ref) -> bool {
    if (!Ref.isValid() || Ref.Id >= Payloads.size()) {
      return false;
    }
    const BodyBuilder::Payload &Payload = Payloads[Ref.Id];
    return std::visit(
        [](const auto &Node) -> bool {
          using T = std::decay_t<decltype(Node)>;
          if constexpr (std::is_same_v<T, Expression>) {
            return expressionContainsUnresolvedValue(Node);
          } else {
            // A statement payload is a Statement wrapper; the event renderer
            // keeps its recovery TODO in a field of the inner EmitStatement,
            // which the shared predicate does not look at.
            const auto *Emit = std::get_if<EmitStatement>(&Node.Node);
            if (Emit != nullptr && !Emit->Comment.empty()) {
              return true;
            }
            return payloadStatementHasRecoveryGap(Node);
          }
        },
        Payload);
  });

  // An exit block with observable side effects (storage writes, external
  // calls, emitted events, helper calls) must never be duplicated by the
  // region simplifier.  Pure revert/return exits keep the existing copy
  // budget and EVM require() folding behaviour.
  Cfg.setPayloadSideEffectHook([&Payloads](PayloadRef Ref) -> bool {
    if (!Ref.isValid() || Ref.Id >= Payloads.size()) {
      return false;
    }
    const BodyBuilder::Payload &Payload = Payloads[Ref.Id];
    return std::visit(
        [](const auto &Node) -> bool {
          using T = std::decay_t<decltype(Node)>;
          if constexpr (std::is_same_v<T, Expression>) {
            return payloadExpressionHasObservableSideEffect(Node);
          } else {
            return payloadStatementHasObservableSideEffect(Node);
          }
        },
        Payload);
  });

  // Diagnostic A/B hook (default preserves the registered default): the
  // Solidity render path otherwise hard-codes the structurer, so --algo cannot
  // select it.  NOTDEC_STRUCTURER=structured-phoenix|structured-goto|sailr.
  std::string_view StructurerName = structuring::DefaultStructurerName;
  if (const char *EnvStructurer = std::getenv("NOTDEC_STRUCTURER");
      EnvStructurer != nullptr && EnvStructurer[0] != '\0') {
    StructurerName = EnvStructurer;
  }
  if (const char *StructDebug = std::getenv("NOTDEC_STRUCT_DEBUG");
      StructDebug != nullptr && StructDebug[0] != '\0' &&
      std::string(StructDebug) != "0") {
    llvm::errs() << "[struct-fn] " << F.getName() << "\n";
  }
  bool VerifyStructuring = false;
  if (const char *Env = std::getenv("NOTDEC_VERIFY_STRUCTURING_CFGKAT");
      Env != nullptr && Env[0] != '\0' && std::string(Env) != "0") {
    VerifyStructuring = true;
  }
  std::optional<structuring::StructuredCFG> PreCfg;
  if (VerifyStructuring) {
    PreCfg.emplace(Cfg);
  }
  const std::string_view CanonicalStructurerName =
      structuring::canonicalStructurerName(StructurerName);
  std::unique_ptr<structuring::Structurer> Structurer = [&]() {
    if (CanonicalStructurerName == "sailr") {
      structuring::SAILRDeoptimizationPipelineOptions DeoptOptions =
          structuring::defaultSAILRDeoptimizationPipelineOptions();
      DeoptOptions.BoundedJoinMaxPreds = 3;
      return std::unique_ptr<structuring::Structurer>(
          std::make_unique<structuring::SAILRStructurer>(
              /*ImprovePhoenix=*/true, /*PostDomMaxEdges=*/10,
              /*PostDomMaxGraphSize=*/50, DeoptOptions));
    }
    return structuring::createStructurer(StructurerName);
  }();
  std::optional<structuring::StructuredCFG> PostCfg;
  StructuredTree Tree = [&]() {
    if (VerifyStructuring) {
      PostCfg.emplace();
      return Structurer->structure(Cfg, &*PostCfg);
    }
    return Structurer->structure(Cfg);
  }();
  structuring::runRegionSimplifiers(Cfg, Tree, Tree.root());
  const bool StructDebugEnabled = [&]() {
    const char *StructDebug = std::getenv("NOTDEC_STRUCT_DEBUG");
    return StructDebug != nullptr && StructDebug[0] != '\0' &&
           std::string(StructDebug) != "0";
  }();
  structuring::IndicatorFallbackStats IndicatorFallback =
      structuring::runIndicatorFallback(Cfg, Tree);
  if (IndicatorFallback.Failed) {
    llvm::errs() << "[indicator-fallback] FAILED fn=" << F.getName() << "\n";
  }
  IndicatorVarNameMap IndicatorNames;
  if (IndicatorFallback.Changed) {
    // Collect contract-level identifiers (module functions/helpers, events and
    // known custom errors) plus every identifier actually referenced by the
    // rendered payload AST so the generated state variable cannot shadow a
    // helper, event or statement-local name.
    std::set<std::string> ContractIdentifiers;
    if (const llvm::Module *M = F.getParent()) {
      for (const llvm::Function &Fn : M->functions()) {
        if (!Fn.getName().empty()) {
          ContractIdentifiers.insert(Fn.getName().str());
          ContractIdentifiers.insert(sanitizeIdentifier(Fn.getName()));
        }
      }
      for (const llvm::GlobalVariable &GV : M->globals()) {
        if (!GV.getName().empty()) {
          ContractIdentifiers.insert(GV.getName().str());
          ContractIdentifiers.insert(sanitizeIdentifier(GV.getName()));
        }
      }
      for (const llvm::Function &Fn : M->functions()) {
        for (const llvm::BasicBlock &BB : Fn) {
          for (const llvm::Instruction &I : BB) {
            if (std::optional<std::string> Kind =
                    getStringMetadata(I, "notdec.solidity.event")) {
              if (std::optional<std::string> EventName =
                      BodyBuilder::getEventName(I, *Kind)) {
                ContractIdentifiers.insert(*EventName);
                ContractIdentifiers.insert(sanitizeIdentifier(*EventName));
              }
            }
            if (getStringMetadata(I, "notdec.solidity.revert") ==
                "custom_error_candidate") {
              if (std::optional<BodyBuilder::KnownCustomErrorSpec> Spec =
                      BodyBuilder::lookupKnownCustomError(I)) {
                ContractIdentifiers.insert(Spec->Name);
                ContractIdentifiers.insert(sanitizeIdentifier(Spec->Name));
              }
            }
          }
        }
      }
    }
    if (Helpers != nullptr) {
      for (const auto &Entry : *Helpers) {
        if (!Entry.second.Name.empty()) {
          ContractIdentifiers.insert(Entry.second.Name);
        }
      }
    }
    std::set<std::string> PayloadIdentifiers;
    {
      BranchScopeNarrowing PayloadState;
      std::vector<BranchScopeNarrowing::PathEntry> EmptyPath;
      for (const Payload &Item : Payloads) {
        if (const auto *Stmt = std::get_if<Statement>(&Item)) {
          collectStmtOccurrences(*Stmt, EmptyPath, 0, PayloadState);
        } else if (const auto *Expr = std::get_if<Expression>(&Item)) {
          ExprPtr Copy = std::make_shared<Expression>(*Expr);
          collectExprOccurrences(Copy, EmptyPath, PayloadState);
        }
      }
      for (const auto &Entry : PayloadState.Occurrences) {
        PayloadIdentifiers.insert(Entry.first);
      }
      for (const auto &Entry : PayloadState.Decls) {
        PayloadIdentifiers.insert(Entry.first);
      }
      PayloadIdentifiers.insert(PayloadState.UnsupportedDecls.begin(),
                                PayloadState.UnsupportedDecls.end());
    }
    auto IndicatorNameTaken = [&](const std::string &Name) {
      if (nameIsTaken(Name, ParameterTypes, ArgumentNames, StorageSlots)) {
        return true;
      }
      if (!F.getName().empty() && F.getName().str() == Name) {
        return true;
      }
      if (sanitizeIdentifier(F.getName()) == Name) {
        return true;
      }
      if (ContractIdentifiers.count(Name) != 0 ||
          PayloadIdentifiers.count(Name) != 0) {
        return true;
      }
      for (const llvm::Argument &Arg : F.args()) {
        if (Arg.hasName() && Arg.getName().str() == Name) {
          return true;
        }
      }
      if (TempNameReserved.count(Name) != 0) {
        return true;
      }
      if (std::find(HoistedNames.begin(), HoistedNames.end(), Name) !=
          HoistedNames.end()) {
        return true;
      }
      if (std::find(AllocLocalNames.begin(), AllocLocalNames.end(), Name) !=
          AllocLocalNames.end()) {
        return true;
      }
      for (const auto &Entry : DephicationVVarNames) {
        if (Entry.second == Name) {
          return true;
        }
      }
      if (ReturnTypes != nullptr) {
        for (std::size_t I = 0; I < ReturnTypes->size(); ++I) {
          if (Name == "ret" + std::to_string(I)) {
            return true;
          }
        }
      }
      return false;
    };
    std::string VarName = "__cfg_state";
    for (unsigned Suffix = 0;; ++Suffix) {
      VarName = Suffix == 0 ? "__cfg_state"
                            : "__cfg_state_" + std::to_string(Suffix);
      if (!IndicatorNameTaken(VarName)) {
        break;
      }
    }
    IndicatorNames[0] = VarName;
    if (VerifyStructuring || StructDebugEnabled) {
      llvm::errs() << "[indicator-fallback] fn=" << F.getName()
                   << " regions=" << IndicatorFallback.RegionCount
                   << " states=" << IndicatorFallback.StateCount
                   << " max_states=" << IndicatorFallback.MaxRegionStates
                   << " var=0\n";
    }
  }
  if (VerifyStructuring) {
    IndicatorResidualCounts Residuals;
    scanIndicatorFallbackResiduals(Tree, Tree.root(),
                                   IndicatorResidualScanContext{}, Residuals);
    if (Residuals.Any()) {
      llvm::errs() << "[indicator-fallback] ERROR fn=" << F.getName()
                   << " residual_goto=" << Residuals.GotoCount
                   << " unrenderable_break="
                   << Residuals.UnrenderableBreakCount
                   << " outside_continue="
                   << Residuals.OutsideContinueCount << "\n";
    }
    structuring::BlockId EntryBlockId =
        PreCfg->blocks().empty() ? structuring::InvalidBlockId
                                 : PreCfg->blocks().front().Id;
    cfgkat::VerifyResult Result = cfgkat::verifyStructuredTreeEquivalence(
        *PreCfg, EntryBlockId, *PostCfg, Tree,
        cfgkat::VerifyMode::WholeFunction);
    auto Sanitize = [](std::string Text) {
      for (char &C : Text) {
        if (C == '\n' || C == '\r') {
          C = ' ';
        }
      }
      return Text;
    };
    if (!Result.Error.empty()) {
      llvm::errs() << "[cfgkat-verify] ERROR fn=" << F.getName()
                   << " error=" << Sanitize(Result.Error) << '\n';
    } else if (Result.Equivalent) {
      llvm::errs() << "[cfgkat-verify] PASS fn=" << F.getName() << '\n';
    } else {
      std::string Explanation = "non-equivalent";
      if (Result.Witness.has_value()) {
        Explanation = Sanitize(Result.Witness->Explanation);
      }
      llvm::errs() << "[cfgkat-verify] FAIL fn=" << F.getName()
                   << " explanation=" << Explanation << '\n';
    }
  }
  if (const char *StructDebug = std::getenv("NOTDEC_STRUCT_DEBUG");
      StructDebug != nullptr && StructDebug[0] != '\0' &&
      std::string(StructDebug) != "0") {
    llvm::errs() << "[struct-tree] " << F.getName() << "\n";
    dumpStructuredTree(Tree, Tree.root(), 0);
  }
  Block Result = renderStructuredBody(
      Tree, Payloads, IndicatorNames.empty() ? nullptr : &IndicatorNames);
  if (!IndicatorNames.empty()) {
    VariableDeclaration Decl{TypeRef{"uint256", nullptr}, "",
                             IndicatorNames.at(0)};
    Result.Statements.insert(
        Result.Statements.begin(),
        makeStmt(VariableDeclarationStatement{
            std::vector<std::optional<VariableDeclaration>>{std::move(Decl)},
            nullptr}));
  }
  if (!AllocLocalNames.empty() && HoistedNames.size() >= 4) {
    narrowBranchLocalScopes(Result, HoistedNames);
  }
  {
    std::set<std::string> PackReservedNames = TempNameReserved;
    PackReservedNames.insert(HoistedNames.begin(), HoistedNames.end());
    for (const std::string &Name : AllocLocalNames) {
      PackReservedNames.insert(Name);
    }
    for (const auto &Entry : IndicatorNames) {
      if (!Entry.second.empty()) {
        PackReservedNames.insert(Entry.second);
      }
    }
    if (!F.getName().empty()) {
      PackReservedNames.insert(F.getName().str());
    }
    for (const llvm::Argument &Arg : F.args()) {
      if (Arg.hasName()) {
        PackReservedNames.insert(Arg.getName().str());
      }
    }
    if (ArgumentNames != nullptr) {
      for (const std::string &Name : *ArgumentNames) {
        if (!Name.empty()) {
          PackReservedNames.insert(Name);
        }
      }
    }
    if (ReturnTypes != nullptr) {
      for (std::size_t I = 0; I < ReturnTypes->size(); ++I) {
        PackReservedNames.insert("ret" + std::to_string(I));
      }
    }
    if (StorageSlots != nullptr) {
      for (const auto &Entry : *StorageSlots) {
        if (!Entry.second.Name.empty()) {
          PackReservedNames.insert(Entry.second.Name);
        }
      }
    }
    packAllocLocalsIntoFrame(
        Result, AllocLocalNames, PackReservedNames,
        ArgumentNames != nullptr ? ArgumentNames->size() : 0,
        IndicatorFallback.Changed);
  }
  hoistEscapingBlockDecls(Result);
  simplifyLocalScopes(Result);

  // Decide the recovery marker against the pre-strip body: stripping a
  // redundant trailing `return;` must never manufacture a recovery gap.
  bool NeedsRecoveryMarker = false;
  if (!Payloads.empty()) {
    const Statement *Last = nullptr;
    for (auto It = Result.Statements.rbegin();
         It != Result.Statements.rend(); ++It) {
      if (!std::holds_alternative<CommentStatement>(It->Node)) {
        Last = &*It;
        break;
      }
    }
    if (!Result.Statements.empty() &&
        (Last == nullptr || !isTerminalStatement(*Last))) {
      BodyCompletion Completion =
          analyzeBodyCompletion(Cfg, Tree, Tree.root());
      if (Completion.HasGoto || !Completion.ReachesExit) {
        NeedsRecoveryMarker = true;
      }
    }
  }
  if (isVoidSolidityFunction(ReturnTypes)) {
    stripTrailingVoidReturn(Result);
  }
  if (NeedsRecoveryMarker) {
    Result.Statements.push_back(
        commentStmt("// TODO: recover remaining body"));
  }
  return Result;
}


bool blockIsFullyRecovered(const Block &Body) {
  return !payloadBlockHasRecoveryGap(Body);
}


BodyBuilder::Payload rewriteCopiedDephicationVVars(
    const Payload &Payload,
    const std::vector<std::pair<std::string, std::string>> &Copies) {
  return replaceIdentifiers(Payload, Copies);
}


Block
renderStructuredBody(const structuring::StructuredTree &Tree,
                     const std::vector<Payload> &Payloads,
                     const IndicatorVarNameMap *IndicatorNames) {
  Block Result;
  if (Tree.root() != InvalidNodeId) {
    renderStructuredNode(Tree, Payloads, Tree.root(), Result, false,
                         IndicatorNames);
  }

  if (Result.Statements.empty()) {
    Result.Statements.push_back(commentStmt("/* TODO: recover body */"));
  }
  wrapUncheckedStatements(Result);
  return Result;
}


std::optional<std::string>
getStringMetadata(const llvm::Instruction &I,
                               llvm::StringRef Kind) {
  const llvm::MDNode *Node = I.getMetadata(Kind);
  if (Node == nullptr || Node->getNumOperands() != 1) {
    return std::nullopt;
  }
  const auto *Value = llvm::dyn_cast<llvm::MDString>(Node->getOperand(0));
  if (Value == nullptr) {
    return std::nullopt;
  }
  return Value->getString().str();
}

} // namespace notdec::backend::solidity::detail
