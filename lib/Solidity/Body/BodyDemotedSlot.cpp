#include "BodyBuilderInternal.h"

namespace notdec::backend::solidity::detail {



// Locals the backend materializes must not collide with ABI parameter names,
// recovered storage variables, or the function's parameter table.
bool nameIsTaken(llvm::StringRef Name,
                 const ParameterTypeMap *ParameterTypes,
                 const std::vector<std::string> *ArgumentNames,
                 const StorageSlotMap *StorageSlots) {
  if (ParameterTypes != nullptr && ParameterTypes->count(Name.str()) != 0) {
    return true;
  }
  if (ArgumentNames != nullptr &&
      std::find(ArgumentNames->begin(), ArgumentNames->end(), Name) !=
          ArgumentNames->end()) {
    return true;
  }
  if (StorageSlots != nullptr) {
    for (const auto &Entry : *StorageSlots) {
      if (Entry.second.Name == Name) {
        return true;
      }
    }
  }
  return false;
}

// The local a demoted-SSA slot is rendered as, or null when the slot is not
// rendered (see DemotedValueMap).


// The local a demoted-slot address refers to, when the current function renders
// it (see DemotedValueMap).
const std::string *demotedSlotName(const llvm::Value *Pointer) {
  if (currentContext().DemotedValues == nullptr) {
    return nullptr;
  }
  const auto *Alloca = llvm::dyn_cast_or_null<llvm::AllocaInst>(Pointer);
  if (Alloca == nullptr) {
    return nullptr;
  }
  auto It = currentContext().DemotedValues->find(Alloca);
  return It == currentContext().DemotedValues->end() ? nullptr : &It->second;
}

// The field locals a demoted multi-word struct slot is rendered as, or null
// when the slot is not rendered (see DemotedStructValueMap).
const std::vector<std::string> *
demotedStructSlotNames(const llvm::Value *Pointer) {
  if (currentContext().DemotedStructValues == nullptr) {
    return nullptr;
  }
  const auto *Alloca = llvm::dyn_cast_or_null<llvm::AllocaInst>(Pointer);
  if (Alloca == nullptr) {
    return nullptr;
  }
  auto It = currentContext().DemotedStructValues->find(Alloca);
  return It == currentContext().DemotedStructValues->end() ? nullptr
                                                           : &It->second;
}


// A slot is only rendered as a local while every store into it is recovered: a
// half-recovered slot would turn its reads into a silent reference to an
// unassigned local instead of the explicit unresolved placeholder.
bool demotedSlotStoresRecovered(const llvm::Value &Slot) {
  bool HasStore = false;
  bool HasConcreteStore = false;
  for (const llvm::User *User : Slot.users()) {
    const auto *Store = llvm::dyn_cast<llvm::StoreInst>(User);
    if (Store == nullptr) {
      continue;
    }
    HasStore = true;
    const llvm::Value *Val = Store->getValueOperand();
    if (llvm::isa<llvm::UndefValue, llvm::PoisonValue>(Val)) {
      continue;
    }
    HasConcreteStore = true;
    ExprPtr Value;
    if (Val->getType()->isPointerTy()) {
      auto Addr = allocPointerAddressExpr(Val);
      Value = Addr ? std::move(*Addr)
                   : makeExpr(UnresolvedValueExpr{"ptr"});
    } else {
      Value = valueExpr(*Val);
    }
    if (containsUnresolvedValue(Value) || containsBareDynamicValue(Value)) {
      if (std::getenv("NOTDEC_SLOT_DEBUG") != nullptr) {
        std::vector<std::string> Texts;
        collectUnresolvedTexts(Value, Texts);
        llvm::errs() << "[slot-taint] " << Slot.getName() << " <- "
                     << Store->getValueOperand()->getName() << " :";
        for (const std::string &Text : Texts) {
          llvm::errs() << " " << Text;
        }
        llvm::errs() << "\n";
      }
      return false;
    }
  }
  return !HasStore || HasConcreteStore;
}


// Only a slot the SSA demotion owns: an i256 alloca whose uses are plain loads
// and stores.  Anything else (byte buffers, GEP-indexed or address-taken
// storage) keeps the previous rendering.
bool isDemotedSlotCandidate(const llvm::AllocaInst &Alloca) {
  if (!Alloca.getAllocatedType()->isIntegerTy(256) &&
      !Alloca.getAllocatedType()->isIntegerTy(1) &&
      !Alloca.getAllocatedType()->isPointerTy()) {
    return false;
  }
  for (const llvm::User *User : Alloca.users()) {
    if (const auto *Store = llvm::dyn_cast<llvm::StoreInst>(User)) {
      if (Store->getPointerOperand() != &Alloca) {
        return false;
      }
      continue;
    }
    if (llvm::isa<llvm::LoadInst>(User)) {
      continue;
    }
    return false;
  }
  return true;
}

// Multi-word struct slots demoted to memory: a { i256, ... } alloca whose uses
// are plain whole-struct loads and stores.  Each field becomes a uint256 local.
bool isDemotedStructSlotCandidate(const llvm::AllocaInst &Alloca) {
  if (!isMultiWordStructType(Alloca.getAllocatedType())) {
    return false;
  }
  auto LoadUsersRendered = [](const llvm::LoadInst &Load) {
    llvm::SmallVector<std::pair<const llvm::Value *, unsigned>, 8> Worklist;
    llvm::SmallPtrSet<const llvm::Value *, 16> Visited;
    Worklist.push_back({&Load, 0});
    Visited.insert(&Load);
    unsigned NodeCount = 0;
    while (!Worklist.empty()) {
      auto [Value, Depth] = Worklist.pop_back_val();
      if (Depth > 64 || ++NodeCount > 64) {
        return false;
      }
      for (const llvm::User *User : Value->users()) {
        if (const auto *Extract = llvm::dyn_cast<llvm::ExtractValueInst>(User)) {
          if (Extract->getNumIndices() != 1) {
            return false;
          }
          continue;
        }
        if (llvm::isa<llvm::ReturnInst>(User)) {
          continue;
        }
        if (const auto *Store = llvm::dyn_cast<llvm::StoreInst>(User)) {
          if (Store->getValueOperand() != Value) {
            return false;
          }
          const auto *Dest =
              llvm::dyn_cast<llvm::AllocaInst>(Store->getPointerOperand());
          if (Dest == nullptr ||
              !isMultiWordStructType(Dest->getAllocatedType())) {
            return false;
          }
          continue;
        }
        if (llvm::isa<llvm::InsertValueInst, llvm::SelectInst>(User)) {
          if (Visited.insert(User).second) {
            Worklist.push_back({User, Depth + 1});
          }
          continue;
        }
        return false;
      }
    }
    return true;
  };
  for (const llvm::User *User : Alloca.users()) {
    if (const auto *Store = llvm::dyn_cast<llvm::StoreInst>(User)) {
      if (Store->getPointerOperand() != &Alloca) {
        return false;
      }
      continue;
    }
    if (const auto *Load = llvm::dyn_cast<llvm::LoadInst>(User)) {
      if (!LoadUsersRendered(*Load)) {
        return false;
      }
      continue;
    }
    return false;
  }
  return true;
}

// A struct slot is only rendered as field locals while every concrete store
// into it can be expanded into word elements by multiWordReturnElements().
bool demotedStructSlotStoresRecovered(const llvm::Value &Slot,
                                      std::size_t Count) {
  bool HasStore = false;
  bool HasConcreteStore = false;
  for (const llvm::User *User : Slot.users()) {
    const auto *Store = llvm::dyn_cast<llvm::StoreInst>(User);
    if (Store == nullptr) {
      continue;
    }
    HasStore = true;
    const llvm::Value *Val = Store->getValueOperand();
    if (llvm::isa<llvm::UndefValue, llvm::PoisonValue>(Val)) {
      continue;
    }
    HasConcreteStore = true;
    auto SavedIntrinsicUses = currentContext().IntrinsicUses;
    auto SavedAllocBases = currentContext().AllocBases;
    const unsigned SavedNextAllocBase = currentContext().NextAllocBase;
    auto SavedAllocState = saveAllocLocalState();
    std::optional<std::vector<ExprPtr>> Values =
        multiWordReturnElements(*Val, Count);
    restoreAllocLocalState(std::move(SavedAllocState));
    currentContext().IntrinsicUses = std::move(SavedIntrinsicUses);
    currentContext().AllocBases = std::move(SavedAllocBases);
    currentContext().NextAllocBase = SavedNextAllocBase;
    if (!Values) {
      return false;
    }
  }
  return !HasStore || HasConcreteStore;
}


// The local name for a demoted slot: the demotion pass names the slot after the
// value it replaces ("<name>.reg2mem"), so strip that suffix and keep the name
// when it is a usable identifier; otherwise fall back to the temp_N counter.
std::string demotedSlotLocalName(const llvm::AllocaInst &Alloca,
                                 unsigned &TempCount,
                                 const ParameterTypeMap *ParameterTypes,
                                 const std::vector<std::string> *ArgumentNames,
                                 const StorageSlotMap *StorageSlots,
                                 std::set<std::string> &ReservedNames) {
  llvm::StringRef Base = Alloca.getName();
  Base.consume_back(".reg2mem");
  std::string Name = Base.str();
  if (!Name.empty() && isIdentifierName(Name) &&
      !nameIsTaken(Name, ParameterTypes, ArgumentNames, StorageSlots) &&
      ReservedNames.insert(Name).second) {
    return Name;
  }
  do {
    Name = "temp_" + std::to_string(TempCount++);
  } while (nameIsTaken(Name, ParameterTypes, ArgumentNames, StorageSlots) ||
           !ReservedNames.insert(Name).second);
  return Name;
}

} // namespace notdec::backend::solidity::detail
