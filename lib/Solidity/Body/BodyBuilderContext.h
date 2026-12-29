#ifndef NOTDEC_BACKENDS_SOLIDITY_BODY_BODYBUILDERCONTEXT_H
#define NOTDEC_BACKENDS_SOLIDITY_BODY_BODYBUILDERCONTEXT_H

#include <cstdint>
#include <map>
#include <optional>
#include <set>
#include <string>
#include <unordered_map>
#include <utility>
#include <vector>

#include <llvm/ADT/APInt.h>
#include <llvm/ADT/StringRef.h>
#include <llvm/IR/Value.h>

#include "notdec-backends/Solidity/BodyBuilder.h"

namespace notdec::backend::solidity::detail {

// Port of the llvm2c C backend's cached-expression map (StructuralAnalysis.cpp
// cacheExpr): a value the backend cannot fold into its use sites is stored in a
// local variable and every later reference goes through the local's name.
using MaterializedValueMap = std::map<const llvm::Value *, std::string>;

// Real EVM linear-memory allocations (calloc/calloc_unbounded rewritten from
// the free-memory pointer by MemoryBufferRewritePass) that are actually
// referenced by the rendered function body.  Each entry reserves one
// function-level local ("mem_N") initialized once at the allocation's
// definition point with __evm_alloc(size); every later use of the allocation
// base refers to that same local instead of re-advancing slot 0x40.
using AllocLocalMap = std::map<const llvm::Value *, std::string>;

// Phi merges are rendered through dephication variables: LLVMFunctionCFGBuilder
// turns every incoming edge into an assignment to the phi's variable and the
// merge reads that variable back.  This map reserves the declared local name
// for each such phi so the assignments, the read and the declaration agree.
using PhiValueNameMap = std::map<const llvm::Value *, std::string>;

// A call to a helper that returns several words (a struct of i256 in the IR):
// Solidity cannot project a tuple inside an expression, so the call is emitted
// as a destructuring assignment to locals at the call position and each
// extractvalue use reads the matching local.
using StructReturnValueMap =
    std::map<const llvm::Value *, std::vector<std::string>>;

// demoteSSA() (lib/notdec-llvm2c/Utils.cpp, DemotePHIToStack2) rewrites every phi
// into an i256 stack slot plus "<name>.reload" loads, so a value that crossed a
// merge point only survives as a load from an alloca.  Those slots are rendered
// as ordinary Solidity locals: the slot's stores become assignments and its
// loads become references.
using DemotedValueMap = std::map<const llvm::Value *, std::string>;

// Multi-word struct values demoted back to memory by demoteSSA(): the value
// lives in a { i256, ... } alloca and every read is a whole-struct load (and
// every write a whole-struct store).  Each field is rendered as an ordinary
// uint256 local so the struct can cross merge points.
using DemotedStructValueMap =
    std::map<const llvm::Value *, std::vector<std::string>>;

// State-variable layout recovered by Reader's conservative storage audit.
// BodyStorage uses this side table to render typed reads/writes for upgraded
// scalar slots and split packed slots without changing StorageInfo.h.
struct StorageFieldLayout {
  unsigned Offset = 0;   // bit offset inside the original storage slot
  unsigned Width = 256;  // bit width of the field
  std::string Name;      // generated Solidity state-variable name
  std::string Type;      // "address", "bool", "uint8", ...
};

struct StorageSlotLayout {
  bool Active = false;
  bool Split = false;
  std::string SingleName;
  std::string SingleType;
  // Real fields sorted by Offset; padding declarations stay in Reader only.
  std::vector<StorageFieldLayout> Fields;
};

using StorageSlotLayoutMap = std::map<std::uint64_t, StorageSlotLayout>;

inline StorageSlotLayoutMap &storageSlotLayouts() {
  thread_local StorageSlotLayoutMap Layouts;
  return Layouts;
}

inline const StorageSlotLayout *storageSlotLayoutFor(std::uint64_t Slot) {
  const StorageSlotLayoutMap &Layouts = storageSlotLayouts();
  auto It = Layouts.find(Slot);
  return It == Layouts.end() ? nullptr : &It->second;
}

// Arithmetic nodes whose checked/unchecked provenance is known from the
// CheckedBoundsPass semantic markers or from native EVM wrapping semantics.
// The role is attached to the rendered Expression node in a side table so the
// AST layout (and printer) stays unchanged.
enum class ArithExprRole : unsigned char {
  None = 0,
  Checked = 1,
  Unchecked = 2,
};

using CheckedArithValues = std::set<const llvm::Value *>;
// CheckedBoundsPass canonicalizes some checked subtractions as `add x, -C`
// while the semantic marker still records the positive limit C.  Map those
// real Add instructions to C so the renderer emits checked `x - C` instead of
// `x + type(uint256).max` (which would always overflow as checked addition).
using CheckedSubAddNegMap =
    std::unordered_map<const llvm::Value *, llvm::APInt>;
using ExprRoleMap = std::unordered_map<const Expression *, ArithExprRole>;
using PayloadRootRoleMap = std::unordered_map<std::size_t, ArithExprRole>;

// Active contract-level slot map while one Solidity function body is being
// built.  The Solidity backend currently reads/writes one module at a time;
// thread_local keeps parallel backend invocations from sharing slot state.
//
// The function-level Active* pointers, SkipMaterializedValue and
// ValueExprCache are saved/restored by the RAII scopes below.  The
// contract-level state (IntrinsicUses, AllocBases, NextAllocBase) lives in the
// same thread_local context and is reset by BodyBuilder::clearUsedIntrinsics().
struct BodyBuilderContext {
  const StorageSlotMap *StorageSlots = nullptr;
  const std::vector<std::string> *ArgumentNames = nullptr;
  const ParameterTypeMap *ParameterTypes = nullptr;
  const std::vector<std::string> *ReturnTypes = nullptr;
  const EventParamTypeMap *EventParamTypes = nullptr;
  // True while rendering a public/external ABI entry body (not a private
  // helper, fallback or receive wrapper).  ABI formal parameters on these
  // entries are already validated by Solidity's ABI decoder, so guards that
  // only re-check a typed formal's width/mask are tautological.
  bool IsAbiEntry = false;
  bool IsPayable = false;
  const MaterializedValueMap *MaterializedValues = nullptr;
  const llvm::Value *SkipMaterializedValue = nullptr;
  const PhiValueNameMap *PhiValueNames = nullptr;
  const StructReturnValueMap *StructReturns = nullptr;
  const DemotedValueMap *DemotedValues = nullptr;
  const DemotedStructValueMap *DemotedStructValues = nullptr;
  const HelperRenderMap *Helpers = nullptr;
  std::unordered_map<const llvm::Value *, ExprPtr> *ValueExprCache = nullptr;
  const CheckedArithValues *CheckedArith = nullptr;
  const CheckedSubAddNegMap *CheckedSubFromAddNeg = nullptr;
  ExprRoleMap *ExprRoles = nullptr;
  PayloadRootRoleMap *PayloadRootRoles = nullptr;
  std::set<std::string> *ReservedTempNames = nullptr;
  unsigned *NextTempIndex = nullptr;

  // Intrinsic helpers the current contract's bodies referenced.  See
  // BodyBuilder::usedIntrinsics().
  std::set<std::string> IntrinsicUses;

  // MemoryBufferAnalysis rewrites a dynamic buffer's base from an EVM memory
  // address into ptrtoint(calloc(...)): a host pointer word, which neither
  // Solidity nor Yul can produce.  Render it as a stable symbolic base per
  // allocation so the offset arithmetic built on it (the free-memory-pointer
  // bookkeeping and everything derived from it) stays expressible.
  std::map<const llvm::Value *, unsigned> AllocBases;
  unsigned NextAllocBase = 0;

  // Function-level allocation-local state, installed by AllocLocalScope while
  // one Solidity function body is built.
  AllocLocalMap *AllocLocals = nullptr;
  std::set<std::string> *AllocReservedNames = nullptr;
  std::vector<std::string> *AllocLocalNames = nullptr;
  unsigned *NextAllocLocalIndex = nullptr;
};

inline BodyBuilderContext &currentContext() {
  thread_local BodyBuilderContext Context;
  return Context;
}

inline void recordIntrinsicUse(llvm::StringRef Name) {
  currentContext().IntrinsicUses.insert(Name.str());
}

inline ArithExprRole exprRoleOf(const Expression *Expr) {
  const ExprRoleMap *Roles = currentContext().ExprRoles;
  if (Expr == nullptr || Roles == nullptr) {
    return ArithExprRole::None;
  }
  auto It = Roles->find(Expr);
  return It == Roles->end() ? ArithExprRole::None : It->second;
}

inline void setExprRole(const Expression *Expr, ArithExprRole Role) {
  ExprRoleMap *Roles = currentContext().ExprRoles;
  if (Expr == nullptr || Roles == nullptr) {
    return;
  }
  if (Role == ArithExprRole::None) {
    Roles->erase(Expr);
  } else {
    (*Roles)[Expr] = Role;
  }
}

inline void copyExprRole(const Expression *From, const Expression *To) {
  if (From == nullptr || To == nullptr || From == To) {
    return;
  }
  setExprRole(To, exprRoleOf(From));
}

inline bool isCheckedArithValue(const llvm::Value *V) {
  const CheckedArithValues *Values = currentContext().CheckedArith;
  return Values != nullptr && V != nullptr && Values->count(V) != 0;
}

inline std::optional<llvm::APInt>
checkedSubAddNegConstant(const llvm::Value *V) {
  const CheckedSubAddNegMap *Values =
      currentContext().CheckedSubFromAddNeg;
  if (Values == nullptr || V == nullptr) {
    return std::nullopt;
  }
  auto It = Values->find(V);
  if (It == Values->end()) {
    return std::nullopt;
  }
  return It->second;
}

class AllocLocalScope {
public:
  AllocLocalScope(AllocLocalMap *AllocLocals,
                  std::set<std::string> *ReservedNames,
                  std::vector<std::string> *Names,
                  unsigned *NextIndex)
      : PreviousAllocLocals(currentContext().AllocLocals),
        PreviousReservedNames(currentContext().AllocReservedNames),
        PreviousLocalNames(currentContext().AllocLocalNames),
        PreviousNextIndex(currentContext().NextAllocLocalIndex) {
    BodyBuilderContext &Context = currentContext();
    Context.AllocLocals = AllocLocals;
    Context.AllocReservedNames = ReservedNames;
    Context.AllocLocalNames = Names;
    Context.NextAllocLocalIndex = NextIndex;
  }

  ~AllocLocalScope() {
    BodyBuilderContext &Context = currentContext();
    Context.AllocLocals = PreviousAllocLocals;
    Context.AllocReservedNames = PreviousReservedNames;
    Context.AllocLocalNames = PreviousLocalNames;
    Context.NextAllocLocalIndex = PreviousNextIndex;
  }

  AllocLocalScope(const AllocLocalScope &) = delete;
  AllocLocalScope &operator=(const AllocLocalScope &) = delete;

private:
  AllocLocalMap *PreviousAllocLocals;
  std::set<std::string> *PreviousReservedNames;
  std::vector<std::string> *PreviousLocalNames;
  unsigned *PreviousNextIndex;
};

// Snapshot/restore of the function-level allocation-local mapping.  Used to
// roll back speculative previews (a failed call/copy/store/mstore rendering
// must not reserve an unused mem_N local or an unused __evm_alloc prelude).
struct AllocLocalStateSnapshot {
  bool Active = false;
  AllocLocalMap Locals;
  std::vector<std::string> Names;
  std::set<std::string> ReservedNames;
  unsigned NextIndex = 0;
};

inline AllocLocalStateSnapshot saveAllocLocalState() {
  AllocLocalStateSnapshot Snapshot;
  BodyBuilderContext &Context = currentContext();
  if (Context.AllocLocals == nullptr) {
    return Snapshot;
  }
  Snapshot.Active = true;
  Snapshot.Locals = *Context.AllocLocals;
  if (Context.AllocLocalNames != nullptr) {
    Snapshot.Names = *Context.AllocLocalNames;
  }
  if (Context.AllocReservedNames != nullptr) {
    Snapshot.ReservedNames = *Context.AllocReservedNames;
  }
  if (Context.NextAllocLocalIndex != nullptr) {
    Snapshot.NextIndex = *Context.NextAllocLocalIndex;
  }
  return Snapshot;
}

inline void restoreAllocLocalState(AllocLocalStateSnapshot &&Snapshot) {
  if (!Snapshot.Active) {
    return;
  }
  BodyBuilderContext &Context = currentContext();
  if (Context.AllocLocals != nullptr) {
    *Context.AllocLocals = std::move(Snapshot.Locals);
  }
  if (Context.AllocLocalNames != nullptr) {
    *Context.AllocLocalNames = std::move(Snapshot.Names);
  }
  if (Context.AllocReservedNames != nullptr) {
    *Context.AllocReservedNames = std::move(Snapshot.ReservedNames);
  }
  if (Context.NextAllocLocalIndex != nullptr) {
    *Context.NextAllocLocalIndex = Snapshot.NextIndex;
  }
  // Previews may have cached an expression that referenced a rolled-back
  // mem_N identifier.  Drop such cached values so a later render recomputes
  // them against the restored allocation-local mapping.
  if (Context.ValueExprCache != nullptr) {
    Context.ValueExprCache->clear();
  }
}

class FunctionRenderScope {
public:
  FunctionRenderScope(const StorageSlotMap *StorageSlots,
                      const std::vector<std::string> *ArgumentNames,
                      const ParameterTypeMap *ParameterTypes,
                      const std::vector<std::string> *ReturnTypes,
                      const EventParamTypeMap *EventParamTypes,
                      const MaterializedValueMap *MaterializedValues,
                      const PhiValueNameMap *PhiValueNames,
                      const StructReturnValueMap *StructReturns,
                      const DemotedValueMap *DemotedValues,
                      const HelperRenderMap *Helpers,
                      const CheckedArithValues *CheckedArith = nullptr,
                      const CheckedSubAddNegMap *CheckedSubFromAddNeg = nullptr,
                      ExprRoleMap *ExprRoles = nullptr,
                      PayloadRootRoleMap *PayloadRootRoles = nullptr,
                      std::set<std::string> *ReservedTempNames = nullptr,
                      unsigned *NextTempIndex = nullptr,
                      bool IsPayable = false, bool IsAbiEntry = false)
      : FunctionRenderScope(StorageSlots, ArgumentNames, ParameterTypes,
                            ReturnTypes, EventParamTypes, MaterializedValues,
                            PhiValueNames, StructReturns, DemotedValues,
                            nullptr, Helpers, CheckedArith,
                            CheckedSubFromAddNeg, ExprRoles, PayloadRootRoles,
                            ReservedTempNames, NextTempIndex, IsPayable,
                            IsAbiEntry) {}

  FunctionRenderScope(const StorageSlotMap *StorageSlots,
                      const std::vector<std::string> *ArgumentNames,
                      const ParameterTypeMap *ParameterTypes,
                      const std::vector<std::string> *ReturnTypes,
                      const EventParamTypeMap *EventParamTypes,
                      const MaterializedValueMap *MaterializedValues,
                      const PhiValueNameMap *PhiValueNames,
                      const StructReturnValueMap *StructReturns,
                      const DemotedValueMap *DemotedValues,
                      const DemotedStructValueMap *DemotedStructValues,
                      const HelperRenderMap *Helpers,
                      const CheckedArithValues *CheckedArith = nullptr,
                      const CheckedSubAddNegMap *CheckedSubFromAddNeg = nullptr,
                      ExprRoleMap *ExprRoles = nullptr,
                      PayloadRootRoleMap *PayloadRootRoles = nullptr,
                      std::set<std::string> *ReservedTempNames = nullptr,
                      unsigned *NextTempIndex = nullptr,
                      bool IsPayable = false, bool IsAbiEntry = false)
      : PreviousStorageSlots(currentContext().StorageSlots),
        PreviousArgumentNames(currentContext().ArgumentNames),
        PreviousParameterTypes(currentContext().ParameterTypes),
        PreviousReturnTypes(currentContext().ReturnTypes),
        PreviousEventParamTypes(currentContext().EventParamTypes),
        PreviousIsAbiEntry(currentContext().IsAbiEntry),
        PreviousIsPayable(currentContext().IsPayable),
        PreviousMaterializedValues(currentContext().MaterializedValues),
        PreviousPhiValueNames(currentContext().PhiValueNames),
        PreviousStructReturns(currentContext().StructReturns),
        PreviousDemotedValues(currentContext().DemotedValues),
        PreviousDemotedStructValues(currentContext().DemotedStructValues),
        PreviousHelpers(currentContext().Helpers),
        PreviousCheckedArith(currentContext().CheckedArith),
        PreviousCheckedSubFromAddNeg(currentContext().CheckedSubFromAddNeg),
        PreviousExprRoles(currentContext().ExprRoles),
        PreviousPayloadRootRoles(currentContext().PayloadRootRoles),
        PreviousReservedTempNames(currentContext().ReservedTempNames),
        PreviousNextTempIndex(currentContext().NextTempIndex) {
    BodyBuilderContext &Context = currentContext();
    Context.StorageSlots = StorageSlots;
    Context.ArgumentNames = ArgumentNames;
    Context.ParameterTypes = ParameterTypes;
    Context.ReturnTypes = ReturnTypes;
    Context.EventParamTypes = EventParamTypes;
    Context.IsAbiEntry = IsAbiEntry;
    Context.IsPayable = IsPayable;
    Context.MaterializedValues = MaterializedValues;
    Context.PhiValueNames = PhiValueNames;
    Context.StructReturns = StructReturns;
    Context.DemotedValues = DemotedValues;
    Context.DemotedStructValues = DemotedStructValues;
    Context.Helpers = Helpers;
    Context.CheckedArith = CheckedArith;
    Context.CheckedSubFromAddNeg = CheckedSubFromAddNeg;
    Context.ExprRoles = ExprRoles;
    Context.PayloadRootRoles = PayloadRootRoles;
    Context.ReservedTempNames = ReservedTempNames;
    Context.NextTempIndex = NextTempIndex;
  }

  ~FunctionRenderScope() {
    BodyBuilderContext &Context = currentContext();
    Context.StorageSlots = PreviousStorageSlots;
    Context.ArgumentNames = PreviousArgumentNames;
    Context.ParameterTypes = PreviousParameterTypes;
    Context.ReturnTypes = PreviousReturnTypes;
    Context.EventParamTypes = PreviousEventParamTypes;
    Context.IsAbiEntry = PreviousIsAbiEntry;
    Context.IsPayable = PreviousIsPayable;
    Context.MaterializedValues = PreviousMaterializedValues;
    Context.PhiValueNames = PreviousPhiValueNames;
    Context.StructReturns = PreviousStructReturns;
    Context.DemotedValues = PreviousDemotedValues;
    Context.DemotedStructValues = PreviousDemotedStructValues;
    Context.Helpers = PreviousHelpers;
    Context.CheckedArith = PreviousCheckedArith;
    Context.CheckedSubFromAddNeg = PreviousCheckedSubFromAddNeg;
    Context.ExprRoles = PreviousExprRoles;
    Context.PayloadRootRoles = PreviousPayloadRootRoles;
    Context.ReservedTempNames = PreviousReservedTempNames;
    Context.NextTempIndex = PreviousNextTempIndex;
  }

  FunctionRenderScope(const FunctionRenderScope &) = delete;
  FunctionRenderScope &operator=(const FunctionRenderScope &) = delete;

private:
  const StorageSlotMap *PreviousStorageSlots;
  const std::vector<std::string> *PreviousArgumentNames;
  const ParameterTypeMap *PreviousParameterTypes;
  const std::vector<std::string> *PreviousReturnTypes;
  const EventParamTypeMap *PreviousEventParamTypes;
  bool PreviousIsAbiEntry;
  bool PreviousIsPayable;
  const MaterializedValueMap *PreviousMaterializedValues;
  const PhiValueNameMap *PreviousPhiValueNames;
  const StructReturnValueMap *PreviousStructReturns;
  const DemotedValueMap *PreviousDemotedValues;
  const DemotedStructValueMap *PreviousDemotedStructValues;
  const HelperRenderMap *PreviousHelpers;
  const CheckedArithValues *PreviousCheckedArith;
  const CheckedSubAddNegMap *PreviousCheckedSubFromAddNeg;
  ExprRoleMap *PreviousExprRoles;
  PayloadRootRoleMap *PreviousPayloadRootRoles;
  std::set<std::string> *PreviousReservedTempNames;
  unsigned *PreviousNextTempIndex;
};

class SkipMaterializedValueScope {
public:
  explicit SkipMaterializedValueScope(const llvm::Value *Value)
      : Previous(currentContext().SkipMaterializedValue) {
    currentContext().SkipMaterializedValue = Value;
  }
  ~SkipMaterializedValueScope() {
    currentContext().SkipMaterializedValue = Previous;
  }
  SkipMaterializedValueScope(const SkipMaterializedValueScope &) = delete;
  SkipMaterializedValueScope &
  operator=(const SkipMaterializedValueScope &) = delete;

private:
  const llvm::Value *Previous;
};

class ActiveValueExprCacheScope {
public:
  explicit ActiveValueExprCacheScope(
      std::unordered_map<const llvm::Value *, ExprPtr> *Cache)
      : Previous(currentContext().ValueExprCache) {
    currentContext().ValueExprCache = Cache;
  }
  ~ActiveValueExprCacheScope() {
    currentContext().ValueExprCache = Previous;
  }
  ActiveValueExprCacheScope(const ActiveValueExprCacheScope &) = delete;
  ActiveValueExprCacheScope &
  operator=(const ActiveValueExprCacheScope &) = delete;

private:
  std::unordered_map<const llvm::Value *, ExprPtr> *Previous;
};

} // namespace notdec::backend::solidity::detail

#endif // NOTDEC_BACKENDS_SOLIDITY_BODY_BODYBUILDERCONTEXT_H
