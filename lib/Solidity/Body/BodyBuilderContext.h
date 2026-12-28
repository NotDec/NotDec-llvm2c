#ifndef NOTDEC_BACKENDS_SOLIDITY_BODY_BODYBUILDERCONTEXT_H
#define NOTDEC_BACKENDS_SOLIDITY_BODY_BODYBUILDERCONTEXT_H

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
  bool IsPayable = false;
  const MaterializedValueMap *MaterializedValues = nullptr;
  const llvm::Value *SkipMaterializedValue = nullptr;
  const PhiValueNameMap *PhiValueNames = nullptr;
  const StructReturnValueMap *StructReturns = nullptr;
  const DemotedValueMap *DemotedValues = nullptr;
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
                      bool IsPayable = false)
      : PreviousStorageSlots(currentContext().StorageSlots),
        PreviousArgumentNames(currentContext().ArgumentNames),
        PreviousParameterTypes(currentContext().ParameterTypes),
        PreviousReturnTypes(currentContext().ReturnTypes),
        PreviousEventParamTypes(currentContext().EventParamTypes),
        PreviousIsPayable(currentContext().IsPayable),
        PreviousMaterializedValues(currentContext().MaterializedValues),
        PreviousPhiValueNames(currentContext().PhiValueNames),
        PreviousStructReturns(currentContext().StructReturns),
        PreviousDemotedValues(currentContext().DemotedValues),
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
    Context.IsPayable = IsPayable;
    Context.MaterializedValues = MaterializedValues;
    Context.PhiValueNames = PhiValueNames;
    Context.StructReturns = StructReturns;
    Context.DemotedValues = DemotedValues;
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
    Context.IsPayable = PreviousIsPayable;
    Context.MaterializedValues = PreviousMaterializedValues;
    Context.PhiValueNames = PreviousPhiValueNames;
    Context.StructReturns = PreviousStructReturns;
    Context.DemotedValues = PreviousDemotedValues;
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
  bool PreviousIsPayable;
  const MaterializedValueMap *PreviousMaterializedValues;
  const PhiValueNameMap *PreviousPhiValueNames;
  const StructReturnValueMap *PreviousStructReturns;
  const DemotedValueMap *PreviousDemotedValues;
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
