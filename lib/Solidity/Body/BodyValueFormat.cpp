#include "BodyBuilderInternal.h"

namespace notdec::backend::solidity::detail {

// The EVM intrinsics that read storage.  Kept as one list so the storage-read
// hazard analysis and the state-read order barrier cannot drift apart.
bool isStorageReadCall(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr) {
    return false;
  }
  llvm::StringRef Name = Callee->getName();
  return Name == "evm_sload" || Name == "evm.storage.load" ||
         Name == "evm.storage.packed.load" ||
         Name == "evm.storage.dynamic_array.length.load" ||
         Name == "evm.storage.bytes.length.load" ||
         Name == "evm.storage.bytes.short_data.load" ||
         Name == "evm.storage.bytes.long_elem.load";
}


// Environment/state reads whose result can be changed by an external or state
// write.  Folding an expression across one of these would reorder a state
// read and a state write.
bool isStateReadIntrinsic(const llvm::CallBase &Call) {
  if (isStorageReadCall(Call)) {
    return true;
  }
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr) {
    return false;
  }
  llvm::StringRef Name = Callee->getName();
  return Name == "evm_tload" || Name == "evm_balance" ||
         Name == "evm_selfbalance" || Name == "evm_returndatasize";
}


// EVM intrinsics whose execution or result is observable (external state
// changes, storage/transient writes, logs, aborts or metadata-tagged
// events/reverts).  Used to decide whether folding an expression across one of
// these instructions would change program order.
bool isSideEffectingEvmIntrinsic(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee != nullptr) {
    llvm::StringRef Name = Callee->getName();
    if (Name == "evm_call" || Name == "evm_callcode" ||
        Name == "evm_delegatecall" || Name == "evm_staticcall" ||
        Name == "evm_create" || Name == "evm_create2" ||
        Name == "evm_tstore" || Name == "evm_sstore" ||
        (Name.starts_with("evm.storage.") && Name.ends_with(".store")) ||
        Name == "evm_selfdestruct" || Name == "evm_revert" ||
        Name == "evm_return" || Name == "evm_log0" ||
        Name == "evm_log1" || Name == "evm_log2" ||
        Name == "evm_log3" || Name == "evm_log4") {
      return true;
    }
  }
  return getStringMetadata(Call, "notdec.solidity.revert").has_value() ||
         getStringMetadata(Call, "notdec.solidity.event").has_value();
}


// Instructions that can change storage (or external state): all storage writes,
// the EVM call/create family, SELFDESTRUCT, and rendered helper calls (which
// may read or write storage).
bool isStorageMutatingInstruction(const llvm::Instruction &I) {
  const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
  if (Call == nullptr) {
    return false;
  }
  const llvm::Function *Callee = Call->getCalledFunction();
  if (Callee == nullptr) {
    return false;
  }
  llvm::StringRef Name = Callee->getName();
  if (Name == "evm_sstore" ||
      (Name.starts_with("evm.storage.") && Name.ends_with(".store")) ||
      Name == "evm_call" || Name == "evm_callcode" ||
      Name == "evm_delegatecall" || Name == "evm_create" ||
      Name == "evm_create2" || Name == "evm_selfdestruct") {
    return true;
  }
  return isRenderedHelperCall(*Call);
}

// Follow a single-use value through single-use casts to the instruction that
// actually consumes it.  Returns null when the value has several users or a
// non-instruction user.
const llvm::Instruction *
finalUseThroughSingleUseCasts(const llvm::Instruction &Inst) {
  const llvm::Value *Current = &Inst;
  for (unsigned Depth = 0; Depth < 64; ++Depth) {
    if (!Current->hasOneUse()) {
      return nullptr;
    }
    const llvm::User *User = *Current->user_begin();
    const auto *UserInst = llvm::dyn_cast<llvm::Instruction>(User);
    if (UserInst == nullptr) {
      return nullptr;
    }
    if (const auto *Cast = llvm::dyn_cast<llvm::CastInst>(UserInst);
        Cast != nullptr && Cast->hasOneUse()) {
      Current = Cast;
      continue;
    }
    return UserInst;
  }
  return nullptr;
}

// A single-use rendered helper call is normally inlined at its unique use.
// That is only safe when no side-effecting instruction sits between the
// definition and the use; otherwise the inlined call would be reordered after
// the side effect.  The check runs in the post-fixed-point phase as well, where
// demoted slots and struct returns are final.
bool hasInterveningSideEffectBeforeSoleUse(const llvm::Instruction &Inst) {
  const llvm::Instruction *UseInst = finalUseThroughSingleUseCasts(Inst);
  if (UseInst == nullptr) {
    return false;
  }
  if (UseInst->getParent() != Inst.getParent()) {
    return true;
  }
  if (!Inst.comesBefore(UseInst)) {
    // The use is before the definition in the same block (loop back-edge).
    return true;
  }
  for (const llvm::Instruction *Cur = Inst.getNextNode();
       Cur != nullptr && Cur != UseInst; Cur = Cur->getNextNode()) {
    if (llvm::isa<llvm::StoreInst>(Cur)) {
      return true;
    }
    const auto *Call = llvm::dyn_cast<llvm::CallBase>(Cur);
    if (Call == nullptr) {
      continue;
    }
    if (const llvm::Function *Callee = Call->getCalledFunction();
        Callee != nullptr &&
        Callee->getName().starts_with("notdec_solidity_rewrite_")) {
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



// Raw LLVM value name for diagnostics/TODO comments.  This intentionally keeps
// characters such as '.' so the comment still points at the original IR value.
std::string llvmValueDebugName(const llvm::Value &V, llvm::StringRef Prefix) {
  if (V.hasName()) {
    return V.getName().str();
  }
  return Prefix.str();
}


std::optional<llvm::APInt> constantIntValue(const llvm::Value *V) {
  if (const auto *Int = llvm::dyn_cast_or_null<llvm::ConstantInt>(V)) {
    return Int->getValue();
  }
  return std::nullopt;
}


bool isAllOnesConstant(const llvm::Value *V) {
  std::optional<llvm::APInt> Int = constantIntValue(V);
  return Int.has_value() && Int->isAllOnes();
}


bool isZeroConstant(const llvm::Value *V) {
  std::optional<llvm::APInt> Int = constantIntValue(V);
  return Int.has_value() && Int->isZero();
}


std::optional<llvm::APInt> constantIntToPtrValue(const llvm::Value *V) {
  if (const auto *Inst = llvm::dyn_cast_or_null<llvm::IntToPtrInst>(V)) {
    return constantIntValue(Inst->getOperand(0));
  }
  if (const auto *Expr = llvm::dyn_cast_or_null<llvm::ConstantExpr>(V);
      Expr != nullptr && Expr->getOpcode() == llvm::Instruction::IntToPtr &&
      Expr->getNumOperands() == 1) {
    return constantIntValue(Expr->getOperand(0));
  }
  return std::nullopt;
}


std::optional<ExprPtr> evmEnvBuiltinExpr(llvm::StringRef Name) {
  if (Name == "evm_basefee") {
    return makeExpr(MemberAccessExpr{makeExpr(IdentifierExpr{"block"}),
                                     "basefee"});
  }
  if (Name == "evm_blobbasefee") {
    return makeExpr(MemberAccessExpr{makeExpr(IdentifierExpr{"block"}),
                                     "blobbasefee"});
  }
  if (Name == "evm_gas") {
    return makeExpr(CallExpr{makeExpr(IdentifierExpr{"gasleft"}), {}, {}});
  }
  if (Name == "evm_caller") {
    return makeExpr(MemberAccessExpr{makeExpr(IdentifierExpr{"msg"}),
                                     "sender"});
  }
  if (Name == "evm_calldatasize") {
    return makeExpr(MemberAccessExpr{
        makeExpr(MemberAccessExpr{makeExpr(IdentifierExpr{"msg"}), "data"}),
        "length"});
  }
  if (Name == "evm_callvalue") {
    if (currentContext().IsPayable) {
      return makeExpr(MemberAccessExpr{makeExpr(IdentifierExpr{"msg"}),
                                       "value"});
    }
    // msg.value is only legal in a payable function (solc 0.8), and the
    // generated entries are non-payable, so read the call value through the
    // assembly escape instead of dropping the whole expression that uses it.
    recordIntrinsicUse("__evm_callvalue");
    return makeExpr(CallExpr{makeExpr(IdentifierExpr{"__evm_callvalue"}),
                             {}, {}});
  }
  // Other environment builtins map to a single Solidity member access.  The
  // address-valued ones (tx.origin, block.coinbase, address(this)) are handled
  // by wordCastAddressExpr() at arithmetic/comparison sites.
  if (Name == "evm_gasprice") {
    return makeExpr(
        MemberAccessExpr{makeExpr(IdentifierExpr{"tx"}), "gasprice"});
  }
  if (Name == "evm_origin") {
    return makeExpr(MemberAccessExpr{makeExpr(IdentifierExpr{"tx"}), "origin"});
  }
  if (Name == "evm_timestamp") {
    return makeExpr(
        MemberAccessExpr{makeExpr(IdentifierExpr{"block"}), "timestamp"});
  }
  if (Name == "evm_number") {
    return makeExpr(
        MemberAccessExpr{makeExpr(IdentifierExpr{"block"}), "number"});
  }
  if (Name == "evm_chainid") {
    return makeExpr(
        MemberAccessExpr{makeExpr(IdentifierExpr{"block"}), "chainid"});
  }
  if (Name == "evm_gaslimit") {
    return makeExpr(
        MemberAccessExpr{makeExpr(IdentifierExpr{"block"}), "gaslimit"});
  }
  if (Name == "evm_prevrandao") {
    return makeExpr(
        MemberAccessExpr{makeExpr(IdentifierExpr{"block"}), "prevrandao"});
  }
  if (Name == "evm_coinbase") {
    return makeExpr(
        MemberAccessExpr{makeExpr(IdentifierExpr{"block"}), "coinbase"});
  }
  if (Name == "evm_address") {
    return makeExpr(CallExpr{makeExpr(IdentifierExpr{"address"}),
                             {makeExpr(IdentifierExpr{"this"})}, {}});
  }
  if (Name == "evm_selfbalance") {
    return makeExpr(MemberAccessExpr{
        makeExpr(CallExpr{makeExpr(IdentifierExpr{"address"}),
                          {makeExpr(IdentifierExpr{"this"})}, {}}),
        "balance"});
  }
  return std::nullopt;
}


std::string formatInteger(const llvm::APInt &Value) {
  // A one-bit value is a Solidity bool.  Emitting 0/1 would make recovered
  // conditions such as "if (0)" or "require(1)" fail to compile.
  if (Value.getBitWidth() == 1) {
    return Value.isZero() ? "false" : "true";
  }
  // Solidity decimal literals cannot express i256 values with the sign bit
  // set (Gigahorse emits masks such as i256 -1 / -256 directly).  Emit them
  // as uint256 arithmetic around type(uint256).max instead of an oversized
  // decimal literal.
  if (Value.getBitWidth() >= 256 && Value.isNegative()) {
    llvm::APInt Complement = ~Value;
    if (Complement.isZero()) {
      return "type(uint256).max";
    }
    llvm::SmallString<64> ComplementText;
    Complement.toString(ComplementText, 10, /*isSigned=*/false);
    return "(type(uint256).max - " + ComplementText.str().str() + ")";
  }
  llvm::SmallString<64> Text;
  Value.toString(Text, 10, /*isSigned=*/false);
  return Text.str().str();
}


std::optional<llvm::StringRef> binaryOperatorText(unsigned Opcode) {
  switch (Opcode) {
  case llvm::Instruction::Add:
    return "+";
  case llvm::Instruction::Sub:
    return "-";
  case llvm::Instruction::Mul:
    return "*";
  case llvm::Instruction::UDiv:
    return "/";
  case llvm::Instruction::URem:
    return "%";
  case llvm::Instruction::Shl:
    return "<<";
  case llvm::Instruction::LShr:
    return ">>";
  case llvm::Instruction::And:
    return "&";
  case llvm::Instruction::Xor:
    return "^";
  case llvm::Instruction::Or:
    return "|";
  default:
    return std::nullopt;
  }
}


std::optional<llvm::StringRef> logicalOperatorText(unsigned Opcode) {
  switch (Opcode) {
  case llvm::Instruction::And:
    return "&&";
  case llvm::Instruction::Or:
    return "||";
  default:
    return std::nullopt;
  }
}


std::optional<llvm::StringRef>
icmpPredicateText(llvm::CmpInst::Predicate Predicate) {
  switch (Predicate) {
  case llvm::CmpInst::ICMP_EQ:
    return "==";
  case llvm::CmpInst::ICMP_NE:
    return "!=";
  case llvm::CmpInst::ICMP_ULT:
  case llvm::CmpInst::ICMP_SLT:
    return "<";
  case llvm::CmpInst::ICMP_ULE:
  case llvm::CmpInst::ICMP_SLE:
    return "<=";
  case llvm::CmpInst::ICMP_UGT:
  case llvm::CmpInst::ICMP_SGT:
    return ">";
  case llvm::CmpInst::ICMP_UGE:
  case llvm::CmpInst::ICMP_SGE:
    return ">=";
  default:
    return std::nullopt;
  }
}


unsigned icmpPredicatePrecedence(llvm::CmpInst::Predicate Predicate) {
  switch (Predicate) {
  case llvm::CmpInst::ICMP_EQ:
  case llvm::CmpInst::ICMP_NE:
    return 3;
  default:
    return 4;
  }
}


std::optional<unsigned> logicalOperatorPrecedence(unsigned Opcode) {
  switch (Opcode) {
  case llvm::Instruction::Or:
    return 1;
  case llvm::Instruction::And:
    return 2;
  default:
    return std::nullopt;
  }
}


std::optional<unsigned> binaryOperatorPrecedence(unsigned Opcode) {
  switch (Opcode) {
  case llvm::Instruction::Add:
  case llvm::Instruction::Sub:
    return 10;
  case llvm::Instruction::Mul:
  case llvm::Instruction::UDiv:
  case llvm::Instruction::URem:
    return 20;
  case llvm::Instruction::Shl:
  case llvm::Instruction::LShr:
    return 8;
  case llvm::Instruction::And:
    return 7;
  case llvm::Instruction::Xor:
    return 6;
  case llvm::Instruction::Or:
    return 5;
  default:
    return std::nullopt;
  }
}


std::optional<llvm::StringRef> evmBinaryOperatorText(llvm::StringRef Name) {
  if (Name == "evm_div") {
    return "/";
  }
  if (Name == "evm_sdiv") {
    return "/";
  }
  if (Name == "evm_mod") {
    return "%";
  }
  if (Name == "evm_smod") {
    return "%";
  }
  if (Name == "evm_exp") {
    return "**";
  }
  return std::nullopt;
}


unsigned evmBinaryOperatorPrecedence(llvm::StringRef Name) {
  if (Name == "evm_exp") {
    return 25;
  }
  return 20;
}


std::optional<llvm::StringRef> evmShiftOperatorText(llvm::StringRef Name) {
  if (Name == "evm_shl") {
    return "<<";
  }
  if (Name == "evm_shr") {
    return ">>";
  }
  if (Name == "evm_sar") {
    return ">>";
  }
  return std::nullopt;
}


std::optional<std::string> evmSignExtendType(const llvm::Value *ByteIndex) {
  std::optional<llvm::APInt> Index = constantIntValue(ByteIndex);
  if (!Index.has_value() || Index->ugt(31)) {
    return std::nullopt;
  }
  return "int" + std::to_string((Index->getZExtValue() + 1) * 8);
}


std::optional<llvm::StringRef> evmTernaryBuiltinName(llvm::StringRef Name) {
  if (Name == "evm_addmod") {
    return "addmod";
  }
  if (Name == "evm_mulmod") {
    return "mulmod";
  }
  return std::nullopt;
}


const llvm::Value *bitwiseNotOperand(const llvm::BinaryOperator &Op) {
  if (Op.getOpcode() != llvm::Instruction::Xor) {
    return nullptr;
  }
  if (isAllOnesConstant(Op.getOperand(0))) {
    return Op.getOperand(1);
  }
  if (isAllOnesConstant(Op.getOperand(1))) {
    return Op.getOperand(0);
  }
  return nullptr;
}


bool rightOperandNeedsSamePrecedenceParentheses(llvm::StringRef Operator) {
  return Operator == "-" || Operator == "*" || Operator == "/" ||
         Operator == "%" ||
         Operator == "<<" || Operator == ">>";
}


bool leftOperandNeedsSamePrecedenceParentheses(llvm::StringRef Operator) {
  return Operator == "**";
}


// --- Fold-versus-local decision -------------------------------------------
// The use predicates themselves are shared with the llvm2c C backend
// (notdec-backends/Core/ValueUseAnalysis.h), so the two backends cannot drift.
// Here the decision is applied to the values whose duplication would be
// observable: calls to helper functions that the backend renders as real
// functions, since a call may read or write storage.  Pure arithmetic and evm
// builtin expressions keep their earlier folded rendering (printing the same
// value at each use is not observable for them).
bool isRenderedHelperCall(const llvm::CallBase &Call) {
  if (currentContext().Helpers == nullptr) {
    return false;
  }
  const llvm::Function *Callee = Call.getCalledFunction();
  return Callee != nullptr && currentContext().Helpers->count(Callee) != 0;
}


// The C backend caches when a value has no single same-block use (the LoadInst
// rule is a separate case and does not apply to the helper-call path here).
bool valueNeedsMaterialization(const llvm::Value &V) {
  const auto *Inst = llvm::dyn_cast<llvm::Instruction>(&V);
  if (Inst == nullptr) {
    return false;
  }
  const auto *Call = llvm::dyn_cast<llvm::CallBase>(Inst);
  if (Call == nullptr) {
    return false;
  }
  bool IsRenderedHelper = false;
  {
    std::unordered_map<const llvm::Value *, ExprPtr> Cache;
    ActiveValueExprCacheScope CacheScope(&Cache);
    IsRenderedHelper = renderedHelperCallExpr(*Call).has_value();
  }
  if (!IsRenderedHelper) {
    return false;
  }
  // A multi-word result is destructured into locals at the call position, not
  // cached as a single value.
  if (isMultiWordStructType(V.getType())) {
    return false;
  }
  if (V.getNumUses() == 0) {
    return false; // side effect only; emitted as a call statement
  }
  if (!core::onlyUsedInCurrentBlock(*Inst)) {
    return true;
  }
  return hasInterveningSideEffectBeforeSoleUse(*Inst);
}


bool hasRewriteHiddenMetadata(const llvm::Instruction &I) {
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I)) {
    const llvm::Function *Callee = Call->getCalledFunction();
    if (Callee != nullptr &&
        Callee->getName() == "notdec_solidity_rewrite_hidden") {
      return true;
    }
  }
  llvm::SmallVector<std::pair<unsigned, llvm::MDNode *>, 4> Metadata;
  I.getAllMetadataOtherThanDebugLoc(Metadata);
  if (Metadata.empty()) {
    return false;
  }
  llvm::SmallVector<llvm::StringRef, 16> KindNames;
  I.getContext().getMDKindNames(KindNames);
  for (const auto &Entry : Metadata) {
    if (Entry.first < KindNames.size() &&
        KindNames[Entry.first].starts_with(
            "notdec.solidity.rewrite_hidden")) {
      return true;
    }
  }
  return false;
}


bool isPureArithmeticMaterializationCall(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr) {
    return false;
  }
  llvm::StringRef Name = Callee->getName();
  return Name == "evm_shl" || Name == "evm_shr" || Name == "evm_sar" ||
         Name == "evm_add" || Name == "evm_sub" || Name == "evm_mul" ||
         Name == "evm_and" || Name == "evm_or" || Name == "evm_xor" ||
         Name == "evm_signextend" || Name == "evm_byte" ||
         Name == "llvm.usub.sat.i256" || Name == "llvm.umin.i256" ||
         Name == "llvm.umax.i256" || Name == "llvm.smin.i256" ||
         Name == "llvm.smax.i256";
}


bool isDoubleWeightMaterializationCall(const llvm::Instruction &I) {
  if (!I.getType()->isIntegerTy(256)) {
    return false;
  }
  const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
  if (Call == nullptr || Call->arg_size() < 2) {
    return false;
  }
  const llvm::Function *Callee = Call->getCalledFunction();
  if (Callee == nullptr) {
    return false;
  }
  llvm::StringRef Name = Callee->getName();
  return Name == "llvm.usub.sat.i256" || Name == "llvm.umin.i256" ||
         Name == "llvm.umax.i256" || Name == "llvm.smin.i256" ||
         Name == "llvm.smax.i256";
}

// A struct of words: what evm2llvm's private helpers return for a multi-value
// source function.


// A struct of words: what evm2llvm's private helpers return when the source
// function returns more than one value.
bool isMultiWordStructType(const llvm::Type *Type) {
  const auto *Struct = llvm::dyn_cast_or_null<llvm::StructType>(Type);
  if (Struct == nullptr || Struct->getNumElements() < 2) {
    return false;
  }
  return llvm::all_of(Struct->elements(), [](const llvm::Type *Element) {
    return Element->isIntegerTy(256);
  });
}


// Renders an SSA helper call as a Solidity call expression.  evm2llvm passes
// the four runtime pointers first; Solidity has them as implicit globals, so
// the matching arguments are dropped here and in the helper signature.
std::optional<ExprPtr> renderedHelperCallExpr(const llvm::CallBase &Call) {
  if (currentContext().Helpers == nullptr) {
    return std::nullopt;
  }
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr) {
    return std::nullopt;
  }
  auto It = currentContext().Helpers->find(Callee);
  if (It == currentContext().Helpers->end()) {
    return std::nullopt;
  }
  std::vector<ExprPtr> Arguments;
  for (unsigned I = It->second.RuntimeArgCount; I < Call.arg_size(); ++I) {
    // Helper formals are uint256 words, so address- and bool-valued operands
    // need the same coercion the backend applies at return/arithmetic sites.
    ExprPtr Argument = wordOperandExpr(valueExpr(*Call.getArgOperand(I)),
                                       *Call.getArgOperand(I));
    // A call whose arguments were not recovered is left unresolved: the
    // previous call-site TODO is kept instead of a call with placeholder
    // arguments.
    if (containsUnresolvedValue(Argument) ||
        containsBareDynamicValue(Argument)) {
      return std::nullopt;
    }
    Arguments.push_back(std::move(Argument));
  }
  return makeExpr(CallExpr{makeExpr(IdentifierExpr{It->second.Name}),
                           std::move(Arguments), {}});
}

} // namespace notdec::backend::solidity::detail
