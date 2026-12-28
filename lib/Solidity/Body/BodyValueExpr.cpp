#include "BodyBuilderInternal.h"

namespace notdec::backend::solidity::detail {



ExprPtr valueExprImpl(const llvm::Value &V, llvm::StringRef FallbackName) {
  // A value that was cached in a local variable is referenced by its name.
  if (currentContext().MaterializedValues != nullptr && &V != currentContext().SkipMaterializedValue) {
    if (auto It = currentContext().MaterializedValues->find(&V);
        It != currentContext().MaterializedValues->end()) {
      return makeExpr(IdentifierExpr{It->second});
    }
  }
  // A phi that the CFG builder turned into a dephication variable is read
  // through its declared local, not left as an unresolved SSA name.
  if (currentContext().PhiValueNames != nullptr) {
    if (auto It = currentContext().PhiValueNames->find(&V);
        It != currentContext().PhiValueNames->end()) {
      return makeExpr(IdentifierExpr{It->second});
    }
  }
  // A rewritten dynamic-buffer base is a symbolic allocation, not a word.
  if (std::optional<ExprPtr> AllocBase = allocBaseExpr(V)) {
    return *AllocBase;
  }
  if (V.getType()->isPointerTy() && isHostAllocationPointer(&V)) {
    if (std::optional<ExprPtr> Base = allocBaseForPointer(&V)) {
      return *Base;
    }
  }
  if (const auto *CE = llvm::dyn_cast<llvm::ConstantExpr>(&V);
      CE != nullptr && CE->getOpcode() == llvm::Instruction::IntToPtr) {
    if (const auto *CI =
            llvm::dyn_cast_or_null<llvm::ConstantInt>(CE->getOperand(0));
        CI != nullptr && CI->getBitWidth() > 1 && CI->getBitWidth() <= 256) {
      return makeExpr(LiteralExpr{formatInteger(CI->getValue()), ""});
    }
  }
  if (std::optional<llvm::APInt> Int = constantIntValue(&V)) {
    return makeExpr(LiteralExpr{formatInteger(*Int), ""});
  }
  if (const auto *Cast = llvm::dyn_cast<llvm::ZExtInst>(&V);
      Cast != nullptr && Cast->getSrcTy()->isIntegerTy(1)) {
    return valueExpr(*Cast->getOperand(0), FallbackName);
  }
  if (const auto *Freeze = llvm::dyn_cast<llvm::FreezeInst>(&V)) {
    const llvm::Value *Operand = Freeze->getOperand(0);
    const bool OperandIsMaterialized =
        currentContext().MaterializedValues != nullptr &&
        currentContext().MaterializedValues->find(Operand) !=
            currentContext().MaterializedValues->end();
    if (!Freeze->hasNUsesOrMore(2) ||
        !llvm::isa<llvm::CallBase>(Operand) || OperandIsMaterialized) {
      return valueExpr(*Operand, FallbackName);
    }
  }
  if (const auto *SExt = llvm::dyn_cast<llvm::SExtInst>(&V);
      SExt != nullptr && SExt->getSrcTy()->isIntegerTy(1)) {
    ExprPtr Cond = valueExpr(*SExt->getOperand(0));
    if (!containsUnresolvedValue(Cond) && !containsBareDynamicValue(Cond)) {
      if (!isBoolValuedExpr(Cond)) {
        Cond = makeBinaryExpr(std::move(Cond), "!=",
                              makeExpr(LiteralExpr{"0", ""}), 3);
      }
      return makeExpr(ConditionalExpr{
          std::move(Cond),
          makeExpr(LiteralExpr{"type(uint256).max", ""}),
          makeExpr(LiteralExpr{"0", ""})});
    }
  }
  if (const auto *Trunc = llvm::dyn_cast<llvm::TruncInst>(&V)) {
    ExprPtr Src = valueExpr(*Trunc->getOperand(0));
    if (!containsUnresolvedValue(Src) && !containsBareDynamicValue(Src)) {
      unsigned DstBits = Trunc->getType()->getIntegerBitWidth();
      ExprPtr WordSrc = wordOperandExpr(std::move(Src), *Trunc->getOperand(0));
      if (DstBits == 1) {
        ExprPtr Masked = makeBinaryExpr(std::move(WordSrc), "&",
                                        makeExpr(LiteralExpr{"1", ""}), 7);
        return makeBinaryExpr(std::move(Masked), "!=",
                              makeExpr(LiteralExpr{"0", ""}), 3);
      }
      if (DstBits > 1 && DstBits < 256) {
        llvm::APInt Mask = llvm::APInt::getLowBitsSet(256, DstBits);
        return makeBinaryExpr(std::move(WordSrc), "&",
                              makeExpr(LiteralExpr{formatInteger(Mask), ""}), 7);
      }
    }
  }
  if (const auto *Cmp = llvm::dyn_cast<llvm::ICmpInst>(&V)) {
    if (Cmp->getPredicate() == llvm::CmpInst::ICMP_EQ ||
        Cmp->getPredicate() == llvm::CmpInst::ICMP_NE) {
      // EVM zero checks around OR represent all-zero / any-nonzero bools.
      const llvm::Value *Compared = nullptr;
      if (isZeroConstant(Cmp->getOperand(0))) {
        Compared = Cmp->getOperand(1);
      } else if (isZeroConstant(Cmp->getOperand(1))) {
        Compared = Cmp->getOperand(0);
      }
      const auto *Or = llvm::dyn_cast_or_null<llvm::BinaryOperator>(Compared);
      if (Or != nullptr && Or->getOpcode() == llvm::Instruction::Or) {
        unsigned LogicalPrecedence = Cmp->getPredicate() ==
                                             llvm::CmpInst::ICMP_EQ
                                         ? 2
                                         : 1;
        llvm::StringRef CompareOp =
            Cmp->getPredicate() == llvm::CmpInst::ICMP_EQ ? "==" : "!=";
        llvm::StringRef LogicalOp =
            Cmp->getPredicate() == llvm::CmpInst::ICMP_EQ ? "&&" : "||";
        return makeBinaryExpr(makeZeroCompareExpr(*Or->getOperand(0), CompareOp),
                              LogicalOp,
                              makeZeroCompareExpr(*Or->getOperand(1), CompareOp),
                              LogicalPrecedence);
      }
    }
    if (std::optional<llvm::StringRef> Operator =
            icmpPredicateText(Cmp->getPredicate())) {
      unsigned Precedence = icmpPredicatePrecedence(Cmp->getPredicate());
      ExprPtr Left = valueExpr(*Cmp->getOperand(0));
      ExprPtr Right = valueExpr(*Cmp->getOperand(1));
      if (needsWordOperandCast(*Operator)) {
        if (Cmp->isSigned()) {
          Left = signedWordExpr(std::move(Left), *Cmp->getOperand(0),
                                /*KeepPlainDecimalLiteral=*/true);
          Right = signedWordExpr(std::move(Right), *Cmp->getOperand(1),
                                 /*KeepPlainDecimalLiteral=*/true);
        } else {
          Left = wordOperandExpr(std::move(Left), *Cmp->getOperand(0), false);
          Right = wordOperandExpr(std::move(Right), *Cmp->getOperand(1), false);
        }
      }
      return makeExpr(BinaryExpr{std::move(Left), Operator->str(),
                                 std::move(Right), Precedence, false, true});
    }
  }
  if (const auto *Select = llvm::dyn_cast<llvm::SelectInst>(&V)) {
    ExprPtr Cond = valueExpr(*Select->getCondition());
    ExprPtr TrueVal = valueExpr(*Select->getTrueValue());
    ExprPtr FalseVal = valueExpr(*Select->getFalseValue());
    if (!containsUnresolvedValue(Cond) && !containsBareDynamicValue(Cond) &&
        !containsUnresolvedValue(TrueVal) && !containsBareDynamicValue(TrueVal) &&
        !containsUnresolvedValue(FalseVal) && !containsBareDynamicValue(FalseVal)) {
      if (!isBoolValuedExpr(Cond)) {
        Cond = makeBinaryExpr(std::move(Cond), "!=",
                              makeExpr(LiteralExpr{"0", ""}), 3);
      }
      if (Select->getType()->isIntegerTy(1)) {
        if (const auto *TC = llvm::dyn_cast<llvm::ConstantInt>(Select->getTrueValue());
            TC != nullptr && TC->isOne()) {
          return makeBinaryExpr(std::move(Cond), "||", std::move(FalseVal), 1);
        }
        if (const auto *FC = llvm::dyn_cast<llvm::ConstantInt>(Select->getFalseValue());
            FC != nullptr && FC->isZero()) {
          return makeBinaryExpr(std::move(Cond), "&&", std::move(TrueVal), 2);
        }
        return makeExpr(ConditionalExpr{std::move(Cond), std::move(TrueVal),
                                        std::move(FalseVal)});
      }
      if (Select->getType()->isIntegerTy(256)) {
        return makeExpr(ConditionalExpr{
            std::move(Cond),
            wordOperandExpr(std::move(TrueVal), *Select->getTrueValue()),
            wordOperandExpr(std::move(FalseVal), *Select->getFalseValue())});
      }
    }
  }
  if (const auto *Op = llvm::dyn_cast<llvm::BinaryOperator>(&V)) {
    if (std::optional<llvm::APInt> Folded = evalConstantWord(Op)) {
      return makeExpr(LiteralExpr{formatInteger(*Folded), ""});
    }
    if ((Op->getOpcode() == llvm::Instruction::SDiv ||
         Op->getOpcode() == llvm::Instruction::UDiv ||
         Op->getOpcode() == llvm::Instruction::SRem ||
         Op->getOpcode() == llvm::Instruction::URem)) {
      if (const auto *Divisor =
              llvm::dyn_cast<llvm::ConstantInt>(Op->getOperand(1));
          Divisor != nullptr && Divisor->isZero()) {
        return makeExpr(UnresolvedValueExpr{"division by zero"});
      }
    }
    if (const llvm::Value *Operand = bitwiseNotOperand(*Op)) {
      if (Op->getType()->isIntegerTy(1)) {
        return makeExpr(UnaryExpr{"!", valueExpr(*Operand), true, 30});
      }
      // Solidity's `~` on an int_const produces a signed literal and then
      // fails when combined with uint256 operands.  Wordify the operand tree
      // (literals become uint256(...)) while keeping identifier arithmetic
      // readable, e.g. `~(arg0 + arg1)`.
      ExprPtr OperandExpr = wordifyOperand(valueExpr(*Operand));
      return makeExpr(UnaryExpr{"~", std::move(OperandExpr), true, 30});
    }
    if (Op->getType()->isIntegerTy(1) &&
        Op->getOpcode() == llvm::Instruction::Xor) {
      // Solidity has no bool ^ bool; an i1 xor is boolean inequality.  Both
      // sides are usually comparisons at the same precedence, so they need
      // explicit parentheses.
      return makeExpr(BinaryExpr{valueExpr(*Op->getOperand(0)), "!=",
                                 valueExpr(*Op->getOperand(1)), 3,
                                 /*ParenthesizeLeftOnEqual=*/true,
                                 /*ParenthesizeRightOnEqual=*/true});
    }
    if (std::optional<llvm::StringRef> Operator =
            logicalOperatorText(Op->getOpcode());
        Op->getType()->isIntegerTy(1) && Operator.has_value()) {
      // LLVM keeps pure bool connectives as i1 and/or.
      unsigned Precedence = *logicalOperatorPrecedence(Op->getOpcode());
      return makeBinaryExpr(valueExpr(*Op->getOperand(0)), *Operator,
                            valueExpr(*Op->getOperand(1)), Precedence);
    }
    if (std::optional<llvm::StringRef> Operator =
            binaryOperatorText(Op->getOpcode())) {
      unsigned Precedence = *binaryOperatorPrecedence(Op->getOpcode());
      bool AllowSigned = Op->getOpcode() == llvm::Instruction::SDiv ||
                         Op->getOpcode() == llvm::Instruction::SRem ||
                         Op->getOpcode() == llvm::Instruction::AShr;
      return makeBinaryExpr(
          wordOperandExpr(valueExpr(*Op->getOperand(0)), *Op->getOperand(0),
                          AllowSigned),
          *Operator,
          wordOperandExpr(valueExpr(*Op->getOperand(1)), *Op->getOperand(1),
                          AllowSigned),
          Precedence);
    }
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&V)) {
    const llvm::Function *Callee = Call->getCalledFunction();
    if (std::optional<ExprPtr> StorageExpr = storageHelperExpr(*Call)) {
      if (!rendersAsContainerStateVariable(*StorageExpr)) {
        return *StorageExpr;
      }
      // Nested mapping/array accesses such as `slot_1[k1]` still denote a
      // container and cannot be used as a word in arithmetic, returns, or
      // events.  Recover the recursive slot address; if that is unavailable,
      // fall through to the normal fallback instead of emitting a container.
      if (std::optional<ExprPtr> Addr = storageSlotAddressExpr(*Call)) {
        return *Addr;
      }
    }
    // A storage reference helper evaluated directly as a word (outside
    // load/store/packed/field) is a raw slot address, not a loaded value.
    // This also covers helpers that storageHelperExpr() declines to render;
    // recover the recursive slot address instead of leaving an unresolved
    // placeholder.
    if (Callee != nullptr &&
        (Callee->getName() == "evm.storage.map.value" ||
         Callee->getName() == "evm.storage.dynamic_array.elem" ||
         Callee->getName() == "evm.storage.static_array.elem")) {
      if (std::optional<ExprPtr> Addr = storageSlotAddressExpr(*Call)) {
        return *Addr;
      }
    }
    // A storage read whose slot the contract-level recovery could not name is
    // still a real slot word read; keep it representable through the prelude
    // instead of collapsing it to an unresolved placeholder.  Named slots were
    // already turned into their state variable by storageHelperExpr() above.
    if (Callee != nullptr && Callee->getName() == "evm_sload" &&
        Call->arg_size() >= 1) {
      ExprPtr SlotExpr = valueExpr(*Call->getArgOperand(0));
      if (!containsBareDynamicValue(SlotExpr) &&
          !containsUnresolvedValue(SlotExpr)) {
        recordIntrinsicUse("__evm_sload");
        return makeExpr(CallExpr{
            makeExpr(IdentifierExpr{"__evm_sload"}),
            {wordOperandExpr(std::move(SlotExpr), *Call->getArgOperand(0))},
            {}});
      }
    }
    if (std::optional<ExprPtr> CallEscape = evmCallEscapeExpr(*Call)) {
      return *CallEscape;
    }
    if (std::optional<ExprPtr> BuiltinEscape = evmBuiltinEscapeExpr(*Call)) {
      return *BuiltinEscape;
    }
    if (Callee != nullptr && Call->arg_size() == 2 &&
        Call->getType()->isIntegerTy(256)) {
      llvm::StringRef Name = Callee->getName();
      if (Name == "llvm.abs.i256") {
        ExprPtr U = wordOperandExpr(valueExpr(*Call->getArgOperand(0)),
                                    *Call->getArgOperand(0),
                                    /*AllowSigned=*/false);
        if (!containsUnresolvedValue(U) && !containsBareDynamicValue(U)) {
          bool IsUint256Call = false;
          if (const auto *CallExprNode =
                  U == nullptr ? nullptr : std::get_if<CallExpr>(&U->Node)) {
            if (CallExprNode->Callee != nullptr) {
              if (const auto *Callee =
                      std::get_if<IdentifierExpr>(
                          &CallExprNode->Callee->Node)) {
                IsUint256Call = Callee->Name == "uint256";
              }
            }
          }
          if (!IsUint256Call) {
            U = makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint256"}),
                                  {U}, {}});
          }
          ExprPtr SignedU = makeExpr(CallExpr{
              makeExpr(IdentifierExpr{"int256"}), {U}, {}});
          ExprPtr IsNegative = makeBinaryExpr(
              std::move(SignedU), "<", makeExpr(LiteralExpr{"0", ""}), 4);
          ExprPtr Complement =
              makeExpr(UnaryExpr{"~", U, /*Prefix=*/true, 30});
          ExprPtr Negated = makeBinaryExpr(
              std::move(Complement), "+",
              makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint256"}),
                                {makeExpr(LiteralExpr{"1", ""})}, {}}),
              11);
          return makeExpr(ConditionalExpr{std::move(IsNegative),
                                          std::move(Negated), U});
        }
      }
      if (Name == "llvm.umin.i256" || Name == "llvm.umax.i256" ||
          Name == "llvm.smin.i256" || Name == "llvm.smax.i256" ||
          Name == "llvm.usub.sat.i256") {
        ExprPtr L = wordOperandExpr(valueExpr(*Call->getArgOperand(0)),
                                    *Call->getArgOperand(0));
        ExprPtr R = wordOperandExpr(valueExpr(*Call->getArgOperand(1)),
                                    *Call->getArgOperand(1));
        if (!containsUnresolvedValue(L) && !containsBareDynamicValue(L) &&
            !containsUnresolvedValue(R) && !containsBareDynamicValue(R)) {
          if (Name == "llvm.umin.i256" || Name == "llvm.umax.i256") {
            const char *CmpOp = (Name == "llvm.umin.i256") ? "<" : ">";
            return makeExpr(ConditionalExpr{
                makeBinaryExpr(L, CmpOp, R, 4), L, R});
          }
          if (Name == "llvm.smin.i256" || Name == "llvm.smax.i256") {
            const char *CmpOp = (Name == "llvm.smin.i256") ? "<" : ">";
            ExprPtr SignedL = makeExpr(CallExpr{
                makeExpr(IdentifierExpr{"int256"}), {L}, {}});
            ExprPtr SignedR = makeExpr(CallExpr{
                makeExpr(IdentifierExpr{"int256"}), {R}, {}});
            return makeExpr(ConditionalExpr{
                makeBinaryExpr(std::move(SignedL), CmpOp, std::move(SignedR), 4),
                L, R});
          }
          // llvm.usub.sat.i256
          return makeExpr(ConditionalExpr{
              makeBinaryExpr(L, ">", R, 4),
              makeBinaryExpr(L, "-", R, 11),
              makeExpr(LiteralExpr{"0", ""})});
        }
      }
    }
    if (Callee != nullptr && Call->arg_size() == 1) {
      if (std::optional<ExprPtr> Builtin =
              evmEnvBuiltinExpr(Callee->getName())) {
        return *Builtin;
      }
      if (Callee->getName() == "evm_msize") {
        // The memory handle argument is one of the four runtime pointers the
        // generated Solidity does not declare.
        recordIntrinsicUse("__evm_msize");
        return makeExpr(
            CallExpr{makeExpr(IdentifierExpr{"__evm_msize"}), {}, {}});
      }
    }
    if (Callee != nullptr && Call->arg_size() == 3) {
      if (Callee->getName() == "evm_sha3") {
        // evm_sha3(mem, offset, size) -> the keccak256 escape; the memory
        // handle is one of the implicit runtime pointers.
        ExprPtr OffsetExpr = valueExpr(*Call->getArgOperand(1));
        ExprPtr SizeExpr = valueExpr(*Call->getArgOperand(2));
        if (!containsBareDynamicValue(OffsetExpr) &&
            !containsBareDynamicValue(SizeExpr) &&
            !containsUnresolvedValue(OffsetExpr) &&
            !containsUnresolvedValue(SizeExpr)) {
          recordIntrinsicUse("__evm_sha3");
          return makeExpr(CallExpr{
              makeExpr(IdentifierExpr{"__evm_sha3"}),
              {wordOperandExpr(std::move(OffsetExpr), *Call->getArgOperand(1)),
               wordOperandExpr(std::move(SizeExpr), *Call->getArgOperand(2))},
              {}});
        }
      }
      if (std::optional<llvm::StringRef> Builtin =
              evmTernaryBuiltinName(Callee->getName())) {
        return makeExpr(CallExpr{makeExpr(IdentifierExpr{Builtin->str()}),
                                 callArgExprs(*Call), {}});
      }
    }
    if (Callee != nullptr && Call->arg_size() == 2) {
      if (Callee->getName() == "evm_balance") {
        // evm_balance(env, addr) -> address(uint160(addr)).balance
        ExprPtr Address =
            makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint160"}),
                              {valueExpr(*Call->getArgOperand(1))}, {}});
        Address = makeExpr(CallExpr{makeExpr(IdentifierExpr{"address"}),
                                    {std::move(Address)}, {}});
        return makeExpr(MemberAccessExpr{std::move(Address), "balance"});
      }
      if (Callee->getName() == "evm_signextend") {
        if (std::optional<std::string> Type =
                evmSignExtendType(Call->getArgOperand(0))) {
          // Solidity only allows explicit conversions between same-size
          // integers or within one signedness, so a narrow signed type cannot
          // be applied to a word operand directly.  Route through the
          // same-size signed type; the narrow cast still truncates and
          // sign-extends, which is exactly evm_signextend's semantics.
          ExprPtr Operand =
              wordCastAddressExpr(valueExpr(*Call->getArgOperand(1)));
          if (needsSignedWidthBridge(Operand, *Type)) {
            Operand = makeExpr(CallExpr{makeExpr(IdentifierExpr{"int256"}),
                                        {std::move(Operand)}, {}});
          }
          return makeExpr(CallExpr{makeExpr(IdentifierExpr{std::move(*Type)}),
                                   {std::move(Operand)}, {}});
        }
      }
      if (Callee->getName() == "evm_calldataload") {
        // A calldata word read the access pass did not rewrite (no calldata
        // view in scope): keep it representable through the assembly prelude.
        recordIntrinsicUse("__evm_calldataload");
        return makeExpr(CallExpr{
            makeExpr(IdentifierExpr{"__evm_calldataload"}),
            {wordOperandExpr(valueExpr(*Call->getArgOperand(1)),
                             *Call->getArgOperand(1))},
            {}});
      }
      if (std::optional<llvm::StringRef> Operator =
              evmShiftOperatorText(Callee->getName())) {
        constexpr unsigned Precedence = 8;
        bool SignedShift = Callee->getName() == "evm_sar";
        ExprPtr Left =
            SignedShift
                ? signedWordExpr(valueExpr(*Call->getArgOperand(1)),
                                 *Call->getArgOperand(1))
                : wordOperandExpr(valueExpr(*Call->getArgOperand(1)),
                                  *Call->getArgOperand(1), /*AllowSigned=*/false);
        ExprPtr Right =
            wordOperandExpr(valueExpr(*Call->getArgOperand(0)),
                            *Call->getArgOperand(0), /*AllowSigned=*/false);
        return makeBinaryExpr(
            std::move(Left), *Operator, std::move(Right),
            Precedence);
      }
      if (std::optional<llvm::StringRef> Operator =
              evmBinaryOperatorText(Callee->getName())) {
        unsigned Precedence = evmBinaryOperatorPrecedence(Callee->getName());
        bool SignedOp = Callee->getName() == "evm_sdiv" ||
                        Callee->getName() == "evm_smod";
        ExprPtr Left =
            SignedOp
                ? signedWordExpr(valueExpr(*Call->getArgOperand(0)),
                                 *Call->getArgOperand(0))
                : wordOperandExpr(valueExpr(*Call->getArgOperand(0)),
                                  *Call->getArgOperand(0), /*AllowSigned=*/false);
        ExprPtr Right =
            SignedOp
                ? signedWordExpr(valueExpr(*Call->getArgOperand(1)),
                                 *Call->getArgOperand(1))
                : wordOperandExpr(valueExpr(*Call->getArgOperand(1)),
                                  *Call->getArgOperand(1), /*AllowSigned=*/false);
        return makeBinaryExpr(
            std::move(Left), *Operator, std::move(Right),
            Precedence);
      }
    }
    if (!Call->getType()->isVoidTy()) {
      // Scalar ABI decoder results carry the same argument-index annotation as
      // the extractvalue path.
      if (std::optional<ExprPtr> Argument =
              annotatedAbiArgumentExpr(*Call)) {
        return *Argument;
      }
      if (std::optional<ExprPtr> HelperCall = renderedHelperCallExpr(*Call)) {
        return *HelperCall;
      }
      std::string Text =
          Callee == nullptr ? std::string("<indirect call>")
                            : Callee->getName().str();
      return makeExpr(UnresolvedValueExpr{std::move(Text)});
    }
  }
  if (const auto *Extract = llvm::dyn_cast<llvm::ExtractValueInst>(&V)) {
    if (std::optional<ExprPtr> Argument =
            annotatedAbiArgumentExpr(*Extract)) {
      return *Argument;
    }
    // A word destructured out of a multi-word helper call reads its local.
    if (currentContext().StructReturns != nullptr && Extract->getNumIndices() == 1) {
      if (const auto *Call =
              llvm::dyn_cast_or_null<llvm::CallBase>(Extract->getAggregateOperand())) {
        auto It = currentContext().StructReturns->find(Call);
        if (It != currentContext().StructReturns->end()) {
          unsigned Index = Extract->getIndices().front();
          if (Index < It->second.size()) {
            return makeExpr(IdentifierExpr{It->second[Index]});
          }
        }
      }
    }
    llvm::StringRef Name = Extract->getName();
    return makeExpr(UnresolvedValueExpr{
        Name.empty() ? std::string("extractvalue") : Name.str()});
  }
  if (const auto *Load = llvm::dyn_cast<llvm::LoadInst>(&V)) {
    // A demoted SSA value: read the local its slot was rendered as.
    if (const std::string *Slot = demotedSlotName(Load->getPointerOperand())) {
      if (Load->getType()->isIntegerTy(1)) {
        return makeBinaryExpr(makeExpr(IdentifierExpr{*Slot}), "!=",
                              makeExpr(LiteralExpr{"0", ""}), 3);
      }
      return makeExpr(IdentifierExpr{*Slot});
    }
    // A dynamic argument's ABI tail length is "<arg>.length"; this also feeds
    // the stores that build the return value, so it must run before the
    // unresolved-load fallback.
    if (std::optional<ExprPtr> Length = annotatedAbiLengthExpr(*Load)) {
      return *Length;
    }
    // Prefer the pass-provided ABI argument index: it also covers plain
    // calldata loads and helper offsets the local shape matcher cannot see.
    if (std::optional<ExprPtr> Argument =
            annotatedAbiArgumentExpr(*Load)) {
      return *Argument;
    }
    if (std::optional<ExprPtr> Raw = rawCalldataLoadExpr(*Load)) {
      return *Raw;
    }
    if (std::optional<ExprPtr> Raw = rawMemoryLoadExpr(*Load)) {
      return *Raw;
    }
    if (std::optional<ExprPtr> Raw = rawAllocLoadExpr(*Load)) {
      return *Raw;
    }
    if (std::optional<unsigned> ArgIndex = matchCalldataArgumentIndex(*Load)) {
      constexpr unsigned kRuntimeArgs = 4;
      const unsigned NameIndex = kRuntimeArgs + *ArgIndex;
      if (currentContext().ArgumentNames != nullptr &&
          NameIndex < currentContext().ArgumentNames->size() &&
          !(*currentContext().ArgumentNames)[NameIndex].empty() &&
          isWordLikeParameter((*currentContext().ArgumentNames)[NameIndex])) {
        return makeExpr(IdentifierExpr{(*currentContext().ArgumentNames)[NameIndex]});
      }
    }
    // Loads without a recovered variable/materialized payload are fallback
    // values; do not leak the raw SSA name into Solidity.
    llvm::StringRef Name = Load->getName();
    return makeExpr(UnresolvedValueExpr{
        Name.empty() ? std::string("load") : Name.str()});
  }
  if (const auto *Arg = llvm::dyn_cast<llvm::Argument>(&V)) {
    if (const llvm::Function *Parent = Arg->getParent();
        Parent != nullptr && Parent->getName().starts_with("public_") &&
        Arg->getArgNo() >= 4 && Arg->getType()->isIntegerTy(256)) {
      bool HasUser = false;
      bool AllConstantCalls = true;
      std::optional<llvm::APInt> CommonConst;
      for (const llvm::User *U : Parent->users()) {
        HasUser = true;
        const auto *CB = llvm::dyn_cast<const llvm::CallBase>(U);
        if (CB == nullptr || CB->getCalledFunction() != Parent ||
            Arg->getArgNo() >= CB->arg_size()) {
          AllConstantCalls = false;
          break;
        }
        const auto *CI = llvm::dyn_cast<const llvm::ConstantInt>(
            CB->getArgOperand(Arg->getArgNo()));
        if (CI == nullptr) {
          AllConstantCalls = false;
          break;
        }
        if (!CommonConst) {
          CommonConst = CI->getValue().zextOrTrunc(256);
        } else if (*CommonConst != CI->getValue().zextOrTrunc(256)) {
          AllConstantCalls = false;
          break;
        }
      }
      if (HasUser && AllConstantCalls && CommonConst) {
        return makeExpr(LiteralExpr{formatInteger(*CommonConst), ""});
      }
    }
    if (currentContext().ArgumentNames != nullptr &&
        Arg->getArgNo() < currentContext().ArgumentNames->size()) {
      const std::string &Name = (*currentContext().ArgumentNames)[Arg->getArgNo()];
      // A trailing word formal may reuse a dynamic ABI parameter's name; the
      // bare identifier is not a word expression in that case (member accesses
      // like ".length" are built explicitly elsewhere).
      if (!Name.empty() &&
          !containsBareDynamicValue(makeExpr(IdentifierExpr{Name}))) {
        return makeExpr(IdentifierExpr{Name});
      }
    }
  }

  // Any remaining SSA name is not declared in the generated Solidity: the
  // backend does not materialize locals.  Emit an explicit unresolved
  // placeholder instead of an undeclared identifier, and let condition
  // recovery fall back to TODO when such a value reaches a branch.
  std::string Name = V.hasName() ? V.getName().str() : FallbackName.str();
  if (currentContext().ParameterTypes != nullptr &&
      currentContext().ParameterTypes->count(Name) != 0 &&
      !containsBareDynamicValue(makeExpr(IdentifierExpr{Name}))) {
    return makeExpr(IdentifierExpr{std::move(Name)});
  }
  if (currentContext().StorageSlots != nullptr) {
    for (const auto &[Slot, Info] : *currentContext().StorageSlots) {
      (void)Slot;
      if (Info.Name == Name) {
        return makeExpr(IdentifierExpr{std::move(Name)});
      }
    }
  }
  return makeExpr(UnresolvedValueExpr{std::move(Name)});
}


ExprPtr valueExpr(const llvm::Value &V, llvm::StringRef FallbackName) {
  const bool UseCache = currentContext().ValueExprCache != nullptr &&
                        currentContext().SkipMaterializedValue == nullptr &&
                        FallbackName == "ret0";
  if (UseCache) {
    if (auto It = currentContext().ValueExprCache->find(&V);
        It != currentContext().ValueExprCache->end()) {
      return It->second;
    }
  }
  ExprPtr Result = valueExprImpl(V, FallbackName);
  if (UseCache) {
    (*currentContext().ValueExprCache)[&V] = Result;
  }
  return Result;
}

} // namespace notdec::backend::solidity::detail
