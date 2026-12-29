#include "BodyBuilderInternal.h"

namespace notdec::backend::solidity::detail {

namespace {

bool isFoldableEvmArithmeticCall(llvm::StringRef Name) {
  return Name == "evm_shl" || Name == "evm_shr" || Name == "evm_sar" ||
         Name == "evm_exp" || Name == "evm_div" || Name == "evm_mod" ||
         Name == "evm_sdiv" || Name == "evm_smod" ||
         Name == "evm_signextend";
}

bool isSignedResultEvmArithmeticCall(llvm::StringRef Name) {
  return Name == "evm_sdiv" || Name == "evm_smod" ||
         Name == "evm_sar" || Name == "evm_signextend";
}

ExprPtr foldedEvmConstantExpr(const llvm::APInt &Folded,
                              bool SignedResult) {
  ExprPtr Literal = makeExpr(LiteralExpr{formatInteger(Folded), ""});
  if (SignedResult && Folded.getBitWidth() > 1 && Folded.isNegative()) {
    // formatInteger() renders sign-bit-set words through type(uint256).max,
    // which is a uint256 expression.  Signed-returning EVM operations must
    // produce an explicitly int256-typed constant when returned directly from
    // an int256 function; Solidity rejects an implicit uint256 -> int256
    // conversion.
    return makeExpr(CallExpr{makeExpr(IdentifierExpr{"int256"}),
                             {std::move(Literal)}, {}});
  }
  return Literal;
}

bool isSafelyNativeEvmDivision(const llvm::CallBase &Call,
                               llvm::StringRef Name) {
  if (Call.arg_size() != 2) {
    return false;
  }
  std::optional<llvm::APInt> Divisor = evalConstantWord(Call.getArgOperand(1));
  if (!Divisor.has_value() || Divisor->isZero()) {
    return false;
  }
  // Solidity `int256 % -1` / `int256 / -1` reverts for the signed minimum,
  // while EVM sdiv/smod wraps to min / 0.  Constant pairs are folded earlier,
  // so a remaining constant -1 divisor with a dynamic numerator must use the
  // EVM-semantic intrinsic unless CheckedBoundsPass proved the guard.
  if ((Name == "evm_sdiv" || Name == "evm_smod") && Divisor->isAllOnes()) {
    return false;
  }
  return true;
}

bool abiGuardRevertBlock(const llvm::BasicBlock *BB) {
  if (BB == nullptr) {
    return false;
  }
  bool HasRevert = false;
  for (const llvm::Instruction &I : *BB) {
    const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
    if (Call == nullptr || Call->getCalledFunction() == nullptr) {
      continue;
    }
    if (Call->getCalledFunction()->getName() == "evm_revert") {
      HasRevert = true;
      break;
    }
  }
  return HasRevert && BB->getTerminator() != nullptr &&
         llvm::isa<llvm::UnreachableInst>(BB->getTerminator());
}

bool conditionImpliesIndexLessThanLength(const llvm::Value *Condition,
                                         bool ValidWhenTrue,
                                         const llvm::Value *Index,
                                         const llvm::Value *Length,
                                         unsigned Depth = 0) {
  if (Condition == nullptr || Depth > 8) {
    return false;
  }
  if (const auto *Z = llvm::dyn_cast<llvm::ZExtInst>(Condition)) {
    if (Z->getSrcTy()->isIntegerTy(1)) {
      return conditionImpliesIndexLessThanLength(
          Z->getOperand(0), ValidWhenTrue, Index, Length, Depth + 1);
    }
  }
  if (const auto *X = llvm::dyn_cast<llvm::BinaryOperator>(Condition);
      X != nullptr && X->getType()->isIntegerTy(1) &&
      X->getOpcode() == llvm::Instruction::Xor) {
    for (unsigned I = 0; I < 2; ++I) {
      if (const auto *CI =
              llvm::dyn_cast<llvm::ConstantInt>(X->getOperand(I));
          CI != nullptr && CI->getBitWidth() == 1 && CI->isOne()) {
        return conditionImpliesIndexLessThanLength(
            X->getOperand(1 - I), !ValidWhenTrue, Index, Length, Depth + 1);
      }
    }
  }
  const auto *Cmp = llvm::dyn_cast<llvm::ICmpInst>(Condition);
  if (Cmp == nullptr) {
    return false;
  }
  llvm::CmpInst::Predicate P = Cmp->getPredicate();
  if (P == llvm::CmpInst::ICMP_EQ || P == llvm::CmpInst::ICMP_NE) {
    auto IsZero = [](const llvm::Value *V) {
      std::optional<llvm::APInt> C = constantIntValue(V);
      return C.has_value() && C->isZero();
    };
    auto IsBooleanValue = [](const llvm::Value *V) {
      if (V->getType()->isIntegerTy(1)) {
        return true;
      }
      const auto *Z = llvm::dyn_cast<llvm::ZExtInst>(V);
      return Z != nullptr && Z->getSrcTy()->isIntegerTy(1);
    };
    const llvm::Value *A = Cmp->getOperand(0);
    const llvm::Value *B = Cmp->getOperand(1);
    const llvm::Value *W = nullptr;
    if (IsZero(A) && IsBooleanValue(B)) {
      W = B;
    } else if (IsZero(B) && IsBooleanValue(A)) {
      W = A;
    }
    if (W != nullptr) {
      bool PredTrueMeansNonZero = (P == llvm::CmpInst::ICMP_NE);
      bool InnerValidWhenTrue = (ValidWhenTrue == PredTrueMeansNonZero);
      return conditionImpliesIndexLessThanLength(
          W, InnerValidWhenTrue, Index, Length, Depth + 1);
    }
    return false;
  }
  const llvm::Value *A = Cmp->getOperand(0);
  const llvm::Value *B = Cmp->getOperand(1);
  // Strict Index < Length only.  The negated non-strict forms
  // `!(Length < Index)` / `!(Index > Length)` mean Index <= Length and must
  // never authorize an unchecked element load.
  if (P == llvm::CmpInst::ICMP_ULT && A == Index && B == Length) {
    return ValidWhenTrue;
  }
  if (P == llvm::CmpInst::ICMP_UGT && A == Length && B == Index) {
    return ValidWhenTrue;
  }
  if (P == llvm::CmpInst::ICMP_UGE && A == Index && B == Length) {
    return !ValidWhenTrue;
  }
  if (P == llvm::CmpInst::ICMP_ULE && A == Length && B == Index) {
    return !ValidWhenTrue;
  }
  return false;
}

bool functionHasIndexBoundsCheck(const llvm::Function &F,
                                 const llvm::LoadInst &ElementLoad,
                                 const llvm::Value *Index,
                                 const llvm::Value *Length) {
  llvm::DominatorTree DT(const_cast<llvm::Function &>(F));
  const llvm::BasicBlock *LoadBB = ElementLoad.getParent();
  if (LoadBB == nullptr) {
    return false;
  }
  // CheckedBoundsPass rewrites the conditional bounds branch into a marker
  // call on the success path (the branch itself becomes unconditional).  The
  // marker call must still dominate the element load, or be earlier in the
  // same block, to prove the check executed on every path to the load.
  for (const llvm::BasicBlock &BB : F) {
    for (const llvm::Instruction &I : BB) {
      const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
      if (Call == nullptr || Call->getCalledFunction() == nullptr) {
        continue;
      }
      if (Call->getCalledFunction()->getName() ==
              "notdec_solidity_rewrite_array_bounds_calldata" &&
          Call->arg_size() == 2 && Call->getArgOperand(0) == Index &&
          Call->getArgOperand(1) == Length) {
        if (Call->getParent() == LoadBB) {
          if (Call->comesBefore(&ElementLoad)) {
            return true;
          }
        } else if (DT.dominates(Call->getParent(), LoadBB)) {
          return true;
        }
      }
    }
  }
  for (const llvm::BasicBlock &BB : F) {
    const auto *Branch = llvm::dyn_cast<llvm::BranchInst>(BB.getTerminator());
    if (Branch == nullptr || !Branch->isConditional()) {
      continue;
    }
    bool TrueReverts = abiGuardRevertBlock(Branch->getSuccessor(0));
    bool FalseReverts = abiGuardRevertBlock(Branch->getSuccessor(1));
    if (TrueReverts == FalseReverts) {
      continue;
    }
    bool ValidWhenTrue = !TrueReverts;
    if (conditionImpliesIndexLessThanLength(
            Branch->getCondition(), ValidWhenTrue, Index, Length)) {
      // The guard branch block (and its non-revert successor edge) must
      // dominate the element load; a bounds check in a sibling/business
      // branch does not protect the load.
      const llvm::BasicBlock *BranchBB = Branch->getParent();
      const llvm::BasicBlock *NonRevertBB =
          TrueReverts ? Branch->getSuccessor(1) : Branch->getSuccessor(0);
      if (DT.properlyDominates(BranchBB, LoadBB) &&
          DT.dominates(NonRevertBB, LoadBB)) {
        return true;
      }
    }
  }
  return false;
}

const llvm::LoadInst *
findCalldataLengthLoadForIndex(const llvm::Function &F, unsigned ArgIndex) {
  for (const llvm::BasicBlock &BB : F) {
    for (const llvm::Instruction &I : BB) {
      const auto *Load = llvm::dyn_cast<llvm::LoadInst>(&I);
      if (Load == nullptr) {
        continue;
      }
      std::optional<std::string> Text =
          getStringMetadata(I, "notdec.solidity.calldata.length");
      if (!Text.has_value()) {
        continue;
      }
      std::optional<unsigned> Parsed = parseUnsignedDecimal(*Text);
      if (Parsed.has_value() && *Parsed == ArgIndex) {
        return Load;
      }
    }
  }
  return nullptr;
}

bool isConstWordValue(const llvm::Value *V, std::uint64_t Expected) {
  std::optional<llvm::APInt> C = constantIntValue(V);
  return C.has_value() && C->getActiveBits() <= 64 &&
         C->getZExtValue() == Expected;
}

bool matchStride32IndexOperand(const llvm::Value *V,
                               const llvm::Value *&Index) {
  if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    if (BO->getOpcode() == llvm::Instruction::Shl &&
        isConstWordValue(BO->getOperand(1), 5)) {
      Index = BO->getOperand(0);
      return true;
    }
    if (BO->getOpcode() == llvm::Instruction::Mul) {
      if (isConstWordValue(BO->getOperand(1), 32)) {
        Index = BO->getOperand(0);
        return true;
      }
      if (isConstWordValue(BO->getOperand(0), 32)) {
        Index = BO->getOperand(1);
        return true;
      }
    }
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V);
      Call != nullptr && Call->getCalledFunction() != nullptr &&
      Call->arg_size() == 2) {
    llvm::StringRef Name = Call->getCalledFunction()->getName();
    if (Name == "evm_shl" &&
        isConstWordValue(Call->getArgOperand(0), 5)) {
      Index = Call->getArgOperand(1);
      return true;
    }
    if (Name == "evm_mul") {
      if (isConstWordValue(Call->getArgOperand(0), 32)) {
        Index = Call->getArgOperand(1);
        return true;
      }
      if (isConstWordValue(Call->getArgOperand(1), 32)) {
        Index = Call->getArgOperand(0);
        return true;
      }
    }
  }
  return false;
}

bool matchArrayHeadBase(const llvm::Value *V, const llvm::LoadInst *&HeadLoad,
                        std::uint64_t &ConstOffset) {
  if (V == nullptr) {
    return false;
  }
  if (const auto *Load = llvm::dyn_cast<llvm::LoadInst>(V)) {
    if (getStringMetadata(*Load, "notdec.solidity.calldata.index")
            .has_value()) {
      HeadLoad = Load;
      ConstOffset = 0;
      return true;
    }
    return false;
  }
  const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V);
  if (BO == nullptr || BO->getOpcode() != llvm::Instruction::Add) {
    return false;
  }
  for (unsigned I = 0; I < 2; ++I) {
    const llvm::Value *BaseSide = BO->getOperand(I);
    const llvm::Value *ConstSide = BO->getOperand(1 - I);
    std::optional<llvm::APInt> C = constantIntValue(ConstSide);
    if (!C || C->getActiveBits() > 64) {
      continue;
    }
    const llvm::LoadInst *Load = nullptr;
    std::uint64_t BaseConst = 0;
    if (!matchArrayHeadBase(BaseSide, Load, BaseConst)) {
      continue;
    }
    HeadLoad = Load;
    ConstOffset = BaseConst + C->getZExtValue();
    return true;
  }
  return false;
}

bool extractCalldataRawLoadOffset(const llvm::LoadInst &Load,
                                  const llvm::Value *&Offset) {
  if (!getStringMetadata(Load, "notdec.solidity.calldata.raw").has_value()) {
    return false;
  }
  const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(Load.getPointerOperand());
  if (ITP == nullptr) {
    return false;
  }
  const auto *Add = llvm::dyn_cast<llvm::BinaryOperator>(ITP->getOperand(0));
  if (Add == nullptr || Add->getOpcode() != llvm::Instruction::Add) {
    return false;
  }
  for (unsigned I = 0; I < 2; ++I) {
    const auto *BaseInt =
        llvm::dyn_cast<llvm::PtrToIntInst>(Add->getOperand(I));
    if (BaseInt != nullptr && isCalldataBasePointer(*BaseInt->getOperand(0))) {
      Offset = Add->getOperand(1 - I);
      return true;
    }
  }
  return false;
}

std::optional<ExprPtr>
annotatedAbiBoolArgumentExpr(const llvm::Instruction &I) {
  std::optional<std::string> Text =
      getStringMetadata(I, "notdec.solidity.calldata.index");
  if (!Text.has_value()) {
    return std::nullopt;
  }
  std::optional<unsigned> Parsed = parseUnsignedDecimal(*Text);
  if (!Parsed.has_value() || currentContext().ArgumentNames == nullptr ||
      currentContext().ParameterTypes == nullptr) {
    return std::nullopt;
  }
  constexpr unsigned kRuntimeArgs = 4;
  const std::size_t NameIndex = kRuntimeArgs + *Parsed;
  if (NameIndex >= currentContext().ArgumentNames->size()) {
    return std::nullopt;
  }
  const std::string &Name = (*currentContext().ArgumentNames)[NameIndex];
  if (Name.empty()) {
    return std::nullopt;
  }
  auto It = currentContext().ParameterTypes->find(Name);
  if (It == currentContext().ParameterTypes->end() || It->second != "bool") {
    return std::nullopt;
  }
  return makeExpr(IdentifierExpr{Name});
}

std::optional<ExprPtr>
annotatedAbiArrayLengthExpr(const llvm::Instruction &I) {
  std::optional<std::string> Text =
      getStringMetadata(I, "notdec.solidity.calldata.length");
  if (!Text.has_value()) {
    return std::nullopt;
  }
  std::optional<unsigned> Parsed = parseUnsignedDecimal(*Text);
  if (!Parsed.has_value() || currentContext().ArgumentNames == nullptr ||
      currentContext().ParameterTypes == nullptr) {
    return std::nullopt;
  }
  constexpr unsigned kRuntimeArgs = 4;
  const std::size_t NameIndex = kRuntimeArgs + *Parsed;
  if (NameIndex >= currentContext().ArgumentNames->size()) {
    return std::nullopt;
  }
  const std::string &Name = (*currentContext().ArgumentNames)[NameIndex];
  if (Name.empty()) {
    return std::nullopt;
  }
  auto It = currentContext().ParameterTypes->find(Name);
  if (It == currentContext().ParameterTypes->end() ||
      (It->second != "uint256[]" && It->second != "address[]")) {
    return std::nullopt;
  }
  return makeExpr(MemberAccessExpr{makeExpr(IdentifierExpr{Name}), "length"});
}

std::optional<ExprPtr>
annotatedAbiArrayElementExpr(const llvm::LoadInst &Load) {
  if (!Load.getType()->isIntegerTy(256)) {
    return std::nullopt;
  }
  const llvm::Value *Offset = nullptr;
  if (!extractCalldataRawLoadOffset(Load, Offset)) {
    return std::nullopt;
  }
  const auto *Add = llvm::dyn_cast<llvm::BinaryOperator>(Offset);
  if (Add == nullptr || Add->getOpcode() != llvm::Instruction::Add) {
    return std::nullopt;
  }
  const llvm::Value *IndexVal = nullptr;
  const llvm::Value *HeadBase = nullptr;
  if (matchStride32IndexOperand(Add->getOperand(0), IndexVal)) {
    HeadBase = Add->getOperand(1);
  } else if (matchStride32IndexOperand(Add->getOperand(1), IndexVal)) {
    HeadBase = Add->getOperand(0);
  } else {
    return std::nullopt;
  }
  if (IndexVal == nullptr || HeadBase == nullptr) {
    return std::nullopt;
  }
  const llvm::LoadInst *HeadLoad = nullptr;
  std::uint64_t BaseConst = 0;
  if (!matchArrayHeadBase(HeadBase, HeadLoad, BaseConst) || BaseConst != 36) {
    return std::nullopt;
  }
  std::optional<std::string> IndexText =
      getStringMetadata(*HeadLoad, "notdec.solidity.calldata.index");
  if (!IndexText.has_value()) {
    return std::nullopt;
  }
  std::optional<unsigned> Parsed = parseUnsignedDecimal(*IndexText);
  if (!Parsed.has_value() || currentContext().ArgumentNames == nullptr ||
      currentContext().ParameterTypes == nullptr) {
    return std::nullopt;
  }
  constexpr unsigned kRuntimeArgs = 4;
  const std::size_t NameIndex = kRuntimeArgs + *Parsed;
  if (NameIndex >= currentContext().ArgumentNames->size()) {
    return std::nullopt;
  }
  const std::string &Name = (*currentContext().ArgumentNames)[NameIndex];
  if (Name.empty()) {
    return std::nullopt;
  }
  auto It = currentContext().ParameterTypes->find(Name);
  if (It == currentContext().ParameterTypes->end() ||
      (It->second != "uint256[]" && It->second != "address[]")) {
    return std::nullopt;
  }
  const llvm::Function *F = Load.getFunction();
  const llvm::LoadInst *LengthLoad =
      findCalldataLengthLoadForIndex(*F, *Parsed);
  if (LengthLoad == nullptr ||
      !functionHasIndexBoundsCheck(*F, Load, IndexVal, LengthLoad)) {
    return std::nullopt;
  }
  ExprPtr IndexExpr = valueExpr(*IndexVal);
  if (IndexExpr == nullptr || containsUnresolvedValue(IndexExpr) ||
      containsBareDynamicValue(IndexExpr)) {
    return std::nullopt;
  }
  IndexExpr = wordOperandExpr(std::move(IndexExpr), *IndexVal);
  if (containsUnresolvedValue(IndexExpr) ||
      containsBareDynamicValue(IndexExpr)) {
    return std::nullopt;
  }
  return makeExpr(IndexAccessExpr{makeExpr(IdentifierExpr{Name}),
                                  std::move(IndexExpr)});
}

} // namespace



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
        llvm::APInt OneMask = llvm::APInt::getLowBitsSet(256, 1);
        ExprPtr Masked;
        if (auto Folded = foldRedundantLowBitMaskExpr(WordSrc, OneMask)) {
          Masked = std::move(*Folded);
        } else {
          Masked = makeBinaryExpr(std::move(WordSrc), "&",
                                  makeExpr(LiteralExpr{"1", ""}), 7);
        }
        return makeBinaryExpr(std::move(Masked), "!=",
                              makeExpr(LiteralExpr{"0", ""}), 3);
      }
      if (DstBits > 1 && DstBits < 256) {
        llvm::APInt Mask = llvm::APInt::getLowBitsSet(256, DstBits);
        if (auto Folded = foldRedundantLowBitMaskExpr(WordSrc, Mask)) {
          return *Folded;
        }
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
    if (Op->getOpcode() == llvm::Instruction::Add) {
      if (std::optional<llvm::APInt> SubC =
              checkedSubAddNegConstant(Op)) {
        auto IsNegSubC = [&](const llvm::Value *Operand) -> bool {
          std::optional<llvm::APInt> C = constantIntValue(Operand);
          return C.has_value() && C->getBitWidth() == SubC->getBitWidth() &&
                 *C == -(*SubC);
        };
        const llvm::Value *LhsOperand = nullptr;
        const llvm::Value *ConstOperand = nullptr;
        if (IsNegSubC(Op->getOperand(1))) {
          LhsOperand = Op->getOperand(0);
          ConstOperand = Op->getOperand(1);
        } else if (IsNegSubC(Op->getOperand(0))) {
          LhsOperand = Op->getOperand(1);
          ConstOperand = Op->getOperand(0);
        }
        if (LhsOperand != nullptr && ConstOperand != nullptr) {
          // The semantic marker proved `add lhs, -C` is checked subtraction;
          // render it as native checked `lhs - C` so underflow preserves the
          // Panic(0x11) check instead of folding to a `+ type(uint256).max`
          // addition that always overflows.
          ExprPtr Left = wordOperandExpr(valueExpr(*LhsOperand), *LhsOperand,
                                         /*AllowSigned=*/false);
          ExprPtr Right = makeExpr(LiteralExpr{formatInteger(*SubC), ""});
          Right = wordOperandExpr(std::move(Right), *ConstOperand,
                                  /*AllowSigned=*/false);
          ExprPtr Result = makeBinaryExpr(
              std::move(Left), "-", std::move(Right),
              *binaryOperatorPrecedence(llvm::Instruction::Sub));
          setExprRole(Result.get(), ArithExprRole::Checked);
          return Result;
        }
      }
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
      // fails when combined with uint256 operands.  Use the operand-aware
      // word conversion so bool/address values (including `arg0[i]`) and
      // literals become valid uint256 operands instead of emitting `~arg0`
      // on a non-integer parameter type.
      ExprPtr OperandExpr = wordOperandExpr(valueExpr(*Operand), *Operand);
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
      if (Op->getOpcode() == llvm::Instruction::And) {
        const llvm::Value *L = Op->getOperand(0);
        const llvm::Value *R = Op->getOperand(1);
        std::optional<llvm::APInt> LC = evalConstantWord(L);
        std::optional<llvm::APInt> RC = evalConstantWord(R);
        const llvm::Value *ValueOp = nullptr;
        const llvm::APInt *Mask = nullptr;
        if (RC.has_value() && !LC.has_value()) {
          ValueOp = L;
          Mask = &*RC;
        } else if (LC.has_value() && !RC.has_value()) {
          ValueOp = R;
          Mask = &*LC;
        }
        if (ValueOp != nullptr && Mask != nullptr) {
          unsigned MaskBits = 0;
          if (isLowBitMaskValue(*Mask, MaskBits)) {
            ExprPtr Left =
                wordOperandExpr(valueExpr(*L), *L, /*AllowSigned=*/false);
            ExprPtr Right =
                wordOperandExpr(valueExpr(*R), *R, /*AllowSigned=*/false);
            ExprPtr Val = LC.has_value() ? Right : Left;
            if (auto Folded = foldRedundantLowBitMaskExpr(Val, *Mask)) {
              return *Folded;
            }
            // Preserve the original operand order: reordering a non-redundant
            // mask around a large expression can deepen solc's Yul stack.
            return makeBinaryExpr(std::move(Left), "&", std::move(Right), 7);
          }
        }
      }
      ExprPtr Result = makeBinaryExpr(
          wordOperandExpr(valueExpr(*Op->getOperand(0)), *Op->getOperand(0),
                          AllowSigned),
          *Operator,
          wordOperandExpr(valueExpr(*Op->getOperand(1)), *Op->getOperand(1),
                          AllowSigned),
          Precedence);
      if (Op->getOpcode() == llvm::Instruction::Add ||
          Op->getOpcode() == llvm::Instruction::Sub ||
          Op->getOpcode() == llvm::Instruction::Mul) {
        setExprRole(Result.get(), isCheckedArithValue(Op)
                                      ? ArithExprRole::Checked
                                      : ArithExprRole::Unchecked);
      }
      return Result;
    }
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&V)) {
    const llvm::Function *Callee = Call->getCalledFunction();
    if (Callee != nullptr &&
        isFoldableEvmArithmeticCall(Callee->getName())) {
      if (std::optional<llvm::APInt> Folded = evalConstantWord(&V)) {
        return foldedEvmConstantExpr(
            *Folded, isSignedResultEvmArithmeticCall(Callee->getName()));
      }
    }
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
        std::vector<ExprPtr> Args;
        Args.reserve(Call->arg_size());
        for (unsigned I = 0; I < Call->arg_size(); ++I) {
          const llvm::Value *Arg = Call->getArgOperand(I);
          Args.push_back(wordOperandExpr(valueExpr(*Arg), *Arg));
        }
        return makeExpr(CallExpr{makeExpr(IdentifierExpr{Builtin->str()}),
                                 std::move(Args), {}});
      }
    }
    if (Callee != nullptr && Call->arg_size() == 2) {
      if (Callee->getName() == "evm_balance") {
        // evm_balance(env, addr) -> address(uint160(addr)).balance
        ExprPtr BalanceArg = wordOperandExpr(
            valueExpr(*Call->getArgOperand(1)), *Call->getArgOperand(1));
        ExprPtr Address =
            makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint160"}),
                              {std::move(BalanceArg)}, {}});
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
          ExprPtr RawOperand = valueExpr(*Call->getArgOperand(1));
          const bool WasBool = isBoolValuedExpr(RawOperand);
          ExprPtr Operand = wordOperandExpr(
              std::move(RawOperand), *Call->getArgOperand(1),
              /*AllowSigned=*/false);
          if (WasBool) {
            // wordOperandExpr() lowers a bool to a uint8-typed 0/1
            // conditional; widen it so the signed-width bridge below is a
            // legal int256(uint256(...)) conversion.
            Operand = makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint256"}),
                                        {std::move(Operand)}, {}});
          }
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
        if (Callee->getName() == "evm_shl" && isCheckedArithValue(Call)) {
          // CheckedBoundsPass proves exponent < 256 for a Solidity `2 ** e`
          // guard, which the IR computes as `evm_shl(e, 1)`.  Render the
          // checked exponentiation instead of an unchecked shift so the
          // overflow panic semantics remain visible.
          const llvm::Value *Exponent = Call->getArgOperand(0);
          ExprPtr Base = makeExpr(CallExpr{
              makeExpr(IdentifierExpr{"uint256"}),
              {makeExpr(LiteralExpr{"2", ""})}, {}});
          ExprPtr Right = wordOperandExpr(valueExpr(*Exponent), *Exponent,
                                          /*AllowSigned=*/false);
          ExprPtr Result = makeBinaryExpr(
              std::move(Base), "**", std::move(Right),
              evmBinaryOperatorPrecedence("evm_exp"));
          setExprRole(Result.get(), ArithExprRole::Checked);
          return Result;
        }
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
        const llvm::StringRef Name = Callee->getName();
        bool SignedOp = Name == "evm_sdiv" || Name == "evm_smod";
        if (Name == "evm_div" || Name == "evm_mod" || Name == "evm_sdiv" ||
            Name == "evm_smod") {
          bool Checked = isCheckedArithValue(Call);
          if (!Checked && !isSafelyNativeEvmDivision(*Call, Name)) {
            std::string Intrinsic = "__" + Name.str();
            recordIntrinsicUse(Intrinsic);
            ExprPtr Arg0 =
                SignedOp ? signedWordExpr(valueExpr(*Call->getArgOperand(0)),
                                          *Call->getArgOperand(0))
                         : wordOperandExpr(valueExpr(*Call->getArgOperand(0)),
                                           *Call->getArgOperand(0),
                                           /*AllowSigned=*/false);
            ExprPtr Arg1 =
                SignedOp ? signedWordExpr(valueExpr(*Call->getArgOperand(1)),
                                          *Call->getArgOperand(1))
                         : wordOperandExpr(valueExpr(*Call->getArgOperand(1)),
                                           *Call->getArgOperand(1),
                                           /*AllowSigned=*/false);
            return makeExpr(CallExpr{makeExpr(IdentifierExpr{Intrinsic}),
                                     {std::move(Arg0), std::move(Arg1)}, {}});
          }
          ExprPtr Left =
              SignedOp
                  ? signedWordExpr(valueExpr(*Call->getArgOperand(0)),
                                   *Call->getArgOperand(0))
                  : wordOperandExpr(valueExpr(*Call->getArgOperand(0)),
                                    *Call->getArgOperand(0),
                                    /*AllowSigned=*/false);
          ExprPtr Right =
              SignedOp
                  ? signedWordExpr(valueExpr(*Call->getArgOperand(1)),
                                   *Call->getArgOperand(1))
                  : wordOperandExpr(valueExpr(*Call->getArgOperand(1)),
                                    *Call->getArgOperand(1),
                                    /*AllowSigned=*/false);
          ExprPtr Result = makeBinaryExpr(
              std::move(Left), *Operator, std::move(Right), Precedence);
          if (Checked) {
            setExprRole(Result.get(), ArithExprRole::Checked);
          }
          return Result;
        }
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
        ExprPtr Result = makeBinaryExpr(
            std::move(Left), *Operator, std::move(Right),
            Precedence);
        if (Name == "evm_exp") {
          setExprRole(Result.get(), isCheckedArithValue(Call)
                                        ? ArithExprRole::Checked
                                        : ArithExprRole::Unchecked);
        }
        return Result;
      }
    }
    if (!Call->getType()->isVoidTy()) {
      // Scalar ABI decoder results carry the same argument-index annotation as
      // the extractvalue path.
      if (std::optional<ExprPtr> Argument =
              annotatedAbiArgumentExpr(*Call)) {
        return *Argument;
      }
      if (std::optional<ExprPtr> Argument =
              annotatedAbiBoolArgumentExpr(*Call)) {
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
    if (std::optional<ExprPtr> Argument =
            annotatedAbiBoolArgumentExpr(*Extract)) {
      return *Argument;
    }
    if (Extract->getNumIndices() == 1) {
      // A word destructured out of a multi-word helper call reads its local.
      if (currentContext().StructReturns != nullptr) {
        if (const auto *Call = llvm::dyn_cast_or_null<llvm::CallBase>(
                Extract->getAggregateOperand())) {
          auto It = currentContext().StructReturns->find(Call);
          if (It != currentContext().StructReturns->end()) {
            unsigned Index = Extract->getIndices().front();
            if (Index < It->second.size()) {
              return makeExpr(IdentifierExpr{It->second[Index]});
            }
          }
        }
      }
      // A word destructured out of a demoted multi-word struct slot reads its
      // field local (independent of StructReturns).
      if (const auto *Load = llvm::dyn_cast_or_null<llvm::LoadInst>(
              Extract->getAggregateOperand())) {
        if (const std::vector<std::string> *Names =
                demotedStructSlotNames(Load->getPointerOperand())) {
          unsigned Index = Extract->getIndices().front();
          if (Index < Names->size()) {
            return makeExpr(IdentifierExpr{(*Names)[Index]});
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
    if (std::optional<ExprPtr> Length = annotatedAbiArrayLengthExpr(*Load)) {
      return *Length;
    }
    // Prefer the pass-provided ABI argument index: it also covers plain
    // calldata loads and helper offsets the local shape matcher cannot see.
    if (std::optional<ExprPtr> Argument =
            annotatedAbiArgumentExpr(*Load)) {
      return *Argument;
    }
    if (std::optional<ExprPtr> Argument =
            annotatedAbiBoolArgumentExpr(*Load)) {
      return *Argument;
    }
    if (std::optional<ExprPtr> Element =
            annotatedAbiArrayElementExpr(*Load)) {
      return *Element;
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
