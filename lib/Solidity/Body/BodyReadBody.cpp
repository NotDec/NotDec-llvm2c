#include "BodyBuilderInternal.h"

#include <llvm/ADT/DenseMap.h>

namespace notdec::backend::solidity::detail {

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
  return demotedSlotName(Store->getPointerOperand()) == nullptr;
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
      return demotedSlotName(Store->getPointerOperand()) != nullptr;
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
      "InfiniteLoop", "Return",   "Unreachable"};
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

Block readBody(const llvm::Function &F,
                            const StorageSlotMap *StorageSlots,
                            const std::vector<std::string> *ArgumentNames,
                            const ParameterTypeMap *ParameterTypes,
                            const std::vector<std::string> *ReturnTypes,
                            const EventParamTypeMap *EventParamTypes,
                            const HelperRenderMap *Helpers,
                            bool IsPayable) {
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
      &DemotedValues, Helpers, &CheckedArith, &CheckedSubFromAddNeg,
      &ExprRoles, &PayloadRootRoles, nullptr, nullptr, IsPayable);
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
          ExprPtr Preview = valueExpr(*Call);
          if (containsUnresolvedValue(Preview) ||
              containsBareDynamicValue(Preview)) {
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
          if (!hasInterveningSideEffectBeforeSoleUse(*Call) &&
              !isDroppedStoreSoleUser(*Call)) {
            continue;
          }
          const bool CrossOrMultiUse = !core::onlyUsedInCurrentBlock(*Call);
          if (CrossOrMultiUse && !DominatesAllUsers(*Call)) {
            continue;
          }
          ExprPtr Preview = valueExpr(*Call);
          if (containsUnresolvedValue(Preview) ||
              containsBareDynamicValue(Preview)) {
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
          ExprPtr Preview = valueExpr(*Call);
          if (containsUnresolvedValue(Preview) ||
              containsBareDynamicValue(Preview)) {
            continue;
          }
          AddMaterialized(*Call);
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
      MaterializePureDAG(/*MultiUseMinWeight=*/64, /*AnyUseMinWeight=*/0);
      currentContext().AllocBases = std::move(SavedAllocBases);
      currentContext().NextAllocBase = SavedNextAllocBase;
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
  for (const std::string &Name : HoistedNames) {
    TempNameReserved.insert(Name);
  }
  unsigned NextTempIndex = 0;
  currentContext().ReservedTempNames = &TempNameReserved;
  currentContext().NextTempIndex = &NextTempIndex;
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
                            const StructReturnValueMap &StructReturns)
        : Payloads(Payloads), EntryBlock(EntryBlock),
          HoistedNames(HoistedNames), MaterializedValues(MaterializedValues),
          PhiValueNames(PhiValueNames), StructReturns(StructReturns) {}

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
            Initializer = wordOperandExpr(valueExpr(I), I);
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
          }
          continue;
        }
        if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I)) {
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
          if (std::optional<ExprPtr> BuiltinEscape = evmBuiltinEscapeExpr(*Call);
              BuiltinEscape.has_value() && Call->use_empty()) {
            Out.push_back(addPayload(
                Payloads,
                makeStmt(ExpressionStatement{std::move(*BuiltinEscape)})));
            continue;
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
                  formatRawReturnEscape(*Call)) {
            Out.push_back(addPayload(Payloads, std::move(*Return)));
            continue;
          }
          // Side-effect-only helper calls (void result, or a result nobody
          // reads) still have to be emitted as a statement.
          if (std::optional<ExprPtr> HelperCall = renderedHelperCallExpr(*Call);
              HelperCall.has_value() &&
              (Call->getType()->isVoidTy() || Call->use_empty())) {
            Out.push_back(addPayload(
                Payloads, makeStmt(ExpressionStatement{std::move(*HelperCall)})));
            continue;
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
          Out.push_back(addPayload(
              Payloads,
              makeStmt(RevertStatement{nullptr, {}, "unannotated_revert"})));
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
    // Structural keys for the payloads this function rendered, handed to the
    // CFG so the deoptimization passes can match copies by structure.
    structuring::StructuralKeyCache StructKeys;
    std::map<std::size_t, std::size_t> PayloadKeys;
  };

  SolidityPayloadProvider Provider(Payloads, F.getEntryBlock(), HoistedNames,
                                   MaterializedValues, PhiValueNames,
                                   StructReturns);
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
            return payloadExpressionHasSideEffect(Node);
          } else {
            return payloadStatementHasSideEffect(Node);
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
  std::unique_ptr<structuring::Structurer> Structurer =
      structuring::createStructurer(StructurerName);
  StructuredTree Tree = Structurer->structure(Cfg);
  structuring::runRegionSimplifiers(Cfg, Tree, Tree.root());
  if (const char *StructDebug = std::getenv("NOTDEC_STRUCT_DEBUG");
      StructDebug != nullptr && StructDebug[0] != '\0' &&
      std::string(StructDebug) != "0") {
    llvm::errs() << "[struct-tree] " << F.getName() << "\n";
    dumpStructuredTree(Tree, Tree.root(), 0);
  }
  Block Result = renderStructuredBody(Tree, Payloads);

  if (Payloads.empty()) {
    return Result;
  }
  if (!Result.Statements.empty() &&
      !isTerminalStatement(Result.Statements.back())) {
    BodyCompletion Completion =
        analyzeBodyCompletion(Cfg, Tree, Tree.root());
    if (Completion.HasGoto || !Completion.ReachesExit) {
      Result.Statements.push_back(
          commentStmt("// TODO: recover remaining body"));
    }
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
                                  const std::vector<Payload> &Payloads) {
  Block Result;
  if (Tree.root() != InvalidNodeId) {
    renderStructuredNode(Tree, Payloads, Tree.root(), Result);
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
