#include "notdec-backends/Structuring/StructuralKey.h"

#include <algorithm>
#include <optional>

#include <llvm/ADT/Hashing.h>
#include <llvm/ADT/SmallVector.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/Operator.h>

namespace notdec::backend::structuring {
namespace {

// A recursion guard for cyclic definitions (phis in loops) and a depth cap for
// very large DAGs: both return a fixed sentinel, so two cyclic shapes compare
// equal when they are equal outside the cycle.
constexpr unsigned kMaxDepth = 32;
constexpr std::uint64_t kCycleKey = 0x9e3779b97f4a7c15ULL;
constexpr std::uint64_t kDepthKey = 0xbf58476d1ce4e5b9ULL;
constexpr std::uint64_t kNullKey = 0x94d049bb133111ebULL;

bool isCommutative(unsigned Opcode) {
  switch (Opcode) {
  case llvm::Instruction::Add:
  case llvm::Instruction::Mul:
  case llvm::Instruction::And:
  case llvm::Instruction::Or:
  case llvm::Instruction::Xor:
    return true;
  default:
    return false;
  }
}

bool isCommutativePredicate(unsigned Predicate) {
  return Predicate == llvm::CmpInst::ICMP_EQ ||
         Predicate == llvm::CmpInst::ICMP_NE;
}

// The identity a constant operand contributes, e.g. "x + 0" is "x".  Only the
// total integer operations are handled here; division, remainder and shifts
// change behaviour on edge operands, so they keep their explicit form.
bool isIdentityOperand(unsigned Opcode, const llvm::APInt &Constant,
                       bool IsSecondOperand) {
  switch (Opcode) {
  case llvm::Instruction::Add:
  case llvm::Instruction::Sub:
    return Constant.isZero();
  case llvm::Instruction::Or:
  case llvm::Instruction::Xor:
    return Constant.isZero();
  case llvm::Instruction::Mul:
    return Constant.isOne();
  case llvm::Instruction::And:
    return Constant.isAllOnes();
  case llvm::Instruction::Shl:
  case llvm::Instruction::LShr:
  case llvm::Instruction::AShr:
    return IsSecondOperand && Constant.isZero();
  default:
    return false;
  }
}

// Folds an operation whose operands are both constants, so that "1 + 2" and
// "3" get the same key.
std::optional<llvm::APInt> foldBinary(unsigned Opcode, const llvm::APInt &L,
                                      const llvm::APInt &R) {
  if (L.getBitWidth() != R.getBitWidth()) {
    return std::nullopt;
  }
  switch (Opcode) {
  case llvm::Instruction::Add:
    return L + R;
  case llvm::Instruction::Sub:
    return L - R;
  case llvm::Instruction::Mul:
    return L * R;
  case llvm::Instruction::And:
    return L & R;
  case llvm::Instruction::Or:
    return L | R;
  case llvm::Instruction::Xor:
    return L ^ R;
  case llvm::Instruction::Shl:
  case llvm::Instruction::LShr:
  case llvm::Instruction::AShr:
    if (R.uge(L.getBitWidth())) {
      return std::nullopt;
    }
    if (Opcode == llvm::Instruction::Shl) {
      return L.shl(R);
    }
    return Opcode == llvm::Instruction::LShr ? L.lshr(R) : L.ashr(R);
  default:
    return std::nullopt;
  }
}

std::uint64_t hashTypeAndKind(const llvm::Value *V, llvm::StringRef Kind) {
  return llvm::hash_combine(Kind, V->getType()->getTypeID(),
                            V->getType()->isSized()
                                ? V->getType()->getPrimitiveSizeInBits().getFixedValue()
                                : 0);
}

// Enumerates exactly the operands that compute() traverses for a value.
template <typename VisitOperand>
void forEachStructuralOperand(const llvm::Value *V, VisitOperand &&Visit) {
  if (const auto *Op = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    Visit(Op->getOperand(0));
    Visit(Op->getOperand(1));
  } else if (const auto *Cmp = llvm::dyn_cast<llvm::ICmpInst>(V)) {
    Visit(Cmp->getOperand(0));
    Visit(Cmp->getOperand(1));
  } else if (const auto *Phi = llvm::dyn_cast<llvm::PHINode>(V)) {
    for (unsigned I = 0; I < Phi->getNumIncomingValues(); ++I) {
      Visit(Phi->getIncomingValue(I));
    }
  } else if (const auto *Load = llvm::dyn_cast<llvm::LoadInst>(V)) {
    Visit(Load->getPointerOperand());
  } else if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V)) {
    Visit(Call->getCalledOperand());
    for (const llvm::Use &Arg : Call->args()) {
      Visit(Arg.get());
    }
  } else if (const auto *Cast = llvm::dyn_cast<llvm::CastInst>(V)) {
    Visit(Cast->getOperand(0));
  } else if (const auto *Select = llvm::dyn_cast<llvm::SelectInst>(V)) {
    Visit(Select->getCondition());
    Visit(Select->getTrueValue());
    Visit(Select->getFalseValue());
  } else if (const auto *Gep = llvm::dyn_cast<llvm::GetElementPtrInst>(V)) {
    Visit(Gep->getPointerOperand());
    for (const llvm::Use &Index : Gep->indices()) {
      Visit(Index.get());
    }
  } else if (const auto *Extract = llvm::dyn_cast<llvm::ExtractValueInst>(V)) {
    Visit(Extract->getAggregateOperand());
  } else if (const auto *Insert = llvm::dyn_cast<llvm::InsertValueInst>(V)) {
    Visit(Insert->getAggregateOperand());
    Visit(Insert->getInsertedValueOperand());
  }
}

} // namespace

bool StructuralKeyCache::isReachableSubgraphAcyclic(const llvm::Value *V) {
  if (V == nullptr) {
    return true;
  }
  if (const auto It = AcyclicState.find(V); It != AcyclicState.end()) {
    if (It->second == 2) {
      return true;
    }
    if (It->second == 3 || It->second == 1) {
      return false;
    }
  }

  struct Frame {
    const llvm::Value *Node = nullptr;
    llvm::SmallVector<const llvm::Value *, 8> Operands;
    std::size_t NextOperand = 0;
    bool HasCycle = false;
  };
  llvm::SmallVector<Frame, 32> Stack;
  auto PushFrame = [&](const llvm::Value *Node) {
    Frame NewFrame;
    NewFrame.Node = Node;
    forEachStructuralOperand(Node, [&](const llvm::Value *Operand) {
      if (Operand != nullptr) {
        NewFrame.Operands.push_back(Operand);
      }
    });
    AcyclicState[Node] = 1;
    Stack.push_back(std::move(NewFrame));
  };

  PushFrame(V);
  while (!Stack.empty()) {
    Frame &Current = Stack.back();
    if (Current.NextOperand < Current.Operands.size()) {
      const llvm::Value *Operand = Current.Operands[Current.NextOperand++];
      const std::uint8_t OperandState = AcyclicState[Operand];
      if (OperandState == 2) {
        continue;
      }
      if (OperandState == 1 || OperandState == 3) {
        Current.HasCycle = true;
        continue;
      }
      PushFrame(Operand);
      continue;
    }
    const bool HasCycle = Current.HasCycle;
    const llvm::Value *Node = Current.Node;
    Stack.pop_back();
    AcyclicState[Node] = HasCycle ? 3 : 2;
    if (!Stack.empty() && HasCycle) {
      Stack.back().HasCycle = true;
    }
  }
  return AcyclicState.find(V)->second == 2;
}

StructuralKeyCache::ComputeResult
StructuralKeyCache::compute(const llvm::Value *V, unsigned Depth) {
  if (V == nullptr) {
    return {kNullKey, 0, false};
  }
  if (Depth >= kMaxDepth) {
    return {llvm::hash_combine(hashTypeAndKind(V, "depth"), kDepthKey), 0,
            false};
  }
  if (!InProgress.count(V)) {
    auto ExactIt = ExactKeys.find(V);
    if (ExactIt != ExactKeys.end() &&
        Depth + ExactIt->second.Height < kMaxDepth) {
      return {ExactIt->second.Hash, ExactIt->second.Height, false};
    }
    if (isReachableSubgraphAcyclic(V)) {
      auto DepthIt = DepthKeys.find({V, Depth});
      if (DepthIt != DepthKeys.end()) {
        return {DepthIt->second.first, DepthIt->second.second, false};
      }
    }
  }
  if (!InProgress.insert(V).second) {
    return {kCycleKey, 0, true};
  }
  unsigned MaxRelativeDepth = 0;
  bool HitCycle = false;
  auto Key = [&](const llvm::Value *Operand) {
    if (Operand == nullptr) {
      return kNullKey;
    }
    ComputeResult Child = compute(Operand, Depth + 1);
    if (Child.HitCycle) {
      HitCycle = true;
    }
    MaxRelativeDepth =
        std::max(MaxRelativeDepth, Child.MaxRelativeDepth + 1);
    return Child.Hash;
  };

  std::uint64_t Result = kNullKey;
  if (const auto *Int = llvm::dyn_cast<llvm::ConstantInt>(V)) {
    Result = llvm::hash_combine("const", Int->getType()->getIntegerBitWidth(),
                                llvm::hash_value(Int->getValue()));
  } else if (llvm::isa<llvm::UndefValue>(V)) {
    Result = hashTypeAndKind(V, "undef");
  } else if (llvm::isa<llvm::PoisonValue>(V)) {
    Result = hashTypeAndKind(V, "poison");
  } else if (llvm::isa<llvm::ConstantPointerNull>(V)) {
    Result = hashTypeAndKind(V, "null");
  } else if (llvm::isa<llvm::ConstantAggregateZero>(V)) {
    Result = hashTypeAndKind(V, "zeroinit");
  } else if (const auto *Arg = llvm::dyn_cast<llvm::Argument>(V)) {
    // Arguments are positional: two copies of one computation map their
    // corresponding parameters to the same argument number.
    Result = llvm::hash_combine("arg", Arg->getArgNo(),
                                Arg->getType()->getTypeID());
  } else if (const auto *Op = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    const llvm::Value *Lhs = Op->getOperand(0);
    const llvm::Value *Rhs = Op->getOperand(1);
    const auto *ConstL = llvm::dyn_cast<llvm::ConstantInt>(Lhs);
    const auto *ConstR = llvm::dyn_cast<llvm::ConstantInt>(Rhs);
    if (ConstL != nullptr && ConstR != nullptr) {
      if (std::optional<llvm::APInt> Folded =
              foldBinary(Op->getOpcode(), ConstL->getValue(),
                         ConstR->getValue())) {
        Result = llvm::hash_combine("const", Folded->getBitWidth(),
                                    llvm::hash_value(*Folded));
      }
    }
    if (Result == kNullKey) {
      if (ConstR != nullptr &&
          isIdentityOperand(Op->getOpcode(), ConstR->getValue(), true)) {
        Result = Key(Lhs);
      } else if (ConstL != nullptr &&
                 isCommutative(Op->getOpcode()) &&
                 isIdentityOperand(Op->getOpcode(), ConstL->getValue(), false)) {
        Result = Key(Rhs);
      } else if (isCommutative(Op->getOpcode())) {
        // Canonical operand order: "a + b" and "b + a" denote one computation.
        std::uint64_t L = Key(Lhs);
        std::uint64_t R = Key(Rhs);
        Result = llvm::hash_combine("binop", Op->getOpcode(),
                                    std::min(L, R), std::max(L, R));
      } else {
        Result = llvm::hash_combine("binop", Op->getOpcode(), Key(Lhs),
                                    Key(Rhs));
      }
    }
  } else if (const auto *Cmp = llvm::dyn_cast<llvm::ICmpInst>(V)) {
    std::uint64_t L = Key(Cmp->getOperand(0));
    std::uint64_t R = Key(Cmp->getOperand(1));
    if (isCommutativePredicate(Cmp->getPredicate())) {
      Result = llvm::hash_combine("icmp", Cmp->getPredicate(), std::min(L, R),
                                  std::max(L, R));
    } else {
      Result = llvm::hash_combine("icmp", Cmp->getPredicate(), L, R);
    }
  } else if (const auto *Phi = llvm::dyn_cast<llvm::PHINode>(V)) {
    Result = llvm::hash_combine("phi", Phi->getNumIncomingValues());
    for (unsigned I = 0; I < Phi->getNumIncomingValues(); ++I) {
      Result = llvm::hash_combine(Result, Key(Phi->getIncomingValue(I)));
    }
  } else if (const auto *Load = llvm::dyn_cast<llvm::LoadInst>(V)) {
    Result = llvm::hash_combine("load", Key(Load->getPointerOperand()));
  } else if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V)) {
    Result = llvm::hash_combine("call", Key(Call->getCalledOperand()),
                                Call->arg_size());
    for (const llvm::Use &Arg : Call->args()) {
      Result = llvm::hash_combine(Result, Key(Arg.get()));
    }
  } else if (const auto *Cast = llvm::dyn_cast<llvm::CastInst>(V)) {
    Result = llvm::hash_combine("cast", Cast->getOpcode(), Key(Cast->getOperand(0)));
  } else if (const auto *Select = llvm::dyn_cast<llvm::SelectInst>(V)) {
    Result = llvm::hash_combine("select", Key(Select->getCondition()),
                                Key(Select->getTrueValue()),
                                Key(Select->getFalseValue()));
  } else if (const auto *Gep = llvm::dyn_cast<llvm::GetElementPtrInst>(V)) {
    Result = llvm::hash_combine("gep", Key(Gep->getPointerOperand()),
                                Gep->getNumOperands());
    for (const llvm::Use &Index : Gep->indices()) {
      Result = llvm::hash_combine(Result, Key(Index.get()));
    }
  } else if (const auto *Extract = llvm::dyn_cast<llvm::ExtractValueInst>(V)) {
    Result = llvm::hash_combine("extractvalue", Key(Extract->getAggregateOperand()),
                                Extract->getNumIndices());
    for (unsigned Index : Extract->getIndices()) {
      Result = llvm::hash_combine(Result, Index);
    }
  } else if (const auto *Insert = llvm::dyn_cast<llvm::InsertValueInst>(V)) {
    Result = llvm::hash_combine("insertvalue", Key(Insert->getAggregateOperand()),
                                Key(Insert->getInsertedValueOperand()),
                                Insert->getNumIndices());
    for (unsigned Index : Insert->getIndices()) {
      Result = llvm::hash_combine(Result, Index);
    }
  } else {
    Result = hashTypeAndKind(V, "value");
  }
  InProgress.erase(V);
  if (!HitCycle) {
    if (Depth + MaxRelativeDepth < kMaxDepth) {
      ExactKeys[V] = {Result, MaxRelativeDepth};
    } else if (isReachableSubgraphAcyclic(V)) {
      DepthKeys[{V, Depth}] = {Result, MaxRelativeDepth};
    }
  }
  return {Result, MaxRelativeDepth, HitCycle};
}

std::uint64_t StructuralKeyCache::key(const llvm::Value *V) {
  return compute(V, 0).Hash;
}

std::uint64_t structuralKey(const llvm::Value *V) {
  StructuralKeyCache Cache;
  return Cache.key(V);
}

} // namespace notdec::backend::structuring
