#include "notdec-backends/Structuring/StructuralKey.h"

#include <optional>

#include <llvm/ADT/Hashing.h>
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

} // namespace

std::uint64_t StructuralKeyCache::compute(const llvm::Value *V,
                                          unsigned Depth) {
  if (V == nullptr) {
    return kNullKey;
  }
  if (Depth >= kMaxDepth) {
    return llvm::hash_combine(hashTypeAndKind(V, "depth"), kDepthKey);
  }
  if (!InProgress.insert(V).second) {
    return kCycleKey;
  }
  auto Key = [&](const llvm::Value *Operand) {
    return compute(Operand, Depth + 1);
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
  return Result;
}

std::uint64_t StructuralKeyCache::key(const llvm::Value *V) {
  if (V == nullptr) {
    return kNullKey;
  }
  auto It = Keys.find(V);
  if (It != Keys.end()) {
    return It->second;
  }
  std::uint64_t Result = compute(V, 0);
  Keys.emplace(V, Result);
  return Result;
}

std::uint64_t structuralKey(const llvm::Value *V) {
  StructuralKeyCache Cache;
  return Cache.key(V);
}

} // namespace notdec::backend::structuring
