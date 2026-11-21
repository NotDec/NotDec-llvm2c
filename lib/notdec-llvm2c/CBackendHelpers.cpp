#include "notdec-llvm2c/CBackendHelpers.h"

#include <llvm/ADT/SmallString.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/Intrinsics.h>

namespace notdec::llvm2c {

// 这些函数原来散在 StructuralAnalysis.cpp 的顶部；拆 TU 后 CFGBuilder 也要用，
// 声明在 CBackendHelpers.h。定义集中在这里，避免每个 TU 各带一份小块工具。

// LLVM overflow intrinsics return {value, overflow}. Keep the value half as
// normal arithmetic, and model the overflow flag with a fake helper call. Other
// aggregate returns still need dedicated handling.
std::optional<llvm::Instruction::BinaryOps>
overflowIntrinsicBinaryOp(llvm::Intrinsic::ID ID) {
  switch (ID) {
  case llvm::Intrinsic::sadd_with_overflow:
  case llvm::Intrinsic::uadd_with_overflow:
    return llvm::Instruction::Add;
  case llvm::Intrinsic::ssub_with_overflow:
  case llvm::Intrinsic::usub_with_overflow:
    return llvm::Instruction::Sub;
  case llvm::Intrinsic::smul_with_overflow:
  case llvm::Intrinsic::umul_with_overflow:
    return llvm::Instruction::Mul;
  default:
    return std::nullopt;
  }
}

bool isHandledOverflowIntrinsic(const llvm::Function &F) {
  return overflowIntrinsicBinaryOp(F.getIntrinsicID()).has_value();
}

llvm::StringRef
overflowIntrinsicHelperPrefix(llvm::Intrinsic::ID ID) {
  switch (ID) {
  case llvm::Intrinsic::sadd_with_overflow:
    return "llvm_sadd_is_overflow_i";
  case llvm::Intrinsic::uadd_with_overflow:
    return "llvm_uadd_is_overflow_i";
  case llvm::Intrinsic::ssub_with_overflow:
    return "llvm_ssub_is_overflow_i";
  case llvm::Intrinsic::usub_with_overflow:
    return "llvm_usub_is_overflow_i";
  case llvm::Intrinsic::smul_with_overflow:
    return "llvm_smul_is_overflow_i";
  case llvm::Intrinsic::umul_with_overflow:
    return "llvm_umul_is_overflow_i";
  default:
    return "";
  }
}

std::optional<std::string>
overflowHelperTypeSuffix(llvm::StringRef FName) {
  for (llvm::StringRef Prefix :
       {"llvm_sadd_is_overflow_", "llvm_uadd_is_overflow_",
        "llvm_ssub_is_overflow_", "llvm_usub_is_overflow_",
        "llvm_smul_is_overflow_", "llvm_umul_is_overflow_"}) {
    if (FName.starts_with(Prefix)) {
      return FName.drop_front(Prefix.size()).str();
    }
  }
  return std::nullopt;
}


bool canIgnore(llvm::Instruction::CastOps OpCode) {
  switch (OpCode) {
  case llvm::Instruction::PtrToInt:
  case llvm::Instruction::IntToPtr:
  case llvm::Instruction::BitCast:
    return true;
  default:
    return false;
  }
  return false;
}


/// Handle the cast instruction. Shared by instruction visitor and expr
/// builder (for ConstantExpr operators).

/// Check if the block is the entry block of the function, or a must via block
/// that follows the entry.
bool isEntryLikeBlock(llvm::BasicBlock &bb) {
  llvm::Function *F = bb.getParent();
  llvm::BasicBlock *entry = &F->getEntryBlock();
  // from entry, continue if unique successor and predecessor.
  do {
    if (entry == &bb) {
      return true;
    }
    entry = entry->getUniqueSuccessor();
  } while (entry != nullptr && entry->getUniquePredecessor() != nullptr);
  return false;
}

std::string sharedValueName(llvm::Value &Val) {
  if (Val.hasName()) {
    return Val.getName().str();
  }
  if (auto *C = llvm::dyn_cast<llvm::ConstantInt>(&Val)) {
    llvm::SmallString<32> Text;
    C->getValue().toString(Text, 10, /*isSigned=*/false);
    return Text.str().str();
  }
  return "incoming";
}

} // namespace notdec::llvm2c
