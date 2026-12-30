#include "notdec-backends/Solidity/Reader.h"
#include "notdec-backends/Solidity/BodyBuilder.h"
#include "notdec-backends/Solidity/TypePrinter.h"
#include "BodyBuilderInternal.h"

#include <algorithm>
#include <cctype>
#include <cstdio>
#include <iterator>
#include <map>
#include <optional>
#include <set>
#include <string>
#include <type_traits>
#include <utility>
#include <variant>
#include <vector>

#include <llvm/ADT/StringRef.h>
#include <llvm/ADT/APInt.h>
#include <llvm/IR/CFG.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/IntrinsicInst.h>
#include <llvm/IR/Metadata.h>
#include <llvm/Support/Casting.h>

namespace notdec::backend::solidity {

namespace {

std::optional<llvm::APInt> constantIntValue(const llvm::Value *V) {
  if (const auto *Int = llvm::dyn_cast_or_null<llvm::ConstantInt>(V)) {
    return Int->getValue();
  }
  return std::nullopt;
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

bool isAbiBoolWord(const llvm::Value *V);

// An anonymous selector entry can consume ABI head words without any
// calldata.index-annotated *direct* load (e.g. when the word only reaches a
// private decoder helper).  Those entries keep their parameterless signature.
struct UnnamedEntryAbiInfo {
  std::set<unsigned> UsedIndices;
  std::set<unsigned> DynamicLengthIndices;
  std::map<unsigned, std::vector<const llvm::Instruction *>> IndexInstructions;
  std::map<unsigned, std::vector<const llvm::Instruction *>> LengthInstructions;
};

void collectUnnamedEntryAbiInfo(const llvm::Function &F,
                                UnnamedEntryAbiInfo &Info) {
  for (const llvm::BasicBlock &BB : F) {
    for (const llvm::Instruction &I : BB) {
      if (std::optional<std::string> Text = BodyBuilder::getStringMetadata(
              I, "notdec.solidity.calldata.index")) {
        if (std::optional<unsigned> Index = detail::parseUnsignedDecimal(*Text)) {
          Info.UsedIndices.insert(*Index);
          Info.IndexInstructions[*Index].push_back(&I);
        }
      }
      if (std::optional<std::string> Text = BodyBuilder::getStringMetadata(
              I, "notdec.solidity.calldata.length")) {
        if (std::optional<unsigned> Index = detail::parseUnsignedDecimal(*Text)) {
          Info.DynamicLengthIndices.insert(*Index);
          Info.LengthInstructions[*Index].push_back(&I);
        }
      }
    }
  }
}

// A dynamic-length parameter may only be declared `bytes calldata` when every
// ABI-head use stays on the raw calldata load path.  BodyMemory's
// annotatedAbiArgumentExpr() skips parameters whose recovered type is not
// word-like (isWordLikeParameter returns false for bytes), so a load keeps its
// existing uint256 __evm_calldataload fallback and cannot conflict with
// word-typed arithmetic.  A non-load use has no raw fallback, so it must keep
// the parameter as uint256 instead.  Dynamic struct decoders look like a
// dynamic tail to the calldata annotations, so explicit struct-decoder
// evidence rejects the `bytes calldata` guess.
bool hasDynamicStructAbiEvidence(const llvm::Function &F,
                                 const UnnamedEntryAbiInfo &Info,
                                 unsigned Index);

bool canDeclareDynamicBytesParameter(const llvm::Function &F,
                                     const UnnamedEntryAbiInfo &Info,
                                     unsigned Index) {
  auto LengthIt = Info.LengthInstructions.find(Index);
  if (LengthIt == Info.LengthInstructions.end() || LengthIt->second.empty()) {
    return false;
  }
  for (const llvm::Instruction *Inst : LengthIt->second) {
    if (!llvm::isa<llvm::LoadInst>(Inst)) {
      return false;
    }
  }
  auto IndexIt = Info.IndexInstructions.find(Index);
  if (IndexIt == Info.IndexInstructions.end() || IndexIt->second.empty()) {
    return false;
  }
  for (const llvm::Instruction *Inst : IndexIt->second) {
    if (!llvm::isa<llvm::LoadInst>(Inst) ||
        !BodyBuilder::getStringMetadata(
             *Inst, "notdec.solidity.calldata.raw").has_value()) {
      return false;
    }
  }
  if (hasDynamicStructAbiEvidence(F, Info, Index)) {
    return false;
  }
  return true;
}

// Recovered scalar types are used inside word arithmetic throughout the body.
// Only a full unsigned word is guaranteed to type-check against every use;
// bool/address/narrow integer guesses would force casts at arbitrary sites and
// can make solc reject the generated function, so recover conservatively.
std::string conservativeUnnamedScalarType(const notdec::ast::HType *Ty) {
  if (Ty == nullptr) {
    return "uint256";
  }
  Ty = Ty->getCanonicalType();
  if (const auto *Int = llvm::dyn_cast<notdec::ast::IntegerType>(Ty)) {
    if (!Int->isSigned() && Int->getBitSize() == 256) {
      return "uint256";
    }
  }
  return "uint256";
}

// ---------------------------------------------------------------------------
// F3-4: conservative ABI guard classification and dynamic parameter helpers.
//
// Unnamed public_0x entries have no ABI spelling in their function name, so
// the parameter types are recovered from the calldata access annotations.
// Value types whose decoder performs a reverting range/mask validation (bool,
// bytesN) are only declared when that validation exists and the loaded word
// is not used by wider arithmetic.  Dynamic tails become arrays only when the
// length word demonstrably participates in a 32-byte stride calldata bound
// check; otherwise they stay `bytes calldata`.
// ---------------------------------------------------------------------------

std::optional<llvm::APInt> constantWordValue(const llvm::Value *V,
                                              unsigned Depth = 0) {
  if (V == nullptr || Depth > 8) {
    return std::nullopt;
  }
  if (const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(V)) {
    return CI->getValue();
  }
  if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    std::optional<llvm::APInt> L =
        constantWordValue(BO->getOperand(0), Depth + 1);
    std::optional<llvm::APInt> R =
        constantWordValue(BO->getOperand(1), Depth + 1);
    if (!L || !R || L->getBitWidth() != R->getBitWidth()) {
      return std::nullopt;
    }
    switch (BO->getOpcode()) {
    case llvm::Instruction::Add:
      return *L + *R;
    case llvm::Instruction::Sub:
      return *L - *R;
    case llvm::Instruction::Mul:
      return *L * *R;
    case llvm::Instruction::And:
      return *L & *R;
    case llvm::Instruction::Or:
      return *L | *R;
    case llvm::Instruction::Xor:
      return *L ^ *R;
    case llvm::Instruction::Shl: {
      if (R->uge(L->getBitWidth())) {
        return llvm::APInt(L->getBitWidth(), 0);
      }
      return *L << R->getZExtValue();
    }
    default:
      return std::nullopt;
    }
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V)) {
    const llvm::Function *Callee = Call->getCalledFunction();
    if (Callee == nullptr || Call->arg_size() != 2) {
      return std::nullopt;
    }
    std::optional<llvm::APInt> A =
        constantWordValue(Call->getArgOperand(0), Depth + 1);
    std::optional<llvm::APInt> B =
        constantWordValue(Call->getArgOperand(1), Depth + 1);
    if (!A || !B || A->getBitWidth() != B->getBitWidth()) {
      return std::nullopt;
    }
    llvm::StringRef Name = Callee->getName();
    if (Name == "evm_add") {
      return *A + *B;
    }
    if (Name == "evm_sub") {
      return *A - *B;
    }
    if (Name == "evm_mul") {
      return *A * *B;
    }
    if (Name == "evm_and") {
      return *A & *B;
    }
    if (Name == "evm_or") {
      return *A | *B;
    }
    if (Name == "evm_xor") {
      return *A ^ *B;
    }
    if (Name == "evm_shl") {
      if (A->uge(B->getBitWidth())) {
        return llvm::APInt(B->getBitWidth(), 0);
      }
      return *B << A->getZExtValue();
    }
    if (Name == "evm_shr") {
      if (A->uge(B->getBitWidth())) {
        return llvm::APInt(B->getBitWidth(), 0);
      }
      return B->lshr(A->getZExtValue());
    }
    return std::nullopt;
  }
  return std::nullopt;
}

bool isZeroWordConstant(const llvm::Value *V) {
  std::optional<llvm::APInt> Value = constantIntValue(V);
  return Value.has_value() && Value->isZero();
}

struct AbiGuardKind {
  enum class Kind { None, Bool, BytesN, Address };
  Kind K = Kind::None;
  unsigned Bytes = 0;
};

AbiGuardKind boolGuardKind() { return AbiGuardKind{AbiGuardKind::Kind::Bool, 0}; }
AbiGuardKind addressGuardKind() {
  return AbiGuardKind{AbiGuardKind::Kind::Address, 0};
}
AbiGuardKind bytesNGuardKind(unsigned N) {
  return AbiGuardKind{AbiGuardKind::Kind::BytesN, N};
}

// For `(word & Mask) == 0`, classify which Solidity ABI value type the mask
// constrains.  BytesN values are left-aligned, so their unused low bits form
// the required-zero mask; addresses are right-aligned, so the high 96 bits
// are required zero.
std::optional<AbiGuardKind> classifyZeroMask(const llvm::APInt &Mask) {
  if (Mask.getBitWidth() != 256) {
    return std::nullopt;
  }
  if (Mask == ~llvm::APInt(256, 1)) {
    return boolGuardKind();
  }
  llvm::APInt Low160 = (llvm::APInt(256, 1) << 160) - 1;
  llvm::APInt High96 = ~Low160;
  if (Mask == High96) {
    return addressGuardKind();
  }
  for (unsigned N = 1; N <= 31; ++N) {
    unsigned Bits = 8 * N;
    llvm::APInt HighMask =
        ((llvm::APInt(256, 1) << Bits) - 1) << (256 - Bits);
    if (Mask == ~HighMask) {
      return bytesNGuardKind(N);
    }
  }
  return std::nullopt;
}

// For `word == (word & Mask)`, classify which value type the allowed-bit mask
// describes.
std::optional<AbiGuardKind> classifyKeepMask(const llvm::APInt &Mask) {
  if (Mask.getBitWidth() != 256) {
    return std::nullopt;
  }
  if (Mask == llvm::APInt(256, 1)) {
    return boolGuardKind();
  }
  llvm::APInt Low160 = (llvm::APInt(256, 1) << 160) - 1;
  if (Mask == Low160) {
    return addressGuardKind();
  }
  for (unsigned N = 1; N <= 31; ++N) {
    unsigned Bits = 8 * N;
    llvm::APInt HighMask =
        ((llvm::APInt(256, 1) << Bits) - 1) << (256 - Bits);
    if (Mask == HighMask) {
      return bytesNGuardKind(N);
    }
  }
  return std::nullopt;
}

bool matchAndWithLoad(const llvm::Value *V, const llvm::Value *Load,
                      const llvm::Value *&Other) {
  if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V);
      BO != nullptr && BO->getOpcode() == llvm::Instruction::And) {
    if (BO->getOperand(0) == Load) {
      Other = BO->getOperand(1);
      return true;
    }
    if (BO->getOperand(1) == Load) {
      Other = BO->getOperand(0);
      return true;
    }
    return false;
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V);
      Call != nullptr && Call->getCalledFunction() != nullptr &&
      Call->getCalledFunction()->getName() == "evm_and" &&
      Call->arg_size() == 2) {
    if (Call->getArgOperand(0) == Load) {
      Other = Call->getArgOperand(1);
      return true;
    }
    if (Call->getArgOperand(1) == Load) {
      Other = Call->getArgOperand(0);
      return true;
    }
  }
  return false;
}

std::optional<unsigned> matchShiftLeftAmount(const llvm::Value *V,
                                             const llvm::Value *Load) {
  if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V);
      BO != nullptr && BO->getOpcode() == llvm::Instruction::Shl &&
      BO->getOperand(0) == Load) {
    std::optional<llvm::APInt> Shift = constantIntValue(BO->getOperand(1));
    if (Shift.has_value() && Shift->ule(256)) {
      return static_cast<unsigned>(Shift->getZExtValue());
    }
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V);
      Call != nullptr && Call->getCalledFunction() != nullptr &&
      Call->getCalledFunction()->getName() == "evm_shl" &&
      Call->arg_size() == 2 && Call->getArgOperand(1) == Load) {
    std::optional<llvm::APInt> Shift = constantIntValue(Call->getArgOperand(0));
    if (Shift.has_value() && Shift->ule(256)) {
      return static_cast<unsigned>(Shift->getZExtValue());
    }
  }
  return std::nullopt;
}

std::optional<unsigned> matchShiftRightAmount(const llvm::Value *V,
                                              const llvm::Value *Load) {
  if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V);
      BO != nullptr && BO->getOpcode() == llvm::Instruction::LShr &&
      BO->getOperand(0) == Load) {
    std::optional<llvm::APInt> Shift = constantIntValue(BO->getOperand(1));
    if (Shift.has_value() && Shift->ule(256)) {
      return static_cast<unsigned>(Shift->getZExtValue());
    }
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V);
      Call != nullptr && Call->getCalledFunction() != nullptr &&
      Call->getCalledFunction()->getName() == "evm_shr" &&
      Call->arg_size() == 2 && Call->getArgOperand(1) == Load) {
    std::optional<llvm::APInt> Shift = constantIntValue(Call->getArgOperand(0));
    if (Shift.has_value() && Shift->ule(256)) {
      return static_cast<unsigned>(Shift->getZExtValue());
    }
  }
  return std::nullopt;
}

// Determine whether the i1 condition C is truth-equivalent to (Load != 0)
// (TrueWhenNonZero == true) or (Load == 0) (TrueWhenNonZero == false).
bool i1ConditionOnLoad(const llvm::Value *C, const llvm::Value *Load,
                       bool &TrueWhenNonZero, unsigned Depth = 0) {
  if (C == nullptr || Depth > 8) {
    return false;
  }
  if (const auto *Z = llvm::dyn_cast<llvm::ZExtInst>(C)) {
    if (Z->getSrcTy()->isIntegerTy(1)) {
      return i1ConditionOnLoad(Z->getOperand(0), Load, TrueWhenNonZero,
                               Depth + 1);
    }
    return false;
  }
  if (const auto *X = llvm::dyn_cast<llvm::BinaryOperator>(C);
      X != nullptr && X->getType()->isIntegerTy(1) &&
      X->getOpcode() == llvm::Instruction::Xor) {
    for (unsigned I = 0; I < 2; ++I) {
      if (const auto *CI =
              llvm::dyn_cast<llvm::ConstantInt>(X->getOperand(I));
          CI != nullptr && CI->getBitWidth() == 1 && CI->isOne()) {
        if (i1ConditionOnLoad(X->getOperand(1 - I), Load, TrueWhenNonZero,
                              Depth + 1)) {
          TrueWhenNonZero = !TrueWhenNonZero;
          return true;
        }
      }
    }
  }
  const auto *Cmp = llvm::dyn_cast<llvm::ICmpInst>(C);
  if (Cmp == nullptr) {
    return false;
  }
  llvm::CmpInst::Predicate P = Cmp->getPredicate();
  if (P != llvm::CmpInst::ICMP_EQ && P != llvm::CmpInst::ICMP_NE) {
    return false;
  }
  const llvm::Value *L = Cmp->getOperand(0);
  const llvm::Value *R = Cmp->getOperand(1);
  if ((L == Load && isZeroWordConstant(R)) ||
      (R == Load && isZeroWordConstant(L))) {
    TrueWhenNonZero = (P == llvm::CmpInst::ICMP_NE);
    return true;
  }
  const llvm::Value *W = nullptr;
  auto IsBooleanValue = [](const llvm::Value *V) {
    if (V->getType()->isIntegerTy(1)) {
      return true;
    }
    const auto *Z = llvm::dyn_cast<llvm::ZExtInst>(V);
    return Z != nullptr && Z->getSrcTy()->isIntegerTy(1);
  };
  if (IsBooleanValue(L) && isZeroWordConstant(R)) {
    W = L;
  } else if (IsBooleanValue(R) && isZeroWordConstant(L)) {
    W = R;
  }
  if (W == nullptr) {
    return false;
  }
  bool Inner = false;
  if (!i1ConditionOnLoad(W, Load, Inner, Depth + 1)) {
    return false;
  }
  bool PredTrueMeansNonZero = (P == llvm::CmpInst::ICMP_NE);
  TrueWhenNonZero = (PredTrueMeansNonZero == Inner);
  return true;
}

// `V` is `zext(C)` where C is the zero/nonzero normalization of Load; such a
// word equals iszero(iszero(Load)).
bool isNormalizedBoolOf(const llvm::Value *V, const llvm::Value *Load) {
  if (V == nullptr) {
    return false;
  }
  const auto *Z = llvm::dyn_cast<llvm::ZExtInst>(V);
  if (Z == nullptr || !Z->getSrcTy()->isIntegerTy(1)) {
    return false;
  }
  bool TrueWhenNonZero = false;
  if (!i1ConditionOnLoad(Z->getOperand(0), Load, TrueWhenNonZero)) {
    return false;
  }
  return TrueWhenNonZero;
}

std::optional<AbiGuardKind>
classifyGuardICmp(const llvm::ICmpInst &Cmp, bool WantTrue,
                  const llvm::Value *Load) {
  llvm::CmpInst::Predicate P = Cmp.getPredicate();
  const llvm::Value *A = Cmp.getOperand(0);
  const llvm::Value *B = Cmp.getOperand(1);
  auto Accept = [&](const AbiGuardKind &K,
                    bool ValidWhenTrue) -> std::optional<AbiGuardKind> {
    if (K.K == AbiGuardKind::Kind::None || WantTrue != ValidWhenTrue) {
      return std::nullopt;
    }
    return K;
  };
  if (P == llvm::CmpInst::ICMP_EQ || P == llvm::CmpInst::ICMP_NE) {
    bool ValidWhenTrue = (P == llvm::CmpInst::ICMP_EQ);
    const llvm::Value *Other = nullptr;
    if (A == Load) {
      Other = B;
    } else if (B == Load) {
      Other = A;
    }
    if (Other != nullptr) {
      if (isNormalizedBoolOf(Other, Load)) {
        return Accept(boolGuardKind(), ValidWhenTrue);
      }
      const llvm::Value *MaskV = nullptr;
      if (matchAndWithLoad(Other, Load, MaskV)) {
        if (auto Mask = constantWordValue(MaskV)) {
          if (auto K = classifyKeepMask(*Mask)) {
            return Accept(*K, ValidWhenTrue);
          }
        }
      }
    }
    const llvm::Value *NonZero = nullptr;
    if (isZeroWordConstant(A)) {
      NonZero = B;
    } else if (isZeroWordConstant(B)) {
      NonZero = A;
    }
    if (NonZero != nullptr) {
      const llvm::Value *MaskV = nullptr;
      if (matchAndWithLoad(NonZero, Load, MaskV)) {
        if (auto Mask = constantWordValue(MaskV)) {
          if (auto K = classifyZeroMask(*Mask)) {
            return Accept(*K, ValidWhenTrue);
          }
        }
      }
      if (auto Shift = matchShiftLeftAmount(NonZero, Load)) {
        if (*Shift > 0 && *Shift < 256 && *Shift % 8 == 0) {
          unsigned N = *Shift / 8;
          if (N >= 1 && N <= 31) {
            return Accept(bytesNGuardKind(N), ValidWhenTrue);
          }
        }
      }
      if (std::optional<unsigned> Shift =
              matchShiftRightAmount(NonZero, Load)) {
        if (*Shift == 160) {
          return Accept(addressGuardKind(), ValidWhenTrue);
        }
      }
    }
    return std::nullopt;
  }
  if (P == llvm::CmpInst::ICMP_ULT || P == llvm::CmpInst::ICMP_ULE ||
      P == llvm::CmpInst::ICMP_UGT || P == llvm::CmpInst::ICMP_UGE) {
    const llvm::Value *ConstSide = nullptr;
    bool Swap = false;
    if (A == Load) {
      ConstSide = B;
    } else if (B == Load) {
      ConstSide = A;
      Swap = true;
    }
    if (ConstSide == nullptr) {
      return std::nullopt;
    }
    std::optional<llvm::APInt> C = constantWordValue(ConstSide);
    if (!C || C->getBitWidth() != 256) {
      return std::nullopt;
    }
    llvm::CmpInst::Predicate NormP = P;
    if (Swap) {
      switch (P) {
      case llvm::CmpInst::ICMP_ULT:
        NormP = llvm::CmpInst::ICMP_UGT;
        break;
      case llvm::CmpInst::ICMP_ULE:
        NormP = llvm::CmpInst::ICMP_UGE;
        break;
      case llvm::CmpInst::ICMP_UGT:
        NormP = llvm::CmpInst::ICMP_ULT;
        break;
      case llvm::CmpInst::ICMP_UGE:
        NormP = llvm::CmpInst::ICMP_ULE;
        break;
      default:
        break;
      }
    }
    if (NormP == llvm::CmpInst::ICMP_ULT && *C == llvm::APInt(256, 2)) {
      return Accept(boolGuardKind(), /*ValidWhenTrue=*/true);
    }
    if (NormP == llvm::CmpInst::ICMP_ULE && *C == llvm::APInt(256, 1)) {
      return Accept(boolGuardKind(), /*ValidWhenTrue=*/true);
    }
    if (NormP == llvm::CmpInst::ICMP_UGT && *C == llvm::APInt(256, 1)) {
      return Accept(boolGuardKind(), /*ValidWhenTrue=*/false);
    }
    if (NormP == llvm::CmpInst::ICMP_UGE && *C == llvm::APInt(256, 2)) {
      return Accept(boolGuardKind(), /*ValidWhenTrue=*/false);
    }
    llvm::APInt AddressLimit = llvm::APInt(256, 1) << 160;
    llvm::APInt AddressMax = AddressLimit - 1;
    if (NormP == llvm::CmpInst::ICMP_ULT && *C == AddressLimit) {
      return Accept(addressGuardKind(), /*ValidWhenTrue=*/true);
    }
    if (NormP == llvm::CmpInst::ICMP_ULE && *C == AddressMax) {
      return Accept(addressGuardKind(), /*ValidWhenTrue=*/true);
    }
    if (NormP == llvm::CmpInst::ICMP_UGT && *C == AddressMax) {
      return Accept(addressGuardKind(), /*ValidWhenTrue=*/false);
    }
    if (NormP == llvm::CmpInst::ICMP_UGE && *C == AddressLimit) {
      return Accept(addressGuardKind(), /*ValidWhenTrue=*/false);
    }
  }
  return std::nullopt;
}

std::optional<AbiGuardKind>
classifyGuardCondition(const llvm::Value *V, bool WantTrue,
                       const llvm::Value *Load, unsigned Depth = 0) {
  if (V == nullptr || Depth > 8) {
    return std::nullopt;
  }
  if (const auto *Z = llvm::dyn_cast<llvm::ZExtInst>(V)) {
    if (Z->getSrcTy()->isIntegerTy(1)) {
      return classifyGuardCondition(Z->getOperand(0), WantTrue, Load,
                                    Depth + 1);
    }
  }
  if (const auto *X = llvm::dyn_cast<llvm::BinaryOperator>(V);
      X != nullptr && X->getType()->isIntegerTy(1) &&
      X->getOpcode() == llvm::Instruction::Xor) {
    for (unsigned I = 0; I < 2; ++I) {
      if (const auto *CI =
              llvm::dyn_cast<llvm::ConstantInt>(X->getOperand(I));
          CI != nullptr && CI->getBitWidth() == 1 && CI->isOne()) {
        return classifyGuardCondition(X->getOperand(1 - I), !WantTrue, Load,
                                      Depth + 1);
      }
    }
  }
  const auto *Cmp = llvm::dyn_cast<llvm::ICmpInst>(V);
  if (Cmp == nullptr) {
    return std::nullopt;
  }
  if (Cmp->getPredicate() == llvm::CmpInst::ICMP_EQ ||
      Cmp->getPredicate() == llvm::CmpInst::ICMP_NE) {
    const llvm::Value *A = Cmp->getOperand(0);
    const llvm::Value *B = Cmp->getOperand(1);
    auto IsBooleanValue = [](const llvm::Value *Val) {
      if (Val->getType()->isIntegerTy(1)) {
        return true;
      }
      const auto *Z = llvm::dyn_cast<llvm::ZExtInst>(Val);
      return Z != nullptr && Z->getSrcTy()->isIntegerTy(1);
    };
    const llvm::Value *W = nullptr;
    if (isZeroWordConstant(A) && IsBooleanValue(B)) {
      W = B;
    } else if (isZeroWordConstant(B) && IsBooleanValue(A)) {
      W = A;
    }
    if (W != nullptr) {
      bool PredTrueMeansNonZero =
          (Cmp->getPredicate() == llvm::CmpInst::ICMP_NE);
      bool InnerWantTrue = (WantTrue == PredTrueMeansNonZero);
      return classifyGuardCondition(W, InnerWantTrue, Load, Depth + 1);
    }
  }
  return classifyGuardICmp(*Cmp, WantTrue, Load);
}

bool isRevertBasicBlock(const llvm::BasicBlock *BB) {
  if (BB == nullptr) {
    return false;
  }
  bool HasRevertCall = false;
  for (const llvm::Instruction &I : *BB) {
    const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
    if (Call == nullptr) {
      continue;
    }
    const llvm::Function *Callee = Call->getCalledFunction();
    if (Callee != nullptr && Callee->getName() == "evm_revert") {
      HasRevertCall = true;
      break;
    }
  }
  return HasRevertCall && BB->getTerminator() != nullptr &&
         llvm::isa<llvm::UnreachableInst>(BB->getTerminator());
}

// A bool/bytesN ABI guard must be part of the entry's unconditional validation
// chain: starting at the entry block, follow unconditional branches and the
// non-revert arm of a guard branch.  A guard nested inside a business branch
// (`if (cond) require(x < 2);`) is not reachable on this spine because the
// business branch itself has two non-revert successors and stops the walk.
bool isOnUnconditionalEntryGuardSpine(const llvm::Function &F,
                                      const llvm::BasicBlock *TargetBB) {
  if (TargetBB == nullptr || F.empty()) {
    return false;
  }
  const llvm::BasicBlock *Current = &F.getEntryBlock();
  std::set<const llvm::BasicBlock *> Visited;
  unsigned Budget = 256;
  while (Current != nullptr && Visited.insert(Current).second &&
         Budget-- != 0) {
    if (Current == TargetBB) {
      return true;
    }
    const auto *Branch =
        llvm::dyn_cast<llvm::BranchInst>(Current->getTerminator());
    if (Branch == nullptr) {
      return false;
    }
    if (!Branch->isConditional()) {
      Current = Branch->getSuccessor(0);
      continue;
    }
    const llvm::BasicBlock *TrueBB = Branch->getSuccessor(0);
    const llvm::BasicBlock *FalseBB = Branch->getSuccessor(1);
    const bool TrueReverts = isRevertBasicBlock(TrueBB);
    const bool FalseReverts = isRevertBasicBlock(FalseBB);
    if (TrueReverts == FalseReverts) {
      return false;
    }
    Current = TrueReverts ? FalseBB : TrueBB;
  }
  return false;
}

std::optional<AbiGuardKind> guardKindForLoad(const llvm::Function &F,
                                             const llvm::LoadInst *Load) {
  std::optional<AbiGuardKind> Found;
  for (const llvm::BasicBlock &BB : F) {
    if (!isOnUnconditionalEntryGuardSpine(F, &BB)) {
      continue;
    }
    const auto *Branch = llvm::dyn_cast<llvm::BranchInst>(BB.getTerminator());
    if (Branch == nullptr || !Branch->isConditional()) {
      continue;
    }
    const llvm::BasicBlock *TrueBB = Branch->getSuccessor(0);
    const llvm::BasicBlock *FalseBB = Branch->getSuccessor(1);
    bool TrueReverts = isRevertBasicBlock(TrueBB);
    bool FalseReverts = isRevertBasicBlock(FalseBB);
    if (TrueReverts == FalseReverts) {
      continue;
    }
    bool ValidWhenTrue = FalseReverts;
    std::optional<AbiGuardKind> Kind = classifyGuardCondition(
        Branch->getCondition(), ValidWhenTrue, Load);
    if (!Kind) {
      continue;
    }
    if (!Found) {
      Found = Kind;
    } else if (Found->K != Kind->K || Found->Bytes != Kind->Bytes) {
      return std::nullopt;
    }
  }
  return Found;
}

// A bool/bytesN word must not feed wider arithmetic.  The guard helpers above
// already consume comparisons and masks; this check keeps uint parameters that
// merely happen to satisfy a small range check from being narrowed.
bool isWordConstant(const llvm::Value *V, const llvm::APInt &Expected) {
  std::optional<llvm::APInt> C = constantWordValue(V);
  return C.has_value() && C->getBitWidth() == Expected.getBitWidth() &&
         *C == Expected;
}

bool isAllowedBoolBitwiseUse(const llvm::Value *Load,
                             const llvm::BinaryOperator &BO) {
  const llvm::Value *Other = nullptr;
  if (BO.getOperand(0) == Load) {
    Other = BO.getOperand(1);
  } else if (BO.getOperand(1) == Load) {
    Other = BO.getOperand(0);
  }
  if (Other == nullptr) {
    return false;
  }
  const llvm::APInt One(256, 1);
  const llvm::APInt NotOne = llvm::APInt::getAllOnes(256) ^ One;
  if (BO.getOpcode() == llvm::Instruction::And) {
    return isWordConstant(Other, One) || isWordConstant(Other, NotOne);
  }
  if (BO.getOpcode() == llvm::Instruction::Xor) {
    return isWordConstant(Other, One);
  }
  return false;
}

bool isAllowedBoolEvmBitwiseUse(const llvm::Value *Load,
                                const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr) {
    return false;
  }
  llvm::StringRef Name = Callee->getName();
  if (Name == "evm_iszero") {
    return true;
  }
  if (Call.arg_size() != 2) {
    return false;
  }
  const llvm::Value *Other = nullptr;
  if (Call.getArgOperand(0) == Load) {
    Other = Call.getArgOperand(1);
  } else if (Call.getArgOperand(1) == Load) {
    Other = Call.getArgOperand(0);
  }
  if (Other == nullptr) {
    return false;
  }
  const llvm::APInt One(256, 1);
  const llvm::APInt NotOne = llvm::APInt::getAllOnes(256) ^ One;
  if (Name == "evm_and") {
    return isWordConstant(Other, One) || isWordConstant(Other, NotOne);
  }
  if (Name == "evm_xor") {
    return isWordConstant(Other, One);
  }
  return false;
}

bool hasOnlyNarrowCompatibleUses(const llvm::Value *Load, bool IsBool) {
  for (const llvm::User *User : Load->users()) {
    if (llvm::isa<llvm::ICmpInst, llvm::PHINode, llvm::SelectInst,
                  llvm::StoreInst, llvm::ReturnInst, llvm::BranchInst,
                  llvm::ZExtInst, llvm::SExtInst, llvm::TruncInst,
                  llvm::BitCastInst, llvm::FreezeInst>(User)) {
      continue;
    }
    if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(User)) {
      if (IsBool) {
        if (!isAllowedBoolBitwiseUse(Load, *BO)) {
          return false;
        }
        continue;
      }
      switch (BO->getOpcode()) {
      case llvm::Instruction::And:
      case llvm::Instruction::Or:
      case llvm::Instruction::Xor:
      case llvm::Instruction::Shl:
      case llvm::Instruction::LShr:
      case llvm::Instruction::AShr:
        continue;
      default:
        return false;
      }
    }
    if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(User)) {
      const llvm::Function *Callee = Call->getCalledFunction();
      if (Callee != nullptr && Callee->getName().starts_with("evm_")) {
        llvm::StringRef Name = Callee->getName();
        if (IsBool) {
          if (isAllowedBoolEvmBitwiseUse(Load, *Call)) {
            continue;
          }
          return false;
        }
        if (Name == "evm_and" || Name == "evm_or" || Name == "evm_xor" ||
            Name == "evm_iszero") {
          continue;
        }
        if (Name == "evm_shl" || Name == "evm_shr" || Name == "evm_sar") {
          continue;
        }
        return false;
      }
      continue;
    }
    return false;
  }
  return true;
}

std::optional<AbiGuardKind>
classifyIndexInstructionsGuardKind(const llvm::Function &F,
                                   const UnnamedEntryAbiInfo &Info,
                                   unsigned Index) {
  auto It = Info.IndexInstructions.find(Index);
  if (It == Info.IndexInstructions.end() || It->second.empty()) {
    return std::nullopt;
  }
  std::optional<AbiGuardKind> Result;
  for (const llvm::Instruction *Inst : It->second) {
    const auto *Load = llvm::dyn_cast<llvm::LoadInst>(Inst);
    if (Load == nullptr || !Load->getType()->isIntegerTy(256)) {
      return std::nullopt;
    }
    std::optional<AbiGuardKind> Kind = guardKindForLoad(F, Load);
    if (!Kind ||
        (Kind->K != AbiGuardKind::Kind::Bool &&
         Kind->K != AbiGuardKind::Kind::BytesN)) {
      return std::nullopt;
    }
    if (!hasOnlyNarrowCompatibleUses(Load,
                                     Kind->K == AbiGuardKind::Kind::Bool)) {
      return std::nullopt;
    }
    if (!Result) {
      Result = Kind;
    } else if (Result->K != Kind->K || Result->Bytes != Kind->Bytes) {
      return std::nullopt;
    }
  }
  return Result;
}

bool valueDerivesFrom(const llvm::Value *V, const llvm::Value *Base,
                      unsigned Depth = 0) {
  if (V == nullptr || Base == nullptr || Depth > 4) {
    return false;
  }
  if (V == Base) {
    return true;
  }
  if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V);
      BO != nullptr &&
      (BO->getOpcode() == llvm::Instruction::Add ||
       BO->getOpcode() == llvm::Instruction::Sub)) {
    return valueDerivesFrom(BO->getOperand(0), Base, Depth + 1) ||
           valueDerivesFrom(BO->getOperand(1), Base, Depth + 1);
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V);
      Call != nullptr && Call->getCalledFunction() != nullptr &&
      Call->arg_size() == 2) {
    llvm::StringRef Name = Call->getCalledFunction()->getName();
    if (Name == "evm_add" || Name == "evm_sub") {
      return valueDerivesFrom(Call->getArgOperand(0), Base, Depth + 1) ||
             valueDerivesFrom(Call->getArgOperand(1), Base, Depth + 1);
    }
  }
  return false;
}

bool isStride32OfValue(const llvm::Value *V, const llvm::Value *Base) {
  if (V == nullptr || Base == nullptr) {
    return false;
  }
  auto Is32 = [](const llvm::Value *C) {
    std::optional<llvm::APInt> Val = constantIntValue(C);
    return Val.has_value() && Val->getActiveBits() <= 64 &&
           Val->getZExtValue() == 32;
  };
  auto IsShift5 = [](const llvm::Value *C) {
    std::optional<llvm::APInt> Val = constantIntValue(C);
    return Val.has_value() && Val->getActiveBits() <= 64 &&
           Val->getZExtValue() == 5;
  };
  if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    if (BO->getOpcode() == llvm::Instruction::Mul) {
      if ((Is32(BO->getOperand(1)) &&
           valueDerivesFrom(BO->getOperand(0), Base)) ||
          (Is32(BO->getOperand(0)) &&
           valueDerivesFrom(BO->getOperand(1), Base))) {
        return true;
      }
    }
    if (BO->getOpcode() == llvm::Instruction::Shl &&
        IsShift5(BO->getOperand(1)) &&
        valueDerivesFrom(BO->getOperand(0), Base)) {
      return true;
    }
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V);
      Call != nullptr && Call->getCalledFunction() != nullptr &&
      Call->arg_size() == 2) {
    llvm::StringRef Name = Call->getCalledFunction()->getName();
    if (Name == "evm_shl" && IsShift5(Call->getArgOperand(0)) &&
        valueDerivesFrom(Call->getArgOperand(1), Base)) {
      return true;
    }
    if (Name == "evm_mul") {
      if ((Is32(Call->getArgOperand(0)) &&
           valueDerivesFrom(Call->getArgOperand(1), Base)) ||
          (Is32(Call->getArgOperand(1)) &&
           valueDerivesFrom(Call->getArgOperand(0), Base))) {
        return true;
      }
    }
  }
  return false;
}

bool instructionDependsOnValue(const llvm::Value *V, const llvm::Value *Target,
                               unsigned Depth = 0) {
  if (V == nullptr || Target == nullptr || Depth > 8) {
    return false;
  }
  if (V == Target) {
    return true;
  }
  const auto *Inst = llvm::dyn_cast<llvm::Instruction>(V);
  if (Inst == nullptr) {
    return false;
  }
  for (const llvm::Use &Operand : Inst->operands()) {
    if (instructionDependsOnValue(Operand.get(), Target, Depth + 1)) {
      return true;
    }
  }
  return false;
}

bool valueCallsFunction(const llvm::Value *V, llvm::StringRef Name,
                        unsigned Depth = 0) {
  if (V == nullptr || Depth > 8) {
    return false;
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V)) {
    if (const llvm::Function *Callee = Call->getCalledFunction();
        Callee != nullptr && Callee->getName() == Name) {
      return true;
    }
  }
  const auto *Inst = llvm::dyn_cast<llvm::Instruction>(V);
  if (Inst == nullptr) {
    return false;
  }
  for (const llvm::Use &Operand : Inst->operands()) {
    if (valueCallsFunction(Operand.get(), Name, Depth + 1)) {
      return true;
    }
  }
  return false;
}

bool conditionReferencesValue(const llvm::Value *Condition,
                              const llvm::Value *Target,
                              unsigned Depth = 0) {
  if (Condition == nullptr || Target == nullptr || Depth > 8) {
    return false;
  }
  if (Condition == Target) {
    return true;
  }
  if (const auto *Z = llvm::dyn_cast<llvm::ZExtInst>(Condition)) {
    if (conditionReferencesValue(Z->getOperand(0), Target, Depth + 1)) {
      return true;
    }
  }
  if (const auto *Cmp = llvm::dyn_cast<llvm::ICmpInst>(Condition)) {
    if (conditionReferencesValue(Cmp->getOperand(0), Target, Depth + 1) ||
        conditionReferencesValue(Cmp->getOperand(1), Target, Depth + 1)) {
      return true;
    }
  }
  if (const auto *X = llvm::dyn_cast<llvm::BinaryOperator>(Condition)) {
    if (conditionReferencesValue(X->getOperand(0), Target, Depth + 1) ||
        conditionReferencesValue(X->getOperand(1), Target, Depth + 1)) {
      return true;
    }
  }
  return false;
}

bool icmpUsedByRevertingBranch(const llvm::Function &F,
                               const llvm::ICmpInst *Cmp) {
  for (const llvm::BasicBlock &BB : F) {
    const auto *Branch = llvm::dyn_cast<llvm::BranchInst>(BB.getTerminator());
    if (Branch == nullptr || !Branch->isConditional()) {
      continue;
    }
    if (!conditionReferencesValue(Branch->getCondition(), Cmp)) {
      continue;
    }
    if (isRevertBasicBlock(Branch->getSuccessor(0)) !=
        isRevertBasicBlock(Branch->getSuccessor(1))) {
      return true;
    }
  }
  return false;
}

bool hasCalldataSizeBoundCheckFor(const llvm::Function &F,
                                  const llvm::Value *Expr) {
  for (const llvm::BasicBlock &BB : F) {
    for (const llvm::Instruction &I : BB) {
      const auto *Cmp = llvm::dyn_cast<llvm::ICmpInst>(&I);
      if (Cmp == nullptr) {
        continue;
      }
      const llvm::Value *A = Cmp->getOperand(0);
      const llvm::Value *B = Cmp->getOperand(1);
      bool ADepends = instructionDependsOnValue(A, Expr);
      bool BDepends = instructionDependsOnValue(B, Expr);
      if (!ADepends && !BDepends) {
        continue;
      }
      bool AIsSize = valueCallsFunction(A, "evm_calldatasize");
      bool BIsSize = valueCallsFunction(B, "evm_calldatasize");
      if (!AIsSize && !BIsSize) {
        continue;
      }
      if (icmpUsedByRevertingBranch(F, Cmp)) {
        return true;
      }
    }
  }
  return false;
}

bool instructionIsStride32(const llvm::Value *V, const llvm::Value *Length) {
  return isStride32OfValue(V, Length);
}

bool lengthHasStride32BoundCheck(const llvm::Function &F,
                                 const llvm::Instruction *LengthInst) {
  if (LengthInst == nullptr) {
    return false;
  }
  std::set<const llvm::Value *> Visited;
  std::vector<const llvm::Value *> Worklist{LengthInst};
  unsigned Budget = 64;
  while (!Worklist.empty() && Budget-- != 0) {
    const llvm::Value *Cur = Worklist.back();
    Worklist.pop_back();
    if (!Visited.insert(Cur).second) {
      continue;
    }
    for (const llvm::User *User : Cur->users()) {
      const auto *Inst = llvm::dyn_cast<llvm::Instruction>(User);
      if (Inst == nullptr || !Inst->getType()->isIntegerTy(256)) {
        continue;
      }
      if (instructionIsStride32(Inst, LengthInst)) {
        if (hasCalldataSizeBoundCheckFor(F, Inst)) {
          return true;
        }
        continue;
      }
      if (llvm::isa<llvm::BinaryOperator>(Inst) ||
          llvm::isa<llvm::CastInst>(Inst)) {
        Worklist.push_back(Inst);
      }
    }
  }
  return false;
}

bool valueUsesStride32Of(const llvm::Value *V, const llvm::Value *Length,
                         unsigned Depth = 0) {
  if (V == nullptr || Depth > 6) {
    return false;
  }
  if (isStride32OfValue(V, Length)) {
    return true;
  }
  const auto *Inst = llvm::dyn_cast<llvm::Instruction>(V);
  if (Inst == nullptr) {
    return false;
  }
  for (const llvm::Use &Operand : Inst->operands()) {
    if (valueUsesStride32Of(Operand.get(), Length, Depth + 1)) {
      return true;
    }
  }
  return false;
}

bool lengthHasDirectByteConflict(const llvm::Function &F,
                                 const llvm::Instruction *LengthInst) {
  if (LengthInst == nullptr) {
    return false;
  }
  std::set<const llvm::Value *> Visited;
  std::vector<const llvm::Value *> Worklist{LengthInst};
  unsigned Budget = 64;
  while (!Worklist.empty() && Budget-- != 0) {
    const llvm::Value *Cur = Worklist.back();
    Worklist.pop_back();
    if (!Visited.insert(Cur).second) {
      continue;
    }
    for (const llvm::User *User : Cur->users()) {
      const auto *Inst = llvm::dyn_cast<llvm::Instruction>(User);
      if (Inst == nullptr) {
        continue;
      }
      if (instructionIsStride32(Inst, LengthInst)) {
        continue;
      }
      if (const auto *Cmp = llvm::dyn_cast<llvm::ICmpInst>(Inst)) {
        const llvm::Value *A = Cmp->getOperand(0);
        const llvm::Value *B = Cmp->getOperand(1);
        if ((valueCallsFunction(A, "evm_calldatasize") ||
             valueCallsFunction(B, "evm_calldatasize")) &&
            icmpUsedByRevertingBranch(F, Cmp)) {
          return true;
        }
        continue;
      }
      if (const auto *Copy = llvm::dyn_cast<llvm::MemCpyInst>(Inst)) {
        const llvm::Value *Len = Copy->getLength();
        if (instructionDependsOnValue(Len, LengthInst) &&
            !valueUsesStride32Of(Len, LengthInst)) {
          return true;
        }
        continue;
      }
      if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(Inst)) {
        if (const llvm::Function *Callee = Call->getCalledFunction();
            Callee != nullptr &&
            Callee->getName() == "evm_calldatacopy" &&
            Call->arg_size() >= 5) {
          const llvm::Value *Len = Call->getArgOperand(4);
          if (instructionDependsOnValue(Len, LengthInst) &&
              !valueUsesStride32Of(Len, LengthInst)) {
            return true;
          }
          continue;
        }
      }
      if (llvm::isa<llvm::BinaryOperator>(Inst) ||
          llvm::isa<llvm::CastInst>(Inst)) {
        Worklist.push_back(Inst);
      }
    }
  }
  return false;
}

bool isWordConstantValue(const llvm::Value *V, std::uint64_t Expected) {
  std::optional<llvm::APInt> C = constantIntValue(V);
  return C.has_value() && C->getActiveBits() <= 64 &&
         C->getZExtValue() == Expected;
}

bool isStride32IndexValue(const llvm::Value *V) {
  if (V == nullptr) {
    return false;
  }
  if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    if (BO->getOpcode() == llvm::Instruction::Mul &&
        (isWordConstantValue(BO->getOperand(0), 32) ||
         isWordConstantValue(BO->getOperand(1), 32))) {
      return true;
    }
    if (BO->getOpcode() == llvm::Instruction::Shl &&
        isWordConstantValue(BO->getOperand(1), 5)) {
      return true;
    }
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V);
      Call != nullptr && Call->getCalledFunction() != nullptr &&
      Call->arg_size() == 2) {
    llvm::StringRef Name = Call->getCalledFunction()->getName();
    if (Name == "evm_shl" && isWordConstantValue(Call->getArgOperand(0), 5)) {
      return true;
    }
    if (Name == "evm_mul" &&
        (isWordConstantValue(Call->getArgOperand(0), 32) ||
         isWordConstantValue(Call->getArgOperand(1), 32))) {
      return true;
    }
  }
  return false;
}

bool valueHasStride32Term(const llvm::Value *V, unsigned Depth = 0) {
  if (V == nullptr || Depth > 6) {
    return false;
  }
  if (isStride32IndexValue(V)) {
    return true;
  }
  if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    return valueHasStride32Term(BO->getOperand(0), Depth + 1) ||
           valueHasStride32Term(BO->getOperand(1), Depth + 1);
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V)) {
    for (const llvm::Use &Arg : Call->args()) {
      if (valueHasStride32Term(Arg.get(), Depth + 1)) {
        return true;
      }
    }
  }
  return false;
}

void flattenAddOperands(const llvm::Value *V,
                        std::vector<const llvm::Value *> &Out,
                        unsigned Depth = 0) {
  if (V == nullptr || Depth > 8) {
    return;
  }
  if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V);
      BO != nullptr && BO->getOpcode() == llvm::Instruction::Add) {
    flattenAddOperands(BO->getOperand(0), Out, Depth + 1);
    flattenAddOperands(BO->getOperand(1), Out, Depth + 1);
    return;
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V);
      Call != nullptr && Call->getCalledFunction() != nullptr &&
      Call->arg_size() == 2 &&
      Call->getCalledFunction()->getName() == "evm_add") {
    flattenAddOperands(Call->getArgOperand(0), Out, Depth + 1);
    flattenAddOperands(Call->getArgOperand(1), Out, Depth + 1);
    return;
  }
  Out.push_back(V);
}

bool offsetBindsParamHeadPlus36PlusStride(const llvm::Value *Offset,
                                          const UnnamedEntryAbiInfo &Info,
                                          unsigned ParamIndex) {
  if (Offset == nullptr) {
    return false;
  }
  std::vector<const llvm::Value *> Terms;
  flattenAddOperands(Offset, Terms);
  std::uint64_t ConstOffset = 0;
  bool SawHead = false;
  bool SawStride = false;
  for (const llvm::Value *Term : Terms) {
    if (std::optional<llvm::APInt> C = constantIntValue(Term);
        C.has_value() && C->getActiveBits() <= 64) {
      ConstOffset += C->getZExtValue();
      continue;
    }
    if (valueHasStride32Term(Term)) {
      SawStride = true;
      continue;
    }
    if (const auto *HeadLoad = llvm::dyn_cast<llvm::LoadInst>(Term)) {
      std::optional<std::string> Text = BodyBuilder::getStringMetadata(
          *HeadLoad, "notdec.solidity.calldata.index");
      if (!Text.has_value()) {
        return false;
      }
      std::optional<unsigned> Parsed = detail::parseUnsignedDecimal(*Text);
      if (!Parsed.has_value() || *Parsed != ParamIndex || SawHead) {
        return false;
      }
      auto It = Info.IndexInstructions.find(ParamIndex);
      if (It == Info.IndexInstructions.end() ||
          std::find(It->second.begin(), It->second.end(), HeadLoad) ==
              It->second.end()) {
        return false;
      }
      SawHead = true;
      continue;
    }
    return false;
  }
  return SawHead && SawStride && ConstOffset == 36;
}

bool isStride32ElementLoadForParam(const llvm::LoadInst &Load,
                                   const UnnamedEntryAbiInfo &Info,
                                   unsigned ParamIndex) {
  const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(Load.getPointerOperand());
  if (ITP == nullptr) {
    return false;
  }
  const auto *Add = llvm::dyn_cast<llvm::BinaryOperator>(ITP->getOperand(0));
  if (Add == nullptr || Add->getOpcode() != llvm::Instruction::Add) {
    return false;
  }
  const llvm::Value *Offset = nullptr;
  for (unsigned I = 0; I < 2; ++I) {
    const auto *BaseInt =
        llvm::dyn_cast<llvm::PtrToIntInst>(Add->getOperand(I));
    if (BaseInt != nullptr &&
        detail::isCalldataBasePointer(*BaseInt->getOperand(0))) {
      Offset = Add->getOperand(1 - I);
      break;
    }
  }
  return Offset != nullptr &&
         offsetBindsParamHeadPlus36PlusStride(Offset, Info, ParamIndex);
}

bool hasAddressElementValidationForParam(const llvm::Function &F,
                                         const UnnamedEntryAbiInfo &Info,
                                         unsigned ParamIndex) {
  for (const llvm::BasicBlock &BB : F) {
    for (const llvm::Instruction &I : BB) {
      const auto *Load = llvm::dyn_cast<llvm::LoadInst>(&I);
      if (Load == nullptr || !Load->getType()->isIntegerTy(256)) {
        continue;
      }
      if (!BodyBuilder::getStringMetadata(I,
              "notdec.solidity.calldata.raw").has_value()) {
        continue;
      }
      if (BodyBuilder::getStringMetadata(I,
              "notdec.solidity.calldata.index").has_value() ||
          BodyBuilder::getStringMetadata(I,
              "notdec.solidity.calldata.length").has_value()) {
        continue;
      }
      if (!isStride32ElementLoadForParam(*Load, Info, ParamIndex)) {
        continue;
      }
      std::optional<AbiGuardKind> Kind = guardKindForLoad(F, Load);
      if (Kind && Kind->K == AbiGuardKind::Kind::Address) {
        return true;
      }
    }
  }
  return false;
}

bool extractCalldataPointerOffset(const llvm::Value *Ptr,
                                  const llvm::Value *&Offset) {
  if (Ptr == nullptr) {
    return false;
  }
  if (const auto *GEP = llvm::dyn_cast<llvm::GetElementPtrInst>(Ptr)) {
    if (detail::isCalldataBasePointer(*GEP->getPointerOperand()) &&
        GEP->getNumIndices() == 1 &&
        GEP->getSourceElementType()->isIntegerTy(8)) {
      Offset = GEP->getOperand(1);
      return true;
    }
  }
  const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(Ptr);
  if (ITP == nullptr) {
    return false;
  }
  const auto *Add =
      llvm::dyn_cast<llvm::BinaryOperator>(ITP->getOperand(0));
  if (Add == nullptr || Add->getOpcode() != llvm::Instruction::Add) {
    return false;
  }
  for (unsigned I = 0; I < 2; ++I) {
    const auto *BaseInt =
        llvm::dyn_cast<llvm::PtrToIntInst>(Add->getOperand(I));
    if (BaseInt != nullptr &&
        detail::isCalldataBasePointer(*BaseInt->getOperand(0))) {
      Offset = Add->getOperand(1 - I);
      return true;
    }
  }
  return false;
}

bool extractRawCalldataLoadOffset(const llvm::LoadInst &Load,
                                  const llvm::Value *&Offset) {
  if (!BodyBuilder::getStringMetadata(
           Load, "notdec.solidity.calldata.raw").has_value()) {
    return false;
  }
  return extractCalldataPointerOffset(Load.getPointerOperand(), Offset);
}

std::vector<const llvm::LoadInst *>
paramAbiHeadLoads(const UnnamedEntryAbiInfo &Info, unsigned Index) {
  std::vector<const llvm::LoadInst *> Result;
  auto It = Info.IndexInstructions.find(Index);
  if (It == Info.IndexInstructions.end()) {
    return Result;
  }
  for (const llvm::Instruction *Inst : It->second) {
    const auto *Load = llvm::dyn_cast<llvm::LoadInst>(Inst);
    if (Load == nullptr) {
      continue;
    }
    const llvm::Value *Offset = nullptr;
    if (!extractRawCalldataLoadOffset(*Load, Offset)) {
      continue;
    }
    std::optional<llvm::APInt> C = constantIntValue(Offset);
    if (!C.has_value() || C->getActiveBits() > 64 ||
        C->getZExtValue() != 4 + 32ull * Index) {
      continue;
    }
    Result.push_back(Load);
  }
  return Result;
}

bool addSignedBounded(std::int64_t &Sum, std::int64_t Delta,
                      std::int64_t Limit) {
  if (Delta > Limit || Delta < -Limit) {
    return false;
  }
  if (Delta > 0 && Sum > Limit - Delta) {
    return false;
  }
  if (Delta < 0 && Sum < -Limit - Delta) {
    return false;
  }
  Sum += Delta;
  return true;
}

void flattenSignedAddOperands(
    const llvm::Value *V, int Sign,
    std::vector<std::pair<const llvm::Value *, int>> &Out,
    unsigned Depth = 0) {
  if (V == nullptr || Depth > 12) {
    return;
  }
  if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    if (BO->getOpcode() == llvm::Instruction::Add) {
      flattenSignedAddOperands(BO->getOperand(0), Sign, Out, Depth + 1);
      flattenSignedAddOperands(BO->getOperand(1), Sign, Out, Depth + 1);
      return;
    }
    if (BO->getOpcode() == llvm::Instruction::Sub) {
      flattenSignedAddOperands(BO->getOperand(0), Sign, Out, Depth + 1);
      flattenSignedAddOperands(BO->getOperand(1), -Sign, Out, Depth + 1);
      return;
    }
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V);
      Call != nullptr && Call->getCalledFunction() != nullptr &&
      Call->arg_size() == 2) {
    llvm::StringRef Name = Call->getCalledFunction()->getName();
    if (Name == "evm_add") {
      flattenSignedAddOperands(Call->getArgOperand(0), Sign, Out, Depth + 1);
      flattenSignedAddOperands(Call->getArgOperand(1), Sign, Out, Depth + 1);
      return;
    }
    if (Name == "evm_sub") {
      flattenSignedAddOperands(Call->getArgOperand(0), Sign, Out, Depth + 1);
      flattenSignedAddOperands(Call->getArgOperand(1), -Sign, Out, Depth + 1);
      return;
    }
  }
  Out.push_back({V, Sign});
}

bool offsetMatchesHeadPlusConst(
    const llvm::Value *Value,
    const std::vector<const llvm::LoadInst *> &Heads,
    std::uint64_t ExpectedConst) {
  if (Value == nullptr) {
    return false;
  }
  std::vector<const llvm::Value *> Terms;
  flattenAddOperands(Value, Terms);
  bool SawHead = false;
  std::uint64_t Sum = 0;
  for (const llvm::Value *Term : Terms) {
    if (Term == nullptr) {
      return false;
    }
    if (std::find(Heads.begin(), Heads.end(), Term) != Heads.end()) {
      if (SawHead) {
        return false;
      }
      SawHead = true;
      continue;
    }
    if (std::optional<llvm::APInt> C = constantIntValue(Term);
        C.has_value() && C->getActiveBits() <= 60) {
      std::uint64_t Val = C->getZExtValue();
      if (Sum > (1ULL << 60) - Val) {
        return false;
      }
      Sum += Val;
      continue;
    }
    return false;
  }
  return SawHead && Sum == ExpectedConst;
}

bool matchesHeadPlus36PlusLength(
    const llvm::Value *Value,
    const std::vector<const llvm::LoadInst *> &Heads,
    const llvm::Instruction *LengthInst) {
  if (Value == nullptr || LengthInst == nullptr) {
    return false;
  }
  std::vector<const llvm::Value *> Terms;
  flattenAddOperands(Value, Terms);
  bool SawHead = false;
  bool SawLength = false;
  std::uint64_t Sum = 0;
  for (const llvm::Value *Term : Terms) {
    if (Term == nullptr) {
      return false;
    }
    if (std::find(Heads.begin(), Heads.end(), Term) != Heads.end()) {
      if (SawHead) {
        return false;
      }
      SawHead = true;
      continue;
    }
    if (std::optional<llvm::APInt> C = constantIntValue(Term);
        C.has_value() && C->getActiveBits() <= 60) {
      std::uint64_t Val = C->getZExtValue();
      if (Sum > (1ULL << 60) - Val) {
        return false;
      }
      Sum += Val;
      continue;
    }
    if (instructionDependsOnValue(Term, LengthInst)) {
      if (SawLength || valueUsesStride32Of(Term, LengthInst)) {
        return false;
      }
      SawLength = true;
      continue;
    }
    return false;
  }
  return SawHead && SawLength && Sum == 36;
}

bool matchesCalldatasizeMinusHead36(
    const llvm::Value *Value,
    const std::vector<const llvm::LoadInst *> &Heads) {
  if (Value == nullptr) {
    return false;
  }
  std::vector<std::pair<const llvm::Value *, int>> Terms;
  flattenSignedAddOperands(Value, 1, Terms);
  bool SawSize = false;
  bool SawHead = false;
  std::int64_t Constant = 0;
  for (const auto &Entry : Terms) {
    const llvm::Value *Term = Entry.first;
    const int Sign = Entry.second;
    if (Term == nullptr || Sign == 0) {
      return false;
    }
    if (valueCallsFunction(Term, "evm_calldatasize")) {
      if (SawSize || Sign != 1) {
        return false;
      }
      SawSize = true;
      continue;
    }
    if (std::find(Heads.begin(), Heads.end(), Term) != Heads.end()) {
      if (SawHead || Sign != -1) {
        return false;
      }
      SawHead = true;
      continue;
    }
    if (std::optional<llvm::APInt> C = constantIntValue(Term);
        C.has_value() && C->getActiveBits() <= 60) {
      std::int64_t Delta =
          static_cast<std::int64_t>(Sign) *
          static_cast<std::int64_t>(C->getZExtValue());
      if (!addSignedBounded(Constant, Delta, 1LL << 60)) {
        return false;
      }
      continue;
    }
    return false;
  }
  return SawSize && SawHead && Constant == -36;
}

bool matchesPureLengthTerm(const llvm::Value *Value,
                           const llvm::Instruction *LengthInst) {
  if (Value == nullptr || LengthInst == nullptr) {
    return false;
  }
  std::vector<std::pair<const llvm::Value *, int>> Terms;
  flattenSignedAddOperands(Value, 1, Terms);
  bool SawLength = false;
  std::int64_t Constant = 0;
  for (const auto &Entry : Terms) {
    const llvm::Value *Term = Entry.first;
    const int Sign = Entry.second;
    if (Term == nullptr || Sign == 0) {
      return false;
    }
    if (instructionDependsOnValue(Term, LengthInst)) {
      if (SawLength || valueUsesStride32Of(Term, LengthInst)) {
        return false;
      }
      SawLength = true;
      continue;
    }
    if (std::optional<llvm::APInt> C = constantIntValue(Term);
        C.has_value() && C->getActiveBits() <= 60) {
      std::int64_t Delta =
          static_cast<std::int64_t>(Sign) *
          static_cast<std::int64_t>(C->getZExtValue());
      if (!addSignedBounded(Constant, Delta, 1LL << 60)) {
        return false;
      }
      continue;
    }
    return false;
  }
  return SawLength && Constant == 0;
}

// Positive bytes evidence: the length word participates either in a copy of
// head + 36 bytes (calldatacopy / llvm.memcpy) or in a byte-length bound check
// "head + 36 + len <= calldatasize" / "len <= calldatasize - (head + 36)".
// Stride-32 scalarized accesses (shl 5 / mul 32) are not byte-length evidence.
bool hasBytesLengthBoundsOrCopyEvidence(
    const llvm::Function &F,
    const std::vector<const llvm::LoadInst *> &Heads,
    const llvm::Instruction *LengthInst) {
  if (LengthInst == nullptr || Heads.empty()) {
    return false;
  }
  for (const llvm::BasicBlock &BB : F) {
    for (const llvm::Instruction &I : BB) {
      if (const auto *Copy = llvm::dyn_cast<llvm::MemCpyInst>(&I)) {
        const llvm::Value *Len = Copy->getLength();
        if (!instructionDependsOnValue(Len, LengthInst) ||
            valueUsesStride32Of(Len, LengthInst)) {
          continue;
        }
        const llvm::Value *SourceOffset = nullptr;
        if (extractCalldataPointerOffset(Copy->getSource(), SourceOffset) &&
            offsetMatchesHeadPlusConst(SourceOffset, Heads, 36)) {
          return true;
        }
        continue;
      }
      if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I)) {
        if (const llvm::Function *Callee = Call->getCalledFunction();
            Callee != nullptr &&
            Callee->getName() == "evm_calldatacopy" &&
            Call->arg_size() >= 5) {
          const llvm::Value *Len = Call->getArgOperand(4);
          if (!instructionDependsOnValue(Len, LengthInst) ||
              valueUsesStride32Of(Len, LengthInst)) {
            continue;
          }
          if (offsetMatchesHeadPlusConst(Call->getArgOperand(3), Heads, 36)) {
            return true;
          }
        }
        continue;
      }
      if (const auto *Cmp = llvm::dyn_cast<llvm::ICmpInst>(&I)) {
        switch (Cmp->getPredicate()) {
        case llvm::CmpInst::ICMP_SGT:
        case llvm::CmpInst::ICMP_SGE:
        case llvm::CmpInst::ICMP_SLT:
        case llvm::CmpInst::ICMP_SLE:
        case llvm::CmpInst::ICMP_UGT:
        case llvm::CmpInst::ICMP_UGE:
        case llvm::CmpInst::ICMP_ULT:
        case llvm::CmpInst::ICMP_ULE:
          break;
        default:
          continue;
        }
        const llvm::Value *A = Cmp->getOperand(0);
        const llvm::Value *B = Cmp->getOperand(1);
        bool AIsSize = valueCallsFunction(A, "evm_calldatasize");
        bool BIsSize = valueCallsFunction(B, "evm_calldatasize");
        if (AIsSize == BIsSize) {
          continue;
        }
        const llvm::Value *SizeSide = AIsSize ? A : B;
        const llvm::Value *OtherSide = AIsSize ? B : A;
        if (instructionDependsOnValue(SizeSide, LengthInst)) {
          continue;
        }
        if (matchesHeadPlus36PlusLength(OtherSide, Heads, LengthInst) ||
            (matchesPureLengthTerm(OtherSide, LengthInst) &&
             matchesCalldatasizeMinusHead36(SizeSide, Heads))) {
          return true;
        }
      }
    }
  }
  return false;
}

// (a) A fixed-offset calldataload at head + C (C >= 36, e.g. 36/68/100/132/
// 164) is a second-or-later struct head word, not a bytes length/stride
// access.  Variable-index element loads (head + 36 + stride*idx) carry a
// non-constant addend and are excluded.  A head + 36 first-word read is a
// legitimate bytes access when positive bytes length/copy evidence exists; a
// struct field load at head + 36 lacks that evidence.  Constants are bounded
// before accumulation so uint64 cannot wrap.
bool hasFixedStructFieldLoad(const llvm::Function &F,
                             const UnnamedEntryAbiInfo &Info,
                             unsigned Index) {
  std::vector<const llvm::LoadInst *> Heads = paramAbiHeadLoads(Info, Index);
  if (Heads.empty()) {
    return false;
  }
  bool HasPositiveBytesEvidence = false;
  auto LengthIt = Info.LengthInstructions.find(Index);
  if (LengthIt != Info.LengthInstructions.end()) {
    for (const llvm::Instruction *LengthInst : LengthIt->second) {
      if (hasBytesLengthBoundsOrCopyEvidence(F, Heads, LengthInst)) {
        HasPositiveBytesEvidence = true;
        break;
      }
    }
  }
  for (const llvm::BasicBlock &BB : F) {
    for (const llvm::Instruction &I : BB) {
      const auto *Load = llvm::dyn_cast<llvm::LoadInst>(&I);
      if (Load == nullptr || !Load->getType()->isIntegerTy(256)) {
        continue;
      }
      const llvm::Value *Offset = nullptr;
      if (!extractRawCalldataLoadOffset(*Load, Offset)) {
        continue;
      }
      std::vector<const llvm::Value *> Terms;
      flattenAddOperands(Offset, Terms);
      bool SawHead = false;
      bool Invalid = false;
      std::uint64_t Sum = 0;
      for (const llvm::Value *Term : Terms) {
        if (std::find(Heads.begin(), Heads.end(), Term) != Heads.end()) {
          if (SawHead) {
            Invalid = true;
            break;
          }
          SawHead = true;
          continue;
        }
        if (std::optional<llvm::APInt> C = constantIntValue(Term);
            C.has_value() && C->getActiveBits() <= 60) {
          std::uint64_t Val = C->getZExtValue();
          if (Sum > (1ULL << 60) - Val) {
            Invalid = true;
            break;
          }
          Sum += Val;
          continue;
        }
        Invalid = true;
        break;
      }
      if (!Invalid && SawHead &&
          (Sum >= 68 || (Sum >= 36 && !HasPositiveBytesEvidence))) {
        return true;
      }
    }
  }
  return false;
}

bool isAddressOrNarrowLengthMask(const llvm::APInt &Mask,
                                 bool Ignore64BitMask) {
  if (Mask.getBitWidth() != 256) {
    return false;
  }
  for (unsigned W : {8u, 16u, 32u, 64u, 96u, 128u, 160u}) {
    if (W == 64 && Ignore64BitMask) {
      continue;
    }
    llvm::APInt Low = (llvm::APInt(256, 1) << W) - 1;
    if (W == 160) {
      if (Mask == Low || Mask == ~Low) {
        return true;
      }
    } else if (Mask == ~Low) {
      return true;
    }
  }
  return false;
}

// (b) The mis-annotated first tail word is validated as an address or a
// narrow integer via a bit mask.  Standard bytes-length upper-bound checks are
// icmp <= (1<<64)-1 / < (1<<64), not mask operations, and stay allowed.
bool lengthHasAddressOrNarrowMask(const llvm::Instruction *LengthInst,
                                  bool HasPositiveBytesEvidence) {
  if (LengthInst == nullptr) {
    return false;
  }
  auto CheckValue = [&](const llvm::Value *V) -> bool {
    for (const llvm::User *User : V->users()) {
      const llvm::Value *Other = nullptr;
      if (!matchAndWithLoad(User, V, Other)) {
        continue;
      }
      std::optional<llvm::APInt> Mask = constantWordValue(Other);
      if (Mask.has_value() &&
          isAddressOrNarrowLengthMask(*Mask, HasPositiveBytesEvidence)) {
        return true;
      }
    }
    return false;
  };
  if (CheckValue(LengthInst)) {
    return true;
  }
  for (const llvm::User *User : LengthInst->users()) {
    if (const auto *Cast = llvm::dyn_cast<llvm::CastInst>(User)) {
      if (CheckValue(Cast)) {
        return true;
      }
    }
  }
  return false;
}

// (c) A multi-word struct decoder lower-bounds the tail size:
//   calldatasize - (head + 4) >= K  or  > K - 1, K >= 64 and K % 32 == 0.
// Compute K from the comparison's signed additive terms.  Both operand orders
// and both success guards (D > K-1) and revert-on-true guards (D < K) are
// normalized to D + 4 + Sum <op> 0 with D = calldatasize - (head + 4).
std::optional<unsigned>
tailMinSizeFromICmp(const llvm::ICmpInst &Cmp,
                    const std::vector<const llvm::LoadInst *> &Heads) {
  if (Heads.empty()) {
    return std::nullopt;
  }
  llvm::CmpInst::Predicate Pred = Cmp.getPredicate();
  switch (Pred) {
  case llvm::CmpInst::ICMP_SGT:
  case llvm::CmpInst::ICMP_SGE:
  case llvm::CmpInst::ICMP_SLT:
  case llvm::CmpInst::ICMP_SLE:
  case llvm::CmpInst::ICMP_UGT:
  case llvm::CmpInst::ICMP_UGE:
  case llvm::CmpInst::ICMP_ULT:
  case llvm::CmpInst::ICMP_ULE:
    break;
  default:
    return std::nullopt;
  }
  std::vector<std::pair<const llvm::Value *, int>> Terms;
  flattenSignedAddOperands(Cmp.getOperand(0), 1, Terms);
  flattenSignedAddOperands(Cmp.getOperand(1), -1, Terms);
  bool SawSize = false;
  bool SawHead = false;
  int SizeSign = 0;
  int HeadSign = 0;
  bool Invalid = false;
  constexpr std::int64_t kConstantLimit = 1LL << 50;
  std::int64_t Sum = 0;
  for (const auto &Entry : Terms) {
    const llvm::Value *Term = Entry.first;
    const int Sign = Entry.second;
    if (Term == nullptr || Sign == 0) {
      Invalid = true;
      break;
    }
    if (std::find(Heads.begin(), Heads.end(), Term) != Heads.end()) {
      if (SawHead) {
        Invalid = true;
        break;
      }
      SawHead = true;
      HeadSign = Sign;
      continue;
    }
    if (valueCallsFunction(Term, "evm_calldatasize")) {
      if (SawSize) {
        Invalid = true;
        break;
      }
      SawSize = true;
      SizeSign = Sign;
      continue;
    }
    if (std::optional<llvm::APInt> C = constantIntValue(Term); C.has_value()) {
      if (!C->isSignedIntN(51)) {
        Invalid = true;
        break;
      }
      llvm::APInt Limit(64, 1);
      Limit <<= 50;
      llvm::APInt Narrow = C->sextOrTrunc(64);
      if (Narrow.slt(-Limit) || Narrow.sgt(Limit)) {
        Invalid = true;
        break;
      }
      std::int64_t Value = Narrow.getSExtValue();
      std::int64_t Delta = Sign > 0 ? Value : -Value;
      if (!addSignedBounded(Sum, Delta, kConstantLimit)) {
        Invalid = true;
        break;
      }
      continue;
    }
    Invalid = true;
    break;
  }
  if (Invalid || !SawSize || !SawHead || SizeSign != -HeadSign) {
    return std::nullopt;
  }
  if (SizeSign == -1 && HeadSign == 1) {
    Sum = -Sum;
    switch (Pred) {
    case llvm::CmpInst::ICMP_SGT:
      Pred = llvm::CmpInst::ICMP_SLT;
      break;
    case llvm::CmpInst::ICMP_SLT:
      Pred = llvm::CmpInst::ICMP_SGT;
      break;
    case llvm::CmpInst::ICMP_SGE:
      Pred = llvm::CmpInst::ICMP_SLE;
      break;
    case llvm::CmpInst::ICMP_SLE:
      Pred = llvm::CmpInst::ICMP_SGE;
      break;
    case llvm::CmpInst::ICMP_UGT:
      Pred = llvm::CmpInst::ICMP_ULT;
      break;
    case llvm::CmpInst::ICMP_ULT:
      Pred = llvm::CmpInst::ICMP_UGT;
      break;
    case llvm::CmpInst::ICMP_UGE:
      Pred = llvm::CmpInst::ICMP_ULE;
      break;
    case llvm::CmpInst::ICMP_ULE:
      Pred = llvm::CmpInst::ICMP_UGE;
      break;
    default:
      return std::nullopt;
    }
  }
  // LHS - RHS = calldatasize - head + Sum = D + 4 + Sum where
  // D = calldatasize - (head + 4).  Revert-on-true guards are inverted:
  //   SGT/UGT (D + 4 + Sum > 0) or SLE/ULE (revert D + 4 + Sum <= 0):
  //     K = -(4 + Sum) + 1
  //   SGE/UGE (D + 4 + Sum >= 0) or SLT/ULT (revert D + 4 + Sum < 0):
  //     K = -(4 + Sum)
  std::int64_t Base = -(4 + Sum);
  std::int64_t Threshold = 0;
  switch (Pred) {
  case llvm::CmpInst::ICMP_SGT:
  case llvm::CmpInst::ICMP_UGT:
  case llvm::CmpInst::ICMP_SLE:
  case llvm::CmpInst::ICMP_ULE:
    Threshold = Base + 1;
    break;
  case llvm::CmpInst::ICMP_SGE:
  case llvm::CmpInst::ICMP_UGE:
  case llvm::CmpInst::ICMP_SLT:
  case llvm::CmpInst::ICMP_ULT:
    Threshold = Base;
    break;
  default:
    return std::nullopt;
  }
  if (Threshold < 0 || Threshold > 0x100000) {
    return std::nullopt;
  }
  return static_cast<unsigned>(Threshold);
}

bool hasMultiWordStructTailGuard(const llvm::Function &F,
                                 const UnnamedEntryAbiInfo &Info,
                                 unsigned Index) {
  std::vector<const llvm::LoadInst *> Heads = paramAbiHeadLoads(Info, Index);
  if (Heads.empty()) {
    return false;
  }
  for (const llvm::BasicBlock &BB : F) {
    for (const llvm::Instruction &I : BB) {
      const auto *Cmp = llvm::dyn_cast<llvm::ICmpInst>(&I);
      if (Cmp == nullptr) {
        continue;
      }
      std::optional<unsigned> K = tailMinSizeFromICmp(*Cmp, Heads);
      if (K.has_value() && *K >= 64 && *K % 32 == 0) {
        return true;
      }
    }
  }
  return false;
}

bool hasDynamicStructAbiEvidence(const llvm::Function &F,
                                 const UnnamedEntryAbiInfo &Info,
                                 unsigned Index) {
  if (hasFixedStructFieldLoad(F, Info, Index)) {
    return true;
  }
  auto LengthIt = Info.LengthInstructions.find(Index);
  if (LengthIt != Info.LengthInstructions.end()) {
    std::vector<const llvm::LoadInst *> Heads = paramAbiHeadLoads(Info, Index);
    for (const llvm::Instruction *Inst : LengthIt->second) {
      bool HasPositiveBytesEvidence =
          hasBytesLengthBoundsOrCopyEvidence(F, Heads, Inst);
      if (lengthHasAddressOrNarrowMask(Inst, HasPositiveBytesEvidence)) {
        return true;
      }
    }
  }
  if (hasMultiWordStructTailGuard(F, Info, Index)) {
    return true;
  }
  return false;
}

bool functionHasDirectCallSite(const llvm::Function &F) {
  bool Found = false;
  for (const llvm::Use &Use : F.uses()) {
    const auto *Call = llvm::dyn_cast<llvm::CallBase>(Use.getUser());
    if (Call == nullptr || Call->getCalledFunction() != &F) {
      return false;
    }
    Found = true;
  }
  return Found;
}

std::optional<llvm::APInt> uniformCallsiteConstantInt(
    const llvm::Function &F, const llvm::Argument *Arg, bool &HasCallsite) {
  HasCallsite = false;
  if (Arg == nullptr) {
    return std::nullopt;
  }
  std::optional<llvm::APInt> Common;
  for (const llvm::Use &Use : F.uses()) {
    const llvm::User *User = Use.getUser();
    const auto *Call = llvm::dyn_cast<llvm::CallBase>(User);
    if (Call == nullptr || Call->getCalledFunction() != &F ||
        Arg->getArgNo() >= Call->arg_size()) {
      return std::nullopt;
    }
    const auto *C = llvm::dyn_cast<llvm::ConstantInt>(
        Call->getArgOperand(Arg->getArgNo()));
    if (C == nullptr) {
      return std::nullopt;
    }
    llvm::APInt Value = C->getValue().zextOrTrunc(256);
    if (!Common) {
      Common = Value;
      HasCallsite = true;
    } else if (*Common != Value) {
      return std::nullopt;
    }
  }
  if (!HasCallsite) {
    return std::nullopt;
  }
  return Common;
}

void recoverUnnamedEntryParameters(
    const llvm::Function &F,
    const ::notdec::llvm2c::HTypeResult *HT,
    const StorageSlotMap *StorageSlots, Function &Result) {
  if (!Result.Parameters.empty()) {
    return;
  }
  if (!llvm::StringRef(Result.Name).starts_with("public_0x")) {
    return;
  }
  UnnamedEntryAbiInfo Info;
  collectUnnamedEntryAbiInfo(F, Info);
  if (Info.UsedIndices.empty()) {
    return;
  }
  const unsigned MaxIndex = *Info.UsedIndices.rbegin();
  if (MaxIndex >= 12) {
    return;
  }
  auto NameIsTaken = [&](const std::string &Candidate) {
    if (StorageSlots != nullptr) {
      for (const auto &Entry : *StorageSlots) {
        if (Entry.second.Name == Candidate) {
          return true;
        }
      }
    }
    for (const Parameter &Param : Result.Parameters) {
      if (Param.Name == Candidate) {
        return true;
      }
    }
    return false;
  };
  for (unsigned Index = 0; Index <= MaxIndex; ++Index) {
    std::string Type = "uint256";
    std::string DataLocation;
    if (Info.DynamicLengthIndices.count(Index) != 0 &&
        canDeclareDynamicBytesParameter(F, Info, Index)) {
      bool HasStride32 = false;
      bool HasByteConflict = false;
      auto LengthIt = Info.LengthInstructions.find(Index);
      if (LengthIt != Info.LengthInstructions.end()) {
        for (const llvm::Instruction *LengthInst : LengthIt->second) {
          if (lengthHasStride32BoundCheck(F, LengthInst)) {
            HasStride32 = true;
          }
          if (lengthHasDirectByteConflict(F, LengthInst)) {
            HasByteConflict = true;
          }
        }
      }
      if (HasStride32 && !HasByteConflict) {
        Type = hasAddressElementValidationForParam(F, Info, Index)
                   ? "address[]"
                   : "uint256[]";
      } else {
        Type = "bytes";
      }
      DataLocation = "calldata";
    } else if (Info.DynamicLengthIndices.count(Index) == 0) {
      if (std::optional<AbiGuardKind> Guard =
              classifyIndexInstructionsGuardKind(F, Info, Index)) {
        if (Guard->K == AbiGuardKind::Kind::Bool) {
          Type = "bool";
        } else if (Guard->K == AbiGuardKind::Kind::BytesN) {
          Type = "bytes" + std::to_string(Guard->Bytes);
        }
      } else if (HT != nullptr) {
        auto It = Info.IndexInstructions.find(Index);
        if (It != Info.IndexInstructions.end()) {
          for (const llvm::Instruction *Inst : It->second) {
            const notdec::ast::HType *Ty = HT->getDefaultValueType(
                getExtValuePtr(const_cast<llvm::Instruction *>(Inst), nullptr));
            Type = conservativeUnnamedScalarType(Ty);
            break;
          }
        }
      }
    }
    const std::string BaseName = "arg" + std::to_string(Index);
    std::string Name = BaseName;
    unsigned Suffix = 1;
    while (NameIsTaken(Name)) {
      Name = BaseName + "_" + std::to_string(Suffix++);
    }
    Result.Parameters.push_back(
        Parameter{TypeRef{Type}, Name, DataLocation, false});
  }
}

bool isEvmCallerValue(const llvm::Value *V) {
  const auto *Call = llvm::dyn_cast_or_null<llvm::CallBase>(V);
  return Call != nullptr && Call->getCalledFunction() != nullptr &&
         Call->getCalledFunction()->getName() == "evm_caller";
}

std::vector<Parameter> eventTopicParameters(const llvm::CallBase &Call) {
  std::vector<Parameter> Params;
  if (Call.arg_size() <= 4) {
    return Params;
  }

  for (unsigned Arg = 4; Arg < Call.arg_size(); ++Arg) {
    const llvm::Value *Topic = Call.getArgOperand(Arg);
    std::string Type = "uint256";
    if (isEvmCallerValue(Topic)) {
      Type = "address";
    } else if (isAbiBoolWord(Topic)) {
      Type = "bool";
    }
    Params.push_back(Parameter{TypeRef{Type},
                               "arg" + std::to_string(Params.size()),
                               /*DataLocation=*/"",
                               /*Indexed=*/true});
  }
  return Params;
}

std::optional<unsigned> parseEventDataWords(llvm::StringRef Text) {
  llvm::StringRef Trimmed = Text.trim();
  if (Trimmed.empty()) {
    return std::nullopt;
  }
  unsigned Value = 0;
  if (Trimmed.getAsInteger(10, Value)) {
    return std::nullopt;
  }
  if (Value < 1 || Value > 8) {
    return std::nullopt;
  }
  return Value;
}

bool isValidEventDataColumnType(llvm::StringRef Type) {
  if (Type == "bool") {
    return true;
  }
  const bool Signed = Type.starts_with("int");
  const bool Unsigned = Type.starts_with("uint");
  if (!Signed && !Unsigned) {
    return false;
  }
  llvm::StringRef WidthText =
      Type.drop_front(Signed ? 3 : 4).trim();
  if (WidthText.empty()) {
    return false;
  }
  unsigned Width = 0;
  if (WidthText.getAsInteger(10, Width)) {
    return false;
  }
  if (Width < 8 || Width > 256 || Width % 8 != 0) {
    return false;
  }
  return WidthText == std::to_string(Width);
}

std::vector<std::string> parseEventDataTypes(llvm::StringRef Text,
                                             unsigned ExpectedWords) {
  std::vector<std::string> Types(ExpectedWords, "uint256");
  if (Text.empty()) {
    return Types;
  }
  std::vector<std::string> Tokens;
  std::size_t Start = 0;
  while (true) {
    std::size_t Comma = Text.find(',', Start);
    if (Comma == llvm::StringRef::npos) {
      Tokens.push_back(Text.substr(Start).trim().str());
      break;
    }
    Tokens.push_back(Text.substr(Start, Comma - Start).trim().str());
    Start = Comma + 1;
  }
  if (Tokens.size() != ExpectedWords) {
    return Types;
  }
  for (unsigned I = 0; I < ExpectedWords; ++I) {
    llvm::StringRef Token(Tokens[I]);
    if (isValidEventDataColumnType(Token)) {
      Types[I] = Token.str();
    }
  }
  return Types;
}

struct AggregatedEventData {
  bool UseData = false;
  unsigned Words = 0;
  std::vector<std::string> Types;
};

AggregatedEventData aggregateUnknownEventData(
    const std::vector<const llvm::CallBase *> &Calls) {
  AggregatedEventData Result;
  if (Calls.empty()) {
    return Result;
  }
  std::optional<unsigned> CommonWords;
  std::vector<std::vector<std::string>> PerCallTypes;
  for (const llvm::CallBase *Call : Calls) {
    if (Call == nullptr) {
      return Result;
    }
    std::optional<std::string> WordsText = BodyBuilder::getStringMetadata(
        *Call, "notdec.solidity.event.data_words");
    if (!WordsText.has_value()) {
      return Result;
    }
    std::optional<unsigned> Words = parseEventDataWords(*WordsText);
    if (!Words.has_value()) {
      return Result;
    }
    if (CommonWords.has_value() && *CommonWords != *Words) {
      return Result;
    }
    CommonWords = *Words;
    std::vector<std::string> Columns(*Words, "uint256");
    if (std::optional<std::string> TypesText = BodyBuilder::getStringMetadata(
            *Call, "notdec.solidity.event.data_types")) {
      Columns = parseEventDataTypes(*TypesText, *Words);
    }
    PerCallTypes.push_back(std::move(Columns));
  }
  if (!CommonWords.has_value()) {
    return Result;
  }
  Result.UseData = true;
  Result.Words = *CommonWords;
  Result.Types.assign(Result.Words, "uint256");
  for (unsigned I = 0; I < Result.Words; ++I) {
    const std::string &First = PerCallTypes.front()[I];
    bool AllSame = true;
    for (const std::vector<std::string> &CallTypes : PerCallTypes) {
      if (CallTypes[I] != First) {
        AllSame = false;
        break;
      }
    }
    Result.Types[I] = AllSame ? First : "uint256";
  }
  return Result;
}

bool isFreeMemoryPointerInit(const llvm::Instruction &I) {
  const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&I);
  if (Store == nullptr) {
    return false;
  }
  std::optional<llvm::APInt> Pointer =
      constantIntToPtrValue(Store->getPointerOperand());
  std::optional<llvm::APInt> Value = constantIntValue(Store->getValueOperand());
  return Pointer.has_value() && Value.has_value() && *Pointer == 64 &&
         *Value == 128;
}

bool isDemoteSSAAllocaPoint(const llvm::Instruction &I) {
  return llvm::isa<llvm::BitCastInst>(I) &&
         I.getName() == "reg2mem alloca point";
}

std::optional<std::uint64_t> parseStorageSlotName(llvm::StringRef Name) {
  if (!Name.consume_front("slot:") && !Name.consume_front("slot_")) {
    return std::nullopt;
  }
  std::uint64_t Value = 0;
  bool SawDigit = false;
  for (char C : Name) {
    if (!std::isdigit(static_cast<unsigned char>(C))) {
      break;
    }
    SawDigit = true;
    Value = Value * 10 + static_cast<std::uint64_t>(C - '0');
  }
  if (!SawDigit) {
    return std::nullopt;
  }
  return Value;
}

bool isEmptyPayableFallbackSelector(const llvm::Function &F) {
  if (F.isDeclaration() ||
      !F.getName().starts_with("public___function_selector")) {
    return false;
  }
  if (F.size() != 1) {
    return false;
  }

  bool SawMemoryInit = false;
  for (const llvm::Instruction &I : F.front()) {
    if (llvm::isa<llvm::ReturnInst>(I)) {
      continue;
    }
    if (isDemoteSSAAllocaPoint(I)) {
      continue;
    }
    if (isFreeMemoryPointerInit(I)) {
      SawMemoryInit = true;
      continue;
    }
    return false;
  }
  return SawMemoryInit;
}

bool isAbiBoolWord(const llvm::Value *V) {
  if (V == nullptr) {
    return false;
  }
  if (V->getType()->isIntegerTy(1)) {
    return true;
  }
  const auto *Cast = llvm::dyn_cast<llvm::ZExtInst>(V);
  return Cast != nullptr && Cast->getSrcTy()->isIntegerTy(1);
}

std::optional<std::string> signedReturnTypeForWord(const llvm::Value *V) {
  const auto *Call = llvm::dyn_cast_or_null<llvm::CallBase>(V);
  if (Call == nullptr || Call->getCalledFunction() == nullptr) {
    return std::nullopt;
  }
  llvm::StringRef Name = Call->getCalledFunction()->getName();
  if (Name == "evm_sdiv" || Name == "evm_smod" || Name == "evm_sar") {
    return "int256";
  }
  if (Name != "evm_signextend" || Call->arg_size() < 2) {
    return std::nullopt;
  }
  std::optional<llvm::APInt> ByteIndex =
      constantIntValue(Call->getArgOperand(0));
  if (!ByteIndex.has_value() || ByteIndex->ugt(31)) {
    return std::nullopt;
  }
  return "int" + std::to_string((ByteIndex->getZExtValue() + 1) * 8);
}

const llvm::Value *findStoredReturnValue(const llvm::CallBase &Call,
                                         const llvm::APInt &ReturnOffset) {
  for (auto It = llvm::BasicBlock::const_iterator(&Call), Begin =
                                                      Call.getParent()->begin();
       It != Begin;) {
    --It;
    const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&*It);
    if (Store == nullptr) {
      continue;
    }
    std::optional<llvm::APInt> StoreOffset =
        constantIntToPtrValue(Store->getPointerOperand());
    if (StoreOffset.has_value() && *StoreOffset == ReturnOffset) {
      return Store->getValueOperand();
    }
  }
  return nullptr;
}

std::optional<std::string>
getFunctionMetadataString(const llvm::Function &F, llvm::StringRef Kind) {
  const llvm::MDNode *Node = F.getMetadata(Kind);
  if (Node == nullptr || Node->getNumOperands() != 1) {
    return std::nullopt;
  }
  const auto *Value = llvm::dyn_cast<llvm::MDString>(Node->getOperand(0));
  if (Value == nullptr) {
    return std::nullopt;
  }
  return Value->getString().str();
}

bool hasTruthyFunctionMetadata(const llvm::Function &F,
                               llvm::StringRef Kind) {
  const llvm::MDNode *Node = F.getMetadata(Kind);
  if (Node == nullptr) {
    return false;
  }
  if (Node->getNumOperands() == 1) {
    if (const auto *Value =
            llvm::dyn_cast<llvm::MDString>(Node->getOperand(0))) {
      return Value->getString() != "false";
    }
  }
  return true;
}

enum class SelectorWordKind { RawWord, Shifted };

std::optional<SelectorWordKind> selectorWordKind(const llvm::Value *V,
                                                 unsigned Depth = 0) {
  if (V == nullptr || Depth > 8) {
    return std::nullopt;
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V)) {
    const llvm::Function *Callee = Call->getCalledFunction();
    if (Callee == nullptr) {
      return std::nullopt;
    }
    if (Callee->getName() == "evm_calldataload" && Call->arg_size() == 2) {
      std::optional<llvm::APInt> Offset =
          constantIntValue(Call->getArgOperand(1));
      if (Offset.has_value() && Offset->isZero()) {
        return SelectorWordKind::RawWord;
      }
      return std::nullopt;
    }
    if (Callee->getName() == "evm_shr" && Call->arg_size() == 2) {
      std::optional<llvm::APInt> Shift =
          constantIntValue(Call->getArgOperand(0));
      if (Shift.has_value() && *Shift == 224 &&
          selectorWordKind(Call->getArgOperand(1), Depth + 1) ==
              SelectorWordKind::RawWord) {
        return SelectorWordKind::Shifted;
      }
    }
    return std::nullopt;
  }
  if (const auto *Bin = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    if (Bin->getOpcode() == llvm::Instruction::LShr) {
      std::optional<llvm::APInt> Shift =
          constantIntValue(Bin->getOperand(1));
      if (Shift.has_value() && *Shift == 224 &&
          selectorWordKind(Bin->getOperand(0), Depth + 1) ==
              SelectorWordKind::RawWord) {
        return SelectorWordKind::Shifted;
      }
    }
    if (Bin->getOpcode() == llvm::Instruction::And) {
      for (unsigned I = 0; I < 2; ++I) {
        std::optional<llvm::APInt> Mask =
            constantIntValue(Bin->getOperand(1 - I));
        if (Mask.has_value() && *Mask == 0xffffffffULL &&
            selectorWordKind(Bin->getOperand(I), Depth + 1) ==
                SelectorWordKind::Shifted) {
          return SelectorWordKind::Shifted;
        }
      }
    }
    return std::nullopt;
  }
  if (const auto *Trunc = llvm::dyn_cast<llvm::TruncInst>(V)) {
    return selectorWordKind(Trunc->getOperand(0), Depth + 1);
  }
  if (const auto *ZExt = llvm::dyn_cast<llvm::ZExtInst>(V)) {
    return selectorWordKind(ZExt->getOperand(0), Depth + 1);
  }
  return std::nullopt;
}

std::optional<std::uint64_t>
selectorFromConstant(const llvm::APInt &Value, SelectorWordKind Kind) {
  if (Kind == SelectorWordKind::RawWord) {
    if (Value.getBitWidth() <= 224) {
      return std::nullopt;
    }
    llvm::APInt LowMask =
        llvm::APInt::getLowBitsSet(Value.getBitWidth(), 224);
    if (!(Value & LowMask).isZero()) {
      return std::nullopt;
    }
    llvm::APInt Selector = Value.lshr(224).trunc(32);
    return Selector.getZExtValue();
  }
  if (Value.getActiveBits() > 32) {
    return std::nullopt;
  }
  return Value.getZExtValue();
}

struct SelectorGuard {
  std::uint64_t Selector = 0;
  bool EqualityWhenTrue = false;
};

std::optional<SelectorGuard> matchSelectorCondition(const llvm::Value *Cond,
                                                    unsigned Depth = 0) {
  if (Cond == nullptr || Depth > 8) {
    return std::nullopt;
  }
  if (const auto *Freeze = llvm::dyn_cast<llvm::FreezeInst>(Cond)) {
    return matchSelectorCondition(Freeze->getOperand(0), Depth + 1);
  }
  const auto *Cmp = llvm::dyn_cast<llvm::ICmpInst>(Cond);
  if (Cmp == nullptr) {
    return std::nullopt;
  }
  const bool IsEq = Cmp->getPredicate() == llvm::CmpInst::ICMP_EQ;
  const bool IsNe = Cmp->getPredicate() == llvm::CmpInst::ICMP_NE;
  if (!IsEq && !IsNe) {
    return std::nullopt;
  }
  for (unsigned I = 0; I < 2; ++I) {
    const llvm::Value *Left = Cmp->getOperand(I);
    const llvm::Value *Right = Cmp->getOperand(1 - I);
    const auto *Const = llvm::dyn_cast<llvm::ConstantInt>(Right);
    if (Const == nullptr) {
      continue;
    }
    if (std::optional<SelectorWordKind> Kind = selectorWordKind(Left)) {
      if (std::optional<std::uint64_t> Selector =
              selectorFromConstant(Const->getValue(), *Kind)) {
        return SelectorGuard{*Selector, IsEq};
      }
    }
    const auto *ZExt = llvm::dyn_cast<llvm::ZExtInst>(Left);
    if (ZExt == nullptr || !ZExt->getSrcTy()->isIntegerTy(1)) {
      continue;
    }
    if (!Const->isZero() && !Const->isOne()) {
      continue;
    }
    std::optional<SelectorGuard> Inner =
        matchSelectorCondition(ZExt->getOperand(0), Depth + 1);
    if (!Inner.has_value()) {
      continue;
    }
    const bool Flip = (IsEq && Const->isZero()) || (IsNe && Const->isOne());
    if (Flip) {
      Inner->EqualityWhenTrue = !Inner->EqualityWhenTrue;
    }
    return Inner;
  }
  return std::nullopt;
}

struct EdgeSelectorGuard {
  bool IsSelectorBranch = false;
  std::optional<std::uint64_t> Selector;
  std::vector<std::uint64_t> Selectors;
};

EdgeSelectorGuard matchSelectorGuardEdge(const llvm::BasicBlock *Pred,
                                         const llvm::BasicBlock *CallBB) {
  EdgeSelectorGuard Result;
  if (Pred == nullptr || CallBB == nullptr) {
    return Result;
  }
  const llvm::Instruction *Term = Pred->getTerminator();
  if (const auto *Br = llvm::dyn_cast_or_null<llvm::BranchInst>(Term)) {
    if (!Br->isConditional()) {
      return Result;
    }
    const llvm::BasicBlock *TrueDest = Br->getSuccessor(0);
    const llvm::BasicBlock *FalseDest = Br->getSuccessor(1);
    bool TakenTrue = false;
    if (CallBB == TrueDest && CallBB != FalseDest) {
      TakenTrue = true;
    } else if (CallBB == FalseDest && CallBB != TrueDest) {
      TakenTrue = false;
    } else {
      return Result;
    }
    std::optional<SelectorGuard> Guard =
        matchSelectorCondition(Br->getCondition());
    if (!Guard.has_value()) {
      return Result;
    }
    Result.IsSelectorBranch = true;
    const bool EqualityEdge =
        TakenTrue ? Guard->EqualityWhenTrue : !Guard->EqualityWhenTrue;
    if (EqualityEdge) {
      Result.Selector = Guard->Selector;
      Result.Selectors.push_back(Guard->Selector);
    }
    return Result;
  }
  if (const auto *Sw = llvm::dyn_cast_or_null<llvm::SwitchInst>(Term)) {
    std::optional<SelectorWordKind> Kind = selectorWordKind(Sw->getCondition());
    if (!Kind.has_value()) {
      return Result;
    }
    Result.IsSelectorBranch = true;
    if (Sw->getDefaultDest() == CallBB) {
      return Result;
    }
    std::optional<std::uint64_t> Found;
    unsigned Matches = 0;
    for (const auto &Case : Sw->cases()) {
      if (Case.getCaseSuccessor() != CallBB) {
        continue;
      }
      std::optional<std::uint64_t> Selector =
          selectorFromConstant(Case.getCaseValue()->getValue(), *Kind);
      if (!Selector.has_value()) {
        Result.Selectors.clear();
        return Result;
      }
      ++Matches;
      Found = Selector;
      Result.Selectors.push_back(*Selector);
    }
    if (Matches == 1) {
      Result.Selector = Found;
    }
    return Result;
  }
  return Result;
}

std::optional<std::uint64_t>
matchSelectorGuardForBlock(const llvm::BasicBlock *CallBB) {
  if (CallBB == nullptr) {
    return std::nullopt;
  }
  bool SawPred = false;
  std::optional<std::uint64_t> Selector;
  for (const llvm::BasicBlock *Pred : llvm::predecessors(CallBB)) {
    SawPred = true;
    EdgeSelectorGuard Edge = matchSelectorGuardEdge(Pred, CallBB);
    if (!Edge.IsSelectorBranch || !Edge.Selector.has_value()) {
      return std::nullopt;
    }
    if (!Selector.has_value()) {
      Selector = Edge.Selector;
    } else if (*Selector != *Edge.Selector) {
      return std::nullopt;
    }
  }
  return (SawPred && Selector.has_value()) ? Selector : std::nullopt;
}

bool isCallValueCallee(const llvm::Value *V) {
  const auto *Call = llvm::dyn_cast_or_null<llvm::CallBase>(V);
  if (Call == nullptr) {
    return false;
  }
  const llvm::Function *Callee = Call->getCalledFunction();
  return Callee != nullptr && Callee->getName() == "evm_callvalue";
}

bool isZeroConstant(const llvm::Value *V) {
  std::optional<llvm::APInt> C = constantIntValue(V);
  return C.has_value() && C->isZero();
}

bool isCallValueDerived(const llvm::Value *V, unsigned Depth = 0) {
  if (V == nullptr || Depth > 8) {
    return false;
  }
  if (isCallValueCallee(V)) {
    return true;
  }
  if (const auto *Freeze = llvm::dyn_cast<llvm::FreezeInst>(V)) {
    return isCallValueDerived(Freeze->getOperand(0), Depth + 1);
  }
  if (const auto *Cast = llvm::dyn_cast<llvm::CastInst>(V)) {
    if (llvm::isa<llvm::ZExtInst>(Cast) || llvm::isa<llvm::TruncInst>(Cast) ||
        llvm::isa<llvm::SExtInst>(Cast) || llvm::isa<llvm::BitCastInst>(Cast)) {
      return isCallValueDerived(Cast->getOperand(0), Depth + 1);
    }
  }
  return false;
}

// Recognize the evm2llvm callvalue zero-test shape:
//   callvalue -> icmp eq/ne 0 -> zext/trunc/freeze -> icmp ne/eq 0 -> branch
// as well as the InstCombine-shaped direct icmp eq/ne callvalue, 0 -> branch.
bool isCallValueZeroBoolExpr(const llvm::Value *V, unsigned Depth = 0) {
  if (V == nullptr || Depth > 8) {
    return false;
  }
  if (const auto *Freeze = llvm::dyn_cast<llvm::FreezeInst>(V)) {
    return isCallValueZeroBoolExpr(Freeze->getOperand(0), Depth + 1);
  }
  if (const auto *Cast = llvm::dyn_cast<llvm::CastInst>(V)) {
    if ((llvm::isa<llvm::ZExtInst>(Cast) || llvm::isa<llvm::TruncInst>(Cast) ||
         llvm::isa<llvm::SExtInst>(Cast)) &&
        (Cast->getSrcTy()->isIntegerTy(1) ||
         Cast->getDestTy()->isIntegerTy(1))) {
      return isCallValueZeroBoolExpr(Cast->getOperand(0), Depth + 1);
    }
    return false;
  }
  const auto *Cmp = llvm::dyn_cast<llvm::ICmpInst>(V);
  if (Cmp == nullptr) {
    return false;
  }
  if (Cmp->getPredicate() != llvm::CmpInst::ICMP_EQ &&
      Cmp->getPredicate() != llvm::CmpInst::ICMP_NE) {
    return false;
  }
  for (unsigned I = 0; I < 2; ++I) {
    const llvm::Value *Operand = Cmp->getOperand(I);
    const llvm::Value *Other = Cmp->getOperand(1 - I);
    if (!isZeroConstant(Other)) {
      continue;
    }
    if (isCallValueDerived(Operand)) {
      return true;
    }
    if (isCallValueZeroBoolExpr(Operand, Depth + 1)) {
      return true;
    }
  }
  return false;
}

bool blockHasEvmRevert(const llvm::BasicBlock &BB) {
  for (const llvm::Instruction &I : BB) {
    const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
    if (Call == nullptr) {
      continue;
    }
    const llvm::Function *Callee = Call->getCalledFunction();
    if (Callee != nullptr && Callee->getName() == "evm_revert") {
      return true;
    }
  }
  return false;
}

bool blockReachesEvmRevert(const llvm::BasicBlock *Start,
                           unsigned MaxDepth = 4) {
  if (Start == nullptr) {
    return false;
  }
  std::set<const llvm::BasicBlock *> Visited;
  std::vector<std::pair<const llvm::BasicBlock *, unsigned>> Work;
  Work.push_back({Start, 0});
  while (!Work.empty()) {
    const llvm::BasicBlock *BB = Work.back().first;
    unsigned Depth = Work.back().second;
    Work.pop_back();
    if (BB == nullptr || !Visited.insert(BB).second) {
      continue;
    }
    if (blockHasEvmRevert(*BB)) {
      return true;
    }
    if (Depth >= MaxDepth) {
      continue;
    }
    for (const llvm::BasicBlock *Succ : llvm::successors(BB)) {
      Work.push_back({Succ, Depth + 1});
    }
  }
  return false;
}

// Conservatively detect a callvalue non-payable guard that is still present in
// the function (for example because PayabilityGuardPass skipped a complex CFG
// or a non-empty revert block).  A genuine msg.value read used only for
// arithmetic or return has no eq/ne-zero branch to evm_revert and is not matched.
bool functionHasUnmatchedCallvalueGuard(const llvm::Function &F) {
  for (const llvm::BasicBlock &BB : F) {
    const auto *Br = llvm::dyn_cast<llvm::BranchInst>(BB.getTerminator());
    if (Br == nullptr || !Br->isConditional()) {
      continue;
    }
    if (!isCallValueZeroBoolExpr(Br->getCondition())) {
      continue;
    }
    for (unsigned I = 0; I < 2; ++I) {
      if (blockReachesEvmRevert(Br->getSuccessor(I), 4)) {
        return true;
      }
    }
  }
  return false;
}

bool dependsOnSelectorValue(const llvm::Value *V, unsigned Depth = 0) {
  if (V == nullptr || Depth > 10) {
    return false;
  }
  if (selectorWordKind(V).has_value()) {
    return true;
  }
  const auto *Inst = llvm::dyn_cast<llvm::Instruction>(V);
  if (Inst == nullptr) {
    return false;
  }
  for (const llvm::Value *Operand : Inst->operands()) {
    if (dependsOnSelectorValue(Operand, Depth + 1)) {
      return true;
    }
  }
  return false;
}

bool blockIsSelectorBranch(const llvm::BasicBlock &BB) {
  const llvm::Instruction *Term = BB.getTerminator();
  if (const auto *Br = llvm::dyn_cast_or_null<llvm::BranchInst>(Term)) {
    if (!Br->isConditional()) {
      return false;
    }
    return matchSelectorCondition(Br->getCondition()).has_value() ||
           dependsOnSelectorValue(Br->getCondition());
  }
  if (const auto *Sw = llvm::dyn_cast_or_null<llvm::SwitchInst>(Term)) {
    return selectorWordKind(Sw->getCondition()).has_value() ||
           dependsOnSelectorValue(Sw->getCondition());
  }
  return false;
}

bool dispatcherFunctionHasGlobalGuard(const llvm::Function &F) {
  if (F.empty()) {
    return false;
  }
  std::set<const llvm::BasicBlock *> SelectorBlocks;
  for (const llvm::BasicBlock &BB : F) {
    if (blockIsSelectorBranch(BB)) {
      SelectorBlocks.insert(&BB);
    }
  }
  const llvm::BasicBlock *Entry = &F.getEntryBlock();
  if (SelectorBlocks.empty()) {
    // If the selector comparison shape is not recognized, stay conservative:
    // any callvalue-zero branch to revert in a selector function counts.
    for (const llvm::BasicBlock &BB : F) {
      const auto *Br = llvm::dyn_cast<llvm::BranchInst>(BB.getTerminator());
      if (Br == nullptr || !Br->isConditional()) {
        continue;
      }
      if (!isCallValueZeroBoolExpr(Br->getCondition())) {
        continue;
      }
      for (unsigned I = 0; I < 2; ++I) {
        if (blockReachesEvmRevert(Br->getSuccessor(I), 4)) {
          return true;
        }
      }
    }
    return false;
  }

  auto CollectReachable =
      [&](const llvm::BasicBlock *Start, const llvm::BasicBlock *GuardBlock,
          const llvm::BasicBlock *AllowedGuardSuccessor) {
        std::set<const llvm::BasicBlock *> Reached;
        std::vector<const llvm::BasicBlock *> Work;
        if (Start != nullptr) {
          Work.push_back(Start);
        }
        while (!Work.empty()) {
          const llvm::BasicBlock *BB = Work.back();
          Work.pop_back();
          if (BB == nullptr || !Reached.insert(BB).second) {
            continue;
          }
          if (GuardBlock != nullptr && BB == GuardBlock) {
            if (AllowedGuardSuccessor != nullptr) {
              Work.push_back(AllowedGuardSuccessor);
            }
            continue;
          }
          for (const llvm::BasicBlock *Succ : llvm::successors(BB)) {
            Work.push_back(Succ);
          }
        }
        return Reached;
      };

  std::set<const llvm::BasicBlock *> BeforeSelector;
  {
    std::vector<const llvm::BasicBlock *> Work{Entry};
    while (!Work.empty()) {
      const llvm::BasicBlock *BB = Work.back();
      Work.pop_back();
      if (BB == nullptr || !BeforeSelector.insert(BB).second) {
        continue;
      }
      if (SelectorBlocks.count(BB) != 0) {
        continue;
      }
      for (const llvm::BasicBlock *Succ : llvm::successors(BB)) {
        Work.push_back(Succ);
      }
    }
  }

  for (const llvm::BasicBlock *BB : BeforeSelector) {
    if (SelectorBlocks.count(BB) != 0) {
      continue;
    }
    const auto *Br = llvm::dyn_cast<llvm::BranchInst>(BB->getTerminator());
    if (Br == nullptr || !Br->isConditional()) {
      continue;
    }
    if (!isCallValueZeroBoolExpr(Br->getCondition())) {
      continue;
    }
    for (unsigned Side = 0; Side < 2; ++Side) {
      const llvm::BasicBlock *Success = Br->getSuccessor(Side);
      const llvm::BasicBlock *Fail = Br->getSuccessor(1 - Side);
      if (!blockReachesEvmRevert(Fail, 2)) {
        continue;
      }
      std::set<const llvm::BasicBlock *> FailReach =
          CollectReachable(Fail, nullptr, nullptr);
      bool FailReachesSelector = false;
      for (const llvm::BasicBlock *Sel : SelectorBlocks) {
        if (FailReach.count(Sel) != 0) {
          FailReachesSelector = true;
          break;
        }
      }
      if (FailReachesSelector) {
        continue;
      }
      std::set<const llvm::BasicBlock *> WithoutGuard =
          CollectReachable(Entry, BB, nullptr);
      bool SelectorBeforeGuard = false;
      for (const llvm::BasicBlock *Sel : SelectorBlocks) {
        if (WithoutGuard.count(Sel) != 0) {
          SelectorBeforeGuard = true;
          break;
        }
      }
      if (SelectorBeforeGuard) {
        continue;
      }
      std::set<const llvm::BasicBlock *> ThroughSuccess =
          CollectReachable(Entry, BB, Success);
      bool AllSelectorsReached = true;
      for (const llvm::BasicBlock *Sel : SelectorBlocks) {
        if (ThroughSuccess.count(Sel) == 0) {
          AllSelectorsReached = false;
          break;
        }
      }
      if (AllSelectorsReached) {
        return true;
      }
    }
  }
  return false;
}

bool dispatcherHasGlobalNonpayableGuard(const llvm::Module &M) {
  for (const llvm::Function &F : M) {
    if (F.isDeclaration()) {
      continue;
    }
    if (!(F.getName().starts_with("public_") &&
          F.getName().contains("function_selector"))) {
      continue;
    }
    if (hasTruthyFunctionMetadata(F, "notdec.solidity.nonpayable")) {
      return true;
    }
    if (dispatcherFunctionHasGlobalGuard(F)) {
      return true;
    }
  }
  return false;
}

bool functionDirectlyConsumesCallValue(const llvm::Function &F) {
  for (const llvm::BasicBlock &BB : F) {
    for (const llvm::Instruction &I : BB) {
      if (isCallValueCallee(&I)) {
        return true;
      }
    }
  }
  return false;
}

bool functionIsPayable(const llvm::Function &F, bool HasSiblingNonpayable) {
  if (hasTruthyFunctionMetadata(F, "notdec.solidity.nonpayable")) {
    return false;
  }
  const llvm::Module *M = F.getParent();
  if (M != nullptr && dispatcherHasGlobalNonpayableGuard(*M)) {
    return false;
  }
  if (functionHasUnmatchedCallvalueGuard(F)) {
    return false;
  }
  return functionDirectlyConsumesCallValue(F) || HasSiblingNonpayable;
}

bool hasMeaningfulSelectorBody(const llvm::Function &F) {
  for (const llvm::BasicBlock &BB : F) {
    for (const llvm::Instruction &I : BB) {
      if (llvm::isa<llvm::ReturnInst>(I) || isDemoteSSAAllocaPoint(I) ||
          isFreeMemoryPointerInit(I)) {
        continue;
      }
      if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I)) {
        const llvm::Function *Callee = Call->getCalledFunction();
        if (Callee != nullptr &&
            (Callee->getName().starts_with("notdec_solidity_rewrite_") ||
             Callee->getName().starts_with(
                 "notdec_solidity_cfg_rewrite_"))) {
          continue;
        }
      }
      return true;
    }
  }
  return false;
}

struct OutlinedBodyInfo {
  const llvm::Function *F = nullptr;
  const llvm::Function *Dispatcher = nullptr;
  bool IsFallback = false;
  bool IsSharedSelectorBody = false;
  bool ExtraArgsAmbiguous = false;
  std::optional<std::uint64_t> Selector;
  std::vector<const llvm::Value *> ExtraArgs;
};

OutlinedBodyInfo classifyOutlinedBody(const llvm::Module &M,
                                      const llvm::Function &F) {
  OutlinedBodyInfo Info;
  Info.F = &F;
  std::optional<std::string> SourceName =
      getFunctionMetadataString(F, "notdec.solidity.selector_outlined_body");
  const llvm::Function *Dispatcher =
      SourceName.has_value() ? M.getFunction(*SourceName) : nullptr;
  Info.Dispatcher = Dispatcher;

  bool SawCall = false;
  bool SawExtraArgs = false;
  bool AllSingleSelector = true;
  std::optional<std::uint64_t> CommonSelector;
  std::set<std::uint64_t> AllSelectorConstants;
  auto VisitCall = [&](const llvm::CallBase &Call) {
    if (Call.getCalledFunction() != &F) {
      return;
    }
    SawCall = true;
    std::vector<const llvm::Value *> CallExtraArgs;
    if (Call.arg_size() > 4) {
      CallExtraArgs.reserve(Call.arg_size() - 4);
      for (unsigned I = 4; I < Call.arg_size(); ++I) {
        CallExtraArgs.push_back(Call.getArgOperand(I));
      }
    }
    if (!SawExtraArgs) {
      SawExtraArgs = true;
      Info.ExtraArgs = std::move(CallExtraArgs);
    } else if (!Info.ExtraArgsAmbiguous) {
      if (Info.ExtraArgs.size() != CallExtraArgs.size()) {
        Info.ExtraArgsAmbiguous = true;
        Info.ExtraArgs.clear();
      } else {
        for (std::size_t I = 0; I < CallExtraArgs.size(); ++I) {
          if (Info.ExtraArgs[I] != CallExtraArgs[I]) {
            Info.ExtraArgsAmbiguous = true;
            Info.ExtraArgs.clear();
            break;
          }
        }
      }
    }
    std::optional<std::uint64_t> Selector =
        matchSelectorGuardForBlock(Call.getParent());
    if (!Selector.has_value()) {
      AllSingleSelector = false;
    } else if (!CommonSelector.has_value()) {
      CommonSelector = Selector;
    } else if (*CommonSelector != *Selector) {
      AllSingleSelector = false;
    }
    for (const llvm::BasicBlock *Pred : llvm::predecessors(Call.getParent())) {
      EdgeSelectorGuard Edge = matchSelectorGuardEdge(Pred, Call.getParent());
      if (!Edge.IsSelectorBranch) {
        continue;
      }
      for (std::uint64_t Value : Edge.Selectors) {
        AllSelectorConstants.insert(Value);
      }
    }
  };

  if (Dispatcher != nullptr) {
    for (const llvm::BasicBlock &BB : *Dispatcher) {
      for (const llvm::Instruction &I : BB) {
        if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I)) {
          VisitCall(*Call);
        }
      }
    }
  }
  if (!SawCall) {
    for (const llvm::Function &Other : M) {
      if (Other.isDeclaration()) {
        continue;
      }
      for (const llvm::BasicBlock &BB : Other) {
        for (const llvm::Instruction &I : BB) {
          if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I)) {
            VisitCall(*Call);
          }
        }
      }
    }
  }
  if (SawCall && AllSelectorConstants.size() >= 2) {
    Info.IsSharedSelectorBody = true;
    Info.IsFallback = false;
  } else if (SawCall && AllSingleSelector && CommonSelector.has_value()) {
    Info.IsFallback = false;
    Info.Selector = CommonSelector;
  } else {
    Info.IsFallback = true;
  }
  return Info;
}

bool outlinedExtraArgsRenderable(
    const llvm::Function &F,
    const std::vector<const llvm::Value *> &ExtraArgValues,
    const StorageSlotMap *StorageSlots,
    const HelperRenderMap *Helpers = nullptr) {
  constexpr unsigned kRuntimeArgs = 4;
  for (unsigned I = kRuntimeArgs; I < F.arg_size(); ++I) {
    const llvm::Argument *Arg = F.getArg(I);
    if (Arg == nullptr || Arg->use_empty() ||
        !Arg->getType()->isIntegerTy(256)) {
      continue;
    }
    const std::size_t ExtraIndex = I - kRuntimeArgs;
    if (ExtraIndex >= ExtraArgValues.size() ||
        ExtraArgValues[ExtraIndex] == nullptr) {
      return false;
    }
    auto SavedAllocBases = detail::currentContext().AllocBases;
    const unsigned SavedNextAllocBase =
        detail::currentContext().NextAllocBase;
    auto SavedIntrinsicUses = detail::currentContext().IntrinsicUses;
    std::optional<ExprPtr> Rendered = detail::renderOutlinedArgumentValue(
        ExtraArgValues[ExtraIndex], StorageSlots, Helpers);
    detail::currentContext().AllocBases = std::move(SavedAllocBases);
    detail::currentContext().NextAllocBase = SavedNextAllocBase;
    detail::currentContext().IntrinsicUses = std::move(SavedIntrinsicUses);
    if (!Rendered.has_value()) {
      return false;
    }
  }
  return true;
}

std::string uniqueFunctionName(const std::string &Base,
                               std::set<std::string> &UsedNames) {
  std::string Name = Base;
  unsigned Suffix = 1;
  while (UsedNames.count(Name) != 0) {
    Name = Base + "_" + std::to_string(Suffix++);
  }
  UsedNames.insert(Name);
  return Name;
}

std::string selectorFunctionName(std::uint64_t Selector) {
  char Buffer[16];
  std::snprintf(Buffer, sizeof(Buffer), "%08llx",
                static_cast<unsigned long long>(Selector));
  return "public_0x" + std::string(Buffer);
}

} // namespace

SourceUnit Reader::read(const llvm::Module &M,
                        const ::notdec::llvm2c::HTypeResult *HT) {
  SourceUnit Unit;
  Unit.Contracts.push_back(readContract(M, HT));
  return Unit;
}

namespace {

// The assembly prelude for the backend's low-level escapes.  Each intrinsic is
// emitted once per contract, only when a rendered body referenced it, and stays
// plain Solidity: an internal pure function whose body is inline assembly
// (Yul), so the output still compiles with solc.
Function makeIntrinsicFunction(llvm::StringRef Name) {
  Function Fn;
  Fn.Visibility = "internal";
  Fn.StateMutability = "pure";
  Block Body;
  AssemblyStatement Asm;
  if (Name == "__evm_calldataload") {
    Fn.Name = Name.str();
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "offset", "", false});
    Fn.Returns.push_back(Parameter{TypeRef{"uint256"}, "value", "", false});
    Asm.Body = "value := calldataload(offset)";
  } else if (Name == "__evm_calldatasize") {
    Fn.Name = Name.str();
    Fn.Returns.push_back(Parameter{TypeRef{"uint256"}, "value", "", false});
    Asm.Body = "value := calldatasize()";
  } else if (Name == "__evm_mload") {
    Fn.Name = Name.str();
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "offset", "", false});
    Fn.Returns.push_back(Parameter{TypeRef{"uint256"}, "value", "", false});
    Asm.Body = "value := mload(offset)";
  } else if (Name == "__evm_mstore") {
    Fn.Name = Name.str();
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "offset", "", false});
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "value", "", false});
    Asm.Body = "mstore(offset, value)";
  } else if (Name == "__evm_mstore8") {
    Fn.Name = Name.str();
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "offset", "", false});
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "value", "", false});
    Asm.Body = "mstore8(offset, value)";
  } else if (Name == "__evm_returndatacopy") {
    Fn.Name = Name.str();
    Fn.Parameters.push_back(
        Parameter{TypeRef{"uint256"}, "destOffset", "", false});
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "offset", "", false});
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "size", "", false});
    Asm.Body = "returndatacopy(destOffset, offset, size)";
  } else if (Name == "__evm_codecopy") {
    Fn.Name = Name.str();
    Fn.Parameters.push_back(
        Parameter{TypeRef{"uint256"}, "destOffset", "", false});
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "offset", "", false});
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "size", "", false});
    Asm.Body = "codecopy(destOffset, offset, size)";
  } else if (Name == "__evm_calldatacopy") {
    Fn.Name = Name.str();
    Fn.Parameters.push_back(
        Parameter{TypeRef{"uint256"}, "destOffset", "", false});
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "offset", "", false});
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "size", "", false});
    Asm.Body = "calldatacopy(destOffset, offset, size)";
  } else if (Name == "__evm_mcopy") {
    Fn.Name = Name.str();
    Fn.Parameters.push_back(
        Parameter{TypeRef{"uint256"}, "destOffset", "", false});
    Fn.Parameters.push_back(
        Parameter{TypeRef{"uint256"}, "srcOffset", "", false});
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "size", "", false});
    // solcv8.25 defaults to a Cancun-compatible EVM version where Yul mcopy is
    // available (verified against solcv8.25 --bin; shanghai rejects it).
    Asm.Body = "mcopy(destOffset, srcOffset, size)";
  } else if (Name == "__evm_mslice") {
    Fn.Name = Name.str();
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "ptr", "", false});
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "len", "", false});
    Fn.Returns.push_back(
        Parameter{TypeRef{"bytes"}, "out", "memory", false});
    // Copy [ptr, ptr+len) into a freshly allocated bytes buffer.  The source
    // range may alias scratch memory or the free memory pointer word at 0x40,
    // so allocate the destination away from 0x40..0x5f, finish the whole copy
    // and tail mask first, and only then advance mstore(0x40, nextFree).  All
    // size/end additions are overflow-checked; len == 0 still allocates a
    // valid empty buffer with a zero length word.  The tail mask keeps only
    // the first `len % 32` bytes of the final word (big-endian ABI bytes).
    Asm.Body =
        "switch iszero(len) "
        "case 1 { "
        "out := mload(0x40) "
        "if lt(out, 0x80) { out := 0x80 } "
        "if gt(out, sub(not(0), 63)) { revert(0, 0) } "
        "out := and(add(out, 31), not(31)) "
        "mstore(out, 0) "
        "mstore(0x40, add(out, 32)) "
        "} "
        "default { "
        "let rawEnd := add(ptr, len) "
        "if or(lt(rawEnd, ptr), gt(rawEnd, sub(not(0), 31))) { revert(0, 0) } "
        "let end := and(add(rawEnd, 31), not(31)) "
        "let cur := mload(0x40) "
        "if gt(cur, sub(not(0), 31)) { revert(0, 0) } "
        "out := and(add(cur, 31), not(31)) "
        "if lt(out, end) { out := end } "
        "if lt(out, 0x80) { out := 0x80 } "
        "if gt(len, sub(not(0), 31)) { revert(0, 0) } "
        "let size := and(add(len, 31), not(31)) "
        "let dst := add(out, 32) "
        "let nextFree := add(dst, size) "
        "if or(lt(dst, out), lt(nextFree, dst)) { revert(0, 0) } "
        "mstore(out, len) "
        "for { let i := 0 } lt(i, len) { i := add(i, 32) } "
        "{ mstore(add(dst, i), mload(add(ptr, i))) } "
        "let rem := and(len, 31) "
        "if rem { let last := add(dst, and(len, not(31))) "
        "mstore(last, and(mload(last), "
        "not(sub(shl(mul(8, sub(32, rem)), 1), 1)))) } "
        "mstore(0x40, nextFree) "
        "}";
  } else if (Name == "__evm_msize") {
    Fn.Name = Name.str();
    Fn.Returns.push_back(Parameter{TypeRef{"uint256"}, "value", "", false});
    Asm.Body = "value := msize()";
  } else if (Name == "__evm_sha3") {
    Fn.Name = Name.str();
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "offset", "", false});
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "size", "", false});
    Fn.Returns.push_back(Parameter{TypeRef{"uint256"}, "value", "", false});
    Asm.Body = "value := keccak256(offset, size)";
  } else if (Name == "__evm_call") {
    Fn.Name = Name.str();
    // A call interacts with another account: the escape keeps the default
    // (non-payable) mutability instead of the pure set above.
    Fn.StateMutability.clear();
    // The parameter names must not collide with Yul builtins: "gas" would
    // resolve to the gas() builtin inside the assembly body.
    for (const char *Param :
         {"gasLimit", "addr", "value", "inOffset", "inSize", "outOffset",
          "outSize"}) {
      Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, Param, "", false});
    }
    Fn.Returns.push_back(Parameter{TypeRef{"uint256"}, "ok", "", false});
    Asm.Body = "ok := call(gasLimit, addr, value, inOffset, inSize, outOffset, "
               "outSize)";
  } else if (Name == "__evm_callcode" || Name == "__evm_delegatecall" ||
             Name == "__evm_staticcall") {
    Fn.Name = Name.str();
    Fn.StateMutability.clear();
    for (const char *Param :
         {"gasLimit", "addr", "inOffset", "inSize", "outOffset", "outSize"}) {
      Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, Param, "", false});
    }
    Fn.Returns.push_back(Parameter{TypeRef{"uint256"}, "ok", "", false});
    llvm::StringRef Builtin =
        Name == "__evm_callcode"
            ? "callcode"
            : (Name == "__evm_delegatecall" ? "delegatecall" : "staticcall");
    Asm.Body = "ok := " + Builtin.str() +
               "(gasLimit, addr, inOffset, inSize, outOffset, outSize)";
  } else if (Name == "__evm_returndatasize" || Name == "__evm_codesize") {
    Fn.Name = Name.str();
    // Reading the environment cannot be pure; the callers are non-payable.
    Fn.StateMutability = "view";
    Fn.Returns.push_back(Parameter{TypeRef{"uint256"}, "value", "", false});
    Asm.Body = Name == "__evm_returndatasize" ? "value := returndatasize()"
                                             : "value := codesize()";
  } else if (Name == "__evm_extcodesize" || Name == "__evm_extcodehash" ||
             Name == "__evm_tload" || Name == "__evm_blockhash") {
    Fn.Name = Name.str();
    Fn.StateMutability = "view";
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "arg0", "", false});
    Fn.Returns.push_back(Parameter{TypeRef{"uint256"}, "value", "", false});
    llvm::StringRef Builtin = Name == "__evm_extcodesize"
                                  ? "extcodesize"
                                  : (Name == "__evm_extcodehash"
                                         ? "extcodehash"
                                         : (Name == "__evm_tload" ? "tload"
                                                                  : "blockhash"));
    Asm.Body = "value := " + Builtin.str() + "(arg0)";
  } else if (Name == "__evm_byte") {
    Fn.Name = Name.str();
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "arg0", "", false});
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "arg1", "", false});
    Fn.Returns.push_back(Parameter{TypeRef{"uint256"}, "value", "", false});
    Asm.Body = "value := byte(arg0, arg1)";
  } else if (Name == "__evm_div" || Name == "__evm_mod") {
    Fn.Name = Name.str();
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "arg0", "", false});
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "arg1", "", false});
    Fn.Returns.push_back(Parameter{TypeRef{"uint256"}, "value", "", false});
    Asm.Body = std::string("value := ") +
               (Name == "__evm_div" ? "div" : "mod") + "(arg0, arg1)";
  } else if (Name == "__evm_sdiv" || Name == "__evm_smod") {
    Fn.Name = Name.str();
    Fn.Parameters.push_back(Parameter{TypeRef{"int256"}, "arg0", "", false});
    Fn.Parameters.push_back(Parameter{TypeRef{"int256"}, "arg1", "", false});
    Fn.Returns.push_back(Parameter{TypeRef{"int256"}, "value", "", false});
    Asm.Body = std::string("value := ") +
               (Name == "__evm_sdiv" ? "sdiv" : "smod") + "(arg0, arg1)";
  } else if (Name == "__evm_create") {
    Fn.Name = Name.str();
    // Creating a contract changes the state.
    Fn.StateMutability.clear();
    for (const char *Param : {"arg0", "arg1", "arg2"}) {
      Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, Param, "", false});
    }
    Fn.Returns.push_back(Parameter{TypeRef{"uint256"}, "value", "", false});
    Asm.Body = "value := create(arg0, arg1, arg2)";
  } else if (Name == "__evm_create2") {
    Fn.Name = Name.str();
    // Creating a contract changes the state.
    Fn.StateMutability.clear();
    for (const char *Param : {"arg0", "arg1", "arg2", "arg3"}) {
      Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, Param, "", false});
    }
    Fn.Returns.push_back(Parameter{TypeRef{"uint256"}, "value", "", false});
    Asm.Body = "value := create2(arg0, arg1, arg2, arg3)";
  } else if (Name == "__evm_tstore") {
    Fn.Name = Name.str();
    Fn.StateMutability.clear();
    for (const char *Param : {"arg0", "arg1"}) {
      Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, Param, "", false});
    }
    Asm.Body = "tstore(arg0, arg1)";
  } else if (Name == "__evm_alloc_base") {
    Fn.Name = Name.str();
    // Distinct symbolic bases per allocation, far above any real memory offset
    // the recovered program uses.
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "index", "", false});
    Fn.Returns.push_back(Parameter{TypeRef{"uint256"}, "value", "", false});
    Asm.Body = "value := shl(128, add(index, 1))";
  } else if (Name == "__evm_alloc") {
    Fn.Name = Name.str();
    // Real EVM linear-memory allocator: reserve the exact requested size from
    // slot 0x40.  MemoryBufferAnalysis already wrote the exact NewPtr - Base
    // increment back to 0x40, so do not round up again here.
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "size", "", false});
    Fn.Returns.push_back(Parameter{TypeRef{"uint256"}, "ptr", "", false});
    Asm.Body = "ptr := mload(0x40) mstore(0x40, add(ptr, size))";
  } else if (Name == "__evm_finalize_alloc") {
    Fn.Name = Name.str();
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "base", "", false});
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "size", "", false});
    Asm.Body = "let next := add(base, size) "
               "if gt(next, mload(0x40)) { mstore(0x40, next) }";
  } else if (Name == "__evm_sstore") {
    Fn.Name = Name.str();
    // A storage write changes the state, so this escape keeps the default
    // (non-payable) mutability instead of the pure set above.
    Fn.StateMutability.clear();
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "slot", "", false});
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "value", "", false});
    Asm.Body = "sstore(slot, value)";
  } else if (Name == "__evm_callvalue") {
    Fn.Name = Name.str();
    // Reading the call value is an environment read: solc rejects both
    // msg.value and callvalue() in a pure function, and msg.value is only
    // legal in a payable one, which the generated entries are not.
    Fn.StateMutability = "view";
    Fn.Returns.push_back(Parameter{TypeRef{"uint256"}, "value", "", false});
    Asm.Body = "value := callvalue()";
  } else if (Name == "__evm_sload") {
    Fn.Name = Name.str();
    // Unlike the other escapes this one reads the state, so the helper cannot
    // be declared pure.
    Fn.StateMutability = "view";
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "slot", "", false});
    Fn.Returns.push_back(Parameter{TypeRef{"uint256"}, "value", "", false});
    Asm.Body = "value := sload(slot)";
  } else if (Name == "__evm_sload_bytes") {
    Fn.Name = Name.str();
    // Storage bytes/string getter: reads the length/data words from one slot.
    Fn.StateMutability = "view";
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "slot", "", false});
    Fn.Returns.push_back(Parameter{TypeRef{"bytes"}, "out", "memory", false});
    Asm.Body =
        "let raw := sload(slot) "
        "let isLong := and(raw, 1) "
        "let len := shr(1, raw) "
        "if iszero(isLong) { len := and(len, 0x7f) } "
        "if eq(isLong, lt(len, 32)) { "
        "mstore(0, shl(224, 0x4e487b71)) "
        "mstore(4, 0x22) "
        "revert(0, 0x24) "
        "} "
        "if gt(len, 0xffffffffffffffff) { "
        "mstore(0, shl(224, 0x4e487b71)) "
        "mstore(4, 0x41) "
        "revert(0, 0x24) "
        "} "
        "out := mload(0x40) "
        "if lt(out, 0x80) { out := 0x80 } "
        "let padded := and(add(len, 31), not(31)) "
        "let end := add(add(out, 32), padded) "
        "if or(gt(end, 0xffffffffffffffff), lt(end, out)) { "
        "mstore(0, shl(224, 0x4e487b71)) "
        "mstore(4, 0x41) "
        "revert(0, 0x24) "
        "} "
        "mstore(0x40, end) "
        "mstore(out, len) "
        "if iszero(isLong) { "
        "if len { mstore(add(out, 32), and(raw, not(0xff))) } "
        "} "
        "if isLong { "
        "mstore(0, slot) "
        "let dataSlot := keccak256(0, 32) "
        "for { let i := 0 } lt(i, len) { i := add(i, 32) } { "
        "mstore(add(add(out, 32), i), sload(add(dataSlot, shr(5, i)))) "
        "} "
        "}";
  } else if (Name == "__evm_sload_string") {
    Fn.Name = Name.str();
    Fn.StateMutability = "view";
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "slot", "", false});
    Fn.Returns.push_back(Parameter{TypeRef{"string"}, "out", "memory", false});
    ExprPtr BytesCall = detail::makeExpr(CallExpr{
        detail::makeExpr(IdentifierExpr{"__evm_sload_bytes"}),
        {detail::makeExpr(IdentifierExpr{"slot"})},
        {}});
    ExprPtr StringCast = detail::makeExpr(CallExpr{
        detail::makeExpr(TypeNameExpr{TypeRef{"string"}}),
        {std::move(BytesCall)},
        {}});
    Body.Statements.push_back(Statement{ReturnStatement{std::move(StringCast)}});
  } else if (Name == "__evm_return") {
    Fn.Name = Name.str();
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "offset", "", false});
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "length", "", false});
    Asm.Body = "return(offset, length)";
  } else if (Name == "__evm_decode_bytes") {
    Fn.Name = Name.str();
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "buf", "", false});
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "len", "", false});
    Fn.Returns.push_back(Parameter{TypeRef{"bytes"}, "out", "memory", false});
    // Decode a single dynamic ABI return payload (offset=32, length, data)
    // into a Solidity bytes memory value.  If the buffer does not have the
    // exact single-dynamic layout, return the original bytes unchanged.
    //
    // Solidity's own ABI encoder often writes the return buffer directly at
    // mload(0x40) without advancing slot 0x40.  Before allocating `out` (and
    // before the caller's `return out;` re-encodes it) advance slot 0x40 past
    // the whole original buffer so the encoder cannot overwrite it.
    Asm.Body =
        "if or(lt(len, 64), iszero(eq(mload(buf), 32))) { return(buf, len) } "
        "let n := mload(add(buf, 32)) "
        "if or(gt(n, sub(len, 64)), gt(n, sub(not(0), 31))) { return(buf, len) } "
        "let padded := and(add(n, 31), not(31)) "
        "if gt(sub(len, 64), padded) { return(buf, len) } "
        "let rawEnd := add(buf, len) "
        "if lt(rawEnd, buf) { return(buf, len) } "
        "let end := and(add(rawEnd, 31), not(31)) "
        "if lt(end, rawEnd) { return(buf, len) } "
        "if lt(mload(0x40), end) { mstore(0x40, end) } "
        "out := mload(0x40) "
        "mstore(0x40, add(add(out, 32), padded)) "
        "mstore(out, n) "
        "let src := add(buf, 64) "
        "let dst := add(out, 32) "
        "for { let i := 0 } lt(i, n) { i := add(i, 32) } "
        "{ mstore(add(dst, i), mload(add(src, i))) } "
        "let rem := and(n, 31) "
        "if rem { "
        "let last := add(dst, and(n, not(31))) "
        "let mask := not(sub(shl(mul(8, sub(32, rem)), 1), 1)) "
        "mstore(last, and(mload(last), mask)) "
        "}";
  } else if (Name == "__evm_decode_string") {
    Fn.Name = Name.str();
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "buf", "", false});
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "len", "", false});
    Fn.Returns.push_back(Parameter{TypeRef{"string"}, "out", "memory", false});
    ExprPtr DecodeCall = detail::makeExpr(CallExpr{
        detail::makeExpr(IdentifierExpr{"__evm_decode_bytes"}),
        {detail::makeExpr(IdentifierExpr{"buf"}),
         detail::makeExpr(IdentifierExpr{"len"})},
        {}});
    ExprPtr StringCast = detail::makeExpr(CallExpr{
        detail::makeExpr(TypeNameExpr{TypeRef{"string"}}),
        {std::move(DecodeCall)},
        {}});
    Body.Statements.push_back(Statement{ReturnStatement{std::move(StringCast)}});
  } else if (Name == "__evm_revert") {
    Fn.Name = Name.str();
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "offset", "", false});
    Fn.Parameters.push_back(Parameter{TypeRef{"uint256"}, "length", "", false});
    Asm.Body = "revert(offset, length)";
  } else {
    return Fn;
  }
  if (Body.Statements.empty()) {
    Body.Statements.push_back(Statement{Asm});
  }
  Fn.Body = std::move(Body);
  return Fn;
}

} // namespace

namespace {

// Three-level state-mutability lattice used for the conservative read-only
// analysis: Pure (0) < View (1) < NonPayable (2).  A function whose body
// touches state or the environment is raised to the corresponding level, and
// callers inherit the maximum mutability of the helpers they call.
enum class StateMutabilityLevel {
  Pure = 0,
  View = 1,
  NonPayable = 2,
};

StateMutabilityLevel maxStateMutability(StateMutabilityLevel LHS,
                                        StateMutabilityLevel RHS) {
  return static_cast<int>(LHS) >= static_cast<int>(RHS) ? LHS : RHS;
}

StateMutabilityLevel mutabilityFromModifier(llvm::StringRef Modifier) {
  if (Modifier == "pure") {
    return StateMutabilityLevel::Pure;
  }
  if (Modifier == "view") {
    return StateMutabilityLevel::View;
  }
  return StateMutabilityLevel::NonPayable;
}

std::string modifierFromStateMutability(StateMutabilityLevel Level) {
  switch (Level) {
  case StateMutabilityLevel::Pure:
    return "pure";
  case StateMutabilityLevel::View:
    return "view";
  case StateMutabilityLevel::NonPayable:
    return "";
  }
  return "";
}

bool blockHasRecoverRemainingTodo(const Block &Body);

bool statementHasRecoverRemainingTodo(const Statement &Stmt) {
  return std::visit(
      [](const auto &Node) -> bool {
        using T = std::decay_t<decltype(Node)>;
        if constexpr (std::is_same_v<T, CommentStatement>) {
          return Node.Text.find("TODO: recover remaining body") !=
                 std::string::npos;
        } else if constexpr (std::is_same_v<T, IfStatement>) {
          return (Node.Then != nullptr &&
                  blockHasRecoverRemainingTodo(*Node.Then)) ||
                 (Node.Else != nullptr &&
                  blockHasRecoverRemainingTodo(*Node.Else));
        } else if constexpr (std::is_same_v<T, ForStatement>) {
          return (Node.Init != nullptr &&
                  statementHasRecoverRemainingTodo(*Node.Init)) ||
                 (Node.Body != nullptr &&
                  statementHasRecoverRemainingTodo(*Node.Body));
        } else if constexpr (std::is_same_v<T, WhileStatement>) {
          return Node.Body != nullptr &&
                 blockHasRecoverRemainingTodo(*Node.Body);
        } else if constexpr (std::is_same_v<T, DoWhileStatement>) {
          return Node.Body != nullptr &&
                 statementHasRecoverRemainingTodo(*Node.Body);
        } else if constexpr (std::is_same_v<T, TryStatement>) {
          if (Node.Body != nullptr &&
              blockHasRecoverRemainingTodo(*Node.Body)) {
            return true;
          }
          for (const TryCatchClause &Clause : Node.Catches) {
            if (Clause.Body != nullptr &&
                blockHasRecoverRemainingTodo(*Clause.Body)) {
              return true;
            }
          }
          return false;
        } else if constexpr (std::is_same_v<T, UncheckedBlockStatement> ||
                             std::is_same_v<T, BlockStatement>) {
          return Node.Body != nullptr &&
                 blockHasRecoverRemainingTodo(*Node.Body);
        }
        return false;
      },
      Stmt.Node);
}

bool blockHasRecoverRemainingTodo(const Block &Body) {
  for (const Statement &Stmt : Body.Statements) {
    if (statementHasRecoverRemainingTodo(Stmt)) {
      return true;
    }
  }
  return false;
}

bool isKnownPureBuiltinName(llvm::StringRef Name) {
  return Name == "require" || Name == "revert" || Name == "assert" ||
         Name == "keccak256" || Name == "sha256" || Name == "ripemd160" ||
         Name == "ecrecover" || Name == "addmod" || Name == "mulmod";
}

bool isSolidityTypeCastName(llvm::StringRef Name) {
  if (Name == "address" || Name == "payable" || Name == "bool" ||
      Name == "string" || Name == "bytes" || Name == "byte") {
    return true;
  }
  llvm::StringRef Suffix;
  if (Name.starts_with("uint")) {
    Suffix = Name.drop_front(4);
  } else if (Name.starts_with("int")) {
    Suffix = Name.drop_front(3);
  } else if (Name.starts_with("bytes")) {
    Suffix = Name.drop_front(5);
  } else {
    return false;
  }
  if (Suffix.empty()) {
    return true;
  }
  return std::all_of(Suffix.begin(), Suffix.end(),
                     [](char C) { return C >= '0' && C <= '9'; });
}

bool isMemoryAllocationNewType(const TypeRef &Type) {
  std::string Name = Type.Name;
  if (Name.empty() && Type.Syntax != nullptr) {
    if (const auto *Elementary =
            std::get_if<ElementaryTypeName>(&Type.Syntax->Node)) {
      Name = Elementary->Name;
    } else if (std::holds_alternative<ArrayTypeName>(Type.Syntax->Node)) {
      return true;
    }
  }
  if (Name == "bytes" || Name == "string" ||
      llvm::StringRef(Name).starts_with("bytes")) {
    return true;
  }
  return Name.find('[') != std::string::npos;
}

struct FunctionMutabilityWalker {
  const std::map<std::string, std::vector<std::size_t>> &FunctionsByName;
  const std::set<std::string> &StorageNames;
  std::set<std::string> LocalNames;
  std::set<std::string> &Callees;
  StateMutabilityLevel Level = StateMutabilityLevel::Pure;

  FunctionMutabilityWalker(
      const std::map<std::string, std::vector<std::size_t>> &FunctionsByName_,
      const std::set<std::string> &StorageNames_, const Function &Fn,
      std::set<std::string> &Callees_)
      : FunctionsByName(FunctionsByName_), StorageNames(StorageNames_),
        Callees(Callees_) {
    for (const Parameter &Param : Fn.Parameters) {
      if (!Param.Name.empty()) {
        LocalNames.insert(Param.Name);
      }
    }
    for (const Parameter &Param : Fn.Returns) {
      if (!Param.Name.empty()) {
        LocalNames.insert(Param.Name);
      }
    }
  }

  void raise(StateMutabilityLevel NewLevel) {
    Level = maxStateMutability(Level, NewLevel);
  }

  bool isStorageIdentifier(const std::string &Name) const {
    return StorageNames.count(Name) != 0 && LocalNames.count(Name) == 0;
  }

  bool isStorageRooted(const Expression &Expr) const {
    if (const auto *Identifier = std::get_if<IdentifierExpr>(&Expr.Node)) {
      return isStorageIdentifier(Identifier->Name);
    }
    if (const auto *Index = std::get_if<IndexAccessExpr>(&Expr.Node)) {
      return Index->Base != nullptr && isStorageRooted(*Index->Base);
    }
    if (const auto *Range = std::get_if<IndexRangeAccessExpr>(&Expr.Node)) {
      return Range->Base != nullptr && isStorageRooted(*Range->Base);
    }
    if (const auto *Member = std::get_if<MemberAccessExpr>(&Expr.Node)) {
      return Member->Base != nullptr && isStorageRooted(*Member->Base);
    }
    if (const auto *Tuple = std::get_if<TupleExpr>(&Expr.Node)) {
      for (const ExprPtr &Element : Tuple->Elements) {
        if (Element != nullptr && isStorageRooted(*Element)) {
          return true;
        }
      }
    }
    return false;
  }

  void visitBlock(const Block &Body) {
    std::set<std::string> SavedLocals = LocalNames;
    for (const Statement &Stmt : Body.Statements) {
      visitStatement(Stmt);
    }
    LocalNames = std::move(SavedLocals);
  }

  void visitExprPtr(const ExprPtr &Expr) {
    if (Expr != nullptr) {
      visitExpr(*Expr);
    }
  }

  void visitExpr(const Expression &Expr) {
    std::visit(
        [this](const auto &Node) {
          using T = std::decay_t<decltype(Node)>;
          if constexpr (std::is_same_v<T, IdentifierExpr>) {
            if (Node.Name == "this" || isStorageIdentifier(Node.Name)) {
              raise(StateMutabilityLevel::View);
            }
          } else if constexpr (std::is_same_v<T, TypeNameExpr> ||
                               std::is_same_v<T, LiteralExpr> ||
                               std::is_same_v<T, MetaTypeExpr>) {
            // Pure expression.
          } else if constexpr (std::is_same_v<T, UnresolvedValueExpr> ||
                               std::is_same_v<T, TodoConditionExpr>) {
            // Such functions are filtered out before analysis; keep the
            // conservative fallback so a recovery gap is never mislabelled
            // view/pure.
            raise(StateMutabilityLevel::NonPayable);
          } else if constexpr (std::is_same_v<T, MemberAccessExpr>) {
            visitMemberAccessExpr(Node);
          } else if constexpr (std::is_same_v<T, IndexAccessExpr>) {
            visitExprPtr(Node.Base);
            visitExprPtr(Node.Index);
          } else if constexpr (std::is_same_v<T, IndexRangeAccessExpr>) {
            visitExprPtr(Node.Base);
            visitExprPtr(Node.Start);
            visitExprPtr(Node.End);
          } else if constexpr (std::is_same_v<T, FunctionCallOptionsExpr>) {
            for (const NamedArgument &Option : Node.Options) {
              raise(StateMutabilityLevel::NonPayable);
              visitExprPtr(Option.Value);
            }
            visitExprPtr(Node.Callee);
          } else if constexpr (std::is_same_v<T, UnaryExpr>) {
            if ((Node.Operator == "++" || Node.Operator == "--" ||
                 Node.Operator == "delete") &&
                Node.Operand != nullptr && isStorageRooted(*Node.Operand)) {
              raise(StateMutabilityLevel::NonPayable);
            }
            visitExprPtr(Node.Operand);
          } else if constexpr (std::is_same_v<T, BinaryExpr>) {
            visitExprPtr(Node.Left);
            visitExprPtr(Node.Right);
          } else if constexpr (std::is_same_v<T, ConditionalExpr>) {
            visitExprPtr(Node.Condition);
            visitExprPtr(Node.TrueValue);
            visitExprPtr(Node.FalseValue);
          } else if constexpr (std::is_same_v<T, AssignmentExpr>) {
            if (Node.Left != nullptr && isStorageRooted(*Node.Left)) {
              raise(StateMutabilityLevel::NonPayable);
            }
            visitExprPtr(Node.Left);
            visitExprPtr(Node.Right);
          } else if constexpr (std::is_same_v<T, CallExpr>) {
            visitCallExpr(Node);
          } else if constexpr (std::is_same_v<T, NewExpr>) {
            if (!isMemoryAllocationNewType(Node.Type)) {
              raise(StateMutabilityLevel::NonPayable);
            }
          } else if constexpr (std::is_same_v<T, TupleExpr> ||
                               std::is_same_v<T, InlineArrayExpr>) {
            for (const ExprPtr &Element : Node.Elements) {
              visitExprPtr(Element);
            }
          }
        },
        Expr.Node);
  }

  void visitMemberAccessExpr(const MemberAccessExpr &Node) {
    const std::string &Member = Node.Member;
    std::string BaseName;
    if (Node.Base != nullptr) {
      if (const auto *Identifier =
              std::get_if<IdentifierExpr>(&Node.Base->Node)) {
        BaseName = Identifier->Name;
      }
    }
    if (BaseName == "msg") {
      if (Member == "value") {
        // solc 0.8 forbids reading msg.value from view/pure.
        raise(StateMutabilityLevel::NonPayable);
      } else if (Member == "sender") {
        raise(StateMutabilityLevel::View);
      } else if (Member == "data" || Member == "sig") {
        // Verified with solcv8.25: msg.data / msg.sig compile as pure.
      } else {
        raise(StateMutabilityLevel::View);
      }
    } else if (BaseName == "tx" || BaseName == "block") {
      raise(StateMutabilityLevel::View);
    } else if (BaseName == "abi") {
      // abi.encode* / abi.decode are pure.
    } else if ((BaseName == "bytes" || BaseName == "string") &&
               Member == "concat") {
      // Pure.
    } else if (Member == "balance" || Member == "code" ||
               Member == "codehash") {
      raise(StateMutabilityLevel::View);
    } else if (Member == "call" || Member == "callcode" ||
               Member == "delegatecall" || Member == "send" ||
               Member == "transfer") {
      raise(StateMutabilityLevel::NonPayable);
    } else if (Member == "staticcall") {
      raise(StateMutabilityLevel::View);
    } else if (Member == "push" || Member == "pop") {
      raise(StateMutabilityLevel::NonPayable);
    }
    visitExprPtr(Node.Base);
  }

  void visitCallExpr(const CallExpr &Node) {
    const Expression *Callee = Node.Callee.get();
    while (Callee != nullptr) {
      const auto *Options = std::get_if<FunctionCallOptionsExpr>(&Callee->Node);
      if (Options == nullptr) {
        break;
      }
      for (const NamedArgument &Option : Options->Options) {
        raise(StateMutabilityLevel::NonPayable);
        visitExprPtr(Option.Value);
      }
      Callee = Options->Callee.get();
    }
    if (Callee != nullptr) {
      if (const auto *Identifier =
              std::get_if<IdentifierExpr>(&Callee->Node)) {
        const std::string &Name = Identifier->Name;
        if (FunctionsByName.count(Name) != 0) {
          Callees.insert(Name);
        } else if (Name == "selfdestruct") {
          raise(StateMutabilityLevel::NonPayable);
        } else if (isKnownPureBuiltinName(Name)) {
          // Pure builtin.
        } else if (Name == "gasleft" || Name == "blockhash" ||
                   Name == "blobhash") {
          raise(StateMutabilityLevel::View);
        } else if (isSolidityTypeCastName(Name)) {
          // Type conversion is pure.
        } else {
          // Unknown direct call target: conservatively non-payable.
          raise(StateMutabilityLevel::NonPayable);
        }
      } else if (const auto *Member =
                     std::get_if<MemberAccessExpr>(&Callee->Node)) {
        visitMemberCall(*Member);
      } else {
        visitExpr(*Callee);
        raise(StateMutabilityLevel::NonPayable);
      }
    }
    for (const ExprPtr &Arg : Node.Arguments) {
      visitExprPtr(Arg);
    }
    for (const NamedArgument &Arg : Node.NamedArguments) {
      visitExprPtr(Arg.Value);
    }
  }

  void visitMemberCall(const MemberAccessExpr &Member) {
    std::string BaseName;
    if (Member.Base != nullptr) {
      if (const auto *Identifier =
              std::get_if<IdentifierExpr>(&Member.Base->Node)) {
        BaseName = Identifier->Name;
      }
    }
    const std::string &Name = Member.Member;
    if (Name == "call" || Name == "callcode" || Name == "delegatecall" ||
        Name == "send" || Name == "transfer") {
      raise(StateMutabilityLevel::NonPayable);
    } else if (Name == "staticcall") {
      raise(StateMutabilityLevel::View);
    } else if (Name == "push" || Name == "pop") {
      raise(StateMutabilityLevel::NonPayable);
    } else if (BaseName == "abi") {
      // abi.encode* / abi.decode are pure.
    } else if ((BaseName == "bytes" || BaseName == "string") &&
               Name == "concat") {
      // Pure.
    } else {
      // Unknown member call (e.g. an external contract call): be
      // conservative.
      raise(StateMutabilityLevel::NonPayable);
    }
    visitExprPtr(Member.Base);
  }

  void visitStatement(const Statement &Stmt) {
    std::visit(
        [this](const auto &Node) {
          using T = std::decay_t<decltype(Node)>;
          if constexpr (std::is_same_v<T, CommentStatement> ||
                        std::is_same_v<T, BreakStatement> ||
                        std::is_same_v<T, ContinueStatement>) {
            // No state effect.
          } else if constexpr (std::is_same_v<T, AssemblyStatement>) {
            // Only __evm_* intrinsic bodies contain assembly and those are
            // never rewritten; any user assembly is conservatively
            // non-payable.
            raise(StateMutabilityLevel::NonPayable);
          } else if constexpr (std::is_same_v<T, EmitStatement>) {
            raise(StateMutabilityLevel::NonPayable);
            visitExprPtr(Node.Event);
            for (const ExprPtr &Arg : Node.Arguments) {
              visitExprPtr(Arg);
            }
          } else if constexpr (std::is_same_v<T, TryStatement>) {
            raise(StateMutabilityLevel::NonPayable);
            std::set<std::string> SavedLocals = LocalNames;
            for (const Parameter &Param : Node.Returns) {
              if (!Param.Name.empty()) {
                LocalNames.insert(Param.Name);
              }
            }
            visitExprPtr(Node.ExternalCall);
            if (Node.Body != nullptr) {
              visitBlock(*Node.Body);
            }
            for (const TryCatchClause &Clause : Node.Catches) {
              std::set<std::string> ClauseLocals = LocalNames;
              for (const Parameter &Param : Clause.Parameters) {
                if (!Param.Name.empty()) {
                  LocalNames.insert(Param.Name);
                }
              }
              if (Clause.Body != nullptr) {
                visitBlock(*Clause.Body);
              }
              LocalNames = std::move(ClauseLocals);
            }
            LocalNames = std::move(SavedLocals);
          } else if constexpr (std::is_same_v<T, ReturnStatement> ||
                               std::is_same_v<T, ExpressionStatement>) {
            visitExprPtr(Node.Value);
          } else if constexpr (std::is_same_v<T,
                                               VariableDeclarationStatement>) {
            visitExprPtr(Node.InitialValue);
            for (const std::optional<VariableDeclaration> &Var :
                 Node.Variables) {
              if (Var.has_value() && !Var->Name.empty()) {
                LocalNames.insert(Var->Name);
              }
            }
          } else if constexpr (std::is_same_v<T, RevertStatement>) {
            visitExprPtr(Node.Error);
            for (const ExprPtr &Arg : Node.Arguments) {
              visitExprPtr(Arg);
            }
          } else if constexpr (std::is_same_v<T, RequireStatement>) {
            visitExprPtr(Node.Condition);
            for (const ExprPtr &Arg : Node.Arguments) {
              visitExprPtr(Arg);
            }
          } else if constexpr (std::is_same_v<T, IfStatement>) {
            visitExprPtr(Node.Condition);
            if (Node.Then != nullptr) {
              visitBlock(*Node.Then);
            }
            if (Node.Else != nullptr) {
              visitBlock(*Node.Else);
            }
          } else if constexpr (std::is_same_v<T, ForStatement>) {
            std::set<std::string> SavedLocals = LocalNames;
            if (Node.Init != nullptr) {
              visitStatement(*Node.Init);
            }
            visitExprPtr(Node.Condition);
            visitExprPtr(Node.Loop);
            if (Node.Body != nullptr) {
              visitStatement(*Node.Body);
            }
            LocalNames = std::move(SavedLocals);
          } else if constexpr (std::is_same_v<T, WhileStatement>) {
            visitExprPtr(Node.Condition);
            if (Node.Body != nullptr) {
              visitBlock(*Node.Body);
            }
          } else if constexpr (std::is_same_v<T, DoWhileStatement>) {
            if (Node.Body != nullptr) {
              visitStatement(*Node.Body);
            }
            visitExprPtr(Node.Condition);
          } else if constexpr (std::is_same_v<T, UncheckedBlockStatement> ||
                               std::is_same_v<T, BlockStatement>) {
            if (Node.Body != nullptr) {
              visitBlock(*Node.Body);
            }
          }
        },
        Stmt.Node);
  }
};

bool functionIsRewritable(const Function &Fn) {
  if (Fn.Kind == FunctionKind::Fallback || Fn.Kind == FunctionKind::Receive ||
      Fn.Kind == FunctionKind::Constructor ||
      Fn.Kind == FunctionKind::Modifier) {
    return false;
  }
  if (Fn.Name == "fallback" || Fn.Name == "receive") {
    return false;
  }
  if (Fn.StateMutability == "payable") {
    return false;
  }
  if (llvm::StringRef(Fn.Name).starts_with("__evm_")) {
    return false;
  }
  if (!Fn.Body.has_value()) {
    return false;
  }
  if (!BodyBuilder::blockIsFullyRecovered(*Fn.Body)) {
    return false;
  }
  if (blockHasRecoverRemainingTodo(*Fn.Body)) {
    return false;
  }
  return true;
}

void inferFunctionStateMutability(Contract &Result) {
  std::set<std::string> StorageNames;
  for (const StateVariable &Var : Result.StateVariables) {
    StorageNames.insert(Var.Name);
  }

  std::map<std::string, std::vector<std::size_t>> FunctionsByName;
  for (std::size_t I = 0; I < Result.Functions.size(); ++I) {
    FunctionsByName[Result.Functions[I].Name].push_back(I);
  }

  std::vector<bool> Rewritable(Result.Functions.size(), false);
  std::vector<StateMutabilityLevel> Levels(
      Result.Functions.size(), StateMutabilityLevel::NonPayable);
  std::vector<std::set<std::string>> Callees(Result.Functions.size());

  for (std::size_t I = 0; I < Result.Functions.size(); ++I) {
    Function &Fn = Result.Functions[I];
    Levels[I] = mutabilityFromModifier(Fn.StateMutability);
    if (!functionIsRewritable(Fn)) {
      continue;
    }
    Rewritable[I] = true;
    FunctionMutabilityWalker Walker(FunctionsByName, StorageNames, Fn,
                                    Callees[I]);
    Walker.visitBlock(*Fn.Body);
    Levels[I] = Walker.Level;
  }

  // Propagate mutability through the call graph to a fixed point:
  // Mut[Caller] = max(Mut[Caller], max over callees Mut[Callee]).
  bool Changed = true;
  while (Changed) {
    Changed = false;
    for (std::size_t I = 0; I < Result.Functions.size(); ++I) {
      if (!Rewritable[I]) {
        continue;
      }
      StateMutabilityLevel Combined = Levels[I];
      for (const std::string &Callee : Callees[I]) {
        auto It = FunctionsByName.find(Callee);
        if (It == FunctionsByName.end()) {
          continue;
        }
        for (std::size_t CalleeIndex : It->second) {
          Combined = maxStateMutability(Combined, Levels[CalleeIndex]);
        }
      }
      if (static_cast<int>(Combined) > static_cast<int>(Levels[I])) {
        Levels[I] = Combined;
        Changed = true;
      }
    }
  }

  for (std::size_t I = 0; I < Result.Functions.size(); ++I) {
    if (Rewritable[I]) {
      Result.Functions[I].StateMutability =
          modifierFromStateMutability(Levels[I]);
    }
  }
}

// --- Conservative scalar storage-slot type / packed-field recovery ----------
//
// A scalar storage slot is only rewritten when every reference to its slot in
// the rewritten IR was audited: any raw evm_sload/evm_sstore, any use of
// evm.storage.slot(N) other than the direct base of a known storage access
// (mapping/array base, field, helper argument, stored value, ...), any unknown
// packed range, or any mixed plain/packed access is treated as an escape and
// leaves the state variable untouched.

bool isKnownAbiTypeName(llvm::StringRef Type) {
  if (Type == "address" || Type == "bool" || Type == "string" ||
      Type == "bytes") {
    return true;
  }
  if (Type.consume_front("uint") || Type.consume_front("int")) {
    return Type.empty() ||
           llvm::all_of(Type, [](char C) { return std::isdigit(C); });
  }
  if (Type.consume_front("bytes")) {
    return !Type.empty() &&
           llvm::all_of(Type, [](char C) { return std::isdigit(C); });
  }
  return false;
}

// The ABI spelling evm2llvm embeds in public function names sanitizes every
// punctuation character to '_', so `(`, `)`, `,`, `[` and `]` all become '_'.
// An array dimension ("[]") is therefore encoded as two adjacent underscores
// after its element type, and a 0-argument parameter list leaves a single
// trailing underscore from its "(".  Decode the name by splitting with
// KeepEmpty=true and parsing the parameter suffix from right to left: a
// parameter is a known ABI type token followed by an even number of empty
// tokens (two per array dimension).  A lone trailing empty token is the "("
// separator of a 0-argument signature, not an array.
struct ParsedPublicName {
  bool IsSelector = false;
  std::string Selector;
  std::string BaseName;
  std::string EncodedParams;
  std::vector<std::string> ParamTypes;
};

ParsedPublicName parsePublicFunctionName(llvm::StringRef IRName) {
  ParsedPublicName Parsed;
  llvm::StringRef Name = IRName;
  Name.consume_front("public_");
  // The trailing ")_0xID" is sanitized to "__0xID"; rfind consumes the closing
  // parenthesis plus the name/id separator, leaving sanitize(sig_without_close).
  if (std::size_t SuffixPos = Name.rfind("__0x");
      SuffixPos != llvm::StringRef::npos) {
    Name = Name.take_front(SuffixPos);
  }
  while (Name.starts_with("_")) {
    Name = Name.drop_front();
  }
  if (Name.starts_with("0x")) {
    Parsed.IsSelector = true;
    Parsed.Selector = Name.split('_').first.str();
    return Parsed;
  }
  if (Name.empty()) {
    return Parsed;
  }

  llvm::SmallVector<llvm::StringRef, 8> Tokens;
  Name.split(Tokens, '_', -1, /*KeepEmpty=*/true);
  std::size_t I = Tokens.size();
  while (I > 0) {
    std::size_t J = I;
    while (J > 0 && Tokens[J - 1].empty()) {
      --J;
    }
    const std::size_t EmptyCount = I - J;
    if (J == 0 || Tokens[J - 1].empty() ||
        !isKnownAbiTypeName(Tokens[J - 1]) || EmptyCount % 2 != 0) {
      break;
    }
    std::string Type = Tokens[J - 1].str();
    for (std::size_t D = 0; D < EmptyCount / 2; ++D) {
      Type += "[]";
    }
    Parsed.ParamTypes.push_back(std::move(Type));
    I = J - 1;
  }
  std::reverse(Parsed.ParamTypes.begin(), Parsed.ParamTypes.end());

  // With parameters, I is the index of the first parameter type token.
  // Without parameters, a trailing empty token is the single "_" from "(";
  // drop only that placeholder so underscores belonging to the function name
  // are preserved.  A lone trailing "_" after a type-named function such as
  // `address()` is rejected above because its empty count is odd.
  std::size_t BaseTokenCount = I;
  if (Parsed.ParamTypes.empty() && BaseTokenCount > 0 &&
      Tokens[BaseTokenCount - 1].empty()) {
    --BaseTokenCount;
  }
  std::string BaseName;
  for (std::size_t K = 0; K < BaseTokenCount; ++K) {
    if (K != 0) {
      BaseName += "_";
    }
    BaseName += Tokens[K].str();
  }
  Parsed.BaseName = std::move(BaseName);

  if (!Parsed.ParamTypes.empty()) {
    // Rebuild the encoded parameter suffix (including array underscores) for
    // parseAbiParameters.
    std::string Encoded;
    for (std::size_t K = I; K < Tokens.size(); ++K) {
      if (K != I) {
        Encoded += "_";
      }
      Encoded += Tokens[K].str();
    }
    Parsed.EncodedParams = std::move(Encoded);
  }
  return Parsed;
}

std::string sanitizeIdentifierLocal(llvm::StringRef Name) {
  std::string Result;
  Result.reserve(Name.size());
  for (char C : Name) {
    unsigned char UC = static_cast<unsigned char>(C);
    Result.push_back(std::isalnum(UC) || C == '_' ? C : '_');
  }
  if (Result.empty()) {
    return "public_unknown";
  }
  if (std::isdigit(static_cast<unsigned char>(Result.front()))) {
    Result.insert(Result.begin(), '_');
  }
  return Result;
}

std::vector<std::string> abiParamTypesForFunction(const llvm::Function &F) {
  llvm::StringRef Name = F.getName();
  if (!Name.starts_with("public_")) {
    return {};
  }
  ParsedPublicName Parsed = parsePublicFunctionName(F.getName());
  if (Parsed.IsSelector) {
    return {};
  }
  return Parsed.ParamTypes;
}

std::string functionDisplayNameLocal(const llvm::Function &F) {
  llvm::StringRef Name = F.getName();
  if (Name.starts_with("public_")) {
    ParsedPublicName Parsed = parsePublicFunctionName(F.getName());
    if (Parsed.IsSelector) {
      return "public_" + Parsed.Selector;
    }
    return Parsed.BaseName.empty() ? "public_unknown" : Parsed.BaseName;
  }
  return sanitizeIdentifierLocal(Name);
}

llvm::StringRef callNameOf(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  return Callee == nullptr ? llvm::StringRef() : Callee->getName();
}

std::optional<uint64_t> constantSlotInt(const llvm::Value *V) {
  if (V == nullptr) {
    return std::nullopt;
  }
  if (const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(V)) {
    if (CI->getValue().getActiveBits() <= 64) {
      return CI->getZExtValue();
    }
  }
  if (std::optional<llvm::APInt> C = detail::evalConstantWord(V)) {
    if (C->getActiveBits() <= 64) {
      return C->getZExtValue();
    }
  }
  return std::nullopt;
}

bool isStorageSlotCall(const llvm::Value *V, uint64_t &Slot) {
  const auto *Call = llvm::dyn_cast_or_null<llvm::CallBase>(V);
  if (Call == nullptr || callNameOf(*Call) != "evm.storage.slot" ||
      Call->arg_size() < 1) {
    return false;
  }
  std::optional<uint64_t> S = constantSlotInt(Call->getArgOperand(0));
  if (!S.has_value()) {
    return false;
  }
  Slot = *S;
  return true;
}

std::optional<uint64_t> directSlotRef(const llvm::Value *V) {
  if (V == nullptr) {
    return std::nullopt;
  }
  uint64_t Slot = 0;
  if (isStorageSlotCall(V, Slot)) {
    return Slot;
  }
  return constantSlotInt(V);
}

std::optional<unsigned> calldataIndexOf(const llvm::Instruction &I) {
  std::optional<std::string> Text =
      BodyBuilder::getStringMetadata(I, "notdec.solidity.calldata.index");
  if (!Text.has_value()) {
    return std::nullopt;
  }
  return detail::parseUnsignedDecimal(*Text);
}

bool isAddressAbiValue(const llvm::Value *V, const llvm::Function *Fn,
                       const std::vector<std::string> &ParamTypes) {
  if (V == nullptr) {
    return false;
  }
  if (const auto *Arg = llvm::dyn_cast<llvm::Argument>(V)) {
    if (Fn != nullptr && Arg->getParent() == Fn && Arg->getArgNo() >= 4) {
      unsigned Index = Arg->getArgNo() - 4;
      return Index < ParamTypes.size() && ParamTypes[Index] == "address";
    }
    return false;
  }
  if (const auto *Inst = llvm::dyn_cast<llvm::Instruction>(V)) {
    if (std::optional<unsigned> Index = calldataIndexOf(*Inst)) {
      return *Index < ParamTypes.size() && ParamTypes[*Index] == "address";
    }
  }
  return false;
}

bool isBoolAbiValue(const llvm::Value *V, const llvm::Function *Fn,
                    const std::vector<std::string> &ParamTypes) {
  if (V == nullptr) {
    return false;
  }
  if (const auto *Arg = llvm::dyn_cast<llvm::Argument>(V)) {
    if (Fn != nullptr && Arg->getParent() == Fn && Arg->getArgNo() >= 4) {
      unsigned Index = Arg->getArgNo() - 4;
      return Index < ParamTypes.size() && ParamTypes[Index] == "bool";
    }
    return false;
  }
  if (const auto *Inst = llvm::dyn_cast<llvm::Instruction>(V)) {
    if (std::optional<unsigned> Index = calldataIndexOf(*Inst)) {
      return *Index < ParamTypes.size() && ParamTypes[*Index] == "bool";
    }
  }
  return false;
}

bool isBoolAbiValueFor(const llvm::Value *V) {
  const llvm::Function *Fn = nullptr;
  if (const auto *Arg = llvm::dyn_cast<llvm::Argument>(V)) {
    Fn = Arg->getParent();
  } else if (const auto *Inst = llvm::dyn_cast<llvm::Instruction>(V)) {
    Fn = Inst->getFunction();
  }
  if (Fn == nullptr) {
    return false;
  }
  const std::vector<std::string> ParamTypes = abiParamTypesForFunction(*Fn);
  return isBoolAbiValue(V, Fn, ParamTypes);
}

bool isLowMaskConst(const llvm::Value *V, unsigned MaxBits,
                    unsigned &MaskBits) {
  std::optional<llvm::APInt> C = detail::evalConstantWord(V);
  if (!C.has_value()) {
    return false;
  }
  unsigned Width = 0;
  if (!detail::isLowBitMaskValue(*C, Width) || Width > MaxBits) {
    return false;
  }
  MaskBits = Width;
  return true;
}

bool isHighClearMaskValue(const llvm::Value *V, unsigned LowBits) {
  std::optional<llvm::APInt> C = detail::evalConstantWord(V);
  if (!C.has_value() || LowBits == 0 || LowBits > C->getBitWidth()) {
    return false;
  }
  llvm::APInt Low = llvm::APInt::getLowBitsSet(C->getBitWidth(), LowBits);
  return (*C & Low).isZero();
}

bool getBitwiseOperands(const llvm::Value *V,
                        llvm::Instruction::BinaryOps Op,
                        llvm::StringRef EvmName, const llvm::Value *&A,
                        const llvm::Value *&B) {
  if (const auto *Bin = llvm::dyn_cast_or_null<llvm::BinaryOperator>(V)) {
    if (Bin->getOpcode() == Op) {
      A = Bin->getOperand(0);
      B = Bin->getOperand(1);
      return true;
    }
    return false;
  }
  const auto *Call = llvm::dyn_cast_or_null<llvm::CallBase>(V);
  if (Call == nullptr || callNameOf(*Call) != EvmName) {
    return false;
  }
  if (Call->arg_size() == 2) {
    A = Call->getArgOperand(0);
    B = Call->getArgOperand(1);
    return true;
  }
  if (Call->arg_size() >= 3 &&
      Call->getArgOperand(0)->getType()->isPointerTy()) {
    A = Call->getArgOperand(1);
    B = Call->getArgOperand(2);
    return true;
  }
  return false;
}

bool isStorageLoadForSlot(const llvm::Value *V, uint64_t Slot) {
  const auto *Call = llvm::dyn_cast_or_null<llvm::CallBase>(V);
  if (Call == nullptr || callNameOf(*Call) != "evm.storage.load" ||
      Call->arg_size() < 1) {
    return false;
  }
  std::optional<uint64_t> S = directSlotRef(Call->getArgOperand(0));
  return S.has_value() && *S == Slot;
}

bool isSafe160Value(const llvm::Value *V, uint64_t Slot,
                    const llvm::Function *Fn,
                    const std::vector<std::string> &ParamTypes,
                    unsigned Depth);

struct AddressStoreMatch {
  bool Recognized = false;
  bool WritesZero = false;
  const llvm::Value *NewValue = nullptr;
};

bool isHighClearResult160(const llvm::Value *V) {
  const llvm::Value *A = nullptr;
  const llvm::Value *B = nullptr;
  if (!getBitwiseOperands(V, llvm::Instruction::And, "evm_and", A, B)) {
    return false;
  }
  return isHighClearMaskValue(A, 160) || isHighClearMaskValue(B, 160);
}

bool isHighClearPartFromSlot(const llvm::Value *V, uint64_t Slot) {
  const llvm::Value *A = nullptr;
  const llvm::Value *B = nullptr;
  if (!getBitwiseOperands(V, llvm::Instruction::And, "evm_and", A, B)) {
    return false;
  }
  const bool MaskA = isHighClearMaskValue(A, 160);
  const bool MaskB = isHighClearMaskValue(B, 160);
  if (!MaskA && !MaskB) {
    return false;
  }
  const llvm::Value *Other = MaskA ? B : A;
  return isStorageLoadForSlot(Other, Slot);
}

bool isSafe160Value(const llvm::Value *V, uint64_t Slot,
                    const llvm::Function *Fn,
                    const std::vector<std::string> &ParamTypes,
                    unsigned Depth) {
  if (V == nullptr || Depth > 32) {
    return false;
  }
  if (const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(V)) {
    return CI->getValue().getActiveBits() <= 160;
  }
  if (llvm::isa<llvm::Argument>(V)) {
    return isAddressAbiValue(V, Fn, ParamTypes);
  }
  if (const auto *Inst = llvm::dyn_cast<llvm::Instruction>(V)) {
    if (isAddressAbiValue(Inst, Fn, ParamTypes)) {
      return true;
    }
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V)) {
    llvm::StringRef Name = callNameOf(*Call);
    if (Name == "evm_caller" || Name == "evm_origin" ||
        Name == "evm_address" || Name == "evm_coinbase") {
      return true;
    }
    const llvm::Value *A = nullptr;
    const llvm::Value *B = nullptr;
    if (getBitwiseOperands(V, llvm::Instruction::And, "evm_and", A, B)) {
      unsigned MaskBits = 0;
      if (isLowMaskConst(A, 160, MaskBits) ||
          isLowMaskConst(B, 160, MaskBits)) {
        return true;
      }
      return isSafe160Value(A, Slot, Fn, ParamTypes, Depth + 1) &&
             isSafe160Value(B, Slot, Fn, ParamTypes, Depth + 1);
    }
    if (getBitwiseOperands(V, llvm::Instruction::Or, "evm_or", A, B) ||
        getBitwiseOperands(V, llvm::Instruction::Xor, "evm_xor", A, B)) {
      return isSafe160Value(A, Slot, Fn, ParamTypes, Depth + 1) &&
             isSafe160Value(B, Slot, Fn, ParamTypes, Depth + 1);
    }
    return false;
  }
  if (const auto *Bin = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    if (Bin->getOpcode() == llvm::Instruction::And) {
      unsigned MaskBits = 0;
      if (isLowMaskConst(Bin->getOperand(0), 160, MaskBits) ||
          isLowMaskConst(Bin->getOperand(1), 160, MaskBits)) {
        return true;
      }
      return isSafe160Value(Bin->getOperand(0), Slot, Fn, ParamTypes,
                            Depth + 1) &&
             isSafe160Value(Bin->getOperand(1), Slot, Fn, ParamTypes,
                            Depth + 1);
    }
    if (Bin->getOpcode() == llvm::Instruction::Or ||
        Bin->getOpcode() == llvm::Instruction::Xor) {
      return isSafe160Value(Bin->getOperand(0), Slot, Fn, ParamTypes,
                            Depth + 1) &&
             isSafe160Value(Bin->getOperand(1), Slot, Fn, ParamTypes,
                            Depth + 1);
    }
    return false;
  }
  if (const auto *Sel = llvm::dyn_cast<llvm::SelectInst>(V)) {
    return isSafe160Value(Sel->getTrueValue(), Slot, Fn, ParamTypes,
                          Depth + 1) &&
           isSafe160Value(Sel->getFalseValue(), Slot, Fn, ParamTypes,
                          Depth + 1);
  }
  if (const auto *Phi = llvm::dyn_cast<llvm::PHINode>(V)) {
    bool SawIncoming = false;
    for (const llvm::Value *Incoming : Phi->incoming_values()) {
      if (Incoming == V) {
        continue;
      }
      SawIncoming = true;
      if (!isSafe160Value(Incoming, Slot, Fn, ParamTypes, Depth + 1)) {
        return false;
      }
    }
    return SawIncoming;
  }
  if (const auto *Freeze = llvm::dyn_cast<llvm::FreezeInst>(V)) {
    return isSafe160Value(Freeze->getOperand(0), Slot, Fn, ParamTypes,
                          Depth + 1);
  }
  if (const auto *ZExt = llvm::dyn_cast<llvm::ZExtInst>(V)) {
    if (const auto *SrcTy =
            llvm::dyn_cast<llvm::IntegerType>(ZExt->getSrcTy())) {
      return SrcTy->getBitWidth() <= 160;
    }
  }
  return false;
}

AddressStoreMatch classifyAddressStoreValue(
    const llvm::Value *V, uint64_t Slot, const llvm::Function *Fn,
    const std::vector<std::string> &ParamTypes, unsigned Depth) {
  AddressStoreMatch Result;
  if (V == nullptr || Depth > 32) {
    return Result;
  }
  if (isSafe160Value(V, Slot, Fn, ParamTypes, Depth)) {
    Result.Recognized = true;
    Result.NewValue = V;
    return Result;
  }
  const llvm::Value *A = nullptr;
  const llvm::Value *B = nullptr;
  if (getBitwiseOperands(V, llvm::Instruction::And, "evm_and", A, B)) {
    if (isHighClearMaskValue(A, 160) || isHighClearMaskValue(B, 160)) {
      Result.Recognized = true;
      Result.WritesZero = true;
      return Result;
    }
    unsigned MaskBits = 0;
    if (isLowMaskConst(A, 160, MaskBits) ||
        isLowMaskConst(B, 160, MaskBits)) {
      Result.Recognized = true;
      Result.NewValue = V;
      return Result;
    }
    return Result;
  }
  if (getBitwiseOperands(V, llvm::Instruction::Or, "evm_or", A, B)) {
    if (isHighClearPartFromSlot(A, Slot)) {
      if (isSafe160Value(B, Slot, Fn, ParamTypes, Depth + 1)) {
        Result.Recognized = true;
        Result.NewValue = B;
      }
      return Result;
    }
    if (isHighClearPartFromSlot(B, Slot)) {
      if (isSafe160Value(A, Slot, Fn, ParamTypes, Depth + 1)) {
        Result.Recognized = true;
        Result.NewValue = A;
      }
      return Result;
    }
    if (isHighClearResult160(A) &&
        isSafe160Value(B, Slot, Fn, ParamTypes, Depth + 1)) {
      Result.Recognized = true;
      Result.NewValue = B;
      return Result;
    }
    if (isHighClearResult160(B) &&
        isSafe160Value(A, Slot, Fn, ParamTypes, Depth + 1)) {
      Result.Recognized = true;
      Result.NewValue = A;
    }
    return Result;
  }
  return Result;
}

bool highClearAndUsedOnlyForSlotStore(const llvm::Value *AndVal,
                                      uint64_t Slot, const llvm::Function *Fn,
                                      const std::vector<std::string> &ParamTypes) {
  for (const llvm::User *User : AndVal->users()) {
    if (const auto *Store = llvm::dyn_cast<llvm::CallBase>(User)) {
      if (callNameOf(*Store) == "evm.storage.store" &&
          Store->arg_size() >= 2 && Store->getArgOperand(1) == AndVal) {
        std::optional<uint64_t> S =
            directSlotRef(Store->getArgOperand(0));
        if (S.has_value() && *S == Slot) {
          continue;
        }
      }
      return false;
    }
    const llvm::Value *UV = User;
    const llvm::Value *A = nullptr;
    const llvm::Value *B = nullptr;
    if (getBitwiseOperands(UV, llvm::Instruction::Or, "evm_or", A, B)) {
      const llvm::Value *Other = A == AndVal ? B : A;
      if (!isSafe160Value(Other, Slot, Fn, ParamTypes, 0)) {
        return false;
      }
      for (const llvm::User *OrUser : UV->users()) {
        const auto *Store = llvm::dyn_cast<llvm::CallBase>(OrUser);
        if (Store == nullptr || callNameOf(*Store) != "evm.storage.store" ||
            Store->arg_size() < 2 || Store->getArgOperand(1) != UV) {
          return false;
        }
        std::optional<uint64_t> S =
            directSlotRef(Store->getArgOperand(0));
        if (!S.has_value() || *S != Slot) {
          return false;
        }
      }
      continue;
    }
    return false;
  }
  return true;
}

bool addressLoadOnlyTruncated(const llvm::CallBase &Load, uint64_t Slot) {
  const llvm::Function *Fn = Load.getFunction();
  const std::vector<std::string> ParamTypes =
      Fn == nullptr ? std::vector<std::string>()
                    : abiParamTypesForFunction(*Fn);
  std::vector<const llvm::Value *> Work;
  std::set<const llvm::Value *> Seen;
  Work.push_back(&Load);
  while (!Work.empty()) {
    const llvm::Value *V = Work.back();
    Work.pop_back();
    if (!Seen.insert(V).second) {
      continue;
    }
    for (const llvm::Use &U : V->uses()) {
      const llvm::User *User = U.getUser();
      const auto *Inst = llvm::dyn_cast<llvm::Instruction>(User);
      if (Inst == nullptr) {
        return false;
      }
      if (const auto *Bin = llvm::dyn_cast<llvm::BinaryOperator>(Inst)) {
        if (Bin->getOpcode() == llvm::Instruction::And) {
          const llvm::Value *Other = Bin->getOperand(0) == V
                                         ? Bin->getOperand(1)
                                         : Bin->getOperand(0);
          unsigned MaskBits = 0;
          if (isLowMaskConst(Other, 160, MaskBits)) {
            continue;
          }
          if (isHighClearMaskValue(Other, 160)) {
            if (highClearAndUsedOnlyForSlotStore(Bin, Slot, Fn, ParamTypes)) {
              continue;
            }
            return false;
          }
          Work.push_back(Bin);
          continue;
        }
        if (Bin->getOpcode() == llvm::Instruction::Shl) {
          // Only the shifted value (op0) passes through; a shift amount
          // (op1) use of the loaded word is not a truncation of the load.
          if (U.getOperandNo() != 0) {
            return false;
          }
          Work.push_back(Bin);
          continue;
        }
        if (Bin->getOpcode() == llvm::Instruction::Xor ||
            Bin->getOpcode() == llvm::Instruction::Or) {
          Work.push_back(Bin);
          continue;
        }
        return false;
      }
      if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(Inst)) {
        llvm::StringRef Name = callNameOf(*Call);
        const llvm::Value *A = nullptr;
        const llvm::Value *B = nullptr;
        if (getBitwiseOperands(Inst, llvm::Instruction::And, "evm_and", A, B)) {
          const llvm::Value *Other = A == V ? B : A;
          unsigned MaskBits = 0;
          if (isLowMaskConst(Other, 160, MaskBits)) {
            continue;
          }
          if (isHighClearMaskValue(Other, 160)) {
            if (highClearAndUsedOnlyForSlotStore(Inst, Slot, Fn, ParamTypes)) {
              continue;
            }
            return false;
          }
          Work.push_back(Inst);
          continue;
        }
        if (Name == "evm_shl") {
          if (Call->arg_size() < 2) {
            return false;
          }
          const unsigned ValueOperandIndex =
              (Call->arg_size() >= 3 &&
               Call->getArgOperand(0)->getType()->isPointerTy())
                  ? 2u
                  : 1u;
          if (U.getOperandNo() != ValueOperandIndex) {
            return false;
          }
          Work.push_back(Inst);
          continue;
        }
        if (Name == "evm_or" || Name == "evm_xor") {
          Work.push_back(Inst);
          continue;
        }
        return false;
      }
      if (llvm::isa<llvm::PHINode>(Inst) ||
          llvm::isa<llvm::FreezeInst>(Inst)) {
        Work.push_back(Inst);
        continue;
      }
      if (const auto *Sel = llvm::dyn_cast<llvm::SelectInst>(Inst)) {
        if (U.getOperandNo() == 0) {
          return false;
        }
        Work.push_back(Sel);
        continue;
      }
      return false;
    }
  }
  return true;
}

bool isBoolValuedIrValue(const llvm::Value *V, unsigned Depth) {
  if (V == nullptr || Depth > 32) {
    return false;
  }
  if (V->getType()->isIntegerTy(1)) {
    return true;
  }
  if (const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(V)) {
    return CI->getValue().isZero() || CI->getValue().isOne();
  }
  if (isBoolAbiValueFor(V)) {
    return true;
  }
  if (llvm::isa<llvm::ICmpInst>(V)) {
    return true;
  }
  if (const auto *ZExt = llvm::dyn_cast<llvm::ZExtInst>(V)) {
    return isBoolValuedIrValue(ZExt->getOperand(0), Depth + 1);
  }
  if (const auto *Trunc = llvm::dyn_cast<llvm::TruncInst>(V)) {
    return Trunc->getType()->isIntegerTy(1);
  }
  if (const auto *Freeze = llvm::dyn_cast<llvm::FreezeInst>(V)) {
    return isBoolValuedIrValue(Freeze->getOperand(0), Depth + 1);
  }
  if (const auto *Sel = llvm::dyn_cast<llvm::SelectInst>(V)) {
    return isBoolValuedIrValue(Sel->getTrueValue(), Depth + 1) &&
           isBoolValuedIrValue(Sel->getFalseValue(), Depth + 1);
  }
  if (const auto *Phi = llvm::dyn_cast<llvm::PHINode>(V)) {
    bool SawNonSelf = false;
    for (const llvm::Value *Incoming : Phi->incoming_values()) {
      if (Incoming == V) {
        continue;
      }
      SawNonSelf = true;
      if (!isBoolValuedIrValue(Incoming, Depth + 1)) {
        return false;
      }
    }
    return SawNonSelf;
  }
  if (const auto *Load = llvm::dyn_cast<llvm::LoadInst>(V)) {
    const llvm::Value *Ptr = Load->getPointerOperand()->stripPointerCasts();
    if (const auto *Alloca = llvm::dyn_cast<llvm::AllocaInst>(Ptr)) {
      // demoteSSA lowers booleans crossing merges into an i256 stack slot;
      // treat a reload as bool-valued when every store to that slot is.
      bool SawStore = false;
      for (const llvm::User *User : Alloca->users()) {
        const auto *Store = llvm::dyn_cast<llvm::StoreInst>(User);
        if (Store == nullptr ||
            Store->getPointerOperand()->stripPointerCasts() != Alloca) {
          continue;
        }
        SawStore = true;
        if (!isBoolValuedIrValue(Store->getValueOperand(), Depth + 1)) {
          return false;
        }
      }
      return SawStore;
    }
    return false;
  }
  if (const auto *Bin = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    if (Bin->getOpcode() == llvm::Instruction::And) {
      unsigned MaskBits = 0;
      if (isLowMaskConst(Bin->getOperand(0), 1, MaskBits) ||
          isLowMaskConst(Bin->getOperand(1), 1, MaskBits)) {
        return true;
      }
      return isBoolValuedIrValue(Bin->getOperand(0), Depth + 1) &&
             isBoolValuedIrValue(Bin->getOperand(1), Depth + 1);
    }
    if (Bin->getOpcode() == llvm::Instruction::Or ||
        Bin->getOpcode() == llvm::Instruction::Xor) {
      return isBoolValuedIrValue(Bin->getOperand(0), Depth + 1) &&
             isBoolValuedIrValue(Bin->getOperand(1), Depth + 1);
    }
    return false;
  }
  const llvm::Value *A = nullptr;
  const llvm::Value *B = nullptr;
  if (getBitwiseOperands(V, llvm::Instruction::And, "evm_and", A, B)) {
    unsigned MaskBits = 0;
    if (isLowMaskConst(A, 1, MaskBits) || isLowMaskConst(B, 1, MaskBits)) {
      return true;
    }
    return isBoolValuedIrValue(A, Depth + 1) &&
           isBoolValuedIrValue(B, Depth + 1);
  }
  if (getBitwiseOperands(V, llvm::Instruction::Or, "evm_or", A, B) ||
      getBitwiseOperands(V, llvm::Instruction::Xor, "evm_xor", A, B)) {
    return isBoolValuedIrValue(A, Depth + 1) &&
           isBoolValuedIrValue(B, Depth + 1);
  }
  return false;
}

bool valueUsedAsBoolOnly(const llvm::Value &V) {
  for (const llvm::User *User : V.users()) {
    if (llvm::isa<llvm::ICmpInst>(User)) {
      continue;
    }
    if (const auto *Trunc = llvm::dyn_cast<llvm::TruncInst>(User)) {
      if (Trunc->getType()->isIntegerTy(1)) {
        continue;
      }
    }
    return false;
  }
  return true;
}

bool loadResultUsedAsBoolOnly(const llvm::CallBase &Load) {
  return valueUsedAsBoolOnly(Load);
}

// A full-word evm.storage.load has no extracted field width.  Treating it as
// a bool is only sound when an explicit low-bit mask (width <= MaxBits) feeds
// the boolean judgment; a bare ICmp on the unmasked word compares/reads the
// whole slot word (including padding/high bits) as if it were a bool.
bool fullWordLoadMaskedToLowBitsForBool(const llvm::CallBase &Load,
                                        unsigned MaxBits) {
  bool SawBoolUse = false;
  for (const llvm::User *User : Load.users()) {
    const auto *Inst = llvm::dyn_cast<llvm::Instruction>(User);
    if (Inst == nullptr) {
      return false;
    }
    const llvm::Value *A = nullptr;
    const llvm::Value *B = nullptr;
    if (!getBitwiseOperands(Inst, llvm::Instruction::And, "evm_and", A, B)) {
      return false;
    }
    const llvm::Value *Other = A == &Load ? B : A;
    unsigned MaskBits = 0;
    if (!isLowMaskConst(Other, MaxBits, MaskBits)) {
      return false;
    }
    if (!valueUsedAsBoolOnly(*Inst)) {
      return false;
    }
    SawBoolUse = true;
  }
  return SawBoolUse;
}

// ---------------------------------------------------------------------------
// WP-G2c: per-slot Solidity return type inference.
//
// A return slot is typed from the IR values that are stored into that slot
// on every static `evm_return` path.  The inference is intentionally pure
// dataflow: it recognizes address values from environment calls, address
// parameters, address storage loads, exact 160-bit masking (and exact
// shift-then-mask extraction), plus select/PHI merges whose inputs all agree.
// Boolean slots are inferred from i1/zext-i1/and-1/bool storage or bool ABI
// parameters.  Constant 0/1 alone is never enough evidence to retype a slot,
// so `return 0` / `return 1` stay uint256.
// ---------------------------------------------------------------------------

thread_local std::map<std::uint64_t, std::string> CurrentSlotTypes;

std::optional<std::string>
parameterTypeForIrValue(const llvm::Value *V, const llvm::Function &Fn,
                        const ParameterTypeMap *ParameterTypes,
                        const std::vector<std::string> *ArgumentNames) {
  constexpr unsigned kRuntimeArgs = 4;
  auto LookupName =
      [&](const std::string &Name) -> std::optional<std::string> {
    if (ParameterTypes == nullptr) {
      return std::nullopt;
    }
    auto It = ParameterTypes->find(Name);
    if (It == ParameterTypes->end()) {
      return std::nullopt;
    }
    return It->second;
  };
  auto LookupIndex = [&](unsigned Index) -> std::optional<std::string> {
    const unsigned NameIndex = kRuntimeArgs + Index;
    if (ArgumentNames != nullptr && NameIndex < ArgumentNames->size()) {
      const std::string &Name = (*ArgumentNames)[NameIndex];
      if (!Name.empty()) {
        if (std::optional<std::string> T = LookupName(Name)) {
          return T;
        }
      }
    }
    const std::vector<std::string> AbiTypes = abiParamTypesForFunction(Fn);
    if (Index < AbiTypes.size()) {
      return AbiTypes[Index];
    }
    return std::nullopt;
  };
  if (const auto *Arg = llvm::dyn_cast<llvm::Argument>(V)) {
    if (Arg->getParent() == &Fn && Arg->getArgNo() >= kRuntimeArgs) {
      return LookupIndex(Arg->getArgNo() - kRuntimeArgs);
    }
    if (Arg->hasName()) {
      return LookupName(Arg->getName().str());
    }
    return std::nullopt;
  }
  if (const auto *Inst = llvm::dyn_cast<llvm::Instruction>(V)) {
    if (std::optional<unsigned> Index = calldataIndexOf(*Inst)) {
      return LookupIndex(*Index);
    }
    if (std::optional<std::string> Text = BodyBuilder::getStringMetadata(
            *Inst, "notdec.evm.calldata.arg_index")) {
      if (std::optional<unsigned> Index =
              detail::parseUnsignedDecimal(*Text)) {
        return LookupIndex(*Index);
      }
    }
  }
  return std::nullopt;
}

std::optional<std::string>
mappingValueSolidityType(llvm::StringRef Type) {
  Type = Type.trim();
  if (!Type.consume_front("mapping")) {
    return std::nullopt;
  }
  Type = Type.trim();
  if (!Type.consume_front("(") || !Type.ends_with(")")) {
    return std::nullopt;
  }
  Type = Type.drop_back(1);
  unsigned Depth = 0;
  std::size_t Arrow = llvm::StringRef::npos;
  for (std::size_t I = 0; I + 1 < Type.size(); ++I) {
    const char C = Type[I];
    if (C == '(' || C == '[') {
      ++Depth;
    } else if ((C == ')' || C == ']') && Depth > 0) {
      --Depth;
    }
    if (Depth == 0 && C == '=' && Type[I + 1] == '>') {
      Arrow = I;
      break;
    }
  }
  if (Arrow == llvm::StringRef::npos) {
    return std::nullopt;
  }
  llvm::StringRef Value = Type.slice(Arrow + 2, Type.size()).trim();
  if (Value.empty()) {
    return std::nullopt;
  }
  return Value.str();
}

std::optional<std::string>
arrayElementSolidityType(llvm::StringRef Type) {
  Type = Type.trim();
  if (!Type.ends_with("]")) {
    return std::nullopt;
  }
  std::size_t Open = Type.rfind('[');
  if (Open == llvm::StringRef::npos) {
    return std::nullopt;
  }
  return Type.take_front(Open).trim().str();
}

std::optional<std::string> storageSlotSolidityType(std::uint64_t Slot) {
  if (const detail::StorageSlotLayout *Layout =
          detail::storageSlotLayoutFor(Slot)) {
    if (Layout->Active && !Layout->Split) {
      return Layout->SingleType;
    }
  }
  auto It = CurrentSlotTypes.find(Slot);
  if (It != CurrentSlotTypes.end()) {
    return It->second;
  }
  return std::nullopt;
}

std::optional<std::string>
storageRefSolidityType(const llvm::Value *V, unsigned Depth = 0) {
  if (V == nullptr || Depth > 16) {
    return std::nullopt;
  }
  if (std::optional<std::uint64_t> Slot = directSlotRef(V)) {
    return storageSlotSolidityType(*Slot);
  }
  const auto *Call = llvm::dyn_cast<llvm::CallBase>(V);
  if (Call == nullptr) {
    return std::nullopt;
  }
  llvm::StringRef Name = callNameOf(*Call);
  if (Name == "evm.storage.slot" && Call->arg_size() >= 1) {
    return storageRefSolidityType(Call->getArgOperand(0), Depth + 1);
  }
  if (Name == "evm.storage.map.value" && Call->arg_size() >= 1) {
    std::optional<std::string> Base =
        storageRefSolidityType(Call->getArgOperand(0), Depth + 1);
    if (!Base.has_value()) {
      return std::nullopt;
    }
    return mappingValueSolidityType(*Base);
  }
  if ((Name == "evm.storage.dynamic_array.elem" ||
       Name == "evm.storage.static_array.elem") &&
      Call->arg_size() >= 1) {
    std::optional<std::string> Base =
        storageRefSolidityType(Call->getArgOperand(0), Depth + 1);
    if (!Base.has_value()) {
      return std::nullopt;
    }
    return arrayElementSolidityType(*Base);
  }
  return std::nullopt;
}

std::optional<std::string>
storageLoadValueSolidityType(const llvm::Value *V) {
  const auto *Call = llvm::dyn_cast_or_null<llvm::CallBase>(V);
  if (Call == nullptr || Call->arg_size() < 1) {
    return std::nullopt;
  }
  llvm::StringRef Name = callNameOf(*Call);
  if (Name == "evm_sload" || Name == "evm.storage.load" ||
      Name == "evm.storage.field") {
    return storageRefSolidityType(Call->getArgOperand(0));
  }
  if (Name == "evm.storage.packed.load" ||
      Name == "evm.storage.packed.store") {
    if (std::optional<std::uint64_t> Slot =
            directSlotRef(Call->getArgOperand(0))) {
      if (const detail::StorageSlotLayout *Layout =
              detail::storageSlotLayoutFor(*Slot);
          Layout != nullptr && Layout->Active) {
        if (!Layout->Split) {
          return Layout->SingleType;
        }
        if (std::optional<detail::PackedBitRange> Range =
                detail::parsePackedBitRange(*Call)) {
          for (const detail::StorageFieldLayout &Field : Layout->Fields) {
            if (Field.Offset == Range->Offset &&
                Field.Width == Range->Width) {
              return Field.Type;
            }
          }
        }
      }
    }
    return storageRefSolidityType(Call->getArgOperand(0));
  }
  return std::nullopt;
}

bool isExact160BitMask(const llvm::Value *V) {
  std::optional<llvm::APInt> C = detail::evalConstantWord(V);
  if (!C.has_value() || C->getBitWidth() != 256) {
    return false;
  }
  return *C == llvm::APInt::getLowBitsSet(256, 160);
}

bool isArithmeticCallName(llvm::StringRef Name) {
  return Name == "evm_add" || Name == "evm_sub" || Name == "evm_mul" ||
         Name == "evm_div" || Name == "evm_sdiv" || Name == "evm_mod" ||
         Name == "evm_smod" || Name == "evm_addmod" ||
         Name == "evm_mulmod" || Name == "evm_exp";
}

bool hasArithmeticUse(const llvm::Value *V) {
  if (V == nullptr) {
    return false;
  }
  for (const llvm::User *User : V->users()) {
    if (const auto *Bin = llvm::dyn_cast<llvm::BinaryOperator>(User)) {
      switch (Bin->getOpcode()) {
      case llvm::Instruction::Add:
      case llvm::Instruction::Sub:
      case llvm::Instruction::Mul:
      case llvm::Instruction::UDiv:
      case llvm::Instruction::SDiv:
      case llvm::Instruction::URem:
      case llvm::Instruction::SRem:
        return true;
      default:
        break;
      }
      continue;
    }
    if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(User)) {
      if (isArithmeticCallName(callNameOf(*Call))) {
        return true;
      }
    }
  }
  return false;
}

// `(1 << shift) & mask160` is a shifted arithmetic result, not a packed
// address extraction.  Packed address reads are `shr(shift, word) & mask160`;
// accept those when the shifted word is not itself a constant.
bool isNonAddressMaskOperand(const llvm::Value *X) {
  if (X == nullptr) {
    return true;
  }
  if (const auto *Bin = llvm::dyn_cast<llvm::BinaryOperator>(X)) {
    switch (Bin->getOpcode()) {
    case llvm::Instruction::Add:
    case llvm::Instruction::Sub:
    case llvm::Instruction::Mul:
    case llvm::Instruction::UDiv:
    case llvm::Instruction::SDiv:
    case llvm::Instruction::URem:
    case llvm::Instruction::SRem:
    case llvm::Instruction::Shl:
      return true;
    case llvm::Instruction::LShr:
      return detail::evalConstantWord(Bin->getOperand(0)).has_value();
    case llvm::Instruction::AShr:
      return true;
    default:
      return false;
    }
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(X)) {
    llvm::StringRef Name = callNameOf(*Call);
    if (isArithmeticCallName(Name) || Name == "evm_shl" ||
        Name == "evm_sar") {
      return true;
    }
    if (Name == "evm_shr") {
      if (Call->arg_size() >= 2) {
        return detail::evalConstantWord(Call->getArgOperand(1)).has_value();
      }
      return true;
    }
  }
  return false;
}

enum class SlotValueEvidence { None, Neutral, Evidence };

SlotValueEvidence combineEvidence(SlotValueEvidence A,
                                  SlotValueEvidence B) {
  if (A == SlotValueEvidence::None || B == SlotValueEvidence::None) {
    return SlotValueEvidence::None;
  }
  if (A == SlotValueEvidence::Neutral &&
      B == SlotValueEvidence::Neutral) {
    return SlotValueEvidence::Neutral;
  }
  return SlotValueEvidence::Evidence;
}

SlotValueEvidence classifyAddressEvidence(
    const llvm::Value *V, const llvm::Function &Fn,
    const ParameterTypeMap *ParameterTypes,
    const std::vector<std::string> *ArgumentNames, unsigned Depth = 0) {
  if (V == nullptr || Depth > 16) {
    return SlotValueEvidence::None;
  }
  if (const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(V)) {
    return CI->getValue().isZero() ? SlotValueEvidence::Neutral
                                   : SlotValueEvidence::None;
  }
  if (std::optional<llvm::APInt> Const = detail::evalConstantWord(V)) {
    return Const->isZero() ? SlotValueEvidence::Neutral
                           : SlotValueEvidence::None;
  }
  if (llvm::isa<llvm::UndefValue, llvm::PoisonValue>(V)) {
    return SlotValueEvidence::None;
  }
  if (std::optional<std::string> ParamType = parameterTypeForIrValue(
          V, Fn, ParameterTypes, ArgumentNames)) {
    if (*ParamType == "address" || *ParamType == "address payable") {
      return SlotValueEvidence::Evidence;
    }
  }
  if (const auto *Arg = llvm::dyn_cast<llvm::Argument>(V)) {
    (void)Arg;
    return SlotValueEvidence::None;
  }
  if (llvm::isa<llvm::SelectInst>(V) == false &&
      llvm::isa<llvm::Instruction>(V) == false) {
    return SlotValueEvidence::None;
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V)) {
    llvm::StringRef Name = callNameOf(*Call);
    if (Name == "evm_caller" || Name == "evm_address" ||
        Name == "evm_origin" || Name == "evm_coinbase") {
      return SlotValueEvidence::Evidence;
    }
    if (Name == "evm.storage.packed.load") {
      if (std::optional<detail::PackedBitRange> Range =
              detail::parsePackedBitRange(*Call)) {
        if (Range->Offset == 0 && Range->Width == 160 &&
            !hasArithmeticUse(V)) {
          return SlotValueEvidence::Evidence;
        }
      }
    }
  }
  if (std::optional<std::string> StorageType =
          storageLoadValueSolidityType(V)) {
    if (*StorageType == "address" || *StorageType == "address payable") {
      return SlotValueEvidence::Evidence;
    }
  }
  const llvm::Value *A = nullptr;
  const llvm::Value *B = nullptr;
  if (getBitwiseOperands(V, llvm::Instruction::And, "evm_and", A, B)) {
    const bool AMask = isExact160BitMask(A);
    const bool BMask = isExact160BitMask(B);
    if (AMask || BMask) {
      const llvm::Value *X = AMask ? B : A;
      if (hasArithmeticUse(V) || isNonAddressMaskOperand(X)) {
        return SlotValueEvidence::None;
      }
      if (const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(X)) {
        return CI->getValue().isZero() ? SlotValueEvidence::Neutral
                                       : SlotValueEvidence::Evidence;
      }
      return SlotValueEvidence::Evidence;
    }
    return SlotValueEvidence::None;
  }
  if (const auto *Select = llvm::dyn_cast<llvm::SelectInst>(V)) {
    return combineEvidence(
        classifyAddressEvidence(Select->getTrueValue(), Fn, ParameterTypes,
                                ArgumentNames, Depth + 1),
        classifyAddressEvidence(Select->getFalseValue(), Fn, ParameterTypes,
                                ArgumentNames, Depth + 1));
  }
  if (const auto *Phi = llvm::dyn_cast<llvm::PHINode>(V)) {
    bool SawIncoming = false;
    SlotValueEvidence Acc = SlotValueEvidence::Neutral;
    for (const llvm::Value *Incoming : Phi->incoming_values()) {
      if (Incoming == V) {
        continue;
      }
      SawIncoming = true;
      Acc = combineEvidence(
          Acc, classifyAddressEvidence(Incoming, Fn, ParameterTypes,
                                       ArgumentNames, Depth + 1));
      if (Acc == SlotValueEvidence::None) {
        return Acc;
      }
    }
    return SawIncoming ? Acc : SlotValueEvidence::None;
  }
  if (const auto *Freeze = llvm::dyn_cast<llvm::FreezeInst>(V)) {
    return classifyAddressEvidence(Freeze->getOperand(0), Fn, ParameterTypes,
                                   ArgumentNames, Depth + 1);
  }
  return SlotValueEvidence::None;
}

SlotValueEvidence classifyBoolEvidence(
    const llvm::Value *V, const llvm::Function &Fn,
    const ParameterTypeMap *ParameterTypes,
    const std::vector<std::string> *ArgumentNames, unsigned Depth = 0) {
  if (V == nullptr || Depth > 16) {
    return SlotValueEvidence::None;
  }
  if (const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(V)) {
    if (CI->getValue().isZero() || CI->getValue().isOne()) {
      return SlotValueEvidence::Neutral;
    }
    return SlotValueEvidence::None;
  }
  if (std::optional<llvm::APInt> Const = detail::evalConstantWord(V)) {
    if (Const->isZero() || Const->isOne()) {
      return SlotValueEvidence::Neutral;
    }
    return SlotValueEvidence::None;
  }
  if (V->getType()->isIntegerTy(1)) {
    return SlotValueEvidence::Evidence;
  }
  if (llvm::isa<llvm::UndefValue, llvm::PoisonValue>(V)) {
    return SlotValueEvidence::None;
  }
  if (std::optional<std::string> ParamType = parameterTypeForIrValue(
          V, Fn, ParameterTypes, ArgumentNames)) {
    if (*ParamType == "bool") {
      return SlotValueEvidence::Evidence;
    }
  }
  if (std::optional<std::string> StorageType =
          storageLoadValueSolidityType(V)) {
    if (*StorageType == "bool") {
      return SlotValueEvidence::Evidence;
    }
  }
  if (const auto *Select = llvm::dyn_cast<llvm::SelectInst>(V)) {
    return combineEvidence(
        classifyBoolEvidence(Select->getTrueValue(), Fn, ParameterTypes,
                             ArgumentNames, Depth + 1),
        classifyBoolEvidence(Select->getFalseValue(), Fn, ParameterTypes,
                             ArgumentNames, Depth + 1));
  }
  if (const auto *Phi = llvm::dyn_cast<llvm::PHINode>(V)) {
    bool SawIncoming = false;
    SlotValueEvidence Acc = SlotValueEvidence::Neutral;
    for (const llvm::Value *Incoming : Phi->incoming_values()) {
      if (Incoming == V) {
        continue;
      }
      SawIncoming = true;
      Acc = combineEvidence(
          Acc, classifyBoolEvidence(Incoming, Fn, ParameterTypes,
                                    ArgumentNames, Depth + 1));
      if (Acc == SlotValueEvidence::None) {
        return Acc;
      }
    }
    return SawIncoming ? Acc : SlotValueEvidence::None;
  }
  if (const auto *Freeze = llvm::dyn_cast<llvm::FreezeInst>(V)) {
    return classifyBoolEvidence(Freeze->getOperand(0), Fn, ParameterTypes,
                                ArgumentNames, Depth + 1);
  }
  if (isBoolValuedIrValue(V, 0)) {
    return SlotValueEvidence::Evidence;
  }
  return SlotValueEvidence::None;
}

const llvm::Value *findReturnSlotSource(const llvm::CallBase &Call,
                                        std::uint64_t SlotByteOffset) {
  if (Call.arg_size() < 3) {
    return nullptr;
  }
  const llvm::Value *BaseInt = Call.getArgOperand(1);
  if (std::optional<llvm::APInt> ReturnOffset =
          constantIntValue(BaseInt)) {
    if (ReturnOffset->getActiveBits() <= 64) {
      const llvm::APInt Target =
          *ReturnOffset + llvm::APInt(ReturnOffset->getBitWidth(),
                                      SlotByteOffset);
      if (const llvm::Value *V = findStoredReturnValue(Call, Target)) {
        return V;
      }
    }
  }
  const llvm::Value *BasePtr = detail::ptrToIntPointerValue(BaseInt);
  if (const llvm::Value *V = detail::findReturnBufferStoreBefore(
          Call, BasePtr, BaseInt, SlotByteOffset, nullptr)) {
    return V;
  }
  if (SlotByteOffset == 0) {
    if (const llvm::Value *V =
            detail::findAllocatedSingleWordReturnValue(Call)) {
      return V;
    }
  }
  return nullptr;
}

namespace {

using DynamicArgBindings =
    std::unordered_map<const llvm::Argument *, const llvm::Value *>;

const llvm::Value *resolveDynamicArg(const llvm::Value *V,
                                     const DynamicArgBindings &Bindings,
                                     unsigned Depth = 0) {
  while (V != nullptr && Depth < 16) {
    const auto *Arg = llvm::dyn_cast<llvm::Argument>(V);
    if (Arg == nullptr) {
      break;
    }
    auto It = Bindings.find(Arg);
    if (It == Bindings.end()) {
      break;
    }
    V = It->second;
    ++Depth;
  }
  return V;
}

std::optional<llvm::APInt>
resolvedDynamicConstant(const llvm::Value *V,
                        const DynamicArgBindings &Bindings,
                        unsigned Depth = 0) {
  V = resolveDynamicArg(V, Bindings);
  if (V == nullptr || !V->getType()->isIntegerTy()) {
    return std::nullopt;
  }
  if (std::optional<llvm::APInt> C = constantIntValue(V)) {
    return C;
  }
  return detail::evalConstantWord(V, Depth);
}

bool isDynamicFreeMemoryPointerLoad(const llvm::Value *V) {
  if (const auto *Load = llvm::dyn_cast_or_null<llvm::LoadInst>(V)) {
    if (std::optional<llvm::APInt> C =
            constantIntToPtrValue(Load->getPointerOperand())) {
      return C->getActiveBits() <= 64 && C->getZExtValue() == 64;
    }
  }
  return false;
}

bool isDynamicBaseMemoryMarker(const llvm::Instruction &I) {
  if (I.isDebugOrPseudoInst() || I.isLifetimeStartOrEnd()) {
    return true;
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I)) {
    const llvm::Function *Callee = Call->getCalledFunction();
    if (Callee != nullptr &&
        (Callee->getName().starts_with("notdec_") ||
         Callee->getName().contains("notdec_"))) {
      return true;
    }
  }
  return false;
}

bool isStoreToDynamicBasePointer(const llvm::Instruction &I) {
  const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&I);
  if (Store == nullptr) {
    return false;
  }
  if (std::optional<llvm::APInt> C =
          constantIntToPtrValue(Store->getPointerOperand())) {
    return C->getActiveBits() <= 64 && C->getZExtValue() == 64;
  }
  return false;
}

bool functionWritesDynamicBasePointer(
    const llvm::Function &Fn, std::set<const llvm::Function *> &Active,
    unsigned Depth);

bool callWritesDynamicBasePointer(
    const llvm::CallBase &Call, std::set<const llvm::Function *> &Active,
    unsigned Depth) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr) {
    return true;
  }
  if (Callee->isDeclaration()) {
    llvm::StringRef Name = Callee->getName();
    if (Name.starts_with("evm_")) {
      // EVM opcode intrinsics that can write EVM memory (and therefore could
      // clobber the free-memory-pointer slot at address 64).  Pure or
      // read-only EVM opcodes cannot.
      return Name.starts_with("evm_mcopy") ||
             Name.starts_with("evm_calldatacopy") ||
             Name.starts_with("evm_codecopy") ||
             Name.starts_with("evm_extcodecopy") ||
             Name.starts_with("evm_returndatacopy") ||
             Name.starts_with("evm_call") ||
             Name.starts_with("evm_delegatecall") ||
             Name.starts_with("evm_staticcall") ||
             Name.starts_with("evm_callcode") ||
             Name.starts_with("evm_create");
    }
    return Call.mayWriteToMemory();
  }
  if (Depth > 10 || Active.size() > 32 || !Active.insert(Callee).second) {
    return false;
  }
  const bool Writes =
      functionWritesDynamicBasePointer(*Callee, Active, Depth + 1);
  Active.erase(Callee);
  return Writes;
}

bool functionWritesDynamicBasePointer(
    const llvm::Function &Fn, std::set<const llvm::Function *> &Active,
    unsigned Depth) {
  if (Depth > 10) {
    return true;
  }
  for (const llvm::BasicBlock &BB : Fn) {
    for (const llvm::Instruction &I : BB) {
      if (isDynamicBaseMemoryMarker(I)) {
        continue;
      }
      if (isStoreToDynamicBasePointer(I)) {
        return true;
      }
      if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I)) {
        if (callWritesDynamicBasePointer(*Call, Active, Depth + 1)) {
          return true;
        }
      }
    }
  }
  return false;
}

bool isInterveningDynamicBaseWrite(const llvm::Instruction &I) {
  if (isDynamicBaseMemoryMarker(I)) {
    return false;
  }
  if (isStoreToDynamicBasePointer(I)) {
    return true;
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I)) {
    std::set<const llvm::Function *> Active;
    return callWritesDynamicBasePointer(*Call, Active, 0);
  }
  return false;
}

bool dynamicBlockDominates(const llvm::BasicBlock *Dom,
                           const llvm::BasicBlock *Node) {
  if (Dom == Node) {
    return true;
  }
  if (Dom == nullptr || Node == nullptr ||
      Dom->getParent() != Node->getParent()) {
    return false;
  }
  const llvm::BasicBlock *Entry = &Node->getParent()->getEntryBlock();
  if (Node == Entry) {
    return false;
  }
  if (Dom == Entry) {
    return true;
  }
  llvm::SmallPtrSet<const llvm::BasicBlock *, 32> Visited;
  std::vector<const llvm::BasicBlock *> Worklist;
  Visited.insert(Entry);
  Worklist.push_back(Entry);
  while (!Worklist.empty()) {
    const llvm::BasicBlock *BB = Worklist.back();
    Worklist.pop_back();
    for (const llvm::BasicBlock *Succ : llvm::successors(BB)) {
      if (Succ == Dom) {
        continue;
      }
      if (Succ == Node) {
        return false;
      }
      if (Visited.insert(Succ).second) {
        Worklist.push_back(Succ);
      }
    }
  }
  return true;
}

bool hasSameBlockDynamicBaseWrite(const llvm::LoadInst *A,
                                  const llvm::LoadInst *B) {
  const llvm::Instruction *First = A;
  const llvm::Instruction *Second = B;
  if (!First->comesBefore(Second)) {
    std::swap(First, Second);
  }
  for (auto It = std::next(First->getIterator());
       It != First->getParent()->end() && &*It != Second; ++It) {
    if (isInterveningDynamicBaseWrite(*It)) {
      return true;
    }
  }
  return false;
}

bool sameFreeMemoryPointerLoadPhase(const llvm::LoadInst *A,
                                    const llvm::LoadInst *B) {
  if (A == B) {
    return true;
  }
  const llvm::BasicBlock *BBA = A->getParent();
  const llvm::BasicBlock *BBB = B->getParent();
  if (BBA == nullptr || BBB == nullptr || BBA->getParent() != BBB->getParent()) {
    return false;
  }
  if (BBA == BBB) {
    return !hasSameBlockDynamicBaseWrite(A, B);
  }
  const llvm::LoadInst *Early = A;
  const llvm::LoadInst *Late = B;
  const llvm::BasicBlock *EarlyBB = BBA;
  const llvm::BasicBlock *LateBB = BBB;
  if (!dynamicBlockDominates(EarlyBB, LateBB)) {
    if (!dynamicBlockDominates(LateBB, EarlyBB)) {
      return false;
    }
    std::swap(Early, Late);
    std::swap(EarlyBB, LateBB);
  }
  // Between two same-phase free-memory-pointer loads there must be no store
  // to address 64 and no memory-writing call (ignoring debug / notdec_*
  // marker instructions).
  for (auto It = std::next(Early->getIterator()); It != EarlyBB->end(); ++It) {
    if (isInterveningDynamicBaseWrite(*It)) {
      return false;
    }
  }
  for (auto It = LateBB->begin(); It != Late->getIterator(); ++It) {
    if (isInterveningDynamicBaseWrite(*It)) {
      return false;
    }
  }
  llvm::SmallPtrSet<const llvm::BasicBlock *, 32> CanReachLate;
  std::vector<const llvm::BasicBlock *> ReverseWorklist;
  CanReachLate.insert(LateBB);
  ReverseWorklist.push_back(LateBB);
  while (!ReverseWorklist.empty()) {
    const llvm::BasicBlock *BB = ReverseWorklist.back();
    ReverseWorklist.pop_back();
    for (const llvm::BasicBlock *Pred : llvm::predecessors(BB)) {
      if (CanReachLate.insert(Pred).second) {
        ReverseWorklist.push_back(Pred);
      }
    }
  }
  llvm::SmallPtrSet<const llvm::BasicBlock *, 32> Visited;
  std::vector<const llvm::BasicBlock *> Worklist;
  for (const llvm::BasicBlock *Succ : llvm::successors(EarlyBB)) {
    if (Succ == nullptr || Succ == LateBB || !CanReachLate.contains(Succ)) {
      continue;
    }
    if (Visited.insert(Succ).second) {
      Worklist.push_back(Succ);
    }
  }
  unsigned Steps = 0;
  while (!Worklist.empty()) {
    if (++Steps > 4096) {
      return false;
    }
    const llvm::BasicBlock *BB = Worklist.back();
    Worklist.pop_back();
    for (const llvm::Instruction &I : *BB) {
      if (isInterveningDynamicBaseWrite(I)) {
        return false;
      }
    }
    for (const llvm::BasicBlock *Succ : llvm::successors(BB)) {
      if (Succ == nullptr || Succ == LateBB || !CanReachLate.contains(Succ)) {
        continue;
      }
      if (Visited.insert(Succ).second) {
        Worklist.push_back(Succ);
      }
    }
  }
  return true;
}

bool hasInterveningFreeMemoryPointerWrite(const llvm::Instruction *Earlier,
                                          const llvm::Instruction *Later) {
  const llvm::BasicBlock *EarlierBB = Earlier->getParent();
  const llvm::BasicBlock *LaterBB = Later->getParent();
  if (EarlierBB == nullptr || LaterBB == nullptr) {
    return true;
  }
  if (EarlierBB == LaterBB) {
    if (!Earlier->comesBefore(Later)) {
      return true;
    }
    for (auto It = std::next(Earlier->getIterator());
         It != EarlierBB->end() && &*It != Later; ++It) {
      if (isInterveningDynamicBaseWrite(*It)) {
        return true;
      }
    }
    return false;
  }
  llvm::SmallPtrSet<const llvm::BasicBlock *, 32> CanReachLater;
  std::vector<const llvm::BasicBlock *> ReverseWorklist;
  CanReachLater.insert(LaterBB);
  ReverseWorklist.push_back(LaterBB);
  while (!ReverseWorklist.empty()) {
    const llvm::BasicBlock *BB = ReverseWorklist.back();
    ReverseWorklist.pop_back();
    for (const llvm::BasicBlock *Pred : llvm::predecessors(BB)) {
      if (CanReachLater.insert(Pred).second) {
        ReverseWorklist.push_back(Pred);
      }
    }
  }
  if (!CanReachLater.contains(EarlierBB)) {
    return true;
  }
  for (auto It = std::next(Earlier->getIterator()); It != EarlierBB->end();
       ++It) {
    if (isInterveningDynamicBaseWrite(*It)) {
      return true;
    }
  }
  for (auto It = LaterBB->begin(); It != Later->getIterator(); ++It) {
    if (isInterveningDynamicBaseWrite(*It)) {
      return true;
    }
  }
  llvm::SmallPtrSet<const llvm::BasicBlock *, 32> Visited;
  std::vector<const llvm::BasicBlock *> Worklist;
  for (const llvm::BasicBlock *Succ : llvm::successors(EarlierBB)) {
    if (Succ == nullptr || Succ == LaterBB || !CanReachLater.contains(Succ)) {
      continue;
    }
    if (Visited.insert(Succ).second) {
      Worklist.push_back(Succ);
    }
  }
  unsigned Steps = 0;
  while (!Worklist.empty()) {
    if (++Steps > 4096) {
      return true;
    }
    const llvm::BasicBlock *BB = Worklist.back();
    Worklist.pop_back();
    for (const llvm::Instruction &I : *BB) {
      if (isInterveningDynamicBaseWrite(I)) {
        return true;
      }
    }
    for (const llvm::BasicBlock *Succ : llvm::successors(BB)) {
      if (Succ == nullptr || Succ == LaterBB || !CanReachLater.contains(Succ)) {
        continue;
      }
      if (Visited.insert(Succ).second) {
        Worklist.push_back(Succ);
      }
    }
  }
  return false;
}

const llvm::Value *stripDynamicBindings(
    const llvm::Value *V, const DynamicArgBindings &Bindings);

bool valueMatchesFreeMemoryPointerAtLoad(
    const llvm::Value *V, const llvm::Function &Fn,
    const llvm::LoadInst *PtrLoad, const DynamicArgBindings &Bindings,
    unsigned Depth);

bool allocaCopiesFreeMemoryPointer(const llvm::LoadInst *Load,
                                   const llvm::LoadInst *PtrLoad,
                                   const DynamicArgBindings &Bindings,
                                   unsigned Depth) {
  if (Load == nullptr || PtrLoad == nullptr || Depth > 8) {
    return false;
  }
  const llvm::Value *Slot =
      Load->getPointerOperand()->stripPointerCasts();
  const auto *Alloca = llvm::dyn_cast<llvm::AllocaInst>(Slot);
  if (Alloca == nullptr || Alloca->getFunction() != PtrLoad->getFunction()) {
    return false;
  }
  bool SawStore = false;
  for (const llvm::User *User : Alloca->users()) {
    const auto *Store = llvm::dyn_cast<llvm::StoreInst>(User);
    if (Store == nullptr ||
        Store->getPointerOperand()->stripPointerCasts() != Alloca) {
      continue;
    }
    SawStore = true;
    if (!valueMatchesFreeMemoryPointerAtLoad(Store->getValueOperand(),
                                             *Alloca->getFunction(), PtrLoad,
                                             Bindings, Depth + 1)) {
      return false;
    }
  }
  return SawStore;
}

bool valueMatchesFreeMemoryPointerAtLoad(
    const llvm::Value *V, const llvm::Function &Fn,
    const llvm::LoadInst *PtrLoad, const DynamicArgBindings &Bindings,
    unsigned Depth) {
  if (V == nullptr || Depth > 8) {
    return false;
  }
  V = stripDynamicBindings(V, Bindings);
  if (V == PtrLoad) {
    return true;
  }
  if (isDynamicFreeMemoryPointerLoad(V)) {
    const auto *Load = llvm::cast<llvm::LoadInst>(V);
    if (Load->getFunction() != PtrLoad->getFunction()) {
      return false;
    }
    return !hasInterveningFreeMemoryPointerWrite(Load, PtrLoad);
  }
  if (const auto *Load = llvm::dyn_cast<llvm::LoadInst>(V)) {
    if (allocaCopiesFreeMemoryPointer(Load, PtrLoad, Bindings, Depth + 1)) {
      return true;
    }
  }
  // A value explicitly stored to address 64 right before reaching PtrLoad is
  // the current free-memory-pointer word as well.
  for (const llvm::BasicBlock &BB : Fn) {
    for (const llvm::Instruction &I : BB) {
      const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&I);
      if (Store == nullptr || !isStoreToDynamicBasePointer(*Store)) {
        continue;
      }
      const llvm::Value *Stored =
          stripDynamicBindings(Store->getValueOperand(), Bindings);
      if (Stored != V) {
        continue;
      }
      if (!hasInterveningFreeMemoryPointerWrite(Store, PtrLoad)) {
        return true;
      }
    }
  }
  return false;
}

bool sameDynamicBufferBase(const llvm::Value *A, const llvm::Value *B,
                           const DynamicArgBindings &Bindings,
                           unsigned Depth = 0) {
  A = resolveDynamicArg(A, Bindings);
  B = resolveDynamicArg(B, Bindings);
  if (A == nullptr || B == nullptr || Depth > 12) {
    return false;
  }
  if (A == B) {
    return true;
  }
  if (const auto *LA = llvm::dyn_cast<llvm::LoadInst>(A)) {
    if (isDynamicFreeMemoryPointerLoad(B) &&
        allocaCopiesFreeMemoryPointer(
            LA, llvm::cast<llvm::LoadInst>(B), Bindings, Depth + 1)) {
      return true;
    }
  }
  if (const auto *LB = llvm::dyn_cast<llvm::LoadInst>(B)) {
    if (isDynamicFreeMemoryPointerLoad(A) &&
        allocaCopiesFreeMemoryPointer(
            LB, llvm::cast<llvm::LoadInst>(A), Bindings, Depth + 1)) {
      return true;
    }
  }
  if (isDynamicFreeMemoryPointerLoad(A) &&
      isDynamicFreeMemoryPointerLoad(B)) {
    return sameFreeMemoryPointerLoadPhase(
        llvm::cast<llvm::LoadInst>(A), llvm::cast<llvm::LoadInst>(B));
  }
  if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(A)) {
    return sameDynamicBufferBase(ITP->getOperand(0), B, Bindings, Depth + 1);
  }
  if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(B)) {
    return sameDynamicBufferBase(A, ITP->getOperand(0), Bindings, Depth + 1);
  }
  if (const auto *PTI = llvm::dyn_cast<llvm::PtrToIntInst>(A)) {
    return sameDynamicBufferBase(PTI->getOperand(0), B, Bindings, Depth + 1);
  }
  if (const auto *PTI = llvm::dyn_cast<llvm::PtrToIntInst>(B)) {
    return sameDynamicBufferBase(A, PTI->getOperand(0), Bindings, Depth + 1);
  }
  if (const auto *CE = llvm::dyn_cast<llvm::ConstantExpr>(A)) {
    if ((CE->getOpcode() == llvm::Instruction::IntToPtr ||
         CE->getOpcode() == llvm::Instruction::PtrToInt) &&
        CE->getNumOperands() == 1) {
      return sameDynamicBufferBase(CE->getOperand(0), B, Bindings, Depth + 1);
    }
  }
  if (const auto *CE = llvm::dyn_cast<llvm::ConstantExpr>(B)) {
    if ((CE->getOpcode() == llvm::Instruction::IntToPtr ||
         CE->getOpcode() == llvm::Instruction::PtrToInt) &&
        CE->getNumOperands() == 1) {
      return sameDynamicBufferBase(A, CE->getOperand(0), Bindings, Depth + 1);
    }
  }
  return false;
}

std::optional<std::int64_t>
dynamicBufferOffsetFromBase(const llvm::Value *V, const llvm::Value *Base,
                            const DynamicArgBindings &Bindings,
                            unsigned Depth = 0) {
  V = resolveDynamicArg(V, Bindings);
  Base = resolveDynamicArg(Base, Bindings);
  if (V == nullptr || Base == nullptr || Depth > 24) {
    return std::nullopt;
  }
  if (V == Base || sameDynamicBufferBase(V, Base, Bindings)) {
    return std::int64_t{0};
  }
  if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(V)) {
    if (std::optional<std::int64_t> R = dynamicBufferOffsetFromBase(
            ITP->getOperand(0), Base, Bindings, Depth + 1)) {
      return R;
    }
  }
  if (const auto *PTI = llvm::dyn_cast<llvm::PtrToIntInst>(V)) {
    if (std::optional<std::int64_t> R = dynamicBufferOffsetFromBase(
            PTI->getOperand(0), Base, Bindings, Depth + 1)) {
      return R;
    }
  }
  if (const auto *CE = llvm::dyn_cast<llvm::ConstantExpr>(V)) {
    if ((CE->getOpcode() == llvm::Instruction::IntToPtr ||
         CE->getOpcode() == llvm::Instruction::PtrToInt) &&
        CE->getNumOperands() == 1) {
      if (std::optional<std::int64_t> R = dynamicBufferOffsetFromBase(
              CE->getOperand(0), Base, Bindings, Depth + 1)) {
        return R;
      }
    }
  }
  if (const auto *PTI = llvm::dyn_cast<llvm::PtrToIntInst>(Base)) {
    if (std::optional<std::int64_t> R = dynamicBufferOffsetFromBase(
            V, PTI->getOperand(0), Bindings, Depth + 1)) {
      return R;
    }
  }
  if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(Base)) {
    if (std::optional<std::int64_t> R = dynamicBufferOffsetFromBase(
            V, ITP->getOperand(0), Bindings, Depth + 1)) {
      return R;
    }
  }
  if (const auto *CE = llvm::dyn_cast<llvm::ConstantExpr>(Base)) {
    if ((CE->getOpcode() == llvm::Instruction::IntToPtr ||
         CE->getOpcode() == llvm::Instruction::PtrToInt) &&
        CE->getNumOperands() == 1) {
      if (std::optional<std::int64_t> R = dynamicBufferOffsetFromBase(
              V, CE->getOperand(0), Bindings, Depth + 1)) {
        return R;
      }
    }
  }
  if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    if (BO->getOpcode() == llvm::Instruction::Add ||
        BO->getOpcode() == llvm::Instruction::Sub) {
      for (unsigned I = 0; I < 2; ++I) {
        std::optional<llvm::APInt> C =
            resolvedDynamicConstant(BO->getOperand(I), Bindings);
        if (!C.has_value() || C->getActiveBits() > 62) {
          continue;
        }
        std::optional<std::int64_t> R = dynamicBufferOffsetFromBase(
            BO->getOperand(1 - I), Base, Bindings, Depth + 1);
        if (!R.has_value()) {
          continue;
        }
        std::int64_t Delta = static_cast<std::int64_t>(C->getZExtValue());
        if (BO->getOpcode() == llvm::Instruction::Add) {
          std::int64_t Out = 0;
          if (!__builtin_add_overflow(*R, Delta, &Out)) {
            return Out;
          }
          return std::nullopt;
        }
        if (I == 1) {
          std::int64_t Out = 0;
          if (!__builtin_sub_overflow(*R, Delta, &Out)) {
            return Out;
          }
          return std::nullopt;
        }
      }
    }
  }
  return std::nullopt;
}

bool dynamicValueDependsOn(
    const llvm::Value *V, const llvm::Value *Base,
    const DynamicArgBindings &Bindings,
    llvm::SmallPtrSetImpl<const llvm::Value *> &Visited, unsigned Depth = 0) {
  V = resolveDynamicArg(V, Bindings);
  if (V == nullptr || Depth > 24 || !Visited.insert(V).second) {
    return false;
  }
  if (V == Base || sameDynamicBufferBase(V, Base, Bindings)) {
    return true;
  }
  if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(V)) {
    return dynamicValueDependsOn(ITP->getOperand(0), Base, Bindings, Visited,
                                 Depth + 1);
  }
  if (const auto *PTI = llvm::dyn_cast<llvm::PtrToIntInst>(V)) {
    return dynamicValueDependsOn(PTI->getOperand(0), Base, Bindings, Visited,
                                 Depth + 1);
  }
  if (const auto *CE = llvm::dyn_cast<llvm::ConstantExpr>(V)) {
    if ((CE->getOpcode() == llvm::Instruction::IntToPtr ||
         CE->getOpcode() == llvm::Instruction::PtrToInt) &&
        CE->getNumOperands() == 1) {
      return dynamicValueDependsOn(CE->getOperand(0), Base, Bindings, Visited,
                                   Depth + 1);
    }
  }
  if (const auto *Cast = llvm::dyn_cast<llvm::CastInst>(V)) {
    return dynamicValueDependsOn(Cast->getOperand(0), Base, Bindings, Visited,
                                 Depth + 1);
  }
  if (const auto *Freeze = llvm::dyn_cast<llvm::FreezeInst>(V)) {
    return dynamicValueDependsOn(Freeze->getOperand(0), Base, Bindings, Visited,
                                 Depth + 1);
  }
  if (const auto *Sel = llvm::dyn_cast<llvm::SelectInst>(V)) {
    return dynamicValueDependsOn(Sel->getTrueValue(), Base, Bindings, Visited,
                                 Depth + 1) ||
           dynamicValueDependsOn(Sel->getFalseValue(), Base, Bindings, Visited,
                                 Depth + 1);
  }
  if (const auto *Phi = llvm::dyn_cast<llvm::PHINode>(V)) {
    for (const llvm::Value *Incoming : Phi->incoming_values()) {
      if (Incoming != V &&
          dynamicValueDependsOn(Incoming, Base, Bindings, Visited,
                                Depth + 1)) {
        return true;
      }
    }
    return false;
  }
  if (const auto *Load = llvm::dyn_cast<llvm::LoadInst>(V)) {
    // demoteSSA lowers loop-carried pointers into stack slots before the
    // Solidity reader runs; follow the stores to the slot so helper arguments
    // and return end pointers derived from the buffer base stay visible.
    const llvm::Value *Slot =
        Load->getPointerOperand()->stripPointerCasts();
    if (const auto *Alloca = llvm::dyn_cast<llvm::AllocaInst>(Slot)) {
      for (const llvm::User *User : Alloca->users()) {
        const auto *Store = llvm::dyn_cast<llvm::StoreInst>(User);
        if (Store == nullptr ||
            Store->getPointerOperand()->stripPointerCasts() != Alloca) {
          continue;
        }
        if (dynamicValueDependsOn(Store->getValueOperand(), Base, Bindings,
                                  Visited, Depth + 1)) {
          return true;
        }
      }
    }
    return false;
  }
  if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    if (BO->getOpcode() == llvm::Instruction::Add ||
        BO->getOpcode() == llvm::Instruction::Sub ||
        BO->getOpcode() == llvm::Instruction::Mul ||
        BO->getOpcode() == llvm::Instruction::And ||
        BO->getOpcode() == llvm::Instruction::Or ||
        BO->getOpcode() == llvm::Instruction::Xor ||
        BO->getOpcode() == llvm::Instruction::Shl ||
        BO->getOpcode() == llvm::Instruction::LShr ||
        BO->getOpcode() == llvm::Instruction::AShr) {
      return dynamicValueDependsOn(BO->getOperand(0), Base, Bindings, Visited,
                                   Depth + 1) ||
             dynamicValueDependsOn(BO->getOperand(1), Base, Bindings, Visited,
                                   Depth + 1);
    }
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V)) {
    for (unsigned A = 0; A < Call->arg_size(); ++A) {
      if (dynamicValueDependsOn(Call->getArgOperand(A), Base, Bindings,
                                Visited, Depth + 1)) {
        return true;
      }
    }
  }
  return false;
}

DynamicArgBindings bindDynamicCallArgs(const llvm::Function &Callee,
                                       const llvm::CallBase &Call,
                                       const DynamicArgBindings &Caller) {
  // Keep ancestor bindings so nested outlined helpers can resolve arguments
  // that reference the caller's own formals (e.g. a helper forwards
  // `base + 32` into a second helper that stores the length word).
  DynamicArgBindings Result = Caller;
  std::size_t Count = std::min<std::size_t>(
      Callee.arg_size(), static_cast<std::size_t>(Call.arg_size()));
  for (std::size_t I = 0; I < Count; ++I) {
    Result[Callee.getArg(I)] =
        resolveDynamicArg(Call.getArgOperand(static_cast<unsigned>(I)), Caller);
  }
  return Result;
}

void collectDynamicReachableBlocks(
    const llvm::Function &Fn,
    llvm::SmallPtrSetImpl<const llvm::BasicBlock *> &Out) {
  if (Fn.empty()) {
    return;
  }
  llvm::SmallVector<const llvm::BasicBlock *, 32> Worklist;
  const llvm::BasicBlock *Entry = &Fn.getEntryBlock();
  Out.insert(Entry);
  Worklist.push_back(Entry);
  while (!Worklist.empty()) {
    const llvm::BasicBlock *BB = Worklist.pop_back_val();
    const llvm::Instruction *Term = BB->getTerminator();
    if (Term == nullptr) {
      continue;
    }
    for (unsigned I = 0; I < Term->getNumSuccessors(); ++I) {
      const llvm::BasicBlock *Succ = Term->getSuccessor(I);
      if (Succ != nullptr && Out.insert(Succ).second) {
        Worklist.push_back(Succ);
      }
    }
  }
}

struct DynamicSiteEvidence {
  bool BaseFound = false;
  bool Header32 = false;
  bool Offset0Non32 = false;
  bool HasLengthStore = false;
  bool HasBytePadding = false;
  bool LengthMatchesPadding = false;
  bool HasArrayStride = false;
  bool HasStorageDecodeEvidence = false;
  bool HasDynamicByteCopy = false;
  bool HasFixedFieldWrites = false;
  bool SawOffset64Store = false;
  bool SawOffset96Store = false;
  std::vector<const llvm::Value *> LengthStoreValues;
  std::vector<const llvm::Value *> PaddingLengthValues;
};

constexpr unsigned DynamicEvidenceBudget = 2048;

bool functionHasStorageDecodeIntrinsic(const llvm::Function &Fn) {
  llvm::SmallPtrSet<const llvm::BasicBlock *, 32> Reachable;
  collectDynamicReachableBlocks(Fn, Reachable);
  for (const llvm::BasicBlock *BB : Reachable) {
    for (const llvm::Instruction &I : *BB) {
      const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
      if (Call == nullptr) {
        continue;
      }
      const llvm::Function *Callee = Call->getCalledFunction();
      if (Callee == nullptr) {
        continue;
      }
      llvm::StringRef Name = Callee->getName();
      if (Name.starts_with("evm.storage.bytes") ||
          Name.starts_with("evm.storage.string") ||
          Name.contains("storage_bytes_encoding")) {
        return true;
      }
    }
  }
  return false;
}

void walkDynamicBufferWrites(
    const llvm::Function &Fn, const DynamicArgBindings &Bindings,
    const llvm::Value *Base, DynamicSiteEvidence &Evidence, unsigned Depth,
    std::set<const llvm::Function *> &Active, unsigned &Budget) {
  if (Depth > 10 || !Active.insert(&Fn).second) {
    return;
  }
  if (functionHasStorageDecodeIntrinsic(Fn)) {
    Evidence.HasStorageDecodeEvidence = true;
  }
  llvm::SmallPtrSet<const llvm::BasicBlock *, 32> Reachable;
  collectDynamicReachableBlocks(Fn, Reachable);
  bool Exhausted = false;
  for (const llvm::BasicBlock *BB : Reachable) {
    for (const llvm::Instruction &I : *BB) {
      if (Budget == 0) {
        Exhausted = true;
        break;
      }
      --Budget;
      if (const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&I)) {
        const llvm::Value *Ptr = Store->getPointerOperand();
        std::optional<std::int64_t> Offset =
            dynamicBufferOffsetFromBase(Ptr, Base, Bindings);
        if (Offset.has_value()) {
          if (*Offset == 0) {
            std::optional<llvm::APInt> C =
                resolvedDynamicConstant(Store->getValueOperand(), Bindings);
            if (C.has_value() && C->getActiveBits() <= 64 &&
                C->getZExtValue() == 32) {
              Evidence.Header32 = true;
            } else {
              Evidence.Offset0Non32 = true;
            }
          } else if (*Offset == 32) {
            Evidence.HasLengthStore = true;
            Evidence.LengthStoreValues.push_back(
                resolveDynamicArg(Store->getValueOperand(), Bindings));
          } else if (*Offset == 64) {
            // Single dynamic string/bytes data body: a constant word or a
            // zeroed tail word at offset 64 is legitimate data, not a fixed
            // struct field.
            Evidence.SawOffset64Store = true;
          } else if (*Offset >= 96) {
            Evidence.SawOffset96Store = true;
            Evidence.HasFixedFieldWrites = true;
          } else if (*Offset > 32) {
            Evidence.HasFixedFieldWrites = true;
          }
        } else {
          llvm::SmallPtrSet<const llvm::Value *, 16> Visited;
          if (dynamicValueDependsOn(Ptr, Base, Bindings, Visited)) {
            Evidence.HasDynamicByteCopy = true;
          }
        }
        continue;
      }
      const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
      if (Call == nullptr) {
        continue;
      }
      const llvm::Function *Callee = Call->getCalledFunction();
      if (Callee == nullptr) {
        continue;
      }
      llvm::StringRef Name = Callee->getName();
      if (Name == "evm_mcopy" || Name.starts_with("llvm.memcpy") ||
          Name.starts_with("llvm.memmove")) {
        for (unsigned A = 0; A < Call->arg_size(); ++A) {
          llvm::SmallPtrSet<const llvm::Value *, 16> Visited;
          if (dynamicValueDependsOn(Call->getArgOperand(A), Base, Bindings,
                                    Visited)) {
            Evidence.HasDynamicByteCopy = true;
            break;
          }
        }
        continue;
      }
      if (Callee->isDeclaration() || Name.starts_with("notdec_") ||
          Name.starts_with("llvm.") || Name == "calloc" ||
          Name == "calloc_unbounded" || Name.starts_with("evm_") ||
          Name.contains("evm.storage")) {
        continue;
      }
      bool BaseRelated = false;
      for (unsigned A = 0; A < Call->arg_size(); ++A) {
        const llvm::Value *Arg = Call->getArgOperand(A);
        if (dynamicBufferOffsetFromBase(Arg, Base, Bindings).has_value() ||
            sameDynamicBufferBase(Arg, Base, Bindings)) {
          BaseRelated = true;
          break;
        }
      }
      if (!BaseRelated) {
        continue;
      }
      DynamicArgBindings CalleeBindings =
          bindDynamicCallArgs(*Callee, *Call, Bindings);
      walkDynamicBufferWrites(*Callee, CalleeBindings, Base, Evidence,
                              Depth + 1, Active, Budget);
      if (Budget == 0) {
        Exhausted = true;
        break;
      }
    }
    if (Exhausted) {
      break;
    }
  }
  Active.erase(&Fn);
}

const llvm::Value *stripDynamicBindings(
    const llvm::Value *V, const DynamicArgBindings &Bindings) {
  V = resolveDynamicArg(V, Bindings);
  for (unsigned Depth = 0; V != nullptr && Depth < 8; ++Depth) {
    if (const auto *Cast = llvm::dyn_cast<llvm::CastInst>(V)) {
      V = resolveDynamicArg(Cast->getOperand(0), Bindings);
      continue;
    }
    if (const auto *Freeze = llvm::dyn_cast<llvm::FreezeInst>(V)) {
      V = resolveDynamicArg(Freeze->getOperand(0), Bindings);
      continue;
    }
    break;
  }
  return V;
}

bool resolvedDynamicIsConstant(const llvm::Value *V,
                               const DynamicArgBindings &Bindings,
                               std::uint64_t Expected) {
  std::optional<llvm::APInt> C = resolvedDynamicConstant(V, Bindings);
  return C.has_value() && C->getActiveBits() <= 64 &&
         C->getZExtValue() == Expected;
}

const llvm::Value *asStorageSloadValue(const llvm::Value *V,
                                       const DynamicArgBindings &Bindings) {
  V = stripDynamicBindings(V, Bindings);
  const auto *Call = llvm::dyn_cast_or_null<llvm::CallBase>(V);
  if (Call == nullptr) {
    return nullptr;
  }
  const llvm::Function *Callee = Call->getCalledFunction();
  if (Callee != nullptr && Callee->getName() == "evm_sload") {
    return V;
  }
  return nullptr;
}

bool valueFeedsBranchCondition(const llvm::Value *V, unsigned Depth = 0) {
  if (V == nullptr || Depth > 4) {
    return false;
  }
  for (const llvm::User *User : V->users()) {
    if (const auto *Br = llvm::dyn_cast<llvm::BranchInst>(User)) {
      if (Br->isConditional() && Br->getCondition() == V) {
        return true;
      }
      continue;
    }
    if (const auto *Cmp = llvm::dyn_cast<llvm::ICmpInst>(User)) {
      if (valueFeedsBranchCondition(Cmp, Depth + 1)) {
        return true;
      }
      continue;
    }
    if (llvm::isa<llvm::CastInst>(User) ||
        llvm::isa<llvm::BinaryOperator>(User)) {
      if (valueFeedsBranchCondition(llvm::cast<llvm::Value>(User), Depth + 1)) {
        return true;
      }
    }
  }
  return false;
}

bool hasSloadAndOneBranch(const llvm::Function &Fn,
                          const DynamicArgBindings &Bindings,
                          const llvm::Value *SloadVal) {
  llvm::SmallPtrSet<const llvm::BasicBlock *, 32> Reachable;
  collectDynamicReachableBlocks(Fn, Reachable);
  auto SameSload = [&](const llvm::Value *V) {
    return stripDynamicBindings(V, Bindings) == SloadVal;
  };
  for (const llvm::BasicBlock *BB : Reachable) {
    for (const llvm::Instruction &I : *BB) {
      const llvm::Value *AndResult = nullptr;
      if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(&I);
          BO != nullptr && BO->getOpcode() == llvm::Instruction::And) {
        if (resolvedDynamicIsConstant(BO->getOperand(0), Bindings, 1) &&
            SameSload(BO->getOperand(1))) {
          AndResult = BO;
        } else if (resolvedDynamicIsConstant(BO->getOperand(1), Bindings, 1) &&
                   SameSload(BO->getOperand(0))) {
          AndResult = BO;
        }
      } else if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I)) {
        const llvm::Function *Callee = Call->getCalledFunction();
        if (Callee != nullptr && Callee->getName() == "evm_and" &&
            Call->arg_size() >= 2) {
          if (resolvedDynamicIsConstant(Call->getArgOperand(0), Bindings, 1) &&
              SameSload(Call->getArgOperand(1))) {
            AndResult = Call;
          } else if (resolvedDynamicIsConstant(Call->getArgOperand(1), Bindings,
                                               1) &&
                     SameSload(Call->getArgOperand(0))) {
            AndResult = Call;
          }
        }
      }
      if (AndResult != nullptr && valueFeedsBranchCondition(AndResult)) {
        return true;
      }
    }
  }
  return false;
}

const llvm::Value *matchRightShiftByOne(
    const llvm::Value *V, const DynamicArgBindings &Bindings) {
  if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    if ((BO->getOpcode() == llvm::Instruction::LShr ||
         BO->getOpcode() == llvm::Instruction::AShr) &&
        resolvedDynamicIsConstant(BO->getOperand(1), Bindings, 1)) {
      return BO->getOperand(0);
    }
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V)) {
    const llvm::Function *Callee = Call->getCalledFunction();
    if (Callee != nullptr && Call->arg_size() >= 2 &&
        (Callee->getName() == "evm_shr" ||
         Callee->getName() == "evm_sar")) {
      for (unsigned I = 0; I < 2; ++I) {
        if (resolvedDynamicIsConstant(Call->getArgOperand(I), Bindings, 1)) {
          return Call->getArgOperand(1 - I);
        }
      }
    }
  }
  return nullptr;
}

const llvm::Value *storageSloadDecodedData(
    const llvm::Value *V, const DynamicArgBindings &Bindings) {
  const llvm::Value *Data = matchRightShiftByOne(V, Bindings);
  if (Data == nullptr) {
    return nullptr;
  }
  if (asStorageSloadValue(Data, Bindings) == nullptr) {
    return nullptr;
  }
  return Data;
}

bool isStorageDecodedValue(const llvm::Value *V, const llvm::Function &Fn,
                           const DynamicArgBindings &Bindings,
                           llvm::SmallPtrSetImpl<const llvm::Value *> &Visited,
                           unsigned Depth) {
  V = stripDynamicBindings(V, Bindings);
  if (V == nullptr || Depth > 12 || !Visited.insert(V).second) {
    return false;
  }
  if (const llvm::Value *Data = storageSloadDecodedData(V, Bindings)) {
    if (hasSloadAndOneBranch(Fn, Bindings,
                             asStorageSloadValue(Data, Bindings))) {
      return true;
    }
  }
  if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    return isStorageDecodedValue(BO->getOperand(0), Fn, Bindings, Visited,
                                 Depth + 1) ||
           isStorageDecodedValue(BO->getOperand(1), Fn, Bindings, Visited,
                                 Depth + 1);
  }
  if (const auto *Phi = llvm::dyn_cast<llvm::PHINode>(V)) {
    for (const llvm::Value *Incoming : Phi->incoming_values()) {
      if (isStorageDecodedValue(Incoming, Fn, Bindings, Visited, Depth + 1)) {
        return true;
      }
    }
    return false;
  }
  if (const auto *Sel = llvm::dyn_cast<llvm::SelectInst>(V)) {
    return isStorageDecodedValue(Sel->getTrueValue(), Fn, Bindings, Visited,
                                 Depth + 1) ||
           isStorageDecodedValue(Sel->getFalseValue(), Fn, Bindings, Visited,
                                 Depth + 1);
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V)) {
    const llvm::Function *Callee = Call->getCalledFunction();
    if (Callee == nullptr || Callee->isDeclaration() ||
        Callee->getName().starts_with("notdec_") ||
        Callee->getName().starts_with("llvm.") ||
        Callee->getName().starts_with("evm_")) {
      return false;
    }
    DynamicArgBindings CalleeBindings =
        bindDynamicCallArgs(*Callee, *Call, Bindings);
    llvm::SmallPtrSet<const llvm::BasicBlock *, 32> Reachable;
    collectDynamicReachableBlocks(*Callee, Reachable);
    for (const llvm::BasicBlock *BB : Reachable) {
      for (const llvm::Instruction &I : *BB) {
        const auto *Ret = llvm::dyn_cast<llvm::ReturnInst>(&I);
        if (Ret == nullptr || Ret->getReturnValue() == nullptr) {
          continue;
        }
        if (isStorageDecodedValue(Ret->getReturnValue(), *Callee,
                                  CalleeBindings, Visited, Depth + 1)) {
          return true;
        }
      }
    }
  }
  return false;
}

const llvm::Value *storagePointerBaseInt(const llvm::Value *V) {
  V = stripDynamicBindings(V, DynamicArgBindings{});
  for (unsigned Depth = 0; V != nullptr && Depth < 8; ++Depth) {
    if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(V)) {
      return ITP->getOperand(0);
    }
    if (llvm::isa<llvm::CastInst>(V)) {
      V = llvm::cast<llvm::CastInst>(V)->getOperand(0);
      continue;
    }
    if (const auto *CE = llvm::dyn_cast<llvm::ConstantExpr>(V);
        CE != nullptr && CE->getOpcode() == llvm::Instruction::IntToPtr &&
        CE->getNumOperands() == 1) {
      return CE->getOperand(0);
    }
    break;
  }
  return V;
}

bool sameStoragePointer(const llvm::Value *A, const llvm::Value *B) {
  if (A == B) {
    return true;
  }
  const llvm::Value *BA = storagePointerBaseInt(A);
  const llvm::Value *BB = storagePointerBaseInt(B);
  return BA != nullptr && BA == BB;
}

bool valueDerivesFromStorageDecode(
    const llvm::Value *V, const llvm::Function &Fn,
    const DynamicArgBindings &Bindings,
    llvm::SmallPtrSetImpl<const llvm::Value *> &Visited, unsigned Depth) {
  V = stripDynamicBindings(V, Bindings);
  if (V == nullptr || Depth > 12) {
    return false;
  }
  {
    llvm::SmallPtrSet<const llvm::Value *, 32> DecodeVisited;
    if (isStorageDecodedValue(V, Fn, Bindings, DecodeVisited, Depth)) {
      return true;
    }
  }
  if (!Visited.insert(V).second) {
    return false;
  }
  if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    return valueDerivesFromStorageDecode(BO->getOperand(0), Fn, Bindings,
                                         Visited, Depth + 1) ||
           valueDerivesFromStorageDecode(BO->getOperand(1), Fn, Bindings,
                                         Visited, Depth + 1);
  }
  if (const auto *Phi = llvm::dyn_cast<llvm::PHINode>(V)) {
    for (const llvm::Value *Incoming : Phi->incoming_values()) {
      if (valueDerivesFromStorageDecode(Incoming, Fn, Bindings, Visited,
                                        Depth + 1)) {
        return true;
      }
    }
    return false;
  }
  if (const auto *Sel = llvm::dyn_cast<llvm::SelectInst>(V)) {
    return valueDerivesFromStorageDecode(Sel->getTrueValue(), Fn, Bindings,
                                         Visited, Depth + 1) ||
           valueDerivesFromStorageDecode(Sel->getFalseValue(), Fn, Bindings,
                                         Visited, Depth + 1);
  }
  if (const auto *Load = llvm::dyn_cast<llvm::LoadInst>(V)) {
    const llvm::Value *Ptr = Load->getPointerOperand();
    llvm::SmallPtrSet<const llvm::BasicBlock *, 32> Reachable;
    collectDynamicReachableBlocks(Fn, Reachable);
    for (const llvm::BasicBlock *BB : Reachable) {
      for (const llvm::Instruction &I : *BB) {
        const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&I);
        if (Store == nullptr ||
            !sameStoragePointer(Store->getPointerOperand(), Ptr)) {
          continue;
        }
        if (valueDerivesFromStorageDecode(Store->getValueOperand(), Fn,
                                          Bindings, Visited, Depth + 1)) {
          return true;
        }
      }
    }
    // Follow a pointer returned from a helper (the helper may have written
    // the decoded length through the returned cursor).
    const llvm::Value *BaseInt = storagePointerBaseInt(Ptr);
    const auto *Call = llvm::dyn_cast_or_null<llvm::CallBase>(BaseInt);
    if (Call != nullptr) {
      const llvm::Function *Callee = Call->getCalledFunction();
      if (Callee != nullptr && !Callee->isDeclaration() && Callee != &Fn) {
        DynamicArgBindings CalleeBindings =
            bindDynamicCallArgs(*Callee, *Call, Bindings);
        llvm::SmallPtrSet<const llvm::BasicBlock *, 32> CalleeReachable;
        collectDynamicReachableBlocks(*Callee, CalleeReachable);
        for (const llvm::BasicBlock *BB : CalleeReachable) {
          for (const llvm::Instruction &I : *BB) {
            const auto *Ret = llvm::dyn_cast<llvm::ReturnInst>(&I);
            if (Ret == nullptr || Ret->getReturnValue() == nullptr) {
              continue;
            }
            const llvm::Value *RV =
                stripDynamicBindings(Ret->getReturnValue(), CalleeBindings);
            for (const llvm::BasicBlock *StoreBB : CalleeReachable) {
              for (const llvm::Instruction &SI : *StoreBB) {
                const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&SI);
                if (Store == nullptr) {
                  continue;
                }
                const llvm::Value *StoreBase =
                    storagePointerBaseInt(Store->getPointerOperand());
                if (stripDynamicBindings(StoreBase, CalleeBindings) != RV) {
                  continue;
                }
                if (valueDerivesFromStorageDecode(Store->getValueOperand(),
                                                  *Callee, CalleeBindings,
                                                  Visited, Depth + 1)) {
                  return true;
                }
              }
            }
          }
        }
      }
    }
    return false;
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V)) {
    const llvm::Function *Callee = Call->getCalledFunction();
    if (Callee == nullptr || Callee->isDeclaration() ||
        Callee->getName().starts_with("notdec_") ||
        Callee->getName().starts_with("llvm.") ||
        Callee->getName().starts_with("evm_")) {
      return false;
    }
    DynamicArgBindings CalleeBindings =
        bindDynamicCallArgs(*Callee, *Call, Bindings);
    llvm::SmallPtrSet<const llvm::BasicBlock *, 32> Reachable;
    collectDynamicReachableBlocks(*Callee, Reachable);
    for (const llvm::BasicBlock *BB : Reachable) {
      for (const llvm::Instruction &I : *BB) {
        const auto *Ret = llvm::dyn_cast<llvm::ReturnInst>(&I);
        if (Ret == nullptr || Ret->getReturnValue() == nullptr) {
          continue;
        }
        if (valueDerivesFromStorageDecode(Ret->getReturnValue(), *Callee,
                                          CalleeBindings, Visited,
                                          Depth + 1)) {
          return true;
        }
      }
    }
  }
  return false;
}

struct DynamicEndFacts {
  bool HasBytePadding = false;
  bool HasArrayStride = false;
  std::vector<const llvm::Value *> PaddingLengthValues;
};

std::optional<const llvm::Value *>
matchDynamicAdd31(const llvm::Value *V, const DynamicArgBindings &Bindings,
                  unsigned Depth = 0) {
  V = resolveDynamicArg(V, Bindings);
  if (V == nullptr || Depth > 8) {
    return std::nullopt;
  }
  if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    if (BO->getOpcode() == llvm::Instruction::Add) {
      for (unsigned I = 0; I < 2; ++I) {
        std::optional<llvm::APInt> C =
            resolvedDynamicConstant(BO->getOperand(I), Bindings);
        if (C.has_value() && C->getActiveBits() <= 64 &&
            C->getZExtValue() == 31) {
          return resolveDynamicArg(BO->getOperand(1 - I), Bindings);
        }
      }
    }
  }
  return std::nullopt;
}

bool isDynamicRoundUp32Mask(const llvm::APInt &Mask) {
  if (Mask.getBitWidth() < 5) {
    return false;
  }
  llvm::APInt Expected = llvm::APInt::getHighBitsSet(Mask.getBitWidth(),
                                                    Mask.getBitWidth() - 5);
  return Mask == Expected;
}

std::optional<const llvm::Value *>
matchDynamicDiv32(const llvm::Value *V, const DynamicArgBindings &Bindings,
                  unsigned Depth = 0) {
  V = resolveDynamicArg(V, Bindings);
  if (V == nullptr || Depth > 8) {
    return std::nullopt;
  }
  if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    if (BO->getOpcode() == llvm::Instruction::UDiv ||
        BO->getOpcode() == llvm::Instruction::SDiv) {
      std::optional<llvm::APInt> C =
          resolvedDynamicConstant(BO->getOperand(1), Bindings);
      if (C.has_value() && C->getActiveBits() <= 64 &&
          C->getZExtValue() == 32) {
        return matchDynamicAdd31(BO->getOperand(0), Bindings, Depth + 1);
      }
    }
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V)) {
    const llvm::Function *Callee = Call->getCalledFunction();
    if (Callee != nullptr && Callee->getName() == "evm_div") {
      for (unsigned A = 0; A < Call->arg_size(); ++A) {
        std::optional<llvm::APInt> C =
            resolvedDynamicConstant(Call->getArgOperand(A), Bindings);
        if (!C.has_value() || C->getActiveBits() > 64 ||
            C->getZExtValue() != 32) {
          continue;
        }
        for (unsigned B = 0; B < Call->arg_size(); ++B) {
          if (B == A || !Call->getArgOperand(B)->getType()->isIntegerTy()) {
            continue;
          }
          if (auto X = matchDynamicAdd31(Call->getArgOperand(B), Bindings,
                                         Depth + 1)) {
            return X;
          }
        }
      }
    }
  }
  return std::nullopt;
}

std::optional<const llvm::Value *>
matchDynamicRoundUp32(const llvm::Value *V,
                      const DynamicArgBindings &Bindings,
                      unsigned Depth = 0) {
  V = resolveDynamicArg(V, Bindings);
  if (V == nullptr || Depth > 12) {
    return std::nullopt;
  }
  if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    if (BO->getOpcode() == llvm::Instruction::And) {
      for (unsigned I = 0; I < 2; ++I) {
        std::optional<llvm::APInt> C =
            resolvedDynamicConstant(BO->getOperand(I), Bindings);
        if (C.has_value() && isDynamicRoundUp32Mask(*C)) {
          if (auto X = matchDynamicAdd31(BO->getOperand(1 - I), Bindings,
                                         Depth + 1)) {
            return X;
          }
        }
      }
    }
    if (BO->getOpcode() == llvm::Instruction::Mul) {
      for (unsigned I = 0; I < 2; ++I) {
        std::optional<llvm::APInt> C =
            resolvedDynamicConstant(BO->getOperand(I), Bindings);
        if (!C.has_value() || C->getActiveBits() > 64 ||
            C->getZExtValue() != 32) {
          continue;
        }
        if (auto D = matchDynamicDiv32(BO->getOperand(1 - I), Bindings,
                                       Depth + 1)) {
          return *D;
        }
      }
    }
    if (BO->getOpcode() == llvm::Instruction::Shl) {
      std::optional<llvm::APInt> Shift =
          resolvedDynamicConstant(BO->getOperand(1), Bindings);
      if (Shift.has_value() && Shift->getActiveBits() <= 64 &&
          Shift->getZExtValue() == 5) {
        if (auto D = matchDynamicDiv32(BO->getOperand(0), Bindings,
                                       Depth + 1)) {
          return *D;
        }
      }
    }
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V)) {
    const llvm::Function *Callee = Call->getCalledFunction();
    if (Callee == nullptr) {
      return std::nullopt;
    }
    if (Callee->getName() == "evm_mul") {
      for (unsigned A = 0; A < Call->arg_size(); ++A) {
        std::optional<llvm::APInt> C =
            resolvedDynamicConstant(Call->getArgOperand(A), Bindings);
        if (!C.has_value() || C->getActiveBits() > 64 ||
            C->getZExtValue() != 32) {
          continue;
        }
        for (unsigned B = 0; B < Call->arg_size(); ++B) {
          if (B == A || !Call->getArgOperand(B)->getType()->isIntegerTy()) {
            continue;
          }
          if (auto D = matchDynamicDiv32(Call->getArgOperand(B), Bindings,
                                         Depth + 1)) {
            return *D;
          }
        }
      }
    }
    if (Callee->getName() == "evm_shl" && Call->arg_size() >= 2) {
      std::optional<llvm::APInt> Shift =
          resolvedDynamicConstant(Call->getArgOperand(0), Bindings);
      if (Shift.has_value() && Shift->getActiveBits() <= 64 &&
          Shift->getZExtValue() == 5) {
        if (auto D = matchDynamicDiv32(Call->getArgOperand(1), Bindings,
                                       Depth + 1)) {
          return *D;
        }
      }
    }
  }
  return std::nullopt;
}

std::optional<const llvm::Value *>
matchZeroTailPaddingPair(const llvm::Value *NoPad, const llvm::Value *Padded,
                         const DynamicArgBindings &Bindings) {
  {
    NoPad = resolveDynamicArg(NoPad, Bindings);
    Padded = resolveDynamicArg(Padded, Bindings);
    if (NoPad == nullptr || Padded == nullptr) {
      return std::nullopt;
    }
    // Padded = Add(Sub(NoPad, And(L, 31)), 32) (Add operands commuted).
    const auto *PaddedAdd = llvm::dyn_cast<llvm::BinaryOperator>(Padded);
    if (PaddedAdd == nullptr ||
        PaddedAdd->getOpcode() != llvm::Instruction::Add) {
      return std::nullopt;
    }
    const llvm::Value *SubExpr = nullptr;
    for (unsigned K = 0; K < 2; ++K) {
      if (resolvedDynamicIsConstant(PaddedAdd->getOperand(K), Bindings, 32)) {
        SubExpr =
            resolveDynamicArg(PaddedAdd->getOperand(1 - K), Bindings);
        break;
      }
    }
    if (SubExpr == nullptr) {
      return std::nullopt;
    }
    const auto *SubBO = llvm::dyn_cast<llvm::BinaryOperator>(SubExpr);
    if (SubBO == nullptr ||
        SubBO->getOpcode() != llvm::Instruction::Sub) {
      return std::nullopt;
    }
    if (resolveDynamicArg(SubBO->getOperand(0), Bindings) != NoPad) {
      return std::nullopt;
    }
    const llvm::Value *MaskExpr =
        resolveDynamicArg(SubBO->getOperand(1), Bindings);
    const auto *MaskAnd = llvm::dyn_cast<llvm::BinaryOperator>(MaskExpr);
    if (MaskAnd == nullptr ||
        MaskAnd->getOpcode() != llvm::Instruction::And) {
      return std::nullopt;
    }
    const llvm::Value *Len = nullptr;
    for (unsigned K = 0; K < 2; ++K) {
      if (resolvedDynamicIsConstant(MaskAnd->getOperand(K), Bindings, 31)) {
        Len = resolveDynamicArg(MaskAnd->getOperand(1 - K), Bindings);
        break;
      }
    }
    if (Len == nullptr) {
      return std::nullopt;
    }
    const auto *NoPadAdd = llvm::dyn_cast<llvm::BinaryOperator>(NoPad);
    if (NoPadAdd == nullptr ||
        NoPadAdd->getOpcode() != llvm::Instruction::Add) {
      return std::nullopt;
    }
    bool ContainsLen = false;
    for (unsigned K = 0; K < 2; ++K) {
      if (resolveDynamicArg(NoPadAdd->getOperand(K), Bindings) == Len) {
        ContainsLen = true;
        break;
      }
    }
    if (ContainsLen) {
      return Len;
    }
  }
  return std::nullopt;
}

std::optional<const llvm::Value *>
matchZeroTailPaddingPhi(const llvm::PHINode *Phi,
                        const DynamicArgBindings &Bindings) {
  if (Phi == nullptr || Phi->getNumIncomingValues() != 2) {
    return std::nullopt;
  }
  for (unsigned I = 0; I < 2; ++I) {
    if (auto Len = matchZeroTailPaddingPair(
            Phi->getIncomingValue(I), Phi->getIncomingValue(1 - I), Bindings)) {
      return Len;
    }
  }
  return std::nullopt;
}

void collectDynamicEndFacts(
    const llvm::Value *V, const DynamicArgBindings &Bindings,
    llvm::SmallPtrSetImpl<const llvm::Value *> &Visited,
    DynamicEndFacts &Facts, unsigned Depth,
    std::set<const llvm::Function *> &Active, unsigned &Budget) {
  if (Budget == 0) {
    return;
  }
  --Budget;
  V = resolveDynamicArg(V, Bindings);
  if (V == nullptr || Depth > 12 || !Visited.insert(V).second) {
    return;
  }
  if (std::optional<const llvm::Value *> Len =
          matchDynamicRoundUp32(V, Bindings)) {
    Facts.HasBytePadding = true;
    Facts.PaddingLengthValues.push_back(
        resolveDynamicArg(*Len, Bindings));
    return;
  }
  if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    if (BO->getOpcode() == llvm::Instruction::Shl) {
      std::optional<llvm::APInt> Shift =
          resolvedDynamicConstant(BO->getOperand(1), Bindings);
      if (Shift.has_value() && Shift->getActiveBits() <= 64 &&
          Shift->getZExtValue() == 5) {
        Facts.HasArrayStride = true;
      }
    }
    if (BO->getOpcode() == llvm::Instruction::Mul) {
      for (unsigned I = 0; I < 2; ++I) {
        std::optional<llvm::APInt> C =
            resolvedDynamicConstant(BO->getOperand(I), Bindings);
        if (C.has_value() && C->getActiveBits() <= 64 &&
            C->getZExtValue() == 32) {
          if (!resolvedDynamicConstant(BO->getOperand(1 - I), Bindings)) {
            Facts.HasArrayStride = true;
          }
        }
      }
    }
    if (BO->getOpcode() == llvm::Instruction::Add) {
      for (unsigned I = 0; I < 2; ++I) {
        std::optional<llvm::APInt> C =
            resolvedDynamicConstant(BO->getOperand(I), Bindings);
        if (C.has_value() && C->getActiveBits() <= 64 &&
            C->getZExtValue() == 32 &&
            llvm::isa<llvm::PHINode>(BO->getOperand(1 - I))) {
          Facts.HasArrayStride = true;
        }
      }
    }
    collectDynamicEndFacts(BO->getOperand(0), Bindings, Visited, Facts,
                           Depth + 1, Active, Budget);
    collectDynamicEndFacts(BO->getOperand(1), Bindings, Visited, Facts,
                           Depth + 1, Active, Budget);
    return;
  }
  if (const auto *Cast = llvm::dyn_cast<llvm::CastInst>(V)) {
    collectDynamicEndFacts(Cast->getOperand(0), Bindings, Visited, Facts,
                           Depth + 1, Active, Budget);
    return;
  }
  if (const auto *Freeze = llvm::dyn_cast<llvm::FreezeInst>(V)) {
    collectDynamicEndFacts(Freeze->getOperand(0), Bindings, Visited, Facts,
                           Depth + 1, Active, Budget);
    return;
  }
  if (const auto *Sel = llvm::dyn_cast<llvm::SelectInst>(V)) {
    collectDynamicEndFacts(Sel->getCondition(), Bindings, Visited, Facts,
                           Depth + 1, Active, Budget);
    collectDynamicEndFacts(Sel->getTrueValue(), Bindings, Visited, Facts,
                           Depth + 1, Active, Budget);
    collectDynamicEndFacts(Sel->getFalseValue(), Bindings, Visited, Facts,
                           Depth + 1, Active, Budget);
    return;
  }
  if (const auto *Phi = llvm::dyn_cast<llvm::PHINode>(V)) {
    if (auto Len = matchZeroTailPaddingPhi(Phi, Bindings)) {
      Facts.HasBytePadding = true;
      Facts.PaddingLengthValues.push_back(
          resolveDynamicArg(*Len, Bindings));
      return;
    }
    for (const llvm::Value *Incoming : Phi->incoming_values()) {
      collectDynamicEndFacts(Incoming, Bindings, Visited, Facts, Depth + 1,
                             Active, Budget);
    }
    return;
  }
  if (const auto *Load = llvm::dyn_cast<llvm::LoadInst>(V)) {
    // demoteSSA lowers loop-carried return pointers into a stack slot, so the
    // helper's return value is a load from an alloca.  Follow the stores to
    // that slot to see the initial end pointer and any per-element stride.
    const llvm::Value *Slot =
        Load->getPointerOperand()->stripPointerCasts();
    if (const auto *Alloca = llvm::dyn_cast<llvm::AllocaInst>(Slot)) {
      std::vector<const llvm::Value *> StoredValues;
      for (const llvm::User *User : Alloca->users()) {
        const auto *Store = llvm::dyn_cast<llvm::StoreInst>(User);
        if (Store == nullptr ||
            Store->getPointerOperand()->stripPointerCasts() != Alloca) {
          continue;
        }
        StoredValues.push_back(
            resolveDynamicArg(Store->getValueOperand(), Bindings));
        const llvm::Value *Stored =
            resolveDynamicArg(Store->getValueOperand(), Bindings);
        if (const auto *BO = llvm::dyn_cast<llvm::BinaryOperator>(Stored)) {
          if (BO->getOpcode() == llvm::Instruction::Add) {
            for (unsigned I = 0; I < 2; ++I) {
              std::optional<llvm::APInt> C =
                  resolvedDynamicConstant(BO->getOperand(I), Bindings);
              if (!C.has_value() || C->getActiveBits() > 64 ||
                  C->getZExtValue() == 0 || C->getZExtValue() % 32 != 0) {
                continue;
              }
              if (const auto *OL =
                      llvm::dyn_cast<llvm::LoadInst>(BO->getOperand(1 - I));
                  OL != nullptr &&
                  OL->getPointerOperand()->stripPointerCasts() == Alloca) {
                Facts.HasArrayStride = true;
              }
            }
          }
        }
        collectDynamicEndFacts(Store->getValueOperand(), Bindings, Visited,
                               Facts, Depth + 1, Active, Budget);
      }
      if (StoredValues.size() == 2) {
        for (unsigned I = 0; I < 2; ++I) {
          if (auto Len = matchZeroTailPaddingPair(
                  StoredValues[I], StoredValues[1 - I], Bindings)) {
            Facts.HasBytePadding = true;
            Facts.PaddingLengthValues.push_back(
                resolveDynamicArg(*Len, Bindings));
            break;
          }
        }
      }
    }
    return;
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V)) {
    const llvm::Function *Callee = Call->getCalledFunction();
    if (Callee == nullptr) {
      return;
    }
    llvm::StringRef Name = Callee->getName();
    if (Name == "evm_shl" && Call->arg_size() >= 2) {
      std::optional<llvm::APInt> Shift =
          resolvedDynamicConstant(Call->getArgOperand(0), Bindings);
      if (Shift.has_value() && Shift->getActiveBits() <= 64 &&
          Shift->getZExtValue() == 5) {
        Facts.HasArrayStride = true;
      }
      return;
    }
    if (Name == "evm_mul") {
      for (unsigned A = 0; A < Call->arg_size(); ++A) {
        std::optional<llvm::APInt> C =
            resolvedDynamicConstant(Call->getArgOperand(A), Bindings);
        if (C.has_value() && C->getActiveBits() <= 64 &&
            C->getZExtValue() == 32) {
          Facts.HasArrayStride = true;
          break;
        }
      }
      return;
    }
    if (Name == "evm_add" || Name == "evm_sub" || Name == "evm_div") {
      for (unsigned A = 0; A < Call->arg_size(); ++A) {
        collectDynamicEndFacts(Call->getArgOperand(A), Bindings, Visited, Facts,
                               Depth + 1, Active, Budget);
      }
      return;
    }
    if (Callee->isDeclaration() || Name.starts_with("notdec_") ||
        Name.starts_with("llvm.") || Name.starts_with("evm_")) {
      return;
    }
    if (Depth <= 8 && Active.insert(Callee).second) {
      DynamicArgBindings CalleeBindings =
          bindDynamicCallArgs(*Callee, *Call, Bindings);
      llvm::SmallPtrSet<const llvm::BasicBlock *, 32> Reachable;
      collectDynamicReachableBlocks(*Callee, Reachable);
      for (const llvm::BasicBlock *BB : Reachable) {
        for (const llvm::Instruction &I : *BB) {
          if (const auto *Ret = llvm::dyn_cast<llvm::ReturnInst>(&I)) {
            if (const llvm::Value *RV = Ret->getReturnValue()) {
              llvm::SmallPtrSet<const llvm::Value *, 32> FrameVisited;
              collectDynamicEndFacts(RV, CalleeBindings, FrameVisited, Facts,
                                     Depth + 1, Active, Budget);
            }
          }
        }
      }
      Active.erase(Callee);
    }
  }
}

const llvm::Value *
stripDynamicLengthCasts(const llvm::Value *V,
                        const DynamicArgBindings &Bindings) {
  V = resolveDynamicArg(V, Bindings);
  for (unsigned Depth = 0; V != nullptr && Depth < 8; ++Depth) {
    if (const auto *Cast = llvm::dyn_cast<llvm::CastInst>(V)) {
      V = resolveDynamicArg(Cast->getOperand(0), Bindings);
      continue;
    }
    if (const auto *Freeze = llvm::dyn_cast<llvm::FreezeInst>(V)) {
      V = resolveDynamicArg(Freeze->getOperand(0), Bindings);
      continue;
    }
    break;
  }
  return resolveDynamicArg(V, Bindings);
}

bool sameDynamicLengthLoadValue(const llvm::Value *A, const llvm::Value *B) {
  const auto *LA = llvm::dyn_cast<llvm::LoadInst>(A);
  const auto *LB = llvm::dyn_cast<llvm::LoadInst>(B);
  if (LA == nullptr || LB == nullptr || LA->getParent() != LB->getParent()) {
    return false;
  }
  if (!sameStoragePointer(LA->getPointerOperand(), LB->getPointerOperand())) {
    return false;
  }
  const llvm::LoadInst *Early = LA;
  const llvm::LoadInst *Late = LB;
  if (!Early->comesBefore(Late)) {
    std::swap(Early, Late);
  }
  for (auto It = std::next(Early->getIterator());
       It != Early->getParent()->end() && &*It != Late; ++It) {
    if (const auto *Store = llvm::dyn_cast<llvm::StoreInst>(&*It)) {
      if (sameStoragePointer(Store->getPointerOperand(),
                             Early->getPointerOperand())) {
        return false;
      }
    }
    if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&*It)) {
      std::set<const llvm::Function *> Active;
      if (callWritesDynamicBasePointer(*Call, Active, 0)) {
        return false;
      }
    }
  }
  return true;
}

bool sameDynamicLengthValue(const llvm::Value *A, const llvm::Value *B,
                            const DynamicArgBindings &Bindings) {
  A = stripDynamicLengthCasts(A, Bindings);
  B = stripDynamicLengthCasts(B, Bindings);
  if (A == nullptr || B == nullptr) {
    return false;
  }
  if (A == B) {
    return true;
  }
  if (sameDynamicLengthLoadValue(A, B)) {
    return true;
  }
  std::optional<llvm::APInt> CA = resolvedDynamicConstant(A, Bindings);
  std::optional<llvm::APInt> CB = resolvedDynamicConstant(B, Bindings);
  return CA.has_value() && CB.has_value() && *CA == *CB;
}

void analyzeDynamicReturnSite(const llvm::CallBase &Call,
                              const llvm::Function &F,
                              DynamicSiteEvidence &Evidence) {
  if (Call.arg_size() < 3) {
    return;
  }
  const llvm::Value *Buf = Call.getArgOperand(1);
  const llvm::Value *Len = Call.getArgOperand(2);
  if (Buf == nullptr || Len == nullptr || llvm::isa<llvm::Constant>(Buf)) {
    return;
  }
  const auto *Sub = llvm::dyn_cast<llvm::BinaryOperator>(Len);
  if (Sub == nullptr || Sub->getOpcode() != llvm::Instruction::Sub) {
    return;
  }
  const DynamicArgBindings Empty;
  if (!sameDynamicBufferBase(Sub->getOperand(1), Buf, Empty)) {
    return;
  }
  const llvm::Value *End = Sub->getOperand(0);
  if (End == nullptr || llvm::isa<llvm::Constant>(End)) {
    return;
  }
  llvm::SmallPtrSet<const llvm::Value *, 16> DependsVisited;
  if (!dynamicValueDependsOn(End, Buf, Empty, DependsVisited)) {
    return;
  }
  Evidence.BaseFound = true;
  unsigned Budget = DynamicEvidenceBudget;
  std::set<const llvm::Function *> Active;
  walkDynamicBufferWrites(F, Empty, Buf, Evidence, 0, Active, Budget);
  DynamicEndFacts Facts;
  llvm::SmallPtrSet<const llvm::Value *, 32> EndVisited;
  std::set<const llvm::Function *> EndActive;
  collectDynamicEndFacts(End, Empty, EndVisited, Facts, 0, EndActive, Budget);
  Evidence.HasBytePadding = Facts.HasBytePadding;
  Evidence.HasArrayStride = Facts.HasArrayStride;
  Evidence.PaddingLengthValues = Facts.PaddingLengthValues;
  for (const llvm::Value *PadLen : Evidence.PaddingLengthValues) {
    for (const llvm::Value *Stored : Evidence.LengthStoreValues) {
      if (sameDynamicLengthValue(PadLen, Stored, Empty)) {
        Evidence.LengthMatchesPadding = true;
        break;
      }
    }
    if (Evidence.LengthMatchesPadding) {
      break;
    }
  }
  if (Evidence.SawOffset64Store && Evidence.SawOffset96Store) {
    Evidence.HasFixedFieldWrites = true;
  }
  if (!Evidence.HasStorageDecodeEvidence) {
    for (const llvm::Value *Stored : Evidence.LengthStoreValues) {
      llvm::SmallPtrSet<const llvm::Value *, 32> DecodeVisited;
      if (valueDerivesFromStorageDecode(Stored, F, Empty, DecodeVisited, 0)) {
        Evidence.HasStorageDecodeEvidence = true;
        break;
      }
    }
  }
}

bool isStandardStringReturnName(llvm::StringRef Name) {
  return Name == "name" || Name == "symbol" || Name == "tokenURI" ||
         Name == "baseURI" || Name == "contractURI" || Name == "version" ||
         Name == "uri" || Name == "CLOCK_MODE";
}

} // namespace

std::vector<Parameter> readReturnsWithContext(
    const llvm::Function &F, const StorageSlotMap *StorageSlots,
    const ParameterTypeMap *ParameterTypes,
    const std::vector<std::string> *ArgumentNames,
    const std::string *FunctionName = nullptr, bool AllowDynamic = false) {
  std::vector<const llvm::CallBase *> AllReturnCalls;
  std::vector<std::optional<std::string>> AllReturnKinds;
  std::vector<std::optional<llvm::APInt>> AllReturnLengths;
  bool HasReturndataForward = false;
  bool HasDynamicNonConstSite = false;
  bool AllSitesDynamicNonConst = true;
  for (const llvm::BasicBlock &BB : F) {
    for (const llvm::Instruction &I : BB) {
      const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
      if (Call == nullptr || Call->arg_size() < 3) {
        continue;
      }
      const llvm::Function *Callee = Call->getCalledFunction();
      if (Callee == nullptr || Callee->getName() != "evm_return") {
        continue;
      }
      std::optional<std::string> ReturnKind =
          BodyBuilder::getStringMetadata(I, "notdec.solidity.abi_return");
      std::optional<llvm::APInt> Len =
          constantIntValue(Call->getArgOperand(2));
      bool NonConstLen = !Len.has_value() || Len->ugt(UINT64_MAX);
      if (ReturnKind.has_value() && *ReturnKind == "returndata_forward") {
        HasReturndataForward = true;
      }
      bool DynamicNonConst = ReturnKind.has_value() &&
                             *ReturnKind == "dynamic_candidate" &&
                             NonConstLen;
      if (DynamicNonConst) {
        HasDynamicNonConstSite = true;
      } else {
        AllSitesDynamicNonConst = false;
      }
      AllReturnCalls.push_back(Call);
      AllReturnKinds.push_back(std::move(ReturnKind));
      AllReturnLengths.push_back(Len);
    }
  }
  if (HasReturndataForward) {
    return {};
  }
  if (HasDynamicNonConstSite) {
    bool Eligible =
        AllowDynamic && FunctionName != nullptr && !FunctionName->empty();
    if (Eligible) {
      llvm::StringRef IRName = F.getName();
      if (IRName.starts_with("private_") ||
          IRName.starts_with("public_fallback") ||
          IRName.starts_with("public_receive") ||
          *FunctionName == "fallback" || *FunctionName == "receive") {
        Eligible = false;
      }
    }
    if (Eligible) {
      // The decode helper's runtime fallback executes `return(buf, len)`,
      // which must never terminate an enclosing transaction when the entry is
      // called from a non-dispatcher internal caller.
      for (const llvm::Use &Use : F.uses()) {
        const auto *Call = llvm::dyn_cast<llvm::CallBase>(Use.getUser());
        if (Call == nullptr || Call->getCalledFunction() != &F) {
          continue;
        }
        const llvm::Function *Caller = Call->getFunction();
        if (Caller == nullptr) {
          continue;
        }
        llvm::StringRef CallerName = Caller->getName();
        const bool IsDispatcher =
            CallerName == "main" || CallerName == "public_dispatcher" ||
            CallerName.empty() || CallerName.contains("function_selector");
        if (!IsDispatcher) {
          Eligible = false;
          break;
        }
      }
    }
    if (Eligible && AllSitesDynamicNonConst && !AllReturnCalls.empty()) {
      const bool Whitelist = isStandardStringReturnName(*FunctionName);
      bool AllPositive = true;
      for (const llvm::CallBase *Call : AllReturnCalls) {
        DynamicSiteEvidence Evidence;
        analyzeDynamicReturnSite(*Call, F, Evidence);
        if (std::getenv("NOTDEC_DYNAMIC_RETURN_DEBUG") != nullptr) {
          llvm::errs() << "[dynamic-return] " << F.getName() << " name="
                       << *FunctionName << " wl=" << Whitelist
                       << " base=" << Evidence.BaseFound
                       << " h32=" << Evidence.Header32
                       << " off0bad=" << Evidence.Offset0Non32
                       << " len=" << Evidence.HasLengthStore
                       << " pad=" << Evidence.HasBytePadding
                       << " padmatch=" << Evidence.LengthMatchesPadding
                       << " stride=" << Evidence.HasArrayStride
                       << " storage=" << Evidence.HasStorageDecodeEvidence
                       << " copy=" << Evidence.HasDynamicByteCopy
                       << " fixed=" << Evidence.HasFixedFieldWrites << "\n";
        }
        const bool Negative =
            Evidence.Offset0Non32 || Evidence.HasArrayStride ||
            Evidence.HasFixedFieldWrites;
        const bool PositiveA =
            Evidence.BaseFound && Evidence.Header32 &&
            Evidence.HasLengthStore && Evidence.HasBytePadding &&
            Evidence.LengthMatchesPadding && !Negative;
        const bool PositiveB =
            Evidence.BaseFound && Evidence.HasStorageDecodeEvidence &&
            Evidence.Header32 && Evidence.HasLengthStore &&
            !Negative;
        if (!(PositiveA || PositiveB)) {
          AllPositive = false;
        }
      }
      if (AllPositive) {
        if (Whitelist) {
          return {Parameter{TypeRef{"string"}, "ret0", "memory", false}};
        }
        return {Parameter{TypeRef{"bytes"}, "ret0", "memory", false}};
      }
    }
    return {};
  }

  std::optional<std::uint64_t> StaticReturnBytes;
  std::vector<const llvm::CallBase *> ReturnCalls;
  for (std::size_t Idx = 0; Idx < AllReturnCalls.size(); ++Idx) {
    const llvm::CallBase *Call = AllReturnCalls[Idx];
    const std::optional<std::string> &ReturnKind = AllReturnKinds[Idx];
    std::optional<llvm::APInt> Len = AllReturnLengths[Idx];
      if (ReturnKind.has_value() && *ReturnKind == "returndata_forward") {
        return {};
      }
    if (!Len.has_value() || Len->ugt(UINT64_MAX)) {
      return {};
    }
    std::uint64_t Bytes = Len->getZExtValue();
    if (Bytes == 0 || Bytes % 32 != 0) {
      if (ReturnKind.has_value() && *ReturnKind == "dynamic_candidate") {
        return {};
      }
      continue;
    }
    if (StaticReturnBytes.has_value() && *StaticReturnBytes != Bytes) {
      return {};
    }
    StaticReturnBytes = Bytes;
    ReturnCalls.push_back(Call);
  }
  if (!StaticReturnBytes.has_value()) {
    return {};
  }
  (void)StorageSlots;
  const std::uint64_t Count = *StaticReturnBytes / 32;
  std::vector<std::string> SlotTypes(Count, "uint256");
  for (std::uint64_t SlotIdx = 0; SlotIdx < Count; ++SlotIdx) {
    std::vector<const llvm::Value *> Sources;
    Sources.reserve(ReturnCalls.size());
    bool Tracked = !ReturnCalls.empty();
    for (const llvm::CallBase *Call : ReturnCalls) {
      const llvm::Value *Source =
          findReturnSlotSource(*Call, SlotIdx * 32);
      if (Source == nullptr) {
        Tracked = false;
        break;
      }
      Sources.push_back(Source);
    }
    if (!Tracked) {
      continue;
    }
    bool AllAddressCompatible = true;
    bool SawAddressEvidence = false;
    bool AllBoolCompatible = true;
    bool SawBoolEvidence = false;
    bool SignedCompatible = true;
    std::optional<std::string> SignedType;
    for (const llvm::Value *Source : Sources) {
      SlotValueEvidence AddressKind = classifyAddressEvidence(
          Source, F, ParameterTypes, ArgumentNames);
      if (AddressKind == SlotValueEvidence::None) {
        AllAddressCompatible = false;
      } else if (AddressKind == SlotValueEvidence::Evidence) {
        SawAddressEvidence = true;
      }
      SlotValueEvidence BoolKind = classifyBoolEvidence(
          Source, F, ParameterTypes, ArgumentNames);
      if (BoolKind == SlotValueEvidence::None) {
        AllBoolCompatible = false;
      } else if (BoolKind == SlotValueEvidence::Evidence) {
        SawBoolEvidence = true;
      }
      if (SignedCompatible) {
        std::optional<std::string> Current =
            signedReturnTypeForWord(Source);
        if (!Current.has_value()) {
          SignedCompatible = false;
        } else if (SignedType.has_value() && *SignedType != *Current) {
          SignedCompatible = false;
        } else {
          SignedType = *Current;
        }
      }
    }
    if (AllAddressCompatible && SawAddressEvidence) {
      SlotTypes[SlotIdx] = "address";
    } else if (AllBoolCompatible && SawBoolEvidence) {
      SlotTypes[SlotIdx] = "bool";
    } else if (SignedCompatible && SignedType.has_value()) {
      SlotTypes[SlotIdx] = *SignedType;
    } else {
      SlotTypes[SlotIdx] = "uint256";
    }
  }
  std::vector<Parameter> Result;
  Result.reserve(Count);
  for (std::uint64_t I = 0; I < Count; ++I) {
    Result.push_back(Parameter{TypeRef{SlotTypes[I]},
                               "ret" + std::to_string(I)});
  }
  return Result;
}

struct ScalarSlotAccess {
  bool HasEscape = false;
  std::vector<const llvm::CallBase *> Loads;
  std::vector<const llvm::CallBase *> Stores;
  std::vector<const llvm::CallBase *> PackedLoads;
  std::vector<const llvm::CallBase *> PackedStores;
};

bool isHashedStorageSlotRef(const llvm::Value *V, unsigned Depth);

// A non-constant storage slot expression is safe only when it is provably
// keccak-derived (or a fixed constant base plus a fixed field offset):
// keccak hashes are cryptographically disjoint from the small constant slots
// 0..1024 that scalar recovery rewrites.  A dynamic expression such as
// add(const, idx), select, PHI or a function argument can alias those slots
// and must force every scalar slot to escape.
bool isHashedStorageSlotRef(const llvm::Value *V, unsigned Depth) {
  if (V == nullptr || Depth > 32) {
    return false;
  }
  if (directSlotRef(V).has_value()) {
    return false;
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V)) {
    llvm::StringRef Name = callNameOf(*Call);
    if (Name == "evm_sha3" || Name == "evm.storage.map.value" ||
        Name == "evm.storage.dynamic_array.elem") {
      return true;
    }
    if ((Name == "evm.storage.bytes.long_elem.load" ||
         Name == "evm.storage.bytes.long_elem.store") &&
        Call->arg_size() >= 1) {
      return isHashedStorageSlotRef(Call->getArgOperand(0), Depth + 1) ||
             directSlotRef(Call->getArgOperand(0)).has_value();
    }
    if (Name == "evm.storage.field" && Call->arg_size() >= 2 &&
        detail::evalConstantWord(Call->getArgOperand(1)).has_value()) {
      return isHashedStorageSlotRef(Call->getArgOperand(0), Depth + 1) ||
             directSlotRef(Call->getArgOperand(0)).has_value();
    }
    return false;
  }
  if (const auto *Bin = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    if (Bin->getOpcode() == llvm::Instruction::Add ||
        Bin->getOpcode() == llvm::Instruction::Sub ||
        Bin->getOpcode() == llvm::Instruction::Or ||
        Bin->getOpcode() == llvm::Instruction::Xor ||
        Bin->getOpcode() == llvm::Instruction::And) {
      const llvm::Value *L = Bin->getOperand(0);
      const llvm::Value *R = Bin->getOperand(1);
      const bool LH = isHashedStorageSlotRef(L, Depth + 1);
      const bool RH = isHashedStorageSlotRef(R, Depth + 1);
      const bool LC = detail::evalConstantWord(L).has_value();
      const bool RC = detail::evalConstantWord(R).has_value();
      return (LH && RC) || (RH && LC);
    }
    return false;
  }
  if (const auto *Sel = llvm::dyn_cast<llvm::SelectInst>(V)) {
    return isHashedStorageSlotRef(Sel->getTrueValue(), Depth + 1) &&
           isHashedStorageSlotRef(Sel->getFalseValue(), Depth + 1);
  }
  if (const auto *Phi = llvm::dyn_cast<llvm::PHINode>(V)) {
    bool SawIncoming = false;
    for (const llvm::Value *Incoming : Phi->incoming_values()) {
      if (Incoming == V) {
        continue;
      }
      SawIncoming = true;
      if (!isHashedStorageSlotRef(Incoming, Depth + 1)) {
        return false;
      }
    }
    return SawIncoming;
  }
  if (const auto *Freeze = llvm::dyn_cast<llvm::FreezeInst>(V)) {
    return isHashedStorageSlotRef(Freeze->getOperand(0), Depth + 1);
  }
  return false;
}

bool isSafeStorageSlotRef(const llvm::Value *V) {
  if (V == nullptr) {
    return false;
  }
  return directSlotRef(V).has_value() || isHashedStorageSlotRef(V, 0);
}

void collectScalarSlotAccesses(const llvm::Module &M,
                               std::map<uint64_t, ScalarSlotAccess> &Accesses) {
  bool ModuleWideEscape = false;
  for (const llvm::Function &F : M) {
    if (F.isDeclaration()) {
      continue;
    }
    std::unordered_map<const llvm::Value *, uint64_t> SlotRefs;
    for (const llvm::BasicBlock &BB : F) {
      for (const llvm::Instruction &I : BB) {
        const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
        if (Call == nullptr) {
          continue;
        }
        uint64_t RefSlot = 0;
        if (isStorageSlotCall(Call, RefSlot)) {
          SlotRefs.emplace(Call, RefSlot);
        }
        llvm::StringRef Name = callNameOf(*Call);
        if (Name == "evm.storage.load" && Call->arg_size() >= 1) {
          if (std::optional<uint64_t> S = directSlotRef(Call->getArgOperand(0))) {
            Accesses[*S].Loads.push_back(Call);
          } else if (!isSafeStorageSlotRef(Call->getArgOperand(0))) {
            ModuleWideEscape = true;
          }
        } else if (Name == "evm.storage.store" && Call->arg_size() >= 2) {
          if (std::optional<uint64_t> S = directSlotRef(Call->getArgOperand(0))) {
            Accesses[*S].Stores.push_back(Call);
          } else if (!isSafeStorageSlotRef(Call->getArgOperand(0))) {
            ModuleWideEscape = true;
          }
        } else if (Name == "evm.storage.packed.load" && Call->arg_size() >= 3) {
          if (std::optional<uint64_t> S = directSlotRef(Call->getArgOperand(0))) {
            Accesses[*S].PackedLoads.push_back(Call);
          } else if (!isSafeStorageSlotRef(Call->getArgOperand(0))) {
            ModuleWideEscape = true;
          }
        } else if (Name == "evm.storage.packed.store" &&
                   Call->arg_size() >= 4) {
          if (std::optional<uint64_t> S = directSlotRef(Call->getArgOperand(0))) {
            Accesses[*S].PackedStores.push_back(Call);
          } else if (!isSafeStorageSlotRef(Call->getArgOperand(0))) {
            ModuleWideEscape = true;
          }
        } else if ((Name == "evm_sload" || Name == "evm_sstore") &&
                   Call->arg_size() >= 1) {
          if (std::optional<uint64_t> S = directSlotRef(Call->getArgOperand(0))) {
            Accesses[*S].HasEscape = true;
          } else if (!isSafeStorageSlotRef(Call->getArgOperand(0))) {
            ModuleWideEscape = true;
          }
        }
      }
    }
    for (const llvm::BasicBlock &BB : F) {
      for (const llvm::Instruction &I : BB) {
        for (const llvm::Use &U : I.operands()) {
          const llvm::Value *Op = U.get();
          auto It = SlotRefs.find(Op);
          if (It == SlotRefs.end()) {
            continue;
          }
          uint64_t Slot = It->second;
          bool Recognized = false;
          if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I)) {
            if (Call->arg_size() >= 1 && Call->getArgOperand(0) == Op &&
                Call->getArgOperandNo(&U) == 0) {
              llvm::StringRef Name = callNameOf(*Call);
              if (Name == "evm.storage.load" ||
                  Name == "evm.storage.store" ||
                  Name == "evm.storage.packed.load" ||
                  Name == "evm.storage.packed.store") {
                Recognized = true;
              }
            }
          }
          if (!Recognized) {
            Accesses[Slot].HasEscape = true;
          }
        }
      }
    }
  }
  if (ModuleWideEscape) {
    for (auto &Entry : Accesses) {
      Entry.second.HasEscape = true;
    }
  }
}

struct SlotDeclEntry {
  bool IsField = false;
  bool IsPadding = false;
  unsigned Offset = 0;
  unsigned Width = 0;
  std::string Name;
  std::string Type;
};

struct ScalarSlotRecovery {
  bool Changed = false;
  bool Split = false;
  detail::StorageSlotLayout Layout;
  std::vector<SlotDeclEntry> Decls;
};

std::string uniqueDeclName(std::set<std::string> &Used,
                           const std::string &Base) {
  std::string Name = Base;
  unsigned Suffix = 1;
  while (Used.count(Name) != 0) {
    Name = Base + "_" + std::to_string(Suffix++);
  }
  Used.insert(Name);
  return Name;
}

std::optional<ScalarSlotRecovery> analyzeScalarSlot(
    uint64_t Slot, const std::string &OriginalName,
    const std::string &OriginalType, const ScalarSlotAccess &Access,
    std::set<std::string> &UsedNames) {
  if (Access.HasEscape || OriginalType != "uint256") {
    return std::nullopt;
  }
  const bool HasPacked =
      !Access.PackedLoads.empty() || !Access.PackedStores.empty();
  const bool HasPlain = !Access.Loads.empty() || !Access.Stores.empty();
  if (!HasPacked && !HasPlain) {
    return std::nullopt;
  }
  auto MakePad = [&](unsigned StartBit, unsigned PadBits) {
    SlotDeclEntry D;
    D.IsPadding = true;
    D.Offset = StartBit;
    D.Width = PadBits;
    D.Type = "uint" + std::to_string(PadBits);
    const std::string Base = "_pad_slot_" + std::to_string(Slot) + "_" +
                             std::to_string(StartBit);
    D.Name = uniqueDeclName(UsedNames, Base);
    return D;
  };
  if (HasPacked) {
    struct PackedAccess {
      const llvm::CallBase *Call = nullptr;
      bool IsStore = false;
      unsigned Offset = 0;
      unsigned Width = 0;
    };
    std::vector<PackedAccess> Packed;
    for (const llvm::CallBase *C : Access.PackedLoads) {
      std::optional<detail::PackedBitRange> Range =
          detail::parsePackedBitRange(*C);
      if (!Range.has_value()) {
        return std::nullopt;
      }
      Packed.push_back({C, false, Range->Offset, Range->Width});
    }
    for (const llvm::CallBase *C : Access.PackedStores) {
      std::optional<detail::PackedBitRange> Range =
          detail::parsePackedBitRange(*C);
      if (!Range.has_value()) {
        return std::nullopt;
      }
      Packed.push_back({C, true, Range->Offset, Range->Width});
    }
    std::vector<std::pair<unsigned, unsigned>> Ranges;
    for (const PackedAccess &P : Packed) {
      Ranges.push_back({P.Offset, P.Width});
    }
    std::sort(Ranges.begin(), Ranges.end());
    Ranges.erase(std::unique(Ranges.begin(), Ranges.end()), Ranges.end());
    for (std::size_t I = 1; I < Ranges.size(); ++I) {
      if (Ranges[I - 1].first + Ranges[I - 1].second > Ranges[I].first) {
        return std::nullopt;
      }
    }
    auto BoolOnlyForRange = [&](unsigned Off, unsigned Width) {
      for (const PackedAccess &P : Packed) {
        if (P.Offset != Off || P.Width != Width) {
          continue;
        }
        if (!P.IsStore) {
          if (!loadResultUsedAsBoolOnly(*P.Call)) {
            if (std::getenv("NOTDEC_STORAGE_DEBUG") != nullptr) {
              llvm::errs() << "[storage-debug] slot " << Slot
                           << " packed load not bool-only: "
                           << *P.Call << "\n";
            }
            return false;
          }
        } else {
          if (P.Call->arg_size() < 4 ||
              !isBoolValuedIrValue(P.Call->getArgOperand(3), 0)) {
            if (std::getenv("NOTDEC_STORAGE_DEBUG") != nullptr) {
              llvm::errs() << "[storage-debug] slot " << Slot
                           << " packed store value not bool: "
                           << *P.Call << "\n";
            }
            return false;
          }
        }
      }
      return true;
    };
    if (Ranges.size() == 1 && Ranges[0].first == 0) {
      unsigned Width = Ranges[0].second;
      std::string Type;
      if (Width == 160) {
        if (HasPlain) {
          for (const llvm::CallBase *Load : Access.Loads) {
            if (!addressLoadOnlyTruncated(*Load, Slot)) {
              return std::nullopt;
            }
          }
          for (const llvm::CallBase *Store : Access.Stores) {
            const llvm::Function *Fn = Store->getFunction();
            const std::vector<std::string> ParamTypes =
                Fn == nullptr ? std::vector<std::string>()
                              : abiParamTypesForFunction(*Fn);
            AddressStoreMatch Match = classifyAddressStoreValue(
                Store->getArgOperand(1), Slot, Fn, ParamTypes, 0);
            if (!Match.Recognized) {
              return std::nullopt;
            }
          }
        }
        Type = "address";
      } else if (Width == 8) {
        const bool PackedBool = BoolOnlyForRange(0, 8);
        bool PlainBool = true;
        for (const llvm::CallBase *Load : Access.Loads) {
          if (!fullWordLoadMaskedToLowBitsForBool(*Load, 8)) {
            PlainBool = false;
            break;
          }
        }
        if (PlainBool) {
          for (const llvm::CallBase *Store : Access.Stores) {
            if (Store->arg_size() < 2 ||
                !isBoolValuedIrValue(Store->getArgOperand(1), 0)) {
              PlainBool = false;
              break;
            }
          }
        }
        if (HasPlain && !(PackedBool && PlainBool)) {
          return std::nullopt;
        }
        Type = PackedBool ? "bool" : "uint8";
      } else if (Width == 1) {
        bool PlainBool = true;
        for (const llvm::CallBase *Load : Access.Loads) {
          if (!fullWordLoadMaskedToLowBitsForBool(*Load, 1)) {
            PlainBool = false;
            break;
          }
        }
        if (PlainBool) {
          for (const llvm::CallBase *Store : Access.Stores) {
            if (Store->arg_size() < 2 ||
                !isBoolValuedIrValue(Store->getArgOperand(1), 0)) {
              PlainBool = false;
              break;
            }
          }
        }
        if (!BoolOnlyForRange(0, 1) || !PlainBool) {
          return std::nullopt;
        }
        Type = "bool";
      } else if (Width % 8 == 0 && Width >= 16 && Width <= 248) {
        if (HasPlain) {
          return std::nullopt;
        }
        Type = "uint" + std::to_string(Width);
      } else {
        return std::nullopt;
      }
      ScalarSlotRecovery Rec;
      Rec.Changed = true;
      Rec.Split = false;
      Rec.Layout.Active = true;
      Rec.Layout.Split = false;
      Rec.Layout.SingleName = OriginalName;
      Rec.Layout.SingleType = Type;
      Rec.Layout.Fields.push_back(
          detail::StorageFieldLayout{0, Width, OriginalName, Type});
      SlotDeclEntry Field;
      Field.IsField = true;
      Field.Offset = 0;
      Field.Width = Width;
      Field.Name = OriginalName;
      Field.Type = Type;
      Rec.Decls.push_back(Field);
      const unsigned Occupied = Type == "bool" ? 8 : Width;
      if (Occupied < 256) {
        Rec.Decls.push_back(MakePad(Occupied, 256 - Occupied));
      }
      return Rec;
    }
    if (Ranges.empty()) {
      return std::nullopt;
    }
    if (HasPlain) {
      return std::nullopt;
    }
    for (const auto &Range : Ranges) {
      if (Range.first % 8 != 0 || Range.second % 8 != 0 ||
          Range.second < 8 || Range.second > 248 ||
          Range.first + Range.second > 256) {
        return std::nullopt;
      }
    }
    ScalarSlotRecovery Rec;
    Rec.Changed = true;
    Rec.Split = true;
    Rec.Layout.Active = true;
    Rec.Layout.Split = true;
    unsigned NextBit = 0;
    for (const auto &Range : Ranges) {
      if (Range.first > NextBit) {
        const unsigned Gap = Range.first - NextBit;
        if (Gap % 8 != 0 || Gap < 8) {
          return std::nullopt;
        }
        Rec.Decls.push_back(MakePad(NextBit, Gap));
        NextBit = Range.first;
      }
      std::string Type;
      if (Range.second == 160) {
        Type = "address";
      } else if (Range.second == 8) {
        Type = BoolOnlyForRange(Range.first, 8) ? "bool" : "uint8";
      } else {
        Type = "uint" + std::to_string(Range.second);
      }
      const std::string Base =
          OriginalName + "_off" + std::to_string(Range.first);
      const std::string FieldName = uniqueDeclName(UsedNames, Base);
      SlotDeclEntry Field;
      Field.IsField = true;
      Field.Offset = Range.first;
      Field.Width = Range.second;
      Field.Name = FieldName;
      Field.Type = Type;
      Rec.Decls.push_back(Field);
      Rec.Layout.Fields.push_back(detail::StorageFieldLayout{
          Range.first, Range.second, FieldName, Type});
      NextBit = Range.first + Range.second;
    }
    if (NextBit < 256) {
      const unsigned Gap = 256 - NextBit;
      if (Gap % 8 != 0 || Gap < 8) {
        return std::nullopt;
      }
      Rec.Decls.push_back(MakePad(NextBit, Gap));
    }
    return Rec;
  }
  // Plain full-word scalar accesses.
  bool AllAddressLoads = true;
  for (const llvm::CallBase *Load : Access.Loads) {
    if (!addressLoadOnlyTruncated(*Load, Slot)) {
      AllAddressLoads = false;
      break;
    }
  }
  bool AllAddressStores = AllAddressLoads;
  if (AllAddressStores) {
    for (const llvm::CallBase *Store : Access.Stores) {
      const llvm::Function *Fn = Store->getFunction();
      const std::vector<std::string> ParamTypes =
          Fn == nullptr ? std::vector<std::string>()
                        : abiParamTypesForFunction(*Fn);
      AddressStoreMatch Match = classifyAddressStoreValue(
          Store->getArgOperand(1), Slot, Fn, ParamTypes, 0);
      if (!Match.Recognized) {
        AllAddressStores = false;
        break;
      }
    }
  }
  if (AllAddressStores) {
    ScalarSlotRecovery Rec;
    Rec.Changed = true;
    Rec.Split = false;
    Rec.Layout.Active = true;
    Rec.Layout.Split = false;
    Rec.Layout.SingleName = OriginalName;
    Rec.Layout.SingleType = "address";
    Rec.Layout.Fields.push_back(
        detail::StorageFieldLayout{0, 160, OriginalName, "address"});
    SlotDeclEntry Field;
    Field.IsField = true;
    Field.Offset = 0;
    Field.Width = 160;
    Field.Name = OriginalName;
    Field.Type = "address";
    Rec.Decls.push_back(Field);
    Rec.Decls.push_back(MakePad(160, 96));
    return Rec;
  }
  // A full-word scalar slot has no 1/8-bit width evidence.  bool recovery is
  // intentionally limited to audited packed(0,8)/packed(0,1) accesses where
  // every read/write is boolean; guessing bool from unmasked full-word uses
  // would also force Solidity's packed-field read helper into large bodies.
  return std::nullopt;
}

void recoverScalarStorageTypes(const llvm::Module &M, Contract &Result,
                               StorageSlotMap &StorageSlots) {
  detail::storageSlotLayouts().clear();
  std::map<uint64_t, ScalarSlotAccess> Accesses;
  collectScalarSlotAccesses(M, Accesses);
  std::set<std::string> FunctionNames;
  for (const llvm::Function &F : M) {
    if (!F.isDeclaration()) {
      FunctionNames.insert(functionDisplayNameLocal(F));
    }
  }
  std::map<std::string, uint64_t> VarNameToSlot;
  for (const auto &Entry : StorageSlots) {
    VarNameToSlot.emplace(Entry.second.Name, Entry.first);
  }
  std::set<std::string> UsedNames;
  for (const StateVariable &Var : Result.StateVariables) {
    UsedNames.insert(Var.Name);
  }
  for (const std::string &Name : FunctionNames) {
    UsedNames.insert(Name);
  }
  std::map<uint64_t, ScalarSlotRecovery> Recoveries;
  for (const auto &Entry : StorageSlots) {
    uint64_t Slot = Entry.first;
    const StorageSlotInfo &Info = Entry.second;
    if (Info.IsMapping || Info.IsArray) {
      continue;
    }
    auto AccIt = Accesses.find(Slot);
    if (AccIt == Accesses.end() || AccIt->second.HasEscape) {
      continue;
    }
    auto VarIt = std::find_if(
        Result.StateVariables.begin(), Result.StateVariables.end(),
        [&](const StateVariable &Var) { return Var.Name == Info.Name; });
    if (VarIt == Result.StateVariables.end()) {
      continue;
    }
    std::optional<ScalarSlotRecovery> Rec = analyzeScalarSlot(
        Slot, VarIt->Name, VarIt->Type.Name, AccIt->second, UsedNames);
    if (!Rec.has_value() || !Rec->Changed) {
      continue;
    }
    detail::storageSlotLayouts()[Slot] = Rec->Layout;
    Recoveries.emplace(Slot, std::move(*Rec));
  }
  if (Recoveries.empty()) {
    return;
  }
  std::vector<StateVariable> NewVariables;
  NewVariables.reserve(Result.StateVariables.size());
  for (const StateVariable &Orig : Result.StateVariables) {
    auto SlotIt = VarNameToSlot.find(Orig.Name);
    if (SlotIt != VarNameToSlot.end()) {
      auto RecIt = Recoveries.find(SlotIt->second);
      if (RecIt != Recoveries.end()) {
        const ScalarSlotRecovery &Rec = RecIt->second;
        for (const SlotDeclEntry &Decl : Rec.Decls) {
          StateVariable Var;
          Var.Type = TypeRef{Decl.Type};
          Var.Name = Decl.Name;
          if (Rec.Layout.Split) {
            Var.Visibility = Decl.IsField ? "internal" : "private";
          } else if (Decl.IsField) {
            Var.Visibility =
                FunctionNames.count(Decl.Name) != 0 ? "internal"
                                                   : Orig.Visibility;
          } else {
            Var.Visibility = "private";
          }
          NewVariables.push_back(std::move(Var));
        }
        continue;
      }
    }
    NewVariables.push_back(Orig);
  }
  Result.StateVariables = std::move(NewVariables);
}

thread_local std::map<std::string, std::string> CurrentStateVariableTypes;

bool isNarrowStateVariableType(llvm::StringRef Type) {
  if (Type == "bool" || Type == "address") {
    return true;
  }
  if (Type.starts_with("uint")) {
    Type = Type.drop_front(4);
  } else if (Type.starts_with("int")) {
    Type = Type.drop_front(3);
  } else {
    return false;
  }
  for (char C : Type) {
    if (C < '0' || C > '9') {
      return false;
    }
  }
  unsigned Bits = 0;
  if (Type.empty() || Type.getAsInteger(10, Bits)) {
    return false;
  }
  return Bits >= 8 && Bits <= 248 && Bits % 8 == 0;
}

void injectNarrowStateVariableTypes(ParameterTypeMap &ParameterTypes) {
  for (const auto &Entry : detail::storageSlotLayouts()) {
    const detail::StorageSlotLayout &Layout = Entry.second;
    if (!Layout.Active) {
      continue;
    }
    if (!Layout.Split) {
      if (Layout.SingleType == "bool") {
        ParameterTypes.emplace(Layout.SingleName, "bool");
      }
    } else {
      for (const detail::StorageFieldLayout &Field : Layout.Fields) {
        if (Field.Type == "bool") {
          ParameterTypes.emplace(Field.Name, "bool");
        }
      }
    }
  }
  for (const auto &Entry : CurrentStateVariableTypes) {
    ParameterTypes.emplace(Entry.first, Entry.second);
  }
}

} // namespace

Contract Reader::readContract(const llvm::Module &M,
                              const ::notdec::llvm2c::HTypeResult *HT) {
  Contract Result;
  detail::storageSlotLayouts().clear();
  CurrentSlotTypes.clear();
  CurrentStateVariableTypes.clear();
  BodyBuilder::clearUsedIntrinsics();
  StorageSlotMap StorageSlots;
  readEvents(M, Result);
  readErrors(M, Result);
  EventParamTypeMap EventParamTypes;
  for (const EventDecl &Event : Result.Events) {
    std::vector<std::string> Types;
    Types.reserve(Event.Parameters.size());
    for (const Parameter &Param : Event.Parameters) {
      Types.push_back(Param.Type.Name);
    }
    EventParamTypes.emplace(Event.Name, std::move(Types));
  }
  if (HT != nullptr) {
    readStateVariables(*HT, Result, StorageSlots);
    recoverScalarStorageTypes(M, Result, StorageSlots);
  }
  CurrentSlotTypes.clear();
  for (const auto &Entry : StorageSlots) {
    const StorageSlotInfo &Info = Entry.second;
    auto VarIt = std::find_if(
        Result.StateVariables.begin(), Result.StateVariables.end(),
        [&](const StateVariable &Var) { return Var.Name == Info.Name; });
    if (VarIt != Result.StateVariables.end()) {
      CurrentSlotTypes[Entry.first] = VarIt->Type.Name;
    }
  }
  for (const StateVariable &Var : Result.StateVariables) {
    if (isNarrowStateVariableType(Var.Type.Name)) {
      CurrentStateVariableTypes.emplace(Var.Name, Var.Type.Name);
    }
  }

  std::vector<const llvm::Function *> PublicFunctions;
  std::vector<OutlinedBodyInfo> OutlinedBodies;
  const llvm::Function *EmptyPayableFallback = nullptr;
  bool MultipleEmptyPayableFallbacks = false;
  const llvm::Function *NonEmptySelectorFallback = nullptr;
  for (const llvm::Function &F : M.functions()) {
    if (F.isDeclaration()) {
      continue;
    }
    if (getFunctionMetadataString(
            F, "notdec.solidity.selector_outlined_body").has_value()) {
      OutlinedBodies.push_back(classifyOutlinedBody(M, F));
      continue;
    }
    if (isPublicEntryFunction(F)) {
      PublicFunctions.push_back(&F);
      continue;
    }
    if (isEmptyPayableFallbackSelector(F)) {
      if (EmptyPayableFallback != nullptr) {
        MultipleEmptyPayableFallbacks = true;
      } else {
        EmptyPayableFallback = &F;
      }
      continue;
    }
    if (F.getName().starts_with("public_") &&
        F.getName().contains("function_selector") &&
        NonEmptySelectorFallback == nullptr && hasMeaningfulSelectorBody(F)) {
      NonEmptySelectorFallback = &F;
    }
  }
  std::sort(PublicFunctions.begin(), PublicFunctions.end(),
            [](const llvm::Function *LHS, const llvm::Function *RHS) {
              return LHS->getName() < RHS->getName();
            });
  std::sort(OutlinedBodies.begin(), OutlinedBodies.end(),
            [](const OutlinedBodyInfo &LHS, const OutlinedBodyInfo &RHS) {
              return LHS.F->getName() < RHS.F->getName();
            });

  std::vector<const OutlinedBodyInfo *> PublicSelectorOutlines;
  std::vector<const OutlinedBodyInfo *> FallbackOutlines;
  std::vector<const OutlinedBodyInfo *> InternalHelperOutlines;
  for (const OutlinedBodyInfo &Info : OutlinedBodies) {
    if (Info.ExtraArgsAmbiguous || Info.IsSharedSelectorBody ||
        (Info.IsFallback &&
         !outlinedExtraArgsRenderable(*Info.F, Info.ExtraArgs,
                                      &StorageSlots))) {
      InternalHelperOutlines.push_back(&Info);
    } else if (Info.IsFallback) {
      FallbackOutlines.push_back(&Info);
    } else {
      PublicSelectorOutlines.push_back(&Info);
    }
  }
  unsigned NonpayablePublicEntryCount = 0;
  for (const llvm::Function *F : PublicFunctions) {
    if (hasTruthyFunctionMetadata(*F, "notdec.solidity.nonpayable")) {
      ++NonpayablePublicEntryCount;
    }
  }
  for (const OutlinedBodyInfo *Info : PublicSelectorOutlines) {
    if (hasTruthyFunctionMetadata(*Info->F, "notdec.solidity.nonpayable")) {
      ++NonpayablePublicEntryCount;
    }
  }
  auto HasSiblingNonpayable = [&](const llvm::Function &Entry) {
    // evm2llvm renders a contract's default fallback as public_fallback___*.
    // A nonpayable guard on some sibling function must not turn the fallback
    // itself payable; the fallback still becomes payable through the direct
    // callvalue evidence when its source really reads msg.value.
    if (Entry.getName() == "public_fallback" ||
        Entry.getName().starts_with("public_fallback_")) {
      return false;
    }
    const bool SelfNonpayable =
        hasTruthyFunctionMetadata(Entry, "notdec.solidity.nonpayable");
    return NonpayablePublicEntryCount > (SelfNonpayable ? 1u : 0u);
  };
  const OutlinedBodyInfo *PrimaryOutlinedFallback =
      FallbackOutlines.empty() ? nullptr : FallbackOutlines.front();
  const llvm::Function *SelectorOnlyFallback = nullptr;
  std::vector<const llvm::Function *> DowngradedFallbackFunctions;
  if (PrimaryOutlinedFallback == nullptr && OutlinedBodies.empty() &&
      PublicFunctions.empty() && NonEmptySelectorFallback != nullptr) {
    if (outlinedExtraArgsRenderable(*NonEmptySelectorFallback, {},
                                   &StorageSlots)) {
      SelectorOnlyFallback = NonEmptySelectorFallback;
    } else {
      DowngradedFallbackFunctions.push_back(NonEmptySelectorFallback);
    }
  }
  const llvm::Function *PrimaryFallbackFunction =
      PrimaryOutlinedFallback != nullptr ? PrimaryOutlinedFallback->F
                                         : SelectorOnlyFallback;

  // Every rendered entry can pull in private__* helpers, including outlined
  // selector bodies, ambiguous outlined bodies, fallback() bodies and
  // secondary fallback helpers.
  std::vector<const llvm::Function *> HelperRoots = PublicFunctions;
  for (const OutlinedBodyInfo *Info : PublicSelectorOutlines) {
    HelperRoots.push_back(Info->F);
  }
  for (const OutlinedBodyInfo *Info : InternalHelperOutlines) {
    HelperRoots.push_back(Info->F);
  }
  for (const llvm::Function *F : DowngradedFallbackFunctions) {
    HelperRoots.push_back(F);
  }
  if (PrimaryFallbackFunction != nullptr) {
    HelperRoots.push_back(PrimaryFallbackFunction);
  }
  for (std::size_t I = 1; I < FallbackOutlines.size(); ++I) {
    HelperRoots.push_back(FallbackOutlines[I]->F);
  }

  // Route B: render the private helpers first.  The emittable set decides how
  // call sites in the public entries are printed; a helper whose body cannot be
  // rendered completely is dropped, and dropping it can make its callers
  // unrenderable too, so the set is shrunk to a fixed point before the final
  // render (the check is monotone: removing helpers only turns bodies dirty).
  HelperRenderMap Helpers;
  std::vector<Function> HelperFunctions;
  std::set<const llvm::Function *> Emittable =
      collectHelperCandidates(M, HelperRoots);
  while (!Emittable.empty()) {
    Helpers.clear();
    for (const llvm::Function *F : Emittable) {
      Helpers.emplace(F, HelperRenderInfo{sanitizeIdentifier(F->getName()), 4});
    }
    std::vector<const llvm::Function *> Dirty;
    std::vector<Function> RenderedHelpers;
    for (const llvm::Function *F : Emittable) {
      Function Rendered =
          readHelperFunction(*F, &StorageSlots, &EventParamTypes, &Helpers);
      const bool BodyFullyRecovered =
          Rendered.Body.has_value() &&
          BodyBuilder::blockIsFullyRecovered(*Rendered.Body);
      if (!BodyFullyRecovered) {
        if (std::getenv("NOTDEC_HELPER_DEBUG") != nullptr) {
          llvm::errs() << "[helper-drop] " << F->getName()
                       << " hasBody=" << Rendered.Body.has_value() << "\n";
        }
        Dirty.push_back(F);
      } else {
        RenderedHelpers.push_back(std::move(Rendered));
      }
    }
    if (Dirty.empty()) {
      HelperFunctions = std::move(RenderedHelpers);
      break;
    }
    for (const llvm::Function *F : Dirty) {
      Emittable.erase(F);
    }
    if (Emittable.empty()) {
      // The loop rebuilds Helpers at the top of every iteration, so leaving it
      // untouched here would let the entries below still see the helpers that
      // were just dropped: their call sites would be rendered as calls to
      // functions that are never defined.
      Helpers.clear();
    }
  }

  bool AddedFallback = false;
  for (const llvm::Function *F : PublicFunctions) {
    Function Fn = readFunction(*F, &StorageSlots, &EventParamTypes, HT,
                               &Helpers, HasSiblingNonpayable(*F));
    if (Fn.Kind == FunctionKind::Fallback) {
      if (!AddedFallback) {
        AddedFallback = true;
      } else {
        Fn.Kind = FunctionKind::Function;
        Fn.Visibility = "public";
      }
    }
    Result.Functions.push_back(std::move(Fn));
  }
  std::set<std::string> UsedNames;
  for (const Function &Fn : Result.Functions) {
    UsedNames.insert(Fn.Name);
  }
  for (const Function &Fn : HelperFunctions) {
    UsedNames.insert(Fn.Name);
  }
  for (const OutlinedBodyInfo *Info : PublicSelectorOutlines) {
    std::string Name = selectorFunctionName(*Info->Selector);
    Name = uniqueFunctionName(Name, UsedNames);
    Result.Functions.push_back(readOutlinedFunction(
        *Info->F, OutlinedEntryMode::PublicSelector, Name, Info->ExtraArgs,
        &StorageSlots, &EventParamTypes, &Helpers,
        HasSiblingNonpayable(*Info->F)));
  }
  if (PrimaryOutlinedFallback != nullptr) {
    if (!AddedFallback) {
      const bool FallbackDispatcherNonpayable =
          PrimaryOutlinedFallback->Dispatcher != nullptr &&
          hasTruthyFunctionMetadata(*PrimaryOutlinedFallback->Dispatcher,
                                    "notdec.solidity.nonpayable");
      Function RenderedFallback = readOutlinedFunction(
          *PrimaryOutlinedFallback->F, OutlinedEntryMode::Fallback, "fallback",
          PrimaryOutlinedFallback->ExtraArgs, &StorageSlots, &EventParamTypes,
          &Helpers, /*HasSiblingNonpayable=*/false,
          FallbackDispatcherNonpayable);
      if (FallbackDispatcherNonpayable) {
        RenderedFallback.StateMutability = "";
      }
      Result.Functions.push_back(std::move(RenderedFallback));
      AddedFallback = true;
    } else {
      std::string Name =
          uniqueFunctionName("private__selector_outlined_body", UsedNames);
      Result.Functions.push_back(readOutlinedFunction(
          *PrimaryOutlinedFallback->F, OutlinedEntryMode::InternalHelper, Name,
          {}, &StorageSlots, &EventParamTypes, &Helpers));
    }
  } else if (SelectorOnlyFallback != nullptr) {
    if (!AddedFallback) {
      Result.Functions.push_back(readOutlinedFunction(
          *SelectorOnlyFallback, OutlinedEntryMode::Fallback, "fallback", {},
          &StorageSlots, &EventParamTypes, &Helpers));
      AddedFallback = true;
    } else {
      std::string Name =
          uniqueFunctionName("private__selector_outlined_body", UsedNames);
      Result.Functions.push_back(readOutlinedFunction(
          *SelectorOnlyFallback, OutlinedEntryMode::InternalHelper, Name, {},
          &StorageSlots, &EventParamTypes, &Helpers));
    }
  }
  for (std::size_t I = 1; I < FallbackOutlines.size(); ++I) {
    std::string Name =
        uniqueFunctionName("private__selector_outlined_body", UsedNames);
    Result.Functions.push_back(readOutlinedFunction(
        *FallbackOutlines[I]->F, OutlinedEntryMode::InternalHelper, Name, {},
        &StorageSlots, &EventParamTypes, &Helpers));
  }
  for (const OutlinedBodyInfo *Info : InternalHelperOutlines) {
    std::string Name =
        uniqueFunctionName("private__selector_outlined_body", UsedNames);
    Result.Functions.push_back(readOutlinedFunction(
        *Info->F, OutlinedEntryMode::InternalHelper, Name, {},
        &StorageSlots, &EventParamTypes, &Helpers));
  }
  for (const llvm::Function *F : DowngradedFallbackFunctions) {
    std::string Name =
        uniqueFunctionName("private__selector_outlined_body", UsedNames);
    Result.Functions.push_back(readOutlinedFunction(
        *F, OutlinedEntryMode::InternalHelper, Name, {}, &StorageSlots,
        &EventParamTypes, &Helpers));
  }
  for (Function &Fn : HelperFunctions) {
    Result.Functions.push_back(std::move(Fn));
  }
  // Two outlined entries can recover the same selector/base name.  Keep the
  // generated module compilable by disambiguating exact signature duplicates.
  {
    std::map<std::string, unsigned> SeenSignatures;
    for (Function &Fn : Result.Functions) {
      std::string Signature = Fn.Name + "(";
      for (const Parameter &Param : Fn.Parameters) {
        Signature += Param.Type.Name;
        Signature += ",";
        Signature += Param.DataLocation;
        Signature += ";";
      }
      Signature += ")";
      unsigned &Count = SeenSignatures[Signature];
      ++Count;
      if (Count > 1) {
        Fn.Name += "_" + std::to_string(Count);
      }
    }
  }
  if (!AddedFallback && PublicFunctions.empty() &&
      EmptyPayableFallback != nullptr && !MultipleEmptyPayableFallbacks) {
    Function Fallback;
    Fallback.Kind = FunctionKind::Fallback;
    Fallback.Name = "fallback";
    Fallback.Visibility = "external";
    Fallback.StateMutability = "payable";
    Fallback.Body = Block{};
    Result.Functions.push_back(std::move(Fallback));
  }

  std::set<std::string> Intrinsics = BodyBuilder::usedIntrinsics();
  if (Intrinsics.count("__evm_decode_string") != 0) {
    Intrinsics.insert("__evm_decode_bytes");
  }
  if (Intrinsics.count("__evm_sload_string") != 0) {
    Intrinsics.insert("__evm_sload_bytes");
  }
  for (const std::string &Intrinsic : Intrinsics) {
    Function Prelude = makeIntrinsicFunction(Intrinsic);
    if (!Prelude.Name.empty()) {
      Result.Functions.push_back(std::move(Prelude));
    }
  }

  inferFunctionStateMutability(Result);

  return Result;
}

void Reader::readEvents(const llvm::Module &M, Contract &Result) {
  // First collect every call site of each unknown event name so the data
  // parameter list is only emitted when all call sites agree on a valid
  // data_words value.
  std::map<std::string, std::vector<const llvm::CallBase *>> UnknownEventCalls;
  for (const llvm::Function &F : M.functions()) {
    if (F.isDeclaration()) {
      continue;
    }
    for (const llvm::BasicBlock &BB : F) {
      for (const llvm::Instruction &I : BB) {
        const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
        if (Call == nullptr) {
          continue;
        }
        std::optional<std::string> Kind =
            BodyBuilder::getStringMetadata(I, "notdec.solidity.event");
        if (!Kind.has_value()) {
          continue;
        }
        if (BodyBuilder::lookupKnownEvent(I).has_value()) {
          continue;
        }
        std::optional<std::string> Name = BodyBuilder::getEventName(I, *Kind);
        if (!Name.has_value() || Name->empty()) {
          continue;
        }
        UnknownEventCalls[*Name].push_back(Call);
      }
    }
  }
  std::map<std::string, AggregatedEventData> UnknownEventData;
  for (const auto &Entry : UnknownEventCalls) {
    UnknownEventData.emplace(Entry.first,
                             aggregateUnknownEventData(Entry.second));
  }

  std::map<std::string, unsigned> ExistingTopicCounts;
  std::vector<std::string> Names;
  for (const llvm::Function &F : M.functions()) {
    if (F.isDeclaration()) {
      continue;
    }
    for (const llvm::BasicBlock &BB : F) {
      for (const llvm::Instruction &I : BB) {
        const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
        if (Call == nullptr) {
          continue;
        }
        std::optional<std::string> Kind =
            BodyBuilder::getStringMetadata(I, "notdec.solidity.event");
        if (!Kind.has_value()) {
          continue;
        }
        std::optional<std::string> Name = BodyBuilder::getEventName(I, *Kind);
        if (!Name.has_value() || Name->empty()) {
          continue;
        }
        std::optional<BodyBuilder::KnownEventSpec> Known =
            BodyBuilder::lookupKnownEvent(I);
        std::vector<Parameter> Params;
        if (Known.has_value()) {
          for (const BodyBuilder::KnownEventParam &P : Known->Params) {
            Params.push_back(Parameter{TypeRef{P.Type}, P.Name,
                                       /*DataLocation=*/"", P.Indexed});
          }
        } else {
          Params = eventTopicParameters(*Call);
        }
        auto Existing = std::find_if(
            Result.Events.begin(), Result.Events.end(),
            [&](const EventDecl &Event) { return Event.Name == *Name; });
        if (Existing != Result.Events.end()) {
          const unsigned TopicCount = static_cast<unsigned>(Params.size());
          auto TopicIt = ExistingTopicCounts.find(*Name);
          if (!Known.has_value() && TopicIt != ExistingTopicCounts.end() &&
              TopicIt->second == TopicCount) {
            for (std::size_t I = 0; I < Params.size(); ++I) {
              std::string &OldType = Existing->Parameters[I].Type.Name;
              if (OldType != Params[I].Type.Name) {
                if (OldType == "address" || Params[I].Type.Name == "address") {
                  OldType = "address";
                } else if (OldType == "uint256" ||
                           Params[I].Type.Name == "uint256") {
                  OldType = "uint256";
                } else {
                  OldType = "bool";
                }
              }
            }
          }
          continue;
        }
        Names.push_back(*Name);
        if (!Known.has_value()) {
          const auto DataIt = UnknownEventData.find(*Name);
          if (DataIt != UnknownEventData.end() && DataIt->second.UseData) {
            for (unsigned W = 0; W < DataIt->second.Words; ++W) {
              Params.push_back(Parameter{TypeRef{DataIt->second.Types[W]},
                                         "data" + std::to_string(W),
                                         /*DataLocation=*/"",
                                         /*Indexed=*/false});
            }
          }
          ExistingTopicCounts[*Name] =
              static_cast<unsigned>(eventTopicParameters(*Call).size());
        }
        Result.Events.push_back(EventDecl{*Name, std::move(Params)});
      }
    }
  }
}

void Reader::readErrors(const llvm::Module &M, Contract &Result) {
  for (const llvm::Function &F : M.functions()) {
    if (F.isDeclaration()) {
      continue;
    }
    for (const llvm::BasicBlock &BB : F) {
      for (const llvm::Instruction &I : BB) {
        std::optional<BodyBuilder::KnownCustomErrorSpec> Spec =
            BodyBuilder::lookupKnownCustomError(I);
        if (!Spec.has_value()) {
          continue;
        }
        auto Existing = std::find_if(
            Result.Errors.begin(), Result.Errors.end(),
            [&](const ErrorDecl &Error) { return Error.Name == Spec->Name; });
        if (Existing != Result.Errors.end()) {
          continue;
        }
        std::vector<Parameter> Params;
        Params.reserve(Spec->Params.size());
        for (const BodyBuilder::KnownCustomErrorParam &P : Spec->Params) {
          Params.push_back(Parameter{TypeRef{P.Type}, P.Name,
                                     /*DataLocation=*/"", false});
        }
        Result.Errors.push_back(ErrorDecl{Spec->Name, std::move(Params)});
      }
    }
  }
}

void Reader::readStateVariables(const ::notdec::llvm2c::HTypeResult &HT,
                                Contract &Result,
                                StorageSlotMap &StorageSlots) {
  if (HT.StorageDecl == nullptr) {
    return;
  }

  unsigned Index = 0;
  std::vector<std::string> Names;
  for (const auto &Field : HT.StorageDecl->getFields()) {
    if (Field.isPadding) {
      continue;
    }
    std::string Name = Field.Name.empty()
                           ? "storage_" + std::to_string(Index)
                           : sanitizeIdentifier(Field.Name);
    if (Name.empty()) {
      Name = "storage_" + std::to_string(Index);
    }

    std::string UniqueName = Name;
    unsigned Collision = 1;
    while (std::find(Names.begin(), Names.end(), UniqueName) != Names.end()) {
      UniqueName = Name + "_" + std::to_string(Collision++);
    }
    Names.push_back(UniqueName);
    StateVariable Var;
    Var.Type = TypeRef{TypePrinter::formatStateVariableType(Field.Type)};
    Var.Name = UniqueName;
    Var.Visibility =
        TypePrinter::supportsPublicGetter(Field.Type) ? "public" : "internal";
    if (std::optional<std::uint64_t> Slot =
            parseStorageSlotName(Field.Name)) {
      std::shared_ptr<StorageTypeShape> Shape =
          TypePrinter::buildStorageTypeShape(Field.Type);
      StorageSlots[*Slot] =
          StorageSlotInfo{UniqueName,
                          Shape != nullptr && Shape->isMapping(),
                          Shape != nullptr && Shape->isArray(),
                          std::move(Shape)};
    }
    Result.StateVariables.push_back(std::move(Var));
    ++Index;
  }
}

bool Reader::isPublicEntryFunction(const llvm::Function &F) {
  llvm::StringRef Name = F.getName();
  return !F.isDeclaration() && Name.starts_with("public_") &&
         !Name.contains("function_selector");
}

Function Reader::readFunction(const llvm::Function &F,
                               const StorageSlotMap *StorageSlots,
                               const EventParamTypeMap *EventParamTypes,
                               const ::notdec::llvm2c::HTypeResult *HT,
                               const HelperRenderMap *Helpers,
                               bool HasSiblingNonpayable) {
  Function Result;
  applyFunctionNameAndParams(F.getName(), Result);

  // Public wrappers always start with (mem, calldata, returndata, env).  Some
  // outlined entry functions additionally carry the outlined private formals
  // as trailing i256 arguments; expose them as Solidity parameters so body
  // expressions do not leak raw LLVM names.
  std::vector<std::string> ArgumentNames(F.arg_size());
  constexpr unsigned kRuntimeArgs = 4;
  const unsigned ExtraArgs =
      F.arg_size() > kRuntimeArgs ? F.arg_size() - kRuntimeArgs : 0;
  const std::size_t ParsedAbiParams = Result.Parameters.size();
  const bool HasDirectCallSite = functionHasDirectCallSite(F);
  for (unsigned I = 0; I < ExtraArgs; ++I) {
    // ABI parameter names parsed from the function name already cover the
    // leading trailing args; only synthesize parameters for truly outlined
    // formals without an ABI spelling.
    const llvm::Argument *Arg = F.getArg(kRuntimeArgs + I);
    std::string Name;
    if (I < ParsedAbiParams) {
      Name = Result.Parameters[I].Name;
    } else {
      // F3-5: Gigahorse leaves selector/stack constants as trailing entry
      // formals.  A dead formal or one whose every direct callsite passes the
      // same ConstantInt is not a Solidity ABI parameter; filter it instead
      // of exposing a bogus `uint256 argN`.  BodyValueExpr already renders a
      // uniform-constant public argument as its literal value.  Anything
      // else (non-constant, differing constants, or no callsites) stays a
      // real parameter.
      if (Arg != nullptr && Arg->getType()->isIntegerTy(256)) {
        // Only entries that are actually called by the module dispatcher can
        // have Gigahorse stack-constant pseudo formals.  An isolated top-level
        // test function with no direct call site keeps every formal.
        bool Filter = false;
        if (HasDirectCallSite) {
          Filter = Arg->use_empty();
          if (!Filter) {
            bool HasCallsite = false;
            std::optional<llvm::APInt> Common =
                uniformCallsiteConstantInt(F, Arg, HasCallsite);
            if (HasCallsite && Common.has_value()) {
              Filter = true;
            }
          }
        }
        if (Filter) {
          continue;
        }
      }
      Name = "arg" + std::to_string(I);
      Result.Parameters.push_back(
          Parameter{TypeRef{"uint256"}, Name, /*DataLocation=*/"", false});
    }
    ArgumentNames[kRuntimeArgs + I] = std::move(Name);
  }

  // Only entries whose selector spelling carried no ABI parameter list are
  // recovered here.  Outlined selector bodies already exposed their extra
  // trailing formals above (so Result.Parameters is non-empty) and are left
  // alone to avoid a parameter/name conflict.
  const std::size_t BeforeRecoveryParams = Result.Parameters.size();
  if (Result.Parameters.empty()) {
    recoverUnnamedEntryParameters(F, HT, StorageSlots, Result);
  }
  const bool RecoveredUnnamedParams =
      Result.Parameters.size() > BeforeRecoveryParams;

  // Expose ABI parameters to the backend at index kRuntimeArgs + i as well.
  // A checked-calldata word load matches ABI argument i, and BodyBuilder
  // resolves it through this table without needing a second name mapping.
  // Synthetic trailing formals kept by F3-5 are already mapped at their own
  // IR argument positions and must not be copied into ABI slots.
  const std::size_t AbiNameCount =
      RecoveredUnnamedParams ? Result.Parameters.size() : ParsedAbiParams;
  for (std::size_t I = 0; I < AbiNameCount; ++I) {
    const std::size_t Index = kRuntimeArgs + I;
    if (Index >= ArgumentNames.size()) {
      ArgumentNames.resize(Index + 1);
    }
    if (ArgumentNames[Index].empty()) {
      ArgumentNames[Index] = Result.Parameters[I].Name;
    }
  }

  ParameterTypeMap ParameterTypes;
  for (const Parameter &Param : Result.Parameters) {
    ParameterTypes.emplace(Param.Name, Param.Type.Name);
  }
  injectNarrowStateVariableTypes(ParameterTypes);

  Result.Visibility = "public";
  Result.Returns = readReturnsWithContext(F, StorageSlots, &ParameterTypes,
                                          &ArgumentNames, &Result.Name,
                                          /*AllowDynamic=*/true);
  const bool IsPayable = functionIsPayable(F, HasSiblingNonpayable);
  if (IsPayable) {
    Result.StateMutability = "payable";
  }
  if ((F.getName() == "public_fallback" ||
       F.getName().starts_with("public_fallback_")) &&
      Result.Name == "fallback" &&
      Result.Parameters.empty() && Result.Returns.empty()) {
    // evm2llvm's public_fallback___* is Solidity's fallback entry, not an
    // ordinary ABI function with the 0x552079dc selector.
    Result.Kind = FunctionKind::Fallback;
    Result.Name = "fallback";
    Result.Visibility = "external";
  }
  std::vector<std::string> ReturnTypes;
  ReturnTypes.reserve(Result.Returns.size());
  for (const Parameter &Param : Result.Returns) {
    ReturnTypes.push_back(Param.Type.Name);
  }
  Result.Body = readBody(F, StorageSlots, &ArgumentNames, &ParameterTypes,
                         &ReturnTypes, EventParamTypes, Helpers, IsPayable);
  return Result;
}

Function Reader::readOutlinedFunction(
    const llvm::Function &F, OutlinedEntryMode Mode, llvm::StringRef Name,
    const std::vector<const llvm::Value *> &ExtraArgValues,
    const StorageSlotMap *StorageSlots,
    const EventParamTypeMap *EventParamTypes,
    const HelperRenderMap *Helpers, bool HasSiblingNonpayable,
    bool DispatcherNonpayableFallback) {
  Function Result;
  Result.Name = Name.str();
  constexpr unsigned kRuntimeArgs = 4;
  std::vector<std::string> ArgumentNames(F.arg_size());
  ParameterTypeMap ParameterTypes;
  auto NameIsTaken = [&](const std::string &Candidate) {
    if (StorageSlots != nullptr) {
      for (const auto &Entry : *StorageSlots) {
        if (Entry.second.Name == Candidate) {
          return true;
        }
      }
    }
    if (ParameterTypes.count(Candidate) != 0) {
      return true;
    }
    for (const std::string &Used : ArgumentNames) {
      if (!Used.empty() && Used == Candidate) {
        return true;
      }
    }
    return false;
  };
  auto AssignEntryExtraArgNames = [&]() {
    for (unsigned I = kRuntimeArgs; I < F.arg_size(); ++I) {
      const llvm::Argument *Arg = F.getArg(I);
      if (Arg == nullptr || !Arg->getType()->isIntegerTy(256)) {
        continue;
      }
      const std::string BaseName = "arg" + std::to_string(I - kRuntimeArgs);
      std::string LocalName = BaseName;
      unsigned Suffix = 1;
      while (NameIsTaken(LocalName)) {
        LocalName = BaseName + "_" + std::to_string(Suffix++);
      }
      ArgumentNames[I] = LocalName;
      ParameterTypes.emplace(LocalName, "uint256");
    }
  };

  if (Mode == OutlinedEntryMode::InternalHelper) {
    Result.Kind = FunctionKind::Function;
    Result.Visibility = "internal";
    for (unsigned I = kRuntimeArgs; I < F.arg_size(); ++I) {
      const llvm::Argument *Arg = F.getArg(I);
      if (Arg == nullptr || !Arg->getType()->isIntegerTy(256)) {
        continue;
      }
      std::string ParamName = "arg" + std::to_string(I - kRuntimeArgs);
      ArgumentNames[I] = ParamName;
      Result.Parameters.push_back(
          Parameter{TypeRef{"uint256"}, ParamName, /*DataLocation=*/"", false});
      ParameterTypes.emplace(ParamName, "uint256");
    }
    Result.Returns = readReturnsWithContext(F, StorageSlots, &ParameterTypes,
                                            &ArgumentNames);
  } else if (Mode == OutlinedEntryMode::Fallback) {
    Result.Kind = FunctionKind::Fallback;
    Result.Visibility = "external";
    // fallback() may only be payable or nonpayable; the payability pass leaves
    // notdec.solidity.nonpayable on the entry when a callvalue guard existed.
    const bool Nonpayable =
        hasTruthyFunctionMetadata(F, "notdec.solidity.nonpayable") ||
        DispatcherNonpayableFallback;
    Result.StateMutability = Nonpayable ? "" : "payable";
    AssignEntryExtraArgNames();
    // Solidity 0.8 forbids arbitrary parameters/returns on fallback().
    Result.Returns.clear();
  } else {
    Result.Kind = FunctionKind::Function;
    Result.Visibility = "public";
    const bool IsPayable = functionIsPayable(F, HasSiblingNonpayable);
    if (IsPayable) {
      Result.StateMutability = "payable";
    }
    AssignEntryExtraArgNames();
    Result.Returns = readReturnsWithContext(F, StorageSlots, &ParameterTypes,
                                            &ArgumentNames, &Result.Name,
                                            /*AllowDynamic=*/true);
  }
  const bool BodyIsPayable =
      Mode == OutlinedEntryMode::Fallback
          ? Result.StateMutability == "payable"
          : (Mode == OutlinedEntryMode::PublicSelector &&
             Result.StateMutability == "payable");

  std::vector<std::string> ReturnTypes;
  ReturnTypes.reserve(Result.Returns.size());
  for (const Parameter &Param : Result.Returns) {
    ReturnTypes.push_back(Param.Type.Name);
  }
  injectNarrowStateVariableTypes(ParameterTypes);
  Result.Body = readBody(F, StorageSlots, &ArgumentNames, &ParameterTypes,
                         &ReturnTypes, EventParamTypes, Helpers, BodyIsPayable);

  if (Mode != OutlinedEntryMode::InternalHelper && Result.Body.has_value()) {
    // Outlined selector bodies can capture pre-region SSA values as extra
    // i256 formals.  Those are not Solidity parameters on public_0x... entries
    // or fallback(); materialize the dispatcher call-site argument as a local
    // initializer so the emitted function stays parameterless and compilable.
    std::vector<Statement> Prelude;
    bool FallbackHasUnrenderableUsedExtraArg = false;
    for (unsigned I = kRuntimeArgs; I < F.arg_size(); ++I) {
      const llvm::Argument *Arg = F.getArg(I);
      if (Arg == nullptr || Arg->use_empty() ||
          !Arg->getType()->isIntegerTy(256)) {
        continue;
      }
      const std::string &LocalName = ArgumentNames[I];
      if (LocalName.empty()) {
        continue;
      }
      const std::size_t ExtraIndex = I - kRuntimeArgs;
      ExprPtr Initializer;
      if (ExtraIndex < ExtraArgValues.size()) {
        if (std::optional<ExprPtr> Rendered =
                detail::renderOutlinedArgumentValue(
                    ExtraArgValues[ExtraIndex], StorageSlots, Helpers)) {
          Initializer = std::move(*Rendered);
        }
      }
      if (Initializer == nullptr) {
        if (Mode == OutlinedEntryMode::PublicSelector) {
          // A public selector entry can carry the extra word as a real
          // function parameter instead of fabricating a zero initializer.
          Result.Parameters.push_back(
              Parameter{TypeRef{"uint256"}, LocalName, /*DataLocation=*/"",
                        false});
          continue;
        }
        // Fallback mode must never silently emit `= 0`.  readContract
        // downgrades such candidates to InternalHelper before this point; if
        // one still reaches here, leave the body unrecovered rather than
        // fabricating an argument value.
        FallbackHasUnrenderableUsedExtraArg = true;
        break;
      }
      Prelude.push_back(Statement{VariableDeclarationStatement{
          std::vector<std::optional<VariableDeclaration>>{
              VariableDeclaration{TypeRef{"uint256"}, "", LocalName}},
          std::move(Initializer)}});
    }
    if (FallbackHasUnrenderableUsedExtraArg) {
      Result.Body = std::nullopt;
      return Result;
    }
    if (!Prelude.empty()) {
      auto InsertPos = Result.Body->Statements.begin();
      while (InsertPos != Result.Body->Statements.end()) {
        const auto *Comment =
            std::get_if<CommentStatement>(&InsertPos->Node);
        if (Comment == nullptr ||
            !llvm::StringRef(Comment->Text).starts_with("// block_")) {
          break;
        }
        ++InsertPos;
      }
      Result.Body->Statements.insert(InsertPos, Prelude.begin(), Prelude.end());
    }
  }
  return Result;
}

Function Reader::readHelperFunction(const llvm::Function &F,
                                    const StorageSlotMap *StorageSlots,
                                    const EventParamTypeMap *EventParamTypes,
                                    const HelperRenderMap *Helpers) {
  Function Result;
  Result.Name = sanitizeIdentifier(F.getName());
  Result.Visibility = "internal";

  // The first four LLVM arguments are the runtime pointers, which are implicit
  // in Solidity; the remaining i256 formals are the outlined call arguments.
  constexpr unsigned kRuntimeArgs = 4;
  std::vector<std::string> ArgumentNames(F.arg_size());
  ParameterTypeMap ParameterTypes;
  for (unsigned I = kRuntimeArgs; I < F.arg_size(); ++I) {
    std::string Name = "arg" + std::to_string(I - kRuntimeArgs);
    ArgumentNames[I] = Name;
    Result.Parameters.push_back(
        Parameter{TypeRef{"uint256"}, Name, /*DataLocation=*/"", false});
    ParameterTypes.emplace(Name, "uint256");
  }

  Result.Returns = readHelperReturns(F);
  std::vector<std::string> ReturnTypes;
  ReturnTypes.reserve(Result.Returns.size());
  for (const Parameter &Param : Result.Returns) {
    ReturnTypes.push_back(Param.Type.Name);
  }
  injectNarrowStateVariableTypes(ParameterTypes);
  Result.Body =
      readBody(F, StorageSlots, &ArgumentNames, &ParameterTypes, &ReturnTypes,
               EventParamTypes, Helpers);
  return Result;
}

std::vector<Parameter> Reader::readHelperReturns(const llvm::Function &F) {
  std::vector<Parameter> Result;
  llvm::Type *ReturnType = F.getReturnType();
  if (ReturnType->isVoidTy()) {
    return Result;
  }
  if (ReturnType->isIntegerTy(256)) {
    Result.push_back(Parameter{TypeRef{"uint256"}, "ret0"});
    return Result;
  }
  // A struct of words is a multi-value source function: Solidity renders it as
  // a tuple return and the call sites destructure it (see BodyBuilder).
  if (const auto *Struct = llvm::dyn_cast<llvm::StructType>(ReturnType)) {
    std::vector<Parameter> Tuple;
    for (unsigned I = 0; I < Struct->getNumElements(); ++I) {
      if (!Struct->getElementType(I)->isIntegerTy(256)) {
        return Result;
      }
      Tuple.push_back(Parameter{TypeRef{"uint256"}, "ret" + std::to_string(I)});
    }
    if (Tuple.size() >= 2) {
      return Tuple;
    }
  }
  // Non-word helpers are not rendered yet; callers see an unresolved
  // placeholder instead.
  return Result;
}

bool Reader::isHelperRenderCandidate(const llvm::Function &F) {
  // Outlined shared code is not part of the contract ABI: evm2llvm emits it
  // with internal linkage.  Functions named public_* are excluded because
  // SelectorEntryOutliningPass clones selector regions into an internal
  // public__notdec_solidity_selector_inline.body.
  if (F.isDeclaration() || F.getName().starts_with("public_") ||
      !F.hasInternalLinkage()) {
    return false;
  }
  constexpr unsigned kRuntimeArgs = 4;
  if (F.arg_size() < kRuntimeArgs) {
    return false;
  }
  unsigned Index = 0;
  for (const llvm::Argument &Arg : F.args()) {
    if (Index < kRuntimeArgs) {
      if (!Arg.getType()->isPointerTy()) {
        return false;
      }
    } else if (!Arg.getType()->isIntegerTy(256)) {
      return false;
    }
    ++Index;
  }
  const llvm::Type *ReturnType = F.getReturnType();
  if (ReturnType->isVoidTy() || ReturnType->isIntegerTy(256)) {
    return true;
  }
  // A struct of words is a multi-value source function: it is rendered as a
  // Solidity tuple return and destructured at the call sites.
  if (const auto *Struct = llvm::dyn_cast<llvm::StructType>(ReturnType)) {
    if (Struct->getNumElements() < 2) {
      return false;
    }
    for (unsigned I = 0; I < Struct->getNumElements(); ++I) {
      if (!Struct->getElementType(I)->isIntegerTy(256)) {
        return false;
      }
    }
    return true;
  }
  return false;
}

std::set<const llvm::Function *>
Reader::collectHelperCandidates(const llvm::Module &M,
                                const std::vector<const llvm::Function *> &Roots) {
  (void)M;
  std::set<const llvm::Function *> Candidates;
  std::set<const llvm::Function *> Visited;
  std::vector<const llvm::Function *> Worklist = Roots;
  while (!Worklist.empty()) {
    const llvm::Function *F = Worklist.back();
    Worklist.pop_back();
    if (F == nullptr || !Visited.insert(F).second) {
      continue;
    }
    for (const llvm::BasicBlock &BB : *F) {
      for (const llvm::Instruction &I : BB) {
        const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
        if (Call == nullptr) {
          continue;
        }
        const llvm::Function *Callee = Call->getCalledFunction();
        if (Callee == nullptr || !isHelperRenderCandidate(*Callee)) {
          continue;
        }
        if (Candidates.insert(Callee).second) {
          Worklist.push_back(Callee);
        }
      }
    }
  }
  return Candidates;
}

Block Reader::readBody(const llvm::Function &F,
                       const StorageSlotMap *StorageSlots,
                       const std::vector<std::string> *ArgumentNames,
                       const ParameterTypeMap *ParameterTypes,
                       const std::vector<std::string> *ReturnTypes,
                       const EventParamTypeMap *EventParamTypes,
                       const HelperRenderMap *Helpers, bool IsPayable) {
  return BodyBuilder::readBody(F, StorageSlots, ArgumentNames, ParameterTypes,
                               ReturnTypes, EventParamTypes, Helpers, IsPayable);
}

std::vector<Parameter> Reader::readReturns(const llvm::Function &F) {
  return readReturnsWithContext(F, nullptr, nullptr, nullptr);
}

void Reader::applyFunctionNameAndParams(llvm::StringRef IRName,
                                        Function &Result) {
  ParsedPublicName Parsed = parsePublicFunctionName(IRName);
  if (Parsed.IsSelector) {
    Result.Name = "public_" + Parsed.Selector;
    return;
  }
  Result.Name = Parsed.BaseName.empty()
                    ? "public_unknown"
                    : sanitizeIdentifier(Parsed.BaseName);
  Result.Parameters = parseAbiParameters(Parsed.EncodedParams);
}

std::vector<Parameter> Reader::parseAbiParameters(llvm::StringRef Encoded) {
  std::vector<Parameter> Result;
  if (Encoded.empty()) {
    return Result;
  }
  llvm::SmallVector<llvm::StringRef, 8> Parts;
  Encoded.split(Parts, '_', -1, /*KeepEmpty=*/true);
  for (std::size_t I = 0; I < Parts.size();) {
    if (Parts[I].empty() || !isKnownAbiType(Parts[I])) {
      ++I;
      continue;
    }
    std::string Type = Parts[I].str();
    ++I;
    std::size_t EmptyCount = 0;
    while (I < Parts.size() && Parts[I].empty()) {
      ++EmptyCount;
      ++I;
    }
    for (std::size_t D = 0; D < EmptyCount / 2; ++D) {
      Type += "[]";
    }
    Parameter Param{TypeRef{Type},
                    "arg" + std::to_string(Result.size())};
    // Dynamic ABI parameters need an explicit data location on function
    // signatures.  Public/external inputs come from calldata; this covers
    // bytes/string as well as every T[] dynamic array (and T[][], ...).
    if (Type == "string" || Type == "bytes" ||
        Type.find('[') != std::string::npos) {
      Param.DataLocation = "calldata";
    }
    Result.push_back(std::move(Param));
  }
  return Result;
}

bool Reader::isKnownAbiType(llvm::StringRef Type) {
  return isKnownAbiTypeName(Type);
}

std::string Reader::sanitizeIdentifier(llvm::StringRef Name) {
  std::string Result;
  Result.reserve(Name.size());
  for (char C : Name) {
    unsigned char UC = static_cast<unsigned char>(C);
    if (std::isalnum(UC) || C == '_') {
      Result.push_back(C);
    } else {
      Result.push_back('_');
    }
  }
  if (Result.empty()) {
    return "public_unknown";
  }
  if (std::isdigit(static_cast<unsigned char>(Result.front()))) {
    Result.insert(Result.begin(), '_');
  }
  return Result;
}

} // namespace notdec::backend::solidity
