// Strict matcher/folder for pure single-slot storage string/bytes getters.
//
// Two compiler shapes are supported:
//   Family 1: solc legacy storage bytes getter (long-sload loop + ABI pack loop)
//   Family 2: solc via-ir getter (1-loop + outlined memory/ABI helpers)
//
// The folder only fires when the whole reachable function (after entry guard
// requires) is provably the canonical read of one constant storage slot `S`
// encoded as a Solidity bytes/string and returned as a single dynamic ABI
// value.  The folded body keeps the guard `require(...)` statements and emits
// `return __evm_sload_string(S);` or `return __evm_sload_bytes(S);`.

#include "BodyBuilderInternal.h"

#include <llvm/ADT/APInt.h>
#include <llvm/ADT/SmallPtrSet.h>
#include <llvm/ADT/SmallVector.h>
#include <llvm/IR/CFG.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/Instructions.h>
#include <llvm/Support/raw_ostream.h>

#include <cstdint>
#include <cstdlib>
#include <map>
#include <optional>
#include <set>
#include <string>
#include <utility>
#include <vector>

namespace notdec::backend::solidity::detail {
namespace {

using namespace llvm;

constexpr unsigned kRuntimeArgs = 4;

bool storageFoldDebug() {
  const char *Env = std::getenv("NOTDEC_STORAGE_FOLD_DEBUG");
  return Env != nullptr && Env[0] != '\0' && std::string(Env) != "0";
}

void foldDebugMsg(llvm::StringRef Msg, const llvm::Function &F) {
  if (storageFoldDebug()) {
    llvm::errs() << "[storage-fold-step] " << Msg << " fn=" << F.getName()
                 << "\n";
  }
}

// ---------------------------------------------------------------------------
// Keccak-256 (Ethereum padding 0x01..0x80, not NIST SHA3 0x06)
// ---------------------------------------------------------------------------
uint64_t rotl64(uint64_t X, unsigned S) {
  return S == 0 ? X : ((X << S) | (X >> (64 - S)));
}

APInt keccak256Slot(const APInt &Slot) {
  uint8_t Block[136] = {};
  APInt V = Slot;
  for (int I = 31; I >= 0; --I) {
    Block[I] = static_cast<uint8_t>(V.getLoBits(8).getZExtValue());
    V = V.lshr(8);
  }
  Block[32] ^= 0x01;
  Block[135] ^= 0x80;

  uint64_t A[5][5] = {};
  for (unsigned Idx = 0; Idx < 17; ++Idx) {
    uint64_t Lane = 0;
    for (unsigned B = 0; B < 8; ++B) {
      Lane |= static_cast<uint64_t>(Block[Idx * 8 + B]) << (8 * B);
    }
    A[Idx % 5][Idx / 5] = Lane;
  }

  static const uint64_t RC[24] = {
      0x0000000000000001ULL, 0x0000000000008082ULL, 0x800000000000808aULL,
      0x8000000080008000ULL, 0x000000000000808bULL, 0x0000000080000001ULL,
      0x8000000080008081ULL, 0x8000000000008009ULL, 0x000000000000008aULL,
      0x0000000000000088ULL, 0x0000000080008009ULL, 0x000000008000000aULL,
      0x000000008000808bULL, 0x800000000000008bULL, 0x8000000000008089ULL,
      0x8000000000008003ULL, 0x8000000000008002ULL, 0x8000000000000080ULL,
      0x000000000000800aULL, 0x800000008000000aULL, 0x8000000080008081ULL,
      0x8000000000008080ULL, 0x0000000080000001ULL, 0x8000000080008008ULL};
  static const unsigned Rho[5][5] = {
      {0, 36, 3, 41, 18},
      {1, 44, 10, 45, 2},
      {62, 6, 43, 15, 61},
      {28, 55, 25, 21, 56},
      {27, 20, 39, 8, 14}};

  for (unsigned Round = 0; Round < 24; ++Round) {
    uint64_t C[5] = {};
    for (unsigned X = 0; X < 5; ++X) {
      C[X] = A[X][0] ^ A[X][1] ^ A[X][2] ^ A[X][3] ^ A[X][4];
    }
    uint64_t D[5] = {};
    for (unsigned X = 0; X < 5; ++X) {
      D[X] = C[(X + 4) % 5] ^ rotl64(C[(X + 1) % 5], 1);
    }
    for (unsigned X = 0; X < 5; ++X) {
      for (unsigned Y = 0; Y < 5; ++Y) {
        A[X][Y] ^= D[X];
      }
    }
    uint64_t B[5][5] = {};
    for (unsigned X = 0; X < 5; ++X) {
      for (unsigned Y = 0; Y < 5; ++Y) {
        B[Y][(2 * X + 3 * Y) % 5] = rotl64(A[X][Y], Rho[X][Y]);
      }
    }
    for (unsigned X = 0; X < 5; ++X) {
      for (unsigned Y = 0; Y < 5; ++Y) {
        A[X][Y] = B[X][Y] ^ ((~B[(X + 1) % 5][Y]) & B[(X + 2) % 5][Y]);
      }
    }
    A[0][0] ^= RC[Round];
  }

  uint8_t Digest[32];
  for (unsigned I = 0; I < 32; ++I) {
    unsigned LaneIdx = I / 8;
    uint64_t Lane = A[LaneIdx % 5][LaneIdx / 5];
    Digest[I] = static_cast<uint8_t>((Lane >> (8 * (I % 8))) & 0xff);
  }
  APInt Out(256, 0);
  for (unsigned I = 0; I < 32; ++I) {
    Out = (Out << 8) | APInt(256, Digest[I]);
  }
  return Out;
}

// ---------------------------------------------------------------------------
// Small helpers
// ---------------------------------------------------------------------------
StringRef calleeName(const CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  return Callee == nullptr ? StringRef() : Callee->getName();
}

bool isAnnotationCall(const CallBase &Call) {
  StringRef Name = calleeName(Call);
  return Name == "notdec_solidity_rewrite_storage_bytes_encoding" ||
         Name == "notdec_solidity_rewrite_memory_allocation_pointer_bounds" ||
         Name == "notdec_solidity_memory_allocation" ||
         Name == "notdec_solidity_rewrite_abi_return" ||
         Name == "notdec_solidity_rewrite_hidden" ||
         Name == "notdec_solidity_rewrite_revert" ||
         Name == "notdec_solidity_rewrite_payability_guard" ||
         Name == "notdec_evm_calldata_min_size" ||
         Name == "notdec_solidity_cfg_rewrite_payability_guard";
}

bool isSlotAllocaPointer(const Value *Ptr) {
  return isa_and_nonnull<AllocaInst>(Ptr);
}

bool isPureEvmBuiltinCall(const CallBase &Call) {
  StringRef Name = calleeName(Call);
  return Name == "evm_add" || Name == "evm_sub" || Name == "evm_mul" ||
         Name == "evm_div" || Name == "evm_sdiv" || Name == "evm_mod" ||
         Name == "evm_smod" || Name == "evm_addmod" || Name == "evm_mulmod" ||
         Name == "evm_exp" || Name == "evm_signextend" || Name == "evm_lt" ||
         Name == "evm_gt" || Name == "evm_slt" || Name == "evm_sgt" ||
         Name == "evm_eq" || Name == "evm_iszero" || Name == "evm_and" ||
         Name == "evm_or" || Name == "evm_xor" || Name == "evm_not" ||
         Name == "evm_byte" || Name == "evm_shl" || Name == "evm_shr" ||
         Name == "evm_sar";
}

bool constIntEquals(const Value *V, uint64_t Expected) {
  const auto *CI = dyn_cast_or_null<ConstantInt>(V);
  if (CI == nullptr) {
    return false;
  }
  return CI->getValue() == APInt(CI->getBitWidth(), Expected);
}

bool callHasWordArgs(const CallBase &Call, SmallVectorImpl<const Value *> &Out) {
  bool SawPtr = false;
  for (const Value *Arg : Call.args()) {
    if (Arg->getType()->isPointerTy()) {
      if (!SawPtr) {
        SawPtr = true;
        continue;
      }
      return false;
    }
    if (Arg->getType()->isIntegerTy(256)) {
      Out.push_back(Arg);
      continue;
    }
    // Non-pointer non-word argument (e.g. i1) is not a Yul word.
    return false;
  }
  return true;
}

// ---------------------------------------------------------------------------
// Linear forms over SSA values (canonicalizes ptrtoint/inttoptr chains)
// ---------------------------------------------------------------------------
struct LinearForm {
  std::map<const Value *, int64_t> Terms;
  int64_t Const = 0;

  void addTerm(const Value *V, int64_t C) {
    if (C == 0) {
      return;
    }
    auto It = Terms.find(V);
    int64_t Next = (It == Terms.end() ? 0 : It->second) + C;
    if (Next == 0) {
      if (It != Terms.end()) {
        Terms.erase(It);
      }
    } else if (It == Terms.end()) {
      Terms.emplace(V, Next);
    } else {
      It->second = Next;
    }
  }
};

bool sameForm(const LinearForm &A, const LinearForm &B) {
  return A.Const == B.Const && A.Terms == B.Terms;
}

LinearForm addForms(const LinearForm &A, const LinearForm &B, int64_t SignB) {
  LinearForm R = A;
  R.Const += SignB * B.Const;
  for (const auto &Entry : B.Terms) {
    R.addTerm(Entry.first, SignB * Entry.second);
  }
  return R;
}

bool isConstForm(const LinearForm &F, int64_t C) {
  return F.Terms.empty() && F.Const == C;
}

struct FoldCtx {
  const Module &M;
  bool EnableUniformArgs = true;
  std::map<const Value *, const Value *> Aliases;
  mutable std::map<const Argument *, std::optional<int64_t>> UniformCache;

  const Value *resolveAlias(const Value *V) const {
    for (unsigned Depth = 0; Depth < 16 && V != nullptr; ++Depth) {
      auto It = Aliases.find(V);
      if (It == Aliases.end() || It->second == V) {
        break;
      }
      V = It->second;
    }
    return V;
  }

  bool uniformConst(const Argument *A, int64_t &Out) const {
    if (!EnableUniformArgs || A == nullptr) {
      return false;
    }
    auto CacheIt = UniformCache.find(A);
    if (CacheIt != UniformCache.end()) {
      if (CacheIt->second.has_value()) {
        Out = *CacheIt->second;
        return true;
      }
      return false;
    }
    const llvm::Function *F = A->getParent();
    bool SawCall = false;
    bool All = F != nullptr;
    std::optional<int64_t> Common;
    if (All) {
      for (const Use &U : F->uses()) {
        const auto *Call = dyn_cast<CallBase>(U.getUser());
        if (Call == nullptr || Call->getCalledFunction() != F ||
            A->getArgNo() >= Call->arg_size()) {
          All = false;
          break;
        }
        const auto *CI =
            dyn_cast<ConstantInt>(Call->getArgOperand(A->getArgNo()));
        if (CI == nullptr || !CI->getValue().isSignedIntN(63)) {
          All = false;
          break;
        }
        int64_t Value = CI->getValue().getSExtValue();
        if (!Common.has_value()) {
          Common = Value;
        } else if (*Common != Value) {
          All = false;
          break;
        }
        SawCall = true;
      }
    }
    std::optional<int64_t> Result;
    if (All && SawCall && Common.has_value()) {
      Result = *Common;
      Out = *Common;
    }
    UniformCache[A] = Result;
    return Result.has_value();
  }

  std::optional<LinearForm> linearizePtr(const Value *Ptr,
                                         unsigned Depth = 0) const;

  std::optional<LinearForm> linearize(const Value *V,
                                      unsigned Depth = 0) const {
    if (V == nullptr || Depth > 64) {
      return std::nullopt;
    }
    auto AliasIt = Aliases.find(V);
    if (AliasIt != Aliases.end() && AliasIt->second != V) {
      return linearize(AliasIt->second, Depth + 1);
    }
    if (const auto *CI = dyn_cast<ConstantInt>(V)) {
      LinearForm F;
      if (CI->getValue().isSignedIntN(63)) {
        F.Const = CI->getValue().getSExtValue();
      } else {
        F.addTerm(V, 1);
      }
      return F;
    }
    if (const auto *A = dyn_cast<Argument>(V)) {
      int64_t C = 0;
      if (uniformConst(A, C)) {
        LinearForm F;
        F.Const = C;
        return F;
      }
      LinearForm F;
      F.addTerm(A, 1);
      return F;
    }
    if (const auto *PTI = dyn_cast<PtrToIntInst>(V)) {
      return linearizePtr(PTI->getOperand(0), Depth + 1);
    }
    if (V->getType()->isPointerTy()) {
      return linearizePtr(V, Depth + 1);
    }
    if (const auto *BO = dyn_cast<BinaryOperator>(V)) {
      if (BO->getOpcode() == Instruction::Add ||
          BO->getOpcode() == Instruction::Sub) {
        auto L = linearize(BO->getOperand(0), Depth + 1);
        auto R = linearize(BO->getOperand(1), Depth + 1);
        if (!L || !R) {
          return std::nullopt;
        }
        return addForms(*L, *R, BO->getOpcode() == Instruction::Add ? 1 : -1);
      }
    }
    LinearForm F;
    F.addTerm(V, 1);
    return F;
  }
};

std::optional<LinearForm> FoldCtx::linearizePtr(const Value *Ptr,
                                                unsigned Depth) const {
  if (Ptr == nullptr || Depth > 64) {
    return std::nullopt;
  }
  if (isa<ConstantPointerNull>(Ptr)) {
    return LinearForm{};
  }
  if (const auto *ITP = dyn_cast<IntToPtrInst>(Ptr)) {
    return linearize(ITP->getOperand(0), Depth + 1);
  }
  if (const auto *CE = dyn_cast<ConstantExpr>(Ptr)) {
    if (CE->getOpcode() == Instruction::IntToPtr) {
      return linearize(CE->getOperand(0), Depth + 1);
    }
  }
  LinearForm F;
  F.addTerm(Ptr, 1);
  return F;
}

bool formsEqual(const std::optional<LinearForm> &A, const LinearForm &B) {
  return A.has_value() && sameForm(*A, B);
}

bool formsEqual(const std::optional<LinearForm> &A,
                const std::optional<LinearForm> &B) {
  return A.has_value() && B.has_value() && sameForm(*A, *B);
}

// ---------------------------------------------------------------------------
// Slot/raw-word helpers
// ---------------------------------------------------------------------------
bool resolveSlotConstant(const Value *V, const FoldCtx &Ctx, APInt &Out) {
  if (const auto *CI = dyn_cast_or_null<ConstantInt>(V)) {
    if (CI->getBitWidth() == 256) {
      Out = CI->getValue();
      return true;
    }
    return false;
  }
  const auto *Call = dyn_cast_or_null<CallBase>(V);
  if (Call == nullptr || calleeName(*Call) != "evm.storage.slot") {
    return false;
  }
  SmallVector<const Value *, 4> Words;
  if (!callHasWordArgs(*Call, Words) || Words.size() != 1) {
    return false;
  }
  const auto *CI = dyn_cast<ConstantInt>(Words[0]);
  if (CI == nullptr || CI->getBitWidth() != 256) {
    return false;
  }
  Out = CI->getValue();
  return true;
}

bool isSlotValue(const Value *V, const FoldCtx &Ctx, const APInt &Slot) {
  APInt Parsed;
  return resolveSlotConstant(V, Ctx, Parsed) && Parsed == Slot;
}

// ---------------------------------------------------------------------------
// Arithmetic pattern helpers
// ---------------------------------------------------------------------------
bool matchLShrOne(const Value *V, const Value *&Word) {
  if (const auto *BO = dyn_cast_or_null<BinaryOperator>(V)) {
    if (BO->getOpcode() == Instruction::LShr &&
        constIntEquals(BO->getOperand(1), 1)) {
      Word = BO->getOperand(0);
      return true;
    }
    if (BO->getOpcode() == Instruction::UDiv &&
        constIntEquals(BO->getOperand(1), 2)) {
      Word = BO->getOperand(0);
      return true;
    }
  }
  const auto *Call = dyn_cast_or_null<CallBase>(V);
  if (Call != nullptr) {
    SmallVector<const Value *, 4> Words;
    if (callHasWordArgs(*Call, Words) && Words.size() == 2) {
      if (calleeName(*Call) == "evm_shr") {
        // Yul shr(shift, value)
        if (constIntEquals(Words[0], 1)) {
          Word = Words[1];
          return true;
        }
      }
      if (calleeName(*Call) == "evm_div" &&
          constIntEquals(Words[1], 2)) {
        Word = Words[0];
        return true;
      }
    }
  }
  return false;
}

bool matchAndMask(const Value *V, const Value *&Operand, const APInt &Mask) {
  if (Mask.getBitWidth() != 256) {
    return false;
  }
  if (const auto *BO = dyn_cast_or_null<BinaryOperator>(V)) {
    if (BO->getOpcode() == Instruction::And) {
      for (unsigned I = 0; I < 2; ++I) {
        const auto *C1 = dyn_cast<ConstantInt>(BO->getOperand(I));
        if (C1 != nullptr && C1->getBitWidth() == 256 &&
            C1->getValue() == Mask) {
          Operand = BO->getOperand(1 - I);
          return true;
        }
      }
    }
  }
  const auto *Call = dyn_cast_or_null<CallBase>(V);
  if (Call != nullptr && calleeName(*Call) == "evm_and") {
    SmallVector<const Value *, 4> Words;
    if (callHasWordArgs(*Call, Words) && Words.size() == 2) {
      for (unsigned I = 0; I < 2; ++I) {
        const auto *C1 = dyn_cast<ConstantInt>(Words[I]);
        if (C1 != nullptr && C1->getValue() == Mask) {
          Operand = Words[1 - I];
          return true;
        }
      }
    }
  }
  return false;
}

bool matchAndOne(const Value *V, const Value *&Operand) {
  return matchAndMask(V, Operand, APInt(256, 1));
}

bool matchDivByConst(const Value *V, const Value *&Dividend, uint64_t Divisor) {
  if (const auto *BO = dyn_cast_or_null<BinaryOperator>(V)) {
    if (BO->getOpcode() == Instruction::UDiv &&
        constIntEquals(BO->getOperand(1), Divisor)) {
      Dividend = BO->getOperand(0);
      return true;
    }
    const unsigned ShiftForDivisor =
        Divisor == 32 ? 5 : (Divisor == 256 ? 8 : 0);
    if (ShiftForDivisor != 0 && BO->getOpcode() == Instruction::LShr &&
        constIntEquals(BO->getOperand(1), ShiftForDivisor)) {
      Dividend = BO->getOperand(0);
      return true;
    }
  }
  const auto *Call = dyn_cast_or_null<CallBase>(V);
  if (Call != nullptr) {
    SmallVector<const Value *, 4> Words;
    if (!callHasWordArgs(*Call, Words) || Words.size() != 2) {
      return false;
    }
    if (calleeName(*Call) == "evm_div" &&
        constIntEquals(Words[1], Divisor)) {
      Dividend = Words[0];
      return true;
    }
    const unsigned ShiftForDivisor =
        Divisor == 32 ? 5 : (Divisor == 256 ? 8 : 0);
    if (calleeName(*Call) == "evm_shr" && ShiftForDivisor != 0 &&
        constIntEquals(Words[0], ShiftForDivisor)) {
      Dividend = Words[1];
      return true;
    }
  }
  return false;
}

bool matchMulByConst(const Value *V, const Value *&Multiplicand,
                     uint64_t Multiplier) {
  if (const auto *BO = dyn_cast_or_null<BinaryOperator>(V);
      BO != nullptr && BO->getOpcode() == Instruction::Mul) {
    if (constIntEquals(BO->getOperand(1), Multiplier)) {
      Multiplicand = BO->getOperand(0);
      return true;
    }
    if (constIntEquals(BO->getOperand(0), Multiplier)) {
      Multiplicand = BO->getOperand(1);
      return true;
    }
  }
  const auto *Call = dyn_cast_or_null<CallBase>(V);
  if (Call != nullptr && calleeName(*Call) == "evm_mul") {
    SmallVector<const Value *, 4> Words;
    if (callHasWordArgs(*Call, Words) && Words.size() == 2) {
      if (constIntEquals(Words[0], Multiplier)) {
        Multiplicand = Words[1];
        return true;
      }
      if (constIntEquals(Words[1], Multiplier)) {
        Multiplicand = Words[0];
        return true;
      }
    }
  }
  return false;
}

bool matchShlByConst(const Value *V, const Value *&ValueToShift,
                     uint64_t Shift) {
  if (const auto *BO = dyn_cast_or_null<BinaryOperator>(V);
      BO != nullptr && BO->getOpcode() == Instruction::Shl) {
    if (constIntEquals(BO->getOperand(1), Shift)) {
      ValueToShift = BO->getOperand(0);
      return true;
    }
  }
  const auto *Call = dyn_cast_or_null<CallBase>(V);
  if (Call != nullptr && calleeName(*Call) == "evm_shl") {
    SmallVector<const Value *, 4> Words;
    if (callHasWordArgs(*Call, Words) && Words.size() == 2) {
      // Yul shl(shift, value)
      if (constIntEquals(Words[0], Shift)) {
        ValueToShift = Words[1];
        return true;
      }
    }
  }
  return false;
}

bool matchAlignUp32(const Value *V, FoldCtx &Ctx, const Value *Base) {
  if (V == nullptr || Base == nullptr) {
    return false;
  }
  auto BaseForm = Ctx.linearize(Base);
  if (!BaseForm) {
    return false;
  }
  LinearForm Plus31 = *BaseForm;
  Plus31.Const += 31;

  // (base + 31) & ~31
  if (const auto *BO = dyn_cast_or_null<BinaryOperator>(V);
      BO != nullptr && BO->getOpcode() == Instruction::And) {
    for (unsigned I = 0; I < 2; ++I) {
      const auto *Mask = dyn_cast<ConstantInt>(BO->getOperand(1 - I));
      if (Mask == nullptr || Mask->getBitWidth() != 256) {
        continue;
      }
      APInt M = Mask->getValue();
      if ((M & APInt(256, 31)) != 0 || !(~M).ult(APInt(256, 32))) {
        continue;
      }
      auto AddForm = Ctx.linearize(BO->getOperand(I));
      if (formsEqual(AddForm, Plus31)) {
        return true;
      }
    }
  }
  // ((base + 31) / 32) << 5  (legacy codegen spelling)
  const Value *Inner = nullptr;
  if (matchShlByConst(V, Inner, 5)) {
    const Value *Dividend = nullptr;
    if (matchDivByConst(Inner, Dividend, 32) && Dividend != nullptr) {
      auto DividendForm = Ctx.linearize(Dividend);
      if (formsEqual(DividendForm, Plus31)) {
        return true;
      }
    }
  }
  if (matchMulByConst(V, Inner, 32)) {
    const Value *Dividend = nullptr;
    if (matchDivByConst(Inner, Dividend, 32) && Dividend != nullptr) {
      auto DividendForm = Ctx.linearize(Dividend);
      if (formsEqual(DividendForm, Plus31)) {
        return true;
      }
    }
  }
  return false;
}

bool matchAllocSize(const Value *V, FoldCtx &Ctx, const Value *Len) {
  const auto *BO = dyn_cast_or_null<BinaryOperator>(V);
  if (BO == nullptr || BO->getOpcode() != Instruction::Add) {
    return false;
  }
  for (unsigned I = 0; I < 2; ++I) {
    if (constIntEquals(BO->getOperand(1 - I), 32) &&
        matchAlignUp32(BO->getOperand(I), Ctx, Len)) {
      return true;
    }
  }
  return false;
}

bool matchShortDataFromRaw(const Value *V, const Value *Raw, FoldCtx &Ctx) {
  if (V == nullptr || Raw == nullptr) {
    return false;
  }
  const Value *Op = nullptr;
  if (matchAndMask(V, Op, ~APInt(256, 0xff))) {
    return Op == Raw;
  }
  const Value *Inner = nullptr;
  if (matchShlByConst(V, Inner, 8)) {
    const Value *Dividend = nullptr;
    if (matchDivByConst(Inner, Dividend, 256) && Dividend == Raw) {
      return true;
    }
  }
  return false;
}

bool matchLenZeroCondition(const Value *Cond, FoldCtx &Ctx,
                           const Value *LenCanon, bool &ZeroWhenTrue) {
  const auto *Cmp = dyn_cast_or_null<ICmpInst>(Cond);
  if (Cmp == nullptr) {
    return false;
  }
  auto LenForm = Ctx.linearize(LenCanon);
  if (!LenForm) {
    return false;
  }
  auto F0 = Ctx.linearize(Cmp->getOperand(0));
  auto F1 = Ctx.linearize(Cmp->getOperand(1));
  if (!F0 || !F1) {
    return false;
  }
  ICmpInst::Predicate Pred = Cmp->getPredicate();
  if (sameForm(*F0, *LenForm) && isConstForm(*F1, 0)) {
    // Pred relative to Len ? 0
  } else if (sameForm(*F1, *LenForm) && isConstForm(*F0, 0)) {
    Pred = ICmpInst::getSwappedPredicate(Pred);
  } else {
    return false;
  }
  if (Pred == ICmpInst::ICMP_EQ) {
    ZeroWhenTrue = true;
    return true;
  }
  if (Pred == ICmpInst::ICMP_NE) {
    ZeroWhenTrue = false;
    return true;
  }
  return false;
}

bool matchLenThreshold32(const Value *Cond, FoldCtx &Ctx,
                         const Value *LenCanon, bool &TrueMeansLong) {
  const auto *Cmp = dyn_cast_or_null<ICmpInst>(Cond);
  if (Cmp == nullptr) {
    return false;
  }
  auto LenForm = Ctx.linearize(LenCanon);
  auto F0 = Ctx.linearize(Cmp->getOperand(0));
  auto F1 = Ctx.linearize(Cmp->getOperand(1));
  if (!LenForm || !F0 || !F1) {
    return false;
  }
  ICmpInst::Predicate Pred = Cmp->getPredicate();
  int64_t C = 0;
  bool LenIsLHS = false;
  if (sameForm(*F0, *LenForm) && F1->Terms.empty() && F1->Const >= 0) {
    LenIsLHS = true;
    C = F1->Const;
  } else if (sameForm(*F1, *LenForm) && F0->Terms.empty() && F0->Const >= 0) {
    LenIsLHS = false;
    C = F0->Const;
    Pred = ICmpInst::getSwappedPredicate(Pred);
  } else {
    return false;
  }
  (void)LenIsLHS;
  if (Pred == ICmpInst::ICMP_UGT && C == 31) {
    TrueMeansLong = true;
    return true;
  }
  if (Pred == ICmpInst::ICMP_UGE && C == 32) {
    TrueMeansLong = true;
    return true;
  }
  if (Pred == ICmpInst::ICMP_ULT && C == 32) {
    TrueMeansLong = false;
    return true;
  }
  if (Pred == ICmpInst::ICMP_ULE && C == 31) {
    TrueMeansLong = false;
    return true;
  }
  return false;
}

bool matchLessThan(const Value *Cond, FoldCtx &Ctx, const LinearForm &LessF,
                   const LinearForm &GreaterF, bool &TrueIsLess) {
  const auto *Cmp = dyn_cast_or_null<ICmpInst>(Cond);
  if (Cmp == nullptr) {
    return false;
  }
  auto F0 = Ctx.linearize(Cmp->getOperand(0));
  auto F1 = Ctx.linearize(Cmp->getOperand(1));
  if (!F0 || !F1) {
    return false;
  }
  ICmpInst::Predicate Pred = Cmp->getPredicate();
  if (sameForm(*F0, LessF) && sameForm(*F1, GreaterF)) {
    if (Pred == ICmpInst::ICMP_ULT) {
      TrueIsLess = true;
      return true;
    }
    if (Pred == ICmpInst::ICMP_UGE) {
      TrueIsLess = false;
      return true;
    }
    return false;
  }
  if (sameForm(*F0, GreaterF) && sameForm(*F1, LessF)) {
    if (Pred == ICmpInst::ICMP_UGT) {
      TrueIsLess = true;
      return true;
    }
    if (Pred == ICmpInst::ICMP_ULE) {
      TrueIsLess = false;
      return true;
    }
    return false;
  }
  return false;
}

bool matchNonZeroCond(const Value *Cond, FoldCtx &Ctx,
                      const Value *LenCanon, bool &TrueMeansNonZero) {
  const auto *Cmp = dyn_cast_or_null<ICmpInst>(Cond);
  if (Cmp == nullptr) {
    return false;
  }
  auto LenForm = Ctx.linearize(LenCanon);
  auto F0 = Ctx.linearize(Cmp->getOperand(0));
  auto F1 = Ctx.linearize(Cmp->getOperand(1));
  if (!LenForm || !F0 || !F1) {
    return false;
  }
  ICmpInst::Predicate Pred = Cmp->getPredicate();
  if (sameForm(*F0, *LenForm) && isConstForm(*F1, 0)) {
    // Len ? 0
  } else if (sameForm(*F1, *LenForm) && isConstForm(*F0, 0)) {
    Pred = ICmpInst::getSwappedPredicate(Pred);
  } else {
    return false;
  }
  if (Pred == ICmpInst::ICMP_NE) {
    TrueMeansNonZero = true;
    return true;
  }
  if (Pred == ICmpInst::ICMP_EQ) {
    TrueMeansNonZero = false;
    return true;
  }
  return false;
}

bool matchNonZeroWord01(const Value *V, FoldCtx &Ctx, const Value *LenCanon) {
  if (const auto *Z = dyn_cast_or_null<ZExtInst>(V)) {
    const Value *Cond = Z->getOperand(0);
    bool TrueMeansNonZero = false;
    if (!matchNonZeroCond(Cond, Ctx, LenCanon, TrueMeansNonZero)) {
      return false;
    }
    return TrueMeansNonZero;
  }
  if (const auto *Sel = dyn_cast_or_null<SelectInst>(V)) {
    bool TrueMeansNonZero = false;
    if (!matchNonZeroCond(Sel->getCondition(), Ctx, LenCanon,
                          TrueMeansNonZero)) {
      return false;
    }
    const Value *TV = Sel->getTrueValue();
    const Value *FV = Sel->getFalseValue();
    if (TrueMeansNonZero) {
      return constIntEquals(TV, 1) && constIntEquals(FV, 0);
    }
    return constIntEquals(TV, 0) && constIntEquals(FV, 1);
  }
  return false;
}

bool matchShortPaddedSize(const Value *V, FoldCtx &Ctx,
                          const Value *LenCanon) {
  if (V == nullptr) {
    return false;
  }
  const Value *Bool = nullptr;
  if (matchShlByConst(V, Bool, 5)) {
    return matchNonZeroWord01(Bool, Ctx, LenCanon);
  }
  if (const auto *Sel = dyn_cast_or_null<SelectInst>(V)) {
    bool TrueMeansNonZero = false;
    if (!matchNonZeroCond(Sel->getCondition(), Ctx, LenCanon,
                          TrueMeansNonZero)) {
      return false;
    }
    const Value *TV = Sel->getTrueValue();
    const Value *FV = Sel->getFalseValue();
    if (TrueMeansNonZero) {
      return constIntEquals(TV, 32) && constIntEquals(FV, 0);
    }
    return constIntEquals(TV, 0) && constIntEquals(FV, 32);
  }
  return false;
}

// ---------------------------------------------------------------------------
// Inline length decode select matcher
// ---------------------------------------------------------------------------
bool matchLowBitCondition(const Value *Cond, const Value *Word,
                          bool &TrueMeansEven) {
  const auto *Cmp = dyn_cast_or_null<ICmpInst>(Cond);
  if (Cmp == nullptr) {
    return false;
  }
  const Value *Low = nullptr;
  bool LowIsLHS = false;
  if (matchAndOne(Cmp->getOperand(0), Low) && Low == Word) {
    LowIsLHS = true;
  } else if (matchAndOne(Cmp->getOperand(1), Low) && Low == Word) {
    LowIsLHS = false;
  } else {
    return false;
  }
  (void)LowIsLHS;
  // Verify the other operand is constant 0.
  ICmpInst::Predicate Pred = Cmp->getPredicate();
  if (LowIsLHS) {
    if (!constIntEquals(Cmp->getOperand(1), 0)) {
      return false;
    }
  } else {
    if (!constIntEquals(Cmp->getOperand(0), 0)) {
      return false;
    }
    Pred = ICmpInst::getSwappedPredicate(Pred);
  }
  if (Pred == ICmpInst::ICMP_EQ) {
    TrueMeansEven = true;
    return true;
  }
  if (Pred == ICmpInst::ICMP_NE) {
    TrueMeansEven = false;
    return true;
  }
  return false;
}

// Returns true and fills Word if Sel is the canonical inline storage bytes
// length decode `(word & 1) == 0 ? (word >> 1) & 127 : word >> 1`.
bool matchInlineDecodeSelect(const SelectInst &Sel, const Value *&Word) {
  const Value *TV = Sel.getTrueValue();
  const Value *FV = Sel.getFalseValue();
  const Value *ShiftWord = nullptr;
  const Value *ShortVal = nullptr;
  const Value *FullVal = nullptr;
  bool TrueIsShort = false;
  if (matchLShrOne(FV, ShiftWord)) {
    FullVal = FV;
    ShortVal = TV;
    TrueIsShort = true;
  } else if (matchLShrOne(TV, ShiftWord)) {
    FullVal = TV;
    ShortVal = FV;
    TrueIsShort = false;
  } else {
    return false;
  }
  const Value *MaskOp = nullptr;
  if (!matchAndMask(ShortVal, MaskOp, APInt(256, 127)) ||
      MaskOp != FullVal) {
    return false;
  }
  bool TrueMeansEven = false;
  if (!matchLowBitCondition(Sel.getCondition(), ShiftWord, TrueMeansEven)) {
    return false;
  }
  // True value is Short when condition means even; True value is Full when
  // condition means odd.
  if (TrueIsShort != TrueMeansEven) {
    return false;
  }
  Word = ShiftWord;
  return true;
}

// ---------------------------------------------------------------------------
// Helper-function validators
// ---------------------------------------------------------------------------
struct DecodeHelperInfo {
  unsigned WordArgNo = 0;
};

void collectReachable(const llvm::Function &F,
                      std::set<const BasicBlock *> &Out) {
  std::vector<const BasicBlock *> Stack;
  Stack.push_back(&F.getEntryBlock());
  while (!Stack.empty()) {
    const BasicBlock *BB = Stack.back();
    Stack.pop_back();
    if (BB == nullptr || !Out.insert(BB).second) {
      continue;
    }
    for (const BasicBlock *Succ : successors(BB)) {
      Stack.push_back(Succ);
    }
  }
}

bool cfgHasCycle(const std::set<const BasicBlock *> &Reach,
                 const BasicBlock *Entry) {
  if (Entry == nullptr || !Reach.count(Entry)) {
    return false;
  }
  std::map<const BasicBlock *, unsigned char> Color;
  std::vector<std::pair<const BasicBlock *, bool>> Stack;
  Stack.push_back({Entry, false});
  while (!Stack.empty()) {
    auto [BB, Expanded] = Stack.back();
    Stack.pop_back();
    if (Expanded) {
      Color[BB] = 2;
      continue;
    }
    unsigned char &State = Color[BB];
    if (State == 1) {
      return true;
    }
    if (State == 2) {
      continue;
    }
    State = 1;
    Stack.push_back({BB, true});
    for (const BasicBlock *Succ : successors(BB)) {
      if (!Reach.count(Succ)) {
        continue;
      }
      if (Color[Succ] == 1) {
        return true;
      }
      if (Color[Succ] == 0) {
        Stack.push_back({Succ, false});
      }
    }
  }
  return false;
}

const Value *stripFreezeCastsAliases(const Value *V, const FoldCtx &Ctx) {
  for (unsigned Depth = 0; Depth < 16 && V != nullptr; ++Depth) {
    const Value *Resolved = Ctx.resolveAlias(V);
    while (const auto *F = dyn_cast<FreezeInst>(Resolved)) {
      Resolved = F->getOperand(0);
    }
    if (const auto *Cast = dyn_cast<CastInst>(Resolved)) {
      V = Cast->getOperand(0);
      continue;
    }
    if (Resolved == V) {
      break;
    }
    V = Resolved;
  }
  return V;
}

bool valueMatchesAlias(const Value *V, const Value *Expected,
                       const FoldCtx &Ctx) {
  if (V == nullptr || Expected == nullptr) {
    return false;
  }
  return stripFreezeCastsAliases(V, Ctx) ==
         stripFreezeCastsAliases(Expected, Ctx);
}

bool isStorageBytesEncodingMarkerCall(const CallBase &Call, const Value *Raw,
                                      const Value *Decoded,
                                      const FoldCtx &Ctx) {
  if (calleeName(Call) != "notdec_solidity_rewrite_storage_bytes_encoding") {
    return false;
  }
  SmallVector<const Value *, 4> Words;
  if (!callHasWordArgs(Call, Words) || Words.size() != 2) {
    return false;
  }
  return valueMatchesAlias(Words[0], Raw, Ctx) &&
         valueMatchesAlias(Words[1], Decoded, Ctx);
}

bool hasStorageBytesEncodingMarkerInBlocks(
    const std::set<const BasicBlock *> &Blocks, const Value *Raw,
    const Value *Decoded, const FoldCtx &Ctx) {
  for (const BasicBlock *BB : Blocks) {
    for (const Instruction &I : *BB) {
      if (const auto *Call = dyn_cast<CallBase>(&I)) {
        if (isStorageBytesEncodingMarkerCall(*Call, Raw, Decoded, Ctx)) {
          return true;
        }
      }
    }
  }
  return false;
}

bool validateDecodeHelper(const llvm::Function &H, DecodeHelperInfo &Out) {
  if (H.isDeclaration() || !H.getReturnType()->isIntegerTy(256)) {
    return false;
  }
  FoldCtx Ctx{*H.getParent(), /*EnableUniformArgs=*/false};
  std::set<const BasicBlock *> Reach;
  collectReachable(H, Reach);
  if (cfgHasCycle(Reach, &H.getEntryBlock())) {
    return false;
  }

  const Value *Word = nullptr;
  const Value *Full = nullptr;
  const Value *Low = nullptr;
  const Value *Cond = nullptr;
  const Value *ShortLen = nullptr;
  const SelectInst *Sel = nullptr;
  bool PredIsNe = false;

  for (const BasicBlock *BB : Reach) {
    for (const Instruction &I : *BB) {
      const Value *W = nullptr;
      if (matchLShrOne(&I, W)) {
        if (Word == nullptr) {
          Word = W;
          Full = &I;
        }
      }
    }
  }
  if (Word == nullptr || Full == nullptr) {
    return false;
  }
  for (const BasicBlock *BB : Reach) {
    for (const Instruction &I : *BB) {
      const Value *Op = nullptr;
      if (Low == nullptr && matchAndOne(&I, Op) && Op == Word) {
        Low = &I;
      }
    }
  }
  if (Low == nullptr) {
    return false;
  }
  for (const BasicBlock *BB : Reach) {
    for (const Instruction &I : *BB) {
      const auto *Cmp = dyn_cast<ICmpInst>(&I);
      if (Cmp == nullptr) {
        continue;
      }
      if (!constIntEquals(Cmp->getOperand(1), 0) &&
          !constIntEquals(Cmp->getOperand(0), 0)) {
        continue;
      }
      const Value *LHS = Cmp->getOperand(0);
      const Value *RHS = Cmp->getOperand(1);
      bool Matches = false;
      ICmpInst::Predicate Pred = Cmp->getPredicate();
      if ((LHS == Low && constIntEquals(RHS, 0)) ||
          (RHS == Low && constIntEquals(LHS, 0))) {
        Matches = true;
        if (LHS != Low) {
          Pred = ICmpInst::getSwappedPredicate(Pred);
        }
      }
      if (!Matches) {
        continue;
      }
      if (Pred == ICmpInst::ICMP_EQ || Pred == ICmpInst::ICMP_NE) {
        if (Cond == nullptr) {
          Cond = Cmp;
          PredIsNe = Pred == ICmpInst::ICMP_NE;
        }
      }
    }
  }
  if (Cond == nullptr) {
    return false;
  }
  for (const BasicBlock *BB : Reach) {
    for (const Instruction &I : *BB) {
      const Value *Op = nullptr;
      if (ShortLen == nullptr &&
          matchAndMask(&I, Op, APInt(256, 127)) && Op == Full) {
        ShortLen = &I;
      }
      if (const auto *S = dyn_cast<SelectInst>(&I)) {
        if (S->getCondition() == Cond) {
          bool TrueIsShort = S->getTrueValue() == ShortLen &&
                             S->getFalseValue() == Full;
          bool TrueIsFull = S->getTrueValue() == Full &&
                            S->getFalseValue() == ShortLen;
          // Cond is (Low == 0); when true it's even -> Short.  For NE,
          // when true it's odd -> Full.
          bool ExpectedTrueIsShort = !PredIsNe;
          if ((ExpectedTrueIsShort && TrueIsShort) ||
              (!ExpectedTrueIsShort && TrueIsFull)) {
            Sel = S;
          }
        }
      }
    }
  }
  if (ShortLen == nullptr || Sel == nullptr) {
    return false;
  }

  // The word must be a formal argument (beyond the four runtime pointers).
  const auto *WordArg = dyn_cast<Argument>(Word);
  if (WordArg == nullptr || WordArg->getArgNo() < kRuntimeArgs ||
      WordArg->getArgNo() >= H.arg_size()) {
    return false;
  }
  // Other word formals must not be used by the helper at all.
  for (const Argument &Arg : H.args()) {
    if (Arg.getArgNo() == WordArg->getArgNo() ||
        Arg.getArgNo() < kRuntimeArgs) {
      continue;
    }
    if (!Arg.use_empty()) {
      return false;
    }
  }

  // Require the bytes-encoding marker on the decoded raw word and select.
  bool SawEncodingMarker = false;
  for (const BasicBlock *BB : Reach) {
    for (const Instruction &I : *BB) {
      const auto *Call = dyn_cast<CallBase>(&I);
      if (Call == nullptr ||
          calleeName(*Call) !=
              "notdec_solidity_rewrite_storage_bytes_encoding") {
        continue;
      }
      if (!isStorageBytesEncodingMarkerCall(*Call, WordArg, Sel, Ctx)) {
        return false;
      }
      SawEncodingMarker = true;
    }
  }
  if (!SawEncodingMarker) {
    return false;
  }

  // Verify all reachable returns return the decoded select value, and scan
  // for forbidden side effects.
  bool SawReturn = false;
  for (const BasicBlock *BB : Reach) {
    for (const Instruction &I : *BB) {
      if (const auto *Ret = dyn_cast<ReturnInst>(&I)) {
        if (Ret->getReturnValue() == nullptr ||
            !valueMatchesAlias(Ret->getReturnValue(), Sel, Ctx)) {
          return false;
        }
        SawReturn = true;
        continue;
      }
      if (isa<LoadInst>(&I) || isa<StoreInst>(&I) || isa<AllocaInst>(&I)) {
        return false;
      }
      if (const auto *Call = dyn_cast<CallBase>(&I)) {
        if (isAnnotationCall(*Call)) {
          continue;
        }
        StringRef Name = calleeName(*Call);
        if (Name == "evm_shr" || Name == "evm_and" || isPureEvmBuiltinCall(*Call)) {
          continue;
        }
        return false;
      }
      if (I.isTerminator()) {
        if (isa<BranchInst>(&I)) {
          continue;
        }
        return false;
      }
      if (!I.isBinaryOp() && !isa<ICmpInst>(&I) &&
          !isa<CastInst>(&I) && !isa<SelectInst>(&I) &&
          !isa<PHINode>(&I) && !isa<FreezeInst>(&I)) {
        return false;
      }
    }
  }
  if (!SawReturn) {
    return false;
  }
  Out.WordArgNo = WordArg->getArgNo();
  return true;
}

struct MemAllocHelperInfo {
  unsigned BaseArgNo = 0;
  unsigned SizeArgNo = 0;
};

bool validateMemoryAllocHelper(const llvm::Function &H,
                               MemAllocHelperInfo &Out) {
  if (H.isDeclaration() || !H.getReturnType()->isVoidTy() ||
      H.arg_size() < kRuntimeArgs + 2) {
    return false;
  }
  FoldCtx Ctx{*H.getParent(), /*EnableUniformArgs=*/false};
  std::set<const BasicBlock *> Reach;
  collectReachable(H, Reach);
  if (cfgHasCycle(Reach, &H.getEntryBlock())) {
    return false;
  }

  const StoreInst *OnlyStore = nullptr;
  for (const BasicBlock *BB : Reach) {
    for (const Instruction &I : *BB) {
      if (const auto *S = dyn_cast<StoreInst>(&I)) {
        if (OnlyStore != nullptr) {
          return false;
        }
        OnlyStore = S;
      }
    }
  }
  if (OnlyStore == nullptr) {
    return false;
  }
  const BasicBlock *StoreBlock = OnlyStore->getParent();
  if (StoreBlock == nullptr) {
    return false;
  }
  // The 0x40 store must execute on every path to a return.  Check that no
  // return block is reachable from entry while bypassing StoreBlock.
  {
    std::set<const BasicBlock *> BypassVisited;
    std::vector<const BasicBlock *> Stack;
    if (&H.getEntryBlock() != StoreBlock) {
      Stack.push_back(&H.getEntryBlock());
    }
    while (!Stack.empty()) {
      const BasicBlock *BB = Stack.back();
      Stack.pop_back();
      if (BB == StoreBlock || !BypassVisited.insert(BB).second) {
        continue;
      }
      if (isa<ReturnInst>(BB->getTerminator())) {
        return false;
      }
      for (const BasicBlock *Succ : successors(BB)) {
        Stack.push_back(Succ);
      }
    }
  }
  auto StorePtr = Ctx.linearizePtr(OnlyStore->getPointerOperand());
  if (!StorePtr || !isConstForm(*StorePtr, 64)) {
    return false;
  }
  auto Stored = Ctx.linearize(OnlyStore->getValueOperand());
  if (!Stored || Stored->Terms.size() != 2) {
    return false;
  }
  const Argument *BaseArg = nullptr;
  const Value *AlignVal = nullptr;
  for (const auto &Term : Stored->Terms) {
    if (Term.second != 1) {
      return false;
    }
    if (const auto *Arg = dyn_cast<Argument>(Term.first)) {
      if (Arg->getArgNo() >= kRuntimeArgs && BaseArg == nullptr) {
        BaseArg = Arg;
        continue;
      }
    }
    if (AlignVal == nullptr) {
      AlignVal = Term.first;
    } else {
      return false;
    }
  }
  if (BaseArg == nullptr || AlignVal == nullptr || Stored->Const != 0) {
    return false;
  }
  const Argument *SizeArg = nullptr;
  for (const Argument &Arg : H.args()) {
    if (Arg.getArgNo() < kRuntimeArgs || &Arg == BaseArg) {
      continue;
    }
    if (matchAlignUp32(AlignVal, Ctx, &Arg)) {
      SizeArg = &Arg;
      break;
    }
  }
  if (SizeArg == nullptr) {
    return false;
  }

  for (const BasicBlock *BB : Reach) {
    for (const Instruction &I : *BB) {
      if (const auto *Store = dyn_cast<StoreInst>(&I)) {
        if (Store != OnlyStore) {
          return false;
        }
        continue;
      }
      if (isa<LoadInst>(&I) || isa<AllocaInst>(&I)) {
        return false;
      }
      if (const auto *Call = dyn_cast<CallBase>(&I)) {
        if (isAnnotationCall(*Call)) {
          continue;
        }
        return false;
      }
      if (const auto *Ret = dyn_cast<ReturnInst>(&I)) {
        if (Ret->getReturnValue() != nullptr) {
          return false;
        }
        continue;
      }
      if (I.isTerminator()) {
        if (isa<BranchInst>(&I)) {
          continue;
        }
        return false;
      }
      if (!I.isBinaryOp() && !isa<ICmpInst>(&I) &&
          !isa<CastInst>(&I) && !isa<PHINode>(&I) &&
          !isa<SelectInst>(&I) && !isa<FreezeInst>(&I)) {
        return false;
      }
    }
  }
  Out.BaseArgNo = BaseArg->getArgNo();
  Out.SizeArgNo = SizeArg->getArgNo();
  return true;
}

struct AbiEncodeHelperInfo {
  unsigned DstArgNo = 0;
  unsigned SrcArgNo = 0;
};

bool validateAbiEncodeHelper(const llvm::Function &H,
                             AbiEncodeHelperInfo &Out) {
  if (H.isDeclaration() || !H.getReturnType()->isIntegerTy(256) ||
      H.arg_size() < kRuntimeArgs + 2) {
    return false;
  }
  FoldCtx Ctx{*H.getParent(), /*EnableUniformArgs=*/false};
  const BasicBlock &Entry = H.getEntryBlock();
  const auto *EntryBr = dyn_cast<BranchInst>(Entry.getTerminator());
  if (EntryBr == nullptr || !EntryBr->isUnconditional()) {
    return false;
  }
  const BasicBlock *Loop = EntryBr->getSuccessor(0);
  const auto *LoopBr = dyn_cast<BranchInst>(Loop->getTerminator());
  if (LoopBr == nullptr || !LoopBr->isConditional()) {
    return false;
  }
  const BasicBlock *Body = nullptr;
  const BasicBlock *Exit = nullptr;
  for (unsigned I = 0; I < 2; ++I) {
    const BasicBlock *Succ = LoopBr->getSuccessor(I);
    const auto *SBr = dyn_cast<BranchInst>(Succ->getTerminator());
    if (SBr != nullptr && SBr->isUnconditional() &&
        SBr->getSuccessor(0) == Loop) {
      Body = Succ;
    } else {
      Exit = Succ;
    }
  }
  if (Body == nullptr || Exit == nullptr || Body == Loop) {
    return false;
  }
  // Loop predecessors must be Entry and Body only.
  {
    std::set<const BasicBlock *> Preds;
    for (const BasicBlock *P : predecessors(Loop)) {
      Preds.insert(P);
    }
    if (Preds.size() != 2 || !Preds.count(&Entry) || !Preds.count(Body)) {
      return false;
    }
  }

  // Entry: store 32 at dst, load length from src, store length at dst+32.
  const StoreInst *Store32 = nullptr;
  const LoadInst *LenLoad = nullptr;
  const StoreInst *StoreLen = nullptr;
  const Argument *DstArg = nullptr;
  const Argument *SrcArg = nullptr;
  for (const Instruction &I : Entry) {
    if (const auto *S = dyn_cast<StoreInst>(&I)) {
      if (isSlotAllocaPointer(S->getPointerOperand())) {
        continue;
      }
      if (constIntEquals(S->getValueOperand(), 32)) {
        if (Store32 != nullptr) {
          return false;
        }
        Store32 = S;
        auto PtrForm = Ctx.linearizePtr(S->getPointerOperand());
        if (!PtrForm || PtrForm->Terms.size() != 1 ||
            PtrForm->Const != 0) {
          return false;
        }
        const auto *Arg = dyn_cast<Argument>(PtrForm->Terms.begin()->first);
        if (Arg == nullptr || Arg->getArgNo() < kRuntimeArgs ||
            PtrForm->Terms.begin()->second != 1) {
          return false;
        }
        DstArg = Arg;
      }
    }
  }
  for (const Instruction &I : Entry) {
    if (const auto *L = dyn_cast<LoadInst>(&I)) {
      if (isSlotAllocaPointer(L->getPointerOperand())) {
        continue;
      }
      if (LenLoad != nullptr) {
        return false;
      }
      LenLoad = L;
      auto PtrForm = Ctx.linearizePtr(L->getPointerOperand());
      if (!PtrForm || PtrForm->Terms.size() != 1 || PtrForm->Const != 0) {
        return false;
      }
      const auto *Arg = dyn_cast<Argument>(PtrForm->Terms.begin()->first);
      if (Arg == nullptr || Arg->getArgNo() < kRuntimeArgs ||
          PtrForm->Terms.begin()->second != 1) {
        return false;
      }
      SrcArg = Arg;
    }
  }
  if (Store32 == nullptr || LenLoad == nullptr || DstArg == nullptr ||
      SrcArg == nullptr || DstArg == SrcArg) {
    return false;
  }
  auto DstFormOpt = Ctx.linearizePtr(Store32->getPointerOperand());
  auto SrcFormOpt = Ctx.linearizePtr(LenLoad->getPointerOperand());
  if (!DstFormOpt || !SrcFormOpt) {
    return false;
  }
  LinearForm DstForm = *DstFormOpt;
  LinearForm SrcForm = *SrcFormOpt;
  for (const Instruction &I : Entry) {
    if (const auto *S = dyn_cast<StoreInst>(&I)) {
      if (S == Store32) {
        continue;
      }
      if (isSlotAllocaPointer(S->getPointerOperand())) {
        continue;
      }
      if (S->getValueOperand() != LenLoad || StoreLen != nullptr) {
        return false;
      }
      LinearForm Expected = DstForm;
      Expected.Const += 32;
      auto PtrForm = Ctx.linearizePtr(S->getPointerOperand());
      if (!formsEqual(PtrForm, Expected)) {
        return false;
      }
      StoreLen = S;
    }
  }
  if (StoreLen == nullptr) {
    return false;
  }
  if (!Store32->comesBefore(LenLoad) || !LenLoad->comesBefore(StoreLen)) {
    return false;
  }

  // Loop header: one index value (SSA phi or demoted alloca slot),
  // condition index < len.
  const AllocaInst *LoopAlloca = nullptr;
  std::set<const Instruction *> AllowedSlotOps;
  const Value *IdxVal = nullptr;
  if (!Loop->phis().empty()) {
    const PHINode *IdxPhi = nullptr;
    for (const PHINode &Phi : Loop->phis()) {
      if (IdxPhi != nullptr) {
        return false;
      }
      IdxPhi = &Phi;
    }
    if (IdxPhi == nullptr || IdxPhi->getNumIncomingValues() != 2) {
      return false;
    }
    const Value *InitIdx = IdxPhi->getIncomingValueForBlock(&Entry);
    if (!constIntEquals(InitIdx, 0)) {
      return false;
    }
    const Value *BackIdx = IdxPhi->getIncomingValueForBlock(Body);
    const auto *BO = dyn_cast_or_null<BinaryOperator>(BackIdx);
    bool MatchedBack = false;
    if (BO != nullptr && BO->getOpcode() == Instruction::Add) {
      for (unsigned I = 0; I < 2; ++I) {
        if (BO->getOperand(I) == IdxPhi &&
            constIntEquals(BO->getOperand(1 - I), 32)) {
          MatchedBack = true;
        }
      }
    }
    if (!MatchedBack) {
      return false;
    }
    IdxVal = IdxPhi;
  } else {
    const LoadInst *IdxLoad = nullptr;
    for (const Instruction &I : *Loop) {
      const auto *Load = dyn_cast<LoadInst>(&I);
      if (Load == nullptr ||
          !isSlotAllocaPointer(Load->getPointerOperand())) {
        continue;
      }
      if (IdxLoad != nullptr) {
        return false;
      }
      IdxLoad = Load;
      LoopAlloca = dyn_cast<AllocaInst>(Load->getPointerOperand());
    }
    if (IdxLoad == nullptr || LoopAlloca == nullptr) {
      return false;
    }
    const StoreInst *InitStore = nullptr;
    const StoreInst *UpdateStore = nullptr;
    for (const BasicBlock *BB : {&Entry, Loop, Body, Exit}) {
      for (const Instruction &I : *BB) {
        if (const auto *L = dyn_cast<LoadInst>(&I);
            L != nullptr && L->getPointerOperand() == LoopAlloca &&
            L != IdxLoad) {
          return false;
        }
        const auto *S = dyn_cast<StoreInst>(&I);
        if (S == nullptr || S->getPointerOperand() != LoopAlloca) {
          continue;
        }
        if (BB == &Entry) {
          if (InitStore != nullptr) {
            return false;
          }
          InitStore = S;
        } else if (BB == Body) {
          if (UpdateStore != nullptr) {
            return false;
          }
          UpdateStore = S;
        } else {
          return false;
        }
      }
    }
    if (InitStore == nullptr || UpdateStore == nullptr ||
        !constIntEquals(InitStore->getValueOperand(), 0)) {
      return false;
    }
    auto IdxForm = Ctx.linearize(IdxLoad);
    if (!IdxForm) {
      return false;
    }
    LinearForm ExpectedBack = *IdxForm;
    ExpectedBack.Const += 32;
    if (!formsEqual(Ctx.linearize(UpdateStore->getValueOperand()),
                    ExpectedBack)) {
      return false;
    }
    AllowedSlotOps.insert(IdxLoad);
    AllowedSlotOps.insert(InitStore);
    AllowedSlotOps.insert(UpdateStore);
    IdxVal = IdxLoad;
  }
  auto IdxFormOpt = Ctx.linearize(IdxVal);
  auto LenFormOpt = Ctx.linearize(LenLoad);
  if (!IdxFormOpt || !LenFormOpt) {
    return false;
  }
  bool TrueIsLess = false;
  if (!matchLessThan(LoopBr->getCondition(), Ctx, *IdxFormOpt, *LenFormOpt,
                     TrueIsLess)) {
    return false;
  }
  const BasicBlock *CondTrue =
      TrueIsLess ? LoopBr->getSuccessor(0) : LoopBr->getSuccessor(1);
  const BasicBlock *CondFalse =
      TrueIsLess ? LoopBr->getSuccessor(1) : LoopBr->getSuccessor(0);
  if (CondTrue != Body || CondFalse != Exit) {
    return false;
  }

  // Body: load from src+32+i, store to dst+64+i.
  const LoadInst *BodyLoad = nullptr;
  const StoreInst *BodyStore = nullptr;
  for (const Instruction &I : *Body) {
    if (const auto *L = dyn_cast<LoadInst>(&I)) {
      if (isSlotAllocaPointer(L->getPointerOperand())) {
        continue;
      }
      if (BodyLoad != nullptr) {
        return false;
      }
      BodyLoad = L;
    }
    if (const auto *S = dyn_cast<StoreInst>(&I)) {
      if (isSlotAllocaPointer(S->getPointerOperand())) {
        continue;
      }
      if (BodyStore != nullptr) {
        return false;
      }
      BodyStore = S;
    }
  }
  if (BodyLoad == nullptr || BodyStore == nullptr ||
      BodyStore->getValueOperand() != BodyLoad) {
    return false;
  }
  {
    LinearForm Expected = SrcForm;
    Expected.Const += 32;
    Expected.addTerm(IdxVal, 1);
    if (!formsEqual(Ctx.linearizePtr(BodyLoad->getPointerOperand()),
                    Expected)) {
      return false;
    }
  }
  {
    LinearForm Expected = DstForm;
    Expected.Const += 64;
    Expected.addTerm(IdxVal, 1);
    if (!formsEqual(Ctx.linearizePtr(BodyStore->getPointerOperand()),
                    Expected)) {
      return false;
    }
  }

  // Exit: store zero terminator at dst+len+64 and return padded end.
  const StoreInst *ZeroStore = nullptr;
  const ReturnInst *ExitRet = nullptr;
  for (const Instruction &I : *Exit) {
    if (const auto *S = dyn_cast<StoreInst>(&I)) {
      if (ZeroStore != nullptr || !constIntEquals(S->getValueOperand(), 0)) {
        return false;
      }
      ZeroStore = S;
    }
    if (const auto *R = dyn_cast<ReturnInst>(&I)) {
      ExitRet = R;
    }
  }
  if (ZeroStore == nullptr || ExitRet == nullptr ||
      ExitRet->getReturnValue() == nullptr) {
    return false;
  }
  {
    LinearForm Expected = DstForm;
    Expected.Const += 64;
    Expected.addTerm(LenLoad, 1);
    if (!formsEqual(Ctx.linearizePtr(ZeroStore->getPointerOperand()),
                    Expected)) {
      return false;
    }
  }
  {
    auto RetForm = Ctx.linearize(ExitRet->getReturnValue());
    if (!RetForm || RetForm->Terms.size() != 2) {
      return false;
    }
    bool SawDst = false;
    const Value *AlignVal = nullptr;
    for (const auto &Term : RetForm->Terms) {
      if (Term.second != 1) {
        return false;
      }
      if (Term.first == DstArg && !SawDst) {
        SawDst = true;
        continue;
      }
      if (AlignVal == nullptr) {
        AlignVal = Term.first;
      } else {
        return false;
      }
    }
    if (!SawDst || AlignVal == nullptr || RetForm->Const != 64 ||
        !matchAlignUp32(AlignVal, Ctx, LenLoad)) {
      return false;
    }
  }

  // Only the four expected reachable blocks may exist and they must not
  // contain any side-effecting calls or unexpected loads/stores.
  std::set<const BasicBlock *> Reach;
  collectReachable(H, Reach);
  for (const BasicBlock *BB : Reach) {
    if (BB != &Entry && BB != Loop && BB != Body && BB != Exit) {
      return false;
    }
    for (const Instruction &I : *BB) {
      if (const auto *L = dyn_cast<LoadInst>(&I)) {
        if (L != LenLoad && L != BodyLoad && !AllowedSlotOps.count(L)) {
          return false;
        }
        continue;
      }
      if (const auto *S = dyn_cast<StoreInst>(&I)) {
        if (S != Store32 && S != StoreLen && S != BodyStore &&
            S != ZeroStore && !AllowedSlotOps.count(S)) {
          return false;
        }
        continue;
      }
      if (const auto *Call = dyn_cast<CallBase>(&I)) {
        if (isAnnotationCall(*Call)) {
          continue;
        }
        return false;
      }
      if (const auto *A = dyn_cast<AllocaInst>(&I)) {
        if (A != LoopAlloca) {
          return false;
        }
        continue;
      }
      if (isa<UnreachableInst>(&I)) {
        return false;
      }
      if (const auto *R = dyn_cast<ReturnInst>(&I)) {
        if (R != ExitRet) {
          return false;
        }
        continue;
      }
      if (!I.isBinaryOp() && !isa<ICmpInst>(&I) &&
          !isa<CastInst>(&I) && !isa<PHINode>(&I) &&
          !isa<SelectInst>(&I) && !isa<FreezeInst>(&I) &&
          !I.isTerminator()) {
        return false;
      }
    }
  }
  Out.DstArgNo = DstArg->getArgNo();
  Out.SrcArgNo = SrcArg->getArgNo();
  return true;
}

// ---------------------------------------------------------------------------
// Guard analysis
// ---------------------------------------------------------------------------
struct GuardEntry {
  bool IsCallvalueZero = false;
  uint64_t MinSize = 0;
};

bool isCallvalueResult(const Value *V) {
  const auto *Call = dyn_cast_or_null<CallBase>(V);
  return Call != nullptr && calleeName(*Call) == "evm_callvalue";
}

bool isCalldatasizeResult(const Value *V) {
  const auto *Call = dyn_cast_or_null<CallBase>(V);
  return Call != nullptr && calleeName(*Call) == "evm_calldatasize";
}

const Value *stripFreeze(const Value *V) {
  while (const auto *F = dyn_cast_or_null<FreezeInst>(V)) {
    V = F->getOperand(0);
  }
  return V;
}

bool matchBoolNonZero(const Value *V, const FoldCtx &Ctx, GuardEntry &Out,
                      bool &NonZeroMeansPass, unsigned Depth = 0) {
  if (V == nullptr || Depth > 8) {
    return false;
  }
  V = stripFreeze(V);
  if (const auto *Cast = dyn_cast<CastInst>(V)) {
    if ((isa<ZExtInst>(Cast) || isa<SExtInst>(Cast) ||
         isa<BitCastInst>(Cast)) &&
        (Cast->getSrcTy()->isIntegerTy(1) ||
         Cast->getDestTy()->isIntegerTy(1))) {
      return matchBoolNonZero(Cast->getOperand(0), Ctx, Out,
                              NonZeroMeansPass, Depth + 1);
    }
    return false;
  }
  const auto *Cmp = dyn_cast<ICmpInst>(V);
  if (Cmp == nullptr) {
    return false;
  }
  const Value *LHS = stripFreeze(Cmp->getOperand(0));
  const Value *RHS = stripFreeze(Cmp->getOperand(1));
  ICmpInst::Predicate Pred = Cmp->getPredicate();

  // callvalue == 0 / != 0
  bool CvLhs = isCallvalueResult(LHS);
  bool CvRhs = isCallvalueResult(RHS);
  if (CvLhs || CvRhs) {
    const Value *Other = CvLhs ? RHS : LHS;
    if (!constIntEquals(Other, 0)) {
      return false;
    }
    if (!CvLhs) {
      Pred = ICmpInst::getSwappedPredicate(Pred);
    }
    Out.IsCallvalueZero = true;
    if (Pred == ICmpInst::ICMP_EQ) {
      NonZeroMeansPass = true;
      return true;
    }
    if (Pred == ICmpInst::ICMP_NE) {
      NonZeroMeansPass = false;
      return true;
    }
    return false;
  }

  // calldatasize >= C guard.
  bool SizeLhs = isCalldatasizeResult(LHS);
  bool SizeRhs = isCalldatasizeResult(RHS);
  if (SizeLhs || SizeRhs) {
    const Value *Other = SizeLhs ? RHS : LHS;
    const auto *Const = dyn_cast<ConstantInt>(Other);
    if (Const == nullptr || !Const->getValue().isSignedIntN(63) ||
        Const->getValue().isNegative()) {
      return false;
    }
    int64_t C = Const->getValue().getSExtValue();
    if (!SizeLhs) {
      Pred = ICmpInst::getSwappedPredicate(Pred);
    }
    Out.IsCallvalueZero = false;
    if (Pred == ICmpInst::ICMP_UGE) {
      Out.MinSize = static_cast<uint64_t>(C);
      NonZeroMeansPass = true;
      return true;
    }
    if (Pred == ICmpInst::ICMP_ULT) {
      Out.MinSize = static_cast<uint64_t>(C);
      NonZeroMeansPass = false;
      return true;
    }
    if (Pred == ICmpInst::ICMP_UGT) {
      Out.MinSize = static_cast<uint64_t>(C + 1);
      NonZeroMeansPass = true;
      return true;
    }
    if (Pred == ICmpInst::ICMP_ULE) {
      Out.MinSize = static_cast<uint64_t>(C + 1);
      NonZeroMeansPass = false;
      return true;
    }
    return false;
  }

  // Canonical evm2llvm boolean chain:
  //   predicate -> zext/trunc/freeze -> icmp eq/ne 0 -> branch
  if (Pred != ICmpInst::ICMP_EQ && Pred != ICmpInst::ICMP_NE) {
    return false;
  }
  for (unsigned I = 0; I < 2; ++I) {
    const Value *Other = I == 0 ? RHS : LHS;
    const Value *Inner = I == 0 ? LHS : RHS;
    if (!constIntEquals(Other, 0)) {
      continue;
    }
    GuardEntry InnerEntry;
    bool InnerNonZeroMeansPass = false;
    if (!matchBoolNonZero(Inner, Ctx, InnerEntry, InnerNonZeroMeansPass,
                          Depth + 1)) {
      continue;
    }
    Out = InnerEntry;
    NonZeroMeansPass = Pred == ICmpInst::ICMP_NE
                           ? InnerNonZeroMeansPass
                           : !InnerNonZeroMeansPass;
    return true;
  }
  (void)Ctx;
  return false;
}

bool matchGuardCondition(const Value *Cond, const FoldCtx &Ctx, GuardEntry &Out,
                         bool &TrueIsPass) {
  bool NonZeroMeansPass = false;
  if (!matchBoolNonZero(Cond, Ctx, Out, NonZeroMeansPass)) {
    return false;
  }
  TrueIsPass = NonZeroMeansPass;
  return true;
}

bool validateGuardInstructions(const BasicBlock &BB) {
  for (const Instruction &I : BB) {
    if (I.isTerminator()) {
      continue;
    }
    if (const auto *Call = dyn_cast<CallBase>(&I)) {
      if (isAnnotationCall(*Call)) {
        continue;
      }
      StringRef Name = calleeName(*Call);
      if (Name == "evm_callvalue" || Name == "evm_calldatasize") {
        continue;
      }
      if (storageFoldDebug()) {
        llvm::errs() << "[storage-fold-badinst] call " << Name << "\n";
      }
      return false;
    }
    if (isa<LoadInst>(&I) || isa<StoreInst>(&I) || isa<PHINode>(&I)) {
      if (storageFoldDebug()) {
        llvm::errs() << "[storage-fold-badinst] mem/phi "
                     << I.getOpcodeName() << " ";
        I.print(llvm::errs());
        llvm::errs() << "\n";
      }
      return false;
    }
    if (!I.isBinaryOp() && !isa<ICmpInst>(&I) &&
        !isa<CastInst>(&I) && !isa<FreezeInst>(&I) &&
        !isa<SelectInst>(&I) && !isa<AllocaInst>(&I)) {
      if (storageFoldDebug()) {
        llvm::errs() << "[storage-fold-badinst] other " << I.getOpcodeName()
                     << "\n";
      }
      return false;
    }
  }
  return true;
}

bool isGuardRevertBlock(const BasicBlock &BB, const FoldCtx &Ctx) {
  const auto *Term = dyn_cast<UnreachableInst>(BB.getTerminator());
  if (Term == nullptr) {
    return false;
  }
  const CallBase *Revert = nullptr;
  for (const Instruction &I : BB) {
    if (const auto *Store = dyn_cast<StoreInst>(&I)) {
      (void)Store;
      return false;
    }
    if (isa<LoadInst>(&I) || isa<AllocaInst>(&I)) {
      return false;
    }
    if (const auto *Call = dyn_cast<CallBase>(&I)) {
      StringRef Name = calleeName(*Call);
      if (Name == "evm_revert") {
        if (Revert != nullptr) {
          return false;
        }
        Revert = Call;
        continue;
      }
      if (isAnnotationCall(*Call)) {
        continue;
      }
      return false;
    }
  }
  if (Revert == nullptr) {
    return false;
  }
  SmallVector<const Value *, 4> Words;
  if (!callHasWordArgs(*Revert, Words) || Words.size() != 2) {
    return false;
  }
  auto LenForm = Ctx.linearize(Words[1]);
  return formsEqual(LenForm, LinearForm{});
}

struct GuardAnalysis {
  std::vector<GuardEntry> Entries;
  const BasicBlock *CoreEntry = nullptr;
  std::set<const BasicBlock *> PrefixBlocks;
};

bool isMarkerOnlyPrefixBlock(const BasicBlock &BB) {
  const auto *Br = dyn_cast<BranchInst>(BB.getTerminator());
  if (Br == nullptr || !Br->isUnconditional()) {
    return false;
  }
  for (const Instruction &I : BB) {
    if (I.isTerminator()) {
      continue;
    }
    if (const auto *Call = dyn_cast<CallBase>(&I)) {
      if (isAnnotationCall(*Call)) {
        continue;
      }
      StringRef Name = calleeName(*Call);
      if (Name == "evm_callvalue" || Name == "evm_calldatasize") {
        continue;
      }
      if (storageFoldDebug()) {
        llvm::errs() << "[storage-fold-badprefix] call " << Name << "\n";
      }
      return false;
    }
    if (isa<LoadInst>(&I) || isa<StoreInst>(&I)) {
      if (storageFoldDebug()) {
        llvm::errs() << "[storage-fold-badprefix] mem "
                     << I.getOpcodeName() << "\n";
      }
      return false;
    }
    if (!I.isBinaryOp() && !isa<ICmpInst>(&I) &&
        !isa<CastInst>(&I) && !isa<FreezeInst>(&I) &&
        !isa<SelectInst>(&I) && !isa<AllocaInst>(&I)) {
      if (storageFoldDebug()) {
        llvm::errs() << "[storage-fold-badprefix] other "
                     << I.getOpcodeName() << "\n";
      }
      return false;
    }
  }
  return true;
}

bool analyzeGuards(const llvm::Function &F, FoldCtx &Ctx, GuardAnalysis &Out) {
  std::set<const BasicBlock *> Seen;
  const BasicBlock *Cur = &F.getEntryBlock();
  while (Cur != nullptr) {
    if (!Seen.insert(Cur).second) {
      return false;
    }
    const auto *Br = dyn_cast<BranchInst>(Cur->getTerminator());
    if (Br == nullptr) {
      Out.CoreEntry = Cur;
      return true;
    }
    if (Br->isConditional()) {
      GuardEntry Entry;
      bool TrueIsPass = false;
      if (!matchGuardCondition(Br->getCondition(), Ctx, Entry, TrueIsPass)) {
        Out.CoreEntry = Cur;
        return true;
      }
      if (!validateGuardInstructions(*Cur)) {
        foldDebugMsg("guard-instructions-invalid", F);
        return false;
      }
      const BasicBlock *TS = Br->getSuccessor(0);
      const BasicBlock *FS = Br->getSuccessor(1);
      bool TRev = isGuardRevertBlock(*TS, Ctx);
      bool FRev = isGuardRevertBlock(*FS, Ctx);
      const BasicBlock *Continue = nullptr;
      const BasicBlock *Revert = nullptr;
      if (TRev && !FRev) {
        Revert = TS;
        Continue = FS;
        if (TrueIsPass) {
          foldDebugMsg("guard-polarity-invalid2", F);
          return false;
        }
      } else if (FRev && !TRev) {
        Revert = FS;
        Continue = TS;
        if (!TrueIsPass) {
          foldDebugMsg("guard-polarity-invalid", F);
          return false;
        }
      } else {
        foldDebugMsg("guard-revert-shape-invalid", F);
        return false;
      }
      Out.Entries.push_back(Entry);
      Out.PrefixBlocks.insert(Cur);
      Out.PrefixBlocks.insert(Revert);
      Cur = Continue;
      continue;
    }
    if (isMarkerOnlyPrefixBlock(*Cur)) {
      Out.PrefixBlocks.insert(Cur);
      Cur = Br->getSuccessor(0);
      continue;
    }
    Out.CoreEntry = Cur;
    return true;
  }
  return false;
}

// ---------------------------------------------------------------------------
// Per-function fold analysis state
// ---------------------------------------------------------------------------
struct FoldState {
  const llvm::Function &F;
  const std::vector<std::string> *ReturnTypes;
  bool IsPayable = false;
  APInt Slot{256, 0};
  std::set<const Value *> RawWords;
  std::set<const Value *> LenValues;
  const Value *LenCanon = nullptr;
  std::set<const Instruction *> AllowedCalls;
  std::set<const Instruction *> AllowedMemOps;
  std::set<const BasicBlock *> RoleBlocks;
  const BasicBlock *ReturnBlock = nullptr;
  std::map<const llvm::Function *, std::optional<DecodeHelperInfo>> DecodeCache;
  std::map<const llvm::Function *, std::optional<MemAllocHelperInfo>>
      MemAllocCache;
  std::map<const llvm::Function *, std::optional<AbiEncodeHelperInfo>>
      AbiEncodeCache;

  bool isLenValue(const Value *V) const {
    return V != nullptr && LenValues.count(V) != 0;
  }
  bool isRawWord(const Value *V) const {
    return V != nullptr && RawWords.count(V) != 0;
  }
};

const DecodeHelperInfo *getDecodeHelper(FoldState &State,
                                        const llvm::Function *H) {
  if (H == nullptr) {
    return nullptr;
  }
  auto It = State.DecodeCache.find(H);
  if (It != State.DecodeCache.end()) {
    return It->second.has_value() ? &*It->second : nullptr;
  }
  std::optional<DecodeHelperInfo> Info;
  DecodeHelperInfo Parsed;
  if (validateDecodeHelper(*H, Parsed)) {
    Info = Parsed;
  }
  auto Inserted = State.DecodeCache.emplace(H, Info);
  return Inserted.first->second.has_value() ? &*Inserted.first->second
                                            : nullptr;
}

bool findSlotFromBlock(const BasicBlock &BB, FoldCtx &Ctx, APInt &Slot,
                       bool &Found) {
  Found = false;
  for (const Instruction &I : BB) {
    const auto *Call = dyn_cast<CallBase>(&I);
    if (Call == nullptr) {
      continue;
    }
    StringRef Name = calleeName(*Call);
    if (Name != "evm.storage.bytes.length.load" && Name != "evm_sload") {
      continue;
    }
    SmallVector<const Value *, 4> Words;
    if (!callHasWordArgs(*Call, Words) || Words.size() != 1) {
      continue;
    }
    APInt Parsed;
    if (!resolveSlotConstant(Words[0], Ctx, Parsed)) {
      continue;
    }
    if (Found && Slot != Parsed) {
      return false;
    }
    Slot = Parsed;
    Found = true;
  }
  return true;
}

bool analyzeLengthSources(FoldState &State, FoldCtx &Ctx,
                          const std::set<const BasicBlock *> &CoreBlocks) {
  // Pass 1: gather raw length words of the constant slot.
  for (const BasicBlock *BB : CoreBlocks) {
    for (const Instruction &I : *BB) {
      const auto *Call = dyn_cast<CallBase>(&I);
      if (Call == nullptr) {
        continue;
      }
      StringRef Name = calleeName(*Call);
      if (Name != "evm.storage.bytes.length.load" && Name != "evm_sload") {
        continue;
      }
      SmallVector<const Value *, 4> Words;
      if (!callHasWordArgs(*Call, Words) || Words.size() != 1) {
        return false;
      }
      if (!isSlotValue(Words[0], Ctx, State.Slot)) {
        // A raw sload with a non-constant or different slot might be the long
        // data loop; only an evm_sload of Slot directly is a length read.
        if (Name == "evm_sload" && !resolveSlotConstant(Words[0], Ctx, State.Slot)) {
          continue;
        }
        return false;
      }
      State.RawWords.insert(Call);
      State.AllowedCalls.insert(Call);
    }
  }
  if (State.RawWords.empty()) {
    return false;
  }

  // Pass 2: decode helper calls and inline decode selects.
  for (const BasicBlock *BB : CoreBlocks) {
    for (const Instruction &I : *BB) {
      if (const auto *Call = dyn_cast<CallBase>(&I)) {
        const llvm::Function *Callee = Call->getCalledFunction();
        if (Callee == nullptr || Callee->isDeclaration() ||
            !Callee->getReturnType()->isIntegerTy(256)) {
          continue;
        }
        if (const DecodeHelperInfo *Info = getDecodeHelper(State, Callee)) {
          if (Info->WordArgNo >= Call->arg_size()) {
            return false;
          }
          const Value *Word = Call->getArgOperand(Info->WordArgNo);
          if (!State.isRawWord(Word)) {
            return false;
          }
          State.LenValues.insert(Call);
          State.AllowedCalls.insert(Call);
        }
        continue;
      }
      if (const auto *Sel = dyn_cast<SelectInst>(&I)) {
        const Value *Word = nullptr;
        if (matchInlineDecodeSelect(*Sel, Word)) {
          if (!State.isRawWord(Word)) {
            return false;
          }
          if (!hasStorageBytesEncodingMarkerInBlocks(CoreBlocks, Word, Sel,
                                                     Ctx)) {
            return false;
          }
          State.LenValues.insert(Sel);
        }
      }
    }
  }
  if (State.LenValues.empty()) {
    return false;
  }
  State.LenCanon = *State.LenValues.begin();
  for (const Value *V : State.LenValues) {
    Ctx.Aliases[V] = State.LenCanon;
  }
  if (const char *Debug = std::getenv("NOTDEC_STORAGE_FOLD_DEBUG")) {
    if (Debug[0] != '\0' && std::string(Debug) != "0") {
      std::string SlotStr;
      llvm::raw_string_ostream OS(SlotStr);
      State.Slot.print(OS, false);
      APInt Hash = keccak256Slot(State.Slot);
      std::string HashStr;
      llvm::raw_string_ostream HOS(HashStr);
      Hash.print(HOS, false);
      llvm::errs() << "[storage-fold] fn=" << State.F.getName()
                   << " slot=" << OS.str() << " keccak=" << HOS.str()
                   << " raw=" << State.RawWords.size()
                   << " decoded=" << State.LenValues.size() << "\n";
    }
  }
  return true;
}

bool isCoreReachableFrom(const BasicBlock *Start,
                          const std::set<const BasicBlock *> &CoreBlocks,
                          std::set<const BasicBlock *> &Out) {
  std::vector<const BasicBlock *> Stack;
  Stack.push_back(Start);
  while (!Stack.empty()) {
    const BasicBlock *BB = Stack.back();
    Stack.pop_back();
    if (BB == nullptr || !CoreBlocks.count(BB) || !Out.insert(BB).second) {
      continue;
    }
    for (const BasicBlock *Succ : successors(BB)) {
      Stack.push_back(Succ);
    }
  }
  return Out == CoreBlocks;
}

// Verify no side-effecting/unaccounted instructions remain in the reachable
// core blocks.
bool validateCoreAccounting(FoldState &State, FoldCtx &Ctx,
                            const std::set<const BasicBlock *> &CoreBlocks) {
  std::set<const BasicBlock *> RoleBlocks = State.RoleBlocks;
  for (const BasicBlock *BB : RoleBlocks) {
    if (!CoreBlocks.count(BB)) {
      if (storageFoldDebug()) {
        llvm::errs() << "[storage-fold-account] role block outside core "
                     << BB->getName() << " fn=" << State.F.getName() << "\n";
      }
      return false;
    }
    for (const BasicBlock *Succ : successors(BB)) {
      if (!RoleBlocks.count(Succ)) {
        if (storageFoldDebug()) {
          llvm::errs() << "[storage-fold-account] role successor escaped "
                       << BB->getName() << " -> " << Succ->getName()
                       << " fn=" << State.F.getName() << "\n";
        }
        return false;
      }
    }
  }
  for (const BasicBlock *BB : CoreBlocks) {
    if (!RoleBlocks.count(BB)) {
      if (storageFoldDebug()) {
        llvm::errs() << "[storage-fold-account] unclassified block "
                     << BB->getName() << " fn=" << State.F.getName() << "\n";
      }
      return false;
    }
    for (const Instruction &I : *BB) {
      if (const auto *Load = dyn_cast<LoadInst>(&I)) {
        if (Load->isAtomic() || !State.AllowedMemOps.count(Load)) {
          if (storageFoldDebug()) {
            llvm::errs() << "[storage-fold-account] bad load ";
            I.print(llvm::errs());
            llvm::errs() << " fn=" << State.F.getName() << "\n";
          }
          return false;
        }
        continue;
      }
      if (const auto *Store = dyn_cast<StoreInst>(&I)) {
        if (Store->isAtomic() || !State.AllowedMemOps.count(Store)) {
          if (storageFoldDebug()) {
            llvm::errs() << "[storage-fold-account] bad store ";
            I.print(llvm::errs());
            llvm::errs() << " fn=" << State.F.getName() << "\n";
          }
          return false;
        }
        continue;
      }
      if (const auto *Call = dyn_cast<CallBase>(&I)) {
        if (State.AllowedCalls.count(Call)) {
          continue;
        }
        if (isAnnotationCall(*Call) || isPureEvmBuiltinCall(*Call)) {
          continue;
        }
        if (calleeName(*Call) == "evm.storage.slot") {
          SmallVector<const Value *, 4> Words;
          if (callHasWordArgs(*Call, Words) && Words.size() == 1 &&
              isSlotValue(Words[0], Ctx, State.Slot)) {
            continue;
          }
        }
        if (calleeName(*Call) == "evm_callvalue" ||
            calleeName(*Call) == "evm_calldatasize") {
          // Pure environment reads that are dead after demotion/merging.
          continue;
        }
        if (storageFoldDebug()) {
          llvm::errs() << "[storage-fold-account] bad call "
                       << calleeName(*Call) << " fn=" << State.F.getName()
                       << "\n";
        }
        return false;
      }
      if (const auto *Ret = dyn_cast<ReturnInst>(&I)) {
        if (BB != State.ReturnBlock || Ret->getReturnValue() != nullptr) {
          if (storageFoldDebug()) {
            llvm::errs() << "[storage-fold-account] bad ret fn="
                         << State.F.getName() << "\n";
          }
          return false;
        }
        continue;
      }
      if (isa<UnreachableInst>(&I)) {
        return false;
      }
      if (isa<AllocaInst>(&I)) {
        continue;
      }
      if (I.isTerminator()) {
        if (!isa<BranchInst>(&I)) {
          return false;
        }
        continue;
      }
      if (!I.isBinaryOp() && !isa<ICmpInst>(&I) &&
          !isa<CastInst>(&I) && !isa<PHINode>(&I) &&
          !isa<SelectInst>(&I) && !isa<FreezeInst>(&I)) {
        if (storageFoldDebug()) {
          llvm::errs() << "[storage-fold-account] bad inst "
                       << I.getOpcodeName() << " fn=" << State.F.getName()
                       << "\n";
        }
        return false;
      }
    }
  }
  return true;
}

bool matchEvmReturn(const CallBase &Call, const Value *&Offset,
                    const Value *&Length) {
  if (calleeName(Call) != "evm_return") {
    return false;
  }
  SmallVector<const Value *, 4> Words;
  if (!callHasWordArgs(Call, Words) || Words.size() != 2) {
    return false;
  }
  Offset = Words[0];
  Length = Words[1];
  return true;
}

bool isDynamicReturnSite(const CallBase &Call) {
  std::optional<std::string> Kind =
      getStringMetadata(Call, "notdec.solidity.abi_return");
  return Kind.has_value() && *Kind == "dynamic_candidate";
}

// demoteSSA lowers every PHI into an alloca in the function entry block with
// an initializing store in the preheader, a reload in the header and an update
// store on the backedge.  Recover that loop-carried slot shape explicitly.
struct DemotedSlotInfo {
  const AllocaInst *Alloca = nullptr;
  const LoadInst *Load = nullptr;
  const StoreInst *InitStore = nullptr;
  const StoreInst *UpdateStore = nullptr;
};

bool collectDemotedLoopSlots(
    const llvm::Function &F, const BasicBlock *Header,
    const BasicBlock *Preheader, const BasicBlock *Body,
    const std::set<const BasicBlock *> &CoreBlocks,
    std::vector<DemotedSlotInfo> &Out) {
  std::map<const AllocaInst *, std::vector<const LoadInst *>> HeaderLoads;
  for (const Instruction &I : *Header) {
    const auto *Load = dyn_cast<LoadInst>(&I);
    if (Load == nullptr) {
      continue;
    }
    const auto *Alloca = dyn_cast<AllocaInst>(Load->getPointerOperand());
    if (Alloca == nullptr || Alloca->getParent() != &F.getEntryBlock()) {
      continue;
    }
    HeaderLoads[Alloca].push_back(Load);
  }
  if (HeaderLoads.empty()) {
    return false;
  }
  for (auto &Entry : HeaderLoads) {
    const AllocaInst *Alloca = Entry.first;
    if (Entry.second.size() != 1) {
      return false;
    }
    const LoadInst *HeaderLoad = Entry.second.front();
    std::vector<const StoreInst *> Stores;
    std::vector<const LoadInst *> Loads;
    for (const BasicBlock *BB : CoreBlocks) {
      for (const Instruction &I : *BB) {
        if (const auto *S = dyn_cast<StoreInst>(&I);
            S != nullptr && S->getPointerOperand() == Alloca) {
          Stores.push_back(S);
        }
        if (const auto *L = dyn_cast<LoadInst>(&I);
            L != nullptr && L->getPointerOperand() == Alloca) {
          Loads.push_back(L);
        }
      }
    }
    if (Stores.size() != 2 || Loads.size() != 1 ||
        Loads.front() != HeaderLoad) {
      return false;
    }
    const StoreInst *Init = nullptr;
    const StoreInst *Update = nullptr;
    for (const StoreInst *S : Stores) {
      if (S->getParent() == Preheader) {
        if (Init != nullptr) {
          return false;
        }
        Init = S;
      } else {
        if (Update != nullptr) {
          return false;
        }
        Update = S;
      }
    }
    if (Init == nullptr || Update == nullptr) {
      return false;
    }
    if (Update->getParent() != Body && Update->getParent() != Header) {
      return false;
    }
    Out.push_back(DemotedSlotInfo{Alloca, HeaderLoad, Init, Update});
  }
  return !Out.empty();
}

// ---------------------------------------------------------------------------
// Family 1: legacy 2-loop getter
// ---------------------------------------------------------------------------
bool matchFamily1(FoldState &State, FoldCtx &Ctx,
                  const std::set<const BasicBlock *> &CoreBlocks) {
  const BasicBlock *BLoad = nullptr;
  const BasicBlock *BReturn = nullptr;
  const CallBase *ReturnCall = nullptr;
  for (const BasicBlock *BB : CoreBlocks) {
    for (const Instruction &I : *BB) {
      if (const auto *Call = dyn_cast<CallBase>(&I)) {
        if (calleeName(*Call) == "evm_return") {
          if (ReturnCall != nullptr) {
            return false;
          }
          ReturnCall = Call;
          BReturn = BB;
        }
      }
    }
  }
  if (ReturnCall == nullptr || !isDynamicReturnSite(*ReturnCall)) {
    return false;
  }
  State.ReturnBlock = BReturn;
  State.AllowedCalls.insert(ReturnCall);
  const Value *RetOffset = nullptr;
  const Value *RetLength = nullptr;
  if (!matchEvmReturn(*ReturnCall, RetOffset, RetLength)) {
    return false;
  }

  // Find the guard-prefix successor: the core entry with the length load.
  for (const BasicBlock *BB : CoreBlocks) {
    bool HasCorePred = false;
    for (const BasicBlock *P : predecessors(BB)) {
      if (CoreBlocks.count(P)) {
        HasCorePred = true;
      }
    }
    if (!HasCorePred) {
      if (BLoad != nullptr) {
        return false;
      }
      BLoad = BB;
    }
  }
  if (BLoad == nullptr) {
    return false;
  }
  // Core entry must be reachable only from outside CoreBlocks (guard prefix).
  for (const BasicBlock *P : predecessors(BLoad)) {
    if (CoreBlocks.count(P)) {
      return false;
    }
  }

  APInt Slot{256, 0};
  bool FoundSlot = false;
  if (!findSlotFromBlock(*BLoad, Ctx, Slot, FoundSlot) || !FoundSlot) {
    return false;
  }
  State.Slot = Slot;
  if (!analyzeLengthSources(State, Ctx, CoreBlocks)) {
    foldDebugMsg("f1-lengths", State.F);
    return false;
  }
  const Value *LenCanon = State.LenCanon;
  foldDebugMsg("f1-lengths-ok", State.F);

  // --- BLoad: slot read + allocation + header store + zero-check branch ---
  const CallBase *AllocCall = nullptr;
  const Value *BufferPtr = nullptr;
  const StoreInst *HeaderStore = nullptr;
  LinearForm BufferBaseForm;
  for (const Instruction &I : *BLoad) {
    const auto *Call = dyn_cast<CallBase>(&I);
    if (Call == nullptr || calleeName(*Call) != "calloc") {
      continue;
    }
    if (AllocCall != nullptr) {
      return false;
    }
    SmallVector<const Value *, 4> Words;
    if (!callHasWordArgs(*Call, Words) || Words.size() != 2) {
      return false;
    }
    const Value *SizeArg = nullptr;
    if (constIntEquals(Words[0], 1)) {
      SizeArg = Words[1];
    } else if (constIntEquals(Words[1], 1)) {
      SizeArg = Words[0];
    } else {
      return false;
    }
    bool SizeOk = false;
    for (const Value *L : State.LenValues) {
      if (matchAllocSize(SizeArg, Ctx, L)) {
        SizeOk = true;
        break;
      }
    }
    if (!SizeOk) {
      return false;
    }
    AllocCall = Call;
    BufferPtr = Call;
  }
  if (AllocCall == nullptr || BufferPtr == nullptr) {
    return false;
  }
  State.AllowedCalls.insert(AllocCall);
  auto BufferBaseOpt = Ctx.linearizePtr(BufferPtr);
  if (!BufferBaseOpt) {
    return false;
  }
  BufferBaseForm = *BufferBaseOpt;

  for (const Instruction &I : *BLoad) {
    const auto *Store = dyn_cast<StoreInst>(&I);
    if (Store == nullptr || isSlotAllocaPointer(Store->getPointerOperand())) {
      continue;
    }
    auto PtrForm = Ctx.linearizePtr(Store->getPointerOperand());
    if (!formsEqual(PtrForm, BufferBaseForm)) {
      return false;
    }
    if (HeaderStore != nullptr ||
        !State.isLenValue(Store->getValueOperand())) {
      return false;
    }
    HeaderStore = Store;
  }
  if (HeaderStore == nullptr) {
    foldDebugMsg("f1-bload-header", State.F);
    return false;
  }
  State.AllowedMemOps.insert(HeaderStore);

  const auto *LoadBr = dyn_cast<BranchInst>(BLoad->getTerminator());
  if (LoadBr == nullptr || !LoadBr->isConditional()) {
    return false;
  }
  bool ZeroWhenTrue = false;
  if (!matchLenZeroCondition(LoadBr->getCondition(), Ctx, LenCanon,
                             ZeroWhenTrue)) {
    return false;
  }
  const BasicBlock *ZeroSucc =
      ZeroWhenTrue ? LoadBr->getSuccessor(0) : LoadBr->getSuccessor(1);
  const BasicBlock *NonZeroSucc =
      ZeroWhenTrue ? LoadBr->getSuccessor(1) : LoadBr->getSuccessor(0);
  const BasicBlock *BTestLen = NonZeroSucc;
  const auto *TestBr = dyn_cast<BranchInst>(BTestLen->getTerminator());
  if (TestBr == nullptr || !TestBr->isConditional()) {
    return false;
  }
  bool TrueMeansLong = false;
  if (!matchLenThreshold32(TestBr->getCondition(), Ctx, LenCanon,
                           TrueMeansLong)) {
    return false;
  }
  const BasicBlock *BLongHead =
      TrueMeansLong ? TestBr->getSuccessor(0) : TestBr->getSuccessor(1);
  const BasicBlock *BShort =
      TrueMeansLong ? TestBr->getSuccessor(1) : TestBr->getSuccessor(0);
  foldDebugMsg("f1-bload-ok", State.F);

  // --- BShort ---
  const StoreInst *ShortStore = nullptr;
  bool SawShortData = false;
  for (const Instruction &I : *BShort) {
    const auto *Call = dyn_cast<CallBase>(&I);
    if (Call != nullptr &&
        calleeName(*Call) == "evm.storage.bytes.short_data.load") {
      SmallVector<const Value *, 4> Words;
      if (!callHasWordArgs(*Call, Words) || Words.size() != 1 ||
          !isSlotValue(Words[0], Ctx, State.Slot)) {
        return false;
      }
      State.AllowedCalls.insert(Call);
      SawShortData = true;
    }
  }
  for (const Instruction &I : *BShort) {
    const auto *Store = dyn_cast<StoreInst>(&I);
    if (Store == nullptr || isSlotAllocaPointer(Store->getPointerOperand())) {
      continue;
    }
    if (ShortStore != nullptr) {
      return false;
    }
    LinearForm Expected = BufferBaseForm;
    Expected.Const += 32;
    if (!formsEqual(Ctx.linearizePtr(Store->getPointerOperand()), Expected)) {
      return false;
    }
    bool ValueOk = false;
    for (const Instruction &J : *BShort) {
      const auto *Call = dyn_cast<CallBase>(&J);
      if (Call != nullptr && calleeName(*Call) == "evm.storage.bytes.short_data.load" &&
          Store->getValueOperand() == Call) {
        ValueOk = true;
      }
    }
    for (const Value *Raw : State.RawWords) {
      if (matchShortDataFromRaw(Store->getValueOperand(), Raw, Ctx)) {
        ValueOk = true;
      }
    }
    if (!ValueOk) {
      return false;
    }
    ShortStore = Store;
    SawShortData = true;
  }
  if (ShortStore == nullptr || !SawShortData) {
    foldDebugMsg("f1-short", State.F);
    return false;
  }
  State.AllowedMemOps.insert(ShortStore);
  const auto *ShortBr = dyn_cast<BranchInst>(BShort->getTerminator());
  if (ShortBr == nullptr || !ShortBr->isUnconditional()) {
    return false;
  }
  const BasicBlock *BMerge = ShortBr->getSuccessor(0);
  foldDebugMsg("f1-short-ok", State.F);

  // --- BLongHead ---
  const StoreInst *SlotMemStore = nullptr;
  const CallBase *Sha3Call = nullptr;
  for (const Instruction &I : *BLongHead) {
    if (const auto *Store = dyn_cast<StoreInst>(&I)) {
      if (isSlotAllocaPointer(Store->getPointerOperand())) {
        continue;
      }
      if (SlotMemStore != nullptr) {
        return false;
      }
      auto PtrForm = Ctx.linearizePtr(Store->getPointerOperand());
      const auto *CI = dyn_cast<ConstantInt>(Store->getValueOperand());
      if (!formsEqual(PtrForm, LinearForm{}) || CI == nullptr ||
          CI->getValue() != State.Slot) {
        return false;
      }
      SlotMemStore = Store;
    }
    if (const auto *Call = dyn_cast<CallBase>(&I);
        Call != nullptr && calleeName(*Call) == "evm_sha3") {
      SmallVector<const Value *, 4> Words;
      if (!callHasWordArgs(*Call, Words) || Words.size() != 2 ||
          !constIntEquals(Words[0], 0) || !constIntEquals(Words[1], 32)) {
        return false;
      }
      if (Sha3Call != nullptr) {
        return false;
      }
      Sha3Call = Call;
    }
  }
  if (SlotMemStore == nullptr || Sha3Call == nullptr) {
    foldDebugMsg("f1-longhead", State.F);
    return false;
  }
  if (!SlotMemStore->comesBefore(Sha3Call)) {
    foldDebugMsg("f1-longhead-order", State.F);
    return false;
  }
  State.AllowedMemOps.insert(SlotMemStore);
  State.AllowedCalls.insert(Sha3Call);
  const auto *LongHeadBr = dyn_cast<BranchInst>(BLongHead->getTerminator());
  if (LongHeadBr == nullptr || !LongHeadBr->isUnconditional()) {
    return false;
  }
  const BasicBlock *BLongLoop = LongHeadBr->getSuccessor(0);
  foldDebugMsg("f1-longhead-ok", State.F);

  // --- BLongLoop (rotated or pre-check loop) ---
  const auto *LoopBr = dyn_cast<BranchInst>(BLongLoop->getTerminator());
  if (LoopBr == nullptr || !LoopBr->isConditional()) {
    return false;
  }
  const BasicBlock *LoopSucc0 = LoopBr->getSuccessor(0);
  const BasicBlock *LoopSucc1 = LoopBr->getSuccessor(1);
  const BasicBlock *LongBody = nullptr;
  const BasicBlock *LoopExit = nullptr;
  bool SelfLoop = false;
  if (LoopSucc0 == BLongLoop || LoopSucc1 == BLongLoop) {
    SelfLoop = true;
    LongBody = BLongLoop;
    LoopExit = LoopSucc0 == BLongLoop ? LoopSucc1 : LoopSucc0;
  } else {
    for (unsigned I = 0; I < 2; ++I) {
      const BasicBlock *Succ = LoopBr->getSuccessor(I);
      const auto *SBr = dyn_cast<BranchInst>(Succ->getTerminator());
      if (SBr != nullptr && SBr->isUnconditional() &&
          SBr->getSuccessor(0) == BLongLoop) {
        LongBody = Succ;
      } else {
        LoopExit = Succ;
      }
    }
  }
  if (LongBody == nullptr || LoopExit == nullptr) {
    return false;
  }
  if (!SelfLoop) {
    const auto *LongBodyBr = dyn_cast<BranchInst>(LongBody->getTerminator());
    if (LongBodyBr == nullptr || !LongBodyBr->isUnconditional() ||
        LongBodyBr->getSuccessor(0) != BLongLoop) {
      return false;
    }
  }
  // Loop-carried pointer/slot values: either SSA phis or demoted allocas.
  const Value *PtrVal = nullptr;
  const Value *SlotVal = nullptr;
  if (!BLongLoop->phis().empty()) {
    const PHINode *PtrPhi = nullptr;
    const PHINode *SlotPhi = nullptr;
    for (const PHINode &Phi : BLongLoop->phis()) {
      if (Phi.getNumIncomingValues() != 2) {
        return false;
      }
      const Value *FromHead = Phi.getIncomingValueForBlock(BLongHead);
      if (FromHead == nullptr) {
        return false;
      }
      if (FromHead == Sha3Call && SlotPhi == nullptr) {
        SlotPhi = &Phi;
        continue;
      }
      auto FromHeadForm = Ctx.linearize(FromHead);
      LinearForm DataBase = BufferBaseForm;
      DataBase.Const += 32;
      if (formsEqual(FromHeadForm, DataBase) && PtrPhi == nullptr) {
        PtrPhi = &Phi;
        continue;
      }
      return false;
    }
    if (PtrPhi == nullptr || SlotPhi == nullptr) {
      return false;
    }
    const Value *PtrBack = PtrPhi->getIncomingValueForBlock(LongBody);
    const Value *SlotBack = SlotPhi->getIncomingValueForBlock(LongBody);
    if (SlotBack == nullptr || PtrBack == nullptr) {
      return false;
    }
    auto SlotPhiForm = Ctx.linearize(SlotPhi);
    auto PtrPhiForm = Ctx.linearize(PtrPhi);
    if (!SlotPhiForm || !PtrPhiForm) {
      return false;
    }
    LinearForm ExpectedSlot = *SlotPhiForm;
    ExpectedSlot.Const += 1;
    LinearForm ExpectedPtr = *PtrPhiForm;
    ExpectedPtr.Const += 32;
    if (!formsEqual(Ctx.linearize(SlotBack), ExpectedSlot) ||
        !formsEqual(Ctx.linearize(PtrBack), ExpectedPtr)) {
      return false;
    }
    PtrVal = PtrPhi;
    SlotVal = SlotPhi;
  } else {
    std::vector<DemotedSlotInfo> Slots;
    if (!collectDemotedLoopSlots(State.F, BLongLoop, BLongHead, LongBody,
                                 CoreBlocks, Slots)) {
      return false;
    }
    const DemotedSlotInfo *PtrInfo = nullptr;
    const DemotedSlotInfo *SlotInfo = nullptr;
    for (const DemotedSlotInfo &Info : Slots) {
      auto LoadForm = Ctx.linearize(Info.Load);
      auto UpdateForm = Ctx.linearize(Info.UpdateStore->getValueOperand());
      auto InitForm = Ctx.linearize(Info.InitStore->getValueOperand());
      if (!LoadForm || !UpdateForm || !InitForm) {
        return false;
      }
      LinearForm ExpectedSlot = *LoadForm;
      ExpectedSlot.Const += 1;
      LinearForm ExpectedPtr = *LoadForm;
      ExpectedPtr.Const += 32;
      bool SlotIncrement = sameForm(*UpdateForm, ExpectedSlot);
      bool PtrIncrement = sameForm(*UpdateForm, ExpectedPtr);
      LinearForm DataBase = BufferBaseForm;
      DataBase.Const += 32;
      if (SlotIncrement && !PtrIncrement &&
          Info.InitStore->getValueOperand() == Sha3Call) {
        if (SlotInfo != nullptr) {
          return false;
        }
        SlotInfo = &Info;
        continue;
      }
      if (PtrIncrement && !SlotIncrement && sameForm(*InitForm, DataBase)) {
        if (PtrInfo != nullptr) {
          return false;
        }
        PtrInfo = &Info;
        continue;
      }
      return false;
    }
    if (PtrInfo == nullptr || SlotInfo == nullptr || Slots.size() != 2) {
      return false;
    }
    PtrVal = PtrInfo->Load;
    SlotVal = SlotInfo->Load;
    for (const DemotedSlotInfo *Info : {PtrInfo, SlotInfo}) {
      State.AllowedMemOps.insert(Info->Load);
      State.AllowedMemOps.insert(Info->InitStore);
      State.AllowedMemOps.insert(Info->UpdateStore);
    }
  }
  auto SlotPhiForm = Ctx.linearize(SlotVal);
  auto PtrPhiForm = Ctx.linearize(PtrVal);
  if (!SlotPhiForm || !PtrPhiForm) {
    return false;
  }
  LinearForm EndForm = BufferBaseForm;
  EndForm.Const += 32;
  EndForm.addTerm(LenCanon, 1);
  bool TrueIsLess = false;
  if (SelfLoop) {
    LinearForm NextPtr = *PtrPhiForm;
    NextPtr.Const += 32;
    if (!matchLessThan(LoopBr->getCondition(), Ctx, NextPtr, EndForm,
                       TrueIsLess)) {
      return false;
    }
    const BasicBlock *BackSucc =
        TrueIsLess ? LoopSucc0 : LoopSucc1;
    const BasicBlock *ExitSucc =
        TrueIsLess ? LoopSucc1 : LoopSucc0;
    if (BackSucc != BLongLoop || ExitSucc != LoopExit) {
      return false;
    }
  } else {
    if (!matchLessThan(LoopBr->getCondition(), Ctx, *PtrPhiForm, EndForm,
                       TrueIsLess)) {
      return false;
    }
    const BasicBlock *BodySucc = TrueIsLess ? LoopSucc0 : LoopSucc1;
    const BasicBlock *ExitSucc = TrueIsLess ? LoopSucc1 : LoopSucc0;
    if (BodySucc != LongBody || ExitSucc != LoopExit) {
      return false;
    }
  }
  // Body: sload slotPhi -> store to ptrPhi.
  const CallBase *LongLoadCall = nullptr;
  const StoreInst *LongStore = nullptr;
  for (const Instruction &I : *LongBody) {
    if (const auto *Call = dyn_cast<CallBase>(&I)) {
      if (calleeName(*Call) == "evm_sload") {
        SmallVector<const Value *, 4> Words;
        if (!callHasWordArgs(*Call, Words) || Words.size() != 1 ||
            Words[0] != SlotVal || LongLoadCall != nullptr) {
          return false;
        }
        LongLoadCall = Call;
      } else if (calleeName(*Call) == "evm.storage.bytes.long_elem.load") {
        return false;
      }
    }
    if (const auto *Store = dyn_cast<StoreInst>(&I)) {
      if (isSlotAllocaPointer(Store->getPointerOperand())) {
        continue;
      }
      if (LongStore != nullptr) {
        return false;
      }
      LongStore = Store;
    }
  }
  if (LongLoadCall == nullptr || LongStore == nullptr ||
      LongStore->getValueOperand() != LongLoadCall ||
      !formsEqual(Ctx.linearizePtr(LongStore->getPointerOperand()),
                  *PtrPhiForm)) {
    return false;
  }
  State.AllowedCalls.insert(LongLoadCall);
  State.AllowedMemOps.insert(LongStore);
  if (LoopExit != BMerge || ZeroSucc != BMerge) {
    foldDebugMsg("f1-longloop", State.F);
    return false;
  }
  foldDebugMsg("f1-longloop-ok", State.F);

  // --- BMerge: output buffer setup ---
  const CallBase *OutAllocCall = nullptr;
  const Value *OutBufPtr = nullptr;
  for (const Instruction &I : *BMerge) {
    const auto *Call = dyn_cast<CallBase>(&I);
    if (Call != nullptr && calleeName(*Call) == "calloc_unbounded") {
      if (OutAllocCall != nullptr) {
        return false;
      }
      OutAllocCall = Call;
      OutBufPtr = Call;
    }
  }
  if (OutAllocCall == nullptr || OutBufPtr == nullptr) {
    return false;
  }
  State.AllowedCalls.insert(OutAllocCall);
  auto OutBufFormOpt = Ctx.linearizePtr(OutBufPtr);
  if (!OutBufFormOpt) {
    return false;
  }
  LinearForm OutBufForm = *OutBufFormOpt;
  const StoreInst *OutHeaderStore = nullptr;
  const StoreInst *OutLenStore = nullptr;
  const LoadInst *HeaderLoad = nullptr;
  for (const Instruction &I : *BMerge) {
    if (const auto *Load = dyn_cast<LoadInst>(&I)) {
      if (formsEqual(Ctx.linearizePtr(Load->getPointerOperand()),
                     BufferBaseForm)) {
        if (HeaderLoad != nullptr) {
          return false;
        }
        HeaderLoad = Load;
      }
    }
  }
  if (HeaderLoad != nullptr) {
    State.AllowedMemOps.insert(HeaderLoad);
    if (Ctx.resolveAlias(HeaderLoad) == HeaderLoad) {
      // Map the loaded header length to the canonical decoded length.
      Ctx.Aliases[HeaderLoad] = LenCanon;
    }
  }
  for (const Instruction &I : *BMerge) {
    const auto *Store = dyn_cast<StoreInst>(&I);
    if (Store == nullptr || isSlotAllocaPointer(Store->getPointerOperand())) {
      continue;
    }
    auto PtrForm = Ctx.linearizePtr(Store->getPointerOperand());
    if (formsEqual(PtrForm, OutBufForm)) {
      if (OutHeaderStore != nullptr || !constIntEquals(Store->getValueOperand(), 32)) {
        return false;
      }
      OutHeaderStore = Store;
      continue;
    }
    LinearForm ExpectedLenPtr = OutBufForm;
    ExpectedLenPtr.Const += 32;
    if (formsEqual(PtrForm, ExpectedLenPtr)) {
      if (OutLenStore != nullptr) {
        return false;
      }
      const Value *Stored = Store->getValueOperand();
      bool LenOk = State.isLenValue(Stored);
      if (!LenOk && HeaderLoad != nullptr && Stored == HeaderLoad) {
        LenOk = true;
      }
      if (!LenOk) {
        auto StoredForm = Ctx.linearize(Stored);
        auto CanonForm = Ctx.linearize(LenCanon);
        if (!formsEqual(StoredForm, CanonForm)) {
          return false;
        }
      }
      OutLenStore = Store;
      continue;
    }
    return false;
  }
  if (OutHeaderStore == nullptr || OutLenStore == nullptr) {
    foldDebugMsg("f1-merge", State.F);
    return false;
  }
  State.AllowedMemOps.insert(OutHeaderStore);
  State.AllowedMemOps.insert(OutLenStore);
  const auto *MergeBr = dyn_cast<BranchInst>(BMerge->getTerminator());
  if (MergeBr == nullptr || !MergeBr->isUnconditional()) {
    return false;
  }
  const BasicBlock *BPackLoop = MergeBr->getSuccessor(0);
  foldDebugMsg("f1-merge-ok", State.F);

  // --- BPackLoop / BPackBody ---
  const auto *PackBr = dyn_cast<BranchInst>(BPackLoop->getTerminator());
  if (PackBr == nullptr || !PackBr->isConditional()) {
    return false;
  }
  const BasicBlock *PackBody = nullptr;
  const BasicBlock *PackExit = nullptr;
  for (unsigned I = 0; I < 2; ++I) {
    const BasicBlock *Succ = PackBr->getSuccessor(I);
    if (Succ == BReturn) {
      PackExit = Succ;
    } else {
      PackBody = Succ;
    }
  }
  if (PackBody == nullptr || PackExit != BReturn) {
    return false;
  }
  const Value *PackIdxVal = nullptr;
  if (!BPackLoop->phis().empty()) {
    const PHINode *PackIdx = nullptr;
    for (const PHINode &Phi : BPackLoop->phis()) {
      if (PackIdx != nullptr) {
        return false;
      }
      PackIdx = &Phi;
    }
    if (PackIdx == nullptr || PackIdx->getNumIncomingValues() != 2) {
      return false;
    }
    const Value *PackInit = PackIdx->getIncomingValueForBlock(BMerge);
    if (!constIntEquals(PackInit, 0)) {
      return false;
    }
    const Value *PackBack = PackIdx->getIncomingValueForBlock(PackBody);
    auto PackIdxForm = Ctx.linearize(PackIdx);
    if (!PackIdxForm) {
      return false;
    }
    LinearForm ExpectedBack = *PackIdxForm;
    ExpectedBack.Const += 32;
    if (!formsEqual(Ctx.linearize(PackBack), ExpectedBack)) {
      return false;
    }
    PackIdxVal = PackIdx;
  } else {
    std::vector<DemotedSlotInfo> Slots;
    if (!collectDemotedLoopSlots(State.F, BPackLoop, BMerge, PackBody,
                                 CoreBlocks, Slots) ||
        Slots.size() != 1) {
      return false;
    }
    const DemotedSlotInfo &Info = Slots.front();
    if (!constIntEquals(Info.InitStore->getValueOperand(), 0)) {
      return false;
    }
    auto LoadForm = Ctx.linearize(Info.Load);
    if (!LoadForm) {
      return false;
    }
    LinearForm ExpectedBack = *LoadForm;
    ExpectedBack.Const += 32;
    if (!formsEqual(Ctx.linearize(Info.UpdateStore->getValueOperand()),
                    ExpectedBack)) {
      return false;
    }
    PackIdxVal = Info.Load;
    State.AllowedMemOps.insert(Info.Load);
    State.AllowedMemOps.insert(Info.InitStore);
    State.AllowedMemOps.insert(Info.UpdateStore);
  }
  auto PackIdxForm = Ctx.linearize(PackIdxVal);
  auto CanonForm = Ctx.linearize(LenCanon);
  if (!PackIdxForm || !CanonForm) {
    return false;
  }
  bool PackTrueIsLess = false;
  if (!matchLessThan(PackBr->getCondition(), Ctx, *PackIdxForm, *CanonForm,
                     PackTrueIsLess)) {
    return false;
  }
  const BasicBlock *BodySucc = PackTrueIsLess ? PackBr->getSuccessor(0)
                                              : PackBr->getSuccessor(1);
  if (BodySucc != PackBody) {
    return false;
  }
  const LoadInst *PackLoad = nullptr;
  const StoreInst *PackStore = nullptr;
  for (const Instruction &I : *PackBody) {
    if (const auto *L = dyn_cast<LoadInst>(&I)) {
      if (isSlotAllocaPointer(L->getPointerOperand())) {
        continue;
      }
      if (PackLoad != nullptr) {
        return false;
      }
      PackLoad = L;
    }
    if (const auto *S = dyn_cast<StoreInst>(&I)) {
      if (isSlotAllocaPointer(S->getPointerOperand())) {
        continue;
      }
      if (PackStore != nullptr) {
        return false;
      }
      PackStore = S;
    }
  }
  if (PackLoad == nullptr || PackStore == nullptr ||
      PackStore->getValueOperand() != PackLoad) {
    return false;
  }
  {
    LinearForm ExpectedSrc = BufferBaseForm;
    ExpectedSrc.Const += 32;
    ExpectedSrc.addTerm(PackIdxVal, 1);
    if (!formsEqual(Ctx.linearizePtr(PackLoad->getPointerOperand()),
                    ExpectedSrc)) {
      return false;
    }
  }
  {
    LinearForm ExpectedDst = OutBufForm;
    ExpectedDst.Const += 64;
    ExpectedDst.addTerm(PackIdxVal, 1);
    if (!formsEqual(Ctx.linearizePtr(PackStore->getPointerOperand()),
                    ExpectedDst)) {
      return false;
    }
  }
  State.AllowedMemOps.insert(PackLoad);
  State.AllowedMemOps.insert(PackStore);
  const auto *PackBodyBr = dyn_cast<BranchInst>(PackBody->getTerminator());
  if (PackBodyBr == nullptr || !PackBodyBr->isUnconditional() ||
      PackBodyBr->getSuccessor(0) != BPackLoop) {
    foldDebugMsg("f1-pack", State.F);
    return false;
  }
  foldDebugMsg("f1-pack-ok", State.F);

  // --- BReturn ---
  if (BReturn == nullptr) {
    return false;
  }
  const StoreInst *ZeroStore = nullptr;
  for (const Instruction &I : *BReturn) {
    if (const auto *Store = dyn_cast<StoreInst>(&I)) {
      LinearForm Expected = OutBufForm;
      Expected.Const += 64;
      Expected.addTerm(LenCanon, 1);
      if (ZeroStore != nullptr ||
          !constIntEquals(Store->getValueOperand(), 0) ||
          !formsEqual(Ctx.linearizePtr(Store->getPointerOperand()), Expected)) {
        return false;
      }
      ZeroStore = Store;
    }
  }
  if (ZeroStore == nullptr) {
    return false;
  }
  if (!ZeroStore->comesBefore(ReturnCall)) {
    return false;
  }
  State.AllowedMemOps.insert(ZeroStore);
  {
    auto OffForm = Ctx.linearize(RetOffset);
    if (!formsEqual(OffForm, OutBufForm)) {
      return false;
    }
    auto LenForm = Ctx.linearize(RetLength);
    if (!LenForm || LenForm->Terms.size() != 1 || LenForm->Const != 64 ||
        LenForm->Terms.begin()->second != 1) {
      return false;
    }
    const Value *AlignVal = LenForm->Terms.begin()->first;
    if (!matchAlignUp32(AlignVal, Ctx, LenCanon)) {
      return false;
    }
  }

  State.RoleBlocks = {BLoad, BTestLen, BShort, BLongHead, BLongLoop,
                      LongBody, BMerge, BPackLoop, PackBody, BReturn};
  bool Accounted = validateCoreAccounting(State, Ctx, CoreBlocks);
  if (!Accounted) {
    foldDebugMsg("f1-accounting", State.F);
  }
  return Accounted;
}

// ---------------------------------------------------------------------------
// Family 2: via-ir 1-loop getter + outlined helpers
// ---------------------------------------------------------------------------
bool matchFamily2(FoldState &State, FoldCtx &Ctx,
                  const std::set<const BasicBlock *> &CoreBlocks) {
  const BasicBlock *BReturn = nullptr;
  const CallBase *ReturnCall = nullptr;
  for (const BasicBlock *BB : CoreBlocks) {
    for (const Instruction &I : *BB) {
      if (const auto *Call = dyn_cast<CallBase>(&I)) {
        if (calleeName(*Call) == "evm_return") {
          if (ReturnCall != nullptr) {
            return false;
          }
          ReturnCall = Call;
          BReturn = BB;
        }
      }
    }
  }
  if (ReturnCall == nullptr || !isDynamicReturnSite(*ReturnCall)) {
    return false;
  }
  State.ReturnBlock = BReturn;
  State.AllowedCalls.insert(ReturnCall);
  const Value *RetOffset = nullptr;
  const Value *RetLength = nullptr;
  if (!matchEvmReturn(*ReturnCall, RetOffset, RetLength)) {
    return false;
  }

  const BasicBlock *BRead = nullptr;
  for (const BasicBlock *BB : CoreBlocks) {
    bool HasCorePred = false;
    for (const BasicBlock *P : predecessors(BB)) {
      if (CoreBlocks.count(P)) {
        HasCorePred = true;
      }
    }
    if (!HasCorePred) {
      if (BRead != nullptr) {
        return false;
      }
      BRead = BB;
    }
  }
  if (BRead == nullptr) {
    return false;
  }
  for (const BasicBlock *P : predecessors(BRead)) {
    if (CoreBlocks.count(P)) {
      return false;
    }
  }
  APInt Slot{256, 0};
  bool FoundSlot = false;
  if (!findSlotFromBlock(*BRead, Ctx, Slot, FoundSlot) || !FoundSlot) {
    return false;
  }
  State.Slot = Slot;
  if (!analyzeLengthSources(State, Ctx, CoreBlocks)) {
    foldDebugMsg("f2-lengths", State.F);
    return false;
  }
  const Value *LenCanon = State.LenCanon;
  foldDebugMsg("f2-lengths-ok", State.F);

  // --- BRead ---
  const StoreInst *HeaderStore = nullptr;
  LinearForm RawBufForm;
  for (const Instruction &I : *BRead) {
    if (const auto *Store = dyn_cast<StoreInst>(&I)) {
      if (isSlotAllocaPointer(Store->getPointerOperand())) {
        continue;
      }
      if (HeaderStore != nullptr || !State.isLenValue(Store->getValueOperand())) {
        return false;
      }
      auto PtrForm = Ctx.linearizePtr(Store->getPointerOperand());
      if (!PtrForm) {
        return false;
      }
      HeaderStore = Store;
      RawBufForm = *PtrForm;
    }
  }
  if (HeaderStore == nullptr) {
    return false;
  }
  // The raw buffer base must not overlap the EVM scratch slot [0, 32).
  if (RawBufForm.Terms.empty()) {
    if (RawBufForm.Const < 32) {
      return false;
    }
  } else {
    if (RawBufForm.Const != 0 || RawBufForm.Terms.size() != 1 ||
        RawBufForm.Terms.begin()->second != 1) {
      return false;
    }
    const Value *BaseVal = RawBufForm.Terms.begin()->first;
    const auto *BaseCall = dyn_cast<CallBase>(BaseVal);
    if (BaseCall == nullptr ||
        (calleeName(*BaseCall) != "calloc_unbounded" &&
         calleeName(*BaseCall) != "calloc") ||
        BaseCall->arg_size() != 0) {
      return false;
    }
    State.AllowedCalls.insert(BaseCall);
  }
  State.AllowedMemOps.insert(HeaderStore);
  const auto *ReadBr = dyn_cast<BranchInst>(BRead->getTerminator());
  if (ReadBr == nullptr || !ReadBr->isConditional()) {
    return false;
  }
  // Find low-bit test on a raw length word.
  const Value *LowBit = nullptr;
  const Value *LowWord = nullptr;
  for (const Instruction &I : *BRead) {
    const Value *Op = nullptr;
    if (matchAndOne(&I, Op) && State.isRawWord(Op)) {
      LowBit = &I;
      LowWord = Op;
      break;
    }
  }
  if (LowBit == nullptr) {
    return false;
  }
  bool TrueMeansEven = false;
  if (!matchLowBitCondition(ReadBr->getCondition(), LowWord,
                            TrueMeansEven)) {
    // matchLowBitCondition expects the raw Word, but LowWord is a call value
    // and cond compares LowBit with 0: match manually.
    const auto *Cmp = dyn_cast<ICmpInst>(ReadBr->getCondition());
    if (Cmp == nullptr || LowBit == nullptr) {
      return false;
    }
    ICmpInst::Predicate Pred = Cmp->getPredicate();
    if (constIntEquals(Cmp->getOperand(1), 0) &&
        Cmp->getOperand(0) == LowBit) {
      if (Pred == ICmpInst::ICMP_EQ) {
        TrueMeansEven = true;
      } else if (Pred == ICmpInst::ICMP_NE) {
        TrueMeansEven = false;
      } else {
        return false;
      }
    } else if (constIntEquals(Cmp->getOperand(0), 0) &&
               Cmp->getOperand(1) == LowBit) {
      Pred = ICmpInst::getSwappedPredicate(Pred);
      if (Pred == ICmpInst::ICMP_EQ) {
        TrueMeansEven = true;
      } else if (Pred == ICmpInst::ICMP_NE) {
        TrueMeansEven = false;
      } else {
        return false;
      }
    } else {
      return false;
    }
  }
  const BasicBlock *EvenSucc =
      TrueMeansEven ? ReadBr->getSuccessor(0) : ReadBr->getSuccessor(1);
  const BasicBlock *OddSucc =
      TrueMeansEven ? ReadBr->getSuccessor(1) : ReadBr->getSuccessor(0);
  const BasicBlock *BShort = EvenSucc;
  const BasicBlock *BLongHead = OddSucc;
  foldDebugMsg("f2-bread-ok", State.F);

  // --- BShort ---
  const StoreInst *ShortStore = nullptr;
  bool SawShortData = false;
  for (const Instruction &I : *BShort) {
    const auto *Call = dyn_cast<CallBase>(&I);
    if (Call != nullptr &&
        calleeName(*Call) == "evm.storage.bytes.short_data.load") {
      SmallVector<const Value *, 4> Words;
      if (!callHasWordArgs(*Call, Words) || Words.size() != 1 ||
          !isSlotValue(Words[0], Ctx, State.Slot)) {
        return false;
      }
      State.AllowedCalls.insert(Call);
      SawShortData = true;
    }
    if (const auto *Store = dyn_cast<StoreInst>(&I)) {
      if (isSlotAllocaPointer(Store->getPointerOperand())) {
        continue;
      }
      if (ShortStore != nullptr) {
        return false;
      }
      LinearForm Expected = RawBufForm;
      Expected.Const += 32;
      if (!formsEqual(Ctx.linearizePtr(Store->getPointerOperand()), Expected)) {
        return false;
      }
      bool ValueOk = false;
      for (const Instruction &J : *BShort) {
        const auto *Call2 = dyn_cast<CallBase>(&J);
        if (Call2 != nullptr &&
            calleeName(*Call2) == "evm.storage.bytes.short_data.load" &&
            Store->getValueOperand() == Call2) {
          ValueOk = true;
        }
      }
      for (const Value *Raw : State.RawWords) {
        if (matchShortDataFromRaw(Store->getValueOperand(), Raw, Ctx)) {
          ValueOk = true;
        }
      }
      if (!ValueOk) {
        return false;
      }
      ShortStore = Store;
      SawShortData = true;
    }
  }
  if (ShortStore == nullptr || !SawShortData) {
    foldDebugMsg("f2-short", State.F);
    return false;
  }
  const auto *ShortBr = dyn_cast<BranchInst>(BShort->getTerminator());
  if (ShortBr == nullptr || !ShortBr->isUnconditional()) {
    return false;
  }
  const BasicBlock *BMerge = ShortBr->getSuccessor(0);
  State.AllowedMemOps.insert(ShortStore);
  foldDebugMsg("f2-short-ok", State.F);

  // --- BLongHead ---
  const StoreInst *Mem0Store = nullptr;
  const CallBase *Sha3Call = nullptr;
  for (const Instruction &I : *BLongHead) {
    if (const auto *Store = dyn_cast<StoreInst>(&I)) {
      if (isSlotAllocaPointer(Store->getPointerOperand())) {
        continue;
      }
      if (Mem0Store != nullptr) {
        return false;
      }
      const auto *CI = dyn_cast<ConstantInt>(Store->getValueOperand());
      if (CI == nullptr || CI->getValue() != State.Slot ||
          !formsEqual(Ctx.linearizePtr(Store->getPointerOperand()),
                      LinearForm{})) {
        return false;
      }
      Mem0Store = Store;
    }
    if (const auto *Call = dyn_cast<CallBase>(&I);
        Call != nullptr && calleeName(*Call) == "evm_sha3") {
      SmallVector<const Value *, 4> Words;
      if (!callHasWordArgs(*Call, Words) || Words.size() != 2 ||
          !constIntEquals(Words[0], 0) || !constIntEquals(Words[1], 32)) {
        return false;
      }
      if (Sha3Call != nullptr) {
        return false;
      }
      Sha3Call = Call;
    }
  }
  if (Sha3Call != nullptr &&
      (Mem0Store == nullptr || !Mem0Store->comesBefore(Sha3Call))) {
    return false;
  }
  const auto *LongHeadBr = dyn_cast<BranchInst>(BLongHead->getTerminator());
  if (LongHeadBr == nullptr || !LongHeadBr->isUnconditional()) {
    return false;
  }
  const BasicBlock *BLongLoop = LongHeadBr->getSuccessor(0);
  foldDebugMsg("f2-longhead-ok", State.F);

  // --- BLongLoop ---
  const auto *LoopBr = dyn_cast<BranchInst>(BLongLoop->getTerminator());
  if (LoopBr == nullptr || !LoopBr->isConditional()) {
    return false;
  }
  const BasicBlock *LoopSucc0 = LoopBr->getSuccessor(0);
  const BasicBlock *LoopSucc1 = LoopBr->getSuccessor(1);
  const BasicBlock *LongBody = nullptr;
  const BasicBlock *LoopExit = nullptr;
  bool SelfLoop = false;
  if (LoopSucc0 == BLongLoop || LoopSucc1 == BLongLoop) {
    SelfLoop = true;
    LongBody = BLongLoop;
    LoopExit = LoopSucc0 == BLongLoop ? LoopSucc1 : LoopSucc0;
  } else {
    for (unsigned I = 0; I < 2; ++I) {
      const BasicBlock *Succ = LoopBr->getSuccessor(I);
      const auto *SBr = dyn_cast<BranchInst>(Succ->getTerminator());
      if (SBr != nullptr && SBr->isUnconditional() &&
          SBr->getSuccessor(0) == BLongLoop) {
        LongBody = Succ;
      } else {
        LoopExit = Succ;
      }
    }
  }
  if (LongBody == nullptr || LoopExit == nullptr || LoopExit != BMerge) {
    return false;
  }
  if (!SelfLoop) {
    const auto *LongBodyBr = dyn_cast<BranchInst>(LongBody->getTerminator());
    if (LongBodyBr == nullptr || !LongBodyBr->isUnconditional() ||
        LongBodyBr->getSuccessor(0) != BLongLoop) {
      return false;
    }
  }
  auto InitIsSlotHash = [&](const Value *InitVal) -> bool {
    if (const auto *FromCI = dyn_cast_or_null<ConstantInt>(InitVal)) {
      return FromCI->getBitWidth() == 256 &&
             FromCI->getValue() == keccak256Slot(State.Slot);
    }
    if (const auto *Sha3 = dyn_cast_or_null<CallBase>(InitVal);
        Sha3 != nullptr && calleeName(*Sha3) == "evm_sha3") {
      SmallVector<const Value *, 4> Words;
      if (callHasWordArgs(*Sha3, Words) && Words.size() == 2 &&
          constIntEquals(Words[0], 0) && constIntEquals(Words[1], 32) &&
          Mem0Store != nullptr && Sha3 == Sha3Call) {
        State.AllowedCalls.insert(Sha3);
        return true;
      }
    }
    return false;
  };
  const Value *SlotVal = nullptr;
  const Value *OffVal = nullptr;
  if (!BLongLoop->phis().empty()) {
    const PHINode *SlotPhi = nullptr;
    const PHINode *OffPhi = nullptr;
    for (const PHINode &Phi : BLongLoop->phis()) {
      if (Phi.getNumIncomingValues() != 2 ||
          Phi.getIncomingValueForBlock(BLongHead) == nullptr) {
        return false;
      }
    }
    for (const PHINode &Phi : BLongLoop->phis()) {
      const Value *FromHead = Phi.getIncomingValueForBlock(BLongHead);
      if (InitIsSlotHash(FromHead) && SlotPhi == nullptr) {
        SlotPhi = &Phi;
        continue;
      }
      auto HeadForm = Ctx.linearize(FromHead);
      if (formsEqual(HeadForm, LinearForm{}) && OffPhi == nullptr) {
        OffPhi = &Phi;
        continue;
      }
      return false;
    }
    if (SlotPhi == nullptr || OffPhi == nullptr) {
      return false;
    }
    const Value *SlotBack = SlotPhi->getIncomingValueForBlock(LongBody);
    const Value *OffBack = OffPhi->getIncomingValueForBlock(LongBody);
    auto SlotPhiForm = Ctx.linearize(SlotPhi);
    auto OffPhiForm = Ctx.linearize(OffPhi);
    if (!SlotPhiForm || !OffPhiForm || SlotBack == nullptr ||
        OffBack == nullptr) {
      return false;
    }
    LinearForm ExpectedSlot = *SlotPhiForm;
    ExpectedSlot.Const += 1;
    LinearForm ExpectedOff = *OffPhiForm;
    ExpectedOff.Const += 32;
    if (!formsEqual(Ctx.linearize(SlotBack), ExpectedSlot) ||
        !formsEqual(Ctx.linearize(OffBack), ExpectedOff)) {
      return false;
    }
    SlotVal = SlotPhi;
    OffVal = OffPhi;
  } else {
    std::vector<DemotedSlotInfo> Slots;
    if (!collectDemotedLoopSlots(State.F, BLongLoop, BLongHead, LongBody,
                                 CoreBlocks, Slots)) {
      return false;
    }
    const DemotedSlotInfo *SlotInfo = nullptr;
    const DemotedSlotInfo *OffInfo = nullptr;
    for (const DemotedSlotInfo &Info : Slots) {
      auto LoadForm = Ctx.linearize(Info.Load);
      auto UpdateForm = Ctx.linearize(Info.UpdateStore->getValueOperand());
      auto InitForm = Ctx.linearize(Info.InitStore->getValueOperand());
      if (!LoadForm || !UpdateForm || !InitForm) {
        return false;
      }
      LinearForm ExpectedSlot = *LoadForm;
      ExpectedSlot.Const += 1;
      LinearForm ExpectedOff = *LoadForm;
      ExpectedOff.Const += 32;
      bool SlotInc = sameForm(*UpdateForm, ExpectedSlot);
      bool OffInc = sameForm(*UpdateForm, ExpectedOff);
      if (SlotInc && !OffInc &&
          InitIsSlotHash(Info.InitStore->getValueOperand())) {
        if (SlotInfo != nullptr) {
          return false;
        }
        SlotInfo = &Info;
        continue;
      }
      if (OffInc && !SlotInc &&
          formsEqual(InitForm, LinearForm{}) && OffInfo == nullptr) {
        OffInfo = &Info;
        continue;
      }
      return false;
    }
    if (SlotInfo == nullptr || OffInfo == nullptr || Slots.size() != 2) {
      return false;
    }
    SlotVal = SlotInfo->Load;
    OffVal = OffInfo->Load;
    for (const DemotedSlotInfo *Info : {SlotInfo, OffInfo}) {
      State.AllowedMemOps.insert(Info->Load);
      State.AllowedMemOps.insert(Info->InitStore);
      State.AllowedMemOps.insert(Info->UpdateStore);
    }
    (void)SlotInfo;
  }
  auto SlotPhiForm = Ctx.linearize(SlotVal);
  auto OffPhiForm = Ctx.linearize(OffVal);
  if (!SlotPhiForm || !OffPhiForm) {
    return false;
  }
  if (Mem0Store != nullptr) {
    State.AllowedMemOps.insert(Mem0Store);
  } else if (std::getenv("NOTDEC_STORAGE_FOLD_DEBUG") != nullptr) {
    // Constant-hash paths without the dead mem[0] store are fine.
  }
  // Loop condition: off < len.
  auto LenForm = Ctx.linearize(LenCanon);
  if (!LenForm) {
    return false;
  }
  bool TrueIsLess = false;
  if (SelfLoop) {
    // Not expected for via-ir, but support post-increment condition.
    LinearForm NextOff = *OffPhiForm;
    NextOff.Const += 32;
    if (!matchLessThan(LoopBr->getCondition(), Ctx, NextOff, *LenForm,
                       TrueIsLess)) {
      return false;
    }
  } else {
    if (!matchLessThan(LoopBr->getCondition(), Ctx, *OffPhiForm, *LenForm,
                       TrueIsLess)) {
      return false;
    }
  }
  const BasicBlock *BodySucc = TrueIsLess ? LoopSucc0 : LoopSucc1;
  const BasicBlock *ExitSucc = TrueIsLess ? LoopSucc1 : LoopSucc0;
  if (BodySucc != LongBody || ExitSucc != LoopExit) {
    return false;
  }
  // Body: sload slotPhi -> store to rawBuf+32+offPhi.
  const CallBase *LongLoadCall = nullptr;
  const StoreInst *LongStore = nullptr;
  for (const Instruction &I : *LongBody) {
    if (const auto *Call = dyn_cast<CallBase>(&I)) {
      if (calleeName(*Call) == "evm_sload") {
        SmallVector<const Value *, 4> Words;
        if (!callHasWordArgs(*Call, Words) || Words.size() != 1 ||
            Words[0] != SlotVal || LongLoadCall != nullptr) {
          return false;
        }
        LongLoadCall = Call;
      }
    }
    if (const auto *Store = dyn_cast<StoreInst>(&I)) {
      if (isSlotAllocaPointer(Store->getPointerOperand())) {
        continue;
      }
      if (LongStore != nullptr) {
        return false;
      }
      LongStore = Store;
    }
  }
  if (LongLoadCall == nullptr || LongStore == nullptr ||
      LongStore->getValueOperand() != LongLoadCall) {
    return false;
  }
  {
    LinearForm Expected = RawBufForm;
    Expected.Const += 32;
    Expected.addTerm(OffVal, 1);
    if (!formsEqual(Ctx.linearizePtr(LongStore->getPointerOperand()),
                    Expected)) {
      return false;
    }
  }
  State.AllowedCalls.insert(LongLoadCall);
  State.AllowedMemOps.insert(LongStore);
  foldDebugMsg("f2-longloop-ok", State.F);

  // --- Merge / return ---
  // Support BMerge == BReturn or BMerge -> BReturn.
  foldDebugMsg("f2-merge-start", State.F);
  if (BMerge != BReturn) {
    const auto *MergeBr = dyn_cast<BranchInst>(BMerge->getTerminator());
    if (MergeBr == nullptr || !MergeBr->isUnconditional() ||
        MergeBr->getSuccessor(0) != BReturn) {
      return false;
    }
  }
  const Value *PaddedVal = nullptr;
  LinearForm LoopExitOff = *OffPhiForm;
  if (SelfLoop) {
    LoopExitOff.Const += 32;
  }
  if (!BMerge->phis().empty()) {
    const PHINode *PaddedPhi = nullptr;
    for (const PHINode &Phi : BMerge->phis()) {
      if (PaddedPhi != nullptr) {
        return false;
      }
      PaddedPhi = &Phi;
    }
    if (PaddedPhi == nullptr || PaddedPhi->getNumIncomingValues() != 2) {
      return false;
    }
    const Value *FromShort = PaddedPhi->getIncomingValueForBlock(BShort);
    const Value *FromLoop = PaddedPhi->getIncomingValueForBlock(BLongLoop);
    if (FromShort == nullptr || FromLoop == nullptr ||
        !matchShortPaddedSize(FromShort, Ctx, LenCanon)) {
      return false;
    }
    auto FromLoopForm = Ctx.linearize(FromLoop);
    if (!formsEqual(FromLoopForm, LoopExitOff)) {
      return false;
    }
    PaddedVal = PaddedPhi;
  } else {
    const LoadInst *MergeSlotLoad = nullptr;
    for (const Instruction &I : *BMerge) {
      if (const auto *Load = dyn_cast<LoadInst>(&I)) {
        if (isSlotAllocaPointer(Load->getPointerOperand())) {
          if (MergeSlotLoad != nullptr) {
            return false;
          }
          MergeSlotLoad = Load;
        }
      }
    }
    if (MergeSlotLoad == nullptr) {
      return false;
    }
    const auto *Alloca =
        dyn_cast<AllocaInst>(MergeSlotLoad->getPointerOperand());
    if (Alloca == nullptr) {
      return false;
    }
    const StoreInst *ShortStorePadded = nullptr;
    const StoreInst *LoopStorePadded = nullptr;
    for (const BasicBlock *BB : CoreBlocks) {
      for (const Instruction &I : *BB) {
        const auto *Store = dyn_cast<StoreInst>(&I);
        if (Store == nullptr || Store->getPointerOperand() != Alloca) {
          continue;
        }
        if (Store->getParent() == BShort) {
          if (ShortStorePadded != nullptr) {
            return false;
          }
          ShortStorePadded = Store;
        } else if (Store->getParent() == BLongLoop) {
          if (LoopStorePadded != nullptr) {
            return false;
          }
          LoopStorePadded = Store;
        } else {
          return false;
        }
      }
    }
    if (ShortStorePadded == nullptr || LoopStorePadded == nullptr ||
        !matchShortPaddedSize(ShortStorePadded->getValueOperand(), Ctx,
                              LenCanon)) {
      return false;
    }
    if (!formsEqual(Ctx.linearize(LoopStorePadded->getValueOperand()),
                    LoopExitOff)) {
      return false;
    }
    State.AllowedMemOps.insert(MergeSlotLoad);
    State.AllowedMemOps.insert(ShortStorePadded);
    State.AllowedMemOps.insert(LoopStorePadded);
    PaddedVal = MergeSlotLoad;
  }
  foldDebugMsg("f2-merge-values-ok", State.F);

  // Collect tail blocks: merge block and return block.
  std::set<const BasicBlock *> TailBlocks;
  TailBlocks.insert(BMerge);
  TailBlocks.insert(BReturn);

  // Find validated helper calls in the tail.
  const CallBase *AllocCall = nullptr;
  const CallBase *AbiCall = nullptr;
  MemAllocHelperInfo AllocInfo;
  AbiEncodeHelperInfo AbiInfo;
  for (const BasicBlock *BB : TailBlocks) {
    for (const Instruction &I : *BB) {
      const auto *Call = dyn_cast<CallBase>(&I);
      if (Call == nullptr) {
        continue;
      }
      const llvm::Function *Callee = Call->getCalledFunction();
      if (Callee == nullptr || Callee->isDeclaration()) {
        continue;
      }
      AbiEncodeHelperInfo ParsedAbi;
      if (validateAbiEncodeHelper(*Callee, ParsedAbi)) {
        foldDebugMsg("f2-helper-abi", State.F);
        if (AbiCall != nullptr) {
          return false;
        }
        AbiCall = Call;
        AbiInfo = ParsedAbi;
        continue;
      }
      MemAllocHelperInfo ParsedAlloc;
      if (validateMemoryAllocHelper(*Callee, ParsedAlloc)) {
        foldDebugMsg("f2-helper-alloc", State.F);
        if (AllocCall != nullptr) {
          return false;
        }
        AllocCall = Call;
        AllocInfo = ParsedAlloc;
        continue;
      }
      // Any other internal helper call is not part of the verified tail.
      if (storageFoldDebug()) {
        llvm::errs() << "[storage-fold-step] f2-helper-reject "
                     << Callee->getName() << " fn=" << State.F.getName()
                     << "\n";
      }
      return false;
    }
  }
  if (AbiCall == nullptr || AllocCall == nullptr) {
    foldDebugMsg(AllocCall == nullptr ? "f2-tail-alloc" : "f2-tail-abi",
                 State.F);
    return false;
  }
  State.AllowedCalls.insert(AbiCall);

  // Locate the free-memory-pointer load (mload(64)).
  const LoadInst *OutBaseLoad = nullptr;
  for (const BasicBlock *BB : TailBlocks) {
    for (const Instruction &I : *BB) {
      const auto *Load = dyn_cast<LoadInst>(&I);
      if (Load == nullptr) {
        continue;
      }
      if (isSlotAllocaPointer(Load->getPointerOperand())) {
        continue;
      }
      if (formsEqual(Ctx.linearizePtr(Load->getPointerOperand()),
                     LinearForm{})) {
        // constant 0 load is not used in this shape
      }
      LinearForm Ptr64;
      Ptr64.Const = 64;
      if (!formsEqual(Ctx.linearizePtr(Load->getPointerOperand()), Ptr64)) {
        return false;
      }
      if (OutBaseLoad != nullptr) {
        return false;
      }
      OutBaseLoad = Load;
    }
  }
  if (OutBaseLoad == nullptr) {
    return false;
  }
  State.AllowedMemOps.insert(OutBaseLoad);
  foldDebugMsg("f2-outbase-ok", State.F);

  // Validate alloc helper call arguments and ordering w.r.t. OutBaseLoad.
  if (AllocInfo.BaseArgNo >= AllocCall->arg_size() ||
      AllocInfo.SizeArgNo >= AllocCall->arg_size()) {
    return false;
  }
  auto BaseArgForm =
      Ctx.linearize(AllocCall->getArgOperand(AllocInfo.BaseArgNo));
  if (!formsEqual(BaseArgForm, RawBufForm)) {
    return false;
  }
  auto SizeArgForm =
      Ctx.linearize(AllocCall->getArgOperand(AllocInfo.SizeArgNo));
  if (!SizeArgForm || PaddedVal == nullptr) {
    return false;
  }
  LinearForm ExpectedSize;
  ExpectedSize.addTerm(PaddedVal, 1);
  ExpectedSize.Const = 32;
  if (!formsEqual(SizeArgForm, ExpectedSize)) {
    return false;
  }
  if (AllocCall->getParent() == OutBaseLoad->getParent()) {
    if (!AllocCall->comesBefore(OutBaseLoad)) {
      return false;
    }
  } else {
    if (AllocCall->getParent() != BMerge ||
        OutBaseLoad->getParent() != BReturn) {
      return false;
    }
    const auto *MergeBr = dyn_cast<BranchInst>(BMerge->getTerminator());
    if (MergeBr == nullptr || !MergeBr->isUnconditional() ||
        MergeBr->getSuccessor(0) != BReturn) {
      return false;
    }
  }
  State.AllowedCalls.insert(AllocCall);
  if (AbiInfo.DstArgNo >= AbiCall->arg_size() ||
      AbiInfo.SrcArgNo >= AbiCall->arg_size()) {
    return false;
  }
  auto DstArgForm = Ctx.linearize(AbiCall->getArgOperand(AbiInfo.DstArgNo));
  auto SrcArgForm = Ctx.linearize(AbiCall->getArgOperand(AbiInfo.SrcArgNo));
  {
    LinearForm ExpectedDst;
    ExpectedDst.addTerm(OutBaseLoad, 1);
    if (!formsEqual(DstArgForm, ExpectedDst)) {
      return false;
    }
  }
  if (!formsEqual(SrcArgForm, RawBufForm)) {
    return false;
  }
  foldDebugMsg("f2-callargs-ok", State.F);

  // Return offset must be outBase; length must be abiEnd - outBase.
  {
    LinearForm ExpectedOff;
    ExpectedOff.addTerm(OutBaseLoad, 1);
    if (!formsEqual(Ctx.linearize(RetOffset), ExpectedOff)) {
      return false;
    }
    auto LenExprForm = Ctx.linearize(RetLength);
    if (!LenExprForm || LenExprForm->Terms.size() != 2 ||
        LenExprForm->Const != 0) {
      return false;
    }
    bool SawEnd = false;
    bool SawBase = false;
    for (const auto &Term : LenExprForm->Terms) {
      if (Term.first == AbiCall && Term.second == 1) {
        SawEnd = true;
      } else if (Term.first == OutBaseLoad && Term.second == -1) {
        SawBase = true;
      } else {
        return false;
      }
    }
    if (!SawEnd || !SawBase) {
      return false;
    }
  }

  State.RoleBlocks = {BRead, BShort, BLongHead, BLongLoop,
                      LongBody, BMerge, BReturn};
  return validateCoreAccounting(State, Ctx, CoreBlocks);
}

bool hasSingleDynamicReturnType(const std::vector<std::string> *ReturnTypes) {
  if (ReturnTypes == nullptr || ReturnTypes->size() != 1) {
    return false;
  }
  const std::string &T = (*ReturnTypes)[0];
  return T == "string" || T == "bytes";
}

bool isFoldableEntryFunction(const llvm::Function &F) {
  if (F.isDeclaration() || !F.getName().starts_with("public_") ||
      F.hasMetadata("notdec.solidity.selector_outlined_body")) {
    return false;
  }
  StringRef Name = F.getName();
  if (Name.starts_with("public_fallback") ||
      Name.starts_with("public_receive") ||
      Name.contains("function_selector") ||
      Name.contains("selector_inline")) {
    return false;
  }
  return true;
}

} // namespace

std::optional<Block> tryFoldStorageBytesReturn(
    const llvm::Function &F, const std::vector<std::string> *ReturnTypes,
    bool IsPayable) {
  const bool Debug =
      []() {
        const char *Env = std::getenv("NOTDEC_STORAGE_FOLD_DEBUG");
        return Env != nullptr && Env[0] != '\0' && std::string(Env) != "0";
      }();
  if (Debug) {
    llvm::errs() << "[storage-fold-try] fn=" << F.getName() << " rets="
                 << (ReturnTypes == nullptr ? 0 : ReturnTypes->size());
    if (ReturnTypes != nullptr) {
      for (const std::string &T : *ReturnTypes) {
        llvm::errs() << ":" << T;
      }
    }
    llvm::errs() << "\n";
  }
  if (!isFoldableEntryFunction(F) || !hasSingleDynamicReturnType(ReturnTypes)) {
    return std::nullopt;
  }
  FoldCtx Ctx{*F.getParent(), /*EnableUniformArgs=*/true};
  GuardAnalysis Guards;
  if (!analyzeGuards(F, Ctx, Guards) || Guards.CoreEntry == nullptr) {
    if (Debug) {
      llvm::errs() << "[storage-fold-try] guard failed fn=" << F.getName()
                   << "\n";
    }
    return std::nullopt;
  }
  if (Debug) {
    llvm::errs() << "[storage-fold-try] guard ok fn=" << F.getName()
                 << " guards=" << Guards.Entries.size()
                 << " core=" << Guards.CoreEntry->getName() << "\n";
  }
  std::set<const BasicBlock *> Reach;
  collectReachable(F, Reach);
  std::set<const BasicBlock *> CoreBlocks;
  for (const BasicBlock *BB : Reach) {
    if (!Guards.PrefixBlocks.count(BB)) {
      CoreBlocks.insert(BB);
    }
  }
  if (CoreBlocks.empty()) {
    return std::nullopt;
  }
  std::set<const BasicBlock *> CoreReach;
  if (!isCoreReachableFrom(Guards.CoreEntry, CoreBlocks, CoreReach)) {
    return std::nullopt;
  }

  std::optional<APInt> FoldSlot;
  auto TryFamily = [&](bool Family2) -> bool {
    FoldState State{F, ReturnTypes, IsPayable};
    FoldCtx LocalCtx{*F.getParent(), /*EnableUniformArgs=*/true};
    // Reuse outer ctx aliases/guard context? Guard analysis did not mutate
    // aliases, so a fresh context is equivalent.
    if (Family2) {
      if (!matchFamily2(State, LocalCtx, CoreBlocks)) {
        return false;
      }
    } else {
      if (!matchFamily1(State, LocalCtx, CoreBlocks)) {
        return false;
      }
    }
    FoldSlot = State.Slot;
    return true;
  };

  bool Matched = TryFamily(/*Family2=*/true);
  if (!Matched) {
    Matched = TryFamily(/*Family2=*/false);
  }
  if (!Matched || !FoldSlot.has_value()) {
    if (Debug) {
      llvm::errs() << "[storage-fold-try] match failed fn=" << F.getName()
                   << "\n";
    }
    return std::nullopt;
  }
  if (Debug) {
    SmallString<80> Buf;
    FoldSlot->toString(Buf, 10, false);
    llvm::errs() << "[storage-fold-try] match ok fn=" << F.getName()
                 << " slot=" << Buf.str() << "\n";
  }

  const std::string ReturnType = (*ReturnTypes)[0];
  const char *Intrinsic =
      ReturnType == "string" ? "__evm_sload_string" : "__evm_sload_bytes";
  recordIntrinsicUse(Intrinsic);

  Block Out;
  for (const GuardEntry &Entry : Guards.Entries) {
    ExprPtr Condition;
    if (Entry.IsCallvalueZero) {
      ExprPtr CallValue;
      if (IsPayable) {
        CallValue = makeExpr(MemberAccessExpr{makeExpr(IdentifierExpr{"msg"}),
                                              "value"});
      } else {
        recordIntrinsicUse("__evm_callvalue");
        CallValue = makeExpr(
            CallExpr{makeExpr(IdentifierExpr{"__evm_callvalue"}), {}, {}});
      }
      Condition = makeExpr(BinaryExpr{std::move(CallValue), "==",
                                      makeExpr(LiteralExpr{"0", ""}), 3,
                                      false, false});
    } else {
      ExprPtr Msg = makeExpr(IdentifierExpr{"msg"});
      ExprPtr Data = makeExpr(MemberAccessExpr{std::move(Msg), "data"});
      ExprPtr Length = makeExpr(MemberAccessExpr{std::move(Data), "length"});
      Condition = makeExpr(BinaryExpr{
          std::move(Length), ">=",
          makeExpr(LiteralExpr{std::to_string(Entry.MinSize), ""}), 4, false,
          false});
    }
    Out.Statements.push_back(
        makeStmt(RequireStatement{std::move(Condition), {}}));
  }
  SmallString<80> SlotBuf;
  FoldSlot->toString(SlotBuf, 10, /*isSigned=*/false);
  std::string SlotText = std::string(SlotBuf.str());
  ExprPtr SlotExpr = makeExpr(LiteralExpr{SlotText, ""});
  ExprPtr ReturnExpr = makeExpr(CallExpr{
      makeExpr(IdentifierExpr{Intrinsic}), {std::move(SlotExpr)}, {}});
  Out.Statements.push_back(
      makeStmt(ReturnStatement{std::move(ReturnExpr)}));
  return Out;
}

} // namespace notdec::backend::solidity::detail
