#include "BodyBuilderInternal.h"

namespace notdec::backend::solidity::detail {

namespace {

struct EventDataRecovery {
  std::vector<ExprPtr> Args;
  bool Unresolved = false;
};

class EventRenderStateSnapshot {
public:
  EventRenderStateSnapshot()
      : IntrinsicUses(currentContext().IntrinsicUses),
        AllocBases(currentContext().AllocBases),
        NextAllocBase(currentContext().NextAllocBase),
        AllocState(saveAllocLocalState()) {}

  void restore() {
    currentContext().IntrinsicUses = IntrinsicUses;
    currentContext().AllocBases = AllocBases;
    currentContext().NextAllocBase = NextAllocBase;
    restoreAllocLocalState(std::move(AllocState));
  }

private:
  std::set<std::string> IntrinsicUses;
  std::map<const llvm::Value *, unsigned> AllocBases;
  unsigned NextAllocBase = 0;
  AllocLocalStateSnapshot AllocState;
};

bool sameMemorySlotPointer(const llvm::Value *A, const llvm::Value *B) {
  if (A == nullptr || B == nullptr) {
    return false;
  }
  A = A->stripPointerCasts();
  B = B->stripPointerCasts();
  if (A == B) {
    return true;
  }
  std::optional<llvm::APInt> CA = constantIntToPtrValue(A);
  std::optional<llvm::APInt> CB = constantIntToPtrValue(B);
  return CA.has_value() && CB.has_value() && *CA == *CB;
}

bool equivalentMemoryLoads(const llvm::LoadInst *A,
                           const llvm::LoadInst *B) {
  if (A == nullptr || B == nullptr || A->getType() != B->getType() ||
      A->getFunction() != B->getFunction() ||
      A->getParent() != B->getParent()) {
    return false;
  }
  if (!sameMemorySlotPointer(A->getPointerOperand(),
                             B->getPointerOperand())) {
    return false;
  }
  const llvm::Instruction *Earlier =
      A->comesBefore(B) ? static_cast<const llvm::Instruction *>(A)
                        : static_cast<const llvm::Instruction *>(B);
  const llvm::Instruction *Later =
      Earlier == A ? static_cast<const llvm::Instruction *>(B)
                   : static_cast<const llvm::Instruction *>(A);
  for (const llvm::Instruction *Cur = Earlier->getNextNode();
       Cur != nullptr && Cur != Later; Cur = Cur->getNextNode()) {
    if (const auto *Store = llvm::dyn_cast<llvm::StoreInst>(Cur)) {
      if (sameMemorySlotPointer(Store->getPointerOperand(),
                                A->getPointerOperand())) {
        return false;
      }
    }
  }
  return true;
}

bool equivalentLengthBase(const llvm::Value *A, const llvm::Value *B) {
  if (A == B) {
    return true;
  }
  if (const auto *LA = llvm::dyn_cast_or_null<llvm::LoadInst>(A)) {
    if (const auto *LB = llvm::dyn_cast_or_null<llvm::LoadInst>(B)) {
      return equivalentMemoryLoads(LA, LB);
    }
  }
  return false;
}

struct AffineWord {
  const llvm::Value *Base = nullptr;
  bool IsConst = false;
  llvm::APInt Const = llvm::APInt(256, 0);
  std::uint64_t Offset = 0;
  bool Valid = false;
};

std::optional<AffineWord>
extractAffineWord(
    const llvm::Value *V,
    const std::map<const llvm::Value *, const llvm::Value *> &Subst,
    unsigned Depth) {
  if (V == nullptr || Depth > 12) {
    return std::nullopt;
  }
  for (unsigned Guard = 0; Guard < 12; ++Guard) {
    auto It = Subst.find(V);
    if (It == Subst.end() || It->second == V) {
      break;
    }
    V = It->second;
  }
  if (std::optional<llvm::APInt> C = evalConstantWord(V)) {
    AffineWord W;
    W.IsConst = true;
    W.Const = *C;
    W.Offset = 0;
    W.Valid = true;
    return W;
  }
  auto CombineAdd =
      [&](const llvm::APInt &ConstValue,
          const llvm::Value *OtherSide) -> std::optional<AffineWord> {
    if (ConstValue.getActiveBits() > 64) {
      return std::nullopt;
    }
    std::optional<AffineWord> Other =
        extractAffineWord(OtherSide, Subst, Depth + 1);
    if (!Other.has_value() || !Other->Valid) {
      return std::nullopt;
    }
    const std::uint64_t C = ConstValue.getZExtValue();
    if (Other->IsConst) {
      Other->Const += llvm::APInt(Other->Const.getBitWidth(), C);
    } else {
      if (C > ~std::uint64_t{0} - Other->Offset) {
        return std::nullopt;
      }
      Other->Offset += C;
    }
    return Other;
  };
  if (const auto *Bin = llvm::dyn_cast<llvm::BinaryOperator>(V)) {
    if (Bin->getOpcode() == llvm::Instruction::Add) {
      std::optional<llvm::APInt> CL = evalConstantWord(Bin->getOperand(0));
      std::optional<llvm::APInt> CR = evalConstantWord(Bin->getOperand(1));
      if (CL.has_value() && !CR.has_value()) {
        return CombineAdd(*CL, Bin->getOperand(1));
      }
      if (CR.has_value() && !CL.has_value()) {
        return CombineAdd(*CR, Bin->getOperand(0));
      }
      return std::nullopt;
    }
    return std::nullopt;
  }
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(V)) {
    const llvm::Function *Callee = Call->getCalledFunction();
    llvm::StringRef Name =
        Callee == nullptr ? llvm::StringRef() : Callee->getName();
    if (Name == "evm_add" && Call->arg_size() >= 2) {
      std::optional<llvm::APInt> CL =
          evalConstantWord(Call->getArgOperand(0));
      std::optional<llvm::APInt> CR =
          evalConstantWord(Call->getArgOperand(1));
      if (CL.has_value() && !CR.has_value()) {
        return CombineAdd(*CL, Call->getArgOperand(1));
      }
      if (CR.has_value() && !CL.has_value()) {
        return CombineAdd(*CR, Call->getArgOperand(0));
      }
      return std::nullopt;
    }
    if (Callee != nullptr && !Callee->isDeclaration() &&
        Callee->size() == 1 && Callee->getReturnType()->isIntegerTy(256)) {
      const auto *Ret = llvm::dyn_cast<llvm::ReturnInst>(
          Callee->getEntryBlock().getTerminator());
      if (Ret != nullptr && Ret->getReturnValue() != nullptr) {
        std::map<const llvm::Value *, const llvm::Value *> Combined = Subst;
        for (unsigned I = 0;
             I < Call->arg_size() && I < Callee->arg_size(); ++I) {
          Combined[Callee->getArg(I)] = Call->getArgOperand(I);
        }
        return extractAffineWord(Ret->getReturnValue(), Combined,
                                 Depth + 1);
      }
    }
    return std::nullopt;
  }
  AffineWord W;
  W.Base = V;
  W.IsConst = false;
  W.Offset = 0;
  W.Valid = true;
  return W;
}

// Word count of the ABI data payload passed to an evm_log call when the
// length operand is a statically known word multiple.  Mirrors the event
// signature lookup helper so the constant-literal short-circuit only fires
// when the log actually carries the complete literal encoding.
std::optional<unsigned> eventDataWordCount(const llvm::CallBase &Call) {
  if (Call.arg_size() < 3) {
    return std::nullopt;
  }
  const llvm::Value *LengthVal = Call.getArgOperand(2);
  if (std::optional<llvm::APInt> C = constantIntValue(LengthVal)) {
    if (C->ugt(512) || (C->getZExtValue() % 32) != 0) {
      return std::nullopt;
    }
    return static_cast<unsigned>(C->getZExtValue() / 32);
  }
  const auto *Sub = llvm::dyn_cast<llvm::BinaryOperator>(LengthVal);
  if (Sub == nullptr || Sub->getOpcode() != llvm::Instruction::Sub) {
    return std::nullopt;
  }
  const std::map<const llvm::Value *, const llvm::Value *> Empty;
  std::optional<AffineWord> End =
      extractAffineWord(Sub->getOperand(0), Empty, 0);
  std::optional<AffineWord> Start =
      extractAffineWord(Sub->getOperand(1), Empty, 0);
  if (!End.has_value() || !Start.has_value() || !End->Valid ||
      !Start->Valid) {
    return std::nullopt;
  }
  std::uint64_t Diff = 0;
  if (End->IsConst && Start->IsConst) {
    if (End->Const.getBitWidth() != Start->Const.getBitWidth()) {
      return std::nullopt;
    }
    llvm::APInt D = End->Const - Start->Const;
    if (D.getActiveBits() > 64) {
      return std::nullopt;
    }
    Diff = D.getZExtValue();
  } else if (!End->IsConst && !Start->IsConst) {
    if (!equivalentLengthBase(End->Base, Start->Base) ||
        End->Offset < Start->Offset) {
      return std::nullopt;
    }
    Diff = End->Offset - Start->Offset;
  } else {
    return std::nullopt;
  }
  if (Diff > 512 || Diff % 32 != 0) {
    return std::nullopt;
  }
  return static_cast<unsigned>(Diff / 32);
}

std::string allocateEventDecodeLocalName(bool Reserve,
                                         unsigned &PreviewIndex) {
  if (!Reserve) {
    // Preview formatting discards the statement; do not consume the shared
    // function-wide temp counter or permanently reserve its names.
    return "_ev_dec_" + std::to_string(PreviewIndex++);
  }
  static thread_local unsigned FallbackIndex = 0;
  BodyBuilderContext &Context = currentContext();
  while (true) {
    const unsigned Index =
        Context.NextTempIndex != nullptr ? (*Context.NextTempIndex)++
                                         : FallbackIndex++;
    std::string Name = "_ev_dec_" + std::to_string(Index);
    if (Context.ReservedTempNames != nullptr &&
        Context.ReservedTempNames->count(Name) != 0) {
      continue;
    }
    if (nameIsTaken(Name, Context.ParameterTypes, Context.ArgumentNames,
                    Context.StorageSlots)) {
      continue;
    }
    if (Context.ReservedTempNames != nullptr) {
      Context.ReservedTempNames->insert(Name);
    }
    return Name;
  }
}

EventDataRecovery recoverEventDataWords(const llvm::CallBase &Call,
                                        unsigned DataWords,
                                        std::set<const llvm::StoreInst *>
                                            *ConsumedStores) {
  EventDataRecovery Result;
  if (DataWords == 0) {
    return Result;
  }
  const llvm::Value *OffsetVal = Call.getArgOperand(1);
  const llvm::Value *BasePtr = nullptr;
  if (const auto *P2I = llvm::dyn_cast<llvm::PtrToIntInst>(OffsetVal)) {
    BasePtr = P2I->getOperand(0)->stripPointerCasts();
  }
  auto findStoredWord =
      [&](unsigned WordIdx,
          const llvm::StoreInst **OutStore = nullptr) -> std::optional<ExprPtr> {
    const std::uint64_t ByteOff = static_cast<std::uint64_t>(WordIdx) * 32;
    unsigned Steps = 0;
    for (const llvm::Instruction *Prev = Call.getPrevNode();
         Prev != nullptr && Steps < 32; Prev = Prev->getPrevNode(), ++Steps) {
      const auto *Store = llvm::dyn_cast<llvm::StoreInst>(Prev);
      if (Store == nullptr ||
          !Store->getValueOperand()->getType()->isIntegerTy(256)) {
        continue;
      }
      const llvm::Value *Ptr = Store->getPointerOperand()->stripPointerCasts();
      bool Matched = false;
      if (ByteOff == 0) {
        if (BasePtr != nullptr && Ptr == BasePtr) {
          Matched = true;
        } else if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(Ptr);
                   ITP != nullptr && ITP->getOperand(0) == OffsetVal) {
          Matched = true;
        } else if (llvm::isa<llvm::ConstantPointerNull>(Ptr)) {
          if (const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(OffsetVal);
              CI != nullptr && CI->isZero()) {
            Matched = true;
          }
        }
      } else {
        if (const auto *GEP = llvm::dyn_cast<llvm::GetElementPtrInst>(Ptr);
            GEP != nullptr && BasePtr != nullptr &&
            GEP->getPointerOperand()->stripPointerCasts() == BasePtr &&
            GEP->getNumIndices() == 1 &&
            GEP->getSourceElementType()->isIntegerTy(8)) {
          if (const auto *CI =
                  llvm::dyn_cast<llvm::ConstantInt>(GEP->getOperand(1));
              CI != nullptr && CI->getValue() == ByteOff) {
            Matched = true;
          }
        } else if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(Ptr)) {
          if (const auto *Add =
                  llvm::dyn_cast<llvm::BinaryOperator>(ITP->getOperand(0));
              Add != nullptr && Add->getOpcode() == llvm::Instruction::Add) {
            for (unsigned K = 0; K < 2; ++K) {
              if (Add->getOperand(K) == OffsetVal) {
                if (const auto *CI = llvm::dyn_cast<llvm::ConstantInt>(
                        Add->getOperand(1 - K));
                    CI != nullptr && CI->getValue() == ByteOff) {
                  Matched = true;
                }
              }
            }
          }
        }
      }
      if (Matched) {
        EventRenderStateSnapshot Snapshot;
        ExprPtr ValExpr = valueExpr(*Store->getValueOperand());
        if (!containsUnresolvedValue(ValExpr) &&
            !containsBareDynamicValue(ValExpr)) {
          if (OutStore != nullptr) {
            *OutStore = Store;
          }
          return ValExpr;
        }
        Snapshot.restore();
        return std::nullopt;
      }
    }
    return std::nullopt;
  };

  std::vector<std::optional<ExprPtr>> StoredWords(DataWords);
  std::vector<const llvm::StoreInst *> StoredStores(DataWords, nullptr);
  bool NeedMemoryRead = false;
  for (unsigned W = 0; W < DataWords; ++W) {
    StoredWords[W] = findStoredWord(W, &StoredStores[W]);
    if (StoredWords[W].has_value() && ConsumedStores != nullptr &&
        StoredStores[W] != nullptr) {
      ConsumedStores->insert(StoredStores[W]);
    }
    if (!StoredWords[W].has_value()) {
      NeedMemoryRead = true;
    }
  }
  ExprPtr OffsetExpr;
  bool OffsetResolved = false;
  if (NeedMemoryRead) {
    EventRenderStateSnapshot OffsetSnapshot;
    OffsetExpr = wordOperandExpr(valueExpr(*OffsetVal), *OffsetVal);
    OffsetResolved = !containsUnresolvedValue(OffsetExpr) &&
                     !containsBareDynamicValue(OffsetExpr);
    if (!OffsetResolved) {
      OffsetSnapshot.restore();
    }
  }
  for (unsigned W = 0; W < DataWords; ++W) {
    if (StoredWords[W].has_value()) {
      Result.Args.push_back(std::move(*StoredWords[W]));
    } else if (OffsetResolved) {
      recordIntrinsicUse("__evm_mload");
      ExprPtr WordOff =
          W == 0 ? OffsetExpr
                 : makeBinaryExpr(
                       OffsetExpr, "+",
                       makeExpr(LiteralExpr{std::to_string(W * 32), ""}), 11);
      Result.Args.push_back(makeExpr(CallExpr{
          makeExpr(IdentifierExpr{"__evm_mload"}), {std::move(WordOff)}, {}}));
    } else {
      Result.Unresolved = true;
      Result.Args.push_back(makeExpr(LiteralExpr{"0", ""}));
    }
  }
  return Result;
}

ExprPtr toEventWord(ExprPtr E) {
  E = wordCastAddressExpr(std::move(E));
  if (isBoolValuedExpr(E)) {
    E = makeExpr(ConditionalExpr{std::move(E), makeExpr(LiteralExpr{"1", ""}),
                                 makeExpr(LiteralExpr{"0", ""})});
  }
  return E;
}

ExprPtr convertEventArgument(ExprPtr Arg, llvm::StringRef Type) {
  if (Type == "address") {
    Arg = makeAddressExpr(std::move(Arg));
  } else if (Type == "uint256") {
    Arg = toEventWord(std::move(Arg));
  } else if (Type == "bool") {
    if (!isBoolValuedExpr(Arg)) {
      Arg = toEventWord(std::move(Arg));
      Arg = makeBinaryExpr(std::move(Arg), "!=",
                           makeExpr(LiteralExpr{"0", ""}), 3);
    }
  } else if (Type.starts_with("int")) {
    Arg = toEventWord(std::move(Arg));
    Arg = makeExpr(CallExpr{makeExpr(IdentifierExpr{"int256"}),
                            {std::move(Arg)}, {}});
    if (Type != "int256") {
      Arg = makeExpr(CallExpr{makeExpr(IdentifierExpr{Type.str()}),
                              {std::move(Arg)}, {}});
    }
  } else if (Type.starts_with("uint")) {
    Arg = toEventWord(std::move(Arg));
    if (Type != "uint256") {
      Arg = makeExpr(CallExpr{makeExpr(IdentifierExpr{Type.str()}),
                              {std::move(Arg)}, {}});
    }
  } else if (Type.starts_with("bytes") && Type != "bytes32") {
    Arg = toEventWord(std::move(Arg));
    Arg = makeExpr(CallExpr{makeExpr(IdentifierExpr{"bytes32"}),
                            {std::move(Arg)}, {}});
    Arg = makeExpr(CallExpr{makeExpr(IdentifierExpr{Type.str()}),
                            {std::move(Arg)}, {}});
  } else {
    Arg = toEventWord(std::move(Arg));
    Arg = makeExpr(CallExpr{makeExpr(IdentifierExpr{Type.str()}),
                            {std::move(Arg)}, {}});
  }
  return Arg;
}

ExprPtr defaultEventArgumentExpr(llvm::StringRef Type) {
  if (Type == "address") {
    return makeExpr(CallExpr{makeExpr(IdentifierExpr{"address"}),
                             {makeExpr(LiteralExpr{"0", ""})}, {}});
  }
  if (Type == "bool") {
    return makeExpr(LiteralExpr{"false", ""});
  }
  if (Type == "string") {
    return makeExpr(LiteralExpr{"\"\"", ""});
  }
  if (Type == "bytes") {
    return makeExpr(LiteralExpr{"hex\"\"", ""});
  }
  if (Type.ends_with("[]")) {
    return makeExpr(CallExpr{makeExpr(NewExpr{TypeRef{Type.str()}}),
                             {makeExpr(LiteralExpr{"0", ""})}, {}});
  }
  if (isFixedScalarAbiType(Type)) {
    return makeExpr(CallExpr{makeExpr(IdentifierExpr{Type.str()}),
                             {makeExpr(LiteralExpr{"0", ""})}, {}});
  }
  return makeExpr(LiteralExpr{"0", ""});
}

ExprPtr makeEvmMsliceExpr(ExprPtr Offset, ExprPtr Length) {
  recordIntrinsicUse("__evm_mslice");
  return makeExpr(CallExpr{makeExpr(IdentifierExpr{"__evm_mslice"}),
                           {std::move(Offset), std::move(Length)}, {}});
}

ExprPtr makeAbiDecodeCall(ExprPtr Slice,
                          const std::vector<std::string> &Types) {
  std::vector<ExprPtr> TupleElements;
  TupleElements.reserve(Types.size());
  for (const std::string &Type : Types) {
    TupleElements.push_back(makeExpr(TypeNameExpr{TypeRef{Type}}));
  }
  std::vector<ExprPtr> Args;
  Args.push_back(std::move(Slice));
  Args.push_back(makeExpr(TupleExpr{std::move(TupleElements)}));
  return makeExpr(CallExpr{
      makeExpr(MemberAccessExpr{makeExpr(IdentifierExpr{"abi"}), "decode"}),
      std::move(Args), {}});
}

} // namespace

bool resolveEventDataRange(const llvm::Instruction &I, ExprPtr &OffsetExpr,
                           ExprPtr &LengthExpr, bool PreserveState) {
  const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
  if (Call == nullptr || Call->arg_size() < 3 ||
      Call->getCalledFunction() == nullptr ||
      !Call->getCalledFunction()->getName().starts_with("evm_log") ||
      Call->getCalledFunction()->getName().size() != 8) {
    return false;
  }
  EventRenderStateSnapshot Snapshot;
  const llvm::Value *OffsetVal = Call->getArgOperand(1);
  const llvm::Value *LengthVal = Call->getArgOperand(2);
  bool Ok = false;
  OffsetExpr = wordOperandExpr(valueExpr(*OffsetVal), *OffsetVal);
  if (!containsUnresolvedValue(OffsetExpr) &&
      !containsBareDynamicValue(OffsetExpr)) {
    LengthExpr = wordOperandExpr(valueExpr(*LengthVal), *LengthVal);
    Ok = !containsUnresolvedValue(LengthExpr) &&
         !containsBareDynamicValue(LengthExpr);
  }
  if (!Ok || !PreserveState) {
    Snapshot.restore();
  }
  return Ok;
}

bool isPrintableUtf8EventString(llvm::StringRef Text) {
  std::size_t I = 0;
  while (I < Text.size()) {
    const unsigned char C = static_cast<unsigned char>(Text[I]);
    if (C < 0x80) {
      if (!((C >= 0x20 && C <= 0x7e) || C == '\t' || C == '\n' ||
            C == '\r')) {
        return false;
      }
      ++I;
      continue;
    }
    auto ByteAt = [&](std::size_t J) -> unsigned char {
      return J < Text.size() ? static_cast<unsigned char>(Text[J]) : 0;
    };
    if ((C & 0xE0) == 0xC0) {
      if (I + 1 >= Text.size()) {
        return false;
      }
      const unsigned char C1 = ByteAt(I + 1);
      if ((C1 & 0xC0) != 0x80) {
        return false;
      }
      const unsigned CP = ((C & 0x1F) << 6) | (C1 & 0x3F);
      if (CP < 0xA0) {
        return false;
      }
      I += 2;
      continue;
    }
    if ((C & 0xF0) == 0xE0) {
      if (I + 2 >= Text.size()) {
        return false;
      }
      const unsigned char C1 = ByteAt(I + 1);
      const unsigned char C2 = ByteAt(I + 2);
      if ((C1 & 0xC0) != 0x80 || (C2 & 0xC0) != 0x80) {
        return false;
      }
      const unsigned CP =
          ((C & 0x0F) << 12) | ((C1 & 0x3F) << 6) | (C2 & 0x3F);
      if (CP < 0x800 || (CP >= 0xD800 && CP <= 0xDFFF)) {
        return false;
      }
      I += 3;
      continue;
    }
    if ((C & 0xF8) == 0xF0) {
      if (I + 3 >= Text.size()) {
        return false;
      }
      const unsigned char C1 = ByteAt(I + 1);
      const unsigned char C2 = ByteAt(I + 2);
      const unsigned char C3 = ByteAt(I + 3);
      if ((C1 & 0xC0) != 0x80 || (C2 & 0xC0) != 0x80 ||
          (C3 & 0xC0) != 0x80) {
        return false;
      }
      const unsigned CP = ((C & 0x07) << 18) | ((C1 & 0x3F) << 12) |
                          ((C2 & 0x3F) << 6) | (C3 & 0x3F);
      if (CP < 0x10000 || CP > 0x10FFFF) {
        return false;
      }
      I += 4;
      continue;
    }
    return false;
  }
  return true;
}

std::optional<std::string> decodeConstSingleDynamicEventLiteral(
    const llvm::Instruction &I,
    std::optional<unsigned> ExpectedDataWords,
    std::vector<const llvm::StoreInst *> *UsedStores) {
  const auto *Call = llvm::dyn_cast<llvm::CallBase>(&I);
  if (Call == nullptr || Call->arg_size() < 3 ||
      Call->getCalledFunction() == nullptr ||
      !Call->getCalledFunction()->getName().starts_with("evm_log") ||
      Call->getCalledFunction()->getName().size() != 8) {
    return std::nullopt;
  }
  const llvm::Value *OffsetVal = Call->getArgOperand(1);

  auto IsZeroCodegenMarker = [](const llvm::Instruction &Inst) -> bool {
    if (Inst.isDebugOrPseudoInst() || Inst.isLifetimeStartOrEnd()) {
      return true;
    }
    const auto *CB = llvm::dyn_cast<llvm::CallBase>(&Inst);
    if (CB == nullptr) {
      return false;
    }
    const llvm::Function *Callee = CB->getCalledFunction();
    if (Callee == nullptr || !Callee->isDeclaration()) {
      return false;
    }
    llvm::StringRef Name = Callee->getName();
    if (Name.starts_with("notdec_solidity_")) {
      return true;
    }
    return Name.starts_with("llvm.dbg.") ||
           Name.starts_with("llvm.lifetime.");
  };

  auto PtrFromInt = [](const llvm::Value *V) -> const llvm::Value * {
    if (const auto *PTI = llvm::dyn_cast_or_null<llvm::PtrToIntInst>(V)) {
      return PTI->getOperand(0)->stripPointerCasts();
    }
    if (const auto *CE = llvm::dyn_cast_or_null<llvm::ConstantExpr>(V);
        CE != nullptr && CE->getOpcode() == llvm::Instruction::PtrToInt &&
        CE->getNumOperands() == 1) {
      return CE->getOperand(0)->stripPointerCasts();
    }
    return nullptr;
  };
  struct DecodeBase {
    const llvm::Value *BaseInt = nullptr;
    const llvm::Value *BasePtr = nullptr;
  };
  std::vector<DecodeBase> Bases;
  auto AddBase = [&](const llvm::Value *Int) {
    if (Int == nullptr) {
      return;
    }
    Bases.push_back(DecodeBase{Int, PtrFromInt(Int)});
  };
  AddBase(OffsetVal);
  auto SameMemorySlot = [](const llvm::Value *A,
                           const llvm::Value *B) -> bool {
    if (A == nullptr || B == nullptr) {
      return false;
    }
    A = A->stripPointerCasts();
    B = B->stripPointerCasts();
    if (A == B) {
      return true;
    }
    std::optional<llvm::APInt> CA = constantIntToPtrValue(A);
    std::optional<llvm::APInt> CB = constantIntToPtrValue(B);
    return CA.has_value() && CB.has_value() && *CA == *CB;
  };
  if (const auto *OffsetLoad =
          llvm::dyn_cast<llvm::LoadInst>(OffsetVal)) {
    unsigned Steps = 0;
    for (const llvm::Instruction *Prev = I.getPrevNode();
         Prev != nullptr && Steps < 128;
         Prev = Prev->getPrevNode(), ++Steps) {
      if (llvm::isa<llvm::StoreInst>(Prev)) {
        break;
      }
      if (const auto *PrevCall = llvm::dyn_cast<llvm::CallBase>(Prev);
          PrevCall != nullptr && !IsZeroCodegenMarker(*PrevCall) &&
          Prev->mayWriteToMemory()) {
        break;
      }
      const auto *PrevLoad = llvm::dyn_cast<llvm::LoadInst>(Prev);
      if (PrevLoad != nullptr && PrevLoad != OffsetLoad &&
          PrevLoad->getType() == OffsetLoad->getType() &&
          SameMemorySlot(PrevLoad->getPointerOperand(),
                         OffsetLoad->getPointerOperand())) {
        AddBase(PrevLoad);
      }
    }
  }

  auto MatchOffset = [&](const llvm::Value *Ptr, const DecodeBase &B,
                         std::uint64_t ByteOff) -> bool {
    if (Ptr == nullptr) {
      return false;
    }
    Ptr = Ptr->stripPointerCasts();
    if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(Ptr)) {
      const llvm::Value *Addr = ITP->getOperand(0);
      if (ByteOff == 0 && B.BaseInt != nullptr && Addr == B.BaseInt) {
        return true;
      }
      if (B.BaseInt != nullptr) {
        if (const auto *Add =
                llvm::dyn_cast<llvm::BinaryOperator>(Addr);
            Add != nullptr &&
            Add->getOpcode() == llvm::Instruction::Add) {
          for (unsigned K = 0; K < 2; ++K) {
            if (Add->getOperand(K) != B.BaseInt) {
              continue;
            }
            std::optional<llvm::APInt> C =
                constantIntValue(Add->getOperand(1 - K));
            if (C.has_value() && C->getActiveBits() <= 64 &&
                C->getZExtValue() == ByteOff) {
              return true;
            }
          }
        }
      }
    }
    std::optional<llvm::APInt> PtrConst = constantIntToPtrValue(Ptr);
    std::optional<llvm::APInt> BaseConst = constantIntValue(B.BaseInt);
    if (PtrConst.has_value() && BaseConst.has_value() &&
        BaseConst->getActiveBits() <= 64) {
      const std::uint64_t Base = BaseConst->getZExtValue();
      if (ByteOff <= ~std::uint64_t{0} - Base) {
        const llvm::APInt Expected(BaseConst->getBitWidth(),
                                   Base + ByteOff);
        if (*PtrConst == Expected) {
          return true;
        }
      }
    }
    if (ByteOff == 0 && B.BasePtr != nullptr && Ptr == B.BasePtr) {
      return true;
    }
    if (const auto *GEP =
            llvm::dyn_cast<llvm::GetElementPtrInst>(Ptr);
        GEP != nullptr && B.BasePtr != nullptr &&
        GEP->getPointerOperand()->stripPointerCasts() == B.BasePtr &&
        GEP->getNumIndices() == 1 &&
        GEP->getSourceElementType()->isIntegerTy(8)) {
      if (const auto *CI =
              llvm::dyn_cast<llvm::ConstantInt>(GEP->getOperand(1));
          CI != nullptr && CI->getValue() == ByteOff) {
        return true;
      }
    }
    return false;
  };

  auto MatchKnownOffset =
      [&](const llvm::Value *Ptr,
          const DecodeBase &B) -> std::optional<std::uint64_t> {
    if (Ptr == nullptr) {
      return std::nullopt;
    }
    Ptr = Ptr->stripPointerCasts();
    if (const auto *ITP = llvm::dyn_cast<llvm::IntToPtrInst>(Ptr)) {
      const llvm::Value *Addr = ITP->getOperand(0);
      if (B.BaseInt != nullptr) {
        if (Addr == B.BaseInt) {
          return std::uint64_t{0};
        }
        if (const auto *Add = llvm::dyn_cast<llvm::BinaryOperator>(Addr);
            Add != nullptr &&
            Add->getOpcode() == llvm::Instruction::Add) {
          for (unsigned K = 0; K < 2; ++K) {
            if (Add->getOperand(K) != B.BaseInt) {
              continue;
            }
            std::optional<llvm::APInt> C =
                constantIntValue(Add->getOperand(1 - K));
            if (C.has_value() && C->getActiveBits() <= 64) {
              return C->getZExtValue();
            }
          }
        }
      }
    }
    std::optional<llvm::APInt> PtrConst = constantIntToPtrValue(Ptr);
    std::optional<llvm::APInt> BaseConst = constantIntValue(B.BaseInt);
    if (PtrConst.has_value() && BaseConst.has_value() &&
        BaseConst->getActiveBits() <= 64 &&
        PtrConst->getActiveBits() <= 64 &&
        PtrConst->getBitWidth() == BaseConst->getBitWidth()) {
      const std::uint64_t Base = BaseConst->getZExtValue();
      const std::uint64_t Address = PtrConst->getZExtValue();
      if (Address >= Base) {
        return Address - Base;
      }
    }
    if (B.BasePtr != nullptr && Ptr == B.BasePtr) {
      return std::uint64_t{0};
    }
    if (const auto *GEP = llvm::dyn_cast<llvm::GetElementPtrInst>(Ptr);
        GEP != nullptr && B.BasePtr != nullptr &&
        GEP->getPointerOperand()->stripPointerCasts() == B.BasePtr &&
        GEP->getNumIndices() == 1 &&
        GEP->getSourceElementType()->isIntegerTy(8)) {
      if (const auto *CI =
              llvm::dyn_cast<llvm::ConstantInt>(GEP->getOperand(1))) {
        return CI->getValue().getZExtValue();
      }
    }
    return std::nullopt;
  };

  auto FindStoredWord =
      [&](std::uint64_t ByteOff,
          const llvm::StoreInst **OutStore) -> std::optional<llvm::APInt> {
    unsigned Steps = 0;
    for (const llvm::Instruction *Prev = I.getPrevNode();
         Prev != nullptr && Steps < 128;
         Prev = Prev->getPrevNode(), ++Steps) {
      if (const auto *Store = llvm::dyn_cast<llvm::StoreInst>(Prev)) {
        bool Matched = false;
        for (const DecodeBase &B : Bases) {
          if (MatchOffset(Store->getPointerOperand(), B, ByteOff)) {
            Matched = true;
            break;
          }
        }
        if (Matched) {
          if (!Store->getValueOperand()->getType()->isIntegerTy(256)) {
            return std::nullopt;
          }
          if (OutStore != nullptr) {
            *OutStore = Store;
          }
          std::optional<llvm::APInt> Word =
              evalConstantWord(Store->getValueOperand());
          if (!Word.has_value()) {
            return std::nullopt;
          }
          return Word->zextOrTrunc(256);
        }
        bool OtherAlignedOffset = false;
        for (const DecodeBase &B : Bases) {
          std::optional<std::uint64_t> Off =
              MatchKnownOffset(Store->getPointerOperand(), B);
          if (Off.has_value() && *Off != ByteOff && *Off % 32 == 0) {
            OtherAlignedOffset = true;
            break;
          }
        }
        if (OtherAlignedOffset) {
          continue;
        }
        return std::nullopt;
      }
      if (const auto *PrevCall = llvm::dyn_cast<llvm::CallBase>(Prev);
          PrevCall != nullptr && !IsZeroCodegenMarker(*PrevCall) &&
          Prev->mayWriteToMemory()) {
        return std::nullopt;
      }
      continue;
    }
    return std::nullopt;
  };

  const llvm::StoreInst *Store0 = nullptr;
  std::optional<llvm::APInt> Word0 = FindStoredWord(0, &Store0);
  if (!Word0.has_value() || Store0 == nullptr ||
      Word0->getActiveBits() > 64 || Word0->getZExtValue() != 32) {
    return std::nullopt;
  }
  const llvm::StoreInst *StoreLen = nullptr;
  std::optional<llvm::APInt> LenWord = FindStoredWord(32, &StoreLen);
  if (!LenWord.has_value() || StoreLen == nullptr ||
      LenWord->getActiveBits() > 64) {
    return std::nullopt;
  }
  const std::uint64_t Len = LenWord->getZExtValue();
  if (Len > 512) {
    return std::nullopt;
  }
  const unsigned PayloadWords =
      static_cast<unsigned>((Len + 31) / 32);
  const unsigned TotalWords = 2 + PayloadWords;
  if (ExpectedDataWords.has_value() &&
      *ExpectedDataWords != TotalWords) {
    return std::nullopt;
  }
  std::vector<llvm::APInt> Words;
  std::vector<const llvm::StoreInst *> Used;
  Used.push_back(Store0);
  Used.push_back(StoreLen);
  for (unsigned W = 0; W < PayloadWords; ++W) {
    const llvm::StoreInst *Store = nullptr;
    std::optional<llvm::APInt> Word = FindStoredWord(
        64 + static_cast<std::uint64_t>(W) * 32, &Store);
    if (!Word.has_value() || Store == nullptr) {
      return std::nullopt;
    }
    Used.push_back(Store);
    Words.push_back(*Word);
  }
  if (Len % 32 != 0) {
    const unsigned PadBits =
        static_cast<unsigned>(32 - (Len % 32)) * 8;
    const llvm::APInt PadMask =
        llvm::APInt::getLowBitsSet(256, PadBits);
    if ((Words.back() & PadMask) != 0) {
      return std::nullopt;
    }
  }
  std::string Text;
  Text.reserve(static_cast<std::size_t>(Len));
  for (std::uint64_t Pos = 0; Pos < Len; ++Pos) {
    const unsigned W = static_cast<unsigned>(Pos / 32);
    const unsigned ByteInWord = static_cast<unsigned>(Pos % 32);
    const unsigned char C = static_cast<unsigned char>(
        Words[W].extractBits(8, (31 - ByteInWord) * 8).getZExtValue());
    Text.push_back(static_cast<char>(C));
  }
  if (UsedStores != nullptr) {
    *UsedStores = std::move(Used);
  }
  return Text;
}

Statement formatEventStatement(
    const llvm::Instruction &I, llvm::StringRef Kind,
    std::set<const llvm::StoreInst *> *ConsumedStores) {
  if (std::optional<KnownEventSpec> Known = lookupKnownEvent(I)) {
    const auto *Call = llvm::cast<llvm::CallBase>(&I);
    std::vector<ExprPtr> TopicArgs = getEventTopicArguments(I);
    std::vector<const KnownEventParam *> IndexedParams;
    std::vector<const KnownEventParam *> DataParams;
    bool HasDynamicData = false;
    for (const KnownEventParam &Param : Known->Params) {
      if (Param.Indexed) {
        IndexedParams.push_back(&Param);
      } else {
        DataParams.push_back(&Param);
        if (isDynamicAbiType(Param.Type)) {
          HasDynamicData = true;
        }
      }
    }
    if (HasDynamicData && TopicArgs.size() >= IndexedParams.size()) {
      auto buildIndexedArg = [&](std::size_t &TopicIdx,
                                 const KnownEventParam &Param) {
        return convertEventArgument(std::move(TopicArgs[TopicIdx++]),
                                    Param.Type);
      };
      // Prefer the readable constant literal when the sole dynamic
      // non-indexed parameter is a string/bytes payload we can prove constant.
      if (DataParams.size() == 1 &&
          (DataParams[0]->Type == "string" ||
           DataParams[0]->Type == "bytes")) {
        std::vector<const llvm::StoreInst *> UsedStores;
        std::optional<std::string> Payload =
            decodeConstSingleDynamicEventLiteral(I, eventDataWordCount(*Call),
                                                 &UsedStores);
        if (Payload.has_value() &&
            (DataParams[0]->Type == "bytes" ||
             isPrintableUtf8EventString(*Payload))) {
          if (ConsumedStores != nullptr) {
            ConsumedStores->insert(UsedStores.begin(), UsedStores.end());
          }
          std::vector<ExprPtr> Args;
          Args.reserve(Known->Params.size());
          std::size_t TopicIdx = 0;
          for (const KnownEventParam &Param : Known->Params) {
            if (Param.Indexed) {
              Args.push_back(buildIndexedArg(TopicIdx, Param));
            } else if (Param.Type == "string") {
              Args.push_back(makeExpr(
                  LiteralExpr{solidityStringLiteral(*Payload), ""}));
            } else {
              std::string Hex = "hex\"";
              static constexpr char Digits[] = "0123456789abcdef";
              for (char RawC : *Payload) {
                const unsigned char C = static_cast<unsigned char>(RawC);
                Hex.push_back(Digits[(C >> 4) & 0xf]);
                Hex.push_back(Digits[C & 0xf]);
              }
              Hex.push_back('"');
              Args.push_back(makeExpr(LiteralExpr{std::move(Hex), ""}));
            }
          }
          return makeStmt(EmitStatement{
              makeExpr(IdentifierExpr{Known->Name}), std::move(Args), ""});
        }
      }
      // Runtime ABI decode through the overflow/alias-safe memory slice
      // helper.
      ExprPtr OffsetExpr;
      ExprPtr LengthExpr;
      if (resolveEventDataRange(I, OffsetExpr, LengthExpr,
                                /*PreserveState=*/true)) {
        std::vector<std::string> DataTypes;
        DataTypes.reserve(DataParams.size());
        for (const KnownEventParam *Param : DataParams) {
          DataTypes.push_back(Param->Type);
        }
        ExprPtr Slice =
            makeEvmMsliceExpr(std::move(OffsetExpr), std::move(LengthExpr));
        if (DataParams.size() == 1) {
          ExprPtr Decoded = makeAbiDecodeCall(std::move(Slice), DataTypes);
          std::vector<ExprPtr> Args;
          Args.reserve(Known->Params.size());
          std::size_t TopicIdx = 0;
          for (const KnownEventParam &Param : Known->Params) {
            if (Param.Indexed) {
              Args.push_back(buildIndexedArg(TopicIdx, Param));
            } else {
              Args.push_back(std::move(Decoded));
            }
          }
          return makeStmt(EmitStatement{
              makeExpr(IdentifierExpr{Known->Name}), std::move(Args), ""});
        }
        // Multiple non-indexed parameters: keep the decoded locals inside a
        // block so they never widen the function scope or collide across
        // repeated emit sites.  Declare each local separately and assign the
        // tuple afterwards: BodyRender may split a tuple declaration whose
        // initializer carries unchecked-role arithmetic into an invalid
        // type-only tuple declaration.
        Block Body;
        // Reserve collision-free decode locals in the final rendering pass;
        // the preview call (with ConsumedStores) discards its statement.
        const bool ReserveDecodeNames = (ConsumedStores == nullptr);
        unsigned PreviewDecodeIndex = 0;
        std::vector<std::string> DecodeNames;
        DecodeNames.reserve(DataParams.size());
        for (std::size_t P = 0; P < DataParams.size(); ++P) {
          const std::string &Type = DataParams[P]->Type;
          DecodeNames.push_back(allocateEventDecodeLocalName(
              ReserveDecodeNames, PreviewDecodeIndex));
          Body.Statements.push_back(makeStmt(VariableDeclarationStatement{
              std::vector<std::optional<VariableDeclaration>>{
                  VariableDeclaration{
                      TypeRef{Type},
                      eventTypeNeedsMemoryLocation(Type) ? "memory" : "",
                      DecodeNames.back()}},
              nullptr}));
        }
        std::vector<ExprPtr> Targets;
        Targets.reserve(DataParams.size());
        for (const std::string &Name : DecodeNames) {
          Targets.push_back(makeExpr(IdentifierExpr{Name}));
        }
        Body.Statements.push_back(makeStmt(ExpressionStatement{makeExpr(
            AssignmentExpr{makeExpr(TupleExpr{std::move(Targets)}), "=",
                           makeAbiDecodeCall(std::move(Slice), DataTypes)})}));
        std::vector<ExprPtr> EmitArgs;
        EmitArgs.reserve(Known->Params.size());
        std::size_t TopicIdx = 0;
        std::size_t DataIdx = 0;
        for (const KnownEventParam &Param : Known->Params) {
          if (Param.Indexed) {
            EmitArgs.push_back(buildIndexedArg(TopicIdx, Param));
          } else {
            EmitArgs.push_back(
                makeExpr(IdentifierExpr{DecodeNames[DataIdx++]}));
          }
        }
        Statement EmitStmt = makeStmt(EmitStatement{
            makeExpr(IdentifierExpr{Known->Name}), std::move(EmitArgs), ""});
        Body.Statements.push_back(std::move(EmitStmt));
        return makeStmt(BlockStatement{makeBlock(std::move(Body))});
      }
      // Offset/len are unresolved in this body: keep the declaration and
      // emit site consistent with compilable typed defaults.
      std::vector<ExprPtr> Args;
      Args.reserve(Known->Params.size());
      std::size_t TopicIdx = 0;
      for (const KnownEventParam &Param : Known->Params) {
        if (Param.Indexed) {
          Args.push_back(buildIndexedArg(TopicIdx, Param));
        } else {
          Args.push_back(defaultEventArgumentExpr(Param.Type));
        }
      }
      return makeStmt(EmitStatement{
          makeExpr(IdentifierExpr{Known->Name}), std::move(Args),
          "TODO: recover event data"});
    }
    EventDataRecovery Data;
    if (Known->DataWords > 0) {
      Data = recoverEventDataWords(*Call, Known->DataWords, ConsumedStores);
    }
    std::vector<ExprPtr> Args;
    Args.reserve(Known->Params.size());
    std::size_t TopicIdx = 0;
    std::size_t DataIdx = 0;
    for (const KnownEventParam &Param : Known->Params) {
      ExprPtr Arg;
      if (Param.Indexed) {
        Arg = TopicIdx < TopicArgs.size()
                  ? std::move(TopicArgs[TopicIdx++])
                  : makeExpr(UnresolvedValueExpr{"event topic"});
      } else {
        Arg = DataIdx < Data.Args.size()
                  ? std::move(Data.Args[DataIdx++])
                  : makeExpr(LiteralExpr{"0", ""});
      }
      Args.push_back(convertEventArgument(std::move(Arg), Param.Type));
    }
    return makeStmt(EmitStatement{
        makeExpr(IdentifierExpr{std::string(Known->Name)}), std::move(Args),
        Data.Unresolved ? "TODO: recover event signature" : ""});
  }

  std::string Name =
      getEventName(I, Kind).value_or(sanitizeIdentifier(("Event_" + Kind).str()));
  const auto *Call = llvm::cast<llvm::CallBase>(&I);
  std::vector<ExprPtr> Args = getEventTopicArguments(I);
  std::vector<std::string> Types;
  bool HasTypes = false;
  if (currentContext().EventParamTypes != nullptr) {
    auto It = currentContext().EventParamTypes->find(Name);
    if (It != currentContext().EventParamTypes->end()) {
      Types = It->second;
      HasTypes = true;
    }
  }
  if (HasTypes) {
    const std::size_t TopicCount = Args.size();
    if (Types.size() > TopicCount) {
      EventDataRecovery Data = recoverEventDataWords(
          *Call, static_cast<unsigned>(Types.size() - TopicCount),
          ConsumedStores);
      for (ExprPtr &DataArg : Data.Args) {
        Args.push_back(std::move(DataArg));
      }
    } else if (Args.size() > Types.size()) {
      Args.resize(Types.size());
    }
    while (Args.size() < Types.size()) {
      Args.push_back(makeExpr(LiteralExpr{"0", ""}));
    }
  }
  for (std::size_t ArgIdx = 0; ArgIdx < Args.size(); ++ArgIdx) {
    const llvm::StringRef Type =
        (HasTypes && ArgIdx < Types.size())
            ? llvm::StringRef(Types[ArgIdx])
            : llvm::StringRef("uint256");
    Args[ArgIdx] = convertEventArgument(std::move(Args[ArgIdx]), Type);
  }
  return makeStmt(EmitStatement{makeExpr(IdentifierExpr{std::move(Name)}),
                                std::move(Args),
                                "TODO: recover event signature"});
}


std::string sanitizeIdentifier(llvm::StringRef Name) {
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

} // namespace notdec::backend::solidity::detail
