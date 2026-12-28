#include "BodyBuilderInternal.h"

namespace notdec::backend::solidity::detail {



const StorageSlotInfo *storageSlotInfoForValue(const llvm::Value &V) {
  if (currentContext().StorageSlots == nullptr) {
    return nullptr;
  }
  const auto *Slot = llvm::dyn_cast<llvm::ConstantInt>(&V);
  if (Slot == nullptr || Slot->getValue().getActiveBits() > 64) {
    return nullptr;
  }
  auto It = currentContext().StorageSlots->find(Slot->getZExtValue());
  return It == currentContext().StorageSlots->end() ? nullptr : &It->second;
}


const StorageSlotInfo *storageSlotInfoForRef(const llvm::Value &V) {
  if (const StorageSlotInfo *Info = storageSlotInfoForValue(V)) {
    return Info;
  }
  const auto *Call = llvm::dyn_cast<llvm::CallBase>(&V);
  const llvm::Function *Callee =
      Call == nullptr ? nullptr : Call->getCalledFunction();
  if (Callee != nullptr && Callee->getName() == "evm.storage.slot" &&
      Call->arg_size() >= 1) {
    return storageSlotInfoForValue(*Call->getArgOperand(0));
  }
  return nullptr;
}


std::shared_ptr<StorageTypeShape> storageShapeForRef(const llvm::Value &V) {
  if (currentContext().StorageSlots == nullptr) {
    return nullptr;
  }
  const auto *Call = llvm::dyn_cast<llvm::CallBase>(&V);
  const llvm::Function *Callee =
      Call == nullptr ? nullptr : Call->getCalledFunction();
  if (Callee == nullptr) {
    return nullptr;
  }
  llvm::StringRef Name = Callee->getName();
  if ((Name == "evm.storage.slot" || Name == "evm_sload") &&
      Call->arg_size() >= 1) {
    if (const StorageSlotInfo *Info =
            storageSlotInfoForValue(*Call->getArgOperand(0))) {
      return Info->Shape;
    }
    return nullptr;
  }
  if (Name == "evm.storage.map.value" && Call->arg_size() >= 2) {
    std::shared_ptr<StorageTypeShape> Base =
        storageShapeForRef(*Call->getArgOperand(0));
    if (Base != nullptr && Base->isMapping()) {
      return Base->ValueShape;
    }
    return nullptr;
  }
  if ((Name == "evm.storage.dynamic_array.elem" ||
       Name == "evm.storage.static_array.elem") &&
      Call->arg_size() >= 2) {
    std::shared_ptr<StorageTypeShape> Base =
        storageShapeForRef(*Call->getArgOperand(0));
    if (Base != nullptr && Base->isArray()) {
      return Base->ValueShape;
    }
    return nullptr;
  }
  return nullptr;
}


StorageContainerShape storageContainerShapeForRef(const llvm::Value &V) {
  StorageContainerShape Shape;
  std::shared_ptr<StorageTypeShape> StorageShape = storageShapeForRef(V);
  if (StorageShape != nullptr) {
    Shape.IsMapping = StorageShape->isMapping();
    Shape.IsArray = StorageShape->isArray();
  }
  return Shape;
}


// A recovered expression that is exactly a container-typed state variable
// (mapping/array) cannot be used as a word.  The unknown-shape fallbacks below
// keep the base expression readable, so they have to reject that case.
namespace {

// Resolve the recovered storage shape of a rendered state-variable expression.
// This keeps the "container cannot be used as a word" guard effective for
// intermediate accesses such as `slot_1[k1]` whose value shape is still a
// mapping or array, not only for a bare state-variable identifier.
const StorageTypeShape *storageShapeForExprImpl(const ExprPtr &Expr,
                                                unsigned Depth) {
  if (Expr == nullptr || Depth > 16 ||
      currentContext().StorageSlots == nullptr) {
    return nullptr;
  }
  if (const auto *Identifier = std::get_if<IdentifierExpr>(&Expr->Node)) {
    for (const auto &Entry : *currentContext().StorageSlots) {
      if (Entry.second.Name == Identifier->Name) {
        return Entry.second.Shape.get();
      }
    }
    return nullptr;
  }
  if (const auto *Index = std::get_if<IndexAccessExpr>(&Expr->Node)) {
    const StorageTypeShape *Base =
        storageShapeForExprImpl(Index->Base, Depth + 1);
    if (Base == nullptr) {
      return nullptr;
    }
    if (Base->isMapping() || Base->isArray()) {
      return Base->ValueShape.get();
    }
    return nullptr;
  }
  return nullptr;
}

} // namespace


bool rendersAsContainerStateVariable(const ExprPtr &Expr) {
  const StorageTypeShape *Shape = storageShapeForExprImpl(Expr, 0);
  if (Shape != nullptr) {
    return Shape->isMapping() || Shape->isArray();
  }
  // Compatibility fallback for a slot description created without Shape.
  const auto *Identifier = std::get_if<IdentifierExpr>(&Expr->Node);
  if (Identifier == nullptr || currentContext().StorageSlots == nullptr) {
    return false;
  }
  for (const auto &Entry : *currentContext().StorageSlots) {
    if (Entry.second.Name == Identifier->Name) {
      return Entry.second.IsMapping || Entry.second.IsArray;
    }
  }
  return false;
}

namespace {

std::optional<std::uint64_t>
storageSlotNumberForValue(const llvm::Value &V) {
  const auto *Slot = llvm::dyn_cast<llvm::ConstantInt>(&V);
  if (Slot == nullptr || Slot->getValue().getActiveBits() > 64) {
    return std::nullopt;
  }
  return Slot->getZExtValue();
}

std::optional<std::uint64_t>
storageSlotNumberForRef(const llvm::Value &V) {
  if (std::optional<std::uint64_t> N = storageSlotNumberForValue(V)) {
    return N;
  }
  const auto *Call = llvm::dyn_cast<llvm::CallBase>(&V);
  if (Call != nullptr && Call->getCalledFunction() != nullptr &&
      Call->getCalledFunction()->getName() == "evm.storage.slot" &&
      Call->arg_size() >= 1) {
    return storageSlotNumberForValue(*Call->getArgOperand(0));
  }
  return std::nullopt;
}

ExprPtr makeTypedStorageReadExpr(const std::string &Name,
                                 const std::string &Type) {
  if (Type == "address") {
    return makeExpr(CallExpr{
        makeExpr(IdentifierExpr{"uint256"}),
        {makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint160"}),
                           {makeExpr(IdentifierExpr{Name})}, {}})},
        {}});
  }
  if (Type == "bool") {
    return makeExpr(IdentifierExpr{Name});
  }
  return makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint256"}),
                           {makeExpr(IdentifierExpr{Name})}, {}});
}

ExprPtr castValueToWordExpr(ExprPtr Expr) {
  if (isBoolValuedExpr(Expr)) {
    return makeExpr(ConditionalExpr{std::move(Expr),
                                    makeExpr(LiteralExpr{"1", ""}),
                                    makeExpr(LiteralExpr{"0", ""})});
  }
  return wordCastAddressExpr(std::move(Expr));
}

ExprPtr toAddressStoreExpr(ExprPtr Expr) {
  if (isAddressValuedExpr(Expr)) {
    if (isAddressPayableValuedExpr(Expr)) {
      return makeExpr(CallExpr{makeExpr(IdentifierExpr{"address"}),
                               {std::move(Expr)}, {}});
    }
    return Expr;
  }
  Expr = castValueToWordExpr(std::move(Expr));
  return makeExpr(CallExpr{
      makeExpr(IdentifierExpr{"address"}),
      {makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint160"}),
                         {std::move(Expr)}, {}})},
      {}});
}

ExprPtr toBoolStoreExpr(ExprPtr Expr, const llvm::Value *Operand) {
  if (Operand != nullptr) {
    if (std::optional<llvm::APInt> C = constantIntValue(Operand)) {
      if (C->isZero()) {
        return makeExpr(LiteralExpr{"false", ""});
      }
      if (C->isOne()) {
        return makeExpr(LiteralExpr{"true", ""});
      }
    }
  }
  if (isBoolValuedExpr(Expr)) {
    return Expr;
  }
  Expr = castValueToWordExpr(std::move(Expr));
  return makeBinaryExpr(std::move(Expr), "!=",
                        makeExpr(LiteralExpr{"0", ""}), 3);
}

ExprPtr toUnsignedStoreExpr(ExprPtr Expr, llvm::StringRef Type) {
  Expr = castValueToWordExpr(std::move(Expr));
  return makeExpr(CallExpr{makeExpr(IdentifierExpr{Type.str()}),
                           {std::move(Expr)}, {}});
}

bool getBitwiseOperandsStorage(const llvm::Value *V,
                               llvm::Instruction::BinaryOps Op,
                               llvm::StringRef EvmName,
                               const llvm::Value *&A,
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
  if (Call == nullptr || Call->getCalledFunction() == nullptr ||
      Call->getCalledFunction()->getName() != EvmName) {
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

bool isHighClearMaskValueStorage(const llvm::Value *V, unsigned LowBits) {
  std::optional<llvm::APInt> C = evalConstantWord(V);
  if (!C.has_value() || LowBits == 0 || LowBits > C->getBitWidth()) {
    return false;
  }
  llvm::APInt Low = llvm::APInt::getLowBitsSet(C->getBitWidth(), LowBits);
  return (*C & Low).isZero();
}

bool isStorageLoadForSlotValue(const llvm::Value *V, std::uint64_t Slot) {
  const auto *Call = llvm::dyn_cast_or_null<llvm::CallBase>(V);
  if (Call == nullptr || Call->getCalledFunction() == nullptr ||
      Call->getCalledFunction()->getName() != "evm.storage.load" ||
      Call->arg_size() < 1) {
    return false;
  }
  std::optional<std::uint64_t> S =
      storageSlotNumberForRef(*Call->getArgOperand(0));
  return S.has_value() && *S == Slot;
}

bool isHighClearPartFromSlotStorage(const llvm::Value *V,
                                    std::uint64_t Slot) {
  const llvm::Value *A = nullptr;
  const llvm::Value *B = nullptr;
  if (!getBitwiseOperandsStorage(V, llvm::Instruction::And, "evm_and", A, B)) {
    return false;
  }
  const bool MaskA = isHighClearMaskValueStorage(A, 160);
  const bool MaskB = isHighClearMaskValueStorage(B, 160);
  if (!MaskA && !MaskB) {
    return false;
  }
  const llvm::Value *Other = MaskA ? B : A;
  return isStorageLoadForSlotValue(Other, Slot);
}

struct AddressRmwWrite {
  bool Matched = false;
  bool WritesZero = false;
  const llvm::Value *NewValue = nullptr;
};

AddressRmwWrite matchAddressRmwWrite(const llvm::Value *Stored,
                                     std::uint64_t Slot) {
  AddressRmwWrite Result;
  const llvm::Value *A = nullptr;
  const llvm::Value *B = nullptr;
  if (getBitwiseOperandsStorage(Stored, llvm::Instruction::And, "evm_and", A,
                                B)) {
    if (isHighClearMaskValueStorage(A, 160) ||
        isHighClearMaskValueStorage(B, 160)) {
      Result.Matched = true;
      Result.WritesZero = true;
    }
    return Result;
  }
  if (getBitwiseOperandsStorage(Stored, llvm::Instruction::Or, "evm_or", A,
                                B)) {
    if (isHighClearPartFromSlotStorage(A, Slot)) {
      Result.Matched = true;
      Result.NewValue = B;
      return Result;
    }
    if (isHighClearPartFromSlotStorage(B, Slot)) {
      Result.Matched = true;
      Result.NewValue = A;
      return Result;
    }
  }
  return Result;
}

} // namespace


std::optional<ExprPtr> storageSlotAddressExpr(const llvm::Value &V) {
  const auto *Call = llvm::dyn_cast<llvm::CallBase>(&V);
  if (Call == nullptr || Call->getCalledFunction() == nullptr) {
    return std::nullopt;
  }
  llvm::StringRef Name = Call->getCalledFunction()->getName();
  if (Name == "evm.storage.slot" && Call->arg_size() >= 1) {
    ExprPtr Slot = wordOperandExpr(valueExpr(*Call->getArgOperand(0)),
                                   *Call->getArgOperand(0));
    if (containsUnresolvedValue(Slot) || containsBareDynamicValue(Slot)) {
      return std::nullopt;
    }
    return Slot;
  }
  if (Name == "evm.storage.map.value" && Call->arg_size() >= 2) {
    std::optional<ExprPtr> BaseAddr =
        storageSlotAddressExpr(*Call->getArgOperand(0));
    if (!BaseAddr.has_value()) {
      return std::nullopt;
    }
    ExprPtr Key = wordOperandExpr(valueExpr(*Call->getArgOperand(1)),
                                  *Call->getArgOperand(1));
    if (containsUnresolvedValue(Key) || containsBareDynamicValue(Key)) {
      return std::nullopt;
    }
    ExprPtr Encoded = makeExpr(CallExpr{
        makeExpr(MemberAccessExpr{makeExpr(IdentifierExpr{"abi"}), "encode"}),
        {std::move(Key), std::move(*BaseAddr)},
        {}});
    ExprPtr Hash = makeExpr(CallExpr{
        makeExpr(IdentifierExpr{"keccak256"}), {std::move(Encoded)}, {}});
    return makeExpr(CallExpr{
        makeExpr(IdentifierExpr{"uint256"}), {std::move(Hash)}, {}});
  }
  if (Name == "evm.storage.dynamic_array.elem" && Call->arg_size() >= 2) {
    std::optional<ExprPtr> BaseAddr =
        storageSlotAddressExpr(*Call->getArgOperand(0));
    if (!BaseAddr.has_value()) {
      return std::nullopt;
    }
    ExprPtr Idx = wordOperandExpr(valueExpr(*Call->getArgOperand(1)),
                                  *Call->getArgOperand(1));
    if (containsUnresolvedValue(Idx) || containsBareDynamicValue(Idx)) {
      return std::nullopt;
    }
    ExprPtr Encoded = makeExpr(CallExpr{
        makeExpr(MemberAccessExpr{makeExpr(IdentifierExpr{"abi"}), "encode"}),
        {std::move(*BaseAddr)},
        {}});
    ExprPtr Hash = makeExpr(CallExpr{
        makeExpr(IdentifierExpr{"keccak256"}), {std::move(Encoded)}, {}});
    ExprPtr DataBase = makeExpr(CallExpr{
        makeExpr(IdentifierExpr{"uint256"}), {std::move(Hash)}, {}});
    return makeBinaryExpr(std::move(DataBase), "+", std::move(Idx), 11);
  }
  if (Name == "evm.storage.static_array.elem" && Call->arg_size() >= 2) {
    std::optional<ExprPtr> BaseAddr =
        storageSlotAddressExpr(*Call->getArgOperand(0));
    if (!BaseAddr.has_value()) {
      return std::nullopt;
    }
    ExprPtr Idx = wordOperandExpr(valueExpr(*Call->getArgOperand(1)),
                                  *Call->getArgOperand(1));
    if (containsUnresolvedValue(Idx) || containsBareDynamicValue(Idx)) {
      return std::nullopt;
    }
    return makeBinaryExpr(std::move(*BaseAddr), "+", std::move(Idx), 11);
  }
  if (Name == "evm.storage.field" && Call->arg_size() >= 1) {
    std::optional<ExprPtr> BaseAddr =
        storageSlotAddressExpr(*Call->getArgOperand(0));
    if (!BaseAddr.has_value()) {
      return std::nullopt;
    }
    if (Call->arg_size() >= 2) {
      ExprPtr Off = wordOperandExpr(valueExpr(*Call->getArgOperand(1)),
                                    *Call->getArgOperand(1));
      if (containsUnresolvedValue(Off) || containsBareDynamicValue(Off)) {
        return std::nullopt;
      }
      return makeBinaryExpr(std::move(*BaseAddr), "+", std::move(Off), 11);
    }
    return BaseAddr;
  }
  return std::nullopt;
}


namespace {

ExprPtr makeStorageDataBaseExpr(ExprPtr BaseAddr) {
  ExprPtr Encoded = makeExpr(CallExpr{
      makeExpr(MemberAccessExpr{makeExpr(IdentifierExpr{"abi"}), "encode"}),
      {std::move(BaseAddr)},
      {}});
  ExprPtr Hash = makeExpr(CallExpr{
      makeExpr(IdentifierExpr{"keccak256"}), {std::move(Encoded)}, {}});
  return makeExpr(CallExpr{
      makeExpr(IdentifierExpr{"uint256"}), {std::move(Hash)}, {}});
}

// Solidity stores long bytes/string data at keccak256(abi.encode(baseSlot))
// with word index addressing.  The same layout as a dynamic array's data.
std::optional<ExprPtr> makeBytesLongElemAddressExpr(const llvm::Value &BaseRef,
                                                    const llvm::Value &Index) {
  std::optional<ExprPtr> BaseAddr = storageSlotAddressExpr(BaseRef);
  if (!BaseAddr.has_value()) {
    return std::nullopt;
  }
  ExprPtr Idx = wordOperandExpr(valueExpr(Index), Index);
  if (containsUnresolvedValue(Idx) || containsBareDynamicValue(Idx)) {
    return std::nullopt;
  }
  ExprPtr DataBase = makeStorageDataBaseExpr(std::move(*BaseAddr));
  return makeBinaryExpr(std::move(DataBase), "+", std::move(Idx), 11);
}

} // namespace


std::optional<PackedBitRange> parsePackedBitRange(const llvm::CallBase &Call) {
  if (Call.arg_size() < 3) {
    return std::nullopt;
  }
  const auto *Offset =
      llvm::dyn_cast<llvm::ConstantInt>(Call.getArgOperand(1));
  const auto *Width = llvm::dyn_cast<llvm::ConstantInt>(Call.getArgOperand(2));
  if (Offset == nullptr || Width == nullptr) {
    return std::nullopt;
  }
  const llvm::APInt &OffsetValue = Offset->getValue();
  const llvm::APInt &WidthValue = Width->getValue();
  if (OffsetValue.getActiveBits() > 64 || WidthValue.getActiveBits() > 64) {
    return std::nullopt;
  }
  uint64_t OffsetBits = OffsetValue.getZExtValue();
  uint64_t WidthBits = WidthValue.getZExtValue();
  if (OffsetBits >= 256 || WidthBits == 0 || WidthBits > 256 ||
      OffsetBits + WidthBits > 256) {
    return std::nullopt;
  }
  return PackedBitRange{static_cast<unsigned>(OffsetBits),
                        static_cast<unsigned>(WidthBits)};
}


ExprPtr makePackedLoadExpr(ExprPtr Load, PackedBitRange Range) {
  if (Range.Offset > 0) {
    Load = makeBinaryExpr(
        std::move(Load), ">>",
        makeExpr(LiteralExpr{formatInteger(llvm::APInt(256, Range.Offset)), ""}),
        8);
  }
  if (Range.Width < 256) {
    llvm::APInt Mask = llvm::APInt::getLowBitsSet(256, Range.Width);
    if (auto Folded = foldRedundantLowBitMaskExpr(Load, Mask)) {
      Load = std::move(*Folded);
    } else {
      Load = makeBinaryExpr(std::move(Load), "&",
                            makeExpr(LiteralExpr{formatInteger(Mask), ""}), 7);
    }
  }
  return Load;
}


std::optional<ExprPtr> makeEvmSloadExpr(const llvm::Value &SlotRef) {
  std::optional<ExprPtr> Addr = storageSlotAddressExpr(SlotRef);
  if (!Addr.has_value()) {
    return std::nullopt;
  }
  recordIntrinsicUse("__evm_sload");
  return makeExpr(CallExpr{makeExpr(IdentifierExpr{"__evm_sload"}),
                           {std::move(*Addr)}, {}});
}


std::optional<ExprPtr> storageHelperExpr(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr) {
    return std::nullopt;
  }
  llvm::StringRef Name = Callee->getName();

  if ((Name == "evm.storage.slot" || Name == "evm_sload") &&
      Call.arg_size() >= 1) {
    if (const StorageSlotInfo *Info =
            storageSlotInfoForValue(*Call.getArgOperand(0))) {
      // A mapping or array slot cannot be read as a whole word in Solidity:
      // the state variable has a container type, so the only expressible uses
      // are indexed accesses, which the dedicated storage helpers below match.
      if (Info->IsMapping || Info->IsArray) {
        return std::nullopt;
      }
      return makeExpr(IdentifierExpr{Info->Name});
    }
    return std::nullopt;
  }

  if ((Name == "evm.storage.load" || Name == "evm.storage.packed.load" ||
       Name == "evm.storage.field") &&
      Call.arg_size() >= 1) {
    std::optional<std::uint64_t> ScalarSlot =
        storageSlotNumberForRef(*Call.getArgOperand(0));
    const StorageSlotLayout *Layout =
        ScalarSlot.has_value() ? storageSlotLayoutFor(*ScalarSlot) : nullptr;
    if (Name == "evm.storage.load" && Layout != nullptr && Layout->Active) {
      if (!Layout->Split) {
        return makeTypedStorageReadExpr(Layout->SingleName,
                                        Layout->SingleType);
      }
      if (std::optional<ExprPtr> Load =
              makeEvmSloadExpr(*Call.getArgOperand(0))) {
        return *Load;
      }
    }
    if (Name == "evm.storage.packed.load" && Layout != nullptr &&
        Layout->Active) {
      std::optional<PackedBitRange> Range = parsePackedBitRange(Call);
      if (!Range.has_value()) {
        if (std::optional<ExprPtr> Load =
                makeEvmSloadExpr(*Call.getArgOperand(0))) {
          return *Load;
        }
        return std::nullopt;
      }
      if (!Layout->Split) {
        if (!Layout->Fields.empty() &&
            Layout->Fields[0].Offset == Range->Offset &&
            Layout->Fields[0].Width == Range->Width) {
          return makeTypedStorageReadExpr(Layout->SingleName,
                                          Layout->SingleType);
        }
      } else {
        for (const StorageFieldLayout &Field : Layout->Fields) {
          if (Field.Offset == Range->Offset &&
              Field.Width == Range->Width) {
            return makeTypedStorageReadExpr(Field.Name, Field.Type);
          }
        }
      }
      if (std::optional<ExprPtr> Load =
              makeEvmSloadExpr(*Call.getArgOperand(0))) {
        return makePackedLoadExpr(*Load, *Range);
      }
      return std::nullopt;
    }
    std::optional<ExprPtr> Base = storageRefExpr(*Call.getArgOperand(0));
    StorageContainerShape Shape =
        storageContainerShapeForRef(*Call.getArgOperand(0));
    bool BaseIsContainer =
        Shape.IsArray || Shape.IsMapping ||
        (Base.has_value() && rendersAsContainerStateVariable(*Base));

    if (Name == "evm.storage.load") {
      if (!Base.has_value()) {
        if (std::optional<ExprPtr> Load =
                makeEvmSloadExpr(*Call.getArgOperand(0))) {
          return *Load;
        }
        return std::nullopt;
      }
      // A plain storage load on a dynamic-array slot reads its length word.
      if (Shape.IsArray) {
        return makeExpr(MemberAccessExpr{*Base, "length"});
      }
      // A whole mapping slot has no word-valued Solidity expression; only an
      // indexed access (evm.storage.map.value) can express it.  If an
      // intermediate container access still reaches a load, keep every key by
      // falling back to its recursive slot address.
      if (Shape.IsMapping || rendersAsContainerStateVariable(*Base)) {
        if (std::optional<ExprPtr> Load =
                makeEvmSloadExpr(*Call.getArgOperand(0))) {
          return *Load;
        }
        return std::nullopt;
      }
      return *Base;
    }

    if (Name == "evm.storage.packed.load") {
      std::optional<PackedBitRange> Range = parsePackedBitRange(Call);
      if (Base.has_value() && !BaseIsContainer) {
        if (Range.has_value()) {
          return makePackedLoadExpr(*Base, *Range);
        }
        return *Base;
      }
      // A container-typed state variable cannot be read as a word by name, and
      // an unnamed slot reference still has a concrete storage address.  Fall
      // back to the raw sload escape, extracting packed bits when known.
      if (std::optional<ExprPtr> Load =
              makeEvmSloadExpr(*Call.getArgOperand(0))) {
        if (Range.has_value()) {
          return makePackedLoadExpr(*Load, *Range);
        }
        return *Load;
      }
      return std::nullopt;
    }

    // evm.storage.field: a non-zero or dynamic word offset is not a plain
    // struct member access here, so read the computed slot address directly.
    bool HasOffset = false;
    bool NonZeroOrDynamicOffset = false;
    if (Call.arg_size() >= 2) {
      HasOffset = true;
      const auto *Offset =
          llvm::dyn_cast<llvm::ConstantInt>(Call.getArgOperand(1));
      NonZeroOrDynamicOffset = Offset == nullptr || !Offset->isZero();
    }
    if (Base.has_value() && !BaseIsContainer && !NonZeroOrDynamicOffset) {
      return *Base;
    }
    std::optional<ExprPtr> Addr;
    if (HasOffset && NonZeroOrDynamicOffset) {
      Addr = storageSlotAddressExpr(Call);
    } else {
      Addr = storageSlotAddressExpr(*Call.getArgOperand(0));
      if (!Addr.has_value()) {
        Addr = storageSlotAddressExpr(Call);
      }
    }
    if (!Addr.has_value()) {
      return std::nullopt;
    }
    recordIntrinsicUse("__evm_sload");
    return makeExpr(CallExpr{makeExpr(IdentifierExpr{"__evm_sload"}),
                             {std::move(*Addr)}, {}});
  }

  if (Name == "evm.storage.map.value" && Call.arg_size() >= 2) {
    // Only a direct mapping slot yields a Solidity indexed lvalue.  For any
    // other shape (including a nested mapping result) the access must not drop
    // the key: return nullopt so the caller falls back to the recursive
    // keccak256 slot-address formula and __evm_sload / __evm_sstore.
    if (!storageContainerShapeForRef(*Call.getArgOperand(0)).IsMapping) {
      return std::nullopt;
    }
    std::optional<ExprPtr> Base = storageRefExpr(*Call.getArgOperand(0));
    if (!Base.has_value()) {
      return std::nullopt;
    }
    // State-variable types recovered by TypePrinter are always integer or
    // array keyed, so an address-valued index (msg.sender / an address ABI
    // parameter) needs the explicit uint256(uint160(...)) conversion.
    return makeExpr(IndexAccessExpr{
        *Base, castValueToWordExpr(valueExpr(*Call.getArgOperand(1)))});
  }

  if (Name == "evm.storage.dynamic_array.elem" ||
      Name == "evm.storage.static_array.elem") {
    if (Call.arg_size() < 2) {
      return std::nullopt;
    }
    if (!storageContainerShapeForRef(*Call.getArgOperand(0)).IsArray) {
      return std::nullopt;
    }
    std::optional<ExprPtr> Base = storageRefExpr(*Call.getArgOperand(0));
    if (!Base.has_value()) {
      return std::nullopt;
    }
    return makeExpr(IndexAccessExpr{
        *Base, castValueToWordExpr(valueExpr(*Call.getArgOperand(1)))});
  }

  if (Name == "evm.storage.dynamic_array.length.load" &&
      Call.arg_size() >= 1) {
    std::optional<ExprPtr> Base = storageRefExpr(*Call.getArgOperand(0));
    StorageContainerShape Shape =
        storageContainerShapeForRef(*Call.getArgOperand(0));
    if (Base.has_value() && Shape.IsArray) {
      return makeExpr(MemberAccessExpr{*Base, "length"});
    }
    if (!Base.has_value() || rendersAsContainerStateVariable(*Base)) {
      if (std::optional<ExprPtr> Load =
              makeEvmSloadExpr(*Call.getArgOperand(0))) {
        return *Load;
      }
      return std::nullopt;
    }
    return *Base;
  }

  if (Name == "evm.storage.bytes.short_data.load") {
    if (Call.arg_size() < 1) {
      return std::nullopt;
    }
    ExprPtr SlotWord;
    std::optional<ExprPtr> Base = storageRefExpr(*Call.getArgOperand(0));
    StorageContainerShape Shape =
        storageContainerShapeForRef(*Call.getArgOperand(0));
    if (Base.has_value() && !Shape.IsArray && !Shape.IsMapping &&
        !rendersAsContainerStateVariable(*Base)) {
      SlotWord = std::move(*Base);
    } else if (std::optional<ExprPtr> Load =
                   makeEvmSloadExpr(*Call.getArgOperand(0))) {
      SlotWord = std::move(*Load);
    } else {
      return std::nullopt;
    }
    // Short bytes/string data lives in the upper 31 bytes of the main slot.
    ExprPtr Mask = makeExpr(UnaryExpr{
        "~",
        makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint256"}),
                          {makeExpr(LiteralExpr{"255", ""})},
                          {}}),
        /*Prefix=*/true, 30});
    return makeBinaryExpr(std::move(SlotWord), "&", std::move(Mask), 7);
  }

  if (Name == "evm.storage.bytes.long_elem.load") {
    if (Call.arg_size() < 2) {
      return std::nullopt;
    }
    std::optional<ExprPtr> Addr = makeBytesLongElemAddressExpr(
        *Call.getArgOperand(0), *Call.getArgOperand(1));
    if (!Addr.has_value()) {
      return std::nullopt;
    }
    recordIntrinsicUse("__evm_sload");
    return makeExpr(CallExpr{makeExpr(IdentifierExpr{"__evm_sload"}),
                             {std::move(*Addr)}, {}});
  }

  if (Name.starts_with("evm.storage.bytes.") && Call.arg_size() >= 1) {
    std::optional<ExprPtr> Base = storageRefExpr(*Call.getArgOperand(0));
    StorageContainerShape Shape =
        storageContainerShapeForRef(*Call.getArgOperand(0));
    if (Base.has_value() && !Shape.IsArray && !Shape.IsMapping &&
        !rendersAsContainerStateVariable(*Base)) {
      return *Base;
    }
    if (std::optional<ExprPtr> Load =
            makeEvmSloadExpr(*Call.getArgOperand(0))) {
      return *Load;
    }
    return std::nullopt;
  }

  return std::nullopt;
}


std::optional<ExprPtr> storageRefExpr(const llvm::Value &V) {
  if (const auto *Call = llvm::dyn_cast<llvm::CallBase>(&V)) {
    // A storage reference is also used as the base of a mapping/array access,
    // which is exactly the shape the whole-word read guard in
    // storageHelperExpr() rejects.  Resolve the base name directly.
    const llvm::Function *Callee = Call->getCalledFunction();
    if (Callee != nullptr && Call->arg_size() >= 1 &&
        (Callee->getName() == "evm.storage.slot" ||
         Callee->getName() == "evm_sload")) {
      if (const StorageSlotInfo *Info =
              storageSlotInfoForValue(*Call->getArgOperand(0))) {
        return makeExpr(IdentifierExpr{Info->Name});
      }
    }
    return storageHelperExpr(*Call);
  }
  return std::nullopt;
}


std::optional<Statement>
formatPackedStorageStore(const llvm::CallBase &Call) {
  if (Call.arg_size() < 4) {
    return std::nullopt;
  }
  std::optional<PackedBitRange> Range = parsePackedBitRange(Call);
  if (!Range.has_value()) {
    return std::nullopt;
  }

  // Audited scalar slot with recovered single-field / split layout.
  const StorageSlotLayout *ActiveLayout = nullptr;
  if (std::optional<std::uint64_t> PackedSlot =
          storageSlotNumberForRef(*Call.getArgOperand(0))) {
    ActiveLayout = storageSlotLayoutFor(*PackedSlot);
  }
  if (ActiveLayout != nullptr && ActiveLayout->Active) {
    std::string FieldName;
    std::string FieldType;
    if (!ActiveLayout->Split) {
      FieldName = ActiveLayout->SingleName;
      FieldType = ActiveLayout->SingleType;
    } else {
      for (const StorageFieldLayout &Field : ActiveLayout->Fields) {
        if (Field.Offset == Range->Offset && Field.Width == Range->Width) {
          FieldName = Field.Name;
          FieldType = Field.Type;
          break;
        }
      }
    }
    if (!FieldName.empty()) {
      ExprPtr RawValue = valueExpr(*Call.getArgOperand(3));
      if (containsUnresolvedValue(RawValue) ||
          containsBareDynamicValue(RawValue)) {
        return std::nullopt;
      }
      ExprPtr StoreValue;
      if (FieldType == "address") {
        StoreValue = toAddressStoreExpr(std::move(RawValue));
      } else if (FieldType == "bool") {
        StoreValue =
            toBoolStoreExpr(std::move(RawValue), Call.getArgOperand(3));
      } else {
        StoreValue = toUnsignedStoreExpr(std::move(RawValue), FieldType);
      }
      return makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
          makeExpr(IdentifierExpr{FieldName}), "=", std::move(StoreValue)})});
    }
  }

  ExprPtr Value = wordOperandExpr(valueExpr(*Call.getArgOperand(3)),
                                  *Call.getArgOperand(3));
  if (containsUnresolvedValue(Value) || containsBareDynamicValue(Value)) {
    return std::nullopt;
  }

  llvm::APInt WidthMask = llvm::APInt::getLowBitsSet(256, Range->Width);
  llvm::APInt ClearMask = ~(WidthMask.shl(Range->Offset));
  auto BuildShiftedValue = [&]() -> ExprPtr {
    ExprPtr Shifted = Value;
    if (Range->Width < 256) {
      if (auto Folded = foldRedundantLowBitMaskExpr(Shifted, WidthMask)) {
        Shifted = std::move(*Folded);
      } else {
        Shifted = makeBinaryExpr(
            std::move(Shifted), "&",
            makeExpr(LiteralExpr{formatInteger(WidthMask), ""}), 7);
      }
    }
    if (Range->Offset > 0) {
      Shifted = makeBinaryExpr(
          std::move(Shifted), "<<",
          makeExpr(LiteralExpr{
              formatInteger(llvm::APInt(256, Range->Offset)), ""}),
          8);
    }
    return Shifted;
  };
  auto BuildUpdatedSlot = [&](ExprPtr Slot) -> ExprPtr {
    if (Range->Offset == 0 && Range->Width == 256) {
      return Value;
    }
    ExprPtr Cleared = makeBinaryExpr(
        std::move(Slot), "&",
        makeExpr(LiteralExpr{formatInteger(ClearMask), ""}), 7);
    return makeBinaryExpr(std::move(Cleared), "|", BuildShiftedValue(), 5);
  };

  // Scalar slot: named state variable directly.
  if (ActiveLayout == nullptr || !ActiveLayout->Active) {
    if (const StorageSlotInfo *Info =
            storageSlotInfoForRef(*Call.getArgOperand(0));
        Info != nullptr && !Info->IsMapping && !Info->IsArray) {
      ExprPtr Left = makeExpr(IdentifierExpr{Info->Name});
      ExprPtr Right = BuildUpdatedSlot(Left);
      return makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
          std::move(Left), "=", std::move(Right)})});
    }
  }

  // Mapping/array element: keep the indexed Solidity lvalue.
  const auto *RefCall =
      llvm::dyn_cast<llvm::CallBase>(Call.getArgOperand(0));
  if (RefCall != nullptr) {
    if (std::optional<ExprPtr> LValue = storageHelperExpr(*RefCall);
        LValue.has_value() &&
        std::get_if<IndexAccessExpr>(&(*LValue)->Node) != nullptr &&
        !rendersAsContainerStateVariable(*LValue) &&
        !containsUnresolvedValue(*LValue) &&
        !containsBareDynamicValue(*LValue)) {
      ExprPtr Left = *LValue;
      ExprPtr Right = BuildUpdatedSlot(std::move(Left));
      return makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
          std::move(*LValue), "=", std::move(Right)})});
    }
  }

  // Unknown storage shape: emit a raw read-modify-write through the escapes.
  std::optional<ExprPtr> Addr = storageSlotAddressExpr(*Call.getArgOperand(0));
  if (!Addr.has_value()) {
    return std::nullopt;
  }
  recordIntrinsicUse("__evm_sload");
  recordIntrinsicUse("__evm_sstore");
  ExprPtr Loaded = makeExpr(CallExpr{makeExpr(IdentifierExpr{"__evm_sload"}),
                                     {*Addr}, {}});
  return makeStmt(ExpressionStatement{makeExpr(CallExpr{
      makeExpr(IdentifierExpr{"__evm_sstore"}),
      {*Addr, BuildUpdatedSlot(std::move(Loaded))}, {}})});
}


std::optional<Statement>
formatStorageStore(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr) {
    return std::nullopt;
  }
  llvm::StringRef Name = Callee->getName();
  if (Name == "evm.storage.packed.store") {
    return formatPackedStorageStore(Call);
  }
  if ((Name != "evm.storage.store" && Name != "evm_sstore") ||
      Call.arg_size() < 2) {
    return std::nullopt;
  }

  // Audited scalar slot with a recovered layout.  Split layouts are audited
  // to have no plain whole-word accesses; single-field layouts render directly
  // through the narrowed state variable.
  const StorageSlotLayout *ActiveLayout = nullptr;
  std::optional<std::uint64_t> ActiveSlot;
  if (Name == "evm.storage.store") {
    ActiveSlot = storageSlotNumberForRef(*Call.getArgOperand(0));
    if (ActiveSlot.has_value()) {
      ActiveLayout = storageSlotLayoutFor(*ActiveSlot);
    }
  }
  if (ActiveLayout != nullptr && ActiveLayout->Active) {
    if (!ActiveLayout->Split) {
      const llvm::Value *StoredValue = Call.getArgOperand(1);
      if (ActiveLayout->SingleType == "address") {
        ExprPtr StoredExpr;
        AddressRmwWrite Rmw = matchAddressRmwWrite(StoredValue, *ActiveSlot);
        if (Rmw.Matched && Rmw.WritesZero) {
          StoredExpr = makeExpr(LiteralExpr{"0", ""});
        } else if (Rmw.Matched && Rmw.NewValue != nullptr) {
          StoredExpr = valueExpr(*Rmw.NewValue);
        } else {
          StoredExpr = valueExpr(*StoredValue);
        }
        ExprPtr Value = toAddressStoreExpr(std::move(StoredExpr));
        if (containsUnresolvedValue(Value)) {
          return std::nullopt;
        }
        return makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
            makeExpr(IdentifierExpr{ActiveLayout->SingleName}), "=",
            std::move(Value)})});
      }
      if (ActiveLayout->SingleType == "bool") {
        ExprPtr Value =
            toBoolStoreExpr(valueExpr(*StoredValue), StoredValue);
        if (containsUnresolvedValue(Value)) {
          return std::nullopt;
        }
        return makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
            makeExpr(IdentifierExpr{ActiveLayout->SingleName}), "=",
            std::move(Value)})});
      }
      ExprPtr Value = toUnsignedStoreExpr(valueExpr(*StoredValue),
                                          ActiveLayout->SingleType);
      if (containsUnresolvedValue(Value)) {
        return std::nullopt;
      }
      return makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
          makeExpr(IdentifierExpr{ActiveLayout->SingleName}), "=",
          std::move(Value)})});
    }
    // Defensive raw escape for a split slot hit by a plain store.
    std::optional<ExprPtr> Addr =
        storageSlotAddressExpr(*Call.getArgOperand(0));
    if (!Addr.has_value()) {
      return std::nullopt;
    }
    ExprPtr Value = wordOperandExpr(valueExpr(*Call.getArgOperand(1)),
                                    *Call.getArgOperand(1));
    if (containsUnresolvedValue(Value) || containsBareDynamicValue(Value)) {
      return std::nullopt;
    }
    recordIntrinsicUse("__evm_sstore");
    return makeStmt(ExpressionStatement{makeExpr(CallExpr{
        makeExpr(IdentifierExpr{"__evm_sstore"}),
        {std::move(*Addr), std::move(Value)}, {}})});
  }

  const StorageSlotInfo *Info =
      Name == "evm_sstore" ? storageSlotInfoForValue(*Call.getArgOperand(0))
                           : storageSlotInfoForRef(*Call.getArgOperand(0));
  if (Name == "evm.storage.store" &&
      (Info == nullptr || Info->IsMapping || Info->IsArray)) {
    // Mapping/array element stores have an indexed Solidity lvalue.
    const auto *RefCall =
        llvm::dyn_cast<llvm::CallBase>(Call.getArgOperand(0));
    if (RefCall != nullptr) {
      if (std::optional<ExprPtr> LValue = storageHelperExpr(*RefCall);
          LValue.has_value()) {
        if (std::get_if<IndexAccessExpr>(&(*LValue)->Node) != nullptr &&
            !rendersAsContainerStateVariable(*LValue) &&
            !containsUnresolvedValue(*LValue) &&
            !containsBareDynamicValue(*LValue)) {
          ExprPtr Value = wordOperandExpr(valueExpr(*Call.getArgOperand(1)),
                                          *Call.getArgOperand(1));
          if (!containsUnresolvedValue(Value) &&
              !containsBareDynamicValue(Value)) {
            return makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
                std::move(*LValue), "=", std::move(Value)})});
          }
        }
      }
    }
  }
  if (Info == nullptr) {
    return std::nullopt;
  }
  if (Info->IsMapping || Info->IsArray) {
    return std::nullopt;
  }

  // Address-valued right-hand sides need the uint256(uint160(...)) conversion;
  // recovered state variables are word typed.
  ExprPtr Value = castValueToWordExpr(valueExpr(*Call.getArgOperand(1)));
  if (containsUnresolvedValue(Value)) {
    return std::nullopt;
  }

  return makeStmt(ExpressionStatement{makeExpr(AssignmentExpr{
      makeExpr(IdentifierExpr{Info->Name}), "=", std::move(Value)})});
}


// A raw SSTORE whose slot the contract-level recovery could not name is still
// a real state change.  Emitting it through the escape keeps the write in the
// output instead of dropping it silently; the operands have to be recovered
// first, because a placeholder slot would make the escape meaningless.
std::optional<Statement> formatStorageStoreEscape(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr || Call.arg_size() < 2) {
    return std::nullopt;
  }
  llvm::StringRef Name = Callee->getName();
  const bool IsLengthStore =
      Name == "evm.storage.dynamic_array.length.store" ||
      Name == "evm.storage.bytes.length.store";
  const bool IsLongElemStore = Name == "evm.storage.bytes.long_elem.store";
  if (Name != "evm_sstore" && Name != "evm.storage.store" &&
      !IsLengthStore && !IsLongElemStore) {
    return std::nullopt;
  }
  ExprPtr Slot;
  ExprPtr Value;
  if (IsLongElemStore) {
    if (Call.arg_size() < 3) {
      return std::nullopt;
    }
    std::optional<ExprPtr> Addr = makeBytesLongElemAddressExpr(
        *Call.getArgOperand(0), *Call.getArgOperand(1));
    if (!Addr.has_value()) {
      return std::nullopt;
    }
    Slot = std::move(*Addr);
    Value = wordOperandExpr(valueExpr(*Call.getArgOperand(2)),
                            *Call.getArgOperand(2));
  } else if (Name == "evm.storage.store" || IsLengthStore) {
    std::optional<ExprPtr> Addr =
        storageSlotAddressExpr(*Call.getArgOperand(0));
    if (!Addr.has_value()) {
      return std::nullopt;
    }
    Slot = std::move(*Addr);
    Value = wordOperandExpr(valueExpr(*Call.getArgOperand(1)),
                            *Call.getArgOperand(1));
  } else {
    Slot = wordOperandExpr(valueExpr(*Call.getArgOperand(0)),
                           *Call.getArgOperand(0));
    Value = wordOperandExpr(valueExpr(*Call.getArgOperand(1)),
                            *Call.getArgOperand(1));
  }
  if (containsUnresolvedValue(Slot) || containsUnresolvedValue(Value) ||
      containsBareDynamicValue(Slot) || containsBareDynamicValue(Value)) {
    return std::nullopt;
  }
  recordIntrinsicUse("__evm_sstore");
  return makeStmt(ExpressionStatement{makeExpr(CallExpr{
      makeExpr(IdentifierExpr{"__evm_sstore"}),
      {std::move(Slot), std::move(Value)}, {}})});
}


// EVM SELFDESTRUCT was previously dropped, which silently removed the call
// from the generated Solidity.  The beneficiary is a word, so cast it through
// uint160 to the address payable selfdestruct expects.
std::optional<Statement> formatSelfDestruct(const llvm::CallBase &Call) {
  const llvm::Function *Callee = Call.getCalledFunction();
  if (Callee == nullptr || Callee->getName() != "evm_selfdestruct" ||
      Call.arg_size() < 2) {
    return std::nullopt;
  }
  ExprPtr Beneficiary = valueExpr(*Call.getArgOperand(1));
  if (containsBareDynamicValue(Beneficiary)) {
    Beneficiary = makeExpr(UnresolvedValueExpr{"selfdestruct_beneficiary"});
  }
  if (isAddressValuedExpr(Beneficiary)) {
    if (!isAddressPayableValuedExpr(Beneficiary)) {
      Beneficiary = makeExpr(CallExpr{makeExpr(IdentifierExpr{"payable"}),
                                      {std::move(Beneficiary)}, {}});
    }
  } else {
    Beneficiary = wordifyOperand(wordOperandExpr(
        std::move(Beneficiary), *Call.getArgOperand(1)));
    Beneficiary = makeExpr(CallExpr{makeExpr(IdentifierExpr{"uint160"}),
                                    {std::move(Beneficiary)}, {}});
    Beneficiary = makeExpr(CallExpr{makeExpr(IdentifierExpr{"address"}),
                                    {std::move(Beneficiary)}, {}});
    Beneficiary = makeExpr(CallExpr{makeExpr(IdentifierExpr{"payable"}),
                                    {std::move(Beneficiary)}, {}});
  }
  return makeStmt(ExpressionStatement{makeExpr(CallExpr{
      makeExpr(IdentifierExpr{"selfdestruct"}), {std::move(Beneficiary)}, {}})});
}

} // namespace notdec::backend::solidity::detail
