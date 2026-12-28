#include "notdec-backends/Solidity/TypePrinter.h"

#include <llvm/ADT/StringRef.h>
#include <llvm/Support/Casting.h>

namespace notdec::backend::solidity {

using notdec::ast::HType;

namespace {

constexpr unsigned kMaxStorageTypeDepth = 8;

const notdec::ast::RecordDecl *getRecordDecl(const HType *Ty) {
  if (Ty == nullptr) {
    return nullptr;
  }
  Ty = Ty->getCanonicalType();
  if (const auto *Record = llvm::dyn_cast<notdec::ast::RecordType>(Ty)) {
    return Record->getDecl();
  }
  return nullptr;
}

const notdec::ast::FieldDecl *findField(const notdec::ast::RecordDecl *Decl,
                                        llvm::StringRef Name) {
  if (Decl == nullptr) {
    return nullptr;
  }
  for (const notdec::ast::FieldDecl &Field : Decl->getFields()) {
    if (Field.Name == Name) {
      return &Field;
    }
  }
  return nullptr;
}

const HType *mappingKeyType(const HType *Ty) {
  const auto *MapField = findField(getRecordDecl(Ty), "map");
  const auto *MapRecord = findField(
      MapField == nullptr ? nullptr : getRecordDecl(MapField->Type), "key");
  return MapRecord == nullptr ? nullptr : MapRecord->Type;
}

const HType *mappingValueType(const HType *Ty) {
  const auto *MapField = findField(getRecordDecl(Ty), "map");
  const auto *ValueField = findField(
      MapField == nullptr ? nullptr : getRecordDecl(MapField->Type), "value");
  return ValueField == nullptr ? nullptr : ValueField->Type;
}

const HType *arrayElementType(const HType *Ty) {
  const notdec::ast::RecordDecl *Decl = getRecordDecl(Ty);
  const auto *ArrayField = findField(Decl, "dynamic_array");
  if (ArrayField == nullptr) {
    ArrayField = findField(Decl, "static_array");
  }
  const auto *ElemField = findField(
      ArrayField == nullptr ? nullptr : getRecordDecl(ArrayField->Type), "elem");
  return ElemField == nullptr ? nullptr : ElemField->Type;
}

const notdec::ast::ArrayType *getArrayType(const HType *Ty,
                                           unsigned Depth = 0) {
  if (Ty == nullptr || Depth >= kMaxStorageTypeDepth) {
    return nullptr;
  }
  Ty = Ty->getCanonicalType();
  if (const auto *Array = llvm::dyn_cast<notdec::ast::ArrayType>(Ty)) {
    return Array;
  }
  if (const auto *Ptr = llvm::dyn_cast<notdec::ast::PointerType>(Ty)) {
    return getArrayType(Ptr->getPointeeType(), Depth + 1);
  }
  if (const auto *Dual =
          llvm::dyn_cast<notdec::ast::DualPointerType>(Ty)) {
    return getArrayType(Dual->getLoadType(), Depth + 1);
  }
  return nullptr;
}

std::shared_ptr<StorageTypeShape>
buildStorageTypeShapeImpl(const HType *Ty, unsigned Depth) {
  auto Shape = std::make_shared<StorageTypeShape>();
  if (Ty == nullptr || Depth >= kMaxStorageTypeDepth) {
    return Shape;
  }
  if (TypePrinter::isMappingType(Ty)) {
    Shape->Kind = StorageTypeKind::Mapping;
    Shape->ValueShape =
        buildStorageTypeShapeImpl(mappingValueType(Ty), Depth + 1);
    return Shape;
  }
  if (const auto *Array = getArrayType(Ty)) {
    Shape->Kind = Array->getNumElements() ? StorageTypeKind::StaticArray
                                          : StorageTypeKind::DynamicArray;
    Shape->ValueShape =
        buildStorageTypeShapeImpl(Array->getElementType(), Depth + 1);
    return Shape;
  }
  const notdec::ast::RecordDecl *Decl = getRecordDecl(Ty);
  if (Decl != nullptr &&
      (findField(Decl, "dynamic_array") != nullptr ||
       findField(Decl, "static_array") != nullptr)) {
    Shape->Kind = findField(Decl, "dynamic_array") != nullptr
                      ? StorageTypeKind::DynamicArray
                      : StorageTypeKind::StaticArray;
    Shape->ValueShape = buildStorageTypeShapeImpl(arrayElementType(Ty), Depth + 1);
    return Shape;
  }
  return Shape;
}

bool shapeSupportsPublicGetter(const std::shared_ptr<StorageTypeShape> &Shape,
                               unsigned Depth) {
  if (Shape == nullptr || Depth >= kMaxStorageTypeDepth) {
    return true;
  }
  switch (Shape->Kind) {
  case StorageTypeKind::Scalar:
    return true;
  case StorageTypeKind::Mapping:
    return shapeSupportsPublicGetter(Shape->ValueShape, Depth + 1);
  case StorageTypeKind::DynamicArray:
  case StorageTypeKind::StaticArray:
    // Solidity 0.8 getters walk arrays and mappings together: an array adds a
    // uint256 index parameter and a mapping adds a key parameter, so even
    // `mapping(K => V)[] public` is legal (getter takes (index, key)).
    return shapeSupportsPublicGetter(Shape->ValueShape, Depth + 1);
  }
  return true;
}

} // namespace

static std::string formatIntegerType(const notdec::ast::IntegerType &Ty) {
  unsigned Bits = Ty.getBitSize();
  if (Bits == 1) {
    return "bool";
  }
  if (Bits == 0 || Bits > 256 || Bits % 8 != 0) {
    Bits = 256;
  }
  return std::string(Ty.isSigned() ? "int" : "uint") + std::to_string(Bits);
}

static bool hasMappingField(const notdec::ast::RecordDecl *Decl) {
  return findField(Decl, "map") != nullptr;
}

static bool hasArrayField(const notdec::ast::RecordDecl *Decl) {
  return findField(Decl, "dynamic_array") != nullptr ||
         findField(Decl, "static_array") != nullptr;
}

std::string TypePrinter::formatType(const HType *Ty) {
  if (Ty == nullptr) {
    return "uint256";
  }
  Ty = Ty->getCanonicalType();
  if (const auto *Int = llvm::dyn_cast<notdec::ast::IntegerType>(Ty)) {
    return formatIntegerType(*Int);
  }
  if (const auto *DualPtr = llvm::dyn_cast<notdec::ast::DualPointerType>(Ty)) {
    return formatType(DualPtr->getLoadType());
  }
  if (const auto *Ptr = llvm::dyn_cast<notdec::ast::PointerType>(Ty)) {
    return formatType(Ptr->getPointeeType());
  }
  if (const auto *Array = llvm::dyn_cast<notdec::ast::ArrayType>(Ty)) {
    std::string Element = formatType(Array->getElementType());
    if (auto Count = Array->getNumElements()) {
      return Element + "[" + std::to_string(*Count) + "]";
    }
    return Element + "[]";
  }
  if (const auto *Inter = llvm::dyn_cast<notdec::ast::SetInterType>(Ty)) {
    for (const HType *Member : Inter->getTypes()) {
      std::string Printed = formatType(Member);
      if (Printed != "uint256") {
        return Printed;
      }
    }
  }
  if (const auto *Union = llvm::dyn_cast<notdec::ast::SetUnionType>(Ty)) {
    for (const HType *Member : Union->getTypes()) {
      std::string Printed = formatType(Member);
      if (Printed != "uint256") {
        return Printed;
      }
    }
  }
  return "uint256";
}

bool TypePrinter::isMappingType(const HType *Ty) {
  return hasMappingField(getRecordDecl(Ty)) &&
         mappingKeyType(Ty) != nullptr && mappingValueType(Ty) != nullptr;
}

bool TypePrinter::isArrayType(const HType *Ty) {
  if (const auto *Ptr = llvm::dyn_cast_or_null<notdec::ast::PointerType>(Ty)) {
    return isArrayType(Ptr->getPointeeType());
  }
  if (llvm::isa_and_nonnull<notdec::ast::ArrayType>(Ty)) {
    return true;
  }
  return hasArrayField(getRecordDecl(Ty)) && arrayElementType(Ty) != nullptr;
}

std::string formatStateVariableTypeImpl(const HType *Ty, unsigned Depth) {
  if (Ty == nullptr || Depth >= kMaxStorageTypeDepth) {
    return "uint256";
  }
  Ty = Ty->getCanonicalType();
  if (TypePrinter::isMappingType(Ty)) {
    return "mapping(" + TypePrinter::formatType(mappingKeyType(Ty)) + " => " +
           formatStateVariableTypeImpl(mappingValueType(Ty), Depth + 1) + ")";
  }
  if (const auto *Array = getArrayType(Ty)) {
    std::string Element =
        formatStateVariableTypeImpl(Array->getElementType(), Depth + 1);
    if (auto Count = Array->getNumElements()) {
      return Element + "[" + std::to_string(*Count) + "]";
    }
    return Element + "[]";
  }
  const notdec::ast::RecordDecl *Decl = getRecordDecl(Ty);
  if (Decl != nullptr &&
      (findField(Decl, "dynamic_array") != nullptr ||
       findField(Decl, "static_array") != nullptr)) {
    return formatStateVariableTypeImpl(arrayElementType(Ty), Depth + 1) + "[]";
  }
  return TypePrinter::formatType(Ty);
}

std::string TypePrinter::formatStateVariableType(const HType *Ty) {
  return formatStateVariableTypeImpl(Ty, 0);
}

std::shared_ptr<StorageTypeShape>
TypePrinter::buildStorageTypeShape(const HType *Ty) {
  return buildStorageTypeShapeImpl(Ty, 0);
}

bool TypePrinter::supportsPublicGetter(const HType *Ty) {
  return shapeSupportsPublicGetter(buildStorageTypeShapeImpl(Ty, 0), 0);
}

} // namespace notdec::backend::solidity
