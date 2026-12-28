#ifndef NOTDEC_BACKENDS_SOLIDITY_STORAGEINFO_H
#define NOTDEC_BACKENDS_SOLIDITY_STORAGEINFO_H

#include <cstdint>
#include <map>
#include <memory>
#include <string>
#include <vector>

namespace notdec::backend::solidity {

// Recursive storage container shape recovered from StorageDecl.  A mapping
// keeps its value shape, and an array keeps its element shape, so nested
// mapping/array declarations and the body builder's indexed expressions can
// both be derived from the same description.
enum class StorageTypeKind {
  Scalar,
  Mapping,
  DynamicArray,
  StaticArray,
};

struct StorageTypeShape {
  StorageTypeKind Kind = StorageTypeKind::Scalar;
  // Mapping value shape or array element shape; null for scalars.
  std::shared_ptr<StorageTypeShape> ValueShape;

  bool isMapping() const { return Kind == StorageTypeKind::Mapping; }
  bool isArray() const {
    return Kind == StorageTypeKind::DynamicArray ||
           Kind == StorageTypeKind::StaticArray;
  }
};

// Minimal contract-level storage slot information used by the Solidity body
// builder to turn evm.storage.* helper results back into readable expressions.
struct StorageSlotInfo {
  std::string Name;
  bool IsMapping = false;
  bool IsArray = false;
  std::shared_ptr<StorageTypeShape> Shape;
};

// Top-level storage slot number -> generated Solidity state variable.
using StorageSlotMap = std::map<std::uint64_t, StorageSlotInfo>;

// Event name -> recovered parameter type strings, used to insert the right
// address/uint256 casts around topic expressions.
using EventParamTypeMap =
    std::map<std::string, std::vector<std::string>>;

// Solidity parameter name -> recovered ABI type, used by body expression
// recovery for address/bytes coercion decisions.
using ParameterTypeMap = std::map<std::string, std::string>;

} // namespace notdec::backend::solidity

#endif
