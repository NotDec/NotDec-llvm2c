#ifndef NOTDEC_BACKENDS_SOLIDITY_TYPEPRINTER_H
#define NOTDEC_BACKENDS_SOLIDITY_TYPEPRINTER_H

#include <string>
#include <memory>

#include "notdec-backends/Core/HType.h"
#include "notdec-backends/Solidity/StorageInfo.h"

namespace notdec::backend::solidity {

class TypePrinter {
public:
  static std::string formatType(const notdec::ast::HType *Ty);
  // State-variable declarations keep enough shape for helper expression
  // recovery (mapping key/value, dynamic array element).  Plain member types
  // still go through formatType().
  static std::string formatStateVariableType(const notdec::ast::HType *Ty);
  static bool isMappingType(const notdec::ast::HType *Ty);
  static bool isArrayType(const notdec::ast::HType *Ty);
  // Build the recursive storage shape (mapping/nested mapping/array) with a
  // depth cap so cyclic recovered records cannot loop forever.
  static std::shared_ptr<StorageTypeShape>
  buildStorageTypeShape(const notdec::ast::HType *Ty);
  // Solidity 0.8 cannot auto-generate a public getter for an array whose
  // element (directly or transitively) is a mapping; such state variables must
  // be declared internal to keep the output compilable.
  static bool supportsPublicGetter(const notdec::ast::HType *Ty);
};

} // namespace notdec::backend::solidity

#endif
