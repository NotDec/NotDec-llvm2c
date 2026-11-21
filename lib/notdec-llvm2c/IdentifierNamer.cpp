// IdentifierNamer：给 IR 值/类型生成 C 标识符（去重、转义、按前缀编号）。
//
// 从 StructuralAnalysis.cpp 拆出来的，纯字符串逻辑，单独一个 TU 便于测试。

#include <cctype>

#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/Value.h>

#include "notdec-llvm2c/StructuralAnalysis.h"

namespace notdec::llvm2c {

void IdentifierNamer::escapeBuf() {
  for (auto &c : Buf) {
    if (!std::isalnum(c) && c != '_') {
      c = '_';
    }
  }
}

llvm::StringRef IdentifierNamer::getValueName(llvm::Value &Val, const char *prefix,
                                         unsigned int &id) {
  Buf.clear();
  llvm::raw_svector_ostream OS(Buf);
  if (Val.hasName() && !SAContext::isKeyword(Val.getName())) {
    if (std::isdigit(Val.getName().front())) {
      OS << "_";
    }
    OS << Val.getName();
    escapeBuf();

    if (isAllUnderline()) {
      // not a useful name
      Buf.clear();
    }
  }
  if (Buf.empty()) {
    OS << prefix << id++;
  }
  return OS.str();
}

llvm::StringRef IdentifierNamer::getTypeName(llvm::StructType &Ty,
                                        const char *prefix, unsigned int &id) {
  Buf.clear();
  llvm::raw_svector_ostream OS(Buf);
  if (Ty.hasName() && !SAContext::isKeyword(Ty.getName())) {
    OS << Ty.getName();
    escapeBuf();
  } else {
    OS << prefix << id++;
  }
  return OS.str();
}

} // namespace notdec::llvm2c
