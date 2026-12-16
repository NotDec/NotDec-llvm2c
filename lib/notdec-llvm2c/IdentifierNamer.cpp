// IdentifierNamer：给 IR 值/类型生成 C 标识符（去重、转义、按前缀编号）。
//
// 从 StructuralAnalysis.cpp 拆出来的，纯字符串逻辑，单独一个 TU 便于测试。

#include <cctype>

#include <clang/AST/Type.h>
#include <llvm/ADT/SmallString.h>
#include <llvm/IR/Argument.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/Instruction.h>
#include <llvm/IR/Value.h>
#include <llvm/Support/raw_ostream.h>

#include "notdec-llvm2c/StructuralAnalysis.h"

namespace notdec::llvm2c {

namespace {

bool isDigitChar(char C) {
  return std::isdigit(static_cast<unsigned char>(C)) != 0;
}

bool isHexDigitChar(char C) {
  return std::isxdigit(static_cast<unsigned char>(C)) != 0;
}

bool allCharsAreDigits(llvm::StringRef S) {
  if (S.empty()) {
    return false;
  }
  for (char C : S) {
    if (!isDigitChar(C)) {
      return false;
    }
  }
  return true;
}

// Escape an IR value name into a legal C identifier, matching the historical
// IdentifierNamer behavior. Returns false for unnamed / keyword / all-'_'
// values that must fall back to a generated name.
bool formatIRName(llvm::StringRef Raw, llvm::SmallVectorImpl<char> &Out) {
  Out.clear();
  if (Raw.empty() || SAContext::isKeyword(Raw)) {
    return false;
  }
  for (char C : Raw) {
    unsigned char UC = static_cast<unsigned char>(C);
    Out.push_back((std::isalnum(UC) || C == '_') ? C : '_');
  }
  bool HasContent = false;
  for (char C : Out) {
    if (C != '_') {
      HasContent = true;
      break;
    }
  }
  if (!HasContent) {
    Out.clear();
    return false;
  }
  if (isDigitChar(Raw.front())) {
    Out.insert(Out.begin(), '_');
  }
  return true;
}

bool isUsableRawName(llvm::StringRef Raw) {
  if (Raw.empty() || SAContext::isKeyword(Raw)) {
    return false;
  }
  for (char C : Raw) {
    if (C != '_') {
      return true;
    }
  }
  return false;
}

bool isRegisterToken(llvm::StringRef Name) {
  static const char *const FixedRegisters[] = {
      "RAX", "RBX", "RCX", "RDX", "RSI", "RDI", "RBP", "RSP",
      "R8",  "R9",  "R10", "R11", "R12", "R13", "R14", "R15",
      "EAX", "EBX", "ECX", "EDX", "ESI", "EDI", "SP",  "LR",
      "FP",
  };
  for (const char *Reg : FixedRegisters) {
    if (Name == Reg) {
      return true;
    }
  }
  if (Name.starts_with("XMM")) {
    return allCharsAreDigits(Name.drop_front(3));
  }
  if (Name.starts_with("X")) {
    return allCharsAreDigits(Name.drop_front(1));
  }
  if (Name.starts_with("W")) {
    return allCharsAreDigits(Name.drop_front(1));
  }
  return false;
}

// Does Name start with one of the register tokens followed by '.' or '_' and
// the optional Rest prefix? e.g. RDI.arg, RBP.coalesced_ssa, R13_range_summary.
bool hasRegisterPrefix(llvm::StringRef Name, llvm::StringRef RestPrefix) {
  std::size_t Pos = Name.find_first_of("._");
  if (Pos == llvm::StringRef::npos || Pos == 0) {
    return false;
  }
  if (!isRegisterToken(Name.substr(0, Pos))) {
    return false;
  }
  if (RestPrefix.empty()) {
    return true;
  }
  return Name.substr(Pos + 1).starts_with(RestPrefix);
}

bool isArgNoiseName(llvm::StringRef Name) {
  return hasRegisterPrefix(Name, "arg");
}

bool startsWithHexUnderscore(llvm::StringRef Name, llvm::StringRef Prefix) {
  if (!Name.starts_with(Prefix)) {
    return false;
  }
  llvm::StringRef Rest = Name.drop_front(Prefix.size());
  std::size_t I = 0;
  while (I < Rest.size() && isHexDigitChar(Rest[I])) {
    ++I;
  }
  return I > 0 && I < Rest.size() && Rest[I] == '_';
}

bool isTempNoiseName(llvm::StringRef Name) {
  // P-code varnode names: unique_<hex>_*, ram_<hex>_*.
  if (startsWithHexUnderscore(Name, "unique_") ||
      startsWithHexUnderscore(Name, "ram_")) {
    return true;
  }
  // LLVM register SSA / reg2mem / phi / frame-pointer artifacts.
  if (Name.contains("range_summary_ssa") ||
      Name.contains("coalesced_ssa") ||
      Name.contains(".reg2mem") || Name.contains("_reg2mem")) {
    return true;
  }
  if (Name.starts_with("notdec.phi") || Name.starts_with("notdec_phi") ||
      Name.starts_with("notdec.ram_ptr") ||
      Name.starts_with("notdec_ram_ptr")) {
    return true;
  }
  // bin2llvm 生成 `%notdec_stack.native`（C 输出会转义为
  // notdec_stack_native）。手写 IR/回归测试中的下划线全名被当作语义名保留。
  if (Name.starts_with("notdec_stack.native") ||
      Name.starts_with("notdec_stack_native_ptr")) {
    return true;
  }
  // 寄存器派生临时值，如 RDI.arg.wide、RAX.coalesced_edge.zext、
  // ZMM0.partial_range。
  if (hasRegisterPrefix(Name, "") || Name.contains("partial_range")) {
    return true;
  }
  return false;
}

bool isCharBuiltinType(clang::QualType Ty) {
  if (Ty.isNull()) {
    return false;
  }
  clang::QualType Canon = Ty->getCanonicalTypeInternal().getUnqualifiedType();
  const auto *BT = Canon->getAs<clang::BuiltinType>();
  if (BT == nullptr) {
    return false;
  }
  switch (BT->getKind()) {
  case clang::BuiltinType::Char_S:
  case clang::BuiltinType::Char_U:
  case clang::BuiltinType::SChar:
  case clang::BuiltinType::UChar:
    return true;
  default:
    return false;
  }
}

} // namespace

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
  if (formatIRName(Val.getName(), Buf)) {
    return Buf.str();
  }
  Buf.clear();
  llvm::raw_svector_ostream OS(Buf);
  OS << prefix << id++;
  return OS.str();
}

llvm::StringRef IdentifierNamer::getShortName(const char *Prefix,
                                              unsigned int &Counter) {
  for (;;) {
    Buf.clear();
    llvm::raw_svector_ostream OS(Buf);
    OS << Prefix << Counter++;
    llvm::StringRef Candidate = Buf.str();
    if (!UsedNames.contains(Candidate)) {
      UsedNames.insert(Candidate);
      return Candidate;
    }
  }
}

llvm::StringRef IdentifierNamer::getArgName(llvm::Value &Val) {
  if (PreserveIRNames) {
    return getValueName(Val, "arg_", ArgCount);
  }
  if (isUsableRawName(Val.getName()) && !isArgNoiseName(Val.getName())) {
    llvm::StringRef Name = getValueName(Val, "arg_", ArgCount);
    UsedNames.insert(Name);
    return Name;
  }

  unsigned Index = ArgCount;
  if (auto *Arg = llvm::dyn_cast<llvm::Argument>(&Val)) {
    Index = Arg->getArgNo();
  }
  ++ArgCount;
  unsigned Suffix = 0;
  for (;;) {
    Buf.clear();
    llvm::raw_svector_ostream OS(Buf);
    OS << "arg" << Index;
    if (Suffix != 0) {
      OS << "_" << Suffix;
    }
    llvm::StringRef Candidate = Buf.str();
    if (!UsedNames.contains(Candidate)) {
      UsedNames.insert(Candidate);
      return Candidate;
    }
    ++Suffix;
  }
}

llvm::StringRef IdentifierNamer::getTempName(llvm::Value &Val,
                                             clang::QualType Ty) {
  if (PreserveIRNames) {
    return getValueName(Val, "temp_", TempCount);
  }
  if (isUsableRawName(Val.getName()) && !isTempNoiseName(Val.getName())) {
    llvm::StringRef Name = getValueName(Val, "temp_", TempCount);
    UsedNames.insert(Name);
    return Name;
  }

  const char *Prefix = "v";
  unsigned int *Counter = &ScalarCount;
  if (!Ty.isNull()) {
    clang::QualType Canon = Ty->getCanonicalTypeInternal();
    const clang::Type *CT = Canon.getTypePtr();
    if (CT->isArrayType() || CT->isRecordType()) {
      Prefix = "buf";
      Counter = &BufCount;
    } else if (CT->isPointerType()) {
      if (isCharBuiltinType(CT->getPointeeType())) {
        Prefix = "s";
        Counter = &CharPtrCount;
      } else {
        Prefix = "p";
        Counter = &PtrCount;
      }
    } else if (CT->isFloatingType()) {
      Prefix = "f";
      Counter = &FloatCount;
    }
  }
  return getShortName(Prefix, *Counter);
}

void IdentifierNamer::reserveFunctionNames(llvm::Function &F) {
  auto Reserve = [&](llvm::Value &Val, bool IsArg) {
    llvm::StringRef Raw = Val.getName();
    if (!isUsableRawName(Raw)) {
      return;
    }
    if (IsArg ? isArgNoiseName(Raw) : isTempNoiseName(Raw)) {
      return;
    }
    llvm::SmallString<128> Escaped;
    if (formatIRName(Raw, Escaped)) {
      UsedNames.insert(Escaped);
    }
  };
  for (llvm::Argument &Arg : F.args()) {
    Reserve(Arg, /*IsArg=*/true);
  }
  for (llvm::BasicBlock &BB : F) {
    for (llvm::Instruction &Inst : BB) {
      Reserve(Inst, /*IsArg=*/false);
    }
  }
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
