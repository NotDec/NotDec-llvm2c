// IdentifierNamer：给 IR 值/类型生成 C 标识符（去重、转义、按前缀编号）。
//
// 从 StructuralAnalysis.cpp 拆出来的，纯字符串逻辑，单独一个 TU 便于测试。

#include <cctype>
#include <climits>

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

void IdentifierNamer::resetFunctionOverrideState() {
  SemanticNames.clear();
  ActualUsedNames.clear();
  ClaimedOverrideTargets.clear();
  ReservedOverrideTargets.clear();
  CurrentOverrides = nullptr;
  if (!CurrentFunctionName.empty()) {
    auto It = LocalNameOverrides.find(CurrentFunctionName);
    if (It != LocalNameOverrides.end()) {
      CurrentOverrides = &It->second;
    }
  }
  if (CurrentOverrides != nullptr) {
    for (const auto &Entry : *CurrentOverrides) {
      if (!Entry.second.empty()) {
        ReservedOverrideTargets.insert(Entry.second);
      }
    }
  }
}

void IdentifierNamer::setLocalNameOverrides(
    const std::map<std::string, std::map<std::string, std::string>> &Overrides,
    std::shared_ptr<std::vector<LocalNameOverrideEvent>> Events) {
  LocalNameOverrides = Overrides;
  LocalNameOverrideEvents = std::move(Events);
  resetFunctionOverrideState();
}

void IdentifierNamer::setCurrentFunction(llvm::StringRef Name) {
  CurrentFunctionName = Name.str();
  resetFunctionOverrideState();
}

std::string IdentifierNamer::makeUniqueActualName(const std::string &Base) {
  auto IsFree = [&](llvm::StringRef Candidate) {
    std::string Name = Candidate.str();
    return !UsedNames.contains(Candidate) &&
           ActualUsedNames.count(Name) == 0 &&
           ReservedOverrideTargets.count(Name) == 0 &&
           SemanticNames.count(Name) == 0;
  };
  if (IsFree(Base)) {
    return Base;
  }
  // 自动短名（v0/p0/arg0/arg1_2 等）沿同一前缀探测下一个编号，避免与覆盖
  // 目标或已占用名冲突；其他名字退回 _1/_2 后缀。
  std::size_t Pos = Base.size();
  while (Pos > 0 && isDigitChar(Base[Pos - 1])) {
    --Pos;
  }
  if (Pos > 0 && Pos < Base.size()) {
    unsigned long long Start = 0;
    bool Overflow = false;
    for (std::size_t I = Pos; I < Base.size(); ++I) {
      unsigned D = static_cast<unsigned>(Base[I] - '0');
      if (Start > (ULLONG_MAX - D) / 10) {
        Overflow = true;
        break;
      }
      Start = Start * 10 + D;
    }
    if (!Overflow) {
      for (unsigned long long N = Start + 1; N != 0; ++N) {
        std::string Candidate = Base.substr(0, Pos) + std::to_string(N);
        if (IsFree(Candidate)) {
          return Candidate;
        }
      }
    }
  }
  for (unsigned Suffix = 1;; ++Suffix) {
    std::string Candidate = Base + "_" + std::to_string(Suffix);
    if (IsFree(Candidate)) {
      return Candidate;
    }
  }
}

std::string IdentifierNamer::finalizeLocalName(const std::string &DefaultName,
                                               bool FixedName) {
  if (FixedName) {
    SemanticNames.insert(DefaultName);
  }
  if (CurrentOverrides != nullptr) {
    auto It = CurrentOverrides->find(DefaultName);
    if (It != CurrentOverrides->end()) {
      const std::string Target = It->second;
      bool Applied = true;
      std::string Reason;
      if (Target.empty()) {
        Applied = false;
        Reason = "target name is empty";
      } else if (Target != DefaultName &&
                 SemanticNames.count(Target) != 0) {
        Applied = false;
        Reason = "target name '" + Target +
                 "' collides with an existing semantic name in function '" +
                 CurrentFunctionName + "'";
      } else {
        auto Claim = ClaimedOverrideTargets.find(Target);
        if (Claim != ClaimedOverrideTargets.end() &&
            Claim->second != DefaultName) {
          Applied = false;
          Reason = "target name '" + Target +
                   "' is already targeted by the local override for '" +
                   Claim->second + "'";
        } else if (ActualUsedNames.count(Target) != 0) {
          Applied = false;
          Reason = "target name '" + Target +
                   "' is already used by another variable in function '" +
                   CurrentFunctionName + "'";
        }
      }
      if (LocalNameOverrideEvents != nullptr) {
        bool Recorded = false;
        for (const LocalNameOverrideEvent &Event : *LocalNameOverrideEvents) {
          if (Event.Function == CurrentFunctionName &&
              Event.DefaultName == DefaultName) {
            Recorded = true;
            break;
          }
        }
        if (!Recorded) {
          LocalNameOverrideEvents->push_back(LocalNameOverrideEvent{
              CurrentFunctionName, DefaultName, Target, Applied, Reason});
        }
      }
      if (Applied) {
        ActualUsedNames.insert(Target);
        ClaimedOverrideTargets[Target] = DefaultName;
        return Target;
      }
      // 冲突拒绝这次覆盖，保留默认名；若默认名本身已被其他覆盖目标/变量占用，
      // 再退到同前缀的下一个可用名，保证不产生重定义。
      std::string Actual = DefaultName;
      if (ActualUsedNames.count(Actual) != 0 ||
          (!FixedName && ReservedOverrideTargets.count(Actual) != 0)) {
        Actual = makeUniqueActualName(DefaultName);
      }
      ActualUsedNames.insert(Actual);
      return Actual;
    }
  }
  std::string Actual = DefaultName;
  if (ActualUsedNames.count(Actual) != 0 ||
      (!FixedName && ReservedOverrideTargets.count(Actual) != 0)) {
    Actual = makeUniqueActualName(DefaultName);
  }
  ActualUsedNames.insert(Actual);
  return Actual;
}

llvm::StringRef IdentifierNamer::getArgName(llvm::Value &Val) {
  std::string Default;
  bool FixedName = false;
  if (PreserveIRNames) {
    Default = getValueName(Val, "arg_", ArgCount).str();
    FixedName = true;
  } else if (isUsableRawName(Val.getName()) &&
             !isArgNoiseName(Val.getName())) {
    Default = getValueName(Val, "arg_", ArgCount).str();
    UsedNames.insert(Default);
    FixedName = true;
  } else {
    unsigned Index = ArgCount;
    if (auto *Arg = llvm::dyn_cast<llvm::Argument>(&Val)) {
      Index = Arg->getArgNo();
    }
    ++ArgCount;
    unsigned Suffix = 0;
    for (;;) {
      llvm::SmallString<128> CandidateBuf;
      llvm::raw_svector_ostream OS(CandidateBuf);
      OS << "arg" << Index;
      if (Suffix != 0) {
        OS << "_" << Suffix;
      }
      llvm::StringRef Candidate = OS.str();
      if (!UsedNames.contains(Candidate)) {
        UsedNames.insert(Candidate);
        Default = Candidate.str();
        break;
      }
      ++Suffix;
    }
  }
  std::string Actual = finalizeLocalName(Default, FixedName);
  Buf.clear();
  Buf.append(Actual);
  return Buf.str();
}

llvm::StringRef IdentifierNamer::getTempName(llvm::Value &Val,
                                             clang::QualType Ty) {
  std::string Default;
  bool FixedName = false;
  if (PreserveIRNames) {
    Default = getValueName(Val, "temp_", TempCount).str();
    FixedName = true;
  } else if (isUsableRawName(Val.getName()) &&
             !isTempNoiseName(Val.getName())) {
    Default = getValueName(Val, "temp_", TempCount).str();
    UsedNames.insert(Default);
    FixedName = true;
  } else {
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
    Default = getShortName(Prefix, *Counter).str();
  }
  std::string Actual = finalizeLocalName(Default, FixedName);
  Buf.clear();
  Buf.append(Actual);
  return Buf.str();
}

void IdentifierNamer::reserveFunctionNames(llvm::Function &F) {
  setCurrentFunction(F.getName());
  auto Reserve = [&](llvm::Value &Val, bool IsArg) {
    llvm::StringRef Raw = Val.getName();
    if (PreserveIRNames) {
      llvm::SmallString<128> Escaped;
      if (formatIRName(Raw, Escaped)) {
        SemanticNames.insert(Escaped.str().str());
      }
      return;
    }
    if (!isUsableRawName(Raw)) {
      return;
    }
    if (IsArg ? isArgNoiseName(Raw) : isTempNoiseName(Raw)) {
      return;
    }
    llvm::SmallString<128> Escaped;
    if (formatIRName(Raw, Escaped)) {
      UsedNames.insert(Escaped);
      SemanticNames.insert(Escaped.str().str());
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
