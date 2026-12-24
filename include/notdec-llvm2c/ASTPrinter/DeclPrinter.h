
#ifndef _NOTDEC_DECLPRINTER_H_
#define _NOTDEC_DECLPRINTER_H_

#include "notdec-backends/Core/StructManager.h"
#include <clang/AST/DeclVisitor.h>
#include <clang/AST/DeclTemplate.h>
#include <clang/AST/Type.h>
#include <llvm/Support/raw_ostream.h>
#include <algorithm>
#include <map>
#include <optional>
#include <set>
#include <string>

namespace notdec::llvm2c {

using namespace clang;
class ClangTypeResult;

// Auto-generated layout record names (struct_<n>/union_<n>/Us_<n>) are
// printed without a tag when inlined. User-renamed records keep their
// semantic tag name instead, e.g. `struct main_stack_frame { ... } stack;`.
inline bool isAutoAnonRecordName(const std::string &Name) {
  auto AllDigits = [](const std::string &S) {
    return !S.empty() &&
           std::all_of(S.begin(), S.end(),
                       [](unsigned char C) { return C >= '0' && C <= '9'; });
  };
  if (Name.rfind("struct_", 0) == 0)
    return AllDigits(Name.substr(7));
  if (Name.rfind("union_", 0) == 0)
    return AllDigits(Name.substr(6));
  if (Name.rfind("Us_", 0) == 0)
    return AllDigits(Name.substr(3));
  return false;
}

// If QT, after peeling only sugar that does not change how the type is
// written (paren/adjusted/attributed/etc.), is exactly a RecordType,
// return its decl. Pointer/array/function/typedef wrappers yield nullptr:
// those are not "direct value" uses eligible for anonymous inlining.
inline clang::RecordDecl *
getDirectRecordDecl(clang::QualType QT) {
  if (QT.isNull())
    return nullptr;
  const clang::Type *T = QT.getTypePtr();
  while (T != nullptr) {
    if (auto *RT = llvm::dyn_cast<clang::RecordType>(T))
      return RT->getDecl();
    if (auto *PT = llvm::dyn_cast<clang::ParenType>(T)) {
      T = PT->getInnerType().getTypePtr();
      continue;
    }
    if (auto *AT = llvm::dyn_cast<clang::AdjustedType>(T)) {
      T = AT->getAdjustedType().getTypePtr();
      continue;
    }
    if (auto *AT = llvm::dyn_cast<clang::AttributedType>(T)) {
      T = AT->getModifiedType().getTypePtr();
      continue;
    }
    if (auto *BT = llvm::dyn_cast<clang::BoundsAttributedType>(T)) {
      T = BT->desugar().getTypePtr();
      continue;
    }
    if (auto *BTF = llvm::dyn_cast<clang::BTFTagAttributedType>(T)) {
      T = BTF->getWrappedType().getTypePtr();
      continue;
    }
    if (auto *MQT = llvm::dyn_cast<clang::MacroQualifiedType>(T)) {
      T = MQT->getUnderlyingType().getTypePtr();
      continue;
    }
    return nullptr;
  }
  return nullptr;
}

struct MyPrintingPolicy {
  bool AllowGroupedDecl = true; // TODO
  bool MSVCIntSuffix = false;
};

class DeclPrinter : public DeclVisitor<DeclPrinter> {
  raw_ostream &Out;
  const ASTContext &Context;
  const clang::PrintingPolicy &Policy;
  unsigned Indentation;
  MyPrintingPolicy MyPolicy;
  std::shared_ptr<ClangTypeResult> CT;
  // B3b: records (by name) whose sole use is a direct var/field host and
  // which are printed inline at that host (auto-named records as
  // `struct { ... }`, semantic stack-frame names as `struct <Name> { ... }`).
  // The map values are the complete definitions to print. Set by
  // ASTManager::print via setInlineAnonRecords before printing.
  std::map<std::string, clang::RecordDecl *> InlineAnonRecords;
  std::set<std::string> InlineAnonInProgress;

  raw_ostream &Indent() { return Indent(Indentation); }
  raw_ostream &Indent(unsigned Indentation);
  void ProcessDeclGroup(SmallVectorImpl<Decl *> &Decls);

public:
  DeclPrinter(raw_ostream &Out, const PrintingPolicy &Policy,
              const ASTContext &Context, unsigned Indentation = 2,
              MyPrintingPolicy P2 = MyPrintingPolicy(),
              std::shared_ptr<ClangTypeResult> CT = nullptr)
      : Out(Out), Context(Context), Policy(Policy), Indentation(Indentation),
        MyPolicy(P2), CT(CT) {}

  void setInlineAnonRecords(
      const std::map<std::string, clang::RecordDecl *> &Records) {
    InlineAnonRecords = Records;
  }
  const std::map<std::string, clang::RecordDecl *> &
  getInlineAnonRecords() const {
    return InlineAnonRecords;
  }
  bool hasInlineAnonRecord(llvm::StringRef Name) const {
    return InlineAnonRecords.find(Name.str()) != InlineAnonRecords.end();
  }
  clang::RecordDecl *
  getInlineAnonRecordDef(llvm::StringRef Name) const {
    auto It = InlineAnonRecords.find(Name.str());
    return It == InlineAnonRecords.end() ? nullptr : It->second;
  }
  // The complete inline definition for QT's direct record, if any.
  clang::RecordDecl *getInlineAnonRecordDefForType(clang::QualType QT) const {
    clang::RecordDecl *Direct = getDirectRecordDecl(QT);
    return Direct ? getInlineAnonRecordDef(Direct->getNameAsString())
                  : nullptr;
  }
  bool isInlineAnonVarDecl(clang::VarDecl *D) const {
    return D != nullptr && !llvm::isa<clang::ParmVarDecl>(D) &&
           getInlineAnonRecordDefForType(D->getType()) != nullptr;
  }
  const clang::PrintingPolicy &getPrintingPolicy() const { return Policy; }
  const clang::ASTContext &getASTContextRef() const { return Context; }
  MyPrintingPolicy getMyPrintingPolicy() const { return MyPolicy; }
  std::shared_ptr<ClangTypeResult> getClangTypeResult() const { return CT; }
  std::optional<std::string>
  getForcedFieldTypeString(clang::FieldDecl *D) const;
  // Print a complete definition recursively inlining nested inline-anon
  // fields. Auto-generated names print without a tag (`struct { ... }`);
  // user-renamed stack-frame records keep their semantic tag name.
  void printAnonymousRecordDecl(clang::RecordDecl *Def);

  void printDeclComments(Decl *D);
  void VisitDeclContext(DeclContext *DC, bool Indent = true, std::function<bool(Decl*)> Filter = nullptr);

  void VisitTranslationUnitDecl(TranslationUnitDecl *D);
  void VisitClassTemplateDecl(ClassTemplateDecl *D);
  void VisitTemplateTypeParmDecl(TemplateTypeParmDecl *D);
  void VisitTypedefDecl(TypedefDecl *D);
  // void VisitTypeAliasDecl(TypeAliasDecl *D);
  void VisitEnumDecl(EnumDecl *D);
  void VisitRecordDecl(RecordDecl *D);
  void VisitEnumConstantDecl(EnumConstantDecl *D);
  void VisitEmptyDecl(EmptyDecl *D);
  void VisitFunctionDecl(FunctionDecl *D);
  // void VisitFriendDecl(FriendDecl *D);
  void VisitFieldDecl(FieldDecl *D);
  void VisitVarDecl(VarDecl *D);
  void VisitLabelDecl(LabelDecl *D);
  void VisitParmVarDecl(ParmVarDecl *D);

  void prettyPrintAttributes(Decl *D);
  void prettyPrintPragmas(Decl *D);
  void printDeclType(QualType T, StringRef DeclName, bool Pack = false);
};

} // namespace notdec::llvm2c

#endif
