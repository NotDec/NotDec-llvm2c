#ifndef _NOTDEC_BACKEND_TYPEMANAGER_H_
#define _NOTDEC_BACKEND_TYPEMANAGER_H_

#include <clang/AST/ASTContext.h>
#include <clang/AST/Decl.h>
#include <clang/AST/DeclBase.h>
#include <clang/AST/DeclTemplate.h>
#include <clang/AST/Type.h>
#include <clang/Frontend/ASTUnit.h>
#include <cstdint>
#include <map>
#include <optional>
#include <set>
#include <string>
#include <vector>

#include <llvm/IR/Function.h>

#include "ASTManager.h"
#include "Interface.h"
#include "notdec-backends/Core/HType.h"
#include "notdec-backends/Core/CodegenDiagnostics.h"

namespace notdec::llvm2c {

// remove all array types within.
clang::QualType removeArrayType(clang::ASTContext &Ctx, clang::QualType Ty);
clang::QualType toLValueType(clang::ASTContext &Ctx, clang::QualType Ty);

class ClangTypeResult;

struct ExternalDeclPrototypePlan {
  bool ApplyReturnType = false;
  clang::QualType ReturnType;
  bool ApplyFixedParams = false;
  std::vector<clang::QualType> FixedParamTypes;
  // Per-fixed-parameter overrides indexed by LLVM formal index.  Empty means
  // no per-parameter override; null entries keep the default getParamType.
  std::vector<clang::QualType> ParamTypeOverrides;
};

// Shared static safety guard for ExternalDeclPrototypeOverride application.
// TypeBuilder::visitFunctionType and SAContext::createDecls must both use this
// exact plan so the FunctionProtoType parameter list and the declared
// ParmVarDecl list stay identical.
ExternalDeclPrototypePlan
planExternalDeclPrototype(llvm::Function &F, ClangTypeResult &CT,
                          clang::ASTContext &Ctx, CodegenDiagnostics *Diag);

// 1) Covert HType to Clang type. 2) maintain additional infos for Clang Decls.
class ClangTypeResult {
  std::shared_ptr<HTypeResult> Result;
  std::shared_ptr<ASTManager> AM;
  clang::ASTContext &Ctx;
  bool createNonFreeStandingStruct = false;

  // if not expandMemory, MemoryVar stores memory var with ElaboratedType;
  // if expandMemory, find globals in ast::FieldDecl's ASTDecl.
  bool expandMemory = true;
  clang::VarDecl *MemoryVar = nullptr;

  std::map<HType *, clang::QualType> TypeMap;
  // map from clang struct/union/typedef decl to ast decl.
  std::map<clang::Decl *, ast::TypedDecl *> DeclMap;
  // map from field decl to ast field decl. For globals, may map VarDecl to ast
  // FieldDecl
  std::map<clang::Decl *, const ast::FieldDecl *> FieldDeclMap;
  // Some recovered fields form by-value aggregate cycles. Clang cannot lay
  // those records out, so their internal AST field type is a pointer while the
  // printer uses this original aggregate spelling to show the recovered shape.
  std::map<clang::FieldDecl *, std::string> ForcedFieldTypeStrings;
  CodegenDiagnostics *Diag = nullptr;
  // Original HType fields that participate in a direct by-value aggregate
  // cycle.
  std::set<const ast::FieldDecl *> CyclicByValueFields;
  bool HasAnalyzedByValueCycles = false;
  clang::ClassTemplateDecl *DualPointerTemplateDecl = nullptr;

  clang::Decl *getDecl(ast::TypedDecl *Decl) {
    return static_cast<clang::Decl *>(Decl->getASTDecl());
  }
  clang::QualType convertType(HType *T);
  clang::ClassTemplateDecl *getOrCreateDualPointerTemplateDecl();
  clang::QualType convertDualPointerTemplateType(const ast::DualPointerType *T);
  clang::QualType convertTypeL(HType *T) {
    return toLValueType(Ctx, convertType(T));
  }
  void analyzeByValueAggregateCycles();
  bool isCyclicByValueField(const ast::FieldDecl &Field);
  ast::TypedDecl *getDirectAggregateFieldValueDecl(HType *StorageTy);
  std::string formatAggregateDeclType(ast::TypedDecl *Decl);
  // C11 匿名 struct/union 成员会提升到外层 record 作用域。这里返回 union
  // 实际可访问的字段及其恢复偏移：普通成员，以及匿名包装 struct 内的实际
  // 成员（跳过 implicit 承载字段和包装 padding 字段）。偏移来自 FieldDeclMap，
  // 用于区分位于 union 基址（Start == 0）的可访问成员与带前导 padding 的
  // 非零偏移成员。
  struct UnionAccessibleField {
    clang::FieldDecl *Field;
    int64_t Start;
  };
  std::vector<UnionAccessibleField>
  getUnionAccessibleFields(clang::RecordDecl *Decl);
  // 为 C 布局合成、不对应恢复 HType 真实字段的成员（前导 padding、匿名包装
  // 承载 implicit 字段等）。consumer 按字段遍历时需跳过或安全降级。
  std::set<const clang::FieldDecl *> SyntheticFields;

  // map from struct/union decl to its users
  std::map<ast::TypedDecl *, std::set<ast::TypedDecl *>> DeclUsage;
  std::map<ast::TypedDecl *, std::set<ExtValuePtr>> ValueUsage;

public:
  void calcUseRelation();

public:
  ClangTypeResult(std::shared_ptr<HTypeResult> Result,
                  std::shared_ptr<ASTManager> AM)
      : Result(Result), AM(AM), Ctx(AM->getASTContext()) {}

  std::shared_ptr<ASTManager> getASTManager() { return AM; }
  bool hasType(ExtValuePtr Val);
  clang::QualType getType(ExtValuePtr Val);
  const ExternalDeclPrototypeOverride *
  getExternalDeclPrototypeOverride(const llvm::Function *F) const {
    if (!Result || F == nullptr) {
      return nullptr;
    }
    auto It = Result->ExternalDeclPrototypes.find(F);
    return It == Result->ExternalDeclPrototypes.end() ? nullptr : &It->second;
  }
  clang::QualType convertExternalPrototypeType(HType *T) {
    return T == nullptr ? clang::QualType() : convertType(T);
  }
  void writeValueCTypes(llvm::StringRef Path);

  clang::RecordDecl *convertUnion(ast::UnionDecl *UD);
  clang::RecordDecl *convertStruct(ast::RecordDecl *RD, bool isMemory = false);

  // 可选。字段类型与恢复字节范围不一致时的降级会记录在这里。
  void setDiagnostics(CodegenDiagnostics *D) { Diag = D; }
  // 把字段类型调整成与恢复出来的字节范围等宽：布局是硬约束，类型只是表达。
  clang::QualType fitFieldType(clang::QualType QT, int64_t SizeBytes,
                               llvm::StringRef FieldName,
                               llvm::StringRef OwnerName);

  void declareDecls();
  void defineDecls();
  // returns true if this type can be embedded.
  bool isNonFreeStanding(ast::TypedDecl *Decl) {
    if (Decl == Result->MemoryDecl) {
      return false;
    }
    unsigned UsageCount = 0;
    if (DeclUsage.count(Decl)) {
      UsageCount += DeclUsage.at(Decl).size();
    }
    if (ValueUsage.count(Decl)) {
      UsageCount += ValueUsage.at(Decl).size();
    }
    return UsageCount <= 1;
  }
  void createMemoryDecls();

  llvm::Expected<int64_t> getTypeSize(const clang::Type *Ty);
  llvm::Expected<int64_t> getTypeSize(QualType Ty) {
    return getTypeSize(Ty.getTypePtr());
  }

  llvm::Expected<int64_t> getTypeSizeInChars(const clang::Type *Ty);
  llvm::Expected<int64_t> getTypeSizeInChars(QualType Ty) {
    return getTypeSizeInChars(Ty.getTypePtr());
  }
  clang::Expr *handlePtrAdd(clang::Expr *Val, clang::Expr *Index);
  // If the add cannot be handled properly, return nullptr. Quiet suppresses
  // fallback warnings/dumps used by opportunistic structured GEP lowering.
  clang::Expr *tryHandlePtrAdd(clang::Expr *Val, clang::Expr *Index,
                               bool Quiet = false);
  std::vector<clang::Expr *> tryAddZero(clang::Expr *Val);
  clang::Expr *getGlobal(int64_t Offset);
  clang::Expr *gepCast(clang::Expr *Val, clang::QualType To);
  static bool isTypeCompatible(clang::ASTContext &Ctx, clang::QualType From, clang::QualType To, bool canDecay = true);

  // For array type, we may modify decl's type
  clang::Expr *decodeInitializer(std::variant<QualType, ValueDecl *> DeclOrTy,
                                 BytesManager &Bytes);
  void increaseArraySize(ValueDecl *Decl, int64_t Size);

  std::string getComment(clang::Decl *Decl) {
    auto It = DeclMap.find(Decl);
    if (It != DeclMap.end()) {
      return It->second->getComment();
    }
    auto It2 = FieldDeclMap.find(Decl);
    if (It2 != FieldDeclMap.end()) {
      return It2->second->Comment;
    }
    return "";
  }
  std::optional<std::string> getForcedFieldTypeString(clang::FieldDecl *Decl) {
    auto It = ForcedFieldTypeStrings.find(Decl);
    if (It == ForcedFieldTypeStrings.end()) {
      return std::nullopt;
    }
    return It->second;
  }
  // 判断 clang record 是否来自恢复的 HType 结果（定义已登记到 DeclMap）。
  bool isRecoveredRecord(const clang::RecordDecl *Decl) const;
  // FieldDecl 是否对应一个真实的 HType 字段。
  bool isMappedField(const clang::FieldDecl *Field) const;
  // 是否为 convertStruct/convertUnion 为维持 C 布局插入的合成字段。
  bool isSyntheticField(const clang::FieldDecl *Field) const;
  // 是否为恢复字段中标记为 padding 的成员（仍映射在 FieldDeclMap 中）。
  bool isPaddingField(const clang::FieldDecl *Field) const;
};

std::optional<int64_t> getIntValue(clang::Expr *Index);

} // namespace notdec::llvm2c

#endif
