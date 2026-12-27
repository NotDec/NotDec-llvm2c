#ifndef _NOTDEC_BACKEND_STRUCTURAL_H_
#define _NOTDEC_BACKEND_STRUCTURAL_H_

#include <cassert>
#include <cstddef>
#include <llvm/IR/Instructions.h>
#include <map>
#include <memory>
#include <optional>
#include <set>
#include <utility>
#include <vector>

#include <clang/AST/ASTContext.h>
#include <clang/AST/Decl.h>
#include <clang/AST/Expr.h>
#include <clang/AST/Stmt.h>
#include <clang/AST/Type.h>
#include <clang/Analysis/CFG.h>
#include <clang/Basic/LLVM.h>
#include <clang/Basic/LangOptions.h>
#include <clang/Basic/SourceLocation.h>
#include <clang/Basic/Specifiers.h>
#include <clang/Tooling/Tooling.h>
#include <llvm/ADT/BitVector.h>
#include <llvm/ADT/SmallVector.h>
#include <llvm/ADT/StringRef.h>
#include <llvm/ADT/StringSet.h>
#include <llvm/IR/BasicBlock.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/GlobalObject.h>
#include <llvm/IR/GlobalVariable.h>
#include <llvm/IR/InstVisitor.h>
#include <llvm/IR/InstrTypes.h>
#include <llvm/IR/Instruction.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/PassManager.h>
#include <llvm/IR/Value.h>
#include <llvm/Support/Casting.h>
#include <llvm/Support/ErrorHandling.h>
#include <llvm/Support/raw_ostream.h>

#include "ASTManager.h"
#include "notdec-backends/Core/CodegenDiagnostics.h"
#include "notdec-llvm2c/CCodeTransform.h"
#include "notdec-llvm2c/CFG.h"
#include "notdec-llvm2c/Interface.h"
#include "notdec-llvm2c/StmtCFGPass.h"
#include "notdec-llvm2c/TypeManager.h"
#include "notdec-llvm2c/Utils.h"

namespace notdec::llvm2c {
class ExprBuilder;
class CFGBuilder;

void demoteSSAFixHT(llvm::Module &M, llvm::ModuleAnalysisManager &MAM,
                    HTypeResult &HT, const char *DebugDir);

// remove all array types within.
clang::QualType removeArrayType(clang::ASTContext &Ctx, clang::QualType Ty);
clang::QualType toLValueType(clang::ASTContext &Ctx, clang::QualType Ty);

inline bool isAddrOf(clang::Expr *E) {
  if (auto UO = llvm::dyn_cast<clang::UnaryOperator>(E)) {
    return UO->getOpcode() == clang::UO_AddrOf;
  }
  return false;
}

clang::DeclRefExpr *
makeDeclRefExpr(clang::ValueDecl *D,
                bool RefersToEnclosingVariableOrCapture = false);
struct IdentifierNamer {
  llvm::SmallString<128> Buf;
  unsigned int FuncCount = 0;
  unsigned int StructCount = 0;
  unsigned int GlobCount = 0;
  unsigned int TempCount = 0;
  unsigned int ArgCount = 0;
  // 短名规范化按恢复的 C 类型分类计数，每函数 clearFuncCount() 重置。
  unsigned int CharPtrCount = 0;
  unsigned int PtrCount = 0;
  unsigned int BufCount = 0;
  unsigned int FloatCount = 0;
  unsigned int ScalarCount = 0;
  // true 时保留 IR 原始名字（--preserve-ir-names 调试开关）。
  bool PreserveIRNames = false;
  // 当前函数内已占用的 C 标识符：语义名 + 已分配的自动短名。
  llvm::StringSet<> UsedNames;
  // 函数级局部名覆盖：函数名 -> {默认生成 C 名 -> 目标 C 名}。
  std::map<std::string, std::map<std::string, std::string>>
      LocalNameOverrides;
  // 可选事件收集器，记录实际命中的映射（含冲突拒绝原因）。
  std::shared_ptr<std::vector<LocalNameOverrideEvent>> LocalNameOverrideEvents;
  // 当前函数上下文。
  std::string CurrentFunctionName;
  const std::map<std::string, std::string> *CurrentOverrides = nullptr;
  // 预登记的目标新名：让其他未覆盖的自动短名避开它们。
  std::set<std::string> ReservedOverrideTargets;
  // 当前函数内可被原样使用的 IR 语义名（不含自动短名）。
  std::set<std::string> SemanticNames;
  // 已实际输出/占用的 C 名字（含覆盖目标与冲突回退名）。
  std::set<std::string> ActualUsedNames;
  // 已被接受的覆盖目标：目标名 -> 拥有它的默认 C 名。
  std::map<std::string, std::string> ClaimedOverrideTargets;

  void setPreserveIRNames(bool Preserve) { PreserveIRNames = Preserve; }
  bool preserveIRNames() const { return PreserveIRNames; }
  void setLocalNameOverrides(
      const std::map<std::string, std::map<std::string, std::string>>
          &Overrides,
      std::shared_ptr<std::vector<LocalNameOverrideEvent>> Events = nullptr);
  void setCurrentFunction(llvm::StringRef Name);

  llvm::StringRef getBlockName(llvm::BasicBlock &Val, unsigned int id) {
    return getValueName(Val, "block_", id);
  }
  llvm::StringRef getFuncName(llvm::Function &Val) {
    return getValueName(Val, "func_", FuncCount);
  }
  llvm::StringRef getGlobName(llvm::GlobalVariable &Val) {
    return getValueName(Val, "global_", GlobCount);
  }
  llvm::StringRef getStructName(llvm::StructType &Ty) {
    return getTypeName(Ty, "struct_", StructCount);
  }
  llvm::StringRef getTempName(llvm::Value &Val,
                              clang::QualType Ty = clang::QualType());
  llvm::StringRef getArgName(llvm::Value &Val);
  // 预登记函数内非噪声语义名，让自动短名避开它们。
  void reserveFunctionNames(llvm::Function &F);
  // clear arg count and temp count
  void clearFuncCount() {
    ArgCount = 0;
    TempCount = 0;
    CharPtrCount = 0;
    PtrCount = 0;
    BufCount = 0;
    FloatCount = 0;
    ScalarCount = 0;
    UsedNames.clear();
    resetFunctionOverrideState();
  }
  // Currently LLVM field has no name
  llvm::StringRef getFieldName(unsigned int id) {
    Buf.clear();
    llvm::raw_svector_ostream OS(Buf);
    OS << "field_" << id;
    return OS.str();
  }

protected:
  llvm::StringRef getTypeName(llvm::StructType &Ty, const char *prefix,
                              unsigned int &id);
  llvm::StringRef getValueName(llvm::Value &Val, const char *prefix,
                               unsigned int &id);
  llvm::StringRef getShortName(const char *Prefix, unsigned int &Counter);
  void resetFunctionOverrideState();
  std::string finalizeLocalName(const std::string &DefaultName,
                                bool FixedName);
  std::string makeUniqueActualName(const std::string &Base);
  void escapeBuf();
  bool isAllUnderline() {
    for (auto c : Buf) {
      if (c != '_') {
        return false;
      }
    }
    return true;
  }
};

template <class SetTy>
clang::IdentifierInfo *getNewIdentifierInfo(SetTy &Names,
                                            clang::IdentifierTable &Idents,
                                            llvm::StringRef Name) {
  llvm::SmallString<128> Buf;
  auto Iter = Names.find(Name);
  unsigned ID = 0;
  while (Iter != Names.end()) {
    // Already present: append a numeric suffix and try again.
    Iter = Names.find((Name + llvm::Twine(ID)).toStringRef(Buf));
    ++ID;
  }
  return &Idents.get(Name);
}

// clang::IdentifierInfo *getGlobalIdentifierInfo(clang::ASTContext &Ctx,
//                                                llvm::StringRef Name);

class SAContext;
class SAFuncContext;

class TypeBuilder {
  clang::ASTContext &Ctx;
  // For creating names for structs.
  IdentifierNamer *VN = nullptr;
  // Map from llvm struct type to clang RecordDecl type.
  std::map<llvm::Type *, clang::Decl *> typeMap;
  llvm::StringSet<> &Names;
  std::shared_ptr<ASTManager> AM;
  // 可为空。类型降级（无法表达的 IR 类型换成 char[N]/void）时记录原因，
  // 让调用方知道产物里哪一段是占位而不是真实恢复结果。
  CodegenDiagnostics *Diag = nullptr;

public:
  std::shared_ptr<ClangTypeResult> CT;
  llvm::DataLayout DL;

  void setDiagnostics(CodegenDiagnostics *D) { Diag = D; }
  CodegenDiagnostics *getDiagnostics() const { return Diag; }
  void reportTypeFallback(llvm::Type &Ty, llvm::StringRef Reason);

  auto getPointerSizeInBits() const { return DL.getPointerSizeInBits(); }

  std::vector<clang::Expr *> tryAddZero(clang::Expr *Val) {
    if (CT) {
      return CT->tryAddZero(Val);
    }
    return {};
  }
  llvm::Expected<int64_t> getTypeSize(const clang::Type *Ty) {
    if (CT) {
      return CT->getTypeSize(Ty);
    }
    return Ctx.getTypeSize(Ty);
  }
  llvm::Expected<int64_t> getTypeSize(QualType Ty) {
    return getTypeSize(Ty.getTypePtr());
  }
  llvm::Expected<int64_t> getTypeSizeInChars(const clang::Type *Ty) {
    if (CT) {
      return CT->getTypeSizeInChars(Ty);
    }
    return Ctx.getTypeSizeInChars(Ty).getQuantity();
  }
  llvm::Expected<int64_t> getTypeSizeInChars(QualType Ty) {
    return getTypeSizeInChars(Ty.getTypePtr());
  }

  TypeBuilder(clang::ASTContext &Ctx, IdentifierNamer &VN, llvm::StringSet<> &Names,
              std::shared_ptr<ASTManager> AM,
              std::shared_ptr<ClangTypeResult> CT, const llvm::DataLayout &DL)
      : Ctx(Ctx), VN(&VN), Names(Names), AM(AM), CT(CT), DL(DL) {}
  clang::QualType getHighType(ExtValuePtr Val) {
    clang::QualType Ret;
    if (CT != nullptr && CT->hasType(Val)) {
      Ret = CT->getType(Val);
      assert(!Ret.isNull() && "TypeBuilder.getHighType: Ret is null?");
    }
    return Ret;
  }
  clang::QualType getType(ExtValuePtr Val);
  clang::QualType getTypeL(ExtValuePtr Val) {
    return toLValueType(Ctx, getType(Val));
  }
  clang::QualType
  getFunctionType(llvm::Function &Func,
                  const clang::FunctionProtoType::ExtProtoInfo &EPI,
                  const ExternalDeclPrototypePlan *PrecomputedPlan = nullptr);
  // ABI 边界规则：IR 是 ptr 而恢复类型不是指针时，用 void*。返回值和参数都必须
  // 走这里，否则同一声明在不同打印路径下会得到不同的参数类型。
  clang::QualType reconcileAbiType(llvm::Type *IRTy,
                                   clang::QualType Recovered,
                                   llvm::StringRef FuncName);
  clang::QualType
  getParamType(const llvm::Argument &Arg,
               const ExternalDeclPrototypePlan *PrecomputedPlan = nullptr);
  clang::QualType visitStructType(llvm::StructType &Ty);
  clang::QualType visitType(llvm::Type &Ty);

  std::vector<clang::Expr *> tryGepZero(clang::Expr *Val);
  clang::Expr *ptrAdd(clang::Expr *Val, clang::Expr *Index);

  clang::Expr *checkCast(clang::Expr *Val, clang::QualType To);
  bool isTypeCompatible(clang::QualType From, clang::QualType To) {
    return ClangTypeResult::isTypeCompatible(Ctx, From, To);
  }

protected:
  clang::RecordDecl *createRecordDecl(llvm::StructType &Ty, bool isDefinition,
                                      bool hasPrevDef);
  clang::IdentifierInfo *getIdentifierInfo(llvm::StringRef Name) {
    return getNewIdentifierInfo(Names, Ctx.Idents, Name);
  }
  clang::QualType
  visitFunctionType(llvm::FunctionType &Ty,
                    const clang::FunctionProtoType::ExtProtoInfo &EPI,
                    llvm::Function *ActualFunc = nullptr,
                    const ExternalDeclPrototypePlan *PrecomputedPlan = nullptr);

public:
  // TODO move to a dedicated file?
  static clang::QualType makeSigned(clang::ASTContext &Ctx,
                                    clang::QualType Ty) {
    auto qty = Ty->getCanonicalTypeInternal();
    if (const auto *BT = llvm::dyn_cast<clang::BuiltinType>(qty)) {
      switch (BT->getKind()) {
      case clang::BuiltinType::WChar_U:
        return Ctx.getSignedWCharType();
      case clang::BuiltinType::Char_U:
      case clang::BuiltinType::UChar:
        return Ctx.SignedCharTy;
      case clang::BuiltinType::UShort:
        return Ctx.ShortTy;
      case clang::BuiltinType::UInt:
        return Ctx.IntTy;
      case clang::BuiltinType::ULong:
        return Ctx.LongTy;
      case clang::BuiltinType::ULongLong:
        return Ctx.LongLongTy;
      case clang::BuiltinType::UInt128:
        return Ctx.Int128Ty;
      default:
        llvm_unreachable("TypeBuilder.makeSigned: unexpected type");
      }
    }
    if (const auto *IT = llvm::dyn_cast<clang::BitIntType>(qty)) {
      if (IT->isUnsigned())
        return Ctx.getBitIntType(false, IT->getNumBits());
    }
    if (const auto *IT = llvm::dyn_cast<clang::DependentBitIntType>(qty)) {
      if (IT->isSigned())
        Ctx.getDependentBitIntType(false, IT->getNumBitsExpr());
    }
    llvm_unreachable("TypeBuilder.makeSigned: unexpected type");
  }
  static clang::QualType makeUnsigned(clang::ASTContext &Ctx,
                                      clang::QualType Ty) {
    auto qty = Ty->getCanonicalTypeInternal();
    if (const auto *BT = llvm::dyn_cast<clang::BuiltinType>(qty)) {
      switch (BT->getKind()) {
      case clang::BuiltinType::WChar_S:
        return Ctx.getUnsignedWCharType();
      case clang::BuiltinType::Char_S:
      case clang::BuiltinType::SChar:
        return Ctx.UnsignedCharTy;
      case clang::BuiltinType::Short:
        return Ctx.UnsignedShortTy;
      case clang::BuiltinType::Int:
        return Ctx.UnsignedIntTy;
      case clang::BuiltinType::Long:
        return Ctx.UnsignedLongTy;
      case clang::BuiltinType::LongLong:
        return Ctx.UnsignedLongLongTy;
      case clang::BuiltinType::Int128:
        return Ctx.UnsignedInt128Ty;
      default:
        llvm_unreachable("TypeBuilder.makeUnsigned: unexpected type");
      }
    }
    if (const auto *IT = llvm::dyn_cast<clang::BitIntType>(qty)) {
      if (IT->isSigned())
        return Ctx.getBitIntType(true, IT->getNumBits());
    }
    if (const auto *IT = llvm::dyn_cast<clang::DependentBitIntType>(qty)) {
      if (IT->isSigned())
        Ctx.getDependentBitIntType(true, IT->getNumBitsExpr());
    }
    llvm_unreachable("TypeBuilder.makeUnsigned: unexpected type");
  }
};

/// Build an expression that refers to the IR value. It does not create stmts
/// for instructions or IR expressions.
///
/// Only return value that has not side effects, even calculations, Or create
/// local variables.
///
/// To have a comprehensive IR value visitor, refer to Value class hierarchy
/// https://llvm.org/doxygen/classllvm_1_1Value.html and
/// llvm/lib/IR/Verifier.cpp.
///
/// Don't use interfaces like visit(Inst), because we need to check for cache
/// first.
class ExprBuilder : public llvm::InstVisitor<ExprBuilder, clang::Expr *> {
protected:
  SAFuncContext *FCtx = nullptr; // TODO only reference part of the context
  SAContext &SCtx;
  clang::ASTContext &Ctx;
  TypeBuilder &TB;

  clang::Expr *visitConstant(llvm::Constant &I, llvm::User *User, long OpInd,
                             clang::QualType Ty = clang::QualType());
  clang::QualType getType(llvm::Value *Val, llvm::User *User, long OpInd) {
    return TB.getType(getExtValuePtr(Val, User, OpInd));
  }

  clang::Expr *getNull(clang::QualType Ty);
  // 标量/指针的零值兜底；其它类型返回 nullptr。
  clang::Expr *makeFallbackExpr(llvm::Value &Val, clang::QualType Ty,
                                llvm::StringRef Reason);
  clang::Expr *getUndef(clang::QualType Ty);

public:
  ExprBuilder(SAContext &SCtx, clang::ASTContext &Ctx, TypeBuilder &TB)
      : SCtx(SCtx), Ctx(Ctx), TB(TB) {}
  ExprBuilder(SAFuncContext &FCtx);
  clang::Expr *visitInstruction(llvm::Instruction &I) {
    llvm::errs() << "ExprBuilder: unhandled instruction: " << I << "\n";
    return nullptr;
  }
  clang::Expr *visitInsertValueInst(llvm::InsertValueInst &I);
  clang::Expr *visitVAArgInst(llvm::VAArgInst &I);
  // The main interface to convert a llvm::Value to Expr.
  clang::Expr *visitValue(llvm::Value *Val, llvm::User *User, long OpInd,
                          clang::QualType Ty = clang::QualType());
  clang::Expr *visitInitializer(llvm::Value *Val, llvm::User *User, long OpInd,
                                clang::QualType Ty);
  clang::Expr *createCompoundLiteralExpr(llvm::Value *Val, llvm::User *User,
                                         long OpInd);
};

class LoadExprCreater {
  clang::Expr *Cached = nullptr;
  SAFuncContext &FCtx;
  CFGBlock &Blk;
  size_t Ind;
  llvm::LoadInst &Load;
  clang::Expr *E;
  QualType Ty;

public:
  LoadExprCreater(size_t Ind, SAFuncContext &FCtx, CFGBlock &blk,
                  llvm::LoadInst &Load, clang::Expr *E, QualType Ty);

  clang::Expr *getSafeExpr();
  bool canClone(llvm::Instruction *InsertBefore);
};

class LoadCloneRewriter : public StmtTransform<LoadCloneRewriter> {
  std::map<clang::Expr *, LoadExprCreater> &LoadInfoMap;
  llvm::Instruction &InsertFor;

public:
  LoadCloneRewriter(ASTContext &Ctx,
                    std::map<clang::Expr *, LoadExprCreater> &LoadInfoMap,
                    llvm::Instruction &InsertFor)
      : StmtTransform(Ctx), LoadInfoMap(LoadInfoMap), InsertFor(InsertFor) {}

  ExprResult TransformExpr(Expr *E) {
    // 如果对应的是Load指令
    if (!LoadInfoMap.count(E)) {
      return StmtTransform<LoadCloneRewriter>::TransformExpr(E);
    }
    auto &LEC = LoadInfoMap.at(E);
    // 判断是否可以clone到当前位置。
    if (LEC.canClone(&InsertFor)) {
      return StmtTransform<LoadCloneRewriter>::TransformExpr(E);
    } else {
      return LEC.getSafeExpr();
    }
  }
};

/// Structural analysis context for a function.
class SAFuncContext {
  SAContext &Ctx;
  llvm::Function &Func;
  llvm::FunctionAnalysisManager &FAM;
  // map from llvm inst to clang expr
  std::map<ExtValuePtr, clang::Expr *> ExprMap;
  // map from llvm block to CFGBlock. Store the iterator to facilitate deletion
  std::map<llvm::BasicBlock *, CFGBlock *> ll2cfg;
  std::map<CFGBlock *, llvm::BasicBlock *> cfg2ll;
  TypeBuilder &TB;

  clang::FunctionDecl *FD = nullptr;
  std::unique_ptr<CFG> Cfg;
  // For checking local names (of variables, labels) are used or not.
  std::unique_ptr<llvm::StringSet<>> Names;
  std::vector<clang::Stmt *> VarDecls;
  std::map<clang::Expr *, LoadExprCreater> LoadInfoMap;

  // Angr-style dephication keeps Phi value choice on the incoming edge. We
  // first record the LLVM edge here, then materialize a small CFG edge block
  // after all source-level CFG blocks and edges have been created.
  struct PendingPhiRewrite {
    llvm::PHINode *Phi = nullptr;
    clang::VarDecl *Var = nullptr;
    CFGBlock *Block = nullptr;
    llvm::BasicBlock *IncomingBlock = nullptr;
    unsigned IncomingIndex = 0;
  };
  std::vector<PendingPhiRewrite> PendingPhiRewrites;

public:
  SAFuncContext(SAContext &ctx, llvm::Function &func,
                llvm::FunctionAnalysisManager &FAM);

  // Main interface for CFGBuilder to add an expression for an instruction.
  void addExprOrStmt(llvm::Value &v, clang::Stmt &Stmt, CFGBlock &block,
                     QualType Ty);
  // Special Logic for LoadInst: MemorySSA when expr inserted. lazy tmp
  // variable.
  void addLoadExpr(llvm::LoadInst &I, clang::Expr *Exp, LoadExprCreater &C) {
    auto It = LoadInfoMap.insert({Exp, C});
    assert(It.second);
    addMapping(&I, *Exp);
  }
  clang::Expr *cacheExpr(llvm::Instruction &Inst, clang::Expr *ToCache,
                         CFGBlock &block, QualType Ty,
                         std::optional<size_t> Slot = std::nullopt);
  void addStmt(CFGBlock &block, clang::Stmt &Stmt, llvm::Instruction &InsertLoc,
               std::optional<size_t> Slot = std::nullopt);
  void setTerminator(CFGBlock &block, CFGTerminator Term,
                     llvm::Instruction &InsertLoc);
  /// Directly register the mapping from llvm value to clang expr. Do not use
  /// this and use addExprOrStmt instead most of the time.
  void addMapping(ExtValuePtr V, clang::Expr &Expr) {
    if (auto *V1 = std::get_if<llvm::Value *>(&V)) {
      assert(*V1 != nullptr && "SAFuncContext.addMapping: nullptr value");
    }
    ExprMap[V] = &Expr;
  }
  void registerPhiRewrite(llvm::PHINode &Phi, CFGBlock &Block,
                          clang::VarDecl &Var,
                          llvm::BasicBlock &IncomingBlock,
                          unsigned IncomingIndex);
  void materializePhiRewrites();
  clang::IdentifierInfo *getIdentifierInfo(llvm::StringRef Name) {
    return getNewIdentifierInfo(*Names, getASTContext().Idents, Name);
  }
  clang::FunctionDecl *getFunctionDecl() { return FD; }
  llvm::Function &getFunction() { return Func; }
  SAContext &getSAContext() { return Ctx; }
  clang::ASTContext &getASTContext();
  class CFG &getCFG() { return *Cfg; }
  TypeBuilder &getTypeBuilder() { return TB; }
  IdentifierNamer &getIdentifierNamer();
  bool isExpr(ExtValuePtr V) { return ExprMap.count(V) > 0; }
  clang::Expr *getExpr(ExtValuePtr V) { return ExprMap.at(V); }
  CFGBlock *getEntryBlock() { return ll2cfg.at(&Func.getEntryBlock()); }
  CFGBlock *&getBlock(llvm::BasicBlock &bb) { return ll2cfg.at(&bb); }
  CFGBlock *createBlock(llvm::BasicBlock &bb) {
    CFG::iterator b = getCFG().createBlock();
    ll2cfg[&bb] = *b;
    cfg2ll[*b] = &bb;
    return *b;
  }
  llvm::BasicBlock *getBlock(CFGBlock &bb) { return cfg2ll.at(&bb); }
  void mapRedirectBlock(CFGBlock &From, CFGBlock &To) {
    cfg2ll[&From] = getBlock(To);
  }
  llvm::FunctionAnalysisManager &getFAM() { return FAM; }
  const Options &getOpts() const;
  void run();

  /// Map from label to all GotoStmts that use it.
  /// Assuming all goto stmt is created by createGotoStmt.
  std::map<clang::LabelDecl *, std::vector<clang::GotoStmt *>> labelUsers;

  clang::GotoStmt *createGotoStmt(clang::LabelDecl *label) {
    auto Goto = new (getASTContext()) clang::GotoStmt(
        label, clang::SourceLocation(), clang::SourceLocation());
    auto &Vec = labelUsers[label];
    assert(std::find(Vec.begin(), Vec.end(), Goto) == Vec.end());
    Vec.push_back(Goto);
    return Goto;
  }

  /// Replace all uses of a label with a new label.
  void replaceAllUsesWith(clang::LabelDecl *label, clang::LabelDecl *newLabel) {
    auto &users = labelUsers[label];
    for (auto user : users) {
      user->setLabel(newLabel);
    }
    labelUsers[newLabel].insert(labelUsers[newLabel].end(), users.begin(),
                                users.end());
    labelUsers.erase(label);
  }

  void removeLabelUse(LabelStmt *label, GotoStmt *gotoStmt) {
    auto &vec = labelUsers[label->getDecl()];
    auto it2 = std::find(vec.begin(), vec.end(), gotoStmt);
    assert(it2 != vec.end());
    vec.erase(it2);
  }

  bool eraseLabelUseIfEmpty(LabelStmt *label) {
    if (labelUsers[label->getDecl()].empty()) {
      labelUsers.erase(label->getDecl());
      return true;
    }
    return false;
  }
};

/// Main data structures for structural analysis
class SAContext {
protected:
  llvm::Module &M;
  llvm::ModuleAnalysisManager &MAM;
  // Clang AST should be placed first, so that it is initialized first.
  std::shared_ptr<ASTManager> AM;
  std::shared_ptr<ClangTypeResult> CT;

  Options opts;
  std::unique_ptr<llvm::StringSet<>> Names;
  std::map<llvm::Function *, SAFuncContext> funcContexts;
  // Stores the mapping from llvm global object to clang decls for Functions and
  // GlobalVariables.
  std::map<llvm::GlobalObject *, clang::ValueDecl *> globalDecls;

  TypeBuilder TB;
  IdentifierNamer VN;
  ExprBuilder EB; // for building initialize exprs
  // 生命周期由 decompileModule 持有；SAContext 只借用。
  CodegenDiagnostics &Diags;

public:
  clang::ValueDecl *Memory = nullptr;

public:
  // The usage of `clang::tooling::buildASTFromCode` follows llvm
  // unittests/Analysis/CFGTest.cpp, so we don't need to create ASTContext.
  SAContext(llvm::Module &Mod, llvm::ModuleAnalysisManager &MAM,
            std::shared_ptr<ASTManager> AM, Options opts,
            std::shared_ptr<ClangTypeResult> CT, CodegenDiagnostics &Diags)
      : M(Mod), MAM(MAM), AM(AM), CT(CT), opts(opts),
        Names(std::make_unique<llvm::StringSet<>>()),
        TB(getASTContext(), VN, *Names, AM, CT, M.getDataLayout()),
    EB(*this, getASTContext(), TB), Diags(Diags) {
    TB.setDiagnostics(&this->Diags);
    VN.setPreserveIRNames(this->opts.preserve_ir_names);
    VN.setLocalNameOverrides(this->opts.local_name_overrides,
                             this->opts.local_name_override_events);
  }
  CodegenDiagnostics &getDiagnostics() { return Diags; }
  void createDecls();

  clang::FunctionDecl *createFunctionDecl(TranslationUnitDecl *TUD,
                                          const char *Name,
                                          ArrayRef<const char *> ParamNames,
                                          ArrayRef<QualType> ParamTys,
                                          QualType RetTy,
                                          bool isVariadic = false);
  clang::FunctionDecl *getIntrinsic(std::string FName);
  clang::FunctionDecl *getIntrinsic(llvm::Function &F);
  clang::FunctionDecl *declareFunctionFromIR(llvm::Function &F);
  ASTManager &getASTManager() { return *AM; }
  clang::ASTContext &getASTContext() { return AM->getASTContext(); }
  IdentifierNamer &getIdentifierNamer() { return VN; }
  TypeBuilder &getTypeBuilder() { return TB; }

  static clang::StorageClass getStorageClass(llvm::GlobalValue &GV);
  /// Also ensure the uniqueness of Names.
  clang::IdentifierInfo *getIdentifierInfo(llvm::StringRef Name) {
    return getNewIdentifierInfo(*Names, getASTContext().Idents, Name);
  }

  /// A new context is created if not exist
  SAFuncContext &getFuncContext(llvm::Function &Func) {
    if (funcContexts.find(&Func) == funcContexts.end()) {
      auto &FAM = MAM.getResult<llvm::FunctionAnalysisManagerModuleProxy>(M)
                      .getManager();
      auto result =
          funcContexts.emplace(&Func, SAFuncContext(*this, Func, FAM));
      assert(result.second && "insertion failed");
      return result.first->second;
    }
    return funcContexts.at(&Func);
  }
  clang::FunctionDecl *getFunctionDecl(llvm::Function &F) {
    auto It = globalDecls.find(&F);
    if (It == globalDecls.end()) {
      return nullptr;
    }
    return llvm::dyn_cast_or_null<clang::FunctionDecl>(It->second);
  }
  clang::VarDecl *getGlobalVarDecl(llvm::GlobalVariable &GV) {
    return llvm::cast<clang::VarDecl>(globalDecls.at(&GV));
  }
  clang::ValueDecl *getGlobalDecl(llvm::GlobalObject &GO) {
    return globalDecls.at(&GO);
  }
  const Options &getOpts() const { return opts; }
  auto getHighTypes() { return CT; }
  auto hasHighTypes() { return CT != nullptr; }

  static const llvm::StringSet<> Keywords;
  static bool isKeyword(llvm::StringRef Name);
};

/// CFGBuilder builds ASTs for basic blocks. In contrast, ExprBuilder build ASTs
/// for expressions and does not insert new statements.
///
/// CFGBuilder converts visited instructions and register the result to the expr
/// or statement map using `FCtx.addExpr` or `FCtx.AddStmt`. Instructions that
/// has side effects are converted to statements, or expr otherwise.
///
/// - After SSA demotion, we can have a topological sort of instructions
/// use-defs. We iterate and build code blocks.
///
/// - Only when the instruction is used once in current block, we fold
/// instruction as an expression. See `SAFuncContext::addExprOrStmt`.
class CFGBuilder : public llvm::InstVisitor<CFGBuilder> {
protected:
  clang::ASTContext &Ctx;
  SAFuncContext &FCtx; // TODO only reference part of the context
  CFGBlock *Blk = nullptr;
  ExprBuilder EB;
  std::vector<clang::Stmt *> &VarDecls; // put all var decl at the beginning

  TypeBuilder &getTypeBuilder() { return FCtx.getTypeBuilder(); }
  clang::QualType getType(llvm::Value *Val, llvm::User *User, long OpInd) {
    return FCtx.getTypeBuilder().getType(getExtValuePtr(Val, User, OpInd));
  }

  void addExprOrStmt(llvm::Value &v, clang::Stmt &Stmt,
                     QualType Ty = QualType()) {
    assert(Blk != nullptr && "Block can't be null!");
    FCtx.addExprOrStmt(v, Stmt, *Blk, Ty);
  }

public:
  void visitArgs() {
    llvm::SmallVector<clang::ParmVarDecl *, 16> Params;
    // create param var decl for arguments
    for (llvm::Argument &Arg : FCtx.getFunction().args()) {
      clang::IdentifierInfo *II =
          FCtx.getIdentifierInfo(FCtx.getIdentifierNamer().getArgName(Arg));
      // 和声明侧用同一套 ABI 规则：IR 是 ptr 的参数不能打印成整数类型，
      // 否则定义与声明的签名会不一致。
      clang::ParmVarDecl *PD = clang::ParmVarDecl::Create(
          Ctx, FCtx.getFunctionDecl(), clang::SourceLocation(),
          clang::SourceLocation(), II,
          FCtx.getTypeBuilder().getParamType(Arg), nullptr,
          clang::SC_None, nullptr);
      addExprOrStmt(Arg, *makeDeclRefExpr(PD));
      FCtx.getFunctionDecl()->addDecl(PD);
      Params.push_back(PD);
    }
    // set params for function Decl
    FCtx.getFunctionDecl()->setParams(Params);
  }
  CFGBlock *run(llvm::BasicBlock &BB) {
    auto ret = FCtx.createBlock(BB);
    // set current block so that visitor for terminator can insert CFGTerminator
    setBlock(ret);
    if (BB.isEntryBlock()) {
      FCtx.getCFG().setEntry(ret);
      visitArgs();
    }
    llvm::InstVisitor<CFGBuilder>::visit(BB);
    return ret;
  }

  clang::ImplicitCastExpr *
  makeImplicitCast(clang::Expr *Arg, clang::QualType Ty, clang::CastKind CK) {
    return clang::ImplicitCastExpr::Create(
        Ctx, Ty,
        /* CastKind=*/CK,
        /* Expr=*/Arg,
        /* CXXCastPath=*/nullptr,
        /* ExprValueKind=*/clang::VK_PRValue,
        /* FPFeatures */ clang::FPOptionsOverride());
  }

  void visitInstruction(llvm::Instruction &I);
  void visitReturnInst(llvm::ReturnInst &I);
  void visitUnreachableInst(llvm::UnreachableInst &I) {
    // TODO create call statement to something like abort.
  }
  // edges are added separately
  void visitBranchInst(llvm::BranchInst &I) {
    if (I.isConditional()) {
      auto Cond = EB.visitValue(I.getCondition(), &I, 0);
      assert(Cond != nullptr);
      FCtx.setTerminator(*Blk, BranchTerminator(Cond), I);
    }
  }
  void visitBinaryOperator(llvm::BinaryOperator &I);
  void visitCallInst(llvm::CallInst &I);
  void visitCmpInst(llvm::CmpInst &I);
  void visitAllocaInst(llvm::AllocaInst &I);
  void visitStoreInst(llvm::StoreInst &I);
  void visitLoadInst(llvm::LoadInst &I);
  void visitGetElementPtrInst(llvm::GetElementPtrInst &I);
  void visitUnaryOperator(llvm::UnaryOperator &I);
  void visitCastInst(llvm::CastInst &I);
  void visitPHINode(llvm::PHINode &I) {
    if (FCtx.getOpts().sailrDephicationMode ==
        SAILRDephicationMode::AngrSharedDephication) {
      auto Ty = FCtx.getTypeBuilder().getType(&I);
      // Strip before creating the VarDecl and its cached DeclRefExpr so both
      // the declaration and every ExprMap entry remain type-consistent.
      Ty = stripTopLevelObjectConst(Ctx, Ty);
      auto II = FCtx.getIdentifierInfo(
          FCtx.getIdentifierNamer().getTempName(I, Ty));
      clang::VarDecl *VD = clang::VarDecl::Create(
          Ctx, FCtx.getFunctionDecl(), clang::SourceLocation(),
          clang::SourceLocation(), II, Ty, nullptr, clang::SC_None);
      auto *Decl = new (Ctx) clang::DeclStmt(
          clang::DeclGroupRef(VD), clang::SourceLocation(),
          clang::SourceLocation());
      FCtx.getCFG().getEntry().prependStmt(Decl);
      auto *Ref = makeDeclRefExpr(VD);
      FCtx.addMapping(&I, *Ref);
      for (unsigned Idx = 0; Idx < I.getNumIncomingValues(); ++Idx) {
        FCtx.registerPhiRewrite(I, *Blk, *VD, *I.getIncomingBlock(Idx), Idx);
      }
      return;
    }
    llvm::errs() << __FILE__ << ":" << __LINE__ << ": "
                 << "CFGBuilder.visitPHINode: PHI node should be eliminated by "
                    "reg2mem first!\n";
    std::abort();
  }
  void visitSelectInst(llvm::SelectInst &I);
  void visitSwitchInst(llvm::SwitchInst &I);
  void visitExtractValueInst(llvm::ExtractValueInst &I);
  void visitInsertValueInst(llvm::InsertValueInst &I) {
    // Pure aggregate SSA construction is materialized by ExprBuilder at use.
  }
  void visitFreezeInst(llvm::FreezeInst &I);
  void visitVAArgInst(llvm::VAArgInst &I);

  CFGBuilder(SAFuncContext &FCtx, std::vector<clang::Stmt *> &VarDecls)
      : Ctx(FCtx.getASTContext()), FCtx(FCtx), EB(FCtx), VarDecls(VarDecls) {}
  void setBlock(CFGBlock *blk) { Blk = blk; }

  SAFuncContext &getFCtx() { return FCtx; }
  CFGBlock *getBlk() { return Blk; }
  size_t allocateSlot() {
    Blk->appendStmt(new (Ctx) clang::NullStmt(clang::SourceLocation()));
    return Blk->size() - 1;
  }
};

// ============
// Signedness
// ============

/// Conversion types for converting LLVM binary operator to C operations.
/// For example, if a LLVM add is signed, we need to ensure the operand
/// expression is signed or insert a cast.
/// The logical shift corresponds to the C unsigned number shift, and the
/// arithmetical shift corresponds to the C signed number shift.
enum Conversion {
  None,
  Signed,
  Unsigned,
  Arithmetic, // make left op signed
  Logical,    // make left op unsigned
};

/// Get the signedness of the binary operator.
Conversion getSignedness(llvm::Instruction::BinaryOps op);

Conversion getSignedness(llvm::CmpInst::Predicate op);

/// Convert the LLVM compare operator to Clang binary operator op.
std::optional<clang::BinaryOperatorKind>
convertOp(llvm::CmpInst::Predicate op);

/// Convert the LLVM binary operator to a Clang binary operator op.
std::optional<clang::BinaryOperatorKind>
convertOp(llvm::Instruction::BinaryOps op);
/// Ensure the expression is signed, or insert a cast.
clang::Expr *castSigned(clang::ASTContext &Ctx, TypeBuilder &TB,
                        clang::Expr *E);
/// Ensure the expression is unsigned, or insert a cast.
clang::Expr *castUnsigned(clang::ASTContext &Ctx, TypeBuilder &TB,
                          clang::Expr *E);

clang::Expr *handleBinary(clang::ASTContext &Ctx, ExprBuilder &EB,
                          TypeBuilder &TB, llvm::Instruction::BinaryOps OpCode,
                          llvm::User &Result, llvm::Value *L, llvm::Value *R,
                          std::map<clang::Decl *, StructInfo> *StructInfos,
                          QualType ExpectedTy = QualType());

clang::Expr *handleCmp(clang::ASTContext &Ctx, TypeBuilder &TB, ExprBuilder &EB,
                       llvm::CmpInst::Predicate OpCode, llvm::User *Result,
                       llvm::Value *Op0, llvm::Value *Op1);

// 显式类型转换（zext/sext/trunc/bitcast/ptrtoint/...）的唯一入口；ExprBuilder
// 的 cast 指令和常量表达式都走它。
clang::Expr *createCCast(clang::ASTContext &Ctx, ExprBuilder &EB,
                         TypeBuilder &TB, llvm::Instruction::CastOps OpCode,
                         llvm::User *User, clang::QualType destTy,
                         clang::Expr *Val);

} // namespace notdec::llvm2c

#endif
