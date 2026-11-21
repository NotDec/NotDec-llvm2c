#include <cassert>
#include <algorithm>
#include <cctype>
#include <clang/Sema/Ownership.h>
#include <cstddef>
#include <cstdlib>
#include <limits>
#include <llvm/IR/Instruction.h>
#include <map>
#include <memory>
#include <optional>
#include <set>
#include <string>
#include <utility>

#include "llvm/ADT/PostOrderIterator.h"
#include "llvm/Analysis/MemoryDependenceAnalysis.h"
#include "llvm/Analysis/MemorySSA.h"
#include <llvm/ADT/APInt.h>
#include <llvm/ADT/ArrayRef.h>
#include <llvm/ADT/SmallVector.h>
#include <llvm/ADT/StringRef.h>
#include <llvm/ADT/Twine.h>
#include <llvm/IR/Argument.h>
#include <llvm/IR/BasicBlock.h>
#include <llvm/IR/CFG.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/GlobalObject.h>
#include <llvm/IR/GlobalValue.h>
#include <llvm/IR/InstrTypes.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/Intrinsics.h>
#include <llvm/IR/LLVMContext.h>
#include <llvm/IR/Operator.h>
#include <llvm/IR/Type.h>
#include <llvm/IR/Use.h>
#include <llvm/IR/Value.h>
#include <llvm/IR/Verifier.h>
#include <llvm/Support/Casting.h>
#include <llvm/Support/raw_ostream.h>
#include <llvm/Transforms/Scalar/GVN.h>

#include <clang/AST/ASTContext.h>
#include <clang/AST/Comment.h>
#include <clang/AST/Decl.h>
#include <clang/AST/Expr.h>
#include <clang/AST/ExprCXX.h>
#include <clang/AST/OperationKinds.h>
#include <clang/AST/PrettyPrinter.h>
#include <clang/AST/RawCommentList.h>
#include <clang/AST/Stmt.h>
#include <clang/AST/Type.h>
#include <clang/ASTMatchers/ASTMatchFinder.h>
#include <clang/ASTMatchers/ASTMatchers.h>
#include <clang/Analysis/CFG.h>
#include <clang/Basic/LLVM.h>
#include <clang/Basic/LangOptions.h>
#include <clang/Basic/SourceLocation.h>
#include <clang/Basic/Specifiers.h>
#include <clang/Basic/TokenKinds.h>
#include <clang/Frontend/ASTUnit.h>
#include <clang/Tooling/Transformer/RewriteRule.h>
#include <variant>
#include <vector>

#include "ASTManager.h"
#include "ASTPrinter/DeclPrinter.h"
#include "notdec-backends/Core/HType.h"
#include "notdec-backends/Core/Utils.h"
#include "TypeManager.h"
#include "notdec-backends/Core/ValueUseAnalysis.h"
#include "notdec-backends/Structuring/StructurerRegistry.h"
#include "notdec-llvm2c/CBackendHelpers.h"
#include "notdec-llvm2c/CFG.h"
#include "notdec-llvm2c/GEPLowering.h"
#include "notdec-llvm2c/CompoundConditionBuilder.h"
#include "notdec-llvm2c/GotoFallback.h"
#include "notdec-llvm2c/Interface.h"
#include "notdec-llvm2c/StructuralAnalysis.h"
#include "notdec-llvm2c/StructuringDriver.h"
#include "notdec-llvm2c/Utils.h"

#define DEBUG_TYPE "structural-analysis"

namespace notdec::llvm2c {

static constexpr llvm::StringLiteral kValueCTypesFile = "ValueCTypes.txt";

static std::string escapeName(std::string Name) {
  for (auto &c : Name) {
    if (!std::isalnum(c) && c != '_') {
      c = '_';
    }
  }
  return Name;
}

static std::string sharedValueName(llvm::Value &Val) {
  if (Val.hasName()) {
    return Val.getName().str();
  }
  if (auto *C = llvm::dyn_cast<llvm::ConstantInt>(&Val)) {
    llvm::SmallString<32> Text;
    C->getValue().toString(Text, 10, /*isSigned=*/false);
    return Text.str().str();
  }
  return "incoming";
}



/// Get the signedness of the binary operator.


/// Convert the LLVM compare operator to Clang binary operator op.

/// Convert the LLVM binary operator to a Clang binary operator op.



IdentifierNamer &SAFuncContext::getIdentifierNamer() {
  return getSAContext().getIdentifierNamer();
}

clang::Expr *SAFuncContext::cacheExpr(llvm::Instruction &Inst,
                                      clang::Expr *Expr, CFGBlock &block,
                                      QualType Ty, std::optional<size_t> Slot) {
  // Create a local variable for it, in order to be faithful to the IR.
  auto Name = getIdentifierNamer().getTempName(Inst);

  llvm::SmallString<128> Buf;
  clang::IdentifierInfo *II2 = getIdentifierInfo(Name);
  if (Ty.isNull()) {
    Ty = toLValueType(getASTContext(), Expr->getType());
  }
  if (Ty->canDecayToPointerType()) {
    Ty = Ctx.getASTContext().getDecayedType(Ty);
  }

  if (Ty->isArrayType()) {
    llvm::errs() << "here\n";
  }

  clang::VarDecl *Decl = clang::VarDecl::Create(
      getASTContext(), FD, clang::SourceLocation(), clang::SourceLocation(),
      II2, Ty, nullptr, clang::SC_None);

  clang::DeclStmt *DS = new (getASTContext())
      clang::DeclStmt(clang::DeclGroupRef(Decl), clang::SourceLocation(),
                      clang::SourceLocation());
  VarDecls.push_back(DS);
  clang::Expr *assign = createBinaryOperator(
      getASTContext(), makeDeclRefExpr(Decl), TB.checkCast(Expr, Ty),
      clang::BO_Assign, Decl->getType(), clang::VK_LValue);

  addStmt(block, *assign, Inst, Slot);
  return makeDeclRefExpr(Decl);
}

void SAFuncContext::addStmt(CFGBlock &Block, clang::Stmt &Stmt,
                            llvm::Instruction &InsertLoc,
                            std::optional<size_t> Slot) {
  LoadCloneRewriter R(getASTContext(), LoadInfoMap, InsertLoc);
  auto NewStmtR = R.TransformStmt(&Stmt);
  auto NewStmt = NewStmtR.get();
  assert(NewStmt != nullptr);
  if (auto E = llvm::dyn_cast<Expr>(NewStmt)) {
    NewStmt = getNoCast(E);
  }

  if (Slot) {
    assert(isa<llvm::LoadInst>(&InsertLoc));
    if (Block.updateStmt(*Slot, NewStmt)) {
      return;
    }
  }
  Block.appendStmt(NewStmt);
}

void SAFuncContext::registerPhiRewrite(llvm::PHINode &Phi, CFGBlock &Block,
                                       clang::VarDecl &Var,
                                       llvm::BasicBlock &IncomingBlock,
                                       unsigned IncomingIndex) {
  PendingPhiRewrites.push_back(
      {.Phi = &Phi,
       .Var = &Var,
       .Block = &Block,
       .IncomingBlock = &IncomingBlock,
       .IncomingIndex = IncomingIndex});
}

void SAFuncContext::materializePhiRewrites() {
  if (PendingPhiRewrites.empty()) {
    return;
  }

  struct PhiRewriteGroup {
    CFGBlock *IncomingBlock = nullptr;
    CFGBlock *MergeBlock = nullptr;
    std::vector<const PendingPhiRewrite *> Rewrites;
  };

  std::vector<PhiRewriteGroup> Groups;
  for (const PendingPhiRewrite &Rewrite : PendingPhiRewrites) {
    assert(Rewrite.Phi != nullptr);
    assert(Rewrite.Var != nullptr);
    assert(Rewrite.Block != nullptr);
    assert(Rewrite.IncomingBlock != nullptr);
    CFGBlock *IncomingBlock = getBlock(*Rewrite.IncomingBlock);
    auto It = std::find_if(
        Groups.begin(), Groups.end(), [&](const PhiRewriteGroup &Group) {
          return Group.IncomingBlock == IncomingBlock &&
                 Group.MergeBlock == Rewrite.Block;
        });
    if (It == Groups.end()) {
      Groups.push_back({.IncomingBlock = IncomingBlock,
                        .MergeBlock = Rewrite.Block,
                        .Rewrites = {&Rewrite}});
    } else {
      It->Rewrites.push_back(&Rewrite);
    }
  }

  for (const PhiRewriteGroup &Group : Groups) {
    CFGBlock *EdgeBlock = *Cfg->createBlock();
    for (const PendingPhiRewrite *Rewrite : Group.Rewrites) {
      assert(Rewrite != nullptr);
      auto *IncomingValue =
          Rewrite->Phi->getIncomingValue(Rewrite->IncomingIndex);
      auto *IncomingExpr =
          ExprBuilder(*this).visitValue(IncomingValue, Rewrite->Phi,
                                        Rewrite->IncomingIndex,
                                        Rewrite->Var->getType());
      auto *IncomingStmt = createBinaryOperator(
          getASTContext(), makeDeclRefExpr(Rewrite->Var), IncomingExpr,
          clang::BO_Assign, Rewrite->Var->getType(), clang::VK_LValue);
      unsigned StatementIndex = EdgeBlock->size();
      EdgeBlock->appendStmt(IncomingStmt);
      EdgeBlock->addSAILRDephicationAssignment(
          StatementIndex, Rewrite->Var->getNameAsString(),
          sharedValueName(*IncomingValue));
    }
    EdgeBlock->setSAILRDephicationEdge(Group.IncomingBlock->getBlockID(),
                                       Group.MergeBlock->getBlockID());
    replaceAllSucc(Group.IncomingBlock, Group.MergeBlock, EdgeBlock);
    addEdge(EdgeBlock, Group.MergeBlock);
  }
  PendingPhiRewrites.clear();
}

void SAFuncContext::setTerminator(CFGBlock &block, CFGTerminator Term,
                                  llvm::Instruction &InsertLoc) {
  LoadCloneRewriter R(getASTContext(), LoadInfoMap, InsertLoc);
  StmtResult NewCond;
  if (auto *BT = std::get_if<BranchTerminator>(&Term)) {
    NewCond = R.TransformStmt(BT->getStmt());
    assert(NewCond.get() != nullptr);
    block.setTerminator(NewCond.get());
  } else if (auto ST = std::get_if<SwitchTerminator>(&Term)) {
    NewCond = R.TransformStmt(ST->getStmt());
    assert(NewCond.get() != nullptr);
    block.setTerminator(SwitchTerminator(NewCond.get()));
  } else {
    assert(false && "Unreachable");
  }
}

void SAFuncContext::addExprOrStmt(llvm::Value &V, clang::Stmt &Stmt,
                                  CFGBlock &Block, QualType Ty) {
  // non-instruction or expr-like instruction.
  if (!llvm::isa<llvm::Instruction>(&V) || llvm::isa<llvm::Argument>(&V)) {
    ExprMap[&V] = &llvm::cast<clang::Expr>(Stmt);
    return;
  }
  auto &I = llvm::cast<llvm::Instruction>(V);
  if (V.getNumUses() == 0) {
    // Treat as stmt
    addStmt(Block, Stmt, I);
    return;
  }
  assert(llvm::isa<clang::Expr>(&Stmt) &&
         "SAFuncContext.addExprOrStmt: Instruction has uses but is not Expr?");
  auto &Expr = llvm::cast<clang::Expr>(Stmt);
  auto &Inst = *llvm::cast<llvm::Instruction>(&V);

  bool canCache = false;

  using namespace llvm;
  if (dyn_cast<LoadInst>(&Inst)) {
    canCache = false;

    // auto &MSSAR = FAM.getResult<llvm::MemorySSAAnalysis>(Func);
    // auto &MSSA = MSSAR.getMSSA();
    // auto Walker = MSSA.getWalker();
    // MemoryUse *LoadMU = cast<MemoryUse>(MSSA.getMemoryAccess(LI));

    // bool allUserGood = true;
    // for (User *U : LI->users()) {
    //   if (Instruction *UsrI = dyn_cast<Instruction>(U)) {
    //     // 只关心再次访问内存的指令（比如另一个 load/store/atomicrmw/...）
    //     MemoryAccess *UserMA = MSSA.getMemoryAccess(UsrI);
    //     if (!UserMA)
    //       continue;

    //     // 确定 UserMA 也是一个 MemoryUse（读）或 MemoryDef（写）
    //     // 对于“读后读”一致性检查，我们比较它们背后的“最近写入”是不是同一个。
    //     if (auto *UserMU = dyn_cast<MemoryUse>(UserMA)) {
    //       MemoryAccess *DefAtLoad =
    //       Walker->getClobberingMemoryAccess(LoadMU); MemoryAccess *DefAtUser
    //       = Walker->getClobberingMemoryAccess(UserMU);

    //       if (DefAtLoad == DefAtUser) {
    //         // ——在 LI 和 UsrI 之间，没有其他 Store 改写这块内存——
    //         // LI 加载的值和 UsrI 处读取的值是相同的
    //       } else {
    //         // 之间被某个 Store（或 MemoryDef）修改过
    //         allUserGood = false;
    //       }
    //     }
    //   }
    // }

    // if (allUserGood) {
    //   canCache = true;
    // }

  } else if (notdec::backend::core::onlyUsedInCurrentBlock(Inst) ||
             isAddrOf(&Expr)) {
    canCache = true;
  }

  if (canCache) {
    ExprMap[&V] = &Expr; // wait to be folded
  } else {
    auto Cache = cacheExpr(Inst, &Expr, Block, Ty);
    ExprMap[&V] = Cache;
  }
}





const llvm::StringSet<> SAContext::Keywords = {
#define KEYWORD(NAME, FLAGS) #NAME,
#include "clang/Basic/TokenKinds.def"
#undef KEYWORD
};

bool SAContext::isKeyword(llvm::StringRef Name) {
  return Keywords.find(Name) != Keywords.end();
}

template <class T>
clang::IdentifierInfo *getNewIdentifierInfo(T &Names,
                                            clang::IdentifierTable &Idents,
                                            llvm::StringRef Name) {
  llvm::SmallString<128> Buf;
  auto Iter = Names.find(Name);
  unsigned ID = 0;
  while (Iter != Names.end()) {
    // already exist, add suffix to the name
    Iter = Names.find((Name + llvm::Twine(ID)).toStringRef(Buf));
    ++ID;
  }
  return &Idents.get(Name);
}

// clang::IdentifierInfo *getGlobalIdentifierInfo(clang::ASTContext &Ctx,
//                                                llvm::StringRef Name) {
//   auto &Idents = Ctx.Idents;
//   return getNewIdentifierInfo(Idents, Idents, Name);
// }


clang::ASTContext &SAFuncContext::getASTContext() {
  return Ctx.getASTContext();
}

clang::StorageClass SAContext::getStorageClass(llvm::GlobalValue &GV) {
  return GV.isDeclaration() ? clang::SC_Extern
         : GV.getLinkage() == llvm::GlobalValue::LinkageTypes::InternalLinkage
             ? clang::SC_Static
             : clang::SC_None;
}

clang::FunctionDecl *
SAContext::createFunctionDecl(TranslationUnitDecl *TUD, const char *Name,
                              ArrayRef<const char *> ParamNames,
                              ArrayRef<QualType> ParamTys, QualType RetTy,
                              bool isVariadic) {
  auto ParamSize = ParamNames.size();
  assert(ParamSize == ParamTys.size());
  // C 函数不能返回数组或函数类型。类型降级会把无法表达的 IR 类型映射成
  // char[N]，返回值位置必须换成 void*，否则打印出非法 C。
  if (RetTy->isArrayType() || RetTy->isFunctionType()) {
    Diags.warning("", Name,
                  "function return type cannot be expressed in C; using void*");
    RetTy = getASTContext().VoidPtrTy;
  }
  clang::FunctionDecl *FD = nullptr;
  // create function type
  auto FTy = getASTContext().getFunctionType(
      RetTy, ParamTys, clang::FunctionProtoType::ExtProtoInfo());

  // create function decl
  clang::IdentifierInfo *II = getIdentifierInfo(Name);
  clang::FunctionProtoType::ExtProtoInfo EPI;
  EPI.Variadic = isVariadic;
  FD = clang::FunctionDecl::Create(
      getASTContext(), TUD, clang::SourceLocation(), clang::SourceLocation(),
      II, FTy, nullptr, clang::SC_Extern);

  // create function parameters
  llvm::SmallVector<clang::ParmVarDecl *, 4> Params;
  for (decltype(ParamSize) i = 0; i < ParamSize; ++i) {
    clang::IdentifierInfo *ArgII = getIdentifierInfo(ParamNames[i]);
    clang::ParmVarDecl *PVD = clang::ParmVarDecl::Create(
        getASTContext(), FD, clang::SourceLocation(), clang::SourceLocation(),
        ArgII, ParamTys[i], nullptr, clang::SC_None, nullptr);
    Params.push_back(PVD);
  }
  FD->setParams(Params);
  return FD;
}

static QualType getFallbackQualType(clang::ASTContext &Ctx, llvm::Type *Ty) {
  if (Ty->isVoidTy()) {
    return Ctx.VoidTy;
  }
  if (Ty->isPointerTy()) {
    return Ctx.VoidPtrTy;
  }
  if (Ty->isIntegerTy()) {
    auto BitWidth = Ty->getIntegerBitWidth();
    auto IntTy = Ctx.getIntTypeForBitwidth(BitWidth, /*Signed=*/0);
    if (!IntTy.isNull()) {
      return IntTy;
    }
  }
  if (Ty->isFloatTy()) {
    return Ctx.FloatTy;
  }
  if (Ty->isDoubleTy()) {
    return Ctx.DoubleTy;
  }
  return Ctx.IntTy;
}

clang::FunctionDecl *SAContext::declareFunctionFromIR(llvm::Function &F) {
  auto *TUD = AM->getFunctionDeclarations();
  std::string Name = F.isIntrinsic() ? escapeName(F.getName().str())
                                     : getIdentifierNamer().getFuncName(F).str();
  if (auto *FD = AM->getFuncDeclaration(Name.c_str())) {
    globalDecls[&F] = FD;
    return FD;
  }

  auto RetTy = getTypeBuilder().visitType(*F.getReturnType());
  if (RetTy.isNull()) {
    RetTy = getFallbackQualType(getASTContext(), F.getReturnType());
  }

  llvm::SmallVector<std::string, 8> NameStorage;
  llvm::SmallVector<const char *, 8> ParamNames;
  llvm::SmallVector<QualType, 8> ParamTys;
  NameStorage.reserve(F.arg_size());
  ParamNames.reserve(F.arg_size());
  ParamTys.reserve(F.arg_size());
  unsigned Index = 0;
  for (auto &Arg : F.args()) {
    NameStorage.push_back(std::string("a") + std::to_string(Index++));
    ParamNames.push_back(NameStorage.back().c_str());
    auto ParamTy = getTypeBuilder().visitType(*Arg.getType());
    if (ParamTy.isNull()) {
      ParamTy = getFallbackQualType(getASTContext(), Arg.getType());
    }
    ParamTys.push_back(ParamTy);
  }

  auto *FD = createFunctionDecl(TUD, Name.c_str(), ParamNames, ParamTys, RetTy,
                                F.isVarArg());
  TUD->addDecl(FD);
  globalDecls[&F] = FD;
  return FD;
}

static unsigned getIntBitWidth(std::string suffix) {
  unsigned bitwidth = 0;
  if (suffix == "i8") {
    bitwidth = 8;
  } else if (suffix == "i16") {
    bitwidth = 16;
  } else if (suffix == "i32") {
    bitwidth = 32;
  } else if (suffix == "i64") {
    bitwidth = 64;
  } else {
    assert(false &&
           "unsupported bitwidth for llvm_*_is_overflow_ intrinsic");
  }
  return bitwidth;
}

static QualType getSimpleTypeFromIRName(clang::ASTContext &Ctx,
                                        std::string suffix,
                                        unsigned int Signed) {
  if (suffix == "i8") {
    return Ctx.getIntTypeForBitwidth(8, Signed);
  } else if (suffix == "i16") {
    return Ctx.getIntTypeForBitwidth(16, Signed);
  } else if (suffix == "i32") {
    return Ctx.getIntTypeForBitwidth(32, Signed);
  } else if (suffix == "i64") {
    return Ctx.getIntTypeForBitwidth(64, Signed);
  } else if (suffix == "f16") {
    return Ctx.Float16Ty;
  } else if (suffix == "f32") {
    return Ctx.FloatTy;
  } else if (suffix == "f64") {
    return Ctx.DoubleTy;
  }
  assert(false && "unsupported type name!");
}

clang::FunctionDecl *SAContext::getIntrinsic(std::string FName) {
  // Check if already declared
  if (auto F1 = AM->getFuncDeclaration(FName.c_str())) {
    return F1;
  }
  auto *TUD = AM->getFunctionDeclarations();
  clang::FunctionDecl *FD = nullptr;
  if (FName == "alloca") {
    // create a declaration
    // void * alloca ( size_t size );
    constexpr int ParamSize = 1;
    const char *Names[ParamSize] = {"size"};
    QualType ParamTys[ParamSize] = {getASTContext().UnsignedLongTy};
    QualType RetTy = getASTContext().VoidPtrTy;

    FD = createFunctionDecl(TUD, "alloca", Names, ParamTys, RetTy);
    TUD->addDecl(FD);
  } else if (std::optional<std::string> suffix =
                 overflowHelperTypeSuffix(FName)) {
    // support i8 i16 i32 i64 suffix
    unsigned bitwidth = getIntBitWidth(*suffix);

    // Get integer type for the given bitwidth (signed)
    QualType IntTy =
        getASTContext().getIntTypeForBitwidth(bitwidth, /*Signed=*/1);
    if (IntTy.isNull()) {
      assert(false && "failed to get integer type for bitwidth");
    }

    // Parameters: (T, T)
    constexpr int ParamSize = 2;
    const char *Names[ParamSize] = {"a", "b"};
    QualType ParamTys[ParamSize] = {IntTy, IntTy};

    FD = createFunctionDecl(TUD, FName.c_str(), Names, ParamTys,
                            getASTContext().BoolTy);
    TUD->addDecl(FD);
  } else if (startswith(FName, "llvm_undef_")) {
    std::string suffix = FName.substr(strlen("llvm_undef_"));
    // Get integer type for the given bitwidth (signed)
    QualType RetTy = getSimpleTypeFromIRName(getASTContext(), suffix, 0);
    FD = createFunctionDecl(TUD, FName.c_str(), {}, {}, RetTy);
    TUD->addDecl(FD);
  } else {
    assert(false && "unhandled intrinsic.");
  }
  return FD;
}

clang::FunctionDecl *SAContext::getIntrinsic(llvm::Function &F) {
  using namespace llvm;
  std::set<llvm::Intrinsic::ID> GeneralHandlingIntrinsicID = {
      Intrinsic::fshl,     Intrinsic::fshr,      Intrinsic::bswap,
      Intrinsic::ctlz,     Intrinsic::ctpop,     Intrinsic::cttz,
      Intrinsic::ushl_sat, Intrinsic::usub_sat,  Intrinsic::uadd_sat,
      Intrinsic::sshl_sat, Intrinsic::ssub_sat,  Intrinsic::sadd_sat,
      Intrinsic::maxnum,   Intrinsic::minnum,    Intrinsic::maximum,
      Intrinsic::minimum,  Intrinsic::nearbyint, Intrinsic::smin,
      Intrinsic::smax,     Intrinsic::umin,      Intrinsic::umax,
  };

  auto *TUD = AM->getFunctionDeclarations();
  clang::FunctionDecl *FD = nullptr;
  if (F.getIntrinsicID() == llvm::Intrinsic::memset) {
    if (auto F1 = AM->getFuncDeclaration("memset")) {
      return F1;
    }
    // create a declaration
    // void * memset ( void * ptr, int value, size_t num );
    // const int ParamSize = 3;
    const char *Names[] = {"ptr", "value", "num"};
    QualType ParamTys[3] = {getASTContext().VoidPtrTy, getASTContext().IntTy,
                            getASTContext().UnsignedLongTy};
    QualType RetTy = getASTContext().VoidPtrTy;

    FD = createFunctionDecl(TUD, "memset", Names, ParamTys, RetTy);
    TUD->addDecl(FD);
  } else if (F.getIntrinsicID() == llvm::Intrinsic::memcpy) {
    // call void @llvm.memcpy.p0i8.p0i8.i64(i8* %6, i8* inttoptr (i32 1136 to
    // i8*), i64 44, i1 false)

    if (auto F1 = AM->getFuncDeclaration("memcpy")) {
      return F1;
    }
    // void *memcpy(void *destination, const void *source, size_t num);
    const char *Names[] = {"destination", "source", "num"};
    QualType ParamTys[3] = {getASTContext().VoidPtrTy,
                            getASTContext().VoidPtrTy.withConst(),
                            getASTContext().UnsignedLongTy};
    QualType RetTy = getASTContext().VoidPtrTy;

    FD = createFunctionDecl(TUD, "memcpy", Names, ParamTys, RetTy);
    TUD->addDecl(FD);
  } else if (F.getIntrinsicID() == llvm::Intrinsic::fabs) {
    if (auto F1 = AM->getFuncDeclaration("fabs")) {
      return F1;
    }
    const char *Names[] = {"x"};
    QualType RetTy = getTypeBuilder().visitType(*F.getReturnType());
    QualType ParamTys[1] = {RetTy};

    FD = createFunctionDecl(TUD, "fabs", Names, ParamTys, RetTy);
    TUD->addDecl(FD);
  } else if (F.getIntrinsicID() == llvm::Intrinsic::stacksave) {
    // clang emits the stack save/restore pair for VLA-like allocations; map it
    // to the builtins of the same name so the printed C stays compilable.
    if (auto F1 = AM->getFuncDeclaration("__builtin_stack_save")) {
      return F1;
    }
    FD = createFunctionDecl(TUD, "__builtin_stack_save", {}, {},
                            getASTContext().VoidPtrTy);
    TUD->addDecl(FD);
  } else if (F.getIntrinsicID() == llvm::Intrinsic::stackrestore) {
    if (auto F1 = AM->getFuncDeclaration("__builtin_stack_restore")) {
      return F1;
    }
    const char *Names[] = {"addr"};
    QualType ParamTys[1] = {getASTContext().VoidPtrTy};
    FD = createFunctionDecl(TUD, "__builtin_stack_restore", Names, ParamTys,
                            getASTContext().VoidTy);
    TUD->addDecl(FD);
  } else if (F.getIntrinsicID() == llvm::Intrinsic::abs) {
    if (auto F1 = AM->getFuncDeclaration("abs")) {
      return F1;
    }
    const char *Names[] = {"x"};
    QualType RetTy = getASTContext().getIntTypeForBitwidth(
        F.getReturnType()->getIntegerBitWidth(), true);
    QualType ParamTys[1] = {RetTy};

    FD = createFunctionDecl(TUD, "abs", Names, ParamTys, RetTy);
    TUD->addDecl(FD);
  } else if (GeneralHandlingIntrinsicID.count(F.getIntrinsicID())) {
    // general handling
    auto CFName = escapeName(F.getName().str());
    if (auto F1 = AM->getFuncDeclaration(CFName.c_str())) {
      return F1;
    }
    QualType RetTy = getTypeBuilder().visitType(*F.getReturnType());
    std::list<std::array<char, 3>> NamesBuf;
    llvm::SmallVector<const char *> Names;
    llvm::SmallVector<QualType> ParamTys;
    long i = 1;
    for (auto &Arg : F.args()) {
      assert(i <= 9);
      NamesBuf.emplace_back();
      NamesBuf.back()[0] = 'a';
      NamesBuf.back()[1] = static_cast<char>(('0' + i));
      NamesBuf.back()[2] = '\x00';
      Names.push_back(NamesBuf.back().data());
      ParamTys.push_back(getTypeBuilder().visitType(*Arg.getType()));
      i++;
    }

    FD = createFunctionDecl(TUD, CFName.c_str(), Names, ParamTys, RetTy);
    TUD->addDecl(FD);
  } else if (F.getIntrinsicID() == llvm::Intrinsic::fmuladd) {
    // clang contracts `a * b + c` into llvm.fmuladd by default.  A fused call
    // is a legal choice for fmuladd (LangRef allows either), and fma/fmaf are
    // ordinary C library declarations.
    QualType RetTy = getTypeBuilder().visitType(*F.getReturnType());
    const bool IsFloat = F.getReturnType()->isFloatTy();
    assert((IsFloat || F.getReturnType()->isDoubleTy()) &&
           "fmuladd: only scalar float/double are handled");
    const char *FName = IsFloat ? "fmaf" : "fma";
    if (auto F1 = AM->getFuncDeclaration(FName)) {
      return F1;
    }
    const char *Names[] = {"x", "y", "z"};
    QualType ParamTys[] = {RetTy, RetTy, RetTy};
    FD = createFunctionDecl(TUD, FName, Names, ParamTys, RetTy);
    TUD->addDecl(FD);
  } else {
    // 未知 intrinsic：按 IR 的函数类型声明一个同名函数。以前这里 assert(false)，
    // release 下被编掉后返回 nullptr，调用点再解引用——静默 UB。声明成同名函数
    // 至少让打印可以继续，诊断里会列出这个 intrinsic 的名字。
    if (getOpts().strict) {
      assert(false && "unhandled intrinsic.");
    }
    Diags.warning("", F.getName(),
                  "unhandled intrinsic declared from its IR signature");
    auto CFName = escapeName(F.getName().str());
    llvm::SmallVector<std::string, 4> NameStorage;
    llvm::SmallVector<const char *, 4> Names;
    llvm::SmallVector<QualType, 4> ParamTys;
    for (auto &Arg : F.args()) {
      NameStorage.push_back("a" + std::to_string(Arg.getArgNo()));
      Names.push_back(NameStorage.back().c_str());
      ParamTys.push_back(getTypeBuilder().visitType(*Arg.getType()));
    }
    QualType RetTy = getTypeBuilder().visitType(*F.getReturnType());
    FD = createFunctionDecl(TUD, CFName.c_str(), Names, ParamTys, RetTy,
                            F.isVarArg());
    TUD->addDecl(FD);
  }
  return FD;
}

void SAContext::createDecls() {
  // visit all record definitions
  for (llvm::StructType *Ty : M.getIdentifiedStructTypes()) {
    // 之前这里无条件 errs() 一行 "Creating struct: ..."，交互循环每次重跑都会
    // 刷屏。结构性信息降级成 note，只进诊断 JSON。
    std::string TyText;
    llvm::raw_string_ostream TyOS(TyText);
    TyOS << *Ty;
    TyOS.flush();
    Diags.note("", TyText, "declaring IR struct type");
    // create RecordDecls
    TB.visitStructType(*Ty);
  }

  // TODO: add comments
  // getASTContext().addComment(
  //     clang::RawComment(getASTContext().getSourceManager(),
  //                       clang::SourceRange(), clang::CommentOptions(),
  //                       false));

  auto *TUD = AM->getFunctionDeclarations();
  // create function decls
  for (llvm::Function &F : M) {
    if (F.isIntrinsic()) {
      continue;
    }
    getIdentifierNamer().clearFuncCount();
    // llvm::errs() << "SAContext: Declare Function: " << F.getName() << "\n";

    // create function decl
    clang::IdentifierInfo *II =
        getIdentifierInfo(getIdentifierNamer().getFuncName(F));
    clang::FunctionProtoType::ExtProtoInfo EPI;
    EPI.Variadic = F.isVarArg();
    clang::FunctionDecl *FD = clang::FunctionDecl::Create(
        getASTContext(), TUD, clang::SourceLocation(), clang::SourceLocation(),
        II, TB.getFunctionType(F, EPI), nullptr, getStorageClass(F));

    // create function parameters
    llvm::SmallVector<clang::ParmVarDecl *, 8> Params;
    for (llvm::Argument &Arg : F.args()) {
      clang::IdentifierInfo *ArgII =
          getIdentifierInfo(getIdentifierNamer().getArgName(Arg));
      // 参数声明必须和 FD 的函数类型用同一套 ABI 规则，否则打印出来的
      // 参数类型会和函数类型不一致（`extern int printf(long, ...)`）。
      clang::ParmVarDecl *PVD = clang::ParmVarDecl::Create(
          getASTContext(), FD, clang::SourceLocation(), clang::SourceLocation(),
          ArgII, TB.getParamType(Arg), nullptr, clang::SC_None, nullptr);
      Params.push_back(PVD);
    }
    FD->setParams(Params);
    TUD->addDecl(FD);

    globalDecls.insert(std::make_pair(&F, FD));
  }

  // handle intrinsic functions
  for (llvm::Function &F : M) {
    if (F.getName().starts_with("llvm.dbg") ||
        F.getName().starts_with("llvm.lifetime") ||
        F.getName().starts_with("llvm.assume")) {
      continue;
    }
    if (isHandledOverflowIntrinsic(F)) {
      // handle it at the extractvalue inst.
      continue;
    }
    if (!F.isIntrinsic()) {
      continue;
    }
    // 未使用的 intrinsic 声明不需要进 C 产物：它们的参数/返回类型常常是
    // `<4 x i32>` 这类 C 里没有对应物的向量类型，为它们生成声明只会把
    // 降级占位（char[N]）带进输出，还可能引入非法签名。clang -O2 的 IR 在
    // 标量化后仍保留大量这种残留声明，跳过是安全的：没有调用点。
    if (F.use_empty()) {
      Diags.note("", F.getName(), "skipped unused intrinsic declaration");
      continue;
    }
    clang::FunctionDecl *FD = getIntrinsic(F);

    globalDecls.insert(std::make_pair(&F, FD));
  }

  TUD = AM->getGlobalDefinitions();
  // create global variable decls
  for (llvm::GlobalVariable &GV : M.globals()) {
    if (CT) {
      if (isSPByMetadata(&GV)) {
        if (GV.getNumUses() == 0) {
          continue;
        }
      }
    }
    clang::IdentifierInfo *II =
        getIdentifierInfo(getIdentifierNamer().getGlobName(GV));
    // LLVM 22 global pointers are opaque. Use the stored value type here so
    // array/struct globals keep their real declaration shape.
    QualType StorageTy = TB.visitType(*GV.getValueType());
    QualType PTy =
        StorageTy->getPointeeType().isNull() ? StorageTy : StorageTy->getPointeeType();

    if (!GV.getName().starts_with("table_") && CT != nullptr &&
        CT->hasType(&GV)) {
      QualType RecoveredTy = TB.getType(&GV);
      if (TB.isTypeCompatible(RecoveredTy, PTy)) {
        PTy = RecoveredTy;
      } else {
        QualType RecoveredPointeeTy = RecoveredTy->getPointeeType();
        if (!RecoveredPointeeTy.isNull() &&
            TB.isTypeCompatible(RecoveredPointeeTy, PTy)) {
          PTy = RecoveredPointeeTy;
        } else {
          PTy = RecoveredTy;
        }
      }
    }

    // C 不允许 void 变量。恢复结果是 bottom/void 时（LLVM 22 的不透明指针让
    // `getPointeeType` 拿到 void 很常见），按 IR 值的种类退回 void*/char。
    if (PTy->isVoidType()) {
      Diags.warning("", GV.getName(),
                    "global recovered as void; using pointer/char instead");
      PTy = GV.getValueType()->isPointerTy() ? getASTContext().VoidPtrTy
                                             : getASTContext().CharTy;
    }
    if (GV.isConstant()) {
      PTy = PTy.withConst();
    }
    clang::VarDecl *VD = clang::VarDecl::Create(
        getASTContext(), TUD, clang::SourceLocation(), clang::SourceLocation(),
        II, PTy, nullptr, getStorageClass(GV));

    TUD->addDecl(VD);
    globalDecls.insert(std::make_pair(&GV, VD));
  }

  // create global variable initializers
  // defer because initializer may refer to the address of globals that have not
  // created.
  for (llvm::GlobalVariable &GV : M.globals()) {
    if (!globalDecls.count(&GV)) {
      continue;
    }
    auto VD = getGlobalVarDecl(GV);
    if (GV.hasInitializer()) {
      VD->setInit(
          EB.visitInitializer(GV.getInitializer(), &GV, 0, VD->getType()));
    }
  }
}

void SAFuncContext::run() {
  // will not run over declaration
  assert(!Func.isDeclaration());
  Ctx.getIdentifierNamer().clearFuncCount();
  auto PrevFD = Ctx.getFunctionDecl(Func);
  assert(PrevFD != nullptr && "SAFuncContext::run: FunctionDecl is null, not "
                              "created by `SAContext::createDecls`?");
  // 1. build the CFGBlocks
  CFGBuilder Builder(*this, VarDecls);
  auto *TUD = Ctx.getASTManager().getFunctionDefinitions();

  // create function decl again, and set the previous declaration.
  clang::IdentifierInfo *II =
      Ctx.getIdentifierInfo(getSAContext().getIdentifierNamer().getFuncName(Func));
  clang::FunctionProtoType::ExtProtoInfo EPI;
  EPI.Variadic = Func.isVarArg();
  FD = clang::FunctionDecl::Create(
      getASTContext(), TUD, clang::SourceLocation(), clang::SourceLocation(),
      II, PrevFD->getType(), nullptr, SAContext::getStorageClass(Func));
  FD->setPreviousDeclaration(PrevFD);
  // 复用声明的 ParmVarDecl。以前这里不设置 params：FunctionDecl::getNumParams()
  // 读的是函数类型上的参数个数，而 ParamInfo 是空的，打印时等于越界读，得到
  // 的类型也可能和声明不一致（`void* arg_2` 的声明配 `long arg_2` 的定义）。
  FD->setParams(PrevFD->parameters());

  std::deque<llvm::BasicBlock *> TopoSort;
  for (llvm::po_iterator<llvm::BasicBlock *>
           I = po_begin(&Func.getEntryBlock()),
           IE = po_end(&Func.getEntryBlock());
       I != IE; ++I) {
    TopoSort.push_front(*I);
  }
  for (llvm::BasicBlock *bb : TopoSort) {
    // create initial CFGBlocks by converting each instructions (except for
    // Terminators) to Clang AST
    Builder.run(*bb);
  }
  Cfg->sanityCheck();

  // connect the edges
  // for if block, the true edge comes first in the successor list.
  // for switch block, first successor is the default branch, then the edge
  // sequences matches the switch expr list.
  for (llvm::BasicBlock &bb : Func) {
    auto term = bb.getTerminator();
    for (auto succ : llvm::successors(term)) {
      auto src = getBlock(bb);
      auto dst = getBlock(*succ);
      LLVM_DEBUG(llvm::dbgs() << "Adding edge from " << src->getBlockID()
                              << " to " << dst->getBlockID() << "\n");
      addEdge(src, dst);
    }
  }
  Cfg->sanityCheck();
  materializePhiRewrites();

  // // Create the stub exit block.
  // // TODO the exit block is currently not used. Edges to exit block are not
  // // maintained.
  // CFG::iterator Exit = Cfg->createBlock();
  // Cfg->setExit(*Exit);

  LLVM_DEBUG(llvm::dbgs() << "========" << Func.getName() << ": "
                          << "Before CFGCleaner ========"
                          << "\n");
  LLVM_DEBUG(Cfg->dump(getASTContext().getLangOpts(), getOpts().enableColor));

  // clean up empty blocks
  CFGCleaner CC(*this);
  CC.execute();

  LLVM_DEBUG(llvm::dbgs() << "========" << Func.getName() << ": "
                          << "Before Structural Analysis ========"
                          << "\n");
  LLVM_DEBUG(Cfg->dump(getASTContext().getLangOpts(), getOpts().enableColor));

  // create logical and/or
  CompoundConditionBuilder CCB(*this);
  CCB.execute();

  // ============== structural analysis ==============
  std::string_view StructurerName = getOpts().structurer;
  if (StructurerName.empty() ||
      notdec::backend::structuring::createStructurer(StructurerName) ==
          nullptr) {
    llvm::errs() << "SAFuncContext::run: unknown algorithm: "
                 << getOpts().structurer << "\n";
    std::abort();
  }
  StructuringDriver SA(*this, StructurerName);
  SA.execute();

  LLVM_DEBUG(llvm::dbgs() << "========" << Func.getName() << ": "
                          << "After Structural Analysis ========"
                          << "\n");
  LLVM_DEBUG(Cfg->dump(getASTContext().getLangOpts(), getOpts().enableColor));

  if (Cfg->size() > 1) {
    GotoFallback SA(*this);
    SA.execute();
  }

  // Finalize steps
  // After structural analysis, if things goes well, the CFG should have only
  // one linear block. But we still pick up other blocks if there are any.
  std::set<CFGBlock *> visited;
  std::vector<clang::Stmt *> Stmts = std::move(VarDecls);

  assert(&Cfg->front() == &Cfg->getEntry());
  for (auto BB : *Cfg) {
    // add labelStmt
    StmtCFGPass::addAllStmtTo(BB, Stmts, true);
  }

  // create a compound stmt as function body
  auto CS = clang::CompoundStmt::Create(
      getASTContext(), Stmts, clang::FPOptionsOverride(),
      clang::SourceLocation(), clang::SourceLocation());
  FD->setBody(CS);
  TUD->addDecl(FD);
}

SAFuncContext::SAFuncContext(SAContext &Ctx, llvm::Function &Func,
                             llvm::FunctionAnalysisManager &FAM)
    : Ctx(Ctx), Func(Func), FAM(FAM), TB(Ctx.getTypeBuilder()) {
  Cfg = std::make_unique<CFG>();
  Names = std::make_unique<llvm::StringSet<>>();
}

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

const Options &SAFuncContext::getOpts() const { return Ctx.getOpts(); }

} // namespace notdec::llvm2c
