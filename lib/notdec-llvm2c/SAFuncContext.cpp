// SAFuncContext：每个函数一份的 C 侧状态（表达式缓存、PHI 重写、语句 CFG、
// 结构恢复流水线入口 run()）。
//
// 从 StructuralAnalysis.cpp 拆出来的：语句 CFG 的构建/清理都在这里，
// 模块级声明在 SAContext.cpp。

#include <clang/AST/ASTContext.h>
#include <clang/AST/Decl.h>
#include <clang/AST/Expr.h>
#include <clang/AST/Stmt.h>
#include <clang/AST/Type.h>
#include <clang/Analysis/CFG.h>
#include <clang/Basic/TokenKinds.h>
#include <llvm/ADT/PostOrderIterator.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/Type.h>

#include "ASTManager.h"
#include "notdec-backends/Core/HType.h"
#include "notdec-backends/Core/Utils.h"
#include "notdec-backends/Core/ValueUseAnalysis.h"
#include "notdec-llvm2c/CFG.h"
#include "notdec-llvm2c/Interface.h"
#include "notdec-llvm2c/StructuralAnalysis.h"
#include "notdec-llvm2c/TypeManager.h"
#include "notdec-llvm2c/Utils.h"
#include <llvm/Support/raw_ostream.h>

#include "notdec-backends/Structuring/StructurerRegistry.h"
#include "notdec-llvm2c/CBackendHelpers.h"
#include "notdec-llvm2c/CompoundConditionBuilder.h"
#include "notdec-llvm2c/GotoFallback.h"
#include "notdec-llvm2c/StructuringDriver.h"

#define DEBUG_TYPE "sa-func-context"

namespace notdec::llvm2c {

IdentifierNamer &SAFuncContext::getIdentifierNamer() {
  return getSAContext().getIdentifierNamer();
}

clang::Expr *SAFuncContext::cacheExpr(llvm::Instruction &Inst,
                                      clang::Expr *Expr, CFGBlock &block,
                                      QualType Ty, std::optional<size_t> Slot) {
  auto &ASTCtx = getASTContext();
  if (Ty.isNull()) {
    Ty = toLValueType(ASTCtx, Expr->getType());
  }
  // Decay array/function types to pointers first: after decay they are valid
  // temporary variable types and must not be mistaken for non-instantiable.
  if (!Ty.isNull() && Ty->canDecayToPointerType()) {
    Ty = ASTCtx.getDecayedType(Ty);
  }
  // C local variables must be instantiable complete object types. A non-void
  // LLVM result must never be cached as void/incomplete/function type (for
  // example an indirect call returning i64 but typed `void` would declare
  // `void v1;`). Fall back to the IR result type, then unsigned long.
  auto IsNonInstantiable = [](clang::QualType QT) {
    return QT.isNull() || QT->isVoidType() || QT->isIncompleteType() ||
           QT->isFunctionType();
  };
  if (!Inst.getType()->isVoidTy()) {
    if (IsNonInstantiable(Ty)) {
      Ty = TB.visitType(*Inst.getType());
      if (!Ty.isNull() && Ty->canDecayToPointerType()) {
        Ty = ASTCtx.getDecayedType(Ty);
      }
      if (IsNonInstantiable(Ty)) {
        Ty = ASTCtx.UnsignedLongTy;
      }
    }
  }
  // A void source expression cannot be used as a cast operand. Ensure the
  // temporary still has an instantiable object type so the zero RHS below is
  // legal C.
  if (Expr->getType()->isVoidType() && IsNonInstantiable(Ty)) {
    Ty = ASTCtx.UnsignedLongTy;
  }
  // This local is an uninitialized temporary that is assigned immediately
  // below. Strip only top-level const so the assignment remains writable;
  // pointee const (for example `const char *`) must be preserved.
  Ty = stripTopLevelObjectConst(ASTCtx, Ty);

  // Create a local variable for it, in order to be faithful to the IR.
  auto Name = getIdentifierNamer().getTempName(Inst, Ty);
  clang::IdentifierInfo *II2 = getIdentifierInfo(Name);

  clang::VarDecl *Decl = clang::VarDecl::Create(
      ASTCtx, FD, clang::SourceLocation(), clang::SourceLocation(), II2, Ty,
      nullptr, clang::SC_None);

  clang::DeclStmt *DS = new (ASTCtx)
      clang::DeclStmt(clang::DeclGroupRef(Decl), clang::SourceLocation(),
                      clang::SourceLocation());
  VarDecls.push_back(DS);

  // A void source expression (for example a call whose C declaration returns
  // void while the LLVM result is non-void) cannot be cast: `(long)void_call()`
  // is invalid C. Emit the expression as its own statement to preserve side
  // effects, then assign a legal zero value of the temporary's type.
  if (Expr->getType()->isVoidType()) {
    addStmt(block, *Expr, Inst, Slot);
    clang::Expr *Zero = nullptr;
    if (Ty->isAggregateType()) {
      // `(T){0}` zero-initializes records/unions/arrays via a compound literal.
      clang::Expr *ZeroInit = clang::IntegerLiteral::Create(
          ASTCtx, llvm::APInt(32, 0, false), ASTCtx.IntTy,
          clang::SourceLocation());
      clang::Expr *Inits[] = {ZeroInit};
      auto *Init = new (ASTCtx) clang::InitListExpr(
          ASTCtx, clang::SourceLocation(), Inits, clang::SourceLocation());
      Zero = new (ASTCtx) clang::CompoundLiteralExpr(
          clang::SourceLocation(), ASTCtx.getTrivialTypeSourceInfo(Ty), Ty,
          clang::VK_LValue, Init, false);
    } else {
      clang::Expr *ZeroInit = clang::IntegerLiteral::Create(
          ASTCtx, llvm::APInt(32, 0, false), ASTCtx.IntTy,
          clang::SourceLocation());
      Zero = TB.checkCast(ZeroInit, Ty);
    }
    clang::Expr *assign = createBinaryOperator(
        ASTCtx, makeDeclRefExpr(Decl), Zero, clang::BO_Assign, Decl->getType(),
        clang::VK_LValue);
    // Do not reuse Slot: the slot was already filled with the void expression.
    addStmt(block, *assign, Inst);
    return makeDeclRefExpr(Decl);
  }

  clang::Expr *assign = createBinaryOperator(
      ASTCtx, makeDeclRefExpr(Decl), TB.checkCast(Expr, Ty), clang::BO_Assign,
      Decl->getType(), clang::VK_LValue);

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

clang::ASTContext &SAFuncContext::getASTContext() {
  return Ctx.getASTContext();
}

void SAFuncContext::run() {
  // will not run over declaration
  assert(!Func.isDeclaration());
  Ctx.getIdentifierNamer().clearFuncCount();
  Ctx.getIdentifierNamer().setCurrentFunction(Func.getName());
  Ctx.getIdentifierNamer().reserveFunctionNames(Func);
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

  // Local temporary coalescing / redundant-copy cleanup runs on the final
  // rendered C AST. Semantic IR names and interactive locals[] override
  // default/target names are protected so naming reports stay consistent.
  {
    IdentifierNamer &Namer = getIdentifierNamer();
    LocalVarCoalescingOptions CoalescingOpts;
    for (const auto &Entry : Namer.SemanticNames) {
      CoalescingOpts.ProtectedVarNames.insert(Entry);
    }
    auto OverrideIt =
        Namer.LocalNameOverrides.find(Namer.CurrentFunctionName);
    if (OverrideIt != Namer.LocalNameOverrides.end()) {
      for (const auto &Entry : OverrideIt->second) {
        CoalescingOpts.ProtectedVarNames.insert(Entry.first);
        if (!Entry.second.empty()) {
          CoalescingOpts.ProtectedVarNames.insert(Entry.second);
        }
      }
    }
    coalesceLocalVariables(getASTContext(), FD, CoalescingOpts);
  }
  TUD->addDecl(FD);
}

SAFuncContext::SAFuncContext(SAContext &Ctx, llvm::Function &Func,
                             llvm::FunctionAnalysisManager &FAM)
    : Ctx(Ctx), Func(Func), FAM(FAM), TB(Ctx.getTypeBuilder()) {
  Cfg = std::make_unique<CFG>();
  Names = std::make_unique<llvm::StringSet<>>();
}

const Options &SAFuncContext::getOpts() const { return Ctx.getOpts(); }

} // namespace notdec::llvm2c
