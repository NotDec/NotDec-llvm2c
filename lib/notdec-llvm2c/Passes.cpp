#include "notdec-llvm2c/Passes.h"

#include <llvm/ADT/PostOrderIterator.h>
#include <llvm/ADT/SmallVector.h>
#include <llvm/IR/CFG.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/Dominators.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/Verifier.h>
#include <llvm/Support/Debug.h>
#include <llvm/Transforms/Utils/BasicBlockUtils.h>

#include "notdec-llvm2c/Utils.h"

#define DEBUG_TYPE "notdec-backend-passes"

namespace notdec::llvm2c {

// C 后端的 IR 预处理 pass 实现。这些 pass 只依赖 LLVM IR，不涉及 clang AST：
// demoteSSA 把 PHI 降到分配槽，CanonicalizeGEPPass 把不可读的 GEP 折叠成字节
// 偏移，AdjustCFGPass 清理 CFG 形状，RetDupPass 复制返回块。

/// Run the RegToMemPass to demote SSA to memory, i.e., eliminate Phi nodes.
void demoteSSA(llvm::Module &M, llvm::ModuleAnalysisManager &MAM) {
  // llvm::errs() << "demoteSSA\n";
  using namespace llvm;

  ModulePassManager MPM;

  MPM.addPass(createModuleToFunctionPassAdaptor(AdjustCFGPass()));
  // MPM.addPass(VerifierPass());
  MPM.addPass(createModuleToFunctionPassAdaptor(RetDupPass()));
  // MPM.addPass(VerifierPass());
  MPM.addPass(createModuleToFunctionPassAdaptor(DemotePhiPass()));
  // MPM.addPass(VerifierPass());
  MPM.addPass(createModuleToFunctionPassAdaptor(AdjustCFGPass()));
  MPM.run(M, MAM);
}

// ===============
// Pass
// ===============

/*
In InstCombinerImpl::mergeStoreIntoSuccessor

*/

llvm::Value *PhiHaveAddress(llvm::PHINode *P) {
  if (auto SI = llvm::dyn_cast<llvm::StoreInst>(P->getNextNode())) {
    if (SI->getValueOperand() == P) {
      auto Ret = SI->getPointerOperand();
      llvm::AllocaInst *AI = nullptr;
      if ((AI = llvm::dyn_cast<llvm::AllocaInst>(Ret)) &&
          AI->getParent()->isEntryBlock()) {
        SI->eraseFromParent();
        return Ret;
      }
    }
  }
  return nullptr;
}

/// DemotePHIToStack - This function takes a virtual register computed by a PHI
/// node and replaces it with a slot in the stack frame allocated via alloca.
/// The PHI node is deleted. It returns the pointer to the alloca inserted.
llvm::Value *DemotePHIToStack2(llvm::PHINode *P,
                               llvm::Instruction *AllocaPoint) {
  using namespace llvm;
  if (P->use_empty()) {
    P->eraseFromParent();
    return nullptr;
  }

  const DataLayout &DL = P->getModule()->getDataLayout();

  // Create a stack slot to hold the value.
  Value *Slot = nullptr;
  if ((Slot = PhiHaveAddress(P))) {
  } else if (AllocaPoint) {
    Slot = new AllocaInst(P->getType(), DL.getAllocaAddrSpace(), nullptr,
                          P->getName() + ".reg2mem", AllocaPoint);
  } else {
    Function *F = P->getParent()->getParent();
    Slot =
        new AllocaInst(P->getType(), DL.getAllocaAddrSpace(), nullptr,
                       P->getName() + ".reg2mem", &F->getEntryBlock().front());
  }

  // Iterate over each operand inserting a store in each predecessor.
  for (unsigned i = 0, e = P->getNumIncomingValues(); i < e; ++i) {
    if (InvokeInst *II = dyn_cast<InvokeInst>(P->getIncomingValue(i))) {
      assert(II->getParent() != P->getIncomingBlock(i) &&
             "Invoke edge not supported yet");
      (void)II;
    }
    new StoreInst(P->getIncomingValue(i), Slot,
                  P->getIncomingBlock(i)->getTerminator());
  }

  // Insert a load in place of the PHI and replace all uses.
  BasicBlock::iterator InsertPt = P->getIterator();

  for (; isa<PHINode>(InsertPt) || InsertPt->isEHPad(); ++InsertPt)
    /* empty */; // Don't insert before PHI nodes or landingpad instrs.

  Value *V =
      new LoadInst(P->getType(), Slot, P->getName() + ".reload", &*InsertPt);
  P->replaceAllUsesWith(V);

  // Delete PHI.
  P->eraseFromParent();
  return Slot;
}

llvm::PreservedAnalyses DemotePhiPass::run(llvm::Function &F,
                                           llvm::FunctionAnalysisManager &) {
  using namespace llvm;
  // Insert all new allocas into entry block.
  BasicBlock *BBEntry = &F.getEntryBlock();
  if (!pred_empty(BBEntry)) {
    auto NewEntry = BasicBlock::Create(F.getContext(), "entry", &F, BBEntry);
    BranchInst::Create(BBEntry, NewEntry);
    BBEntry = NewEntry;
  }

  // Find first non-alloca instruction and create insertion point. This is
  // safe if block is well-formed: it always have terminator, otherwise
  // we'll get and assertion.
  BasicBlock::iterator I = BBEntry->begin();
  while (isa<AllocaInst>(I))
    ++I;

  CastInst *AllocaInsertionPoint = new BitCastInst(
      Constant::getNullValue(Type::getInt32Ty(F.getContext())),
      Type::getInt32Ty(F.getContext()), "reg2mem alloca point", &*I);
  std::list<Instruction *> WorkList;
  // Find all phi's
  for (BasicBlock &BB : F)
    for (auto &Phi : BB.phis())
      WorkList.push_front(&Phi);

  // Demote phi nodes
  for (Instruction *I : WorkList)
    DemotePHIToStack2(cast<PHINode>(I), AllocaInsertionPoint);
  return llvm::PreservedAnalyses::none();
}

namespace {

// 判断一个 GEP 是否已经是"可读访问"形式，不需要折叠成字节偏移。
// 保留：`gep T, ptr %p, i64 0, i64 <const>`（T 为 struct）和
//       `gep T, ptr %p, i64 0, i64 <i>`（T 为数组）。
bool isReadableGEPShape(llvm::GetElementPtrInst &GEP) {
  using namespace llvm;
  if (GEP.hasAllZeroIndices()) {
    return true;
  }
  // 已经是字节偏移形式。
  if (GEP.getNumIndices() == 1 && GEP.getSourceElementType()->isIntegerTy(8)) {
    return true;
  }
  if (GEP.getNumIndices() != 2) {
    return false;
  }
  auto *Zero = dyn_cast<ConstantInt>(GEP.getOperand(1));
  if (Zero == nullptr || !Zero->isZero()) {
    return false;
  }
  auto *SourceTy = GEP.getSourceElementType();
  if (isa<StructType>(SourceTy)) {
    // 结构体字段索引必须是常量。
    return isa<ConstantInt>(GEP.getOperand(2));
  }
  return isa<ArrayType>(SourceTy) || isa<FixedVectorType>(SourceTy);
}

// 把 GEP 折叠成 `gep i8, ptr %base, i64 %off`。返回 false 表示这个 GEP 的
// 索引不是纯整数（例如向量索引），保持原样。
bool canonicalizeGEP(llvm::GetElementPtrInst &GEP, const llvm::DataLayout &DL) {
  using namespace llvm;
  for (Value *Idx : GEP.indices()) {
    if (!Idx->getType()->isIntegerTy()) {
      return false;
    }
  }
  if (!GEP.getSourceElementType()->isSized()) {
    return false;
  }

  int64_t ConstOff = 0;
  llvm::SmallVector<std::pair<llvm::Value *, int64_t>, 4> Terms;
  llvm::Type *CurTy = GEP.getSourceElementType();
  for (unsigned i = 0; i < GEP.getNumIndices(); ++i) {
    Value *Idx = GEP.getOperand(i + 1);
    int64_t Stride = 0;
    if (i == 0) {
      Stride = static_cast<int64_t>(DL.getTypeAllocSize(CurTy).getFixedValue());
    } else if (auto *AT = dyn_cast<ArrayType>(CurTy)) {
      Stride = static_cast<int64_t>(
          DL.getTypeAllocSize(AT->getElementType()).getFixedValue());
      CurTy = AT->getElementType();
    } else if (auto *VT = dyn_cast<FixedVectorType>(CurTy)) {
      Stride = static_cast<int64_t>(
          DL.getTypeAllocSize(VT->getElementType()).getFixedValue());
      CurTy = VT->getElementType();
    } else if (auto *ST = dyn_cast<StructType>(CurTy)) {
      auto *CI = dyn_cast<ConstantInt>(Idx);
      if (CI == nullptr) {
        return false;
      }
      const uint64_t FieldIndex = CI->getValue().getZExtValue();
      if (FieldIndex >= ST->getNumElements()) {
        return false;
      }
      ConstOff += static_cast<int64_t>(
          DL.getStructLayout(ST)->getElementOffset(FieldIndex));
      CurTy = ST->getElementType(FieldIndex);
      continue;
    } else {
      return false;
    }

    if (auto *CI = dyn_cast<ConstantInt>(Idx)) {
      ConstOff += CI->getValue().getSExtValue() * Stride;
    } else {
      Terms.emplace_back(Idx, Stride);
    }
  }

  IRBuilder<> B(&GEP);
  auto *I64Ty = B.getInt64Ty();
  // 常量部分为 0 且存在动态项时不生成 `0 + x` 这样的噪音。
  Value *Off = (ConstOff == 0 && !Terms.empty())
                   ? nullptr
                   : B.getInt64(static_cast<uint64_t>(ConstOff));
  for (auto &Term : Terms) {
    Value *Idx = Term.first;
    if (Idx->getType() != I64Ty) {
      // GEP 语义：索引按指针位宽做符号扩展/截断。
      Idx = B.CreateSExtOrTrunc(Idx, I64Ty, "gep.idx");
    }
    if (Term.second != 1) {
      Idx = B.CreateMul(Idx, B.getInt64(static_cast<uint64_t>(Term.second)),
                        "gep.off");
    }
    Off = Off == nullptr ? Idx : B.CreateAdd(Off, Idx, "gep.off");
  }
  if (Off == nullptr) {
    Off = B.getInt64(0);
  }
  Value *NewGEP = B.CreateGEP(B.getInt8Ty(), GEP.getPointerOperand(), Off);
  GEP.replaceAllUsesWith(NewGEP);
  GEP.eraseFromParent();
  return true;
}

} // namespace

llvm::PreservedAnalyses
CanonicalizeGEPPass::run(llvm::Function &F, llvm::FunctionAnalysisManager &) {
  using namespace llvm;
  const DataLayout &DL = F.getParent()->getDataLayout();
  llvm::SmallVector<llvm::GetElementPtrInst *, 16> Worklist;
  for (BasicBlock &BB : F) {
    for (Instruction &I : BB) {
      if (auto *GEP = dyn_cast<GetElementPtrInst>(&I)) {
        if (!isReadableGEPShape(*GEP)) {
          Worklist.push_back(GEP);
        }
      }
    }
  }
  bool Changed = false;
  for (auto *GEP : Worklist) {
    Changed |= canonicalizeGEP(*GEP, DL);
  }
  return Changed ? llvm::PreservedAnalyses::none()
                 : llvm::PreservedAnalyses::all();
}

// https://github.com/llvm/llvm-project/blob/7cf1fef45f13991e2d3b97e0612cfb88bf906a50/llvm/examples/IRTransforms/SimplifyCFG.cpp#L63
static bool removeDeadBlocks_v1(llvm::Function &F) {
  using namespace llvm;
  bool Changed = false;

  // Remove trivially dead blocks.
  for (BasicBlock &BB : make_early_inc_range(F)) {
    // Skip blocks we know to not be trivially dead. We know a block is
    // guaranteed to be dead, iff it is neither the entry block nor
    // has any predecessors.
    if (&F.getEntryBlock() == &BB || !pred_empty(&BB))
      continue;

    // Notify successors of BB that BB is going to be removed. This removes
    // incoming values from BB from PHIs in the successors. Note that this will
    // not actually remove BB from the predecessor lists of its successors.
    for (BasicBlock *Succ : successors(&BB))
      Succ->removePredecessor(&BB);
    // TODO: Find a better place to put such small variations.
    // Alternatively, we can update the PHI nodes manually:
    // for (PHINode &PN : make_early_inc_range(Succ->phis()))
    //  PN.removeIncomingValue(&BB);

    // Replace all instructions in BB with an undef constant. The block is
    // unreachable, so the results of the instructions should never get used.
    while (!BB.empty()) {
      Instruction &I = BB.back();
      I.replaceAllUsesWith(UndefValue::get(I.getType()));
      I.eraseFromParent();
    }

    // Finally remove the basic block.
    BB.eraseFromParent();
    Changed = true;
  }

  return Changed;
}

static bool mergeIntoSinglePredecessor_v1(llvm::Function &F) {
  using namespace llvm;
  bool Changed = false;

  // Merge blocks with single predecessors.
  for (BasicBlock &BB : make_early_inc_range(F)) {
    BasicBlock *Pred = BB.getSinglePredecessor();
    // Make sure  BB has a single predecessor Pred and BB is the single
    // successor of Pred.
    if (!Pred || Pred->getSingleSuccessor() != &BB)
      continue;

    // Do not try to merge self loops. That can happen in dead blocks.
    if (Pred == &BB)
      continue;

    // Need to replace it before nuking the branch.
    BB.replaceAllUsesWith(Pred);
    // PHI nodes in BB can only have a single incoming value. Remove them.
    for (PHINode &PN : make_early_inc_range(BB.phis())) {
      assert(PN.getNumIncomingValues() == 1);
      PN.replaceAllUsesWith(PN.getIncomingValue(0));
      PN.eraseFromParent();
    }
    // Move all instructions from BB to Pred.
    for (Instruction &I : make_early_inc_range(BB))
      I.moveBefore(Pred->getTerminator());

    // Remove the Pred's terminator (which jumped to BB). BB's terminator
    // will become Pred's terminator.
    Pred->getTerminator()->eraseFromParent();
    BB.eraseFromParent();

    Changed = true;
  }

  return Changed;
}

static bool simplifyCondBrSameLabel(llvm::Function &F) {
  using namespace llvm;
  bool Changed = false;
  for (BasicBlock &BB : make_early_inc_range(F)) {
    if (auto br = dyn_cast<BranchInst>(BB.getTerminator())) {
      if (br->isConditional() && br->getSuccessor(0) == br->getSuccessor(1)) {
        BranchInst::Create(br->getSuccessor(0), br);
        br->eraseFromParent();
        Changed = true;
      }
    }
  }
  return Changed;
}

// eliminate a block with only uncond br.
static bool eliminateEmptyBr(llvm::Function &F) {
  using namespace llvm;
  bool Changed = false;
  // Remove blocks with single successors.
  for (BasicBlock &BB : make_early_inc_range(F)) {
    if (BB.isEntryBlock()) {
      continue;
    }
    BasicBlock *Succ = BB.getSingleSuccessor();
    // Make sure BB has a single successor Succ and BB is empty
    if (!Succ || BB.size() > 1)
      continue;
    assert(isa<BranchInst>(BB.front()));
    assert(cast<BranchInst>(BB.front()).isUnconditional());

    // If there is phi nodes.
    if (!Succ->phis().empty()) {
      // cannot eliminate entry block if there is a phi. Because entry block
      // cannot have phi nodes.
      if (BB.isEntryBlock()) {
        continue;
      }
      // Cannot handle multiple phi nodes.
      if (pred_size(&BB) > 1) {
        continue;
      }
      auto Pred = *pred_begin(&BB);
      if (Pred->isEntryBlock()) {
        continue;
      }
      // Check if Succ's phi, have different incoming values for BB and
      // Pred, then we cannot eliminate the block
      bool canEliminate = true;
      for (PHINode &PN : Succ->phis()) {
        Value *BBVal = nullptr;
        Value *PredVal = nullptr;
        auto BBInd = PN.getBasicBlockIndex(&BB);
        // PredInd is likely to be -1
        auto PredInd = PN.getBasicBlockIndex(Pred);
        if (BBInd >= 0) {
          BBVal = PN.getIncomingValue(BBInd);
        }
        if (PredInd >= 0) {
          PredVal = PN.getIncomingValue(PredInd);
        }

        if (BBVal != nullptr && PredVal != nullptr) {
          canEliminate = false;
        }
        if (!canEliminate)
          break;
      }
      if (!canEliminate)
        continue;

      Pred->getTerminator()->replaceSuccessorWith(&BB, Succ);
      Succ->replacePhiUsesWith(&BB, Pred);
      BB.eraseFromParent();
      Changed = true;
    } else {
      if (Succ == &BB) {
        continue;
      }
      BB.replaceAllUsesWith(Succ);
      // for (BasicBlock *Pred : make_early_inc_range(predecessors(&BB))) {
      //   Pred->getTerminator()->replaceSuccessorWith(&BB, Succ);
      // }

      if (!BB.materialized_use_empty()) {
        errs() << "While deleting BasicBlock: %" << BB.getName() << "\n";
        for (auto *U : BB.users())
          errs() << "Use still stuck around after Def is destroyed:" << *U
                 << "\n";
      }
      BB.eraseFromParent();
      Changed = true;
    }
  }

  return Changed;
}

llvm::PreservedAnalyses AdjustCFGPass::run(llvm::Function &F,
                                           llvm::FunctionAnalysisManager &) {
  bool Changed;
  do {
    Changed = false;
    Changed |= removeDeadBlocks_v1(F);
    // if (llvm::verifyFunction(F, &llvm::errs())) {
    //   assert(false && "Broken Function!");
    // }
    Changed |= mergeIntoSinglePredecessor_v1(F);
    // if (llvm::verifyFunction(F, &llvm::errs())) {
    //   assert(false && "Broken Function!");
    // }
    Changed |= eliminateEmptyBr(F);
    // if (llvm::verifyFunction(F, &llvm::errs())) {
    //   assert(false && "Broken Function!");
    // }
    Changed |= simplifyCondBrSameLabel(F);
    // if (llvm::verifyFunction(F, &llvm::errs())) {
    //   assert(false && "Broken Function!");
    // }
  } while (Changed);
  return llvm::PreservedAnalyses::none();
}

static llvm::Value *matchReturn(llvm::BasicBlock &BB) {
  auto it = BB.begin();
  if (auto *r = llvm::dyn_cast<llvm::ReturnInst>(&*it)) {
    return r->getReturnValue();
  }
  if (auto *p = llvm::dyn_cast<llvm::PHINode>(&*it)) {
    it++;
    if (auto *r = llvm::dyn_cast<llvm::ReturnInst>(&*it)) {
      if (p->hasOneUse() && r->getReturnValue() == p) {
        return p;
      }
    }
  }
  return nullptr;
}

llvm::PreservedAnalyses RetDupPass::run(llvm::Function &F,
                                        llvm::FunctionAnalysisManager &) {
  using namespace llvm;
  auto &C = F.getContext();
  IRBuilder<> builder(C);
  std::vector<llvm::BasicBlock *> BBS;
  for (auto &B : F) {
    BBS.push_back(&B);
  }
  for (auto B : BBS) {
    // match the block with only phi and return
    auto r = matchReturn(*B);
    if (r == nullptr) {
      continue;
    }
    std::set<llvm::BasicBlock *> preds(pred_begin(B), pred_end(B));
    if (preds.size() > 1) {
      for (auto pred : preds) {
        if (pred->getSingleSuccessor() == B) {
          auto br = pred->getTerminator();
          builder.SetInsertPoint(br);
          PHINode *p = nullptr;
          if ((p = llvm::dyn_cast<llvm::PHINode>(r)) && p->getParent() == B) {
            auto rv = p->getIncomingValueForBlock(pred);
            builder.CreateRet(rv);
          } else {
            builder.CreateRet(r);
          }
          B->removePredecessor(pred, true);
          br->eraseFromParent();
        } else {
          BasicBlock *N = BasicBlock::Create(C, B->getName() + "_dup", &F, B);
          builder.SetInsertPoint(N);
          if (auto *p = llvm::dyn_cast<llvm::PHINode>(r)) {
            if (p->getParent() == B) {
              auto rv = p->getIncomingValueForBlock(pred);
              builder.CreateRet(rv);
            } else {
              builder.CreateRet(r);
            }
          } else {
            builder.CreateRet(r);
          }
          // update the pred
          B->removePredecessor(pred, true);
          pred->getTerminator()->replaceSuccessorWith(B, N);
        }
      }

      assert(B->hasNPredecessors(0));
      assert(B->getNumUses() == 0);
      // std::vector<Instruction *> Vec;
      // for (auto &I : *B) {
      //   Vec.push_back(&I);
      // }
      // for (auto It = Vec.rbegin(); It != Vec.rend(); It++) {
      //   (*It)->eraseFromParent();
      // }
      B->eraseFromParent();
    }
  }
  return PreservedAnalyses::none();
}

} // namespace notdec::llvm2c
