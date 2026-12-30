#include "notdec-llvm2c/Passes.h"

#include <algorithm>
#include <deque>
#include <utility>
#include <vector>

#include <llvm/ADT/BitVector.h>
#include <llvm/ADT/DenseMap.h>
#include <llvm/ADT/DenseSet.h>
#include <llvm/ADT/PostOrderIterator.h>
#include <llvm/ADT/SmallPtrSet.h>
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
#include <llvm/Transforms/Utils/Cloning.h>
#include <llvm/Transforms/Utils/ValueMapper.h>

#include "notdec-llvm2c/Interface.h"
#include "notdec-llvm2c/Utils.h"

#define DEBUG_TYPE "notdec-backend-passes"

namespace notdec::llvm2c {

// C 后端的 IR 预处理 pass 实现。这些 pass 只依赖 LLVM IR，不涉及 clang AST：
// demoteSSA 把 PHI 降到分配槽，CanonicalizeGEPPass 把不可读的 GEP 折叠成字节
// 偏移，AdjustCFGPass 清理 CFG 形状，RetDupPass 复制返回块。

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

static bool hasPhiAddressSlot(llvm::PHINode *P) {
  using namespace llvm;
  if (auto *SI = dyn_cast<StoreInst>(P->getNextNode())) {
    if (SI->getValueOperand() == P) {
      if (auto *AI = dyn_cast<AllocaInst>(SI->getPointerOperand())) {
        return AI->getParent()->isEntryBlock();
      }
    }
  }
  return false;
}

llvm::PreservedAnalyses DemotePhiPass::run(llvm::Function &F,
                                           llvm::FunctionAnalysisManager &) {
  using namespace llvm;
  if (F.empty()) {
    return PreservedAnalyses::all();
  }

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

  // Special PHIs that are immediately stored into an entry-block alloca keep
  // their existing address slot and are handled separately (no coalescing).
  DenseSet<const PHINode *> SpecialPhis;
  SmallVector<PHINode *, 16> SpecialPhiList;
  for (BasicBlock &BB : F) {
    for (PHINode &PN : BB.phis()) {
      if (hasPhiAddressSlot(&PN)) {
        SpecialPhis.insert(&PN);
        SpecialPhiList.push_back(&PN);
      }
    }
  }

  // Trivially dead candidate PHIs are erased without allocating a slot.
  bool RemovedDead = true;
  while (RemovedDead) {
    RemovedDead = false;
    for (BasicBlock &BB : F) {
      for (auto It = BB.begin(); It != BB.end() && isa<PHINode>(&*It);) {
        PHINode *PN = cast<PHINode>(&*It++);
        if (SpecialPhis.contains(PN))
          continue;
        if (PN->use_empty()) {
          PN->eraseFromParent();
          RemovedDead = true;
        }
      }
    }
  }

  std::vector<BasicBlock *> Blocks;
  DenseMap<const BasicBlock *, unsigned> BlockIndex;
  for (BasicBlock &BB : F) {
    BlockIndex[&BB] = static_cast<unsigned>(Blocks.size());
    Blocks.push_back(&BB);
  }

  std::vector<PHINode *> Phis;
  DenseMap<const PHINode *, unsigned> PhiIndex;
  for (BasicBlock &BB : F) {
    for (PHINode &PN : BB.phis()) {
      if (SpecialPhis.contains(&PN))
        continue;
      PhiIndex[&PN] = static_cast<unsigned>(Phis.size());
      Phis.push_back(&PN);
    }
  }

  const unsigned NumBlocks = static_cast<unsigned>(Blocks.size());
  const unsigned NumPhis = static_cast<unsigned>(Phis.size());

  std::vector<BitVector> Def(NumBlocks, BitVector(NumPhis, false));
  std::vector<BitVector> RawUse(NumBlocks, BitVector(NumPhis, false));
  for (unsigned i = 0; i < NumPhis; ++i) {
    unsigned BI = BlockIndex[Phis[i]->getParent()];
    Def[BI].set(i);
  }

  auto AddUse = [&](Value *V, const BasicBlock *UseBB) {
    auto *PN = dyn_cast<PHINode>(V);
    if (PN == nullptr)
      return;
    auto PIt = PhiIndex.find(PN);
    if (PIt == PhiIndex.end())
      return;
    auto BIt = BlockIndex.find(UseBB);
    if (BIt == BlockIndex.end())
      return;
    RawUse[BIt->second].set(PIt->second);
  };

  for (BasicBlock *BB : Blocks) {
    for (Instruction &Inst : *BB) {
      if (isa<PHINode>(&Inst))
        continue;
      for (unsigned OpIdx = 0; OpIdx < Inst.getNumOperands(); ++OpIdx) {
        AddUse(Inst.getOperand(OpIdx), BB);
      }
    }
  }

  // PHI incoming values are used at the end of their predecessor block,
  // including operands feeding a PHI in another block (and special PHIs).
  std::vector<BitVector> EdgeUses(NumBlocks, BitVector(NumPhis, false));
  for (BasicBlock &BB : F) {
    for (PHINode &PN : BB.phis()) {
      for (unsigned k = 0; k < PN.getNumIncomingValues(); ++k) {
        Value *V = PN.getIncomingValue(k);
        BasicBlock *Pred = PN.getIncomingBlock(k);
        AddUse(V, Pred);
        if (auto *VPhi = dyn_cast<PHINode>(V)) {
          auto PIt = PhiIndex.find(VPhi);
          auto BIt = BlockIndex.find(Pred);
          if (PIt != PhiIndex.end() && BIt != BlockIndex.end()) {
            EdgeUses[BIt->second].set(PIt->second);
          }
        }
      }
    }
  }

  // Liveness over candidate PHIs as SSA variables. PHIs are defined at block
  // entry and their incoming operands are used at predecessor exits.
  std::vector<BitVector> Gen(NumBlocks, BitVector(NumPhis, false));
  std::vector<BitVector> LiveIn(NumBlocks, BitVector(NumPhis, false));
  std::vector<BitVector> LiveOut(NumBlocks, BitVector(NumPhis, false));
  for (unsigned b = 0; b < NumBlocks; ++b) {
    Gen[b] = RawUse[b];
    Gen[b].reset(Def[b]);
  }

  std::deque<unsigned> Worklist;
  std::vector<char> InQueue(NumBlocks, 1);
  for (unsigned b = 0; b < NumBlocks; ++b) {
    Worklist.push_back(b);
  }
  while (!Worklist.empty()) {
    unsigned b = Worklist.front();
    Worklist.pop_front();
    InQueue[b] = 0;

    BitVector NewOut(NumPhis, false);
    for (BasicBlock *Succ : successors(Blocks[b])) {
      auto It = BlockIndex.find(Succ);
      if (It != BlockIndex.end()) {
        NewOut |= LiveIn[It->second];
      }
    }
    BitVector NewIn(Gen[b]);
    BitVector LiveThrough(NewOut);
    LiveThrough.reset(Def[b]);
    NewIn |= LiveThrough;

    if (NewIn != LiveIn[b] || NewOut != LiveOut[b]) {
      bool InChanged = (NewIn != LiveIn[b]);
      LiveIn[b] = std::move(NewIn);
      LiveOut[b] = std::move(NewOut);
      if (InChanged) {
        for (BasicBlock *Pred : predecessors(Blocks[b])) {
          auto It = BlockIndex.find(Pred);
          if (It != BlockIndex.end() && !InQueue[It->second]) {
            InQueue[It->second] = 1;
            Worklist.push_back(It->second);
          }
        }
      }
    }
  }

  std::vector<BitVector> EntryLive(NumBlocks, BitVector(NumPhis, false));
  std::vector<BitVector> TermLive(NumBlocks, BitVector(NumPhis, false));
  for (unsigned b = 0; b < NumBlocks; ++b) {
    EntryLive[b] = LiveIn[b];
    EntryLive[b] |= Def[b];
    TermLive[b] = LiveOut[b];
    TermLive[b] |= EdgeUses[b];
    Instruction *Term = Blocks[b]->getTerminator();
    if (Term != nullptr) {
      for (unsigned OpIdx = 0; OpIdx < Term->getNumOperands(); ++OpIdx) {
        if (auto *VPhi = dyn_cast<PHINode>(Term->getOperand(OpIdx))) {
          auto It = PhiIndex.find(VPhi);
          if (It != PhiIndex.end()) {
            TermLive[b].set(It->second);
          }
        }
      }
    }
  }

  // Interference graph among candidate PHIs.
  std::vector<BitVector> Interfere(NumPhis, BitVector(NumPhis, false));
  auto AddInterference = [&](unsigned A, unsigned B) {
    if (A == B)
      return;
    if (Interfere[A].test(B))
      return;
    Interfere[A].set(B);
    Interfere[B].set(A);
  };

  // Any two PHIs simultaneously live at a block entry (including all PHIs
  // defined in that block) interfere.
  for (unsigned b = 0; b < NumBlocks; ++b) {
    const BitVector &Live = EntryLive[b];
    for (int A = Live.find_first(); A != -1; A = Live.find_next(A)) {
      for (int B = Live.find_next(A); B != -1; B = Live.find_next(B)) {
        AddInterference(static_cast<unsigned>(A), static_cast<unsigned>(B));
      }
    }
  }

  // Stores are inserted unconditionally at predecessor terminators. Gather
  // PHIs receiving a value from each predecessor and add the conflicts needed
  // to keep at most one shared-slot store per terminator and prevent a store
  // from clobbering another live member of the same web.
  std::vector<SmallVector<unsigned, 4>> DestByPred(NumBlocks);
  for (unsigned i = 0; i < NumPhis; ++i) {
    PHINode *PN = Phis[i];
    for (unsigned k = 0; k < PN->getNumIncomingValues(); ++k) {
      auto It = BlockIndex.find(PN->getIncomingBlock(k));
      if (It != BlockIndex.end()) {
        DestByPred[It->second].push_back(i);
      }
    }
  }
  for (unsigned b = 0; b < NumBlocks; ++b) {
    auto &Dests = DestByPred[b];
    if (Dests.empty())
      continue;
    // Two different PHIs fed by the same predecessor would both emit a store
    // at that predecessor's terminator, so never coalesce them.
    for (unsigned x = 0; x < Dests.size(); ++x) {
      for (unsigned y = x + 1; y < Dests.size(); ++y) {
        AddInterference(Dests[x], Dests[y]);
      }
    }
    const BitVector &Live = TermLive[b];
    for (unsigned Dst : Dests) {
      PHINode *PN = Phis[Dst];
      for (unsigned k = 0; k < PN->getNumIncomingValues(); ++k) {
        if (PN->getIncomingBlock(k) != Blocks[b])
          continue;
        Value *V = PN->getIncomingValue(k);
        if (V == PN)
          continue; // self-copy: no store emitted
        unsigned SrcIdx = NumPhis;
        if (auto *VPhi = dyn_cast<PHINode>(V)) {
          auto It = PhiIndex.find(VPhi);
          if (It != PhiIndex.end())
            SrcIdx = It->second;
        }
        for (int P = Live.find_first(); P != -1; P = Live.find_next(P)) {
          if (static_cast<unsigned>(P) == Dst ||
              static_cast<unsigned>(P) == SrcIdx)
            continue;
          AddInterference(Dst, static_cast<unsigned>(P));
        }
      }
    }
  }

  // Union-Find over direct PHI-to-PHI copy edges.
  std::vector<unsigned> Parent(NumPhis);
  std::vector<unsigned> MinIdx(NumPhis);
  std::vector<SmallVector<unsigned, 2>> Members(NumPhis);
  for (unsigned i = 0; i < NumPhis; ++i) {
    Parent[i] = i;
    MinIdx[i] = i;
    Members[i].push_back(i);
  }
  auto Find = [&](unsigned X) {
    unsigned Root = X;
    while (Parent[Root] != Root)
      Root = Parent[Root];
    while (Parent[X] != X) {
      unsigned Next = Parent[X];
      Parent[X] = Root;
      X = Next;
    }
    return Root;
  };
  auto TryMerge = [&](unsigned A, unsigned B) {
    unsigned RA = Find(A);
    unsigned RB = Find(B);
    if (RA == RB)
      return;
    for (unsigned MA : Members[RA]) {
      for (unsigned MB : Members[RB]) {
        if (Interfere[MA].test(MB))
          return;
        if (Phis[MA]->getType() != Phis[MB]->getType())
          return;
        if (CanCoalesce && !CanCoalesce(Phis[MA], Phis[MB]))
          return;
      }
    }
    if (MinIdx[RB] < MinIdx[RA])
      std::swap(RA, RB);
    Parent[RB] = RA;
    MinIdx[RA] = std::min(MinIdx[RA], MinIdx[RB]);
    for (unsigned M : Members[RB])
      Members[RA].push_back(M);
    Members[RB].clear();
  };

  for (unsigned Dst = 0; Dst < NumPhis; ++Dst) {
    PHINode *PN = Phis[Dst];
    for (unsigned k = 0; k < PN->getNumIncomingValues(); ++k) {
      auto *SrcPN = dyn_cast<PHINode>(PN->getIncomingValue(k));
      if (SrcPN == nullptr)
        continue;
      auto It = PhiIndex.find(SrcPN);
      if (It == PhiIndex.end() || It->second == Dst)
        continue;
      unsigned Src = It->second;
      if (PN->getType() != Phis[Src]->getType())
        continue;
      TryMerge(Dst, Src);
    }
  }

  struct Web {
    unsigned Rep = 0;
    SmallVector<unsigned, 4> Members;
    AllocaInst *Slot = nullptr;
  };
  std::vector<Web> Webs;
  DenseMap<unsigned, unsigned> RootToWeb;
  std::vector<unsigned> PhiToWeb(NumPhis, 0);
  for (unsigned i = 0; i < NumPhis; ++i) {
    unsigned Root = Find(i);
    auto It = RootToWeb.find(Root);
    if (It == RootToWeb.end()) {
      unsigned WIdx = static_cast<unsigned>(Webs.size());
      RootToWeb[Root] = WIdx;
      Web W;
      W.Rep = i;
      W.Members.push_back(i);
      Webs.push_back(std::move(W));
      PhiToWeb[i] = WIdx;
    } else {
      Webs[It->second].Members.push_back(i);
      PhiToWeb[i] = It->second;
    }
  }

  // Prefer a short, named PHI as the representative so the shared alloca's
  // name still maps back to a valid HType entry in demoteSSAFixHT.
  auto BetterRep = [&](unsigned A, unsigned B) {
    if (A == B)
      return false;
    StringRef NA = Phis[A]->getName();
    StringRef NB = Phis[B]->getName();
    if (NA.empty() != NB.empty())
      return !NA.empty();
    if (NA.size() != NB.size())
      return NA.size() < NB.size();
    if (NA != NB)
      return NA < NB;
    return A < B;
  };
  for (Web &W : Webs) {
    unsigned Rep = W.Members.front();
    for (unsigned M : W.Members) {
      if (BetterRep(M, Rep))
        Rep = M;
    }
    W.Rep = Rep;
  }

  const DataLayout &DL = F.getParent()->getDataLayout();
  std::vector<LoadInst *> Loads(NumPhis, nullptr);
  for (Web &W : Webs) {
    PHINode *RepPhi = Phis[W.Rep];
    W.Slot = new AllocaInst(RepPhi->getType(), DL.getAllocaAddrSpace(), nullptr,
                            RepPhi->getName() + ".reg2mem",
                            AllocaInsertionPoint);
    for (unsigned PhiIdx : W.Members) {
      PHINode *P = Phis[PhiIdx];
      BasicBlock::iterator InsertPt = P->getIterator();
      while (InsertPt != P->getParent()->end() &&
             (isa<PHINode>(InsertPt) || InsertPt->isEHPad())) {
        ++InsertPt;
      }
      LoadInst *L = new LoadInst(P->getType(), W.Slot,
                                 P->getName() + ".reload", &*InsertPt);
      Loads[PhiIdx] = L;
    }
  }

  struct IncomingRecord {
    unsigned Dst;
    unsigned PredIdx;
    Value *V;
  };
  SmallVector<IncomingRecord, 32> IncomingRecords;
  DenseMap<std::pair<unsigned, unsigned>, unsigned> WebPredCount;
  for (unsigned i = 0; i < NumPhis; ++i) {
    PHINode *PN = Phis[i];
    unsigned WebId = PhiToWeb[i];
    for (unsigned k = 0; k < PN->getNumIncomingValues(); ++k) {
      auto It = BlockIndex.find(PN->getIncomingBlock(k));
      if (It == BlockIndex.end())
        continue;
      IncomingRecords.push_back({i, It->second, PN->getIncomingValue(k)});
      WebPredCount[{WebId, It->second}] += 1;
    }
  }

  // Emit stores before RAUW so that incoming values that are candidate PHIs
  // are automatically updated to the reloads inserted at their defining block
  // entry. This preserves parallel-copy semantics (e.g. swaps).
  for (const IncomingRecord &Rec : IncomingRecords) {
    PHINode *DstPhi = Phis[Rec.Dst];
    Value *V = Rec.V;
    if (V == DstPhi)
      continue; // self-copy
    unsigned WebId = PhiToWeb[Rec.Dst];
    if (auto *VPhi = dyn_cast<PHINode>(V)) {
      auto It = PhiIndex.find(VPhi);
      if (It != PhiIndex.end() && PhiToWeb[It->second] == WebId) {
        // Same web: the shared slot already holds the source value. Only skip
        // when this predecessor has no other same-web incoming edge.
        if (WebPredCount.lookup({WebId, Rec.PredIdx}) == 1)
          continue;
      }
    }
    Web &W = Webs[WebId];
    new StoreInst(V, W.Slot, Blocks[Rec.PredIdx]->getTerminator());
  }

  for (unsigned i = 0; i < NumPhis; ++i) {
    Phis[i]->replaceAllUsesWith(Loads[i]);
  }
  for (unsigned i = 0; i < NumPhis; ++i) {
    Phis[i]->eraseFromParent();
  }

  for (PHINode *P : SpecialPhiList) {
    DemotePHIToStack2(P, AllocaInsertionPoint);
  }

  // Drop reloads that became dead because their only uses were coalesced
  // copies into the same shared slot.
  for (LoadInst *L : Loads) {
    if (L != nullptr && L->use_empty()) {
      L->eraseFromParent();
    }
  }
  return PreservedAnalyses::none();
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

namespace {

bool retDupDefsUsedOutside(llvm::BasicBlock *B) {
  using namespace llvm;
  for (Instruction &I : *B) {
    for (User *U : I.users()) {
      auto *UI = dyn_cast<Instruction>(U);
      if (UI == nullptr || UI->getParent() != B) {
        return true;
      }
    }
  }
  return false;
}

bool retDupIsPureNonTermInstr(const llvm::Instruction &I) {
  using namespace llvm;
  if (isa<AllocaInst>(&I) || isa<CallBase>(&I) || isa<InvokeInst>(&I) ||
      isa<CallBrInst>(&I)) {
    return false;
  }
  return !I.mayHaveSideEffects() && !I.mayReadFromMemory();
}

bool isRetDupCandidate(llvm::BasicBlock *B,
                       llvm::SmallVectorImpl<llvm::BasicBlock *> &Preds,
                       bool IsEvm) {
  using namespace llvm;
  Preds.clear();
  if (B == nullptr || B->isEntryBlock() || B->hasAddressTaken() ||
      B->isEHPad()) {
    return false;
  }
  Instruction *Term = B->getTerminator();
  if (Term == nullptr || !isa<ReturnInst>(Term)) {
    return false;
  }

  SmallPtrSet<BasicBlock *, 16> Seen;
  for (BasicBlock *Pred : predecessors(B)) {
    if (Pred == B) {
      return false;
    }
    if (Seen.insert(Pred).second) {
      Preds.push_back(Pred);
      if (IsEvm && Preds.size() > 16) {
        return false;
      }
    }
  }
  if (Preds.size() <= 1) {
    return false;
  }

  unsigned NonPhiNonTerm = 0;
  for (Instruction &I : *B) {
    if (isa<PHINode>(&I) || I.isTerminator()) {
      continue;
    }
    if (++NonPhiNonTerm > 8 || !retDupIsPureNonTermInstr(I)) {
      return false;
    }
  }
  if (retDupDefsUsedOutside(B)) {
    return false;
  }
  if (!IsEvm) {
    auto *Ret = cast<ReturnInst>(Term);
    if (NonPhiNonTerm != 0 || Ret->getReturnValue() == nullptr) {
      return false;
    }
    unsigned NumPhis = 0;
    for (PHINode &PN : B->phis()) {
      if (++NumPhis > 1 || !PN.hasOneUse() ||
          Ret->getReturnValue() != &PN) {
        return false;
      }
    }
  }

  for (PHINode &PN : B->phis()) {
    for (unsigned k = 0; k < PN.getNumIncomingValues(); ++k) {
      if (PN.getIncomingBlock(k) == B) {
        return false;
      }
      auto *IV = dyn_cast<Instruction>(PN.getIncomingValue(k));
      if (IV != nullptr && IV->getParent() == B) {
        return false;
      }
    }
    // A unique predecessor may reach B through multiple edges (e.g. a
    // conditional branch whose two successors are both B, or a switch with
    // duplicate cases). A single clone can only carry one value per PHI, so
    // require every incoming edge from that predecessor to agree.
    for (BasicBlock *Pred : Preds) {
      bool Found = false;
      Value *First = nullptr;
      for (unsigned k = 0; k < PN.getNumIncomingValues(); ++k) {
        if (PN.getIncomingBlock(k) != Pred) {
          continue;
        }
        Value *V = PN.getIncomingValue(k);
        if (!Found) {
          First = V;
          Found = true;
        } else if (V != First) {
          return false;
        }
      }
      if (!Found) {
        return false;
      }
    }
  }
  return true;
}

} // namespace

llvm::PreservedAnalyses RetDupPass::run(llvm::Function &F,
                                        llvm::FunctionAnalysisManager &) {
  using namespace llvm;
  const bool IsEvm = (F.getParent() != nullptr && isEvmModule(*F.getParent()));
  auto &C = F.getContext();
  std::vector<llvm::BasicBlock *> BBS;
  for (auto &B : F) {
    BBS.push_back(&B);
  }
  for (BasicBlock *B : BBS) {
    SmallVector<BasicBlock *, 16> Preds;
    if (!isRetDupCandidate(B, Preds, IsEvm)) {
      continue;
    }

    for (BasicBlock *Pred : Preds) {
      ValueToValueMapTy VMap;
      for (PHINode &PN : B->phis()) {
        VMap[&PN] = PN.getIncomingValueForBlock(Pred);
      }

      Instruction *PredTerm = Pred->getTerminator();
      auto *BI = dyn_cast<BranchInst>(PredTerm);
      bool SingleEdge = BI != nullptr && BI->isUnconditional() &&
                        BI->getNumSuccessors() == 1 &&
                        BI->getSuccessor(0) == B;
      if (SingleEdge) {
        for (Instruction &I : *B) {
          if (isa<PHINode>(&I)) {
            continue;
          }
          Instruction *Clone = I.clone();
          RemapInstruction(Clone, VMap,
                           RF_NoModuleLevelChanges | RF_IgnoreMissingLocals);
          VMap[&I] = Clone;
          Clone->insertBefore(PredTerm);
        }
        PredTerm->eraseFromParent();
      } else {
        BasicBlock *N = BasicBlock::Create(C, B->getName() + "_dup", &F, B);
        for (Instruction &I : *B) {
          if (isa<PHINode>(&I)) {
            continue;
          }
          Instruction *Clone = I.clone();
          RemapInstruction(Clone, VMap,
                           RF_NoModuleLevelChanges | RF_IgnoreMissingLocals);
          VMap[&I] = Clone;
          Clone->insertInto(N, N->end());
        }
        // Replace every successor slot naming B, including multi-edge
        // branches/switches, so no edge remains pointing at the old block.
        PredTerm->replaceSuccessorWith(B, N);
      }
    }

    assert(B->hasNPredecessors(0) && "ret block still has predecessors");
    assert(B->use_empty() && "ret block still has uses");
    B->dropAllReferences();
    B->eraseFromParent();
  }
  return PreservedAnalyses::none();
}

bool isEvmModule(const llvm::Module &M) {
  if (llvm::StringRef(M.getTargetTriple().str()).starts_with("evm")) {
    return true;
  }
  return M.getNamedMetadata("notdec.evm") != nullptr;
}

namespace {

bool isColdTailTerminator(llvm::Instruction *Term, llvm::BasicBlock *BB) {
  using namespace llvm;
  if (isa<UnreachableInst>(Term)) {
    return true;
  }
  auto *BI = dyn_cast<BranchInst>(Term);
  if (BI == nullptr || !BI->isUnconditional() || BI->getNumSuccessors() != 1) {
    return false;
  }
  BasicBlock *ExitBB = BI->getSuccessor(0);
  if (ExitBB == nullptr || ExitBB == BB) {
    return false;
  }
  if (!ExitBB->phis().empty()) {
    return false;
  }
  if (!isa<UnreachableInst>(ExitBB->getTerminator())) {
    return false;
  }
  unsigned NonTermCount = 0;
  for (Instruction &I : *ExitBB) {
    if (I.isTerminator() || isa<PHINode>(&I)) {
      continue;
    }
    if (++NonTermCount > 2) {
      return false;
    }
  }
  return true;
}

bool coldTailDefsUsedOutside(llvm::BasicBlock *BB) {
  using namespace llvm;
  for (Instruction &I : *BB) {
    for (User *U : I.users()) {
      auto *UI = dyn_cast<Instruction>(U);
      if (UI == nullptr || UI->getParent() != BB) {
        return true;
      }
    }
  }
  return false;
}

bool isMergeableColdBlock(llvm::BasicBlock *BB) {
  using namespace llvm;
  if (BB->isEntryBlock() || BB->hasAddressTaken() || BB->isEHPad()) {
    return false;
  }
  if (!BB->phis().empty() || !isa<UnreachableInst>(BB->getTerminator())) {
    return false;
  }
  unsigned NonTermCount = 0;
  for (Instruction &I : *BB) {
    if (isa<PHINode>(&I)) {
      return false;
    }
    if (I.isTerminator()) {
      continue;
    }
    if (isa<AllocaInst>(&I) || isa<InvokeInst>(&I) ||
        I.getOpcode() == Instruction::CallBr) {
      return false;
    }
    if (++NonTermCount > 8) {
      return false;
    }
  }
  if (NonTermCount == 0) {
    return false;
  }
  bool HasPred = false;
  for (BasicBlock *Pred : predecessors(BB)) {
    HasPred = true;
    if (Pred == BB) {
      return false;
    }
    Instruction *Term = Pred->getTerminator();
    if (!isa<BranchInst>(Term) && !isa<SwitchInst>(Term)) {
      return false;
    }
  }
  if (!HasPred) {
    return false;
  }
  return !coldTailDefsUsedOutside(BB);
}

// 判断两个无 PHI 冷块是否只差块内 SSA 名字：操作类型/属性一致，且操作数要么
// 是完全相同的外部值，要么是按相同位置定义的两个块内值。
bool coldBlocksEquivalent(const llvm::BasicBlock &A,
                          const llvm::BasicBlock &B) {
  using namespace llvm;
  if (A.size() != B.size()) {
    return false;
  }
  SmallVector<const Instruction *, 16> InstrA;
  SmallVector<const Instruction *, 16> InstrB;
  DenseMap<const Instruction *, unsigned> IndexA;
  DenseMap<const Instruction *, unsigned> IndexB;
  for (const Instruction &I : A) {
    if (isa<PHINode>(&I)) {
      return false;
    }
    IndexA[&I] = static_cast<unsigned>(InstrA.size());
    InstrA.push_back(&I);
  }
  for (const Instruction &I : B) {
    if (isa<PHINode>(&I)) {
      return false;
    }
    IndexB[&I] = static_cast<unsigned>(InstrB.size());
    InstrB.push_back(&I);
  }
  if (InstrA.size() != InstrB.size()) {
    return false;
  }
  for (unsigned i = 0; i < InstrA.size(); ++i) {
    const Instruction *IA = InstrA[i];
    const Instruction *IB = InstrB[i];
    if (!IA->isSameOperationAs(IB)) {
      return false;
    }
    for (unsigned k = 0; k < IA->getNumOperands(); ++k) {
      const Value *OA = IA->getOperand(k);
      const Value *OB = IB->getOperand(k);
      const auto *IAOp = dyn_cast<Instruction>(OA);
      const auto *IBOp = dyn_cast<Instruction>(OB);
      const bool LocalA = IAOp != nullptr && IAOp->getParent() == &A;
      const bool LocalB = IBOp != nullptr && IBOp->getParent() == &B;
      if (LocalA != LocalB) {
        return false;
      }
      if (LocalA) {
        const auto ItA = IndexA.find(IAOp);
        const auto ItB = IndexB.find(IBOp);
        if (ItA == IndexA.end() || ItB == IndexB.end() ||
            ItA->second != ItB->second) {
          return false;
        }
      } else if (OA != OB) {
        return false;
      }
    }
  }
  return true;
}

bool mergeIdenticalColdBlocks(llvm::Function &F) {
  using namespace llvm;
  bool Changed = false;
  SmallVector<BasicBlock *, 16> Worklist;
  for (BasicBlock &BB : F) {
    Worklist.push_back(&BB);
  }
  SmallVector<BasicBlock *, 16> Representatives;
  for (BasicBlock *B : Worklist) {
    if (!isMergeableColdBlock(B)) {
      continue;
    }
    BasicBlock *Match = nullptr;
    for (BasicBlock *R : Representatives) {
      if (coldBlocksEquivalent(*R, *B)) {
        Match = R;
        break;
      }
    }
    if (Match == nullptr) {
      Representatives.push_back(B);
      continue;
    }
    SmallVector<BasicBlock *, 8> Preds;
    SmallPtrSet<BasicBlock *, 8> Redirected;
    for (BasicBlock *Pred : predecessors(B)) {
      if (Redirected.insert(Pred).second) {
        Preds.push_back(Pred);
      }
    }
    // replaceSuccessorWith mutates B's use-list; collect predecessors first
    // so iterator invalidation cannot leave a stale successor to B.
    for (BasicBlock *Pred : Preds) {
      Pred->getTerminator()->replaceSuccessorWith(B, Match);
    }
    B->dropAllReferences();
    B->eraseFromParent();
    Changed = true;
  }
  return Changed;
}

bool hasForbiddenEvmTailInstr(const llvm::BasicBlock &BB) {
  using namespace llvm;
  for (const Instruction &I : BB) {
    if (isa<AllocaInst>(&I) || isa<InvokeInst>(&I) ||
        I.getOpcode() == Instruction::CallBr) {
      return true;
    }
  }
  return false;
}

// EVM post-TR marker calls (notdec_solidity_*) and debug/lifetime intrinsics
// generate no code and must not count against EVM small-tail eligibility or
// the clone budget.
bool isZeroCodegenEvmMarker(const llvm::Instruction &I) {
  using namespace llvm;
  if (I.isDebugOrPseudoInst() || I.isLifetimeStartOrEnd()) {
    return true;
  }
  const auto *CB = dyn_cast<CallBase>(&I);
  if (CB == nullptr) {
    return false;
  }
  const Function *Callee = CB->getCalledFunction();
  if (Callee == nullptr || !Callee->isDeclaration()) {
    return false;
  }
  const StringRef Name = Callee->getName();
  if (Name.starts_with("notdec_solidity_")) {
    return Callee->isDeclaration() && Callee->getReturnType()->isVoidTy();
  }
  return Name.starts_with("llvm.dbg.") || Name.starts_with("llvm.lifetime.");
}

// Dominance-scoped EVM rewrite markers must stay in the block that dominates
// their downstream checked-arith / array-bounds uses. Cloning such a block
// while the final tail block stays shared splits dominance across both copies,
// so the marker no longer dominates the shared tail.
bool isDominanceScopedEvmMarker(const llvm::Instruction &I) {
  using namespace llvm;
  const auto *CB = dyn_cast<CallBase>(&I);
  if (CB == nullptr) {
    return false;
  }
  const Function *Callee = CB->getCalledFunction();
  if (Callee == nullptr || !Callee->isDeclaration()) {
    return false;
  }
  const StringRef Name = Callee->getName();
  return Name.starts_with("notdec_solidity_rewrite_checked_") ||
         Name == "notdec_solidity_rewrite_array_bounds_calldata";
}

unsigned countEffectiveEvmInstrs(const llvm::BasicBlock &BB) {
  unsigned Count = 0;
  for (const llvm::Instruction &I : BB) {
    if (isZeroCodegenEvmMarker(I)) {
      continue;
    }
    ++Count;
  }
  return Count;
}

// Effective non-terminator, non-PHI instructions in an EVM terminal tail.
unsigned countEffectiveEvmTailInstrs(const llvm::BasicBlock &BB) {
  unsigned Count = 0;
  for (const llvm::Instruction &I : BB) {
    if (I.isTerminator() || llvm::isa<llvm::PHINode>(&I) ||
        isZeroCodegenEvmMarker(I)) {
      continue;
    }
    ++Count;
  }
  return Count;
}

bool isDirectEvmRevertCall(const llvm::Instruction &I) {
  using namespace llvm;
  const auto *CB = dyn_cast<CallBase>(&I);
  if (CB == nullptr) {
    return false;
  }
  const Function *Callee = CB->getCalledFunction();
  return Callee != nullptr && Callee->getName() == "evm_revert";
}

bool isPureRevertOrUnreachableTail(const llvm::BasicBlock &FinalBB) {
  using namespace llvm;
  const Instruction *Term = FinalBB.getTerminator();
  if (Term == nullptr) {
    return false;
  }
  if (isa<UnreachableInst>(Term)) {
    return true;
  }
  if (!isa<ReturnInst>(Term)) {
    return false;
  }
  for (const Instruction &I : FinalBB) {
    if (isDirectEvmRevertCall(I)) {
      return true;
    }
  }
  return false;
}

// EVM-only: small no-PHI terminal tails (direct return/unreachable or a
// branch to one) with a handful of simple branch/switch predecessors are
// duplicated per predecessor so each guard/branch owns its terminal block.
bool isEvmSmallTailDupCandidate(
    llvm::BasicBlock *B,
    llvm::SmallVectorImpl<llvm::BasicBlock *> &UniquePreds,
    unsigned MaxPredsCap) {
  using namespace llvm;
  UniquePreds.clear();
  if (B == nullptr || B->isEntryBlock() || B->hasAddressTaken() ||
      B->isEHPad() || !B->phis().empty()) {
    return false;
  }
  if (coldTailDefsUsedOutside(B)) {
    return false;
  }
  if (hasForbiddenEvmTailInstr(*B)) {
    return false;
  }
  for (BasicBlock *Succ : successors(B)) {
    if (Succ == B) {
      return false;
    }
  }
  // Allow up to MaxPredsCap predecessors here; the tighter non-revert limit
  // (8) is applied once FinalBB is known.
  SmallPtrSet<BasicBlock *, 16> Seen;
  for (BasicBlock *Pred : predecessors(B)) {
    if (Pred == B) {
      return false;
    }
    if (Seen.insert(Pred).second) {
      UniquePreds.push_back(Pred);
      if (UniquePreds.size() > MaxPredsCap) {
        return false;
      }
    }
  }
  if (UniquePreds.size() < 2) {
    return false;
  }
  for (BasicBlock *Pred : UniquePreds) {
    Instruction *PredTerm = Pred->getTerminator();
    if (PredTerm == nullptr ||
        (!isa<BranchInst>(PredTerm) && !isa<SwitchInst>(PredTerm))) {
      return false;
    }
  }
  Instruction *Term = B->getTerminator();
  if (Term == nullptr) {
    return false;
  }
  BasicBlock *FinalBB = nullptr;
  unsigned EffectiveInstrCount = 0;
  if (isa<ReturnInst>(Term) || isa<UnreachableInst>(Term)) {
    FinalBB = B;
    EffectiveInstrCount = countEffectiveEvmTailInstrs(*B);
  } else {
    auto *BI = dyn_cast<BranchInst>(Term);
    if (BI == nullptr || !BI->isUnconditional() ||
        BI->getNumSuccessors() != 1) {
      return false;
    }
    for (const Instruction &I : *B) {
      if (isDominanceScopedEvmMarker(I)) {
        return false;
      }
    }
    BasicBlock *Target = BI->getSuccessor(0);
    if (Target == nullptr || Target == B || Target->isEHPad() ||
        Target->hasAddressTaken() || !Target->phis().empty()) {
      return false;
    }
    Instruction *TargetTerm = Target->getTerminator();
    if (TargetTerm == nullptr ||
        (!isa<ReturnInst>(TargetTerm) && !isa<UnreachableInst>(TargetTerm))) {
      return false;
    }
    if (hasForbiddenEvmTailInstr(*Target)) {
      return false;
    }
    FinalBB = Target;
    EffectiveInstrCount =
        countEffectiveEvmTailInstrs(*B) + countEffectiveEvmTailInstrs(*Target);
  }
  const unsigned MaxPreds =
      isPureRevertOrUnreachableTail(*FinalBB) ? MaxPredsCap : 8;
  if (UniquePreds.size() > MaxPreds) {
    return false;
  }
  return EffectiveInstrCount <= 6;
}

bool duplicateEvmSmallTerminalTails(llvm::Function &F) {
  using namespace llvm;
  unsigned OriginalInstrCount = 0;
  for (const BasicBlock &BB : F) {
    OriginalInstrCount += countEffectiveEvmInstrs(BB);
  }
  // Large functions manufacture many clone sites from a single budget; keep
  // their original tighter budget and 8-predecessor cap.
  const bool LargeFunction = F.size() > 128;
  const unsigned Budget =
      LargeFunction ? std::min<unsigned>(120, OriginalInstrCount / 4)
                    : std::min<unsigned>(256, OriginalInstrCount / 3);
  const unsigned MaxPredsCap = LargeFunction ? 8 : 16;
  if (Budget == 0) {
    return false;
  }
  unsigned ClonedInstrs = 0;
  bool Changed = false;
  constexpr unsigned MaxRounds = 2;
  for (unsigned Round = 0; Round < MaxRounds; ++Round) {
    SmallVector<BasicBlock *, 16> Blocks;
    for (BasicBlock &BB : F) {
      Blocks.push_back(&BB);
    }
    bool RoundChanged = false;
    for (BasicBlock *B : Blocks) {
      if (ClonedInstrs >= Budget) {
        break;
      }
      SmallVector<BasicBlock *, 16> UniquePreds;
      if (!isEvmSmallTailDupCandidate(B, UniquePreds, MaxPredsCap)) {
        continue;
      }
      const unsigned CloneCount =
          static_cast<unsigned>(UniquePreds.size() - 1);
      const unsigned EffectiveBlockCost =
          countEffectiveEvmTailInstrs(*B) + 1;
      const unsigned Cost = CloneCount * EffectiveBlockCost;
      if (ClonedInstrs + Cost > Budget) {
        continue;
      }
      for (unsigned i = 1; i < UniquePreds.size(); ++i) {
        BasicBlock *Pred = UniquePreds[i];
        ValueToValueMapTy VMap;
        BasicBlock *Cloned = CloneBasicBlock(B, VMap, "_evmdup", &F);
        Cloned->moveBefore(B);
        for (Instruction &I : *Cloned) {
          RemapInstruction(&I, VMap,
                           RF_NoModuleLevelChanges | RF_IgnoreMissingLocals);
        }
        Pred->getTerminator()->replaceSuccessorWith(B, Cloned);
        ClonedInstrs += countEffectiveEvmTailInstrs(*Cloned) + 1;
        Changed = true;
        RoundChanged = true;
      }
    }
    if (!RoundChanged) {
      break;
    }
  }
  return Changed;
}

} // namespace

llvm::PreservedAnalyses ColdTailDupPass::run(llvm::Function &F,
                                             llvm::FunctionAnalysisManager &) {
  using namespace llvm;
  if (F.empty()) {
    return PreservedAnalyses::all();
  }

  // 先把内容相同（仅块内 SSA 名字不同）的无 PHI 冷退出块合并成一份，再由下面
  // 的复制逻辑只处理带 PHI 的冷块，避免共享错误退出路径被展开成多份。
  // EVM 模块跳过该合并：独立 guard 的 revert() 块合并后会破坏 Solidity
  // require(...) 折叠。
  bool Changed = false;
  if (const llvm::Module *M = F.getParent(); M != nullptr &&
                                                 !isEvmModule(*M)) {
    Changed = mergeIdenticalColdBlocks(F);
  }
  std::vector<BasicBlock *> Blocks;
  DenseMap<const BasicBlock *, unsigned> InitialPredCounts;
  DenseSet<const BasicBlock *> InitialSelfLoops;
  for (BasicBlock &BB : F) {
    Blocks.push_back(&BB);
    SmallPtrSet<BasicBlock *, 8> UniquePreds;
    for (BasicBlock *Pred : predecessors(&BB)) {
      UniquePreds.insert(Pred);
      if (Pred == &BB) {
        InitialSelfLoops.insert(&BB);
      }
    }
    InitialPredCounts[&BB] = static_cast<unsigned>(UniquePreds.size());
  }

  for (BasicBlock *B : Blocks) {
    if (B->isEntryBlock()) {
      continue;
    }
    if (InitialSelfLoops.contains(B)) {
      continue;
    }
    // 只有带 PHI 的冷块值得复制以拆掉多前驱 PHI；无 PHI 的多前驱共享
    // 冷退出块（例如多个错误分支共享的 fprintf + exit）复制只会产生
    // 多份完全相同的代码。
    if (B->phis().empty()) {
      continue;
    }
    unsigned InitialPreds = InitialPredCounts.lookup(B);
    if (InitialPreds < 2 || InitialPreds > 6) {
      continue;
    }

    SmallVector<BasicBlock *, 8> Preds;
    SmallPtrSet<BasicBlock *, 8> Seen;
    bool Rejected = false;
    for (BasicBlock *Pred : predecessors(B)) {
      if (Pred == B) {
        Rejected = true; // self-loop
        break;
      }
      if (Seen.insert(Pred).second) {
        Preds.push_back(Pred);
        if (Preds.size() > 6) {
          Rejected = true;
          break;
        }
      }
    }
    if (Rejected || Preds.size() < 2) {
      continue;
    }

    if (!isColdTailTerminator(B->getTerminator(), B)) {
      continue;
    }

    unsigned NonPhiCount = 0;
    for (Instruction &I : *B) {
      if (isa<PHINode>(&I) || I.isTerminator()) {
        continue;
      }
      if (++NonPhiCount > 8) {
        Rejected = true;
        break;
      }
    }
    if (Rejected) {
      continue;
    }

    if (coldTailDefsUsedOutside(B)) {
      continue;
    }

    // Duplicate PHIs cannot be mapped to a single incoming value per
    // predecessor when a successor edge is repeated.
    bool BadPhiShape = false;
    for (PHINode &PN : B->phis()) {
      if (PN.getNumIncomingValues() != Preds.size()) {
        BadPhiShape = true;
        break;
      }
      SmallPtrSet<BasicBlock *, 8> IncomingBlocks;
      for (unsigned k = 0; k < PN.getNumIncomingValues(); ++k) {
        if (!IncomingBlocks.insert(PN.getIncomingBlock(k)).second) {
          BadPhiShape = true;
          break;
        }
      }
      if (BadPhiShape) {
        break;
      }
    }
    if (BadPhiShape) {
      continue;
    }

    for (BasicBlock *Pred : Preds) {
      ValueToValueMapTy VMap;
      for (PHINode &PN : B->phis()) {
        VMap[&PN] = PN.getIncomingValueForBlock(Pred);
      }

      if (Pred->getSingleSuccessor() == B) {
        Instruction *PredTerm = Pred->getTerminator();
        for (Instruction &I : *B) {
          if (isa<PHINode>(&I)) {
            continue;
          }
          Instruction *NewI = I.clone();
          RemapInstruction(NewI, VMap,
                           RF_NoModuleLevelChanges | RF_IgnoreMissingLocals);
          VMap[&I] = NewI;
          NewI->insertBefore(PredTerm);
        }
        B->removePredecessor(Pred, true);
        PredTerm->eraseFromParent();
      } else {
        BasicBlock *NewBB =
            BasicBlock::Create(F.getContext(), B->getName() + "_dup", &F, B);
        for (Instruction &I : *B) {
          if (isa<PHINode>(&I)) {
            continue;
          }
          Instruction *NewI = I.clone();
          RemapInstruction(NewI, VMap,
                           RF_NoModuleLevelChanges | RF_IgnoreMissingLocals);
          VMap[&I] = NewI;
          NewI->insertInto(NewBB, NewBB->end());
        }
        B->removePredecessor(Pred, true);
        Pred->getTerminator()->replaceSuccessorWith(B, NewBB);
      }
      Changed = true;
    }

    if (B->hasNPredecessors(0)) {
      B->dropAllReferences();
      B->eraseFromParent();
    }
  }
  if (const llvm::Module *M = F.getParent();
      M != nullptr && isEvmModule(*M)) {
    Changed |= duplicateEvmSmallTerminalTails(F);
  }
  return Changed ? PreservedAnalyses::none() : PreservedAnalyses::all();
}

} // namespace notdec::llvm2c
