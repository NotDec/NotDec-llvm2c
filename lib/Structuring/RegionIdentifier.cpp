#include "notdec-backends/Structuring/RegionIdentifier.h"

#include <algorithm>
#include <cstdint>
#include <cstdlib>
#include <functional>
#include <limits>
#include <map>
#include <optional>
#include <set>
#include <tuple>
#include <utility>
#include <vector>

namespace notdec::backend::structuring {

namespace {

bool contains(const std::set<BlockId> &Values, BlockId Id) {
  return Values.find(Id) != Values.end();
}

bool contains(const std::vector<BlockId> &Values, BlockId Id) {
  return std::find(Values.begin(), Values.end(), Id) != Values.end();
}

bool isSubset(const std::vector<BlockId> &A, const std::vector<BlockId> &B) {
  for (BlockId Id : A) {
    if (!contains(B, Id)) {
      return false;
    }
  }
  return true;
}

bool overlaps(const std::vector<BlockId> &A, const std::vector<BlockId> &B) {
  for (BlockId Id : A) {
    if (contains(B, Id)) {
      return true;
    }
  }
  return false;
}

std::set<BlockId> intersectSets(const std::set<BlockId> &A,
                                const std::set<BlockId> &B) {
  std::set<BlockId> Result;
  std::set_intersection(A.begin(), A.end(), B.begin(), B.end(),
                        std::inserter(Result, Result.begin()));
  return Result;
}

std::map<BlockId, std::set<BlockId>>
buildPredecessors(const StructuredCFG &Cfg) {
  std::map<BlockId, std::set<BlockId>> Preds;
  for (const CFGBlock &Block : Cfg.blocks()) {
    Preds[Block.Id];
    for (BlockId Succ : Block.Successors) {
      Preds[Succ].insert(Block.Id);
    }
  }
  return Preds;
}

std::map<BlockId, std::set<BlockId>>
computeDominators(const StructuredCFG &Cfg, BlockId Entry,
                  const std::map<BlockId, std::set<BlockId>> &Preds) {
  std::set<BlockId> All;
  for (const CFGBlock &Block : Cfg.blocks()) {
    All.insert(Block.Id);
  }

  std::map<BlockId, std::set<BlockId>> Dom;
  for (const CFGBlock &Block : Cfg.blocks()) {
    Dom[Block.Id] = Block.Id == Entry ? std::set<BlockId>{Block.Id} : All;
  }

  bool Changed = false;
  do {
    Changed = false;
    for (const CFGBlock &Block : Cfg.blocks()) {
      if (Block.Id == Entry) {
        continue;
      }

      std::set<BlockId> NewDom = All;
      bool HasPred = false;
      auto PredIt = Preds.find(Block.Id);
      if (PredIt != Preds.end()) {
        for (BlockId Pred : PredIt->second) {
          NewDom = HasPred ? intersectSets(NewDom, Dom[Pred]) : Dom[Pred];
          HasPred = true;
        }
      }
      if (!HasPred) {
        NewDom.clear();
      }
      NewDom.insert(Block.Id);
      if (NewDom != Dom[Block.Id]) {
        Dom[Block.Id] = std::move(NewDom);
        Changed = true;
      }
    }
  } while (Changed);

  return Dom;
}

std::vector<BlockId> collectNaturalLoop(
    BlockId Head, BlockId Latch,
    const std::map<BlockId, std::set<BlockId>> &Preds,
    const std::vector<BlockId> &BlockOrder) {
  std::set<BlockId> Loop;
  std::vector<BlockId> Worklist;
  Loop.insert(Head);
  if (Loop.insert(Latch).second) {
    Worklist.push_back(Latch);
  }

  while (!Worklist.empty()) {
    BlockId Current = Worklist.back();
    Worklist.pop_back();
    auto PredIt = Preds.find(Current);
    if (PredIt == Preds.end()) {
      continue;
    }
    for (BlockId Pred : PredIt->second) {
      if (Loop.insert(Pred).second && Pred != Head) {
        Worklist.push_back(Pred);
      }
    }
  }

  std::vector<BlockId> Result;
  for (BlockId Block : BlockOrder) {
    if (contains(Loop, Block)) {
      Result.push_back(Block);
    }
  }
  return Result;
}

std::vector<BlockId> collectSuccessors(const StructuredCFG &Cfg,
                                       const std::set<BlockId> &Blocks) {
  std::set<BlockId> Successors;
  for (BlockId Id : Blocks) {
    const CFGBlock *Block = Cfg.getBlock(Id);
    if (Block == nullptr) {
      continue;
    }
    for (BlockId Succ : Block->Successors) {
      if (!contains(Blocks, Succ)) {
        Successors.insert(Succ);
      }
    }
  }
  return {Successors.begin(), Successors.end()};
}

struct LoopCandidate {
  BlockId Head = InvalidBlockId;
  BlockId Latch = InvalidBlockId;
  std::vector<BlockId> Blocks;
};

LoopCandidate makeLoopCandidate(BlockId Head, BlockId Latch,
                                std::vector<BlockId> Blocks) {
  LoopCandidate Candidate;
  Candidate.Head = Head;
  Candidate.Latch = Latch;
  Candidate.Blocks = std::move(Blocks);
  return Candidate;
}

void mergeLoopCandidate(std::vector<LoopCandidate> &Candidates,
                        LoopCandidate Candidate,
                        const std::vector<BlockId> &BlockOrder) {
  for (LoopCandidate &Existing : Candidates) {
    if (Existing.Head != Candidate.Head) {
      continue;
    }

    std::set<BlockId> Blocks(Existing.Blocks.begin(), Existing.Blocks.end());
    Blocks.insert(Candidate.Blocks.begin(), Candidate.Blocks.end());
    std::vector<BlockId> Merged;
    for (BlockId Id : BlockOrder) {
      if (contains(Blocks, Id)) {
        Merged.push_back(Id);
      }
    }
    Existing.Blocks = std::move(Merged);
    Existing.Latch = Candidate.Latch;
    return;
  }
  Candidates.push_back(std::move(Candidate));
}

std::vector<LoopCandidate>
collectLoopCandidates(const StructuredCFG &Cfg,
                      const std::map<BlockId, std::set<BlockId>> &Preds,
                      const std::map<BlockId, std::set<BlockId>> &Dom,
                      const std::vector<BlockId> &BlockOrder) {
  std::vector<LoopCandidate> Candidates;
  for (const CFGBlock &Latch : Cfg.blocks()) {
    for (BlockId Succ : Latch.Successors) {
      auto DomIt = Dom.find(Latch.Id);
      if (DomIt == Dom.end() || !contains(DomIt->second, Succ)) {
        continue;
      }

      std::vector<BlockId> Blocks =
          collectNaturalLoop(Succ, Latch.Id, Preds, BlockOrder);
      if (Blocks.empty()) {
        continue;
      }
      mergeLoopCandidate(Candidates,
                         makeLoopCandidate(Succ, Latch.Id, std::move(Blocks)),
                         BlockOrder);
    }
  }
  return Candidates;
}

std::vector<LoopCandidate>
filterLaminarLoops(std::vector<LoopCandidate> Candidates) {
  std::vector<LoopCandidate> Result;
  std::sort(Candidates.begin(), Candidates.end(),
            [](const LoopCandidate &A, const LoopCandidate &B) {
              if (A.Blocks.size() != B.Blocks.size()) {
                return A.Blocks.size() < B.Blocks.size();
              }
              return A.Head < B.Head;
            });

  for (LoopCandidate &Candidate : Candidates) {
    bool HasPartialOverlap = false;
    for (const LoopCandidate &Existing : Result) {
      if (!overlaps(Candidate.Blocks, Existing.Blocks)) {
        continue;
      }
      if (!isSubset(Candidate.Blocks, Existing.Blocks) &&
          !isSubset(Existing.Blocks, Candidate.Blocks)) {
        HasPartialOverlap = true;
        break;
      }
    }
    if (!HasPartialOverlap) {
      Result.push_back(std::move(Candidate));
    }
  }

  return Result;
}

Region makeLoopRegion(const StructuredCFG &Cfg, const LoopCandidate &Candidate) {
  std::set<BlockId> BlockSet(Candidate.Blocks.begin(), Candidate.Blocks.end());
  std::vector<BlockId> Successors = collectSuccessors(Cfg, BlockSet);

  Region Loop;
  Loop.Kind = RegionKind::NaturalLoop;
  Loop.Head = Candidate.Head;
  Loop.Latch = Candidate.Latch;
  if (Successors.size() == 1) {
    Loop.Follow = Successors.front();
  }
  Loop.Blocks = Candidate.Blocks;
  Loop.Successors = std::move(Successors);
  return Loop;
}

bool isLoopPrivateTerminalLeaf(const CFGBlock &Block) {
  if (!Block.Successors.empty()) {
    return false;
  }
  switch (Block.Terminator) {
  case TerminatorKind::Unreachable:
  case TerminatorKind::Fallthrough:
    return true;
  default:
    return false;
  }
}

void sortLoopBlocksById(std::vector<BlockId> &Blocks,
                        const std::vector<BlockId> &BlockOrder) {
  std::set<BlockId> BlockSet(Blocks.begin(), Blocks.end());
  Blocks.clear();
  for (BlockId Id : BlockOrder) {
    if (contains(BlockSet, Id)) {
      Blocks.push_back(Id);
    }
  }
}

std::set<BlockId> computeLoopPrivateFixedPoint(
    const StructuredCFG &Cfg,
    const std::map<BlockId, std::set<BlockId>> &Preds,
    const std::set<BlockId> &LoopSet, const std::set<BlockId> &CandidatesSet,
    const std::vector<std::set<BlockId>> &AtomicLoopGroups) {
  auto IsTerminalLeaf = [&](BlockId Id) {
    const CFGBlock *Block = Cfg.getBlock(Id);
    return Block != nullptr && Block->Successors.empty() &&
           isLoopPrivateTerminalLeaf(*Block);
  };
  // Closed natural subloops admitted as candidates must stay atomic: as soon
  // as any block of such a loop is dropped from the fixed point the whole
  // loop is dropped.  This keeps the absorbed candidate set laminar: a loop
  // is either wholly absorbed as a child region or left entirely outside.
  auto EnforceAtomicLoopGroups = [&](std::set<BlockId> &Kept) {
    bool RemovedAny = false;
    bool Changed = true;
    while (Changed) {
      Changed = false;
      for (const std::set<BlockId> &Group : AtomicLoopGroups) {
        bool HasCandidate = false;
        bool HasMissing = false;
        for (BlockId Id : Group) {
          if (!contains(CandidatesSet, Id)) {
            continue;
          }
          HasCandidate = true;
          if (!contains(Kept, Id)) {
            HasMissing = true;
          }
        }
        if (!HasCandidate || !HasMissing) {
          continue;
        }
        for (BlockId Id : Group) {
          if (Kept.erase(Id) != 0) {
            RemovedAny = true;
            Changed = true;
          }
        }
      }
    }
    return RemovedAny;
  };
  auto IsClosureValid = [&](BlockId Id, const std::set<BlockId> &Kept) {
    const CFGBlock *Block = Cfg.getBlock(Id);
    if (Block == nullptr) {
      return false;
    }
    bool PredsOk = true;
    auto PredIt = Preds.find(Id);
    if (PredIt == Preds.end() || PredIt->second.empty()) {
      PredsOk = false;
    } else {
      for (BlockId Pred : PredIt->second) {
        if (!contains(LoopSet, Pred) && !contains(Kept, Pred)) {
          PredsOk = false;
          break;
        }
      }
    }
    if (!PredsOk) {
      return false;
    }
    if (Block->Successors.empty()) {
      return isLoopPrivateTerminalLeaf(*Block);
    }
    for (BlockId Succ : Block->Successors) {
      if (!contains(Kept, Succ)) {
        return false;
      }
    }
    return true;
  };

  std::set<BlockId> Kept = CandidatesSet;
  bool Changed = true;
  while (Changed) {
    Changed = false;
    // Closure validation: every kept block must have all predecessors in the
    // loop or the kept set, and must either be a terminal leaf or only have
    // kept successors.
    for (BlockId Id : std::vector<BlockId>(Kept.begin(), Kept.end())) {
      if (!IsClosureValid(Id, Kept)) {
        Kept.erase(Id);
        Changed = true;
      }
    }
    if (EnforceAtomicLoopGroups(Kept)) {
      Changed = true;
    }
    if (Kept.empty()) {
      break;
    }

    // A greatest fixed point alone would keep private cycles that never reach
    // any terminal leaf (for example an irreducible dead loop A <-> B).  Keep
    // only blocks that can reach an Unreachable/empty-Fallthrough leaf through
    // kept successors: reverse BFS from the kept terminal leaves.
    {
      std::set<BlockId> ReachesTerminal;
      std::vector<BlockId> Work;
      for (BlockId Id : Kept) {
        if (IsTerminalLeaf(Id)) {
          ReachesTerminal.insert(Id);
          Work.push_back(Id);
        }
      }
      while (!Work.empty()) {
        BlockId Current = Work.back();
        Work.pop_back();
        auto PredIt = Preds.find(Current);
        if (PredIt == Preds.end()) {
          continue;
        }
        for (BlockId Pred : PredIt->second) {
          if (contains(Kept, Pred) &&
              ReachesTerminal.insert(Pred).second) {
            Work.push_back(Pred);
          }
        }
      }
      for (BlockId Id : std::vector<BlockId>(Kept.begin(), Kept.end())) {
        if (!contains(ReachesTerminal, Id)) {
          Kept.erase(Id);
          Changed = true;
        }
      }
      if (EnforceAtomicLoopGroups(Kept)) {
        Changed = true;
      }
      if (Kept.empty()) {
        break;
      }
    }

    // Keep only blocks reachable from the loop through kept edges: forward BFS
    // seeded by kept blocks that have a predecessor in LoopSet.  This rejects
    // entry-unreachable dead cycles.
    {
      std::set<BlockId> ReachableFromLoop;
      std::vector<BlockId> Work;
      for (BlockId Id : Kept) {
        auto PredIt = Preds.find(Id);
        bool HasLoopPred = false;
        if (PredIt != Preds.end()) {
          for (BlockId Pred : PredIt->second) {
            if (contains(LoopSet, Pred)) {
              HasLoopPred = true;
              break;
            }
          }
        }
        if (HasLoopPred) {
          ReachableFromLoop.insert(Id);
          Work.push_back(Id);
        }
      }
      while (!Work.empty()) {
        BlockId Current = Work.back();
        Work.pop_back();
        const CFGBlock *Block = Cfg.getBlock(Current);
        if (Block == nullptr) {
          continue;
        }
        for (BlockId Succ : Block->Successors) {
          if (contains(Kept, Succ) &&
              ReachableFromLoop.insert(Succ).second) {
            Work.push_back(Succ);
          }
        }
      }
      for (BlockId Id : std::vector<BlockId>(Kept.begin(), Kept.end())) {
        if (!contains(ReachableFromLoop, Id)) {
          Kept.erase(Id);
          Changed = true;
        }
      }
      if (EnforceAtomicLoopGroups(Kept)) {
        Changed = true;
      }
    }
  }
  return Kept;
}

// H1-a: absorb a loop-private terminal sub-DAG into its innermost natural
// loop.  Candidates must be dominated by the loop head and not owned by any
// other natural loop that does not contain this loop (which preserves laminar
// nesting).  A closed natural subloop disjoint from the current loop but
// wholly dominated by its head is admitted as an atomic block group so the
// terminal sub-DAG may contain nested loops; if any block of that subloop is
// rejected the entire subloop is rejected together.  Starting from the
// candidate superset we compute a greatest fixed point: every kept block has
// all predecessors either in the loop or in the kept set, and is either a
// terminal leaf (Unreachable/empty Fallthrough) or a non-terminal block whose
// successors all stay in the kept set.  Iterating removal from the outside in
// closes the entire private terminal DAG (including prep -> revert chains)
// and drops anything with an external predecessor or a successor leaving the
// private subgraph.
//
// Return boundary: Return leaves are deliberately kept in the parent region.
// Both absorbing all private Return exits and absorbing them only when a
// non-terminal external exit remains were measured to regress C/Wasm source
// cases (early `return` exits inside a loop switch) and shared-structurer unit
// tests, because a child natural loop that owns Return exits changes the
// fallback/exit structure.  Unreachable and empty-Fallthrough leaves are
// always absorbed, which covers the EVM revert/Panic terminals H1-a targets
// without changing Return-exit handling.
bool absorbLoopPrivateTerminalSubgraph(
    const StructuredCFG &Cfg,
    const std::map<BlockId, std::set<BlockId>> &Preds,
    const std::map<BlockId, std::set<BlockId>> &Dom,
    const std::vector<BlockId> &BlockOrder,
    const std::vector<LoopCandidate> &Candidates, std::size_t LoopIndex,
    BlockId RootHead, std::set<BlockId> &OutAbsorbed) {
  const LoopCandidate &Loop = Candidates[LoopIndex];
  std::set<BlockId> LoopSet(Loop.Blocks.begin(), Loop.Blocks.end());
  const BlockId Head = Loop.Head;

  std::set<BlockId> CandidatesSet;
  std::vector<std::set<BlockId>> AtomicLoopGroups;
  // A closed natural subloop that is disjoint from this loop but wholly
  // dominated by its head may be absorbed together with the private terminal
  // subgraph that reaches it (H1-a extension).  Admit all of its blocks as an
  // atomic group; the fixed point below drops the whole group if it cannot be
  // kept completely inside the enclosing loop.
  for (std::size_t OtherIndex = 0; OtherIndex < Candidates.size();
       ++OtherIndex) {
    if (OtherIndex == LoopIndex) {
      continue;
    }
    const LoopCandidate &Other = Candidates[OtherIndex];
    if (Other.Blocks.empty()) {
      continue;
    }
    bool DisjointFromLoop = true;
    for (BlockId Id : Other.Blocks) {
      if (contains(LoopSet, Id)) {
        DisjointFromLoop = false;
        break;
      }
    }
    if (!DisjointFromLoop) {
      continue;
    }
    bool Eligible = true;
    std::set<BlockId> Group;
    for (BlockId Id : Other.Blocks) {
      const CFGBlock *Block = Cfg.getBlock(Id);
      if (Block == nullptr || Id == RootHead || Id == Head) {
        Eligible = false;
        break;
      }
      auto PredIt = Preds.find(Id);
      if (PredIt == Preds.end() || PredIt->second.empty()) {
        Eligible = false;
        break;
      }
      auto DomIt = Dom.find(Id);
      if (DomIt == Dom.end() || !contains(DomIt->second, Head)) {
        Eligible = false;
        break;
      }
      Group.insert(Id);
    }
    if (!Eligible) {
      continue;
    }
    CandidatesSet.insert(Group.begin(), Group.end());
    AtomicLoopGroups.push_back(std::move(Group));
  }
  for (BlockId Id : BlockOrder) {
    const CFGBlock *Block = Cfg.getBlock(Id);
    if (Block == nullptr || contains(LoopSet, Id) || Id == RootHead ||
        Id == Head) {
      continue;
    }
    auto PredIt = Preds.find(Id);
    if (PredIt == Preds.end() || PredIt->second.empty()) {
      continue;
    }
    auto DomIt = Dom.find(Id);
    if (DomIt == Dom.end() || !contains(DomIt->second, Head)) {
      continue;
    }
    bool OwnedByOtherLoop = false;
    for (std::size_t OtherIndex = 0; OtherIndex < Candidates.size();
         ++OtherIndex) {
      if (OtherIndex == LoopIndex) {
        continue;
      }
      const LoopCandidate &Other = Candidates[OtherIndex];
      if (!contains(Other.Blocks, Id)) {
        continue;
      }
      // An outer loop containing this loop is allowed; an inner or disjoint
      // loop that owns the block must keep it to preserve laminar nesting.
      if (!contains(Other.Blocks, Head)) {
        OwnedByOtherLoop = true;
        break;
      }
    }
    if (!OwnedByOtherLoop) {
      CandidatesSet.insert(Id);
    }
  }

  std::set<BlockId> Kept =
      computeLoopPrivateFixedPoint(Cfg, Preds, LoopSet, CandidatesSet,
                                   AtomicLoopGroups);

  OutAbsorbed = std::move(Kept);
  return !OutAbsorbed.empty();
}

// J1-a-1: a natural loop with exactly two external successors {Bridge, Target}
// can absorb a single-predecessor unconditional exit bridge into the loop
// region.  The bridge is entered only from one block inside the loop, has no
// side exits, and unconditionally forwards to Target (the loop's other exit).
// Moving the bridge into the loop makes Target the sole follow block; the
// Phoenix loop reducer then inlines the bridge body into the exiting branch
// and emits a plain break instead of a goto, without copying any statement.
bool isSinglePredExitBridge(const StructuredCFG &Cfg,
                            const std::map<BlockId, std::set<BlockId>> &Preds,
                            const std::map<BlockId, std::set<BlockId>> &Dom,
                            const std::vector<LoopCandidate> &Candidates,
                            std::size_t LoopIndex,
                            const std::set<BlockId> &LoopSet, BlockId RootHead,
                            BlockId Bridge, BlockId Target) {
  if (Bridge == Target || Bridge == RootHead || contains(LoopSet, Bridge)) {
    return false;
  }
  if (!Cfg.blocks().empty() && Bridge == Cfg.blocks().front().Id) {
    return false;
  }
  const LoopCandidate &Loop = Candidates[LoopIndex];
  if (Bridge == Loop.Head) {
    return false;
  }
  for (std::size_t OtherIndex = 0; OtherIndex < Candidates.size();
       ++OtherIndex) {
    if (OtherIndex == LoopIndex) {
      continue;
    }
    if (contains(Candidates[OtherIndex].Blocks, Bridge)) {
      return false;
    }
  }
  const CFGBlock *BridgeBlock = Cfg.getBlock(Bridge);
  if (BridgeBlock == nullptr ||
      BridgeBlock->Terminator != TerminatorKind::Fallthrough ||
      BridgeBlock->Successors.size() != 1 ||
      BridgeBlock->Successors.front() != Target) {
    return false;
  }
  auto PredIt = Preds.find(Bridge);
  if (PredIt == Preds.end() || PredIt->second.size() != 1) {
    return false;
  }
  const BlockId Pred = *PredIt->second.begin();
  if (!contains(LoopSet, Pred)) {
    return false;
  }
  const CFGBlock *PredBlock = Cfg.getBlock(Pred);
  if (PredBlock == nullptr || PredBlock->Terminator == TerminatorKind::Switch) {
    return false;
  }
  if (std::count(PredBlock->Successors.begin(), PredBlock->Successors.end(),
                 Bridge) != 1) {
    return false;
  }
  // A switch anywhere else must not reach the bridge through a case edge
  // that is not represented in the predecessor set.
  for (const CFGBlock &Block : Cfg.blocks()) {
    if (Block.Terminator != TerminatorKind::Switch) {
      continue;
    }
    for (const SwitchCase &Case : Block.Cases) {
      if (Case.Target == Bridge) {
        return false;
      }
    }
  }
  auto DomIt = Dom.find(Bridge);
  if (DomIt == Dom.end() || !contains(DomIt->second, Loop.Head)) {
    return false;
  }
  return true;
}

std::optional<BlockId> findSinglePredExitBridge(
    const StructuredCFG &Cfg, const std::map<BlockId, std::set<BlockId>> &Preds,
    const std::map<BlockId, std::set<BlockId>> &Dom,
    const std::vector<LoopCandidate> &Candidates, std::size_t LoopIndex,
    BlockId RootHead) {
  const LoopCandidate &Loop = Candidates[LoopIndex];
  std::set<BlockId> LoopSet(Loop.Blocks.begin(), Loop.Blocks.end());
  std::vector<BlockId> Successors = collectSuccessors(Cfg, LoopSet);
  if (Successors.size() != 2) {
    return std::nullopt;
  }
  const BlockId First = Successors[0];
  const BlockId Second = Successors[1];
  const bool FirstIsBridge =
      isSinglePredExitBridge(Cfg, Preds, Dom, Candidates, LoopIndex, LoopSet,
                             RootHead, First, Second);
  const bool SecondIsBridge =
      isSinglePredExitBridge(Cfg, Preds, Dom, Candidates, LoopIndex, LoopSet,
                             RootHead, Second, First);
  if (FirstIsBridge == SecondIsBridge) {
    return std::nullopt;
  }
  return FirstIsBridge ? First : Second;
}

void identifyNaturalLoopChildren(const StructuredCFG &Cfg, RegionTree &Tree,
                                 RegionId RootId) {
  Region *Root = Tree.getRegion(RootId);
  if (Root == nullptr || Root->Head == InvalidBlockId) {
    return;
  }

  std::map<BlockId, std::set<BlockId>> Preds = buildPredecessors(Cfg);
  std::map<BlockId, std::set<BlockId>> Dom =
      computeDominators(Cfg, Root->Head, Preds);

  std::vector<BlockId> BlockOrder;
  BlockOrder.reserve(Cfg.blocks().size());
  for (const CFGBlock &Block : Cfg.blocks()) {
    BlockOrder.push_back(Block.Id);
  }

  std::vector<LoopCandidate> Candidates =
      filterLaminarLoops(collectLoopCandidates(Cfg, Preds, Dom, BlockOrder));
  std::stable_sort(Candidates.begin(), Candidates.end(),
                   [](const LoopCandidate &A, const LoopCandidate &B) {
                     if (A.Blocks.size() != B.Blocks.size()) {
                       return A.Blocks.size() < B.Blocks.size();
                     }
                     return A.Head < B.Head;
                   });
  for (std::size_t LoopIndex = 0; LoopIndex < Candidates.size();
       ++LoopIndex) {
    if (std::optional<BlockId> Bridge = findSinglePredExitBridge(
            Cfg, Preds, Dom, Candidates, LoopIndex, Root->Head)) {
      const std::vector<BlockId> BaseLoopBlocks =
          Candidates[LoopIndex].Blocks;
      std::vector<std::size_t> OuterLoops;
      for (std::size_t OtherIndex = 0; OtherIndex < Candidates.size();
           ++OtherIndex) {
        if (OtherIndex == LoopIndex) {
          continue;
        }
        const std::vector<BlockId> &OtherBlocks =
            Candidates[OtherIndex].Blocks;
        if (OtherBlocks.size() > BaseLoopBlocks.size() &&
            isSubset(BaseLoopBlocks, OtherBlocks)) {
          OuterLoops.push_back(OtherIndex);
        }
      }
      auto InsertBridge = [&](std::vector<BlockId> &Blocks) {
        if (std::find(Blocks.begin(), Blocks.end(), *Bridge) == Blocks.end()) {
          Blocks.push_back(*Bridge);
          sortLoopBlocksById(Blocks, BlockOrder);
        }
      };
      InsertBridge(Candidates[LoopIndex].Blocks);
      for (std::size_t OuterIndex : OuterLoops) {
        InsertBridge(Candidates[OuterIndex].Blocks);
      }
    }
    const std::vector<BlockId> OriginalLoopBlocks =
        Candidates[LoopIndex].Blocks;
    std::set<BlockId> Absorbed;
    if (!absorbLoopPrivateTerminalSubgraph(
            Cfg, Preds, Dom, BlockOrder, Candidates, LoopIndex, Root->Head,
            Absorbed)) {
      continue;
    }
    std::vector<std::size_t> OuterLoops;
    for (std::size_t OtherIndex = 0; OtherIndex < Candidates.size();
         ++OtherIndex) {
      if (OtherIndex == LoopIndex) {
        continue;
      }
      const std::vector<BlockId> &OtherBlocks = Candidates[OtherIndex].Blocks;
      if (OtherBlocks.size() > OriginalLoopBlocks.size() &&
          isSubset(OriginalLoopBlocks, OtherBlocks)) {
        OuterLoops.push_back(OtherIndex);
      }
    }
    std::set<BlockId> LoopBlocks(Candidates[LoopIndex].Blocks.begin(),
                                 Candidates[LoopIndex].Blocks.end());
    LoopBlocks.insert(Absorbed.begin(), Absorbed.end());
    Candidates[LoopIndex].Blocks.assign(LoopBlocks.begin(), LoopBlocks.end());
    sortLoopBlocksById(Candidates[LoopIndex].Blocks, BlockOrder);
    for (std::size_t OuterIndex : OuterLoops) {
      std::set<BlockId> OuterBlocks(Candidates[OuterIndex].Blocks.begin(),
                                    Candidates[OuterIndex].Blocks.end());
      OuterBlocks.insert(Absorbed.begin(), Absorbed.end());
      Candidates[OuterIndex].Blocks.assign(OuterBlocks.begin(),
                                           OuterBlocks.end());
      sortLoopBlocksById(Candidates[OuterIndex].Blocks, BlockOrder);
    }
  }
  std::map<RegionId, std::vector<BlockId>> RegionBlocks;
  std::vector<RegionId> LoopRegionIds;
  RegionBlocks[RootId] = Root->Blocks;

  for (const LoopCandidate &Candidate : Candidates) {
    Region Loop = makeLoopRegion(Cfg, Candidate);
    RegionId LoopId = Tree.addRegion(std::move(Loop));
    RegionBlocks[LoopId] = Candidate.Blocks;
    LoopRegionIds.push_back(LoopId);
  }

  for (RegionId ChildId : LoopRegionIds) {
    const std::vector<BlockId> &ChildBlocks = RegionBlocks[ChildId];
    RegionId ParentId = RootId;
    std::size_t ParentSize = RegionBlocks.count(RootId) != 0
                                 ? RegionBlocks[RootId].size()
                                 : 0;
    bool HasNonRootParent = false;
    for (RegionId CandidateParent : LoopRegionIds) {
      if (CandidateParent == ChildId) {
        continue;
      }
      const std::vector<BlockId> &CandidateBlocks =
          RegionBlocks[CandidateParent];
      // A parent region must strictly contain the child.  Do not compare
      // against Root's block count: a non-Root loop may cover exactly all
      // blocks of Root (for example when J1-a-2 atomic loop-group absorption
      // pulls an inner loop and its private terminal exits into the outer
      // loop), yet it is still the proper, innermost parent of the child.
      if (CandidateBlocks.size() <= ChildBlocks.size() ||
          !isSubset(ChildBlocks, CandidateBlocks)) {
        continue;
      }
      if (!HasNonRootParent || CandidateBlocks.size() < ParentSize) {
        ParentId = CandidateParent;
        ParentSize = CandidateBlocks.size();
        HasNonRootParent = true;
      }
    }

    Region *Parent = Tree.getRegion(ParentId);
    if (Parent != nullptr) {
      Parent->Children.push_back(ChildId);
    }
  }
}

// ---------------------------------------------------------------------------
// Angr-style acyclic single-entry single-exit region identification.
//
// The working graph is a quotient graph of the direct members of one region:
// basic blocks that are not owned by a child region, plus child regions as
// single atomic nodes.  Natural loops are identified first; acyclic regions
// are then discovered bottom-up (inside loops first, then the root region) by
// the same dominance/post-dominance/dominance-frontier check that angr's
// RegionIdentifier uses in `_make_acyclic_region`.
// ---------------------------------------------------------------------------

struct NodeKey {
  // 0 = basic block, 1 = child region, 2 = synthetic post-dominator exit.
  std::uint8_t Kind = 0;
  std::uint32_t Id = 0;

  static NodeKey block(BlockId Id) { return NodeKey{0, Id}; }
  static NodeKey region(RegionId Id) { return NodeKey{1, Id}; }
  static NodeKey dummy() { return NodeKey{2, 0}; }

  bool operator==(const NodeKey &Other) const {
    return Kind == Other.Kind && Id == Other.Id;
  }
  bool operator!=(const NodeKey &Other) const { return !(*this == Other); }
  bool operator<(const NodeKey &Other) const {
    return std::tie(Kind, Id) < std::tie(Other.Kind, Other.Id);
  }
};

struct MemberGraph {
  std::set<NodeKey> Nodes;
  std::map<NodeKey, std::set<NodeKey>> Succs;
  std::map<NodeKey, std::set<NodeKey>> Preds;

  void addNode(NodeKey Node) {
    Nodes.insert(Node);
    Succs[Node];
    Preds[Node];
  }

  void addEdge(NodeKey From, NodeKey To) {
    if (!containsNode(From) || !containsNode(To)) {
      return;
    }
    Succs[From].insert(To);
    Preds[To].insert(From);
  }

  void removeEdge(NodeKey From, NodeKey To) {
    auto SuccIt = Succs.find(From);
    if (SuccIt != Succs.end()) {
      SuccIt->second.erase(To);
    }
    auto PredIt = Preds.find(To);
    if (PredIt != Preds.end()) {
      PredIt->second.erase(From);
    }
  }

  void removeNode(NodeKey Node) {
    auto SuccIt = Succs.find(Node);
    if (SuccIt != Succs.end()) {
      for (NodeKey Succ : SuccIt->second) {
        auto PredIt = Preds.find(Succ);
        if (PredIt != Preds.end()) {
          PredIt->second.erase(Node);
        }
      }
      Succs.erase(SuccIt);
    }
    auto PredIt = Preds.find(Node);
    if (PredIt != Preds.end()) {
      for (NodeKey Pred : PredIt->second) {
        auto SuccIt2 = Succs.find(Pred);
        if (SuccIt2 != Succs.end()) {
          SuccIt2->second.erase(Node);
        }
      }
      Preds.erase(PredIt);
    }
    Nodes.erase(Node);
  }

  bool containsNode(NodeKey Node) const {
    return Nodes.find(Node) != Nodes.end();
  }

  const std::set<NodeKey> &succs(NodeKey Node) const {
    static const std::set<NodeKey> Empty;
    auto It = Succs.find(Node);
    return It == Succs.end() ? Empty : It->second;
  }

  const std::set<NodeKey> &preds(NodeKey Node) const {
    static const std::set<NodeKey> Empty;
    auto It = Preds.find(Node);
    return It == Preds.end() ? Empty : It->second;
  }
};

struct DomInfo {
  std::map<NodeKey, NodeKey> Idoms;
  std::map<NodeKey, std::set<NodeKey>> Frontiers;

  bool has(NodeKey Node) const { return Idoms.find(Node) != Idoms.end(); }

  bool dominates(NodeKey A, NodeKey B) const {
    if (A == B) {
      return true;
    }
    if (!has(B)) {
      return false;
    }
    NodeKey Current = B;
    std::set<NodeKey> Seen;
    while (true) {
      auto It = Idoms.find(Current);
      if (It == Idoms.end()) {
        return false;
      }
      NodeKey Next = It->second;
      if (Next == Current) {
        return false;
      }
      if (Next == A) {
        return true;
      }
      if (!Seen.insert(Next).second) {
        return false;
      }
      Current = Next;
    }
  }

  NodeKey idom(NodeKey Node) const {
    auto It = Idoms.find(Node);
    return It == Idoms.end() ? NodeKey{255, 0} : It->second;
  }

  const std::set<NodeKey> &df(NodeKey Node) const {
    static const std::set<NodeKey> Empty;
    auto It = Frontiers.find(Node);
    return It == Frontiers.end() ? Empty : It->second;
  }
};

unsigned popcountWords(const std::vector<std::uint64_t> &Words) {
  unsigned Count = 0;
  for (std::uint64_t W : Words) {
    Count += static_cast<unsigned>(__builtin_popcountll(W));
  }
  return Count;
}

bool hasBit(const std::vector<std::uint64_t> &Words, std::size_t Bit) {
  return (Words[Bit / 64] & (std::uint64_t{1} << (Bit % 64))) != 0;
}

void setBit(std::vector<std::uint64_t> &Words, std::size_t Bit) {
  Words[Bit / 64] |= (std::uint64_t{1} << (Bit % 64));
}

class AcyclicRegionIdentifier {
public:
  AcyclicRegionIdentifier(const StructuredCFG &Cfg, RegionTree &Tree)
      : Cfg(Cfg), Tree(Tree) {
    for (const CFGBlock &Block : Cfg.blocks()) {
      BlockOrderIndex[Block.Id] = BlockOrder.size();
      BlockOrder.push_back(Block.Id);
    }
  }

  void run() {
    if (Tree.root() == InvalidRegionId) {
      return;
    }
    // Inner loops first (smaller block sets), then the root region.  Natural
    // loop candidates are created in laminar order; sorting by block count
    // keeps the same bottom-up processing order even if region ids change.
    std::vector<RegionId> Parents;
    for (const Region &R : Tree.regions()) {
      if (R.Kind == RegionKind::NaturalLoop) {
        Parents.push_back(R.Id);
      }
    }
    std::sort(Parents.begin(), Parents.end(), [&](RegionId A, RegionId B) {
      const Region *RA = Tree.getRegion(A);
      const Region *RB = Tree.getRegion(B);
      std::size_t SA = RA == nullptr ? 0 : RA->Blocks.size();
      std::size_t SB = RB == nullptr ? 0 : RB->Blocks.size();
      if (SA != SB) {
        return SA < SB;
      }
      return A < B;
    });
    Parents.push_back(Tree.root());

    for (RegionId ParentId : Parents) {
      identifyAcyclicInRegion(ParentId);
    }
  }

private:
  const StructuredCFG &Cfg;
  RegionTree &Tree;
  std::vector<BlockId> BlockOrder;
  std::map<BlockId, std::size_t> BlockOrderIndex;

  BlockId firstBlockOfNode(NodeKey Node) const {
    if (Node.Kind == 0) {
      return Node.Id;
    }
    if (Node.Kind == 1) {
      const Region *R = Tree.getRegion(Node.Id);
      if (R == nullptr) {
        return InvalidBlockId;
      }
      if (R->Head != InvalidBlockId) {
        return R->Head;
      }
      return R->Blocks.empty() ? InvalidBlockId : R->Blocks.front();
    }
    return InvalidBlockId;
  }

  std::pair<BlockId, std::pair<std::uint8_t, std::uint32_t>>
  nodeSortKey(NodeKey Node) const {
    BlockId Head = firstBlockOfNode(Node);
    if (Head == InvalidBlockId) {
      Head = std::numeric_limits<BlockId>::max();
    }
    return {Head, {Node.Kind, Node.Id}};
  }

  std::vector<NodeKey> ordered(const std::set<NodeKey> &Nodes) const {
    std::vector<NodeKey> Result(Nodes.begin(), Nodes.end());
    std::sort(Result.begin(), Result.end(), [&](NodeKey A, NodeKey B) {
      return nodeSortKey(A) < nodeSortKey(B);
    });
    return Result;
  }

  std::vector<BlockId> memberBlocks(const std::set<NodeKey> &Members) const {
    std::set<BlockId> Blocks;
    for (NodeKey Node : Members) {
      if (Node.Kind == 0) {
        Blocks.insert(Node.Id);
      } else if (Node.Kind == 1) {
        const Region *R = Tree.getRegion(Node.Id);
        if (R != nullptr) {
          Blocks.insert(R->Blocks.begin(), R->Blocks.end());
        }
      }
    }
    std::vector<BlockId> Result;
    Result.reserve(Blocks.size());
    for (BlockId Block : BlockOrder) {
      if (Blocks.count(Block) != 0) {
        Result.push_back(Block);
      }
    }
    return Result;
  }

  MemberGraph buildMemberGraph(RegionId ParentId,
                               std::map<BlockId, NodeKey> &Owner) const {
    MemberGraph Graph;
    const Region *Parent = Tree.getRegion(ParentId);
    if (Parent == nullptr) {
      return Graph;
    }

    for (RegionId ChildId : Parent->Children) {
      const Region *Child = Tree.getRegion(ChildId);
      if (Child == nullptr) {
        continue;
      }
      NodeKey ChildNode = NodeKey::region(ChildId);
      Graph.addNode(ChildNode);
      for (BlockId Block : Child->Blocks) {
        Owner[Block] = ChildNode;
      }
    }

    for (BlockId Block : Parent->Blocks) {
      auto It = Owner.find(Block);
      if (It == Owner.end()) {
        NodeKey BlockNode = NodeKey::block(Block);
        Owner[Block] = BlockNode;
        Graph.addNode(BlockNode);
      }
    }

    for (BlockId Block : Parent->Blocks) {
      auto FromIt = Owner.find(Block);
      if (FromIt == Owner.end()) {
        continue;
      }
      const CFGBlock *CfgBlock = Cfg.getBlock(Block);
      if (CfgBlock == nullptr) {
        continue;
      }
      NodeKey From = FromIt->second;
      for (BlockId Succ : CfgBlock->Successors) {
        auto ToIt = Owner.find(Succ);
        if (ToIt == Owner.end()) {
          continue;
        }
        if (From != ToIt->second) {
          Graph.addEdge(From, ToIt->second);
        }
      }
    }
    return Graph;
  }

  DomInfo computeDomInfo(const MemberGraph &Graph, NodeKey Entry,
                         bool Reverse) const {
    DomInfo Result;
    if (!Graph.containsNode(Entry)) {
      return Result;
    }

    auto successorsOf = [&](NodeKey Node) -> const std::set<NodeKey> & {
      return Reverse ? Graph.preds(Node) : Graph.succs(Node);
    };
    auto predecessorsOf = [&](NodeKey Node) -> const std::set<NodeKey> & {
      return Reverse ? Graph.succs(Node) : Graph.preds(Node);
    };

    // Collect nodes reachable from Entry in the dominance direction.
    std::set<NodeKey> ReachableSet;
    std::vector<NodeKey> Stack = {Entry};
    while (!Stack.empty()) {
      NodeKey Current = Stack.back();
      Stack.pop_back();
      if (!ReachableSet.insert(Current).second) {
        continue;
      }
      for (NodeKey Succ : successorsOf(Current)) {
        if (Graph.containsNode(Succ) && ReachableSet.count(Succ) == 0) {
          Stack.push_back(Succ);
        }
      }
    }

    std::vector<NodeKey> Reachable;
    Reachable.reserve(ReachableSet.size());
    for (NodeKey Node : Graph.Nodes) {
      if (ReachableSet.count(Node) != 0) {
        Reachable.push_back(Node);
      }
    }
    std::map<NodeKey, std::size_t> Index;
    for (std::size_t I = 0; I < Reachable.size(); ++I) {
      Index[Reachable[I]] = I;
    }
    const std::size_t WordCount = (Reachable.size() + 63) / 64;
    const std::vector<std::uint64_t> AllBits(
        WordCount, ~std::uint64_t{0});

    std::vector<std::vector<std::uint64_t>> Dom(
        Reachable.size(), AllBits);
    std::size_t EntryIndex = Index[Entry];
    for (std::size_t I = 0; I < Reachable.size(); ++I) {
      if (I != EntryIndex) {
        // Last word may have unused bits; those do not affect equality or
        // intersections with valid masks, but clear them for cleanliness.
        if (Reachable.size() % 64 != 0) {
          Dom[I].back() &= (std::uint64_t{1} << (Reachable.size() % 64)) - 1;
        }
      }
    }
    Dom[EntryIndex].assign(WordCount, 0);
    setBit(Dom[EntryIndex], EntryIndex);

    bool Changed = true;
    while (Changed) {
      Changed = false;
      for (std::size_t I = 0; I < Reachable.size(); ++I) {
        if (I == EntryIndex) {
          continue;
        }
        std::vector<std::uint64_t> NewDom(WordCount, ~std::uint64_t{0});
        if (Reachable.size() % 64 != 0) {
          NewDom.back() &= (std::uint64_t{1} << (Reachable.size() % 64)) - 1;
        }
        bool HasPred = false;
        for (NodeKey Pred : predecessorsOf(Reachable[I])) {
          auto It = Index.find(Pred);
          if (It == Index.end()) {
            continue;
          }
          if (!HasPred) {
            NewDom = Dom[It->second];
            HasPred = true;
          } else {
            for (std::size_t W = 0; W < WordCount; ++W) {
              NewDom[W] &= Dom[It->second][W];
            }
          }
        }
        if (!HasPred) {
          NewDom.assign(WordCount, 0);
        }
        setBit(NewDom, I);
        if (NewDom != Dom[I]) {
          Dom[I] = std::move(NewDom);
          Changed = true;
        }
      }
    }

    // Derive immediate dominators from the dominator sets.
    for (std::size_t I = 0; I < Reachable.size(); ++I) {
      if (I == EntryIndex) {
        Result.Idoms[Reachable[I]] = Reachable[I];
        continue;
      }
      std::size_t Best = Reachable.size();
      unsigned BestCount = 0;
      for (std::size_t D = 0; D < Reachable.size(); ++D) {
        if (D == I || !hasBit(Dom[I], D)) {
          continue;
        }
        unsigned Count = popcountWords(Dom[D]);
        if (Best == Reachable.size() || Count > BestCount) {
          Best = D;
          BestCount = Count;
        }
      }
      if (Best != Reachable.size()) {
        Result.Idoms[Reachable[I]] = Reachable[Best];
      }
    }

    // Dominance frontiers.  Mirrors angr's IncrementalDominators.init_dfs.
    for (std::size_t I = 0; I < Reachable.size(); ++I) {
      NodeKey U = Reachable[I];
      const std::set<NodeKey> &Preds = predecessorsOf(U);
      if (Preds.size() < 2) {
        continue;
      }
      NodeKey IdU = Result.idom(U);
      for (NodeKey V : Preds) {
        if (!Result.has(V)) {
          continue;
        }
        NodeKey Runner = V;
        std::set<NodeKey> Guard;
        while (Runner != IdU) {
          if (!Guard.insert(Runner).second) {
            break;
          }
          Result.Frontiers[Runner].insert(U);
          auto It = Result.Idoms.find(Runner);
          if (It == Result.Idoms.end() || It->second == Runner) {
            break;
          }
          Runner = It->second;
        }
      }
    }

    return Result;
  }

  bool checkRegion(const MemberGraph &Graph, NodeKey StartNode,
                   NodeKey EndNode, const DomInfo &Doms) const {
    std::set<NodeKey> StartFrontier;
    bool HaveStartFrontier = false;

    if (!Doms.dominates(StartNode, EndNode)) {
      StartFrontier = Doms.df(StartNode);
      HaveStartFrontier = true;
      for (NodeKey Node : StartFrontier) {
        if (Node != StartNode && Node != EndNode) {
          return false;
        }
      }
    }

    std::set<NodeKey> EndFrontier = Doms.df(EndNode);
    for (NodeKey Node : EndFrontier) {
      if (Doms.dominates(StartNode, Node) && Node != EndNode) {
        return false;
      }
    }

    if (!HaveStartFrontier) {
      StartFrontier = Doms.df(StartNode);
    }

    for (NodeKey Node : StartFrontier) {
      if (Node == StartNode || Node == EndNode) {
        continue;
      }
      if (EndFrontier.count(Node) == 0) {
        return false;
      }
      for (NodeKey Pred : Graph.preds(Node)) {
        if (Doms.dominates(StartNode, Pred) &&
            !Doms.dominates(EndNode, Pred)) {
          return false;
        }
      }
    }

    return true;
  }

  std::optional<std::set<NodeKey>>
  computeRegionNodes(const MemberGraph &Graph, NodeKey Node,
                     const std::set<NodeKey> &Frontier,
                     std::optional<NodeKey> DummyEndnode) const {
    std::set<NodeKey> Traversed;
    std::vector<NodeKey> Queue = {Node};
    while (!Queue.empty()) {
      NodeKey Current = Queue.back();
      Queue.pop_back();
      if (Frontier.count(Current) != 0) {
        continue;
      }
      if (DummyEndnode.has_value() && Current == *DummyEndnode) {
        continue;
      }
      if (!Traversed.insert(Current).second) {
        continue;
      }
      for (NodeKey Succ : Graph.succs(Current)) {
        if (DummyEndnode.has_value() && Succ == *DummyEndnode) {
          continue;
        }
        if (Frontier.count(Succ) != 0 || Traversed.count(Succ) != 0) {
          continue;
        }
        Queue.push_back(Succ);
      }
    }
    if (Traversed.size() > 1) {
      return Traversed;
    }
    return std::nullopt;
  }

  bool isAcyclicSubgraph(const MemberGraph &Graph,
                         const std::set<NodeKey> &Members) const {
    // 0 = unvisited, 1 = on stack, 2 = done
    std::map<NodeKey, int> State;
    std::function<bool(NodeKey)> Visit = [&](NodeKey Node) -> bool {
      int &NodeState = State[Node];
      if (NodeState == 1) {
        return false;
      }
      if (NodeState == 2) {
        return true;
      }
      NodeState = 1;
      for (NodeKey Succ : Graph.succs(Node)) {
        if (Members.count(Succ) == 0) {
          continue;
        }
        if (!Visit(Succ)) {
          return false;
        }
      }
      NodeState = 2;
      return true;
    };
    for (NodeKey Node : Members) {
      if (!Visit(Node)) {
        return false;
      }
    }
    return true;
  }

  std::vector<NodeKey> dfsPostorder(const MemberGraph &Graph,
                                    NodeKey Source) const {
    std::vector<NodeKey> Postorder;
    std::set<NodeKey> Visited;
    struct Frame {
      NodeKey Node;
      bool PreVisit;
    };
    std::vector<Frame> Stack;
    Stack.push_back({Source, true});
    while (!Stack.empty()) {
      Frame Current = Stack.back();
      Stack.pop_back();
      if (Current.PreVisit) {
        if (!Visited.insert(Current.Node).second) {
          continue;
        }
        Stack.push_back({Current.Node, false});
        std::vector<NodeKey> Succs = ordered(Graph.succs(Current.Node));
        for (auto It = Succs.rbegin(); It != Succs.rend(); ++It) {
          if (Visited.count(*It) == 0) {
            Stack.push_back({*It, true});
          }
        }
      } else {
        Postorder.push_back(Current.Node);
      }
    }
    return Postorder;
  }

  void identifyAcyclicInRegion(RegionId ParentId) {
    const Region *Parent = Tree.getRegion(ParentId);
    if (Parent == nullptr || Parent->Head == InvalidBlockId ||
        Parent->Blocks.empty()) {
      return;
    }
    RegionKind ParentKind = Parent->Kind;
    BlockId ParentHead = Parent->Head;

    std::map<BlockId, NodeKey> Owner;
    MemberGraph Graph = buildMemberGraph(ParentId, Owner);
    if (Graph.Nodes.empty()) {
      return;
    }

    NodeKey HeadNode;
    auto HeadIt = Owner.find(ParentHead);
    if (HeadIt != Owner.end()) {
      HeadNode = HeadIt->second;
    } else {
      HeadNode = *Graph.Nodes.begin();
    }

    std::set<std::pair<NodeKey, NodeKey>> FailedAttempts;
    while (identifyOneAcyclic(ParentId, ParentKind, Graph, HeadNode,
                              FailedAttempts)) {
    }
  }

  bool identifyOneAcyclic(
      RegionId ParentId, RegionKind ParentKind, MemberGraph &Graph,
      NodeKey &HeadNode,
      std::set<std::pair<NodeKey, NodeKey>> &FailedAttempts) {
    if (!Graph.containsNode(HeadNode)) {
      return false;
    }

    MemberGraph GraphCopy = Graph;

    std::set<NodeKey> HeadInPreds = Graph.preds(HeadNode);
    for (NodeKey Pred : HeadInPreds) {
      GraphCopy.removeEdge(Pred, HeadNode);
    }

    std::vector<NodeKey> Endnodes;
    for (NodeKey Node : GraphCopy.Nodes) {
      if (GraphCopy.succs(Node).empty()) {
        Endnodes.push_back(Node);
      }
    }
    if (Endnodes.empty()) {
      return false;
    }
    std::sort(Endnodes.begin(), Endnodes.end(),
              [&](NodeKey A, NodeKey B) {
                return nodeSortKey(A) < nodeSortKey(B);
              });

    bool AddDummyEndnode = false;
    if (Endnodes.size() > 1) {
      AddDummyEndnode = true;
    } else if (!HeadInPreds.empty() &&
               HeadInPreds.count(Endnodes.front()) == 0) {
      AddDummyEndnode = true;
    }

    std::optional<NodeKey> DummyEndnode;
    if (AddDummyEndnode) {
      DummyEndnode = NodeKey::dummy();
      GraphCopy.addNode(*DummyEndnode);
      for (NodeKey End : Endnodes) {
        GraphCopy.addEdge(End, *DummyEndnode);
      }
      Endnodes = {*DummyEndnode};
    }

    DomInfo Doms = computeDomInfo(GraphCopy, HeadNode, /*Reverse=*/false);
    DomInfo PostDoms = computeDomInfo(GraphCopy, Endnodes.front(),
                                      /*Reverse=*/true);

    std::vector<NodeKey> Postorder = dfsPostorder(GraphCopy, HeadNode);
    for (NodeKey Node : Postorder) {
      if (DummyEndnode.has_value() && Node == *DummyEndnode) {
        continue;
      }
      if (ParentKind == RegionKind::NaturalLoop && Node == HeadNode) {
        continue;
      }
      if (!GraphCopy.containsNode(Node)) {
        continue;
      }

      if (GraphCopy.succs(Node).empty()) {
        // Single-node terminal regions are intentionally left in their
        // parent; the parent already owns the block and renders it directly.
        continue;
      }

      if (!PostDoms.has(Node)) {
        continue;
      }
      NodeKey PostdomNode = PostDoms.idom(Node);
      while (PostDoms.has(PostdomNode)) {
        std::pair<NodeKey, NodeKey> Attempt{Node, PostdomNode};
        if (FailedAttempts.count(Attempt) == 0 &&
            checkRegion(GraphCopy, Node, PostdomNode, Doms)) {
          std::set<NodeKey> Frontier = {PostdomNode};
            std::optional<std::set<NodeKey>> RegionNodes =
                computeRegionNodes(GraphCopy, Node, Frontier, DummyEndnode);
          if (RegionNodes.has_value() &&
              isAcyclicSubgraph(GraphCopy, *RegionNodes)) {
            // The quotient graph only contains members of the parent region.
            // Expand the candidate back to real CFG blocks and check its true
            // external successors: an acyclic region must be single-exit
            // (SESE), so a loop escape edge to a block outside the parent
            // that creates multiple exits must not be collapsed into one.
            std::vector<BlockId> CandidateBlocks =
                memberBlocks(*RegionNodes);
            std::set<BlockId> CandidateBlockSet(CandidateBlocks.begin(),
                                                CandidateBlocks.end());
            bool HasMultipleExternalSuccessors =
                collectSuccessors(Cfg, CandidateBlockSet).size() > 1;
            // A synthetic goto block is a deoptimization artifact whose goto
            // must survive so shared switch-default / reused-entry edge
            // identities stay intact.  Wrapping it in an acyclic child region
            // lets the parent inline the target and drop that goto.
            bool ContainsSyntheticGoto = false;
            bool ContainsTerminalOnlyMultiExitLoop = false;
            for (NodeKey Member : *RegionNodes) {
              if (Member.Kind == 0) {
                const CFGBlock *Block = Cfg.getBlock(Member.Id);
                if (Block != nullptr &&
                    Block->CopyKind == CFGBlockCopyKind::SyntheticGoto) {
                  ContainsSyntheticGoto = true;
                }
                continue;
              }
              if (Member.Kind != 1) {
                continue;
              }
              const Region *ChildRegion = Tree.getRegion(Member.Id);
              if (ChildRegion == nullptr ||
                  ChildRegion->Kind != RegionKind::NaturalLoop ||
                  ChildRegion->Successors.size() <= 1) {
                continue;
              }
              bool AllTerminal = true;
              for (BlockId Succ : ChildRegion->Successors) {
                const CFGBlock *SuccBlock = Cfg.getBlock(Succ);
                if (SuccBlock == nullptr ||
                    (SuccBlock->Terminator != TerminatorKind::Return &&
                     SuccBlock->Terminator != TerminatorKind::Unreachable)) {
                  AllTerminal = false;
                  break;
                }
              }
              if (AllTerminal) {
                ContainsTerminalOnlyMultiExitLoop = true;
              }
            }
            // If the only nodes outside the candidate region are an entry
            // prefix, the candidate merely wraps a multi-exit loop together
            // with all of its terminal exits.  Such a region has no follow and
            // multiple exits; leave that shape to the parent so both exits are
            // still rendered instead of collapsing onto one of them.
            bool WrapsOnlyEntryPrefix =
                ContainsTerminalOnlyMultiExitLoop &&
                Graph.Nodes.size() <= RegionNodes->size() + 1;
            bool CoversWholeLoopBody =
                ParentKind == RegionKind::NaturalLoop &&
                RegionNodes->count(HeadNode) == 0 &&
                RegionNodes->size() + 1 == Graph.Nodes.size();
            bool HasSwitchMember = false;
            for (NodeKey Member : *RegionNodes) {
              if (Member.Kind == 0) {
                const CFGBlock *Block = Cfg.getBlock(Member.Id);
                if (Block != nullptr &&
                    Block->Terminator == TerminatorKind::Switch) {
                  HasSwitchMember = true;
                  break;
                }
              }
            }
            bool ContainsParentLoopContinue = false;
            if (ParentKind == RegionKind::NaturalLoop) {
              const Region *ParentRegion = Tree.getRegion(ParentId);
              BlockId ParentHead =
                  ParentRegion == nullptr ? InvalidBlockId : ParentRegion->Head;
              if (ParentHead != InvalidBlockId) {
                for (NodeKey Member : *RegionNodes) {
                  if (Member.Kind == 0) {
                    const CFGBlock *Block = Cfg.getBlock(Member.Id);
                    if (Block != nullptr &&
                        std::find(Block->Successors.begin(),
                                  Block->Successors.end(),
                                  ParentHead) != Block->Successors.end()) {
                      ContainsParentLoopContinue = true;
                      break;
                    }
                  } else if (Member.Kind == 1) {
                    const Region *Child = Tree.getRegion(Member.Id);
                    if (Child != nullptr &&
                        std::find(Child->Successors.begin(),
                                  Child->Successors.end(),
                                  ParentHead) != Child->Successors.end()) {
                      ContainsParentLoopContinue = true;
                      break;
                    }
                  }
                }
              }
            }
            if (HasMultipleExternalSuccessors || CoversWholeLoopBody ||
                ContainsParentLoopContinue ||
                HasSwitchMember || ContainsSyntheticGoto ||
                WrapsOnlyEntryPrefix) {
              FailedAttempts.insert(Attempt);
              if (!Doms.dominates(Node, PostdomNode)) break;
              NodeKey Next = PostDoms.idom(PostdomNode);
              if (Next == PostdomNode || !PostDoms.has(PostdomNode)) break;
              PostdomNode = Next;
              continue;
            }
            createAcyclicRegion(ParentId, ParentKind, Graph, HeadNode, Node,
                                *RegionNodes, Frontier, DummyEndnode);
            return true;
          }
        }
        FailedAttempts.insert(Attempt);
        if (!Doms.dominates(Node, PostdomNode)) {
          break;
        }
        NodeKey Next = PostDoms.idom(PostdomNode);
        if (Next == PostdomNode || !PostDoms.has(PostdomNode)) {
          break;
        }
        PostdomNode = Next;
      }
    }
    return false;
  }

  void createAcyclicRegion(RegionId ParentId, RegionKind ParentKind,
                           MemberGraph &Graph, NodeKey &HeadNode,
                           NodeKey StartNode,
                           const std::set<NodeKey> &RegionNodes,
                           const std::set<NodeKey> &Frontier,
                           std::optional<NodeKey> DummyEndnode) {
    (void)ParentKind;
    std::vector<BlockId> Blocks = memberBlocks(RegionNodes);

    Region NewRegion;
    NewRegion.Kind = RegionKind::Acyclic;
    NewRegion.Head = firstBlockOfNode(StartNode);
    NewRegion.Blocks = Blocks;
    std::set<BlockId> BlockSet(Blocks.begin(), Blocks.end());
    NewRegion.Successors = collectSuccessors(Cfg, BlockSet);
    if (NewRegion.Successors.size() == 1) {
      NewRegion.Follow = NewRegion.Successors.front();
    }

    std::vector<RegionId> ChildRegions;
    for (NodeKey Node : RegionNodes) {
      if (Node.Kind == 1) {
        ChildRegions.push_back(Node.Id);
      }
    }
    std::sort(ChildRegions.begin(), ChildRegions.end(),
              [&](RegionId A, RegionId B) {
                const Region *RA = Tree.getRegion(A);
                const Region *RB = Tree.getRegion(B);
                BlockId HA = RA == nullptr ? InvalidBlockId : RA->Head;
                BlockId HB = RB == nullptr ? InvalidBlockId : RB->Head;
                return std::tie(HA, A) < std::tie(HB, B);
              });
    NewRegion.Children = ChildRegions;

    RegionId NewRegionId = Tree.addRegion(std::move(NewRegion));
    Region *Parent = Tree.getRegion(ParentId);
    if (Parent != nullptr) {
      std::vector<RegionId> RebuiltChildren;
      RebuiltChildren.reserve(Parent->Children.size());
      for (RegionId ChildId : Parent->Children) {
        if (RegionNodes.count(NodeKey::region(ChildId)) != 0) {
          continue;
        }
        RebuiltChildren.push_back(ChildId);
      }
      RebuiltChildren.push_back(NewRegionId);
      Parent->Children = std::move(RebuiltChildren);
    }

    // Abstract the members in the parent's working quotient graph.
    std::set<NodeKey> InSources;
    for (NodeKey Pred : Graph.preds(StartNode)) {
      if (RegionNodes.count(Pred) == 0) {
        InSources.insert(Pred);
      }
    }
    std::set<NodeKey> OutTargets;
    for (NodeKey Member : RegionNodes) {
      for (NodeKey Succ : Graph.succs(Member)) {
        if (RegionNodes.count(Succ) == 0) {
          OutTargets.insert(Succ);
        }
      }
    }

    for (NodeKey Member : RegionNodes) {
      Graph.removeNode(Member);
    }
    NodeKey NewNode = NodeKey::region(NewRegionId);
    Graph.addNode(NewNode);
    for (NodeKey Src : InSources) {
      Graph.addEdge(Src, NewNode);
    }
    for (NodeKey Dst : OutTargets) {
      Graph.addEdge(NewNode, Dst);
    }
    for (NodeKey FrontierNode : Frontier) {
      if (DummyEndnode.has_value() && FrontierNode == *DummyEndnode) {
        continue;
      }
      if (Graph.containsNode(FrontierNode)) {
        Graph.addEdge(NewNode, FrontierNode);
      }
    }

    if (RegionNodes.count(HeadNode) != 0) {
      HeadNode = NewNode;
    }
  }
};

} // namespace

RegionTree RegionIdentifier::identifyRoot(const StructuredCFG &Cfg) {
  RegionTree Tree;

  Region Root;
  if (!Cfg.blocks().empty()) {
    Root.Head = Cfg.blocks().front().Id;
  }
  Root.Blocks.reserve(Cfg.blocks().size());
  for (const CFGBlock &Block : Cfg.blocks()) {
    Root.Blocks.push_back(Block.Id);
  }

  RegionId RootId = Tree.addRegion(std::move(Root));
  Tree.setRoot(RootId);
  identifyNaturalLoopChildren(Cfg, Tree, RootId);
  if (const char *Disable = std::getenv("NOTDEC_DISABLE_ACYCLIC_REGIONS");
      Disable == nullptr || Disable[0] == '\0' || Disable[0] == '0') {
    AcyclicRegionIdentifier(Cfg, Tree).run();
  }
  return Tree;
}

OverlayManager RegionIdentifier::identifyOverlay(const StructuredCFG &Cfg) {
  return OverlayManager(identifyRoot(Cfg), Cfg);
}

} // namespace notdec::backend::structuring
