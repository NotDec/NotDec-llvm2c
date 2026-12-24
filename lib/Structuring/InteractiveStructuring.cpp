#include "notdec-backends/Structuring/InteractiveStructuring.h"

#include <llvm/Support/Error.h>
#include <llvm/Support/FileSystem.h>
#include <llvm/Support/JSON.h>
#include <llvm/Support/MemoryBuffer.h>
#include <llvm/Support/raw_ostream.h>

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <limits>
#include <set>
#include <sstream>
#include <utility>

namespace notdec::backend::structuring::interactive {

namespace {

// ---------------------------------------------------------------------------
// Small helpers
// ---------------------------------------------------------------------------

std::string blockRef(BlockId Id) { return "B" + std::to_string(Id); }

std::string regionRef(RegionId Id) { return "R" + std::to_string(Id); }

const Region *findRegionById(const RegionTree &Regions, RegionId Id) {
  if (Id == InvalidRegionId) {
    return nullptr;
  }
  for (const Region &R : Regions.regions()) {
    if (R.Id == Id) {
      return &R;
    }
  }
  return nullptr;
}

bool vectorContains(const std::vector<BlockId> &Values, BlockId Id) {
  return std::find(Values.begin(), Values.end(), Id) != Values.end();
}

std::vector<BlockId> successorsOfBlock(const CFGBlock &Block) {
  std::vector<BlockId> Result;
  std::set<BlockId> Seen;
  auto Add = [&](BlockId Id) {
    if (Id != InvalidBlockId && Seen.insert(Id).second) {
      Result.push_back(Id);
    }
  };
  for (BlockId Succ : Block.Successors) {
    Add(Succ);
  }
  for (const SwitchCase &Case : Block.Cases) {
    Add(Case.Target);
  }
  return Result;
}

int regionDepth(RegionId Id, const std::map<RegionId, RegionId> &Parent) {
  int Depth = 0;
  RegionId Current = Id;
  std::set<RegionId> Seen;
  while (true) {
    auto It = Parent.find(Current);
    if (It == Parent.end() || It->second == Current) {
      break;
    }
    if (!Seen.insert(Current).second) {
      break;
    }
    Current = It->second;
    ++Depth;
  }
  return Depth;
}

std::map<RegionId, RegionId> buildParentMap(const RegionTree &Regions,
                                            RegionId RootId) {
  std::map<RegionId, RegionId> Parent;
  for (const Region &R : Regions.regions()) {
    for (RegionId Child : R.Children) {
      Parent[Child] = R.Id;
    }
  }
  // Fall back to block-set containment when explicit parent links are absent.
  for (const Region &Child : Regions.regions()) {
    if (Child.Id == RootId || Parent.count(Child.Id) != 0) {
      continue;
    }
    const Region *Best = nullptr;
    for (const Region &Candidate : Regions.regions()) {
      if (Candidate.Id == Child.Id ||
          Candidate.Blocks.size() <= Child.Blocks.size()) {
        continue;
      }
      bool ContainsAll = true;
      for (BlockId Block : Child.Blocks) {
        if (!vectorContains(Candidate.Blocks, Block)) {
          ContainsAll = false;
          break;
        }
      }
      if (!ContainsAll) {
        continue;
      }
      if (Best == nullptr || Candidate.Blocks.size() < Best->Blocks.size()) {
        Best = &Candidate;
      }
    }
    if (Best != nullptr) {
      Parent[Child.Id] = Best->Id;
    }
  }
  return Parent;
}

RegionId findInnermostRegion(const RegionTree &Regions, BlockId Target,
                             const std::map<RegionId, RegionId> &Parent,
                             RegionId RootId) {
  const Region *Best = nullptr;
  std::size_t BestSize = std::numeric_limits<std::size_t>::max();
  int BestDepth = -1;
  for (const Region &R : Regions.regions()) {
    if (!vectorContains(R.Blocks, Target)) {
      continue;
    }
    const std::size_t Size = R.Blocks.size();
    const int Depth = regionDepth(R.Id, Parent);
    if (Best == nullptr || Size < BestSize ||
        (Size == BestSize && Depth > BestDepth) ||
        (Size == BestSize && Depth == BestDepth && R.Id < Best->Id)) {
      Best = &R;
      BestSize = Size;
      BestDepth = Depth;
    }
  }
  if (Best != nullptr) {
    return Best->Id;
  }
  return RootId;
}

std::string defaultBlockSummary(const RegionViewNode &Node) {
  if (Node.Folded) {
    return Node.Summary;
  }
  if (Node.Statements.empty()) {
    return "empty";
  }
  std::string Summary;
  for (std::size_t I = 0; I < Node.Statements.size(); ++I) {
    if (I != 0) {
      Summary += ", ";
    }
    if (Node.Statements[I].isValid()) {
      Summary += "stmt#" + std::to_string(Node.Statements[I].Id);
    } else {
      Summary += "stmt#invalid";
    }
  }
  return Summary;
}

struct FoldedInfo {
  RegionId Region = InvalidRegionId;
  BlockId Entry = InvalidBlockId;
  std::optional<BlockId> ExitTarget;
};

// A child region is foldable when it has a single external entry, at most one
// external exit, and contains neither direct function returns nor unreachable
// blocks. Folding a region with early termination into a single action would
// lose that termination semantics. The optional IsCleanRegion callback can
// veto additional regions.
bool analyzeFoldableRegion(const StructuredCFG &Cfg, const Region &R,
                           const RegionViewCallbacks &Callbacks,
                           FoldedInfo &Info) {
  if (R.Blocks.empty()) {
    return false;
  }
  std::set<BlockId> RegionBlocks(R.Blocks.begin(), R.Blocks.end());
  for (BlockId Id : R.Blocks) {
    if (Cfg.getBlock(Id) == nullptr) {
      return false;
    }
  }

  std::set<BlockId> EntryTargets;
  for (const CFGBlock &Block : Cfg.blocks()) {
    if (RegionBlocks.count(Block.Id) != 0) {
      continue;
    }
    for (BlockId Succ : successorsOfBlock(Block)) {
      if (RegionBlocks.count(Succ) != 0) {
        EntryTargets.insert(Succ);
      }
    }
  }
  if (EntryTargets.size() != 1) {
    return false;
  }
  const BlockId Entry = *EntryTargets.begin();
  if (R.Head != InvalidBlockId && R.Head != Entry) {
    return false;
  }

  std::set<BlockId> ExternalSuccessors;
  for (BlockId Id : R.Blocks) {
    const CFGBlock *Block = Cfg.getBlock(Id);
    if (Block == nullptr) {
      return false;
    }
    if (Block->Terminator == TerminatorKind::Return ||
        Block->Terminator == TerminatorKind::Unreachable) {
      return false;
    }
    for (BlockId Succ : successorsOfBlock(*Block)) {
      if (RegionBlocks.count(Succ) == 0) {
        ExternalSuccessors.insert(Succ);
      }
    }
  }
  if (ExternalSuccessors.size() != 1) {
    return false;
  }
  const BlockId Follow = *ExternalSuccessors.begin();
  if (R.Follow != InvalidBlockId && R.Follow != Follow) {
    return false;
  }
  Info.ExitTarget = Follow;

  if (Callbacks.IsCleanRegion &&
      !Callbacks.IsCleanRegion(R.Id, R, Cfg)) {
    return false;
  }
  Info.Region = R.Id;
  Info.Entry = Entry;
  return true;
}

// ---------------------------------------------------------------------------
// View extraction
// ---------------------------------------------------------------------------

RegionView extractRegionViewImpl(const StructuredCFG &Cfg,
                                 const RegionTree &Regions,
                                 std::optional<BlockId> TargetBlock,
                                 RegionId ExplicitRegion,
                                 unsigned ExpandLevel,
                                 bool FoldCleanSubregions,
                                 const RegionViewCallbacks &Callbacks) {
  RegionId RootId = Regions.root();
  if (findRegionById(Regions, RootId) == nullptr &&
      !Regions.regions().empty()) {
    RootId = Regions.regions().front().Id;
  }
  const std::map<RegionId, RegionId> Parent =
      buildParentMap(Regions, RootId);

  RegionId Selected = InvalidRegionId;
  if (ExplicitRegion != InvalidRegionId) {
    Selected = ExplicitRegion;
  } else if (TargetBlock.has_value()) {
    Selected = findInnermostRegion(Regions, *TargetBlock, Parent, RootId);
  }
  if (findRegionById(Regions, Selected) == nullptr) {
    Selected = RootId;
  }
  for (unsigned Level = 0; Level < ExpandLevel && Selected != InvalidRegionId;
       ++Level) {
    auto It = Parent.find(Selected);
    if (It == Parent.end() || It->second == Selected) {
      break;
    }
    Selected = It->second;
    if (Selected == RootId) {
      break;
    }
  }

  const Region *SelectedRegion = findRegionById(Regions, Selected);
  Region FallbackRegion;
  if (SelectedRegion == nullptr) {
    FallbackRegion.Id = Selected;
    FallbackRegion.Kind = RegionKind::Root;
    if (!Cfg.blocks().empty()) {
      FallbackRegion.Head = Cfg.blocks().front().Id;
    }
    for (const CFGBlock &Block : Cfg.blocks()) {
      FallbackRegion.Blocks.push_back(Block.Id);
    }
    SelectedRegion = &FallbackRegion;
  }

  std::set<BlockId> SelectedBlockSet;
  for (BlockId Id : SelectedRegion->Blocks) {
    if (Cfg.getBlock(Id) != nullptr) {
      SelectedBlockSet.insert(Id);
    }
  }
  if (SelectedBlockSet.empty() && SelectedRegion->Kind == RegionKind::Root) {
    for (const CFGBlock &Block : Cfg.blocks()) {
      SelectedBlockSet.insert(Block.Id);
    }
  }
  std::vector<BlockId> SelectedBlocksOrdered;
  for (const CFGBlock &Block : Cfg.blocks()) {
    if (SelectedBlockSet.count(Block.Id) != 0) {
      SelectedBlocksOrdered.push_back(Block.Id);
    }
  }

  BlockId OriginalEntry = InvalidBlockId;
  if (SelectedRegion->Head != InvalidBlockId &&
      SelectedBlockSet.count(SelectedRegion->Head) != 0) {
    OriginalEntry = SelectedRegion->Head;
  }
  if (OriginalEntry == InvalidBlockId) {
    std::set<BlockId> HasInternalPredecessor;
    for (BlockId Id : SelectedBlocksOrdered) {
      const CFGBlock *Block = Cfg.getBlock(Id);
      if (Block == nullptr) {
        continue;
      }
      for (BlockId Succ : successorsOfBlock(*Block)) {
        if (SelectedBlockSet.count(Succ) != 0) {
          HasInternalPredecessor.insert(Succ);
        }
      }
    }
    for (BlockId Id : SelectedBlocksOrdered) {
      if (HasInternalPredecessor.count(Id) == 0) {
        OriginalEntry = Id;
        break;
      }
    }
  }
  if (OriginalEntry == InvalidBlockId && !SelectedBlocksOrdered.empty()) {
    OriginalEntry = SelectedBlocksOrdered.front();
  }

  std::optional<BlockId> Exit;
  if (SelectedRegion->Kind != RegionKind::Root) {
    if (SelectedRegion->Follow != InvalidBlockId &&
        SelectedBlockSet.count(SelectedRegion->Follow) == 0) {
      Exit = SelectedRegion->Follow;
    } else {
      std::set<BlockId> ExternalSuccessors;
      for (BlockId Id : SelectedBlocksOrdered) {
        const CFGBlock *Block = Cfg.getBlock(Id);
        if (Block == nullptr) {
          continue;
        }
        for (BlockId Succ : successorsOfBlock(*Block)) {
          if (SelectedBlockSet.count(Succ) == 0) {
            ExternalSuccessors.insert(Succ);
          }
        }
      }
      if (ExternalSuccessors.size() == 1) {
        Exit = *ExternalSuccessors.begin();
      }
    }
  }

  // Allocate synthetic node ids for folded subregions from the high end of the
  // BlockId space so they never collide with real blocks, exits, or region
  // metadata ids.
  std::set<BlockId> UsedIds;
  for (const CFGBlock &Block : Cfg.blocks()) {
    UsedIds.insert(Block.Id);
  }
  for (const Region &R : Regions.regions()) {
    if (R.Head != InvalidBlockId) {
      UsedIds.insert(R.Head);
    }
    if (R.Latch != InvalidBlockId) {
      UsedIds.insert(R.Latch);
    }
    if (R.Follow != InvalidBlockId) {
      UsedIds.insert(R.Follow);
    }
    for (BlockId Id : R.Blocks) {
      UsedIds.insert(Id);
    }
  }
  BlockId NextSynthetic = InvalidBlockId - 1;
  auto allocateSynthetic = [&]() -> BlockId {
    while (NextSynthetic != InvalidBlockId &&
           UsedIds.count(NextSynthetic) != 0) {
      if (NextSynthetic == 0) {
        NextSynthetic = InvalidBlockId;
        break;
      }
      --NextSynthetic;
    }
    if (NextSynthetic == InvalidBlockId) {
      return InvalidBlockId;
    }
    BlockId Allocated = NextSynthetic;
    UsedIds.insert(Allocated);
    if (NextSynthetic == 0) {
      NextSynthetic = InvalidBlockId;
    } else {
      --NextSynthetic;
    }
    return Allocated;
  };

  std::map<RegionId, FoldedInfo> FoldedInfos;
  std::map<RegionId, BlockId> FoldedNodeIds;
  std::map<BlockId, RegionId> BlockToFoldedRegion;
  if (FoldCleanSubregions) {
    std::vector<RegionId> Candidates;
    for (const Region &R : Regions.regions()) {
      if (R.Id == Selected) {
        continue;
      }
      RegionId Current = R.Id;
      std::set<RegionId> Seen;
      bool IsDescendant = false;
      while (Parent.find(Current) != Parent.end() &&
             Seen.insert(Current).second) {
        Current = Parent.at(Current);
        if (Current == Selected) {
          IsDescendant = true;
          break;
        }
      }
      if (IsDescendant) {
        Candidates.push_back(R.Id);
      }
    }
    std::sort(Candidates.begin(), Candidates.end(),
              [&](RegionId Lhs, RegionId Rhs) {
                const Region *L = findRegionById(Regions, Lhs);
                const Region *R = findRegionById(Regions, Rhs);
                const std::size_t LSize =
                    L != nullptr ? L->Blocks.size() : 0;
                const std::size_t RSize =
                    R != nullptr ? R->Blocks.size() : 0;
                if (LSize != RSize) {
                  return LSize > RSize;
                }
                const int LDepth = regionDepth(Lhs, Parent);
                const int RDepth = regionDepth(Rhs, Parent);
                if (LDepth != RDepth) {
                  return LDepth < RDepth;
                }
                return Lhs < Rhs;
              });

    std::set<BlockId> FoldedBlocks;
    for (RegionId CandidateId : Candidates) {
      const Region *Candidate = findRegionById(Regions, CandidateId);
      if (Candidate == nullptr || Candidate->Blocks.empty()) {
        continue;
      }
      bool IsSubset = true;
      for (BlockId Id : Candidate->Blocks) {
        if (SelectedBlockSet.count(Id) == 0) {
          IsSubset = false;
          break;
        }
      }
      if (!IsSubset) {
        continue;
      }
      bool AlreadyFolded = false;
      for (BlockId Id : Candidate->Blocks) {
        if (FoldedBlocks.count(Id) != 0) {
          AlreadyFolded = true;
          break;
        }
      }
      if (AlreadyFolded) {
        continue;
      }
      if (TargetBlock.has_value() &&
          vectorContains(Candidate->Blocks, *TargetBlock)) {
        continue;
      }
      FoldedInfo Info;
      if (!analyzeFoldableRegion(Cfg, *Candidate, Callbacks, Info)) {
        continue;
      }
      const BlockId NodeId = allocateSynthetic();
      if (NodeId == InvalidBlockId) {
        continue;
      }
      FoldedNodeIds[CandidateId] = NodeId;
      FoldedInfos[CandidateId] = Info;
      for (BlockId Id : Candidate->Blocks) {
        FoldedBlocks.insert(Id);
        BlockToFoldedRegion[Id] = CandidateId;
      }
    }
  }

  std::map<BlockId, BlockId> BlockToViewNode;
  for (BlockId Id : SelectedBlocksOrdered) {
    auto It = BlockToFoldedRegion.find(Id);
    if (It != BlockToFoldedRegion.end()) {
      BlockToViewNode[Id] = FoldedNodeIds[It->second];
    } else {
      BlockToViewNode[Id] = Id;
    }
  }
  auto mapTarget = [&](BlockId Target) -> BlockId {
    auto It = BlockToViewNode.find(Target);
    if (It != BlockToViewNode.end()) {
      return It->second;
    }
    return Target;
  };

  RegionView View;
  View.Region = SelectedRegion->Id;
  View.Kind = SelectedRegion->Kind;
  View.Exit = Exit;
  View.RegionBlocks = SelectedBlocksOrdered;
  View.EntrySourceBlock = OriginalEntry;
  auto EntryIt = BlockToViewNode.find(OriginalEntry);
  View.Entry = EntryIt != BlockToViewNode.end() ? EntryIt->second
                                                : OriginalEntry;

  std::set<RegionId> EmittedFolded;
  for (BlockId BlockIdValue : SelectedBlocksOrdered) {
    auto FoldedIt = BlockToFoldedRegion.find(BlockIdValue);
    if (FoldedIt != BlockToFoldedRegion.end()) {
      const RegionId FoldedId = FoldedIt->second;
      if (!EmittedFolded.insert(FoldedId).second) {
        continue;
      }
      const FoldedInfo &Info = FoldedInfos[FoldedId];
      const Region *FoldedRegionPtr = findRegionById(Regions, FoldedId);
      RegionViewNode Node;
      Node.Id = FoldedNodeIds[FoldedId];
      Node.Folded = true;
      Node.FoldedRegion = FoldedId;
      Node.SourceBlock = InvalidBlockId;
      Node.Label = regionRef(FoldedId);
      Node.HasStatements = true;
      Node.Statements.push_back(PayloadRef{0});
      Node.Terminator = TerminatorKind::Fallthrough;
      if (Info.ExitTarget.has_value()) {
        Node.Successors.push_back(mapTarget(*Info.ExitTarget));
      }
      std::string Summary = "folded region " + Node.Label;
      if (FoldedRegionPtr != nullptr) {
        Summary += " (" + std::to_string(FoldedRegionPtr->Blocks.size()) +
                   " blocks)";
      }
      Node.Summary = std::move(Summary);
      View.FoldedRegions.push_back(FoldedId);
      View.Blocks.push_back(Node.Id);
      View.Nodes.push_back(std::move(Node));
      continue;
    }

    const CFGBlock *BlockPtr = Cfg.getBlock(BlockIdValue);
    if (BlockPtr == nullptr) {
      continue;
    }
    const CFGBlock &Block = *BlockPtr;
    const CFGBlock *BodyPtr = Cfg.getBodyBlock(BlockIdValue);
    if (BodyPtr == nullptr) {
      BodyPtr = BlockPtr;
    }
    const CFGBlock &Body = *BodyPtr;

    RegionViewNode Node;
    Node.Id = BlockIdValue;
    Node.Folded = false;
    Node.SourceBlock = BlockIdValue;
    Node.Label = blockRef(BlockIdValue);
    Node.Statements = Body.Statements;
    Node.HasStatements = !Node.Statements.empty();
    Node.Terminator = Block.Terminator;
    Node.Condition = Body.Condition;
    if (Callbacks.RenderBlockSummary) {
      Node.Summary = Callbacks.RenderBlockSummary(BlockIdValue, Cfg);
    } else {
      Node.Summary = defaultBlockSummary(Node);
    }
    for (BlockId Succ : Block.Successors) {
      Node.Successors.push_back(mapTarget(Succ));
    }
    if (Block.Terminator == TerminatorKind::Switch) {
      const bool CasesMatch = Body.Cases.size() == Block.Cases.size();
      for (std::size_t I = 0; I < Block.Cases.size(); ++I) {
        RegionViewSwitchCase Case;
        Case.Target = mapTarget(Block.Cases[I].Target);
        if (CasesMatch) {
          Case.Payload = Body.Cases[I].Value;
          Case.CaseValue = Body.Cases[I].CaseValue;
        }
        if (!Case.CaseValue.has_value()) {
          Case.CaseValue = Block.Cases[I].CaseValue;
        }
        Node.Cases.push_back(Case);
      }
    }
    View.Blocks.push_back(Node.Id);
    View.Nodes.push_back(std::move(Node));
  }

  auto renderConditionText = [&](PayloadRef Payload,
                                 BlockId SourceBlock) -> std::string {
    if (Callbacks.RenderCondition) {
      return Callbacks.RenderCondition(Payload, Cfg);
    }
    if (Payload.isValid()) {
      return "payload#" + std::to_string(Payload.Id);
    }
    return "block#" + std::to_string(SourceBlock);
  };

  // Assign stable c<0..k> condition ids (shared payloads share one id).
  std::map<PayloadId, cfgkat::CondId> PayloadToCond;
  cfgkat::CondId NextCond = 0;
  for (RegionViewNode &Node : View.Nodes) {
    if (Node.Terminator != TerminatorKind::Branch) {
      continue;
    }
    cfgkat::CondId Id = skeleton::InvalidCondId;
    bool IsNew = false;
    if (Node.Condition.isValid()) {
      auto It = PayloadToCond.find(Node.Condition.Id);
      if (It != PayloadToCond.end()) {
        Id = It->second;
      } else {
        Id = NextCond++;
        PayloadToCond.emplace(Node.Condition.Id, Id);
        IsNew = true;
      }
    } else {
      Id = NextCond++;
      IsNew = true;
    }
    Node.Cond = Id;
    if (IsNew) {
      RegionViewCondition Info;
      Info.Id = Id;
      Info.Payload = Node.Condition;
      Info.SourceBlock = Node.SourceBlock;
      Info.Text = renderConditionText(Node.Condition, Node.SourceBlock);
      View.Conditions.push_back(Info);
      View.CondPayloads[Id] = Node.Condition;
      View.CondSourceBlocks[Id] = Node.SourceBlock;
    }
    for (const RegionViewCondition &Info : View.Conditions) {
      if (Info.Id == Id) {
        Node.ConditionText = Info.Text;
        break;
      }
    }
  }

  // Assign stable s<0..m> switch ids and stable case keys. Real source case
  // constants (SwitchCase::CaseValue) are preferred so renderer payload id
  // offsets never leak into CF-GKAT keys. Without a constant, keep the old
  // payload-id fallback and finally the case ordinal.
  std::map<PayloadId, cfgkat::SwitchId> PayloadToSwitch;
  cfgkat::SwitchId NextSwitch = 0;
  for (RegionViewNode &Node : View.Nodes) {
    if (Node.Terminator != TerminatorKind::Switch) {
      continue;
    }
    cfgkat::SwitchId Id = skeleton::InvalidSwitchId;
    bool IsNew = false;
    if (Node.Condition.isValid()) {
      auto It = PayloadToSwitch.find(Node.Condition.Id);
      if (It != PayloadToSwitch.end()) {
        Id = It->second;
      } else {
        Id = NextSwitch++;
        PayloadToSwitch.emplace(Node.Condition.Id, Id);
        IsNew = true;
      }
    } else {
      Id = NextSwitch++;
      IsNew = true;
    }
    Node.Switch = Id;
    if (IsNew) {
      RegionViewSwitch Info;
      Info.Id = Id;
      Info.Payload = Node.Condition;
      Info.SourceBlock = Node.SourceBlock;
      Info.Text = renderConditionText(Node.Condition, Node.SourceBlock);
      View.Switches.push_back(Info);
      View.SwitchPayloads[Id] = Node.Condition;
      View.SwitchSourceBlocks[Id] = Node.SourceBlock;
    }
    RegionViewSwitch *SwitchInfo = nullptr;
    for (RegionViewSwitch &Info : View.Switches) {
      if (Info.Id == Id) {
        SwitchInfo = &Info;
        break;
      }
    }
    if (SwitchInfo == nullptr) {
      continue;
    }
    Node.ConditionText = SwitchInfo->Text;
    std::set<cfgkat::CaseKey> UsedKeys;
    for (std::size_t I = 0; I < Node.Cases.size(); ++I) {
      RegionViewSwitchCase &Case = Node.Cases[I];
      cfgkat::CaseKey Key = static_cast<cfgkat::CaseKey>(I);
      if (Case.CaseValue.has_value()) {
        Key = *Case.CaseValue;
      } else if (Case.Payload.isValid()) {
        const std::uint64_t Raw =
            static_cast<std::uint64_t>(Case.Payload.Id);
        if (Raw <= static_cast<std::uint64_t>(
                       std::numeric_limits<cfgkat::CaseKey>::max())) {
          Key = static_cast<cfgkat::CaseKey>(Raw);
        }
      }
      if (UsedKeys.count(Key) != 0) {
        Key = 0;
        while (UsedKeys.count(Key) != 0 &&
               Key != std::numeric_limits<cfgkat::CaseKey>::max()) {
          ++Key;
        }
      }
      UsedKeys.insert(Key);
      Case.Key = Key;
      SwitchInfo->CasePayloads[Key] = Case.Payload;
      View.SwitchCasePayloads[Id][Key] = Case.Payload;
      bool AlreadyPresent = false;
      for (const RegionViewSwitchCase &Existing : SwitchInfo->Cases) {
        if (Existing.Key == Key && Existing.Target == Case.Target) {
          AlreadyPresent = true;
          break;
        }
      }
      if (!AlreadyPresent) {
        SwitchInfo->Cases.push_back(Case);
      }
    }
  }

  for (const RegionViewNode &Node : View.Nodes) {
    if (Node.Folded) {
      View.AllowedRegions.insert(Node.FoldedRegion);
    } else {
      View.AllowedBlocks.insert(Node.Id);
    }
  }
  for (const RegionViewCondition &Condition : View.Conditions) {
    View.AllowedConds.insert(Condition.Id);
  }
  for (const RegionViewSwitch &Switch : View.Switches) {
    View.AllowedSwitches.insert(Switch.Id);
  }

  for (const RegionViewNode &Node : View.Nodes) {
    if (Node.Folded) {
      if (Node.Terminator == TerminatorKind::Fallthrough &&
          !Node.Successors.empty()) {
        RegionViewEdge Edge;
        Edge.From = Node.Id;
        Edge.To = Node.Successors[0];
        Edge.Kind = RegionViewEdgeKind::Fallthrough;
        View.Edges.push_back(std::move(Edge));
      }
      continue;
    }
    switch (Node.Terminator) {
    case TerminatorKind::Fallthrough:
      if (!Node.Successors.empty()) {
        RegionViewEdge Edge;
        Edge.From = Node.Id;
        Edge.To = Node.Successors[0];
        Edge.Kind = RegionViewEdgeKind::Fallthrough;
        View.Edges.push_back(std::move(Edge));
      }
      break;
    case TerminatorKind::Branch:
      if (!Node.Successors.empty()) {
        RegionViewEdge Edge;
        Edge.From = Node.Id;
        Edge.To = Node.Successors[0];
        Edge.Kind = RegionViewEdgeKind::TrueBranch;
        Edge.Condition = Node.Cond;
        Edge.Label = "c" + std::to_string(Node.Cond);
        View.Edges.push_back(std::move(Edge));
      }
      if (Node.Successors.size() > 1) {
        RegionViewEdge Edge;
        Edge.From = Node.Id;
        Edge.To = Node.Successors[1];
        Edge.Kind = RegionViewEdgeKind::FalseBranch;
        Edge.Condition = Node.Cond;
        Edge.Label = "!c" + std::to_string(Node.Cond);
        View.Edges.push_back(std::move(Edge));
      }
      break;
    case TerminatorKind::Switch:
      if (!Node.Successors.empty()) {
        RegionViewEdge Edge;
        Edge.From = Node.Id;
        Edge.To = Node.Successors[0];
        Edge.Kind = RegionViewEdgeKind::SwitchDefault;
        Edge.Switch = Node.Switch;
        Edge.Label = "default";
        View.Edges.push_back(std::move(Edge));
      }
      for (const RegionViewSwitchCase &Case : Node.Cases) {
        RegionViewEdge Edge;
        Edge.From = Node.Id;
        Edge.To = Case.Target;
        Edge.Kind = RegionViewEdgeKind::SwitchCase;
        Edge.Switch = Node.Switch;
        Edge.Case = Case.Key;
        Edge.Label = "case " + std::to_string(Case.Key);
        View.Edges.push_back(std::move(Edge));
      }
      break;
    case TerminatorKind::Return:
    case TerminatorKind::Unreachable:
      break;
    }
  }

  return View;
}

// ---------------------------------------------------------------------------
// Source CFExpr construction
// ---------------------------------------------------------------------------

cfgkat::CFExpr buildSourceExpr(const StructuredCFG &Cfg, const RegionView &View,
                               std::string &Error) {
  Error.clear();
  StructuredCFG Temp;
  std::map<BlockId, cfgkat::ActionId> BlockActions;
  for (const RegionViewNode &Node : View.Nodes) {
    if (!Node.Folded) {
      if (Cfg.getBlock(Node.SourceBlock) == nullptr) {
        Error = "view block " + blockRef(Node.SourceBlock) +
                " is missing from StructuredCFG";
        return cfgkat::CFExpr::Empty();
      }
    }
    CFGBlock Block;
    Block.Id = Node.Id;
    Block.Origin = Node.Folded ? CFGBlockOrigin::Synthetic
                               : CFGBlockOrigin::Original;
    Block.BodyBlock = Node.Id;
    if (Node.HasStatements) {
      Block.Statements.push_back(PayloadRef{0});
    }
    Block.Terminator = Node.Terminator;
    Block.Successors = Node.Successors;
    if (Node.Terminator == TerminatorKind::Branch) {
      Block.Condition = PayloadRef{static_cast<PayloadId>(Node.Cond)};
    } else if (Node.Terminator == TerminatorKind::Switch) {
      Block.Condition = PayloadRef{static_cast<PayloadId>(Node.Switch)};
      for (const RegionViewSwitchCase &Case : Node.Cases) {
        Block.Cases.push_back(SwitchCase{
            PayloadRef{static_cast<PayloadId>(Case.Key)}, Case.Target,
            Case.Key});
      }
    }
    Temp.addBlock(std::move(Block));
    BlockActions[Node.Id] = Node.Folded
                                ? foldedRegionActionId(Node.FoldedRegion)
                                : static_cast<cfgkat::ActionId>(Node.Id);
  }

  std::set<BlockId> RegionBlocks;
  for (const RegionViewNode &Node : View.Nodes) {
    RegionBlocks.insert(Node.Id);
  }
  std::string BuildError;
  cfgkat::CFExpr Expr = cfgkat::buildFromStructuredCFG(
      Temp, View.Entry, View.Exit, RegionBlocks, BlockActions, &BuildError);
  if (!BuildError.empty()) {
    Error = BuildError;
    return cfgkat::CFExpr::Empty();
  }
  return Expr;
}

// ---------------------------------------------------------------------------
// Skeleton -> CFExpr translation
// ---------------------------------------------------------------------------

class SkeletonTranslator {
public:
  SkeletonTranslator(const RegionView &View,
                     std::map<cfgkat::VarId, std::string> &IndicatorNames)
      : View(View), IndicatorNames(IndicatorNames) {}

  bool translate(const skeleton::SkeletonProgram &Program,
                 cfgkat::CFExpr &Out) {
    collectLabels(Program.Statements);
    TranslateContext Context;
    bool Terminated = false;
    Out = translateList(Program.Statements, Context, Terminated);
    return Error.empty();
  }

  const std::string &error() const { return Error; }

private:
  enum class BreakTarget {
    None,
    Loop,
    Switch,
  };

  struct TranslateContext {
    bool InLoop = false;
    BreakTarget Break = BreakTarget::None;
    cfgkat::LabelId SwitchBreakLabel = 0;
  };

  void setError(const std::string &Message) {
    if (Error.empty()) {
      Error = Message;
    }
  }

  bool convertIndicatorValue(std::int64_t Value, int &Out,
                             const char *Context) {
    if (Value < std::numeric_limits<int>::min() ||
        Value > std::numeric_limits<int>::max()) {
      setError(std::string(Context) + " value " + std::to_string(Value) +
               " is out of range for int");
      return false;
    }
    Out = static_cast<int>(Value);
    return true;
  }

  void collectLabels(const skeleton::Statement &Stmt) {
    switch (Stmt.Kind) {
    case skeleton::StatementKind::Label:
      if (LabelIds.find(Stmt.Name) == LabelIds.end()) {
        LabelIds[Stmt.Name] = NextLabelId++;
      }
      if (Stmt.Body) {
        collectLabels(*Stmt.Body);
      }
      break;
    case skeleton::StatementKind::Block:
      collectLabels(Stmt.Statements);
      break;
    case skeleton::StatementKind::If:
      if (Stmt.Body) {
        collectLabels(*Stmt.Body);
      }
      if (Stmt.Else) {
        collectLabels(*Stmt.Else);
      }
      break;
    case skeleton::StatementKind::While:
    case skeleton::StatementKind::DoWhile:
      if (Stmt.Body) {
        collectLabels(*Stmt.Body);
      }
      break;
    case skeleton::StatementKind::Switch:
      for (const skeleton::SwitchGroup &Group : Stmt.Groups) {
        collectLabels(Group.Body);
      }
      break;
    default:
      break;
    }
  }

  void collectLabels(const std::vector<skeleton::StatementPtr> &Stmts) {
    for (const skeleton::StatementPtr &Stmt : Stmts) {
      if (Stmt) {
        collectLabels(*Stmt);
      }
    }
  }

  cfgkat::VarId declareIndicator(const std::string &Name) {
    auto It = IndicatorIds.find(Name);
    if (It != IndicatorIds.end()) {
      return It->second;
    }
    const cfgkat::VarId Id =
        static_cast<cfgkat::VarId>(IndicatorIds.size());
    IndicatorIds.emplace(Name, Id);
    IndicatorNames[Id] = Name;
    return Id;
  }

  cfgkat::BoolExpr translateCondition(
      const skeleton::ConditionPtr &Condition) {
    if (!Condition) {
      return cfgkat::BoolExpr::True();
    }
    switch (Condition->Kind) {
    case skeleton::ConditionKind::Constant:
      return Condition->ConstantValue ? cfgkat::BoolExpr::True()
                                      : cfgkat::BoolExpr::False();
    case skeleton::ConditionKind::CondRef:
      if (View.AllowedConds.count(Condition->Cond) == 0) {
        setError("condition c" + std::to_string(Condition->Cond) +
                 " is not allowed in this view");
      }
      return cfgkat::BoolExpr::Cond(Condition->Cond);
    case skeleton::ConditionKind::IndicatorCompare: {
      auto It = IndicatorIds.find(Condition->Indicator);
      if (It == IndicatorIds.end()) {
        setError("use of undeclared indicator variable '" +
                 Condition->Indicator + "'");
        return cfgkat::BoolExpr::False();
      }
      int Value = 0;
      if (!convertIndicatorValue(Condition->Value, Value,
                                 "indicator comparison")) {
        return cfgkat::BoolExpr::False();
      }
      const cfgkat::BoolExpr Eq =
          cfgkat::BoolExpr::IndicatorEq(It->second, Value);
      return Condition->Compare == skeleton::CompareKind::Equal
                 ? Eq
                 : cfgkat::BoolExpr::Not(Eq);
    }
    case skeleton::ConditionKind::Not:
      return cfgkat::BoolExpr::Not(translateCondition(Condition->Left));
    case skeleton::ConditionKind::And:
      return cfgkat::BoolExpr::And(translateCondition(Condition->Left),
                                   translateCondition(Condition->Right));
    case skeleton::ConditionKind::Or:
      return cfgkat::BoolExpr::Or(translateCondition(Condition->Left),
                                  translateCondition(Condition->Right));
    }
    setError("unsupported condition kind");
    return cfgkat::BoolExpr::False();
  }

  cfgkat::CFExpr translateList(
      const std::vector<skeleton::StatementPtr> &Stmts,
      TranslateContext &Context, bool &Terminated) {
    std::vector<cfgkat::CFExpr> Children;
    Terminated = false;
    for (const skeleton::StatementPtr &Stmt : Stmts) {
      if (!Stmt) {
        continue;
      }
      bool StmtTerminated = false;
      Children.push_back(translateStatement(*Stmt, Context, StmtTerminated));
      Terminated = Terminated || StmtTerminated;
    }
    if (Children.empty()) {
      return cfgkat::CFExpr::Empty();
    }
    if (Children.size() == 1) {
      return std::move(Children.front());
    }
    return cfgkat::CFExpr::Seq(std::move(Children));
  }

  cfgkat::CFExpr translateSwitch(const skeleton::Statement &Stmt,
                                 TranslateContext &Context, bool &Terminated) {
    Terminated = false;
    if (View.AllowedSwitches.count(Stmt.Switch) == 0) {
      setError("switch s" + std::to_string(Stmt.Switch) +
               " is not allowed in this view");
    }
    const cfgkat::LabelId SwitchExitLabel = NextLabelId++;
    std::vector<std::pair<cfgkat::CaseKey, cfgkat::CFExpr>> Cases;
    cfgkat::CFExpr DefaultExpr = cfgkat::CFExpr::Empty();
    for (const skeleton::SwitchGroup &Group : Stmt.Groups) {
      TranslateContext GroupContext = Context;
      GroupContext.Break = BreakTarget::Switch;
      GroupContext.SwitchBreakLabel = SwitchExitLabel;
      bool GroupTerminated = false;
      cfgkat::CFExpr GroupExpr =
          translateList(Group.Body, GroupContext, GroupTerminated);
      for (const skeleton::SwitchLabel &Label : Group.Labels) {
        if (Label.isDefault()) {
          DefaultExpr = GroupExpr;
        } else {
          Cases.emplace_back(*Label.Value, GroupExpr);
        }
      }
    }
    return cfgkat::CFExpr::Seq(
        cfgkat::CFExpr::Switch(Stmt.Switch, Cases, DefaultExpr),
        cfgkat::CFExpr::Label(SwitchExitLabel));
  }

  cfgkat::CFExpr translateStatement(const skeleton::Statement &Stmt,
                                    TranslateContext &Context,
                                    bool &Terminated) {
    Terminated = false;
    switch (Stmt.Kind) {
    case skeleton::StatementKind::Block:
      return translateList(Stmt.Statements, Context, Terminated);
    case skeleton::StatementKind::BasicBlock: {
      const RegionViewNode *Node = View.findNode(Stmt.Block);
      if (Node == nullptr || Node->Folded) {
        setError("block " + blockRef(Stmt.Block) +
                 " is not a visible basic block in this view");
        return cfgkat::CFExpr::Empty();
      }
      if (Node->HasStatements) {
        return cfgkat::CFExpr::Action(
            static_cast<cfgkat::ActionId>(Stmt.Block));
      }
      return cfgkat::CFExpr::Empty();
    }
    case skeleton::StatementKind::Region: {
      const RegionViewNode *Node = View.findFoldedNode(Stmt.Region);
      if (Node == nullptr) {
        setError("region " + regionRef(Stmt.Region) +
                 " is not folded in this view");
        return cfgkat::CFExpr::Empty();
      }
      return cfgkat::CFExpr::Action(foldedRegionActionId(Stmt.Region));
    }
    case skeleton::StatementKind::IndicatorDeclaration: {
      const cfgkat::VarId Var = declareIndicator(Stmt.Name);
      int Value = 0;
      if (!convertIndicatorValue(Stmt.Value, Value,
                                 "indicator declaration")) {
        return cfgkat::CFExpr::Empty();
      }
      return cfgkat::CFExpr::SetIndicator(Var, Value);
    }
    case skeleton::StatementKind::IndicatorAssignment: {
      auto It = IndicatorIds.find(Stmt.Name);
      if (It == IndicatorIds.end()) {
        setError("assignment to undeclared indicator variable '" + Stmt.Name +
                 "'");
        return cfgkat::CFExpr::Empty();
      }
      int Value = 0;
      if (!convertIndicatorValue(Stmt.Value, Value,
                                 "indicator assignment")) {
        return cfgkat::CFExpr::Empty();
      }
      return cfgkat::CFExpr::SetIndicator(It->second, Value);
    }
    case skeleton::StatementKind::If: {
      const cfgkat::BoolExpr Condition = translateCondition(Stmt.Condition);
      bool ThenTerminated = false;
      cfgkat::CFExpr ThenExpr =
          Stmt.Body
              ? translateStatement(*Stmt.Body, Context, ThenTerminated)
              : cfgkat::CFExpr::Empty();
      bool ElseTerminated = false;
      cfgkat::CFExpr ElseExpr = cfgkat::CFExpr::Empty();
      if (Stmt.Else) {
        ElseExpr = translateStatement(*Stmt.Else, Context, ElseTerminated);
      }
      Terminated = Stmt.Else != nullptr && ThenTerminated && ElseTerminated;
      return cfgkat::CFExpr::If(Condition, ThenExpr, ElseExpr);
    }
    case skeleton::StatementKind::While: {
      const cfgkat::BoolExpr Condition = translateCondition(Stmt.Condition);
      TranslateContext BodyContext = Context;
      BodyContext.InLoop = true;
      BodyContext.Break = BreakTarget::Loop;
      bool BodyTerminated = false;
      cfgkat::CFExpr Body =
          Stmt.Body
              ? translateStatement(*Stmt.Body, BodyContext, BodyTerminated)
              : cfgkat::CFExpr::Empty();
      return cfgkat::CFExpr::While(Condition, Body);
    }
    case skeleton::StatementKind::DoWhile: {
      const cfgkat::BoolExpr Condition = translateCondition(Stmt.Condition);
      TranslateContext BodyContext = Context;
      BodyContext.InLoop = true;
      BodyContext.Break = BreakTarget::Loop;
      bool BodyTerminated = false;
      cfgkat::CFExpr Body =
          Stmt.Body
              ? translateStatement(*Stmt.Body, BodyContext, BodyTerminated)
              : cfgkat::CFExpr::Empty();
      return cfgkat::CFExpr::DoWhile(Body, Condition);
    }
    case skeleton::StatementKind::Switch:
      return translateSwitch(Stmt, Context, Terminated);
    case skeleton::StatementKind::Break:
      if (Context.Break == BreakTarget::Loop) {
        Terminated = true;
        return cfgkat::CFExpr::Break();
      }
      if (Context.Break == BreakTarget::Switch) {
        Terminated = true;
        return cfgkat::CFExpr::Goto(Context.SwitchBreakLabel);
      }
      setError("break outside loop or switch");
      return cfgkat::CFExpr::Empty();
    case skeleton::StatementKind::Continue:
      if (!Context.InLoop) {
        setError("continue outside loop");
        return cfgkat::CFExpr::Empty();
      }
      Terminated = true;
      return cfgkat::CFExpr::Continue();
    case skeleton::StatementKind::Return:
      Terminated = true;
      return cfgkat::CFExpr::Return();
    case skeleton::StatementKind::Unreachable:
      Terminated = true;
      return cfgkat::CFExpr::Unreachable();
    case skeleton::StatementKind::Goto: {
      auto It = LabelIds.find(Stmt.Name);
      if (It == LabelIds.end()) {
        setError("goto to undefined label '" + Stmt.Name + "'");
        return cfgkat::CFExpr::Empty();
      }
      Terminated = true;
      return cfgkat::CFExpr::Goto(It->second);
    }
    case skeleton::StatementKind::Label: {
      auto It = LabelIds.find(Stmt.Name);
      if (It == LabelIds.end()) {
        setError("unknown label '" + Stmt.Name + "'");
        return cfgkat::CFExpr::Empty();
      }
      bool BodyTerminated = false;
      cfgkat::CFExpr Body =
          Stmt.Body
              ? translateStatement(*Stmt.Body, Context, BodyTerminated)
              : cfgkat::CFExpr::Empty();
      Terminated = BodyTerminated;
      return cfgkat::CFExpr::Seq(cfgkat::CFExpr::Label(It->second), Body);
    }
    }
    setError("unsupported statement kind");
    return cfgkat::CFExpr::Empty();
  }

  const RegionView &View;
  std::map<cfgkat::VarId, std::string> &IndicatorNames;
  std::map<std::string, cfgkat::LabelId> LabelIds;
  cfgkat::LabelId NextLabelId = 0;
  std::map<std::string, cfgkat::VarId> IndicatorIds;
  std::string Error;
};

// ---------------------------------------------------------------------------
// Metrics
// ---------------------------------------------------------------------------

void collectMetrics(const skeleton::Statement &Stmt, std::size_t Depth,
                    SkeletonMetrics &Metrics) {
  switch (Stmt.Kind) {
  case skeleton::StatementKind::BasicBlock:
    ++Metrics.BlockCopies;
    ++Metrics.BlockReferenceCounts[Stmt.Block];
    break;
  case skeleton::StatementKind::Region:
    ++Metrics.RegionReferenceCount;
    break;
  case skeleton::StatementKind::Goto:
    ++Metrics.GotoCount;
    break;
  case skeleton::StatementKind::Label:
    ++Metrics.LabelCount;
    if (Stmt.Body) {
      collectMetrics(*Stmt.Body, Depth, Metrics);
    }
    break;
  case skeleton::StatementKind::IndicatorDeclaration:
    ++Metrics.IndicatorCount;
    ++Metrics.IndicatorDeclarationCounts[Stmt.Name];
    break;
  case skeleton::StatementKind::If: {
    const std::size_t ChildDepth = Depth + 1;
    Metrics.MaxNestingDepth =
        std::max(Metrics.MaxNestingDepth, ChildDepth);
    if (Stmt.Body) {
      collectMetrics(*Stmt.Body, ChildDepth, Metrics);
    }
    if (Stmt.Else) {
      if (Stmt.Else->Kind == skeleton::StatementKind::If) {
        collectMetrics(*Stmt.Else, Depth, Metrics);
      } else {
        collectMetrics(*Stmt.Else, ChildDepth, Metrics);
      }
    }
    break;
  }
  case skeleton::StatementKind::While:
  case skeleton::StatementKind::DoWhile: {
    const std::size_t ChildDepth = Depth + 1;
    Metrics.MaxNestingDepth =
        std::max(Metrics.MaxNestingDepth, ChildDepth);
    if (Stmt.Body) {
      collectMetrics(*Stmt.Body, ChildDepth, Metrics);
    }
    break;
  }
  case skeleton::StatementKind::Switch: {
    const std::size_t ChildDepth = Depth + 1;
    Metrics.MaxNestingDepth =
        std::max(Metrics.MaxNestingDepth, ChildDepth);
    for (const skeleton::SwitchGroup &Group : Stmt.Groups) {
      for (const skeleton::StatementPtr &Child : Group.Body) {
        if (Child) {
          collectMetrics(*Child, ChildDepth, Metrics);
        }
      }
    }
    break;
  }
  case skeleton::StatementKind::Block:
    for (const skeleton::StatementPtr &Child : Stmt.Statements) {
      if (Child) {
        collectMetrics(*Child, Depth, Metrics);
      }
    }
    break;
  default:
    break;
  }
}

void collectDuplicateIndicatorDiagnostics(
    const skeleton::Statement &Stmt,
    std::map<std::string, skeleton::SourceLocation> &FirstDeclarations,
    std::vector<skeleton::SkeletonDiagnostic> &Diagnostics) {
  switch (Stmt.Kind) {
  case skeleton::StatementKind::IndicatorDeclaration:
    if (auto It = FirstDeclarations.find(Stmt.Name);
        It != FirstDeclarations.end()) {
      skeleton::SkeletonDiagnostic Diagnostic;
      Diagnostic.Loc = Stmt.Loc;
      Diagnostic.Message =
          "indicator variable '" + Stmt.Name +
          "' is declared more than once in this override (first declared at " +
          std::to_string(It->second.Line) + ":" +
          std::to_string(It->second.Column) + ")";
      Diagnostics.push_back(std::move(Diagnostic));
    } else {
      FirstDeclarations.emplace(Stmt.Name, Stmt.Loc);
    }
    break;
  case skeleton::StatementKind::Block:
    for (const skeleton::StatementPtr &Child : Stmt.Statements) {
      if (Child) {
        collectDuplicateIndicatorDiagnostics(*Child, FirstDeclarations,
                                             Diagnostics);
      }
    }
    break;
  case skeleton::StatementKind::If:
  case skeleton::StatementKind::While:
  case skeleton::StatementKind::DoWhile:
    if (Stmt.Body) {
      collectDuplicateIndicatorDiagnostics(*Stmt.Body, FirstDeclarations,
                                           Diagnostics);
    }
    if (Stmt.Else) {
      collectDuplicateIndicatorDiagnostics(*Stmt.Else, FirstDeclarations,
                                           Diagnostics);
    }
    break;
  case skeleton::StatementKind::Switch:
    for (const skeleton::SwitchGroup &Group : Stmt.Groups) {
      for (const skeleton::StatementPtr &Child : Group.Body) {
        if (Child) {
          collectDuplicateIndicatorDiagnostics(*Child, FirstDeclarations,
                                               Diagnostics);
        }
      }
    }
    break;
  case skeleton::StatementKind::Label:
    if (Stmt.Body) {
      collectDuplicateIndicatorDiagnostics(*Stmt.Body, FirstDeclarations,
                                           Diagnostics);
    }
    break;
  default:
    break;
  }
}

// ---------------------------------------------------------------------------
// Formatting helpers
// ---------------------------------------------------------------------------

std::string escapeMermaid(std::string Text) {
  std::string Out;
  for (char Ch : Text) {
    switch (Ch) {
    case '\r':
      break;
    case '\n':
      Out += "<br/>";
      break;
    case '"':
      Out.push_back('\'');
      break;
    case '|':
      Out.push_back('/');
      break;
    default:
      Out.push_back(Ch);
      break;
    }
  }
  return Out;
}

std::string escapeDot(std::string Text) {
  std::string Out;
  for (char Ch : Text) {
    switch (Ch) {
    case '\\':
      Out += "\\\\";
      break;
    case '"':
      Out += "\\\"";
      break;
    case '\n':
      Out += "\\n";
      break;
    case '\r':
      break;
    default:
      Out.push_back(Ch);
      break;
    }
  }
  return Out;
}

std::string markdownCell(std::string Text) {
  std::string Out;
  for (char Ch : Text) {
    switch (Ch) {
    case '|':
      Out += "\\|";
      break;
    case '\n':
      Out += "<br/>";
      break;
    case '\r':
      break;
    default:
      Out.push_back(Ch);
      break;
    }
  }
  return Out;
}

std::string payloadRefText(PayloadRef Payload) {
  if (!Payload.isValid()) {
    return "none";
  }
  return "payload#" + std::to_string(Payload.Id);
}

std::string terminatorName(TerminatorKind Kind) {
  switch (Kind) {
  case TerminatorKind::Fallthrough:
    return "Fallthrough";
  case TerminatorKind::Branch:
    return "Branch";
  case TerminatorKind::Switch:
    return "Switch";
  case TerminatorKind::Return:
    return "Return";
  case TerminatorKind::Unreachable:
    return "Unreachable";
  }
  return "Unknown";
}

std::string mermaidNodeId(const RegionView &View, BlockId Id) {
  if (View.Exit.has_value() && *View.Exit == Id) {
    return "Exit";
  }
  if (const RegionViewNode *Node = View.findNode(Id)) {
    if (Node->Folded) {
      return regionRef(Node->FoldedRegion);
    }
    return blockRef(Node->Id);
  }
  return "X_" + std::to_string(Id);
}

std::string displayNodeText(const RegionViewNode &Node,
                            bool UseHtmlBreaks) {
  const std::string Break = UseHtmlBreaks ? "<br/>" : "\n";
  std::string Text = Node.Label;
  if (!Node.Summary.empty()) {
    Text += Break + Node.Summary;
  }
  if (Node.Terminator == TerminatorKind::Branch &&
      Node.Cond != skeleton::InvalidCondId) {
    Text += Break + "if c" + std::to_string(Node.Cond);
  }
  if (Node.Terminator == TerminatorKind::Switch &&
      Node.Switch != skeleton::InvalidSwitchId) {
    Text += Break + "switch s" + std::to_string(Node.Switch);
  }
  if (Node.Terminator == TerminatorKind::Return) {
    Text += Break + "return";
  } else if (Node.Terminator == TerminatorKind::Unreachable) {
    Text += Break + "unreachable";
  }
  return Text;
}

// ---------------------------------------------------------------------------
// JSON helpers
// ---------------------------------------------------------------------------

bool parseBlockIdValue(const llvm::json::Value &Value, BlockId &Out,
                       std::string &Error, const std::string &Field) {
  const std::optional<int64_t> Integer = Value.getAsInteger();
  if (!Integer.has_value()) {
    Error = "'" + Field + "' must be an integer";
    return false;
  }
  if (*Integer < 0 ||
      static_cast<std::uint64_t>(*Integer) >=
          static_cast<std::uint64_t>(InvalidBlockId)) {
    Error = "'" + Field + "' is out of range";
    return false;
  }
  Out = static_cast<BlockId>(*Integer);
  return true;
}

} // namespace

// ---------------------------------------------------------------------------
// RegionView methods
// ---------------------------------------------------------------------------

const RegionViewNode *RegionView::findNode(BlockId Id) const {
  for (const RegionViewNode &Node : Nodes) {
    if (Node.Id == Id) {
      return &Node;
    }
  }
  return nullptr;
}

const RegionViewNode *RegionView::findFoldedNode(RegionId Id) const {
  for (const RegionViewNode &Node : Nodes) {
    if (Node.Folded && Node.FoldedRegion == Id) {
      return &Node;
    }
  }
  return nullptr;
}

bool RegionView::isFoldedRegion(RegionId Id) const {
  return findFoldedNode(Id) != nullptr;
}

// ---------------------------------------------------------------------------
// RegionView extraction
// ---------------------------------------------------------------------------

RegionView extractRegionView(const StructuredCFG &Cfg,
                             const RegionTree &Regions, BlockId TargetBlock,
                             unsigned ExpandLevel, bool FoldCleanSubregions,
                             RegionViewCallbacks Callbacks) {
  return extractRegionViewImpl(Cfg, Regions, TargetBlock, InvalidRegionId,
                               ExpandLevel, FoldCleanSubregions, Callbacks);
}

RegionView extractRegionViewForRegion(const StructuredCFG &Cfg,
                                      const RegionTree &Regions,
                                      RegionId TargetRegion,
                                      unsigned ExpandLevel,
                                      bool FoldCleanSubregions,
                                      RegionViewCallbacks Callbacks) {
  return extractRegionViewImpl(Cfg, Regions, std::nullopt, TargetRegion,
                               ExpandLevel, FoldCleanSubregions, Callbacks);
}

RegionView extractRegionViewById(const StructuredCFG &Cfg,
                                 const RegionTree &Regions,
                                 RegionId TargetRegion,
                                 unsigned ExpandLevel,
                                 bool FoldCleanSubregions,
                                 RegionViewCallbacks Callbacks) {
  return extractRegionViewForRegion(Cfg, Regions, TargetRegion, ExpandLevel,
                                    FoldCleanSubregions, Callbacks);
}

// ---------------------------------------------------------------------------
// Mermaid / DOT rendering
// ---------------------------------------------------------------------------

std::string formatRegionViewMermaid(const RegionView &View) {
  std::string Out;
  Out += "flowchart TD\n";

  std::set<BlockId> Defined;
  for (const RegionViewNode &Node : View.Nodes) {
    Defined.insert(Node.Id);
    const std::string NodeId = mermaidNodeId(View, Node.Id);
    const std::string Text = escapeMermaid(displayNodeText(Node, true));
    if (Node.Folded) {
      Out += "  " + NodeId + "([\"" + Text + "\"])\n";
    } else if (Node.Terminator == TerminatorKind::Branch) {
      Out += "  " + NodeId + "{\"" + Text + "\"}\n";
    } else if (Node.Terminator == TerminatorKind::Switch) {
      Out += "  " + NodeId + "{{\"" + Text + "\"}}\n";
    } else if (Node.Terminator == TerminatorKind::Return ||
               Node.Terminator == TerminatorKind::Unreachable) {
      Out += "  " + NodeId + "([\"" + Text + "\"])\n";
    } else {
      Out += "  " + NodeId + "[\"" + Text + "\"]\n";
    }
  }
  if (View.Exit.has_value()) {
    const BlockId ExitId = *View.Exit;
    Defined.insert(ExitId);
    Out += "  Exit([\"Exit " + blockRef(ExitId) + "\"])\n";
  }
  for (const RegionViewEdge &Edge : View.Edges) {
    if (Defined.count(Edge.To) == 0) {
      Defined.insert(Edge.To);
      Out += "  " + mermaidNodeId(View, Edge.To) + "[\"External " +
             blockRef(Edge.To) + "\"]\n";
    }
  }
  for (const RegionViewEdge &Edge : View.Edges) {
    const std::string From = mermaidNodeId(View, Edge.From);
    const std::string To = mermaidNodeId(View, Edge.To);
    if (Edge.Label.empty()) {
      Out += "  " + From + " --> " + To + "\n";
    } else {
      Out += "  " + From + " -->|\"" + escapeMermaid(Edge.Label) + "\"| " +
             To + "\n";
    }
  }

  Out += "\n### Region\n";
  Out += "- Region: " + regionRef(View.Region) + " (" +
         (View.Kind == RegionKind::Root ? "root" : "natural loop") + ")\n";
  Out += "- Entry: " +
         (View.EntrySourceBlock != InvalidBlockId
              ? blockRef(View.EntrySourceBlock)
              : std::string("none")) +
         " (view node " + mermaidNodeId(View, View.Entry) + ")\n";
  if (View.Exit.has_value()) {
    Out += "- Exit: " + blockRef(*View.Exit) + "\n";
  } else {
    Out += "- Exit: none (whole function)\n";
  }
  Out += "- Folded regions: ";
  if (View.FoldedRegions.empty()) {
    Out += "none\n";
  } else {
    for (std::size_t I = 0; I < View.FoldedRegions.size(); ++I) {
      if (I != 0) {
        Out += ", ";
      }
      Out += regionRef(View.FoldedRegions[I]);
    }
    Out += "\n";
  }

  Out += "\n### Blocks\n";
  Out += "| Node | Kind | Source | Summary | Terminator | Condition |\n";
  Out += "| --- | --- | --- | --- | --- | --- |\n";
  for (const RegionViewNode &Node : View.Nodes) {
    const std::string Kind = Node.Folded ? "folded region" : "block";
    const std::string Source =
        Node.Folded ? regionRef(Node.FoldedRegion)
                    : blockRef(Node.SourceBlock);
    std::string ConditionRef = "-";
    if (Node.Terminator == TerminatorKind::Branch &&
        Node.Cond != skeleton::InvalidCondId) {
      ConditionRef = "c" + std::to_string(Node.Cond);
    } else if (Node.Terminator == TerminatorKind::Switch &&
               Node.Switch != skeleton::InvalidSwitchId) {
      ConditionRef = "s" + std::to_string(Node.Switch);
    }
    Out += "| " + markdownCell(Node.Label) + " | " + Kind + " | " +
           markdownCell(Source) + " | " + markdownCell(Node.Summary) + " | " +
           terminatorName(Node.Terminator) + " | " + ConditionRef + " |\n";
  }

  Out += "\n### Conditions\n";
  Out += "| Ref | Payload | Source Block | Expression |\n";
  Out += "| --- | --- | --- | --- |\n";
  if (View.Conditions.empty()) {
    Out += "| - | - | - | (none) |\n";
  } else {
    for (const RegionViewCondition &Condition : View.Conditions) {
      Out += "| c" + std::to_string(Condition.Id) + " | " +
             payloadRefText(Condition.Payload) + " | " +
             blockRef(Condition.SourceBlock) + " | " +
             markdownCell(Condition.Text) + " |\n";
    }
  }

  Out += "\n### Switches\n";
  Out += "| Ref | Payload | Source Block | Expression |\n";
  Out += "| --- | --- | --- | --- |\n";
  if (View.Switches.empty()) {
    Out += "| - | - | - | (none) |\n";
  } else {
    for (const RegionViewSwitch &Switch : View.Switches) {
      Out += "| s" + std::to_string(Switch.Id) + " | " +
             payloadRefText(Switch.Payload) + " | " +
             blockRef(Switch.SourceBlock) + " | " +
             markdownCell(Switch.Text) + " |\n";
    }
    Out += "\n| Switch | Case Key | Payload | Target |\n";
    Out += "| --- | --- | --- | --- |\n";
    for (const RegionViewSwitch &Switch : View.Switches) {
      for (const RegionViewSwitchCase &Case : Switch.Cases) {
        Out += "| s" + std::to_string(Switch.Id) + " | " +
               std::to_string(Case.Key) + " | " +
               payloadRefText(Case.Payload) + " | " +
               markdownCell(mermaidNodeId(View, Case.Target)) + " |\n";
      }
    }
  }
  return Out;
}

std::string formatRegionViewDot(const RegionView &View) {
  std::string Out = "digraph RegionView {\n";
  Out += "  rankdir=TB;\n";
  Out += "  node [shape=box];\n";

  std::set<BlockId> Defined;
  for (const RegionViewNode &Node : View.Nodes) {
    Defined.insert(Node.Id);
    const std::string NodeId = mermaidNodeId(View, Node.Id);
    std::string Shape = "box";
    if (Node.Folded) {
      Shape = "ellipse";
    } else if (Node.Terminator == TerminatorKind::Branch) {
      Shape = "diamond";
    } else if (Node.Terminator == TerminatorKind::Switch) {
      Shape = "hexagon";
    } else if (Node.Terminator == TerminatorKind::Return ||
               Node.Terminator == TerminatorKind::Unreachable) {
      Shape = "ellipse";
    }
    Out += "  " + NodeId + " [shape=" + Shape + ", label=\"" +
           escapeDot(displayNodeText(Node, false)) + "\"];\n";
  }
  if (View.Exit.has_value()) {
    const BlockId ExitId = *View.Exit;
    Defined.insert(ExitId);
    Out += "  Exit [shape=doublecircle, label=\"Exit " + blockRef(ExitId) +
           "\"];\n";
  }
  for (const RegionViewEdge &Edge : View.Edges) {
    if (Defined.count(Edge.To) == 0) {
      Defined.insert(Edge.To);
      Out += "  " + mermaidNodeId(View, Edge.To) + " [shape=box, label=\"" +
             escapeDot("External " + blockRef(Edge.To)) + "\"];\n";
    }
  }
  for (const RegionViewEdge &Edge : View.Edges) {
    const std::string From = mermaidNodeId(View, Edge.From);
    const std::string To = mermaidNodeId(View, Edge.To);
    if (Edge.Label.empty()) {
      Out += "  " + From + " -> " + To + ";\n";
    } else {
      Out += "  " + From + " -> " + To + " [label=\"" +
             escapeDot(Edge.Label) + "\"];\n";
    }
  }
  Out += "}\n";
  return Out;
}

// ---------------------------------------------------------------------------
// Metrics
// ---------------------------------------------------------------------------

SkeletonMetrics computeSkeletonMetrics(const skeleton::SkeletonProgram &Program) {
  SkeletonMetrics Metrics;
  for (const skeleton::StatementPtr &Stmt : Program.Statements) {
    if (Stmt) {
      collectMetrics(*Stmt, 0, Metrics);
    }
  }
  return Metrics;
}

// ---------------------------------------------------------------------------
// Verification bridge
// ---------------------------------------------------------------------------

RegionCheckResult verifyRegionSkeleton(
    const StructuredCFG &Cfg, const RegionView &View,
    std::string_view SkeletonSource,
    std::optional<std::size_t> MaxBlockCopies) {
  RegionCheckResult Result;

  skeleton::SkeletonValidationOptions Options;
  Options.AllowedBlocks = View.AllowedBlocks;
  Options.AllowedRegions = View.AllowedRegions;
  Options.AllowedConds = View.AllowedConds;
  Options.AllowedSwitches = View.AllowedSwitches;
  Options.MaxBlockCopies = MaxBlockCopies;

  skeleton::SkeletonParseResult Parsed =
      skeleton::parseSkeleton(SkeletonSource, Options);
  Result.ParseDiagnostics = Parsed.Diagnostics;
  if (!Result.ParseDiagnostics.empty()) {
    return Result;
  }
  std::vector<skeleton::SkeletonDiagnostic> ValidationDiagnostics =
      skeleton::validateSkeleton(Parsed.Program, Options);
  if (!ValidationDiagnostics.empty()) {
    Result.ParseDiagnostics = std::move(ValidationDiagnostics);
    return Result;
  }
  Result.Program = Parsed.Program;
  Result.Metrics = computeSkeletonMetrics(Result.Program);
  {
    std::map<std::string, skeleton::SourceLocation> FirstDeclarations;
    for (const skeleton::StatementPtr &Stmt : Result.Program.Statements) {
      if (Stmt) {
        collectDuplicateIndicatorDiagnostics(*Stmt, FirstDeclarations,
                                             Result.ParseDiagnostics);
      }
    }
    if (!Result.ParseDiagnostics.empty()) {
      return Result;
    }
  }

  std::string SourceError;
  cfgkat::CFExpr SourceExpr = buildSourceExpr(Cfg, View, SourceError);
  if (!SourceError.empty()) {
    Result.Verify.Error = "failed to build source CFExpr: " + SourceError;
    return Result;
  }

  SkeletonTranslator Translator(View, Result.IndicatorNames);
  cfgkat::CFExpr TargetExpr;
  if (!Translator.translate(Result.Program, TargetExpr)) {
    Result.Verify.Error =
        "failed to translate skeleton: " + Translator.error();
    return Result;
  }

  const cfgkat::VerifyMode Mode =
      View.Exit.has_value() ? cfgkat::VerifyMode::LocalRegion
                            : cfgkat::VerifyMode::WholeFunction;
  Result.Verify = cfgkat::verifyExprs(SourceExpr, TargetExpr, Mode);
  Result.Ok = Result.Verify.Equivalent && Result.Verify.Error.empty();
  return Result;
}

// ---------------------------------------------------------------------------
// Counterexample formatting
// ---------------------------------------------------------------------------

std::string formatCounterexample(const RegionView &View,
                                 const cfgkat::Counterexample &Witness) {
  static const std::map<cfgkat::VarId, std::string> NoNames;
  return formatCounterexample(View, Witness, NoNames);
}

std::string formatCounterexample(
    const RegionView &View, const cfgkat::Counterexample &Witness,
    const std::map<cfgkat::VarId, std::string> &IndicatorNames) {
  auto actionName = [&](cfgkat::ActionId Id) -> std::string {
    if (isFoldedRegionAction(Id)) {
      return regionRef(foldedRegionIdFromAction(Id));
    }
    if (const RegionViewNode *Node =
            View.findNode(static_cast<BlockId>(Id))) {
      if (Node->Folded) {
        return regionRef(Node->FoldedRegion);
      }
      return blockRef(Node->Id);
    }
    return blockRef(static_cast<BlockId>(Id));
  };

  auto actionList = [&](const std::vector<cfgkat::ActionId> &Actions) {
    std::string Text = "[";
    for (std::size_t I = 0; I < Actions.size(); ++I) {
      if (I != 0) {
        Text += ", ";
      }
      Text += actionName(Actions[I]);
    }
    Text += "]";
    return Text;
  };

  auto condName = [&](cfgkat::CondId Id) {
    std::string Text = "c" + std::to_string(Id);
    auto It = View.CondPayloads.find(Id);
    if (It != View.CondPayloads.end()) {
      Text += " (" + payloadRefText(It->second) + ")";
    }
    return Text;
  };

  auto switchName = [&](cfgkat::SwitchId Id) {
    std::string Text = "s" + std::to_string(Id);
    auto It = View.SwitchPayloads.find(Id);
    if (It != View.SwitchPayloads.end()) {
      Text += " (" + payloadRefText(It->second) + ")";
    }
    return Text;
  };

  auto indicatorName = [&](cfgkat::VarId Var) {
    auto It = IndicatorNames.find(Var);
    if (It != IndicatorNames.end()) {
      return It->second;
    }
    return "ind" + std::to_string(Var);
  };

  auto translateDivergence = [&](const std::string &Divergence) {
    std::string Out;
    std::size_t Pos = 0;
    while (Pos < Divergence.size()) {
      const std::size_t Found = Divergence.find("action ", Pos);
      if (Found == std::string::npos) {
        Out += Divergence.substr(Pos);
        break;
      }
      Out += Divergence.substr(Pos, Found - Pos);
      std::size_t DigitsStart = Found + 7;
      std::size_t DigitsEnd = DigitsStart;
      while (DigitsEnd < Divergence.size() &&
             Divergence[DigitsEnd] >= '0' &&
             Divergence[DigitsEnd] <= '9') {
        ++DigitsEnd;
      }
      if (DigitsEnd > DigitsStart) {
        const std::string Raw = Divergence.substr(DigitsStart,
                                                  DigitsEnd - DigitsStart);
        std::uint64_t Value = 0;
        for (char Ch : Raw) {
          Value = Value * 10 + static_cast<std::uint64_t>(Ch - '0');
        }
        Out += "action " +
               actionName(static_cast<cfgkat::ActionId>(Value)) + "(#" +
               Raw + ")";
        Pos = DigitsEnd;
      } else {
        Out += "action ";
        Pos = DigitsStart;
      }
    }
    return Out;
  };

  std::string Out = "Counterexample";
  if (!Witness.Explanation.empty()) {
    Out += ": " + translateDivergence(Witness.Explanation);
  }
  Out += "\n";
  if (!Witness.InitialIndicators.empty()) {
    Out += "  Initial indicators: ";
    bool First = true;
    for (const auto &Entry : Witness.InitialIndicators) {
      if (!First) {
        Out += ", ";
      }
      First = false;
      Out += indicatorName(Entry.first) + "=";
      if (Entry.second.has_value()) {
        Out += std::to_string(*Entry.second);
      } else {
        Out += "fresh";
      }
    }
    Out += "\n";
  }
  Out += "  Steps (" + std::to_string(Witness.Steps.size()) + "):\n";
  for (std::size_t I = 0; I < Witness.Steps.size(); ++I) {
    const cfgkat::CounterexampleStep &Step = Witness.Steps[I];
    Out += "    #" + std::to_string(I + 1) + "\n";
    Out += "      Conditions: ";
    bool First = true;
    for (const auto &Entry : Step.Conditions.Conds) {
      if (!First) {
        Out += ", ";
      }
      First = false;
      Out += condName(Entry.first) + "=" +
             (Entry.second ? "true" : "false");
    }
    for (const auto &Entry : Step.Conditions.SwitchCases) {
      if (!First) {
        Out += ", ";
      }
      First = false;
      Out += switchName(Entry.first) + "=case " +
             std::to_string(Entry.second);
    }
    if (First) {
      Out += "(none)";
    }
    Out += "\n";
    Out += "      LHS actions: " + actionList(Step.LhsActions) + "\n";
    Out += "      RHS actions: " + actionList(Step.RhsActions) + "\n";
    if (!Step.Divergence.empty()) {
      Out += "      Divergence: " + translateDivergence(Step.Divergence) +
             "\n";
    }
  }
  Out += "  LHS action sequence: " + actionList(Witness.LhsActionSequence) +
         "\n";
  Out += "  RHS action sequence: " + actionList(Witness.RhsActionSequence) +
         "\n";
  return Out;
}

// ---------------------------------------------------------------------------
// structuring.json configuration
// ---------------------------------------------------------------------------

bool StructuringOverride::operator==(const StructuringOverride &Other) const {
  return RegionEntry == Other.RegionEntry && RegionExit == Other.RegionExit &&
         Blocks == Other.Blocks && Skeleton == Other.Skeleton &&
         FoldClean == Other.FoldClean;
}

bool StructuringFunctionConfig::operator==(
    const StructuringFunctionConfig &Other) const {
  return Overrides == Other.Overrides;
}

bool StructuringConfig::operator==(const StructuringConfig &Other) const {
  return Version == Other.Version && Functions == Other.Functions;
}

std::optional<StructuringConfig>
parseStructuringConfig(std::string_view Json, std::string *Error) {
  auto fail = [&](const std::string &Message)
      -> std::optional<StructuringConfig> {
    if (Error != nullptr) {
      *Error = Message;
    }
    return std::nullopt;
  };
  if (Error != nullptr) {
    Error->clear();
  }

  llvm::Expected<llvm::json::Value> Parsed = llvm::json::parse(Json);
  if (!Parsed) {
    return fail("invalid JSON: " + llvm::toString(Parsed.takeError()));
  }
  const llvm::json::Object *Root = Parsed->getAsObject();
  if (Root == nullptr) {
    return fail("top-level JSON value must be an object");
  }
  for (const auto &Entry : *Root) {
    const llvm::StringRef Key = Entry.first;
    if (Key != "version" && Key != "functions") {
      return fail("unknown top-level key '" + Key.str() + "'");
    }
  }

  const std::optional<int64_t> Version = Root->getInteger("version");
  if (!Version.has_value()) {
    return fail("missing or non-integer 'version'");
  }
  if (*Version != 1) {
    return fail("unsupported structuring config version " +
                std::to_string(*Version) + " (expected 1)");
  }

  StructuringConfig Config;
  Config.Version = static_cast<int>(*Version);

  const llvm::json::Value *FunctionsValue = Root->get("functions");
  if (FunctionsValue == nullptr) {
    return Config;
  }
  const llvm::json::Object *FunctionsObject = FunctionsValue->getAsObject();
  if (FunctionsObject == nullptr) {
    return fail("'functions' must be an object");
  }

  for (const auto &FunctionEntry : *FunctionsObject) {
    const std::string FunctionName = FunctionEntry.first.str();
    const llvm::json::Object *FunctionObject =
        FunctionEntry.second.getAsObject();
    if (FunctionObject == nullptr) {
      return fail("function '" + FunctionName + "' must be an object");
    }
    for (const auto &Entry : *FunctionObject) {
      const llvm::StringRef Key = Entry.first;
      if (Key != "overrides") {
        return fail("unknown key '" + Key.str() + "' in function '" +
                    FunctionName + "'");
      }
    }
    const llvm::json::Value *OverridesValue = FunctionObject->get("overrides");
    if (OverridesValue == nullptr) {
      return fail("function '" + FunctionName + "' is missing 'overrides'");
    }
    const llvm::json::Array *OverridesArray = OverridesValue->getAsArray();
    if (OverridesArray == nullptr) {
      return fail("'overrides' in function '" + FunctionName +
                  "' must be an array");
    }

    StructuringFunctionConfig FunctionConfig;
    for (std::size_t I = 0; I < OverridesArray->size(); ++I) {
      const std::string Prefix = "override #" + std::to_string(I) +
                                 " in function '" + FunctionName + "'";
      const llvm::json::Object *OverrideObject =
          (*OverridesArray)[I].getAsObject();
      if (OverrideObject == nullptr) {
        return fail(Prefix + " must be an object");
      }
      for (const auto &Entry : *OverrideObject) {
        const llvm::StringRef Key = Entry.first;
        if (Key != "region_entry" && Key != "region_exit" &&
            Key != "blocks" && Key != "skeleton" && Key != "fold_clean") {
          return fail("unknown key '" + Key.str() + "' in " + Prefix);
        }
      }

      StructuringOverride Override;
      const llvm::json::Value *EntryValue =
          OverrideObject->get("region_entry");
      if (EntryValue == nullptr) {
        return fail(Prefix + " is missing 'region_entry'");
      }
      std::string FieldError;
      if (!parseBlockIdValue(*EntryValue, Override.RegionEntry, FieldError,
                             "region_entry")) {
        return fail(Prefix + ": " + FieldError);
      }

      if (const llvm::json::Value *ExitValue =
              OverrideObject->get("region_exit")) {
        if (ExitValue->getAsNull().has_value()) {
          Override.RegionExit = InvalidBlockId;
        } else {
          if (!parseBlockIdValue(*ExitValue, Override.RegionExit, FieldError,
                                 "region_exit")) {
            return fail(Prefix + ": " + FieldError);
          }
        }
      } else {
        Override.RegionExit = InvalidBlockId;
      }

      const llvm::json::Value *BlocksValue = OverrideObject->get("blocks");
      if (BlocksValue == nullptr) {
        return fail(Prefix + " is missing 'blocks'");
      }
      const llvm::json::Array *BlocksArray = BlocksValue->getAsArray();
      if (BlocksArray == nullptr) {
        return fail(Prefix + ": 'blocks' must be an array");
      }
      for (std::size_t BlockIndex = 0; BlockIndex < BlocksArray->size();
           ++BlockIndex) {
        BlockId Block = InvalidBlockId;
        if (!parseBlockIdValue((*BlocksArray)[BlockIndex], Block, FieldError,
                               "blocks[" + std::to_string(BlockIndex) + "]")) {
          return fail(Prefix + ": " + FieldError);
        }
        Override.Blocks.push_back(Block);
      }

      const std::optional<llvm::StringRef> Skeleton =
          OverrideObject->getString("skeleton");
      if (!Skeleton.has_value()) {
        return fail(Prefix + " is missing string 'skeleton'");
      }
      Override.Skeleton = Skeleton->str();
      if (const llvm::json::Value *FoldCleanValue =
              OverrideObject->get("fold_clean")) {
        const std::optional<bool> FoldClean = FoldCleanValue->getAsBoolean();
        if (!FoldClean.has_value()) {
          return fail(Prefix + ": 'fold_clean' must be a boolean");
        }
        Override.FoldClean = *FoldClean;
      }
      FunctionConfig.Overrides.push_back(std::move(Override));
    }
    Config.Functions.emplace(FunctionName, std::move(FunctionConfig));
  }
  return Config;
}

std::string serializeStructuringConfig(const StructuringConfig &Config) {
  std::string Out;
  llvm::raw_string_ostream Stream(Out);
  llvm::json::OStream Json(Stream, 2);
  Json.object([&] {
    Json.attribute("version", static_cast<int64_t>(Config.Version));
    Json.attributeObject("functions", [&] {
      for (const auto &FunctionEntry : Config.Functions) {
        const std::string &FunctionName = FunctionEntry.first;
        const StructuringFunctionConfig &FunctionConfig = FunctionEntry.second;
        Json.attributeObject(FunctionName, [&] {
          Json.attributeArray("overrides", [&] {
            for (const StructuringOverride &Override :
                 FunctionConfig.Overrides) {
              Json.object([&] {
                Json.attribute("region_entry",
                               static_cast<int64_t>(Override.RegionEntry));
                if (Override.RegionExit == InvalidBlockId) {
                  Json.attribute("region_exit", llvm::json::Value(nullptr));
                } else {
                  Json.attribute("region_exit",
                                 static_cast<int64_t>(Override.RegionExit));
                }
                Json.attributeArray("blocks", [&] {
                  for (BlockId Block : Override.Blocks) {
                    Json.value(static_cast<int64_t>(Block));
                  }
                });
                Json.attribute("fold_clean", Override.FoldClean);
                Json.attribute("skeleton", Override.Skeleton);
              });
            }
          });
        });
      }
    });
  });
  Stream << "\n";
  Stream.flush();
  return Out;
}

std::optional<StructuringConfig>
loadStructuringConfigFile(std::string_view Path, std::string *Error) {
  if (Error != nullptr) {
    Error->clear();
  }
  const llvm::StringRef PathRef(Path.data(), Path.size());
  llvm::ErrorOr<std::unique_ptr<llvm::MemoryBuffer>> BufferOrError =
      llvm::MemoryBuffer::getFile(PathRef);
  if (!BufferOrError) {
    if (Error != nullptr) {
      *Error = "cannot read '" + PathRef.str() +
               "': " + BufferOrError.getError().message();
    }
    return std::nullopt;
  }
  return parseStructuringConfig((*BufferOrError)->getBuffer(), Error);
}

bool saveStructuringConfigFile(std::string_view Path,
                               const StructuringConfig &Config,
                               std::string *Error) {
  if (Error != nullptr) {
    Error->clear();
  }
  const llvm::StringRef PathRef(Path.data(), Path.size());
  std::error_code EC;
  llvm::raw_fd_ostream Stream(PathRef, EC, llvm::sys::fs::OF_Text);
  if (EC) {
    if (Error != nullptr) {
      *Error = "cannot open '" + PathRef.str() +
               "' for writing: " + EC.message();
    }
    return false;
  }
  Stream << serializeStructuringConfig(Config);
  Stream.close();
  if (Stream.has_error()) {
    if (Error != nullptr) {
      *Error = "failed to write '" + PathRef.str() + "'";
    }
    Stream.clear_error();
    return false;
  }
  return true;
}

} // namespace notdec::backend::structuring::interactive
