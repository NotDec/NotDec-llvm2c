#ifndef NOTDEC_BACKENDS_STRUCTURING_INTERACTIVESTRUCTURING_H
#define NOTDEC_BACKENDS_STRUCTURING_INTERACTIVESTRUCTURING_H

#include "notdec-backends/Structuring/CFGKATVerifier.h"
#include "notdec-backends/Structuring/Region.h"
#include "notdec-backends/Structuring/SkeletonDSL.h"
#include "notdec-backends/Structuring/StructuredCFG.h"

#include <cstddef>
#include <cstdint>
#include <functional>
#include <map>
#include <optional>
#include <set>
#include <string>
#include <string_view>
#include <vector>

namespace notdec::backend::structuring::interactive {

// ---------------------------------------------------------------------------
// Folded-region action encoding
// ---------------------------------------------------------------------------
//
// Real basic-block actions use the original BlockId as their CF-GKAT ActionId.
// Folded subregions are encoded with a dedicated high bit so they can never
// collide with a BlockId and can be translated back to R<region_id>.
inline constexpr cfgkat::ActionId FoldedRegionActionFlag =
    cfgkat::ActionId{1} << 63;

inline constexpr cfgkat::ActionId foldedRegionActionId(RegionId Id) {
  return FoldedRegionActionFlag | static_cast<cfgkat::ActionId>(Id);
}

inline constexpr bool isFoldedRegionAction(cfgkat::ActionId Id) {
  return (Id & FoldedRegionActionFlag) != 0;
}

inline constexpr RegionId foldedRegionIdFromAction(cfgkat::ActionId Id) {
  return static_cast<RegionId>(Id & ~FoldedRegionActionFlag);
}

// ---------------------------------------------------------------------------
// Region view
// ---------------------------------------------------------------------------

struct RegionViewCallbacks {
  // Renders a short human-readable summary of a basic block's statements.
  // Default: comma-separated `stmt#<payload_id>` list (or "empty").
  std::function<std::string(BlockId, const StructuredCFG &)> RenderBlockSummary;
  // Renders the expression text of a condition / switch payload.
  // Default: `payload#<id>` (or `block#<id>` when the payload is invalid).
  std::function<std::string(PayloadRef, const StructuredCFG &)> RenderCondition;
  // Returns whether a child region is "clean" (for example, has no goto /
  // unstructured control flow). Single-entry/single-exit is always checked
  // structurally; this callback can veto additional regions.
  std::function<bool(RegionId, const Region &, const StructuredCFG &)>
      IsCleanRegion;
};

struct RegionViewCondition {
  cfgkat::CondId Id = skeleton::InvalidCondId;
  PayloadRef Payload;
  BlockId SourceBlock = InvalidBlockId;
  std::string Text;
};

struct RegionViewSwitchCase {
  cfgkat::CaseKey Key = 0;
  PayloadRef Payload;
  BlockId Target = InvalidBlockId;
  // Source case constant carried through from CFGBlock::Cases when available.
  std::optional<std::int64_t> CaseValue;
};

struct RegionViewSwitch {
  cfgkat::SwitchId Id = skeleton::InvalidSwitchId;
  PayloadRef Payload;
  BlockId SourceBlock = InvalidBlockId;
  std::string Text;
  std::vector<RegionViewSwitchCase> Cases;
  std::map<cfgkat::CaseKey, PayloadRef> CasePayloads;
};

enum class RegionViewEdgeKind {
  Fallthrough,
  TrueBranch,
  FalseBranch,
  SwitchCase,
  SwitchDefault,
};

struct RegionViewEdge {
  BlockId From = InvalidBlockId;
  BlockId To = InvalidBlockId;
  RegionViewEdgeKind Kind = RegionViewEdgeKind::Fallthrough;
  cfgkat::CondId Condition = skeleton::InvalidCondId;
  cfgkat::SwitchId Switch = skeleton::InvalidSwitchId;
  std::optional<cfgkat::CaseKey> Case;
  std::string Label;
};

struct RegionViewNode {
  // View-local node id. Real basic blocks keep their original BlockId; folded
  // subregions get a synthetic id that never collides with a real BlockId.
  BlockId Id = InvalidBlockId;
  bool Folded = false;
  RegionId FoldedRegion = InvalidRegionId;
  BlockId SourceBlock = InvalidBlockId;
  // DSL label: "B<block_id>" for real blocks, "R<region_id>" for folded
  // subregions.
  std::string Label;
  std::string Summary;
  // Whether buildFromStructuredCFG emits an Action for this node. This mirrors
  // its rule: a real block with empty body statements is only its terminator;
  // a folded subregion is always a single action.
  bool HasStatements = false;
  std::vector<PayloadRef> Statements;
  TerminatorKind Terminator = TerminatorKind::Fallthrough;
  PayloadRef Condition;
  cfgkat::CondId Cond = skeleton::InvalidCondId;
  cfgkat::SwitchId Switch = skeleton::InvalidSwitchId;
  std::string ConditionText;
  // Successors mapped into the view (folded regions and exit targets are
  // remapped). For Switch nodes this is the raw CFG successor order; the
  // default target is Successors[0] and case targets live in Cases.
  std::vector<BlockId> Successors;
  std::vector<RegionViewSwitchCase> Cases;
};

struct RegionView {
  RegionId Region = InvalidRegionId;
  RegionKind Kind = RegionKind::Root;
  // View-local entry node id and the original CFG entry block it came from.
  BlockId Entry = InvalidBlockId;
  BlockId EntrySourceBlock = InvalidBlockId;
  // Present for local regions; absent for the whole-function root region.
  std::optional<BlockId> Exit;
  // View-local node ids in deterministic order (includes synthetic folded ids).
  std::vector<BlockId> Blocks;
  // Original block ids belonging to the selected region before folding.
  std::vector<BlockId> RegionBlocks;
  std::vector<RegionId> FoldedRegions;
  std::vector<RegionViewNode> Nodes;
  std::vector<RegionViewEdge> Edges;
  std::vector<RegionViewCondition> Conditions;
  std::vector<RegionViewSwitch> Switches;

  std::map<cfgkat::CondId, PayloadRef> CondPayloads;
  std::map<cfgkat::CondId, BlockId> CondSourceBlocks;
  std::map<cfgkat::SwitchId, PayloadRef> SwitchPayloads;
  std::map<cfgkat::SwitchId, BlockId> SwitchSourceBlocks;
  std::map<cfgkat::SwitchId, std::map<cfgkat::CaseKey, PayloadRef>>
      SwitchCasePayloads;

  // Whitelists derived from this view and consumed by verifyRegionSkeleton.
  std::set<BlockId> AllowedBlocks;
  std::set<RegionId> AllowedRegions;
  std::set<cfgkat::CondId> AllowedConds;
  std::set<cfgkat::SwitchId> AllowedSwitches;

  const RegionViewNode *findNode(BlockId Id) const;
  const RegionViewNode *findFoldedNode(RegionId Id) const;
  bool isFoldedRegion(RegionId Id) const;
};

// Locates the smallest Region containing TargetBlock (falling back to the root
// region when TargetBlock is not in any subregion), then walks up ExpandLevel
// parent regions. Clean single-entry/single-exit child regions that are not on
// TargetBlock's path are folded to R<region_id> supernodes when
// FoldCleanSubregions is true.
RegionView extractRegionView(const StructuredCFG &Cfg,
                             const RegionTree &Regions, BlockId TargetBlock,
                             unsigned ExpandLevel = 0,
                             bool FoldCleanSubregions = true,
                             RegionViewCallbacks Callbacks = {});

// Same as extractRegionView, but starts from an explicit RegionId.
RegionView extractRegionViewForRegion(const StructuredCFG &Cfg,
                                      const RegionTree &Regions,
                                      RegionId TargetRegion,
                                      unsigned ExpandLevel = 0,
                                      bool FoldCleanSubregions = true,
                                      RegionViewCallbacks Callbacks = {});
RegionView extractRegionViewById(const StructuredCFG &Cfg,
                                 const RegionTree &Regions,
                                 RegionId TargetRegion,
                                 unsigned ExpandLevel = 0,
                                 bool FoldCleanSubregions = true,
                                 RegionViewCallbacks Callbacks = {});

std::string formatRegionViewMermaid(const RegionView &View);
std::string formatRegionViewDot(const RegionView &View);

// ---------------------------------------------------------------------------
// Skeleton verification bridge
// ---------------------------------------------------------------------------

struct SkeletonMetrics {
  std::size_t GotoCount = 0;
  std::size_t LabelCount = 0;
  // Total number of B<id> references in the DSL (repeated blocks count once
  // per occurrence, matching SkeletonValidationOptions::MaxBlockCopies).
  std::size_t BlockCopies = 0;
  // Deepest nesting of If/While/DoWhile/Switch control statements.
  std::size_t MaxNestingDepth = 0;
  // Number of indicator declarations.
  std::size_t IndicatorCount = 0;
  std::size_t RegionReferenceCount = 0;
  std::map<BlockId, std::size_t> BlockReferenceCounts;
  std::map<std::string, std::size_t> IndicatorDeclarationCounts;
};

struct RegionCheckResult {
  bool Ok = false;
  std::vector<skeleton::SkeletonDiagnostic> ParseDiagnostics;
  cfgkat::VerifyResult Verify;
  SkeletonMetrics Metrics;
  skeleton::SkeletonProgram Program;
  std::map<cfgkat::VarId, std::string> IndicatorNames;
};

SkeletonMetrics computeSkeletonMetrics(const skeleton::SkeletonProgram &Program);

// Parses + statically validates SkeletonSource against the view's whitelists,
// translates it into a CF-GKAT CFExpr, builds the source CFExpr from the view's
// raw sub-CFG (folded R<id> nodes as single-action blocks), and checks
// equivalence. Local regions use VerifyMode::LocalRegion; whole-function root
// views use VerifyMode::WholeFunction.
RegionCheckResult verifyRegionSkeleton(
    const StructuredCFG &Cfg, const RegionView &View,
    std::string_view SkeletonSource,
    std::optional<std::size_t> MaxBlockCopies = std::nullopt);

// Formats a counterexample with ActionId/CondId/SwitchId translated back to
// B<id>/R<id>/c<id>/s<id> references.
std::string formatCounterexample(const RegionView &View,
                                 const cfgkat::Counterexample &Witness);
std::string formatCounterexample(
    const RegionView &View, const cfgkat::Counterexample &Witness,
    const std::map<cfgkat::VarId, std::string> &IndicatorNames);

// ---------------------------------------------------------------------------
// structuring.json configuration
// ---------------------------------------------------------------------------

struct StructuringOverride {
  BlockId RegionEntry = InvalidBlockId;
  BlockId RegionExit = InvalidBlockId;
  std::vector<BlockId> Blocks;
  std::string Skeleton;
  // Whether clean single-entry/single-exit child regions are folded into
  // R<id> supernodes when extracting this override's region view.
  bool FoldClean = true;

  bool operator==(const StructuringOverride &Other) const;
  bool operator!=(const StructuringOverride &Other) const {
    return !(*this == Other);
  }
};

struct StructuringFunctionConfig {
  std::vector<StructuringOverride> Overrides;

  bool operator==(const StructuringFunctionConfig &Other) const;
  bool operator!=(const StructuringFunctionConfig &Other) const {
    return !(*this == Other);
  }
};

struct StructuringConfig {
  int Version = 1;
  std::map<std::string, StructuringFunctionConfig> Functions;

  bool operator==(const StructuringConfig &Other) const;
  bool operator!=(const StructuringConfig &Other) const {
    return !(*this == Other);
  }
};

// Returns nullopt and sets *Error (when non-null) on malformed JSON, unknown
// top-level keys, unsupported version, or invalid field types.
std::optional<StructuringConfig>
parseStructuringConfig(std::string_view Json, std::string *Error = nullptr);
std::string serializeStructuringConfig(const StructuringConfig &Config);
std::optional<StructuringConfig>
loadStructuringConfigFile(std::string_view Path, std::string *Error = nullptr);
bool saveStructuringConfigFile(std::string_view Path,
                               const StructuringConfig &Config,
                               std::string *Error = nullptr);

} // namespace notdec::backend::structuring::interactive

#endif // NOTDEC_BACKENDS_STRUCTURING_INTERACTIVESTRUCTURING_H
