#ifndef NOTDEC_BACKENDS_STRUCTURING_SKELETONDSL_H
#define NOTDEC_BACKENDS_STRUCTURING_SKELETONDSL_H

#include "notdec-backends/Structuring/Region.h"
#include "notdec-backends/Structuring/StructuredCFG.h"

#include <cstddef>
#include <cstdint>
#include <functional>
#include <limits>
#include <map>
#include <memory>
#include <optional>
#include <set>
#include <string>
#include <string_view>
#include <vector>

namespace notdec::backend::structuring::skeleton {

using CondId = std::uint32_t;
using SwitchId = std::uint32_t;

inline constexpr CondId InvalidCondId =
    std::numeric_limits<CondId>::max();
inline constexpr SwitchId InvalidSwitchId =
    std::numeric_limits<SwitchId>::max();

// Source positions are 1-based and point at the first byte of a token.
struct SourceLocation {
  std::size_t Line = 1;
  std::size_t Column = 1;
};

// ---------------------------------------------------------------------------
// Condition AST
// ---------------------------------------------------------------------------

enum class CompareKind {
  Equal,
  NotEqual,
};

enum class ConditionKind {
  Constant,
  CondRef,
  IndicatorCompare,
  Not,
  And,
  Or,
};

struct Condition;
using ConditionPtr = std::shared_ptr<Condition>;

struct Condition {
  ConditionKind Kind = ConditionKind::Constant;
  SourceLocation Loc;
  bool ConstantValue = false;
  CondId Cond = InvalidCondId;
  std::string Indicator;
  CompareKind Compare = CompareKind::Equal;
  std::int64_t Value = 0;
  // Operand of Not; left/right operands of And and Or.
  ConditionPtr Left;
  ConditionPtr Right;

  // Locations are source metadata and are not part of AST equality.
  bool operator==(const Condition &Other) const;
  bool operator!=(const Condition &Other) const { return !(*this == Other); }
};

ConditionPtr makeConditionConstant(bool Value);
ConditionPtr makeConditionRef(CondId Cond);
ConditionPtr makeConditionIndicatorCompare(std::string Indicator,
                                           CompareKind Compare,
                                           std::int64_t Value);
ConditionPtr makeConditionNot(ConditionPtr Operand);
ConditionPtr makeConditionAnd(ConditionPtr Lhs, ConditionPtr Rhs);
ConditionPtr makeConditionOr(ConditionPtr Lhs, ConditionPtr Rhs);

// ---------------------------------------------------------------------------
// Statement AST
// ---------------------------------------------------------------------------

struct Statement;
using StatementPtr = std::shared_ptr<Statement>;

enum class StatementKind {
  Block,              // { ... }
  BasicBlock,         // B<id>;
  Region,             // R<id>;
  IndicatorDeclaration, // int <ident> = <int>;
  IndicatorAssignment,  // <ident> = <int>;
  If,                 // if (cond) stmt [else stmt]
  While,              // while (cond) stmt
  DoWhile,            // do stmt while (cond);
  Switch,             // switch (s<id>) { ... }
  Break,              // break;
  Continue,           // continue;
  Return,             // return;
  Unreachable,        // unreachable;
  Goto,               // goto <label>;
  Label,              // <label>: stmt
};

struct SwitchLabel {
  // No value means the default label.
  std::optional<std::int64_t> Value;
  SourceLocation Loc;

  bool isDefault() const { return !Value.has_value(); }
  bool operator==(const SwitchLabel &Other) const {
    return Value == Other.Value;
  }
  bool operator!=(const SwitchLabel &Other) const { return !(*this == Other); }
};

struct SwitchGroup {
  // Consecutive case/default labels share the same body. The parser groups
  // labels before any statement so `case 0: case 1: B1;` yields one group.
  std::vector<SwitchLabel> Labels;
  std::vector<StatementPtr> Body;
  SourceLocation Loc;

  bool operator==(const SwitchGroup &Other) const;
  bool operator!=(const SwitchGroup &Other) const { return !(*this == Other); }
};

struct Statement {
  StatementKind Kind = StatementKind::Block;
  SourceLocation Loc;

  BlockId Block = InvalidBlockId;
  RegionId Region = InvalidRegionId;
  SwitchId Switch = InvalidSwitchId;
  // Indicator variable name, label name, or goto target label.
  std::string Name;
  // Integer value of indicator declarations/assignments.
  std::int64_t Value = 0;

  ConditionPtr Condition;
  // If/While/DoWhile/Label body.
  StatementPtr Body;
  // If else branch.
  StatementPtr Else;
  // Block contents.
  std::vector<StatementPtr> Statements;
  // Switch groups.
  std::vector<SwitchGroup> Groups;

  bool operator==(const Statement &Other) const;
  bool operator!=(const Statement &Other) const { return !(*this == Other); }
};

using SkeletonStmt = Statement;
using SkeletonStmtPtr = StatementPtr;

struct SkeletonProgram {
  std::vector<StatementPtr> Statements;

  bool operator==(const SkeletonProgram &Other) const;
  bool operator!=(const SkeletonProgram &Other) const {
    return !(*this == Other);
  }
};

// ---------------------------------------------------------------------------
// Diagnostics, parsing and validation
// ---------------------------------------------------------------------------

struct SkeletonDiagnostic {
  SourceLocation Loc;
  std::string Message;

  std::string toString() const;
};

// Optional whitelist/static limits. By default references are only checked
// for structural well-formedness (labels, break/continue context, declared
// indicator variables) without imposing an ID whitelist.
struct SkeletonValidationOptions {
  std::optional<std::set<BlockId>> AllowedBlocks;
  std::optional<std::set<RegionId>> AllowedRegions;
  std::optional<std::set<CondId>> AllowedConds;
  std::optional<std::set<SwitchId>> AllowedSwitches;
  // Maximum total number of references to any single BlockId (the first
  // occurrence counts as one). std::nullopt disables the limit.
  std::optional<std::size_t> MaxBlockCopies;
};

struct SkeletonParseResult {
  SkeletonProgram Program;
  std::vector<SkeletonDiagnostic> Diagnostics;

  bool ok() const { return Diagnostics.empty(); }
};

// Parses and statically validates a skeleton. On a syntax error parsing stops
// after the first diagnostic; validation diagnostics are collected.
SkeletonParseResult
parseSkeleton(std::string_view Source,
              const SkeletonValidationOptions &Options = {});

// Runs the static validation checks independently of parsing.
std::vector<SkeletonDiagnostic>
validateSkeleton(const SkeletonProgram &Program,
                 const SkeletonValidationOptions &Options = {});

// Canonical indented pretty-printer. parse(format(parse(src))) produces an
// AST equal to parse(src) when src is valid.
std::string formatSkeleton(const SkeletonProgram &Program);
std::string formatCondition(const Condition &Condition);

// ---------------------------------------------------------------------------
// StructuredTree construction
// ---------------------------------------------------------------------------

enum class MaterializationKind {
  CompoundCondition,
  IndicatorCondition,
  ConstantCondition,
  IndicatorDeclaration,
  IndicatorAssignment,
  FoldedRegion,
};

// Records backend work the skeleton layer cannot represent directly as a
// StructuredNode. Requests are always kept in
// StructuredTreeBuildResult::MaterializationRequests; a Materialize callback
// may additionally resolve them to a backend payload.
struct MaterializationRequest {
  MaterializationKind Kind = MaterializationKind::CompoundCondition;
  SourceLocation Loc;
  // Canonical DSL text for diagnostics and calls to Materialize.
  std::string Text;
  // Condition core (without leading logical nots) for condition requests.
  ConditionPtr Condition;
  // Indicator name/value for indicator requests.
  std::string Indicator;
  std::int64_t Value = 0;
  // Folded region id for FoldedRegion requests.
  RegionId Region = InvalidRegionId;
  // Number of leading logical nots peeled while mapping the condition.
  bool Negated = false;
  bool Resolved = false;
  PayloadRef Payload;
  // Tree node representing the folded region (placeholder or custom).
  NodeId RegionNode = InvalidNodeId;
};

// Mapping callbacks. The defaults are:
//   - BlockPayloads: statements of Cfg.getBodyBlock(id) (falling back to
//     Cfg.getBlock(id)).
//   - ConditionPayload: PayloadRef{static_cast<PayloadId>(id)}.
//   - SwitchPayload: PayloadRef{static_cast<PayloadId>(id)}.
//   - SwitchCasePayload: PayloadRef{static_cast<PayloadId>(value)} for
//     non-negative values; negative values and callbacks returning an invalid
//     PayloadRef are reported as build diagnostics.
//   - Materialize: none; requests stay unresolved and recorded.
//   - BuildRegion: none; a placeholder empty Sequence node is emitted.
using BlockPayloadMapper =
    std::function<std::vector<PayloadRef>(BlockId, const StructuredCFG &)>;
using ConditionPayloadMapper =
    std::function<PayloadRef(CondId, const StructuredCFG &)>;
using SwitchPayloadMapper =
    std::function<PayloadRef(SwitchId, const StructuredCFG &)>;
using SwitchCasePayloadMapper =
    std::function<PayloadRef(SwitchId, std::int64_t, const StructuredCFG &)>;
using MaterializeMapper =
    std::function<std::optional<PayloadRef>(const MaterializationRequest &)>;
using RegionMapper =
    std::function<NodeId(RegionId, StructuredTree &, const StructuredCFG &)>;
using CondBlockResolver = std::function<BlockId(CondId)>;
using SwitchBlockResolver = std::function<BlockId(SwitchId)>;

struct StructuredTreeBuildOptions {
  BlockPayloadMapper BlockPayloads;
  ConditionPayloadMapper ConditionPayload;
  SwitchPayloadMapper SwitchPayload;
  SwitchCasePayloadMapper SwitchCasePayload;
  MaterializeMapper Materialize;
  RegionMapper BuildRegion;
  // Optional source-block resolvers for control-node metadata. An If with a
  // single CondRef (ignoring outer logical nots) resolves Node.Block through
  // ResolveCondBlock; indicator and compound conditions leave it invalid.
  // Switch always resolves Node.Block through ResolveSwitchBlock.
  CondBlockResolver ResolveCondBlock;
  SwitchBlockResolver ResolveSwitchBlock;
  // When true, B<id> must name a block present in the StructuredCFG.
  bool RequireBlockInCFG = true;
  // Validation run before building the tree.
  SkeletonValidationOptions Validation;
};

struct StructuredTreeBuildResult {
  StructuredTree Tree;
  NodeId Root = InvalidNodeId;
  // Occurrence counts over the whole skeleton, including branches/copies.
  std::map<BlockId, std::size_t> BlockReferenceCounts;
  std::map<RegionId, std::size_t> RegionReferenceCounts;
  std::map<CondId, std::size_t> ConditionReferenceCounts;
  std::map<SwitchId, std::size_t> SwitchReferenceCounts;
  // Synthetic block ids assigned to labels whose statement does not start
  // with a directly reachable BasicBlock (e.g. `L: if (...)`, `L: return;`).
  // Goto nodes targeting those labels use the same id.
  std::map<std::string, BlockId> SyntheticLabelBlocks;
  std::vector<MaterializationRequest> MaterializationRequests;
  std::vector<SkeletonDiagnostic> Diagnostics;

  bool ok() const { return Diagnostics.empty(); }
};

StructuredTreeBuildResult
buildStructuredTree(const SkeletonProgram &Program, const StructuredCFG &Cfg,
                    const StructuredTreeBuildOptions &Options = {});

} // namespace notdec::backend::structuring::skeleton

#endif
