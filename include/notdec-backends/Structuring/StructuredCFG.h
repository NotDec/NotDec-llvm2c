#ifndef NOTDEC_BACKENDS_STRUCTURING_STRUCTUREDCFG_H
#define NOTDEC_BACKENDS_STRUCTURING_STRUCTUREDCFG_H

#include <cstddef>
#include <cstdint>
#include <functional>
#include <limits>
#include <map>
#include <memory>
#include <optional>
#include <string>
#include <utility>
#include <unordered_map>
#include <vector>

namespace notdec::backend::structuring {

using BlockId = std::uint32_t;
using NodeId = std::uint32_t;
using PayloadId = std::size_t;
using VVarId = std::uint32_t;

constexpr BlockId InvalidBlockId = std::numeric_limits<BlockId>::max();
constexpr NodeId InvalidNodeId = std::numeric_limits<NodeId>::max();
constexpr PayloadId InvalidPayloadId = std::numeric_limits<PayloadId>::max();
constexpr VVarId InvalidVVarId = std::numeric_limits<VVarId>::max();

// Language backends keep their own statement/expression storage and pass stable
// ids here. The structuring layer only moves these ids around, so it does not
// depend on Clang, Solidity AST nodes, or any other frontend-specific type.
struct PayloadRef {
  PayloadId Id = InvalidPayloadId;

  bool isValid() const { return Id != InvalidPayloadId; }
};

enum class TerminatorKind {
  Fallthrough,
  Branch,
  Switch,
  Return,
  Unreachable,
};

enum class CFGBlockOrigin {
  Original,
  Copied,
  Synthetic,
};

enum class CFGBlockCopyKind {
  None,
  RegionCopy,
  SyntheticForwarder,
  SyntheticGoto,
};

enum class CFGBlockCreator {
  Input,
  StructuredCFG,
  SAILRDeoptimization,
  SAILRDephication,
};

struct SwitchCase {
  PayloadRef Value;
  BlockId Target = InvalidBlockId;
  // Numeric case constant when the source IR/AST provides a representable
  // integer (LLVM ConstantInt / Clang IntegerLiteral). Kept as the canonical
  // case identity so verifier keys do not drift with renderer payload ids.
  std::optional<std::int64_t> CaseValue;
};

// Shared switch edge identity. The CFG keeps the block graph shape in
// Successors/Cases, while this helper lets deoptimization passes tell whether a
// target is only a default edge, only a case edge, both, or unknown.
enum class SwitchEdgeKind {
  Unknown,
  DefaultOnly,
  CaseOnly,
  DefaultAndCase,
};

enum class PayloadMaterializeKind {
  Statement,
  Condition,
  SwitchCaseValue,
  DephicationAssignment,
};

enum class PayloadMaterializeResult {
  Committed,
  Aborted,
};

enum class ConditionCompareKind {
  Equal,
  NotEqual,
  GreaterThan,
  GreaterEqual,
  LessThan,
  LessEqual,
};

// Minimal shared condition semantics for lowered-switch recovery. Payloads
// still own rendering, but passes can now tell that a branch condition compares
// one switch candidate value with a constant case value.
struct ConditionCompare {
  PayloadRef ComparedValue;
  PayloadRef ConstantValue;
  // Numeric value of ConstantValue for passes that need ordering semantics.
  // PayloadRef stays the renderer-facing identity; these fields are only for
  // shared CFG analysis.
  bool HasIntegerValue = false;
  bool SignedPredicate = false;
  std::int64_t SignedIntegerValue = 0;
  std::uint64_t UnsignedIntegerValue = 0;
  // Index of the branch successor reached when the comparison is true.
  std::size_t TrueTargetIndex = 0;
  // Index of the branch successor that represents the "equal" outcome.
  // For `ne`, this is the false successor, so lowered-switch recovery can keep
  // using one field instead of guessing branch polarity from payload text.
  // Range comparisons do not have an equal outcome and leave this equal to the
  // true successor index.
  std::size_t EqualTargetIndex = 0;
  ConditionCompareKind Kind = ConditionCompareKind::Equal;
};

// Angr-style dephication needs a shared variable identity before any renderer
// sees the body. This table records the Phi destination as a vvar and keeps
// incoming assignments tied to CFG edge blocks, so later copy/materialize passes
// can rewrite payloads without asking C or Solidity to infer Phi semantics.
struct DephicationVVar {
  VVarId Id = InvalidVVarId;
  // Original logical vvar for copied merge blocks. Originals point to
  // themselves so consumers can build copy maps without matching by name.
  VVarId SourceId = InvalidVVarId;
  std::string Name;
  BlockId MergeBlock = InvalidBlockId;
  BlockId SourceMergeBlock = InvalidBlockId;
  bool Retired = false;
};

struct DephicationIncoming {
  VVarId Target = InvalidVVarId;
  VVarId SourceTarget = InvalidVVarId;
  BlockId IncomingBlock = InvalidBlockId;
  BlockId MergeBlock = InvalidBlockId;
  BlockId EdgeBlock = InvalidBlockId;
  BlockId SourceIncomingBlock = InvalidBlockId;
  BlockId SourceMergeBlock = InvalidBlockId;
  BlockId SourceEdgeBlock = InvalidBlockId;
  PayloadRef Assignment;
  std::string IncomingName;
};

struct DephicationEdgeContext {
  std::map<VVarId, VVarId> VVarCopies;
  std::vector<DephicationVVar> VVars;
  std::vector<DephicationIncoming> Incomings;
};

struct PayloadMaterializeContext {
  BlockId SourceBlock = InvalidBlockId;
  BlockId BodyBlock = InvalidBlockId;
  BlockId CopyBlock = InvalidBlockId;
  BlockId CopiedFromBlock = InvalidBlockId;
  BlockId SyntheticSource = InvalidBlockId;
  BlockId SyntheticTarget = InvalidBlockId;
  BlockId OriginalPredecessor = InvalidBlockId;
  BlockId NewPredecessor = InvalidBlockId;
  std::vector<BlockId> OriginalPredecessors;
  std::vector<BlockId> NewPredecessors;
  BlockId OriginalTarget = InvalidBlockId;
  BlockId NewTarget = InvalidBlockId;
  std::vector<SwitchCase> OriginalCases;
  std::vector<SwitchCase> NewCases;
  std::vector<BlockId> OriginalSuccessors;
  std::vector<BlockId> NewSuccessors;
  TerminatorKind OriginalTerminator = TerminatorKind::Fallthrough;
  TerminatorKind NewTerminator = TerminatorKind::Fallthrough;
  CFGBlockCopyKind CopyKind = CFGBlockCopyKind::None;
  CFGBlockCreator CreatedBy = CFGBlockCreator::Input;
  // Current-edge map from the original vvar id to the copied vvar id.
  std::map<VVarId, VVarId> DephicationVVarCopies;
  std::vector<DephicationVVar> DephicationVVars;
  std::vector<DephicationIncoming> DephicationIncomings;
  std::optional<DephicationIncoming> CurrentDephicationIncoming;
};

using PayloadMaterializeHook =
    std::function<std::optional<PayloadRef>(const PayloadMaterializeContext &,
                                            PayloadMaterializeKind, PayloadRef,
                                            std::size_t)>;
using PayloadMaterializeResultHook =
    std::function<void(const PayloadMaterializeContext &,
                       PayloadMaterializeResult,
                       const std::vector<PayloadRef> &)>;
// The renderer classifies a payload as a recovery gap (a TODO placeholder).
// Region simplifiers may copy payloads, and the compile ratchet counts TODO
// occurrences in the rendered text, so a copy has to ask first.
using PayloadTodoHook = std::function<bool(PayloadRef)>;
// Some backends can also classify a payload as having observable side effects
// (storage writes, external calls, emitted events, helper calls).  Exit
// duplication must not execute such a payload twice; backends that do not set
// this hook keep the previous behaviour (no side effects are reported).
using PayloadSideEffectHook = std::function<bool(PayloadRef)>;

struct StructuredSwitchCase {
  PayloadRef Value;
  BlockId Target = InvalidBlockId;
  NodeId Body = InvalidNodeId;
};

struct CFGBlock {
  BlockId Id = InvalidBlockId;

  // These fields describe control-flow identity, not renderer behavior.
  // BodyBlock only says where statements come from. Origin/SourceBlock/CopyKind
  // keep copied and synthetic CFG nodes distinct for later SAILR passes.
  CFGBlockOrigin Origin = CFGBlockOrigin::Original;
  BlockId SourceBlock = InvalidBlockId;
  CFGBlockCopyKind CopyKind = CFGBlockCopyKind::None;
  CFGBlockCreator CreatedBy = CFGBlockCreator::Input;
  bool BodyMaterialized = false;
  // Immediate source of this copy. SourceBlock keeps the original semantic
  // source across copy-of-copy chains; CopiedFromBlock records the concrete
  // block that was duplicated this time.
  BlockId CopiedFromBlock = InvalidBlockId;
  // Synthetic control-flow blocks keep the original source-target edge identity.
  BlockId SyntheticSource = InvalidBlockId;
  BlockId SyntheticTarget = InvalidBlockId;

  // SAILR deoptimization can duplicate or synthesize control-flow blocks.
  // BodyBlock keeps the backend-neutral identity of the block whose statements
  // and terminator payloads should be rendered for this block. Original blocks
  // point to themselves; copied blocks point to the original body.
  BlockId BodyBlock = InvalidBlockId;
  std::vector<PayloadRef> Statements;
  // Call-like statements are a separate duplication cost. This follows Angr's
  // SAILR guards, where a small block with calls is still expensive to copy.
  std::size_t CallCount = 0;
  TerminatorKind Terminator = TerminatorKind::Fallthrough;
  PayloadRef Condition;
  std::vector<BlockId> Successors;
  std::vector<SwitchCase> Cases;
};

// Copied-region bookkeeping stays in the shared CFG so deoptimization passes
// can duplicate blocks once and then retarget the new copy graph in a uniform
// way.
struct DuplicatedRegion {
  CFGBlockCopyKind CopyKind = CFGBlockCopyKind::RegionCopy;
  CFGBlockCreator CreatedBy = CFGBlockCreator::SAILRDeoptimization;
  std::vector<std::pair<BlockId, BlockId>> Blocks;

  BlockId copyOf(BlockId Original) const;
  BlockId originalOf(BlockId Copy) const;
};

class StructuredCFG {
public:
  BlockId addBlock(CFGBlock Block);
  BlockId createSyntheticBlock(
      std::vector<BlockId> Successors,
      CFGBlockCreator Creator = CFGBlockCreator::StructuredCFG);
  BlockId createSyntheticForwarder(
      BlockId Source, BlockId Target,
      CFGBlockCreator Creator = CFGBlockCreator::StructuredCFG);
  BlockId createSyntheticGoto(
      BlockId Source, BlockId Target,
      CFGBlockCreator Creator = CFGBlockCreator::StructuredCFG);
  BlockId createSyntheticGotoEdge(
      BlockId Source, BlockId Target,
      CFGBlockCreator Creator = CFGBlockCreator::StructuredCFG);
  BlockId duplicateBlock(
      BlockId Source, std::vector<BlockId> Successors,
      CFGBlockCopyKind CopyKind = CFGBlockCopyKind::RegionCopy,
      CFGBlockCreator Creator = CFGBlockCreator::SAILRDeoptimization);
  std::optional<DuplicatedRegion> duplicateRegion(
      const std::vector<BlockId> &RegionBlocks,
      CFGBlockCopyKind CopyKind = CFGBlockCopyKind::RegionCopy,
      CFGBlockCreator Creator = CFGBlockCreator::SAILRDeoptimization);

  const std::vector<CFGBlock> &blocks() const { return Blocks; }
  std::vector<CFGBlock> &blocks() { return Blocks; }
  const std::vector<DephicationVVar> &dephicationVVars() const {
    return DephicationVVars;
  }
  const std::vector<DephicationIncoming> &dephicationIncomings() const {
    return DephicationIncomings;
  }
  PayloadId payloadOrigin(PayloadId Id) const;
  // A structural key per payload, when the renderer can supply one (see
  // StructuralKey.h), plus the equivalence the deoptimization passes should
  // use: two payloads denote the same computation when they share an origin
  // (an exact copy) or a structural key.  Keys are optional, so a renderer that
  // does not provide them keeps the previous origin-only behaviour.
  void setPayloadKey(PayloadId Id, std::size_t Key);
  std::optional<std::size_t> payloadKey(PayloadId Id) const;
  bool samePayloadSemantics(PayloadRef Lhs, PayloadRef Rhs) const;
  std::optional<ConditionCompare>
  conditionCompare(PayloadRef Condition) const;
  DephicationEdgeContext dephicationEdgeContext(BlockId EdgeBlock) const;
  DephicationEdgeContext dephicationBlockContext(BlockId Block) const;

  const CFGBlock *getBlock(BlockId Id) const;
  CFGBlock *getBlock(BlockId Id);
  VVarId addDephicationVVar(std::string Name, BlockId MergeBlock);
  void addDephicationIncoming(VVarId Target, BlockId IncomingBlock,
                              BlockId MergeBlock, BlockId EdgeBlock,
                              PayloadRef Assignment,
                              std::string IncomingName);
  void setPayloadMaterializeHook(PayloadMaterializeHook Hook,
                                 bool SupportsPredecessorRewrite = false,
                                 bool SupportsGroupedPredecessorRewrite = false);
  void setPayloadMaterializeResultHook(PayloadMaterializeResultHook Hook);
  void setPayloadTodoHook(PayloadTodoHook Hook) {
    PayloadTodoHookFn = std::move(Hook);
  }
  bool payloadHasTodo(PayloadRef Ref) const {
    return PayloadTodoHookFn != nullptr && Ref.isValid() &&
           PayloadTodoHookFn(Ref);
  }
  void setPayloadSideEffectHook(PayloadSideEffectHook Hook) {
    PayloadSideEffectHookFn = std::move(Hook);
  }
  bool payloadHasSideEffect(PayloadRef Ref) const {
    return PayloadSideEffectHookFn != nullptr && Ref.isValid() &&
           PayloadSideEffectHookFn(Ref);
  }
  bool hasPayloadMaterializeHook() const;
  bool hasPredecessorRewritePayloadMaterializeHook() const;
  bool hasGroupedPredecessorRewritePayloadMaterializeHook() const;
  void setPayloadOrigin(PayloadId Id, PayloadId SourceId);
  void setConditionCompare(PayloadRef Condition,
                           ConditionCompare Compare);
  BlockId bodyBlock(BlockId Id) const;
  const CFGBlock *getBodyBlock(BlockId Id) const;
  bool materializeBlockBody(BlockId Id);
  bool materializeBlockBody(BlockId Id,
                            BlockId OriginalPredecessor,
                            BlockId NewPredecessor);
  bool materializeBlockBody(BlockId Id,
                            std::vector<BlockId> OriginalPredecessors,
                            std::vector<BlockId> NewPredecessors);
  bool hasEdge(BlockId From, BlockId To) const;
  std::vector<BlockId> successorsOf(BlockId From) const;
  std::vector<BlockId> predecessorsOf(BlockId Target) const;
  SwitchEdgeKind switchEdgeKind(BlockId From, BlockId Target) const;
  bool replaceEdge(BlockId From, BlockId OldTarget, BlockId NewTarget);
  bool redirectPredecessors(BlockId OldTarget, BlockId NewTarget,
                            const std::vector<BlockId> &Preds);
  bool redirectDephicationIncomingTarget(BlockId EdgeBlock, BlockId OldMerge,
                                         BlockId NewMerge);
  bool removeBlock(BlockId Id);
  bool removeBlocks(const std::vector<BlockId> &Ids);

private:
  bool materializeBlockBodyImpl(BlockId Id,
                                std::vector<BlockId> OriginalPredecessors,
                                std::vector<BlockId> NewPredecessors);
  void duplicateDephicationIncomings(BlockId SourceEdgeBlock,
                                     BlockId CopyEdgeBlock);
  // Copy the vvar identity for a copied merge block so the copied edge can
  // point at its own shared variable record.
  std::map<VVarId, VVarId>
  duplicateDephicationVVars(const DuplicatedRegion &Region);
  void rewriteCopiedDephicationIncomings(const DuplicatedRegion &Region);
  void rewriteCopiedDephicationIncomingTargets(
      const std::map<VVarId, VVarId> &CopiedVVars);
  std::map<VVarId, VVarId>
  dephicationVVarCopiesForIncomings(
      const std::vector<DephicationIncoming> &Incomings) const;
  void rewriteDephicationIncomingAssignments(
      BlockId EdgeBlock, const std::vector<PayloadRef> &OriginalStatements,
      const std::vector<PayloadRef> &RewrittenStatements);
  void removeDephicationVVarReferences(const std::vector<BlockId> &Ids);
  void removeDephicationBlockReferences(const std::vector<BlockId> &Ids);
  std::vector<DephicationIncoming>
  dephicationIncomingsForEdge(BlockId EdgeBlock) const;
  std::vector<DephicationVVar>
  dephicationVVarsForIncomings(const std::vector<DephicationIncoming> &Incomings)
      const;
  std::vector<DephicationVVar> dephicationVVarsForMerge(BlockId MergeBlock)
      const;
  std::map<VVarId, VVarId> dephicationVVarCopiesForVVars(
      const std::vector<DephicationVVar> &VVars) const;
  BlockId nextBlockId() const;
  bool removeBlockInPlace(BlockId Id);

  std::vector<CFGBlock> Blocks;
  std::vector<DephicationVVar> DephicationVVars;
  std::vector<DephicationIncoming> DephicationIncomings;
  PayloadMaterializeHook MaterializeHook;
  std::map<PayloadId, std::size_t> PayloadKeys;
  PayloadMaterializeResultHook MaterializeResultHook;
  PayloadTodoHook PayloadTodoHookFn;
  PayloadSideEffectHook PayloadSideEffectHookFn;
  bool MaterializeHookSupportsPredecessorRewrite = false;
  bool MaterializeHookSupportsGroupedPredecessorRewrite = false;
  std::unordered_map<PayloadId, PayloadId> PayloadOrigins;
  std::unordered_map<PayloadId, ConditionCompare> ConditionCompares;
};

enum class StructuredNodeKind {
  Sequence,
  BasicBlock,
  If,
  Switch,
  Label,
  Goto,
  Break,
  Continue,
  While,
  DoWhile,
  InfiniteLoop,
  Return,
  Unreachable,
  // Solidity-only finite-domain indicator assignment used by the local
  // zero-goto fallback lowering.  C/Wasm backends never generate this node.
  SetIndicator,
};

// Composable boolean condition attached to a StructuredNode.  When a node
// carries a non-null ConditionTree, consumers evaluate that tree (with
// ConditionNegated still applied as an outer negation) instead of the legacy
// single-payload Condition field.  Leaves name the original branch condition
// payload and source block so CF-GKAT can relate them to the input CFG.
struct StructuredCondition {
  enum class Kind {
    Leaf,
    Not,
    And,
    Or,
    // Solidity-only finite-domain indicator test: IndicatorVar ==
    // IndicatorValue.  Negated applies to the equality result, matching Leaf.
    IndicatorEq,
  };

  Kind NodeKind = Kind::Leaf;
  PayloadRef Payload;
  BlockId SourceBlock = InvalidBlockId;
  bool Negated = false;
  std::uint32_t IndicatorVar = 0;
  int IndicatorValue = 0;
  std::shared_ptr<StructuredCondition> Left;
  std::shared_ptr<StructuredCondition> Right;

  bool isValid() const {
    if (NodeKind == Kind::Leaf) {
      return Payload.isValid();
    }
    if (NodeKind == Kind::IndicatorEq) {
      return true;
    }
    if (NodeKind == Kind::Not) {
      return Left != nullptr;
    }
    return Left != nullptr && Right != nullptr;
  }
};

using StructuredConditionPtr = std::shared_ptr<StructuredCondition>;

StructuredConditionPtr
makeStructuredConditionLeaf(PayloadRef Payload,
                            BlockId SourceBlock = InvalidBlockId,
                            bool Negated = false);
StructuredConditionPtr
negateStructuredCondition(const StructuredConditionPtr &Condition);
StructuredConditionPtr
makeStructuredConditionNot(const StructuredConditionPtr &Condition);
StructuredConditionPtr
makeStructuredConditionAnd(const StructuredConditionPtr &Left,
                           const StructuredConditionPtr &Right);
StructuredConditionPtr
makeStructuredConditionOr(const StructuredConditionPtr &Left,
                          const StructuredConditionPtr &Right);
StructuredConditionPtr
makeStructuredConditionIndicatorEq(std::uint32_t IndicatorVar,
                                   int IndicatorValue, bool Negated = false);

template <typename Fn>
void visitStructuredConditionPayloads(const StructuredConditionPtr &Condition,
                                      Fn &&Visitor) {
  if (Condition == nullptr) {
    return;
  }
  if (Condition->NodeKind == StructuredCondition::Kind::Leaf) {
    if (Condition->Payload.isValid()) {
      Visitor(Condition->Payload);
    }
    return;
  }
  if (Condition->NodeKind == StructuredCondition::Kind::IndicatorEq) {
    return;
  }
  visitStructuredConditionPayloads(Condition->Left, Visitor);
  visitStructuredConditionPayloads(Condition->Right, Visitor);
}

struct StructuredNode {
  StructuredNodeKind Kind = StructuredNodeKind::Sequence;
  BlockId Block = InvalidBlockId;
  BlockId Target = InvalidBlockId;
  BlockId BreakTarget = InvalidBlockId;
  BlockId ContinueTarget = InvalidBlockId;
  PayloadRef Condition;
  // Optional structured boolean condition.  Null keeps the legacy
  // Condition + ConditionNegated representation unchanged.
  StructuredConditionPtr ConditionTree;
  bool ConditionNegated = false;
  std::vector<PayloadRef> Statements;
  // Marks control transfers synthesized by edge virtualization so cleanup can
  // drop a redundant trailing goto when its target renders immediately after
  // the enclosing node. Do not reuse ContinueTarget for this bookkeeping.
  bool IsSyntheticExitTransfer = false;
  // Solidity-only finite-domain indicator state.  IndicatorVar names the
  // function-wide indicator variable (the fallback always uses 0) and
  // IndicatorValue is the finite state value assigned/tested.
  std::uint32_t IndicatorVar = 0;
  int IndicatorValue = 0;
  // Set on a generated local while(true) dispatcher so Solidity rendering can
  // emit the observation anchor // notdec: cfg-indicator-fallback.
  bool IsIndicatorFallback = false;

  // Angr-style semantic children. Sequence still uses Children. Older fallback
  // nodes may also keep using Children until the corresponding reducer is
  // migrated.
  NodeId Then = InvalidNodeId;
  NodeId Else = InvalidNodeId;
  NodeId Body = InvalidNodeId;
  NodeId Default = InvalidNodeId;
  // Structured switch nodes may be created from a rewritten CFG candidate.
  // Keep the default edge target in the tree so renderers do not have to guess
  // it from the original shared CFG block.
  BlockId DefaultTarget = InvalidBlockId;
  // Fallback If nodes can also come from rewritten/copied CFG candidates whose
  // block ids are absent from the original shared CFG. Record both branch
  // targets on the node itself; renderers only fall back to the shared CFG
  // when these are unset.
  BlockId TrueTarget = InvalidBlockId;
  BlockId FalseTarget = InvalidBlockId;

  std::vector<SwitchCase> Cases;
  std::vector<StructuredSwitchCase> StructuredCases;
  std::vector<NodeId> Children;
};

inline bool structuredNodeHasCondition(const StructuredNode &Node) {
  return Node.ConditionTree != nullptr || Node.Condition.isValid();
}

inline void negateStructuredNodeCondition(StructuredNode &Node) {
  Node.ConditionNegated = !Node.ConditionNegated;
}

class StructuredTree {
public:
  NodeId addNode(StructuredNode Node);

  NodeId root() const { return Root; }
  void setRoot(NodeId Id) { Root = Id; }

  const std::vector<StructuredNode> &nodes() const { return Nodes; }
  std::vector<StructuredNode> &nodes() { return Nodes; }

  const StructuredNode *getNode(NodeId Id) const;

private:
  NodeId Root = InvalidNodeId;
  std::vector<StructuredNode> Nodes;
};

} // namespace notdec::backend::structuring

#endif
