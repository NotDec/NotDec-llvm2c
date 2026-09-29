#include "notdec-backends/Structuring/RegionSimplifier.h"

#include "notdec-backends/Structuring/StructuringQuality.h"

#include <algorithm>
#include <cstdio>
#include <cstdlib>
#include <memory>
#include <set>
#include <string>
#include <vector>

namespace notdec::backend::structuring {
namespace {

// NOTDEC_SIMPLIFY_DEBUG=1 diagnostics: a region simplifier that silently
// declines every candidate is invisible in the output, so the hit and miss
// counts have to be countable to aim the next rule (same style as
// NOTDEC_DEOPT_DEBUG).
bool simplifyDebugEnabled() {
  static const bool Enabled = std::getenv("NOTDEC_SIMPLIFY_DEBUG") != nullptr;
  return Enabled;
}

struct SimplifyCounters {
  // The fixed-point loops rescan the tree, so candidates are counted once per
  // node instead of once per scan.
  std::set<NodeId> Counted;
  // IfSimplifier (the conditionally skipped tail).
  std::size_t GotoBranches = 0;
  std::size_t TailMissing = 0;
  std::size_t TailNotLinear = 0;
  std::size_t TailSharedEntry = 0;
  std::size_t TailNotFallingToTarget = 0;
  std::size_t TailTooLarge = 0;
  std::size_t Rewritten = 0;
  // GotoSimplifier.
  std::size_t RedundantGotos = 0;
  // EmptyNodeRemover.
  std::size_t EmptyNodes = 0;
  // Runner.
  std::size_t RejectedByQuality = 0;

  void dump() const {
    if (!simplifyDebugEnabled()) {
      return;
    }
    std::fprintf(stderr,
                 "[simplify] goto-branches=%zu missing-tail=%zu "
                 "nonlinear-tail=%zu shared-tail-entry=%zu "
                 "tail-not-to-target=%zu tail-too-large=%zu rewritten=%zu "
                 "redundant-gotos=%zu empty-nodes=%zu rejected-quality=%zu\n",
                 GotoBranches, TailMissing, TailNotLinear, TailSharedEntry,
                 TailNotFallingToTarget, TailTooLarge, Rewritten,
                 RedundantGotos, EmptyNodes, RejectedByQuality);
  }
};

// NOTDEC_SIMPLIFY=0 is the A/B diagnostic switch for measuring what the layer
// buys on one case (the same role NOTDEC_STRUCTURER has for the structurer).
bool regionSimplifiersEnabled() {
  const char *Value = std::getenv("NOTDEC_SIMPLIFY");
  return Value == nullptr || std::string(Value) != "0";
}

std::size_t totalGotos(const ControlFlowStructureCounter &Counter) {
  std::size_t Total = 0;
  for (const auto &Entry : Counter.GotoTargets) {
    Total += Entry.second;
  }
  return Total;
}

bool strictlyFewerGotos(const ControlFlowStructureCounter &Before,
                        const ControlFlowStructureCounter &After) {
  return totalGotos(After) < totalGotos(Before);
}

StructuredNode *mutableNode(StructuredTree &Tree, NodeId Id) {
  return Id < Tree.nodes().size() ? &Tree.nodes()[Id] : nullptr;
}

// Every child slot of a node, in rendering order.  The structurer builds
// sequences through Children and the semantic arms through node ids, so the
// tree walks visit both (the quality collector does the same).
void nodeChildren(const StructuredNode &Node, std::vector<NodeId> &Out) {
  Out.insert(Out.end(), Node.Children.begin(), Node.Children.end());
  for (const StructuredSwitchCase &Case : Node.StructuredCases) {
    if (Case.Body != InvalidNodeId) {
      Out.push_back(Case.Body);
    }
  }
  if (Node.Then != InvalidNodeId) {
    Out.push_back(Node.Then);
  }
  if (Node.Else != InvalidNodeId) {
    Out.push_back(Node.Else);
  }
  if (Node.Body != InvalidNodeId) {
    Out.push_back(Node.Body);
  }
  if (Node.Default != InvalidNodeId) {
    Out.push_back(Node.Default);
  }
}

void collectPostOrder(const StructuredTree &Tree, NodeId Id,
                      std::vector<NodeId> &Order) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return;
  }
  std::vector<NodeId> Children;
  nodeChildren(*Node, Children);
  for (NodeId Child : Children) {
    collectPostOrder(Tree, Child, Order);
  }
  Order.push_back(Id);
}

void collectParents(const StructuredTree &Tree, NodeId Id, NodeId Parent,
                    std::vector<NodeId> &Parents) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return;
  }
  if (Parents.size() <= Id) {
    Parents.resize(static_cast<std::size_t>(Id) + 1, InvalidNodeId);
  }
  Parents[Id] = Parent;
  std::vector<NodeId> Children;
  nodeChildren(*Node, Children);
  for (NodeId Child : Children) {
    collectParents(Tree, Child, Id, Parents);
  }
}

// Erases a child from its parent sequence.  Returns false when the parent is
// not a sequence or does not list the child.
bool detachFromSequence(StructuredTree &Tree, NodeId Id,
                        const std::vector<NodeId> &Parents) {
  const NodeId ParentId =
      Parents.size() > Id ? Parents[Id] : InvalidNodeId;
  if (ParentId == InvalidNodeId) {
    return false;
  }
  StructuredNode *Parent = mutableNode(Tree, ParentId);
  if (Parent == nullptr || Parent->Kind != StructuredNodeKind::Sequence) {
    return false;
  }
  auto It = std::find(Parent->Children.begin(), Parent->Children.end(), Id);
  if (It == Parent->Children.end()) {
    return false;
  }
  Parent->Children.erase(It);
  return true;
}

// Returns the only Goto of a branch subtree, or InvalidNodeId when the subtree
// is anything else.  A Sequence wrapper around the single Goto is allowed: the
// structurer nests arms that way.
NodeId loneGoto(const StructuredTree &Tree, NodeId Id) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return InvalidNodeId;
  }
  if (Node->Kind == StructuredNodeKind::Goto) {
    return Id;
  }
  if (Node->Kind != StructuredNodeKind::Sequence) {
    return InvalidNodeId;
  }
  NodeId Found = InvalidNodeId;
  for (NodeId Child : Node->Children) {
    const NodeId Goto = loneGoto(Tree, Child);
    if (Goto == InvalidNodeId || Found != InvalidNodeId) {
      return InvalidNodeId;
    }
    Found = Goto;
  }
  return Found;
}

bool branchIsEmpty(const StructuredTree &Tree, NodeId Id) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return true;
  }
  return Node->Kind == StructuredNodeKind::Sequence && Node->Children.empty();
}

// The single-Goto arm of an If in either tree representation: the semantic
// Then/Else slots, or the fallback Children list that older nodes keep using.
NodeId ifBranchGoto(const StructuredTree &Tree, const StructuredNode &IfNode,
                    bool &GotoInThen) {
  if (!IfNode.Children.empty()) {
    if (IfNode.Children.size() == 1) {
      const NodeId Goto = loneGoto(Tree, IfNode.Children.front());
      if (Goto != InvalidNodeId) {
        GotoInThen = true;
        return Goto;
      }
    }
    return InvalidNodeId;
  }

  const NodeId ThenGoto = loneGoto(Tree, IfNode.Then);
  if (ThenGoto != InvalidNodeId && branchIsEmpty(Tree, IfNode.Else)) {
    GotoInThen = true;
    return ThenGoto;
  }
  const NodeId ElseGoto = loneGoto(Tree, IfNode.Else);
  if (ElseGoto != InvalidNodeId && branchIsEmpty(Tree, IfNode.Then)) {
    GotoInThen = false;
    return ElseGoto;
  }
  return InvalidNodeId;
}

// The statement right after an If starts with the label of the goto target
// exactly when the target's label is the leftmost node of that subtree.
bool startsWithLabel(const StructuredTree &Tree, NodeId Id, BlockId Label,
                     unsigned Depth = 0) {
  if (Depth > 16) {
    return false;
  }
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if (Node->Kind == StructuredNodeKind::Label) {
    return Node->Block == Label;
  }
  if (Node->Kind != StructuredNodeKind::Sequence || Node->Children.empty()) {
    return false;
  }
  return startsWithLabel(Tree, Node->Children.front(), Label, Depth + 1);
}

bool subtreeContainsLabel(const StructuredTree &Tree, NodeId Id,
                          BlockId Label) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if (Node->Kind == StructuredNodeKind::Label) {
    return Node->Block == Label;
  }
  std::vector<NodeId> Children;
  nodeChildren(*Node, Children);
  for (NodeId Child : Children) {
    if (subtreeContainsLabel(Tree, Child, Label)) {
      return true;
    }
  }
  return false;
}

// A straight-line run only contains labels, basic blocks and the Sequence
// wrappers the structurer nests them in.
bool collectTailBlocks(const StructuredCFG &Cfg, const StructuredTree &Tree,
                       const std::vector<NodeId> &Tail,
                       std::vector<BlockId> &Blocks, std::size_t &Statements,
                       std::size_t &Calls) {
  for (NodeId Id : Tail) {
    const StructuredNode *Node = Tree.getNode(Id);
    if (Node == nullptr) {
      return false;
    }
    switch (Node->Kind) {
    case StructuredNodeKind::Label:
      break;
    case StructuredNodeKind::BasicBlock:
      Blocks.push_back(Node->Block);
      Statements += Node->Statements.size();
      if (const CFGBlock *Block = Cfg.getBlock(Node->Block)) {
        Calls += Block->CallCount;
      }
      break;
    case StructuredNodeKind::Sequence:
      if (!collectTailBlocks(Cfg, Tree, Node->Children, Blocks, Statements,
                             Calls)) {
        return false;
      }
      break;
    default:
      return false;
    }
  }
  return true;
}

bool blockEndsControlFlow(const StructuredCFG &Cfg, BlockId Id) {
  const CFGBlock *Block = Cfg.getBlock(Id);
  return Block != nullptr && (Block->Terminator == TerminatorKind::Return ||
                              Block->Terminator == TerminatorKind::Unreachable);
}

// The node rendered right after Id, when nothing renders in between.  Every
// sibling after the first one would render before the label, so only the
// immediately following sibling is returned.  The walk crosses an If arm the
// same way angr passes the ConditionNode's successor into both arms: a node
// that ends an arm is followed by whatever follows the If.  Loops and switches
// do not fall out that way, so the walk declines there.
NodeId nextRenderedSibling(const StructuredTree &Tree,
                           const std::vector<NodeId> &Parents, NodeId Id) {
  NodeId Current = Id;
  while (true) {
    const NodeId ParentId =
        Parents.size() > Current ? Parents[Current] : InvalidNodeId;
    if (ParentId == InvalidNodeId) {
      return InvalidNodeId;
    }
    const StructuredNode *Parent = Tree.getNode(ParentId);
    if (Parent == nullptr) {
      return InvalidNodeId;
    }
    if (Parent->Kind == StructuredNodeKind::Sequence) {
      auto It = std::find(Parent->Children.begin(), Parent->Children.end(),
                          Current);
      if (It == Parent->Children.end()) {
        return InvalidNodeId;
      }
      ++It;
      if (It != Parent->Children.end()) {
        return *It;
      }
      Current = ParentId;
      continue;
    }
    if (Parent->Kind == StructuredNodeKind::If) {
      const bool FromThen = !Parent->Children.empty()
                                ? Parent->Children.back() == Current
                                : Parent->Then == Current;
      const bool FromElse =
          Parent->Children.empty() && Parent->Else == Current;
      if (!FromThen && !FromElse) {
        return InvalidNodeId;
      }
      Current = ParentId;
      continue;
    }
    return InvalidNodeId;
  }
}

// A move has no duplication cost, so the guard only bounds how much control
// flow one rewrite reshapes at once.
constexpr std::size_t MaxTailStatements = 128;
constexpr std::size_t MaxTailCalls = 16;

// R1: "if (!cond) { goto X } T X:" becomes "if (cond) { T } X:".  The tail is
// moved, not copied, so the rule only applies when the tail's entry is reached
// through this If alone.
bool tryRewriteIf(const StructuredCFG &Cfg, StructuredTree &Tree, NodeId Id,
                  const std::vector<NodeId> &Parents,
                  SimplifyCounters &Counters) {
  const StructuredNode *IfNode = Tree.getNode(Id);
  if (IfNode == nullptr || IfNode->Kind != StructuredNodeKind::If) {
    return false;
  }
  bool GotoInThen = true;
  const NodeId GotoNode = ifBranchGoto(Tree, *IfNode, GotoInThen);
  if (GotoNode == InvalidNodeId) {
    return false;
  }
  const bool FirstVisit = Counters.Counted.insert(Id).second;
  if (FirstVisit) {
    ++Counters.GotoBranches;
  }

  const StructuredNode *Goto = Tree.getNode(GotoNode);
  const BlockId Target = Goto == nullptr ? InvalidBlockId : Goto->Target;
  const BlockId Header = IfNode->Block;
  if (Target == InvalidBlockId || Header == InvalidBlockId) {
    if (FirstVisit) {
      ++Counters.TailMissing;
    }
    return false;
  }

  // Gather the straight-line run between this If and the target's label.  The
  // If can sit inside single-child Sequence wrappers, so the run is collected
  // level by level up the ancestor chain.
  std::vector<NodeId> Tail;
  NodeId Current = Id;
  bool FoundLabel = false;
  bool Aborted = false;
  while (!FoundLabel && !Aborted) {
    const NodeId Parent =
        Parents.size() > Current ? Parents[Current] : InvalidNodeId;
    if (Parent == InvalidNodeId) {
      break;
    }
    const StructuredNode *ParentNode = Tree.getNode(Parent);
    if (ParentNode == nullptr ||
        ParentNode->Kind != StructuredNodeKind::Sequence) {
      break;
    }
    auto It = std::find(ParentNode->Children.begin(), ParentNode->Children.end(),
                        Current);
    if (It == ParentNode->Children.end()) {
      break;
    }
    for (++It; It != ParentNode->Children.end(); ++It) {
      if (startsWithLabel(Tree, *It, Target)) {
        FoundLabel = true;
        break;
      }
      if (subtreeContainsLabel(Tree, *It, Target)) {
        // The label is inside this sibling but not at its head: the run would
        // have to split a subtree, which this rule does not do.
        Aborted = true;
        break;
      }
      Tail.push_back(*It);
    }
    Current = Parent;
  }
  if (!FoundLabel || Aborted || Tail.empty()) {
    // An empty tail is the redundant-goto shape: GotoSimplifier removes that
    // goto without touching the branch, so it is not counted as a miss here.
    if (FirstVisit && (!FoundLabel || Aborted)) {
      ++Counters.TailMissing;
    }
    return false;
  }

  std::vector<BlockId> Blocks;
  std::size_t Statements = 0;
  std::size_t Calls = 0;
  if (!collectTailBlocks(Cfg, Tree, Tail, Blocks, Statements, Calls) ||
      Blocks.empty()) {
    if (FirstVisit) {
      ++Counters.TailNotLinear;
    }
    return false;
  }
  if (Statements > MaxTailStatements || Calls > MaxTailCalls) {
    if (FirstVisit) {
      ++Counters.TailTooLarge;
    }
    return false;
  }

  // CFG facts: the header branches to exactly the tail entry and the target,
  // and the tail entry has no other predecessor.  Moving the tail into the
  // branch would otherwise duplicate or reorder another path into it.
  const BlockId Entry = Blocks.front();
  const std::vector<BlockId> HeaderSuccessors = Cfg.successorsOf(Header);
  const std::vector<BlockId> EntryPredecessors = Cfg.predecessorsOf(Entry);
  if (EntryPredecessors.size() != 1 || EntryPredecessors.front() != Header) {
    if (FirstVisit) {
      ++Counters.TailSharedEntry;
    }
    return false;
  }
  if (HeaderSuccessors.size() != 2 ||
      std::find(HeaderSuccessors.begin(), HeaderSuccessors.end(), Entry) ==
          HeaderSuccessors.end() ||
      std::find(HeaderSuccessors.begin(), HeaderSuccessors.end(), Target) ==
          HeaderSuccessors.end()) {
    if (FirstVisit) {
      ++Counters.TailNotFallingToTarget;
    }
    return false;
  }
  const BlockId Last = Blocks.back();
  if (!blockEndsControlFlow(Cfg, Last)) {
    const std::vector<BlockId> LastSuccessors = Cfg.successorsOf(Last);
    if (LastSuccessors.size() != 1 || LastSuccessors.front() != Target) {
      if (FirstVisit) {
        ++Counters.TailNotFallingToTarget;
      }
      return false;
    }
  }

  // Pure tree rewrite: re-parent the run into the fallthrough arm and drop the
  // goto.  The CFG keeps its edges, the renderer only walks the tree, and the
  // orphaned Goto node stays in the node vector unreachable from the root.
  for (StructuredNode &Node : Tree.nodes()) {
    if (Node.Kind != StructuredNodeKind::Sequence || Node.Children.empty()) {
      continue;
    }
    Node.Children.erase(
        std::remove_if(Node.Children.begin(), Node.Children.end(),
                       [&](NodeId Child) {
                         return std::find(Tail.begin(), Tail.end(), Child) !=
                                Tail.end();
                       }),
        Node.Children.end());
  }

  StructuredNode TailSequence;
  TailSequence.Kind = StructuredNodeKind::Sequence;
  TailSequence.Children = Tail;
  const NodeId TailId = Tree.addNode(std::move(TailSequence));

  StructuredNode &Rewritten = Tree.nodes()[Id];
  Rewritten.Then = TailId;
  Rewritten.Else = InvalidNodeId;
  Rewritten.Children.clear();
  if (GotoInThen) {
    Rewritten.ConditionNegated = !Rewritten.ConditionNegated;
  }

  ++Counters.Rewritten;
  return true;
}

// GotoSimplifier (angr's goto.py): a goto whose target label is the very next
// rendered node is a no-op, because control falls there anyway.  Only the
// sequence case is handled here; a goto inside an If arm keeps its condition
// and is covered by R1 when a tail follows it.
bool tryRemoveRedundantGoto(StructuredTree &Tree, NodeId Id,
                            const std::vector<NodeId> &Parents,
                            SimplifyCounters &Counters) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr || Node->Kind != StructuredNodeKind::Goto ||
      Node->Target == InvalidBlockId) {
    return false;
  }
  const NodeId Next = nextRenderedSibling(Tree, Parents, Id);
  if (Next == InvalidNodeId || !startsWithLabel(Tree, Next, Node->Target)) {
    return false;
  }
  if (!detachFromSequence(Tree, Id, Parents)) {
    return false;
  }
  ++Counters.RedundantGotos;
  return true;
}

// EmptyNodeRemover: a Sequence child with no children renders nothing, so
// dropping it only exposes adjacency to the rules after it.
bool tryRemoveEmptySequence(StructuredTree &Tree, NodeId Id,
                            const std::vector<NodeId> &Parents,
                            SimplifyCounters &Counters) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr || Node->Kind != StructuredNodeKind::Sequence ||
      !Node->Children.empty()) {
    return false;
  }
  if (Parents.size() <= Id || Parents[Id] == InvalidNodeId) {
    return false; // never drop the root
  }
  if (!detachFromSequence(Tree, Id, Parents)) {
    return false;
  }
  ++Counters.EmptyNodes;
  return true;
}

// Runs one pass over the whole tree and keeps rescanning while a round still
// changes something.  The parent map is rebuilt between rounds because a
// rewrite re-parents nodes.
template <typename TryRewrite>
bool runRewriteRounds(StructuredTree &Tree, NodeId Root,
                      TryRewrite Rewrite) {
  bool Changed = false;
  constexpr std::size_t MaxRounds = 8;
  for (std::size_t Round = 0; Round < MaxRounds; ++Round) {
    std::vector<NodeId> Parents;
    collectParents(Tree, Root, InvalidNodeId, Parents);
    std::vector<NodeId> Order;
    collectPostOrder(Tree, Root, Order);
    bool RoundChanged = false;
    for (NodeId Id : Order) {
      RoundChanged |= Rewrite(Tree, Id, Parents);
    }
    if (!RoundChanged) {
      break;
    }
    Changed = true;
  }
  return Changed;
}

class IfSkipTailSimplifier final : public RegionSimplifier {
public:
  explicit IfSkipTailSimplifier(SimplifyCounters &Counters)
      : Counters(Counters) {}

  const char *name() const override { return "IfSimplifier"; }

  bool simplify(StructuredCFG &Cfg, StructuredTree &Tree,
                NodeId Root) override {
    return runRewriteRounds(
        Tree, Root, [&](StructuredTree &Mutable, NodeId Id,
                        const std::vector<NodeId> &Parents) {
          return tryRewriteIf(Cfg, Mutable, Id, Parents, Counters);
        });
  }

private:
  SimplifyCounters &Counters;
};

class GotoSimplifier final : public RegionSimplifier {
public:
  explicit GotoSimplifier(SimplifyCounters &Counters) : Counters(Counters) {}

  const char *name() const override { return "GotoSimplifier"; }

  bool simplify(StructuredCFG &, StructuredTree &Tree, NodeId Root) override {
    return runRewriteRounds(
        Tree, Root, [&](StructuredTree &Mutable, NodeId Id,
                        const std::vector<NodeId> &Parents) {
          return tryRemoveRedundantGoto(Mutable, Id, Parents, Counters);
        });
  }

private:
  SimplifyCounters &Counters;
};

class EmptyNodeRemover final : public RegionSimplifier {
public:
  explicit EmptyNodeRemover(SimplifyCounters &Counters)
      : Counters(Counters) {}

  const char *name() const override { return "EmptyNodeRemover"; }

  bool requiresFewerGotos() const override { return false; }

  bool simplify(StructuredCFG &, StructuredTree &Tree, NodeId Root) override {
    return runRewriteRounds(
        Tree, Root, [&](StructuredTree &Mutable, NodeId Id,
                        const std::vector<NodeId> &Parents) {
          return tryRemoveEmptySequence(Mutable, Id, Parents, Counters);
        });
  }

private:
  SimplifyCounters &Counters;
};

std::vector<std::unique_ptr<RegionSimplifier>>
buildRegionSimplifierChain(SimplifyCounters &Counters) {
  std::vector<std::unique_ptr<RegionSimplifier>> Chain;
  if (!regionSimplifiersEnabled()) {
    return Chain;
  }
  // Angr order: remove-empty -> goto -> if -> labels -> expr folding ->
  // switch -> ifelse -> cascading ifs -> loop.  The passes implemented so far
  // are registered here; the rest are still missing.  RedundantLabelRemover is
  // deliberately not registered: our labels are comments, and a corpus scan
  // found no goto blocked by an intervening label, so it would only churn the
  // output (see logs/20260927-02).
  Chain.push_back(std::make_unique<EmptyNodeRemover>(Counters));
  Chain.push_back(std::make_unique<GotoSimplifier>(Counters));
  Chain.push_back(std::make_unique<IfSkipTailSimplifier>(Counters));
  return Chain;
}

} // namespace

bool runRegionSimplifiers(StructuredCFG &Cfg, StructuredTree &Tree,
                          NodeId Root) {
  if (Root == InvalidNodeId || Tree.getNode(Root) == nullptr) {
    return false;
  }

  SimplifyCounters Counters;
  std::vector<std::unique_ptr<RegionSimplifier>> Chain =
      buildRegionSimplifierChain(Counters);

  // Angr keeps retrying the chain until it stops changing the tree, capped by
  // max_opt_iters.
  constexpr std::size_t MaxOptIters = 3;
  bool AnyCommitted = false;
  for (std::size_t Iter = 0; Iter < MaxOptIters; ++Iter) {
    bool IterationChanged = false;
    for (const std::unique_ptr<RegionSimplifier> &Pass : Chain) {
      ControlFlowStructureCounter Before =
          ControlFlowStructureCounter::collect(Tree);
      // The tree is a flat vector of POD nodes, so the candidate copy is the
      // natural transaction: a pass rewrites it and the runner either commits
      // it whole or drops it.
      StructuredTree Candidate = Tree;
      if (!Pass->simplify(Cfg, Candidate, Candidate.root())) {
        continue;
      }
      ControlFlowStructureCounter After =
          ControlFlowStructureCounter::collect(Candidate);
      const bool GotosOk =
          Pass->requiresFewerGotos() ? strictlyFewerGotos(Before, After)
                                     : !strictlyFewerGotos(After, Before);
      if (!GotosOk || !improvesRelativeStructuringQuality(Before, After)) {
        ++Counters.RejectedByQuality;
        continue;
      }
      Tree = std::move(Candidate);
      AnyCommitted = true;
      IterationChanged = true;
    }
    if (!IterationChanged) {
      break;
    }
  }

  Counters.dump();
  return AnyCommitted;
}

} // namespace notdec::backend::structuring
