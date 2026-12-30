#include "notdec-backends/Structuring/RegionSimplifier.h"

#include "notdec-backends/Structuring/StructuringQuality.h"

#include <algorithm>
#include <cstdio>
#include <cstdlib>
#include <map>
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
  // Cross-outer-If tail chain guards (interior block entry / branch).
  std::size_t TailInteriorEntry = 0;
  std::size_t TailInteriorBranch = 0;
  std::size_t Rewritten = 0;
  // GotoSimplifier.
  std::size_t RedundantGotos = 0;
  std::size_t SwitchDefaultFallthroughs = 0;
  // InfiniteLoopBreakSimplifier.
  std::set<NodeId> LoopBreakCounted;
  std::size_t LoopBreakCandidates = 0;
  std::size_t LoopBreakBlocked = 0;
  std::size_t LoopBreakRewritten = 0;
  // ExitDuplicator (counted once per node like the If candidates).
  std::set<NodeId> ExitCounted;
  std::size_t ExitCandidates = 0;
  std::size_t ExitNotStraight = 0;
  std::size_t ExitNotTerminal = 0;
  std::size_t ExitTooLarge = 0;
  std::size_t ExitTodo = 0;
  std::size_t ExitSideEffect = 0;
  std::size_t ExitCopied = 0;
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
                 "tail-not-to-target=%zu tail-too-large=%zu "
                 "tail-interior-entry=%zu tail-interior-branch=%zu "
                 "rewritten=%zu "
                 "redundant-gotos=%zu switch-default-fallthroughs=%zu "
                 "loop-break-candidates=%zu loop-break-blocked=%zu "
                 "loop-break-rewritten=%zu "
                 "exit-candidates=%zu exit-copied=%zu "
                 "exit-not-straight=%zu exit-not-terminal=%zu "
                 "exit-too-large=%zu exit-todo=%zu exit-side-effect=%zu "
                 "empty-nodes=%zu "
                 "rejected-quality=%zu\n",
                 GotoBranches, TailMissing, TailNotLinear, TailSharedEntry,
                 TailNotFallingToTarget, TailTooLarge, TailInteriorEntry,
                 TailInteriorBranch, Rewritten, RedundantGotos,
                 SwitchDefaultFallthroughs, LoopBreakCandidates,
                 LoopBreakBlocked, LoopBreakRewritten, ExitCandidates,
                 ExitCopied, ExitNotStraight,
                 ExitNotTerminal, ExitTooLarge, ExitTodo, ExitSideEffect,
                 EmptyNodes, RejectedByQuality);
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
                           const std::vector<NodeId> &Parents, NodeId Id,
                           bool *CrossedSwitchDefault = nullptr) {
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
    if (Parent->Kind == StructuredNodeKind::Switch) {
      // C places default last in the switch body and Solidity lowers a switch
      // to an if/else chain with default as the last else, so the end of the
      // Default arm falls out to whatever renders after the switch.  Ordinary
      // cases fall through to the next case instead, and fallback Children
      // switches do not have a semantic Default slot; never cross those.
      const bool FromDefault = Parent->Children.empty() &&
                               Parent->Default != InvalidNodeId &&
                               Parent->Default == Current;
      if (!FromDefault) {
        return InvalidNodeId;
      }
      // A StructuredCase sharing the Default body or target (C backends that
      // merge identical BodyKey renders, or Phoenix reusing one NodeId) makes
      // the Default slot not a private tail: the ordinary case's trailing goto
      // must stay, or C would fall into the shared body from that case.
      for (const StructuredSwitchCase &Case : Parent->StructuredCases) {
        if (Case.Body == Parent->Default ||
            (Parent->DefaultTarget != InvalidBlockId &&
             Case.Target == Parent->DefaultTarget)) {
          return InvalidNodeId;
        }
      }
      if (CrossedSwitchDefault != nullptr) {
        *CrossedSwitchDefault = true;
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
  // level by level up the ancestor chain.  When the If ends the Then/Else arm
  // of an enclosing If at the end of a Sequence, control also falls out of
  // that arm to the siblings after the enclosing If; keep climbing through
  // Sequence and If only (loops and switches are never transparent).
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
    if (ParentNode == nullptr) {
      break;
    }
    if (ParentNode->Kind == StructuredNodeKind::If) {
      const bool FromThen = !ParentNode->Children.empty()
                                ? ParentNode->Children.back() == Current
                                : ParentNode->Then == Current;
      const bool FromElse =
          ParentNode->Children.empty() && ParentNode->Else == Current;
      if (!FromThen && !FromElse) {
        break;
      }
      Current = Parent;
      continue;
    }
    if (ParentNode->Kind != StructuredNodeKind::Sequence) {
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

  // Crossing an enclosing If means another path (for example the enclosing
  // Else falling through) can enter the tail in the middle, not just at its
  // entry.  Moving the whole tail into the nested branch would then skip the
  // prefix on that other path.  Require the tail to be a private straight
  // chain: every interior block has exactly its predecessor as sole
  // predecessor, and every non-last block is non-terminal with exactly the
  // next block as sole successor.
  for (std::size_t I = 1; I < Blocks.size(); ++I) {
    const std::vector<BlockId> Predecessors = Cfg.predecessorsOf(Blocks[I]);
    if (Predecessors.size() != 1 || Predecessors.front() != Blocks[I - 1]) {
      if (FirstVisit) {
        ++Counters.TailInteriorEntry;
      }
      return false;
    }
  }
  for (std::size_t I = 0; I + 1 < Blocks.size(); ++I) {
    const std::vector<BlockId> Successors = Cfg.successorsOf(Blocks[I]);
    if (blockEndsControlFlow(Cfg, Blocks[I]) || Successors.size() != 1 ||
        Successors.front() != Blocks[I + 1]) {
      if (FirstVisit) {
        ++Counters.TailInteriorBranch;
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
    // Toggle the outer negation so both legacy single-payload conditions and
    // composed StructuredCondition trees flip together.
    negateStructuredNodeCondition(Rewritten);
  }

  ++Counters.Rewritten;
  return true;
}

// --- ExitDuplicator ---------------------------------------------------------

// Budgets for copying one exit region.  A guard that reverts carries a copy of
// the exit instead of a goto, so the copy has to stay small enough not to bloat
// the body (the tree-level counterpart of angr's ReturnDuplicator budget).
constexpr std::size_t MaxExitStatements = 8;
// A terminal exit block can name several helpers in one rendered statement (a
// revert with an ABI-encoded string, for instance).  Copying a call site is not
// free: the Solidity backend partitions outlined helpers per call site, so a
// copy can add or re-partition helper definitions.  The budget keeps that
// bounded; anything larger is refused.
constexpr std::size_t MaxExitCalls = 16;

void collectLabelNodes(const StructuredTree &Tree, NodeId Id,
                       std::map<BlockId, NodeId> &Labels) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return;
  }
  if (Node->Kind == StructuredNodeKind::Label &&
      Labels.count(Node->Block) == 0) {
    Labels[Node->Block] = Id;
  }
  std::vector<NodeId> Children;
  nodeChildren(*Node, Children);
  for (NodeId Child : Children) {
    collectLabelNodes(Tree, Child, Labels);
  }
}

// Deep copy of a straight-line subtree.  Only the Children slot is copied: exit
// regions are labels, blocks and the Sequence wrappers around them.  A node
// with a semantic arm is refused rather than silently losing control flow.
NodeId copyStraightLineSubtree(StructuredTree &Tree, NodeId Id) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return InvalidNodeId;
  }
  if (Node->Then != InvalidNodeId || Node->Else != InvalidNodeId ||
      Node->Body != InvalidNodeId || Node->Default != InvalidNodeId ||
      !Node->StructuredCases.empty()) {
    return InvalidNodeId;
  }
  StructuredNode Copy = *Node;
  const std::vector<NodeId> Children = Copy.Children;
  Copy.Children.clear();
  for (NodeId Child : Children) {
    const NodeId ChildCopy = copyStraightLineSubtree(Tree, Child);
    if (ChildCopy == InvalidNodeId) {
      return InvalidNodeId;
    }
    Copy.Children.push_back(ChildCopy);
  }
  return Tree.addNode(std::move(Copy));
}

struct ExitRunStats {
  std::size_t Statements = 0;
  std::size_t Calls = 0;
};

// Appends one straight-line subtree to the region.  Done is set when the region
// reached a terminal block, which is what makes the copy safe: the copy never
// falls through into the code after the original exit.
bool appendExitRun(const StructuredCFG &Cfg, const StructuredTree &Tree,
                   NodeId Id, std::vector<NodeId> &Run, ExitRunStats &Stats,
                   bool &Done) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  switch (Node->Kind) {
  case StructuredNodeKind::Label:
    Run.push_back(Id);
    return true;
  case StructuredNodeKind::BasicBlock:
    Run.push_back(Id);
    Stats.Statements += Node->Statements.size();
    if (const CFGBlock *Block = Cfg.getBlock(Node->Block)) {
      Stats.Calls += Block->CallCount;
    }
    Done = blockEndsControlFlow(Cfg, Node->Block);
    return true;
  case StructuredNodeKind::Sequence:
    for (NodeId Child : Node->Children) {
      if (!appendExitRun(Cfg, Tree, Child, Run, Stats, Done)) {
        return false;
      }
      if (Done) {
        return true;
      }
    }
    return true;
  default:
    return false;
  }
}

// ExitDuplicator: a guard whose arm jumps to a small terminal exit region can
// carry a copy of that region instead, which removes the goto without moving
// any code.  Only one of the two paths ever runs, and the region cannot fall
// through because it ends in a terminal block.
bool tryDuplicateExit(const StructuredCFG &Cfg, StructuredTree &Tree, NodeId Id,
                      const std::vector<NodeId> &Parents,
                      const std::map<BlockId, NodeId> &Labels,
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
  const StructuredNode *Goto = Tree.getNode(GotoNode);
  if (Goto == nullptr || Goto->Target == InvalidBlockId) {
    return false;
  }
  const auto LabelIt = Labels.find(Goto->Target);
  if (LabelIt == Labels.end()) {
    return false;
  }
  if (Counters.ExitCounted.insert(Id).second) {
    ++Counters.ExitCandidates;
  }

  std::vector<NodeId> Run;
  ExitRunStats Stats;
  bool Done = false;
  NodeId Current = LabelIt->second;
  while (!Done) {
    if (!appendExitRun(Cfg, Tree, Current, Run, Stats, Done)) {
      if (simplifyDebugEnabled()) {
        const StructuredNode *Bad = Tree.getNode(Current);
        std::fprintf(stderr,
                     "[simplify-exit] target=%u not-straight node=%u kind=%u "
                     "block=%u\n",
                     static_cast<unsigned>(Goto->Target),
                     static_cast<unsigned>(Current),
                     Bad == nullptr ? 999u : static_cast<unsigned>(Bad->Kind),
                     Bad == nullptr ? 999u : static_cast<unsigned>(Bad->Block));
      }
      ++Counters.ExitNotStraight;
      return false;
    }
    if (Done) {
      break;
    }
    Current = nextRenderedSibling(Tree, Parents, Current);
    if (Current == InvalidNodeId) {
      ++Counters.ExitNotTerminal;
      return false;
    }
  }
  if (Stats.Statements > MaxExitStatements || Stats.Calls > MaxExitCalls) {
    if (simplifyDebugEnabled()) {
      std::fprintf(stderr,
                   "[simplify-exit] target=%u too-large statements=%zu calls=%zu\n",
                   static_cast<unsigned>(Goto->Target), Stats.Statements,
                   Stats.Calls);
    }
    ++Counters.ExitTooLarge;
    return false;
  }

  // A copy must not duplicate a recovery gap: the compile ratchet counts TODO
  // occurrences in the rendered text, so copying a placeholder would inflate
  // the counter without recovering anything.
  for (NodeId Node : Run) {
    const StructuredNode *RunNode = Tree.getNode(Node);
    if (RunNode == nullptr) {
      ++Counters.ExitNotStraight;
      return false;
    }
    for (PayloadRef Ref : RunNode->Statements) {
      if (Cfg.payloadHasTodo(Ref)) {
        ++Counters.ExitTodo;
        return false;
      }
      if (Cfg.payloadHasSideEffect(Ref)) {
        if (simplifyDebugEnabled()) {
          std::fprintf(stderr,
                       "[simplify-exit] target=%u side-effect payload=%zu\n",
                       static_cast<unsigned>(Goto->Target),
                       static_cast<std::size_t>(Ref.Id));
        }
        ++Counters.ExitSideEffect;
        return false;
      }
    }
  }

  std::vector<NodeId> Copies;
  Copies.reserve(Run.size());
  for (NodeId Node : Run) {
    const NodeId Copy = copyStraightLineSubtree(Tree, Node);
    if (Copy == InvalidNodeId) {
      ++Counters.ExitNotStraight;
      return false;
    }
    Copies.push_back(Copy);
  }

  StructuredNode Arm;
  Arm.Kind = StructuredNodeKind::Sequence;
  Arm.Children = std::move(Copies);
  const NodeId ArmId = Tree.addNode(std::move(Arm));

  // The goto was taken exactly when the arm was taken, so the condition stays
  // as it is and only the arm content changes.
  StructuredNode &Rewritten = Tree.nodes()[Id];
  Rewritten.Then = ArmId;
  Rewritten.Else = InvalidNodeId;
  Rewritten.Children.clear();
  if (!GotoInThen) {
    // Toggle the outer negation so both legacy single-payload conditions and
    // composed StructuredCondition trees flip together.
    negateStructuredNodeCondition(Rewritten);
  }
  ++Counters.ExitCopied;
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
  bool CrossedSwitchDefault = false;
  const NodeId Next =
      nextRenderedSibling(Tree, Parents, Id, &CrossedSwitchDefault);
  if (Next == InvalidNodeId || !startsWithLabel(Tree, Next, Node->Target)) {
    return false;
  }
  if (!detachFromSequence(Tree, Id, Parents)) {
    // A switch Default arm can be the Goto directly instead of a Sequence.
    // Replace it with an empty Sequence so the Switch keeps its Default slot
    // (analyzeBodyCompletion stays conservative) and the renderer emits an
    // empty default that naturally falls through after the switch.
    const NodeId ParentId =
        Parents.size() > Id ? Parents[Id] : InvalidNodeId;
    StructuredNode *Parent = mutableNode(Tree, ParentId);
    if (Parent == nullptr || Parent->Kind != StructuredNodeKind::Switch ||
        !Parent->Children.empty() || Parent->Default != Id) {
      return false;
    }
    StructuredNode Empty;
    Empty.Kind = StructuredNodeKind::Sequence;
    Parent->Default = Tree.addNode(std::move(Empty));
  }
  ++Counters.RedundantGotos;
  if (CrossedSwitchDefault) {
    ++Counters.SwitchDefaultFallthroughs;
  }
  return true;
}

void collectGotoNodes(const StructuredTree &Tree, NodeId Id,
                      std::vector<NodeId> &Out, std::set<NodeId> &Visited) {
  if (Id == InvalidNodeId || !Visited.insert(Id).second) {
    return;
  }
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return;
  }
  if (Node->Kind == StructuredNodeKind::Goto) {
    Out.push_back(Id);
    return;
  }
  std::vector<NodeId> Children;
  nodeChildren(*Node, Children);
  for (NodeId Child : Children) {
    collectGotoNodes(Tree, Child, Out, Visited);
  }
}

// A break leaves the innermost loop or switch only.  A Goto inside a nested
// loop/switch would target the outer InfiniteLoop's follow, so rewriting it
// to break would exit the wrong scope (C also intercepts break in switch).
bool isLoopExitBreakSafe(const StructuredTree &Tree,
                         const std::vector<NodeId> &Parents, NodeId GotoId,
                         NodeId EnclosingLoop) {
  NodeId Current = GotoId;
  while (true) {
    const NodeId Parent =
        Parents.size() > Current ? Parents[Current] : InvalidNodeId;
    if (Parent == InvalidNodeId) {
      return false;
    }
    if (Parent == EnclosingLoop) {
      return true;
    }
    const StructuredNode *ParentNode = Tree.getNode(Parent);
    if (ParentNode == nullptr) {
      return false;
    }
    if (ParentNode->Kind == StructuredNodeKind::While ||
        ParentNode->Kind == StructuredNodeKind::DoWhile ||
        ParentNode->Kind == StructuredNodeKind::InfiniteLoop ||
        ParentNode->Kind == StructuredNodeKind::Switch) {
      return false;
    }
    Current = Parent;
  }
}

NodeId firstRenderedNodeId(const StructuredTree &Tree, NodeId Id) {
  while (true) {
    const StructuredNode *Node = Tree.getNode(Id);
    if (Node == nullptr || Node->Kind != StructuredNodeKind::Sequence ||
        Node->Children.empty()) {
      return Id;
    }
    Id = Node->Children.front();
  }
}

NodeId enclosingBreakableConstruct(const StructuredTree &Tree,
                                   const std::vector<NodeId> &Parents,
                                   NodeId Id) {
  NodeId Current = Id;
  while (true) {
    const NodeId Parent =
        Parents.size() > Current ? Parents[Current] : InvalidNodeId;
    if (Parent == InvalidNodeId) {
      return InvalidNodeId;
    }
    const StructuredNode *ParentNode = Tree.getNode(Parent);
    if (ParentNode == nullptr) {
      return InvalidNodeId;
    }
    if (ParentNode->Kind == StructuredNodeKind::While ||
        ParentNode->Kind == StructuredNodeKind::DoWhile ||
        ParentNode->Kind == StructuredNodeKind::InfiniteLoop ||
        ParentNode->Kind == StructuredNodeKind::Switch) {
      return Parent;
    }
    Current = Parent;
  }
}

// Renders nothing when the node is an empty Sequence or a Sequence whose
// children all render nothing.  Every other node kind renders something.
bool nodeRendersNothing(const StructuredTree &Tree, NodeId Id,
                        unsigned Depth = 0) {
  if (Depth > 16) {
    return false;
  }
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return true;
  }
  if (Node->Kind != StructuredNodeKind::Sequence) {
    return false;
  }
  for (NodeId Child : Node->Children) {
    if (!nodeRendersNothing(Tree, Child, Depth + 1)) {
      return false;
    }
  }
  return true;
}

// A Switch lowered to an if/else chain has no break scope of its own: with an
// enclosing loop present Solidity renders its trailing break as a jump out of
// that loop (InLoop == true), not past the Switch.
bool hasEnclosingLoopAncestor(const StructuredTree &Tree,
                              const std::vector<NodeId> &Parents, NodeId Id) {
  NodeId Current = Id;
  while (true) {
    const NodeId Parent =
        Parents.size() > Current ? Parents[Current] : InvalidNodeId;
    if (Parent == InvalidNodeId) {
      return false;
    }
    const StructuredNode *ParentNode = Tree.getNode(Parent);
    if (ParentNode == nullptr) {
      return false;
    }
    if (ParentNode->Kind == StructuredNodeKind::While ||
        ParentNode->Kind == StructuredNodeKind::DoWhile ||
        ParentNode->Kind == StructuredNodeKind::InfiniteLoop) {
      return true;
    }
    Current = Parent;
  }
}

// A break is the last renderable node of its Switch branch only when no
// intermediate Sequence between it and the Switch keeps a later non-empty
// sibling.  Solidity omits a non-loop break and would then run those later
// statements after the loop exits.
bool isLastRenderableInSwitchBranch(const StructuredTree &Tree,
                                    const std::vector<NodeId> &Parents,
                                    NodeId Leading, NodeId SwitchId) {
  NodeId Current = Leading;
  while (Current != SwitchId) {
    const NodeId Parent =
        Parents.size() > Current ? Parents[Current] : InvalidNodeId;
    if (Parent == InvalidNodeId) {
      return false;
    }
    if (Parent == SwitchId) {
      return true;
    }
    const StructuredNode *ParentNode = Tree.getNode(Parent);
    if (ParentNode == nullptr) {
      return false;
    }
    if (ParentNode->Kind == StructuredNodeKind::Sequence) {
      auto It = std::find(ParentNode->Children.begin(),
                          ParentNode->Children.end(), Current);
      if (It == ParentNode->Children.end()) {
        return false;
      }
      for (++It; It != ParentNode->Children.end(); ++It) {
        if (!nodeRendersNothing(Tree, *It)) {
          return false;
        }
      }
    }
    Current = Parent;
  }
  return true;
}

// The label right after an InfiniteLoop is the one control reaches after the
// loop exits.  An unconditional Break directly after the loop (for example a
// Switch case's trailing break, which also exits the switch) still leads to
// the label after that enclosing construct, so follow it.  This is why 0114 /
// 0726 loops inside a switch arm can use break: the existing switch break then
// carries control to the label after the switch.  Do not let this bypass an
// ordinary case fallthrough: only an explicit trailing break is followed.
NodeId nextRenderedSiblingAfterLoopExit(const StructuredTree &Tree,
                                        const std::vector<NodeId> &Parents,
                                        NodeId Id, unsigned Depth = 0) {
  if (Depth > 16) {
    return InvalidNodeId;
  }
  const NodeId Next = nextRenderedSibling(Tree, Parents, Id);
  if (Next == InvalidNodeId) {
    return InvalidNodeId;
  }
  const NodeId Leading = firstRenderedNodeId(Tree, Next);
  const StructuredNode *LeadingNode = Tree.getNode(Leading);
  if (LeadingNode == nullptr ||
      LeadingNode->Kind != StructuredNodeKind::Break ||
      LeadingNode->Target != InvalidBlockId) {
    return Next;
  }
  const NodeId Construct =
      enclosingBreakableConstruct(Tree, Parents, Leading);
  if (Construct == InvalidNodeId) {
    return InvalidNodeId;
  }
  const StructuredNode *ConstructNode = Tree.getNode(Construct);
  if (ConstructNode != nullptr &&
      ConstructNode->Kind == StructuredNodeKind::Switch) {
    if (hasEnclosingLoopAncestor(Tree, Parents, Construct) ||
        !isLastRenderableInSwitchBranch(Tree, Parents, Leading, Construct)) {
      return InvalidNodeId;
    }
  }
  return nextRenderedSiblingAfterLoopExit(Tree, Parents, Construct,
                                          Depth + 1);
}

// InfiniteLoopBreakSimplifier: a Goto in an InfiniteLoop body that targets the
// label rendered immediately after the loop is the loop's exit edge, so it can
// render as break instead.  Only If/Sequence may sit between the Goto and the
// loop; an inner loop or switch would capture break.
bool tryRewriteInfiniteLoopExits(StructuredTree &Tree, NodeId Id,
                                 const std::vector<NodeId> &Parents,
                                 SimplifyCounters &Counters) {
  const StructuredNode *LoopNode = Tree.getNode(Id);
  if (LoopNode == nullptr ||
      LoopNode->Kind != StructuredNodeKind::InfiniteLoop) {
    return false;
  }
  const NodeId Next = nextRenderedSiblingAfterLoopExit(Tree, Parents, Id);
  if (Next == InvalidNodeId) {
    return false;
  }
  std::vector<NodeId> Gotos;
  std::set<NodeId> Visited;
  collectGotoNodes(Tree, Id, Gotos, Visited);
  bool Changed = false;
  for (NodeId GotoId : Gotos) {
    const StructuredNode *Goto = Tree.getNode(GotoId);
    if (Goto == nullptr || Goto->Kind != StructuredNodeKind::Goto ||
        Goto->Target == InvalidBlockId) {
      continue;
    }
    if (!startsWithLabel(Tree, Next, Goto->Target)) {
      continue;
    }
    const bool FirstVisit = Counters.LoopBreakCounted.insert(GotoId).second;
    if (FirstVisit) {
      ++Counters.LoopBreakCandidates;
    }
    if (!isLoopExitBreakSafe(Tree, Parents, GotoId, Id)) {
      if (FirstVisit) {
        ++Counters.LoopBreakBlocked;
      }
      continue;
    }
    StructuredNode *MutableGoto = mutableNode(Tree, GotoId);
    MutableGoto->Kind = StructuredNodeKind::Break;
    MutableGoto->Target = InvalidBlockId;
    if (FirstVisit) {
      ++Counters.LoopBreakRewritten;
    }
    Changed = true;
  }
  return Changed;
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

class ExitDuplicator final : public RegionSimplifier {
public:
  explicit ExitDuplicator(SimplifyCounters &Counters) : Counters(Counters) {}

  const char *name() const override { return "ExitDuplicator"; }

  bool simplify(StructuredCFG &Cfg, StructuredTree &Tree,
                NodeId Root) override {
    std::map<BlockId, NodeId> Labels;
    collectLabelNodes(Tree, Root, Labels);
    return runRewriteRounds(
        Tree, Root, [&](StructuredTree &Mutable, NodeId Id,
                        const std::vector<NodeId> &Parents) {
          return tryDuplicateExit(Cfg, Mutable, Id, Parents, Labels, Counters);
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

class InfiniteLoopBreakSimplifier final : public RegionSimplifier {
public:
  explicit InfiniteLoopBreakSimplifier(SimplifyCounters &Counters)
      : Counters(Counters) {}

  const char *name() const override { return "InfiniteLoopBreakSimplifier"; }

  bool simplify(StructuredCFG &, StructuredTree &Tree, NodeId Root) override {
    return runRewriteRounds(
        Tree, Root, [&](StructuredTree &Mutable, NodeId Id,
                        const std::vector<NodeId> &Parents) {
          return tryRewriteInfiniteLoopExits(Mutable, Id, Parents, Counters);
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
  // Loop-exit gotos become breaks right after the cheap goto cleanup: this is
  // a pure goto->break rewrite (no code motion), so it should run before the
  // branch-tail mover and exit duplicator take candidates from the same
  // InfiniteLoop subtree, and it keeps their goto quality checks uncontested.
  Chain.push_back(std::make_unique<InfiniteLoopBreakSimplifier>(Counters));
  Chain.push_back(std::make_unique<IfSkipTailSimplifier>(Counters));
  // The exit duplicator is not one of angr's region simplifiers: it is the
  // tree-level counterpart of the ReturnDuplicator deoptimization pass, which
  // runs before structuring in angr.  Here the tree is the only place the
  // guard/goto shape can still be rewritten, so it runs after the cheap
  // rewrites (R1 moves code, this one copies).
  Chain.push_back(std::make_unique<ExitDuplicator>(Counters));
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
