#include "notdec-backends/Structuring/PhoenixStructurer.h"

#include "notdec-backends/Structuring/MutableRegionGraph.h"
#include "notdec-backends/Structuring/RecursiveStructurer.h"
#include "notdec-backends/Structuring/RegionIdentifier.h"

#include "llvm/ADT/DenseMap.h"
#include "llvm/ADT/DenseSet.h"
#include "llvm/Support/raw_ostream.h"

#include <algorithm>
#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <limits>
#include <map>
#include <optional>
#include <set>
#include <string>
#include <vector>

namespace notdec::backend::structuring {

namespace {

// The structuring layer has no other dump facility: without this trace the only
// way to see why the output degraded to gotos is to read the rendered
// "// block_N"/"// goto block_N" comments.  NOTDEC_STRUCT_DEBUG=1 prints every
// successful reduction and the edge lastResortRefinement consumes.
bool structDebugEnabled() {
  static const bool Enabled = []() {
    const char *Value = std::getenv("NOTDEC_STRUCT_DEBUG");
    return Value != nullptr && Value[0] != '\0' && std::strcmp(Value, "0") != 0;
  }();
  return Enabled;
}

std::string blockListText(const MutableRegionGraph &Graph, GraphNodeId Id) {
  const MutableRegionNode *Node = Graph.getNode(Id);
  if (Node == nullptr) {
    return "?";
  }
  std::string Text = "{";
  for (std::size_t I = 0; I < Node->Blocks.size(); ++I) {
    if (I != 0) {
      Text += ",";
    }
    Text += std::to_string(Node->Blocks[I]);
  }
  Text += "}";
  return Text;
}

void dumpRegionGraph(const StructuredCFG &Cfg, const MutableRegionGraph &Graph,
                     const Region &R, const char *Stage) {
  if (!structDebugEnabled()) {
    return;
  }
  llvm::errs() << "[struct-cfg] " << Stage << " region head=" << R.Head
               << " kind=" << static_cast<int>(R.Kind)
               << " nodes=" << Graph.activeNodes().size() << "\n";
  for (GraphNodeId Id : Graph.activeNodes()) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    if (Node == nullptr) {
      continue;
    }
    llvm::errs() << "  node " << Id << " blocks=" << blockListText(Graph, Id)
                 << " root=" << Node->StructuredRoot
                 << " tblock=" << Node->TailBlock << " preds=";
    for (GraphNodeId P : Node->Preds) {
      llvm::errs() << blockListText(Graph, P) << " ";
    }
    llvm::errs() << "succs=";
    for (GraphNodeId S : Node->Succs) {
      llvm::errs() << blockListText(Graph, S) << " ";
    }
    const CFGBlock *Tail =
        Node->Blocks.empty() ? nullptr : Cfg.getBlock(Node->Blocks.back());
    if (Tail != nullptr) {
      llvm::errs() << "tail=" << Tail->Id << " term="
                   << static_cast<int>(Tail->Terminator) << " cfgsucc=";
      for (BlockId S : Tail->Successors) {
        llvm::errs() << S << " ";
      }
    }
    llvm::errs() << "\n";
  }
}

StructuredNode makeControlTransfer(BlockId Target, VirtualEdgeKind Kind) {
  StructuredNode Node;
  Node.Target = Target;
  switch (Kind) {
  case VirtualEdgeKind::Goto:
    Node.Kind = StructuredNodeKind::Goto;
    break;
  case VirtualEdgeKind::Break:
    Node.Kind = StructuredNodeKind::Break;
    break;
  case VirtualEdgeKind::Continue:
    Node.Kind = StructuredNodeKind::Continue;
    break;
  }
  return Node;
}

// Tag a synthetic Goto exit produced by edge virtualization so cleanup can
// drop it when its target renders immediately after the enclosing node.
StructuredNode makeSyntheticExitTransfer(BlockId Target,
                                         VirtualEdgeKind Kind) {
  StructuredNode Node = makeControlTransfer(Target, Kind);
  Node.IsSyntheticExitTransfer = Kind == VirtualEdgeKind::Goto;
  return Node;
}

StructuredNode makeBreak() {
  StructuredNode Node;
  Node.Kind = StructuredNodeKind::Break;
  return Node;
}

bool isNodeKind(const StructuredTree &Tree, NodeId Id, StructuredNodeKind Kind) {
  const StructuredNode *Node = Tree.getNode(Id);
  return Node != nullptr && Node->Kind == Kind;
}

void dropGotoIntoFollowingNode(StructuredNode &Node,
                               StructuredTree &Tree);
NodeId rewriteTrailingGotoToBreak(StructuredTree &Tree, NodeId Id,
                                  BlockId Target, bool &Changed);
// Two return blocks have identical semantics only when both terminate with
// Return and either share the same body block (copied/synthetic blocks) or
// carry the same non-empty statement payload sequence.  Empty bodies on
// distinct blocks and Return-vs-Unreachable pairs must never be merged.
bool hasIdenticalReturnBlockSemantics(const StructuredCFG &Cfg, BlockId LhsId,
                                      BlockId RhsId) {
  if (LhsId == InvalidBlockId || RhsId == InvalidBlockId) {
    return false;
  }
  const CFGBlock *Lhs = Cfg.getBlock(LhsId);
  const CFGBlock *Rhs = Cfg.getBlock(RhsId);
  if (Lhs == nullptr || Rhs == nullptr ||
      Lhs->Terminator != TerminatorKind::Return ||
      Rhs->Terminator != TerminatorKind::Return) {
    return false;
  }
  const CFGBlock *LhsBody = Cfg.getBodyBlock(LhsId);
  const CFGBlock *RhsBody = Cfg.getBodyBlock(RhsId);
  if (LhsBody == nullptr || RhsBody == nullptr) {
    return false;
  }
  if (LhsBody->Id == RhsBody->Id) {
    return true;
  }
  if (LhsBody->Statements.empty() ||
      LhsBody->Statements.size() != RhsBody->Statements.size()) {
    return false;
  }
  for (std::size_t I = 0; I < LhsBody->Statements.size(); ++I) {
    if (!Cfg.samePayloadSemantics(LhsBody->Statements[I],
                                  RhsBody->Statements[I])) {
      return false;
    }
  }
  return true;
}

// A targeted Break whose terminal Return target has the same body as the
// enclosing loop's break target can use the normal loop break instead of
// rendering an explicit targeted exit.
NodeId normalizeLoopBreakTargets(const StructuredCFG &Cfg,
                                 StructuredTree &Tree, NodeId Id,
                                 BlockId LoopBreakTarget) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return Id;
  }
  const bool IsLoop = Node->Kind == StructuredNodeKind::While ||
                      Node->Kind == StructuredNodeKind::DoWhile ||
                      Node->Kind == StructuredNodeKind::InfiniteLoop;
  const bool IsSwitch = Node->Kind == StructuredNodeKind::Switch;
  // break inside a switch targets the switch, and break inside a loop targets
  // that loop unconditionally (even when its BreakTarget is unset).  Only
  // other nodes inherit the enclosing loop's break target.
  BlockId NextBreakTarget = LoopBreakTarget;
  if (IsSwitch) {
    NextBreakTarget = InvalidBlockId;
  } else if (IsLoop) {
    NextBreakTarget = Node->BreakTarget;
  }
  if (Node->Kind == StructuredNodeKind::Break &&
      Node->Target != InvalidBlockId && NextBreakTarget != InvalidBlockId &&
      Node->Target != NextBreakTarget) {
    if (hasIdenticalReturnBlockSemantics(Cfg, Node->Target,
                                         NextBreakTarget)) {
      StructuredNode Copy = *Node;
      Copy.Target = NextBreakTarget;
      return Tree.addNode(std::move(Copy));
    }
  }
  StructuredNode Copy = *Node;
  bool LocalChanged = false;
  for (NodeId &Child : Copy.Children) {
    NodeId NewChild =
        normalizeLoopBreakTargets(Cfg, Tree, Child, NextBreakTarget);
    if (NewChild != Child) {
      Child = NewChild;
      LocalChanged = true;
    }
  }
  for (StructuredSwitchCase &Case : Copy.StructuredCases) {
    NodeId NewBody =
        normalizeLoopBreakTargets(Cfg, Tree, Case.Body, NextBreakTarget);
    if (NewBody != Case.Body) {
      Case.Body = NewBody;
      LocalChanged = true;
    }
  }
  for (NodeId *Slot : {&Copy.Then, &Copy.Else, &Copy.Body, &Copy.Default}) {
    if (*Slot == InvalidNodeId) continue;
    NodeId NewChild =
        normalizeLoopBreakTargets(Cfg, Tree, *Slot, NextBreakTarget);
    if (NewChild != *Slot) {
      *Slot = NewChild;
      LocalChanged = true;
    }
  }
  if (!LocalChanged) {
    return Id;
  }
  return Tree.addNode(std::move(Copy));
}


void cleanupStructuredGotos(const StructuredCFG &Cfg, StructuredTree &Tree,
                            NodeId Id);
bool gotoTargetDeep(const StructuredTree &Tree, NodeId Id, BlockId &Target);
bool endsWithUnconditionalRenderedTransfer(const StructuredTree &Tree,
                                           NodeId Id);
NodeId dropIfGotoToFollowingBranch(StructuredTree &Tree, NodeId IfId,
                                   BlockId NextEntry);
void collectGotoTargets(const StructuredTree &Tree, NodeId Id,
                        std::set<BlockId> &Targets);
void syncVirtualEdgesToOverlay(const MutableRegionGraph &Graph,
                               RegionOverlay &Overlay);
bool nodeTreeContainsKind(const StructuredTree &Tree, NodeId Id,
                          StructuredNodeKind Kind);
void appendSourceBody(const StructuredCFG &Cfg, const MutableRegionNode &Source,
                      StructuredNode &Sequence, StructuredTree &Tree);
bool nodeTreeRendersBranchAt(const StructuredTree &Tree, NodeId Id,
                             BlockId Block);
bool nodeTreeContainsBlock(const StructuredTree &Tree, NodeId Id, BlockId Block);
bool nodeTreeContainsControlAtBlock(const StructuredTree &Tree, NodeId Id,
                                    BlockId Block);
bool nodeTreeTransfersToBlockOutsideLoops(
    const StructuredTree &Tree, NodeId Id, BlockId Block,
    const StructuredNode *OuterLoopCtx = nullptr);
bool sourceContainsStructuredSwitch(const MutableRegionNode &Source,
                                    const StructuredTree &Tree);
bool structuredSwitchRendersTarget(const StructuredTree &Tree, NodeId Id,
                                   BlockId TailId, BlockId Target);
bool isStructuredLoopKind(StructuredNodeKind Kind);
bool startsWithStructuredLoop(const StructuredTree &Tree, NodeId Id);
NodeId rewriteStructuredSourceTargetTransfer(StructuredTree &Tree,
                                             NodeId SourceRoot,
                                             BlockId Target,
                                             VirtualEdgeKind Kind);
GraphNodeId collapseNodesAndSyncOverlay(const StructuredCFG &Cfg,
                                        MutableRegionGraph &Graph,
                                        RegionOverlay *Overlay,
                                        const std::vector<GraphNodeId> &Members,
                                        BlockId RepresentativeBlock,
                                        NodeId StructuredRoot,
                                        bool SelfLoop = true,
                                        bool DropRefinementMarks = false,
                                        std::optional<OverlayNodeKey>
                                            AbsorbedSuccessor = std::nullopt,
                                        BlockId PreferredTail = InvalidBlockId);

bool foldTrailingContinueBreakIfToDoWhile(StructuredNode &LoopNode,
                                          StructuredTree &Tree) {
  if (LoopNode.Kind != StructuredNodeKind::InfiniteLoop ||
      LoopNode.Body == InvalidNodeId) {
    return false;
  }
  const StructuredNode *Body = Tree.getNode(LoopNode.Body);
  if (Body == nullptr || Body->Kind != StructuredNodeKind::Sequence ||
      Body->Children.empty()) {
    return false;
  }

  NodeId TailId = Body->Children.back();
  bool HasTrailingBreak = false;
  if (isNodeKind(Tree, TailId, StructuredNodeKind::Break) &&
      Body->Children.size() >= 2) {
    HasTrailingBreak = true;
    TailId = Body->Children[Body->Children.size() - 2];
  }
  const StructuredNode *Tail = Tree.getNode(TailId);
  if (Tail == nullptr || Tail->Kind != StructuredNodeKind::If ||
      Tail->Then == InvalidNodeId) {
    return false;
  }

  bool ThenContinue = isNodeKind(Tree, Tail->Then, StructuredNodeKind::Continue);
  bool ElseContinue = Tail->Else != InvalidNodeId &&
                      isNodeKind(Tree, Tail->Else, StructuredNodeKind::Continue);
  bool ThenBreak = isNodeKind(Tree, Tail->Then, StructuredNodeKind::Break);
  bool ElseBreak = Tail->Else != InvalidNodeId &&
                   isNodeKind(Tree, Tail->Else, StructuredNodeKind::Break);
  if (Tail->Else == InvalidNodeId && HasTrailingBreak) {
    ElseBreak = true;
  }
  if (!((ThenContinue && ElseBreak) || (ElseContinue && ThenBreak))) {
    return false;
  }

  StructuredNode NewBody = *Body;
  NewBody.Children.pop_back();
  if (HasTrailingBreak) {
    NewBody.Children.pop_back();
  }
  dropGotoIntoFollowingNode(NewBody, Tree);
  LoopNode.Kind = StructuredNodeKind::DoWhile;
  LoopNode.Block = Tail->Block;
  LoopNode.Condition = Tail->Condition;
  LoopNode.ConditionTree = Tail->ConditionTree;
  LoopNode.ConditionNegated = Tail->ConditionNegated ^ ElseContinue;
  LoopNode.Body = Tree.addNode(std::move(NewBody));
  return true;
}

bool isTerminalBlock(const StructuredCFG &Cfg, BlockId Target);
bool allSuccessorsAreTerminal(const StructuredCFG &Cfg, const Region &R);

BlockId graphNodeEntryBlock(const MutableRegionGraph &Graph, GraphNodeId Id) {
  const MutableRegionNode *Node = Graph.getNode(Id);
  return Node == nullptr || Node->Blocks.empty() ? InvalidBlockId
                                                 : Node->Blocks.front();
}

void appendBlockLabel(BlockId Id, StructuredNode &Sequence,
                      StructuredTree &Tree) {
  StructuredNode Label;
  Label.Kind = StructuredNodeKind::Label;
  Label.Block = Id;
  Sequence.Children.push_back(Tree.addNode(std::move(Label)));
}

void appendBlockBody(const StructuredCFG &Cfg, BlockId Id,
                     StructuredNode &Sequence, StructuredTree &Tree) {
  const CFGBlock *Block = Cfg.getBlock(Id);
  if (Block == nullptr) {
    return;
  }
  const CFGBlock *BodyBlock = Cfg.getBodyBlock(Id);
  if (BodyBlock == nullptr) {
    BodyBlock = Block;
  }

  StructuredNode Body;
  Body.Kind = StructuredNodeKind::BasicBlock;
  Body.Block = Block->Id;
  Body.Statements = BodyBlock->Statements;
  Sequence.Children.push_back(Tree.addNode(std::move(Body)));

  const CFGBlock *SyntheticBlock = Cfg.getBlock(Id);
  if (SyntheticBlock != nullptr &&
      SyntheticBlock->Origin == CFGBlockOrigin::Synthetic &&
      SyntheticBlock->CopyKind == CFGBlockCopyKind::SyntheticGoto) {
    // Deoptimization passes can redirect a synthetic goto edge to a copied
    // block without updating SyntheticTarget. Follow the live successor edge
    // when present; otherwise fall back to SyntheticTarget. Never emit a goto
    // to a block that no longer exists in the CFG, since no label node can be
    // rendered for it.
    BlockId GotoTarget = SyntheticBlock->SyntheticTarget;
    if (!SyntheticBlock->Successors.empty()) {
      BlockId Succ = SyntheticBlock->Successors.front();
      if (Cfg.getBlock(Succ) != nullptr) {
        GotoTarget = Succ;
      }
    }
    if (Cfg.getBlock(GotoTarget) != nullptr) {
      StructuredNode Goto;
      Goto.Kind = StructuredNodeKind::Goto;
      Goto.Target = GotoTarget;
      Sequence.Children.push_back(Tree.addNode(std::move(Goto)));
    }
  }
}

NodeId buildLinearNode(const StructuredCFG &Cfg,
                       const std::vector<BlockId> &Blocks,
                       StructuredTree &Tree) {
  StructuredNode Sequence;
  Sequence.Kind = StructuredNodeKind::Sequence;
  for (BlockId Block : Blocks) {
    appendBlockLabel(Block, Sequence, Tree);
    appendBlockBody(Cfg, Block, Sequence, Tree);
  }
  if (!Blocks.empty()) {
    const CFGBlock *Tail = Cfg.getBlock(Blocks.back());
    if (Tail != nullptr &&
        (Tail->Terminator == TerminatorKind::Return ||
         Tail->Terminator == TerminatorKind::Unreachable)) {
      StructuredNode Terminal;
      Terminal.Kind = Tail->Terminator == TerminatorKind::Return
                          ? StructuredNodeKind::Return
                          : StructuredNodeKind::Unreachable;
      Sequence.Children.push_back(Tree.addNode(std::move(Terminal)));
    }
  }
  return Tree.addNode(std::move(Sequence));
}

void appendRegionNode(const StructuredCFG &Cfg, const MutableRegionNode &Node,
                      StructuredNode &Sequence, StructuredTree &Tree) {
  if (Node.StructuredRoot != InvalidNodeId) {
    Sequence.Children.push_back(Node.StructuredRoot);
    return;
  }
  if (Node.BranchCondition != nullptr) {
    for (BlockId Block : Node.Blocks) {
      appendBlockLabel(Block, Sequence, Tree);
      appendBlockBody(Cfg, Block, Sequence, Tree);
    }
    if (Node.BranchTrueTarget != InvalidBlockId &&
        Node.BranchFalseTarget != InvalidBlockId) {
      StructuredNode IfNode;
      IfNode.Kind = StructuredNodeKind::If;
      IfNode.Block =
          Node.Blocks.empty() ? InvalidBlockId : Node.Blocks.front();
      IfNode.ConditionTree = Node.BranchCondition;
      IfNode.TrueTarget = Node.BranchTrueTarget;
      IfNode.FalseTarget = Node.BranchFalseTarget;
      IfNode.Then = Tree.addNode(
          makeControlTransfer(Node.BranchTrueTarget, VirtualEdgeKind::Goto));
      IfNode.Else = Tree.addNode(
          makeControlTransfer(Node.BranchFalseTarget, VirtualEdgeKind::Goto));
      Sequence.Children.push_back(Tree.addNode(std::move(IfNode)));
    }
    return;
  }
  for (BlockId Block : Node.Blocks) {
    appendBlockLabel(Block, Sequence, Tree);
    appendBlockBody(Cfg, Block, Sequence, Tree);
  }
  BlockId TailBlock = Node.TailBlock;
  bool TailInBlocks =
      std::find(Node.Blocks.begin(), Node.Blocks.end(), TailBlock) !=
      Node.Blocks.end();
  if (TailBlock == InvalidBlockId || !TailInBlocks) {
    TailBlock = Node.Blocks.empty() ? InvalidBlockId : Node.Blocks.back();
  }
  const CFGBlock *Tail = Cfg.getBlock(TailBlock);
  if (Tail != nullptr &&
      (Tail->Terminator == TerminatorKind::Return ||
       Tail->Terminator == TerminatorKind::Unreachable)) {
    StructuredNode Terminal;
    Terminal.Kind = Tail->Terminator == TerminatorKind::Return
                        ? StructuredNodeKind::Return
                        : StructuredNodeKind::Unreachable;
    Sequence.Children.push_back(Tree.addNode(std::move(Terminal)));
  }
}

NodeId buildSequenceNode(const StructuredCFG &Cfg,
                         const std::vector<const MutableRegionNode *> &Nodes,
                         StructuredTree &Tree) {
  StructuredNode Sequence;
  Sequence.Kind = StructuredNodeKind::Sequence;
  for (const MutableRegionNode *Node : Nodes) {
    if (Node != nullptr) {
      appendRegionNode(Cfg, *Node, Sequence, Tree);
    }
  }
  return Tree.addNode(std::move(Sequence));
}

NodeId buildLoopBody(const StructuredCFG &Cfg, const MutableRegionNode &Node,
                     StructuredTree &Tree) {
  if (Node.StructuredRoot != InvalidNodeId) {
    return Node.StructuredRoot;
  }
  return buildLinearNode(Cfg, Node.Blocks, Tree);
}

bool isFallthroughTo(const StructuredCFG &Cfg, GraphNodeId FromId,
                     GraphNodeId ToId, const MutableRegionGraph &Graph) {
  const MutableRegionNode *From = Graph.getNode(FromId);
  const MutableRegionNode *To = Graph.getNode(ToId);
  if (From == nullptr || From->Blocks.empty() || To == nullptr ||
      To->Blocks.empty()) {
    return false;
  }

  const CFGBlock *Block = Cfg.getBlock(From->Blocks.back());
  return Block != nullptr && Block->Terminator == TerminatorKind::Fallthrough &&
         Block->Successors.size() == 1 && Block->Successors[0] == To->Blocks[0];
}

// reduceSequenceOnce's continuation test.  The physical fallthrough test above
// is too strict for a node produced by reduceIfOnce's terminal-arm schemas
// (patterns 4/5): those merge the terminal arm into the header node, so the
// node's last block is the terminal one even though the branch keeps exactly
// one live successor -- the implicit continuation of the "if (cond) {
// terminal }" it renders.  The caller has already checked that To's only
// predecessor is From, so appending To to From's sequence is that continuation.
// The same holds for the entry node absorbing its continuation: its blocks are
// re-homed into the merged node's StructuredRoot (which is what carries the
// hoisted declarations), so no guard on R.Head is needed here.
bool isSequenceContinuation(const StructuredCFG &Cfg, GraphNodeId FromId,
                            GraphNodeId ToId,
                            const MutableRegionGraph &Graph) {
  if (isFallthroughTo(Cfg, FromId, ToId, Graph)) {
    return true;
  }
  const MutableRegionNode *From = Graph.getNode(FromId);
  if (From == nullptr || From->Succs.size() != 1 || From->Succs[0] != ToId) {
    return false;
  }
  // Nodes produced by reduceIfOnce's terminal-arm schemas carry a
  // StructuredRoot that already renders their branch.  A raw CFG branch or
  // switch whose other successor is an external target (for example a loop
  // exit represented by a placeholder that is currently outside the graph)
  // must not be flattened into a straight-line sequence, otherwise its
  // condition is silently dropped.
  if (From->StructuredRoot != InvalidNodeId) {
    return true;
  }
  const MutableRegionNode *To = Graph.getNode(ToId);
  for (BlockId FromBlockId : From->Blocks) {
    const CFGBlock *Block = Cfg.getBlock(FromBlockId);
    if (Block == nullptr ||
        (Block->Terminator != TerminatorKind::Branch &&
         Block->Terminator != TerminatorKind::Switch) ||
        Block->Successors.size() <= 1) {
      continue;
    }
    for (BlockId Succ : Block->Successors) {
      bool InTo = To != nullptr &&
                  std::find(To->Blocks.begin(), To->Blocks.end(), Succ) !=
                      To->Blocks.end();
      bool InFrom =
          std::find(From->Blocks.begin(), From->Blocks.end(), Succ) !=
          From->Blocks.end();
      // Raw CFG nodes (StructuredRoot == InvalidNodeId) do not render branch
      // conditions in buildSequenceNode.  ExternalSuccs only records graph
      // connectivity, not a rendered condition, so it must not excuse a
      // missing successor here.  A truly virtualized edge is different: it is
      // rendered explicitly by the virtual-edge source builder.
      if (InTo || InFrom) {
        continue;
      }
      bool ViaVirtualEdge = false;
      for (const VirtualEdge &Edge : Graph.virtualEdges()) {
        if (Edge.ToBlock != Succ) {
          continue;
        }
        if (Edge.From == FromId ||
            std::find(From->Blocks.begin(), From->Blocks.end(),
                      Edge.FromBlock) != From->Blocks.end()) {
          ViaVirtualEdge = true;
          break;
        }
      }
      if (!ViaVirtualEdge) {
        return false;
      }
    }
  }
  return true;
}

bool containsBlock(const std::vector<BlockId> &Blocks, BlockId Id) {
  return std::find(Blocks.begin(), Blocks.end(), Id) != Blocks.end();
}

bool nodeIntersectsBlocks(const MutableRegionNode &Node,
                          const std::vector<BlockId> &Blocks) {
  for (BlockId Block : Node.Blocks) {
    if (containsBlock(Blocks, Block)) {
      return true;
    }
  }
  return false;
}

bool nodeContainedByBlocks(const MutableRegionNode &Node,
                           const std::vector<BlockId> &Blocks) {
  for (BlockId Block : Node.Blocks) {
    if (!containsBlock(Blocks, Block)) {
      return false;
    }
  }
  return true;
}

bool collapseCrossesNaturalLoopBoundary(
    const StructuredCFG &Cfg,
    const RegionTree &Regions, const Region &R, const MutableRegionGraph &Graph,
    const std::vector<GraphNodeId> &Members) {
  if (R.Kind != RegionKind::Root) {
    return false;
  }

  for (RegionId ChildId : R.Children) {
    const Region *Child = Regions.getRegion(ChildId);
    if (Child == nullptr || Child->Kind != RegionKind::NaturalLoop) {
      continue;
    }

    bool HasLoopMember = false;
    bool HasLoopExitMember = false;
    for (GraphNodeId Id : Members) {
      const MutableRegionNode *Node = Graph.getNode(Id);
      if (Node == nullptr) {
        continue;
      }
      bool Intersects = nodeIntersectsBlocks(*Node, Child->Blocks);
      bool Contained = nodeContainedByBlocks(*Node, Child->Blocks);
      HasLoopMember |= Intersects;
      if (!Contained) {
        for (BlockId Block : Node->Blocks) {
          if (containsBlock(Child->Successors, Block) ||
              (allSuccessorsAreTerminal(Cfg, *Child) &&
               isTerminalBlock(Cfg, Block))) {
            HasLoopExitMember = true;
          }
        }
      }
    }
    if (HasLoopMember && HasLoopExitMember) {
      return true;
    }
  }
  return false;
}

bool reduceSequenceOnce(const StructuredCFG &Cfg, MutableRegionGraph &Graph,
                        const RegionTree &Regions, const Region &R,
                        StructuredTree &Tree, RegionOverlay *Overlay) {
  for (GraphNodeId FromId : Graph.activeNodes()) {
    const MutableRegionNode *From = Graph.getNode(FromId);
    if (From == nullptr || From->Succs.size() != 1) {
      continue;
    }

    GraphNodeId ToId = From->Succs[0];
    const MutableRegionNode *To = Graph.getNode(ToId);
    if (To == nullptr || To->Preds.size() != 1 ||
        !isSequenceContinuation(Cfg, FromId, ToId, Graph)) {
      continue;
    }
    // A composed short-circuit branch is consumed by reduceIfOnce; collapsing
    // it into a linear sequence would drop its composed condition and targets.
    if (From->BranchCondition != nullptr || To->BranchCondition != nullptr) {
      continue;
    }
    // Placeholder nodes only model successors that leave this region; their
    // blocks belong to the parent region, which still renders them from its
    // own node.  Folding one into this region's root would render the same
    // block twice (e.g. a natural loop absorbing the exit block that follows
    // it once the continuation rule accepts any single live successor).
    if (To->ExternalPlaceholder) {
      continue;
    }
    if (R.Kind == RegionKind::NaturalLoop && !To->Blocks.empty() &&
        To->Blocks.front() == R.Head) {
      continue;
    }
    // Never absorb the latch back into a node that already carries the loop
    // head: that would collapse the cycle into a straight-line sequence and
    // lose the loop.  Keep the header/latch pair for the cyclic schemas.
    if (Graph.hasEdge(ToId, FromId)) {
      continue;
    }
    if (collapseCrossesNaturalLoopBoundary(Cfg, Regions, R, Graph,
                                           {FromId, ToId})) {
      continue;
    }

    std::vector<BlockId> Blocks = From->Blocks;
    Blocks.insert(Blocks.end(), To->Blocks.begin(), To->Blocks.end());
    NodeId Root = buildSequenceNode(Cfg, {From, To}, Tree);
    BlockId SequenceTail = To->TailBlock;
    if (SequenceTail == InvalidBlockId && !To->Blocks.empty()) {
      SequenceTail = To->Blocks.back();
    }
    GraphNodeId Merged = collapseNodesAndSyncOverlay(
        Cfg, Graph, Overlay, {FromId, ToId}, From->Block, Root);
    if (MutableRegionNode *MergedNode = Graph.getNode(Merged)) {
      if (SequenceTail != InvalidBlockId &&
          containsBlock(MergedNode->Blocks, SequenceTail)) {
        MergedNode->TailBlock = SequenceTail;
      }
    }
    return true;
  }
  return false;
}

struct ComposedBranchInfo {
  StructuredConditionPtr Condition;
  BlockId TrueTarget = InvalidBlockId;
  BlockId FalseTarget = InvalidBlockId;
};

bool branchInfoForNode(const StructuredCFG &Cfg,
                       const MutableRegionGraph &Graph,
                       const MutableRegionNode &Node,
                       ComposedBranchInfo &Out) {
  if (Node.ExternalPlaceholder) {
    return false;
  }
  if (Node.BranchCondition != nullptr) {
    if (Node.StructuredRoot != InvalidNodeId ||
        Node.BranchTrueTarget == InvalidBlockId ||
        Node.BranchFalseTarget == InvalidBlockId ||
        !Node.BranchCondition->isValid()) {
      return false;
    }
    Out.Condition = Node.BranchCondition;
    Out.TrueTarget = Node.BranchTrueTarget;
    Out.FalseTarget = Node.BranchFalseTarget;
    return true;
  }
  if (Node.StructuredRoot != InvalidNodeId || Node.Blocks.size() != 1) {
    return false;
  }
  const CFGBlock *Tail = Cfg.getBlock(Node.Blocks.front());
  if (Tail == nullptr || Tail->Terminator != TerminatorKind::Branch ||
      Tail->Successors.size() != 2 || !Tail->Condition.isValid()) {
    return false;
  }
  GraphNodeId TrueId = Graph.getNodeForBlock(Tail->Successors[0]);
  GraphNodeId FalseId = Graph.getNodeForBlock(Tail->Successors[1]);
  if (TrueId == InvalidGraphNodeId || FalseId == InvalidGraphNodeId ||
      TrueId == FalseId) {
    return false;
  }
  Out.Condition =
      makeStructuredConditionLeaf(Tail->Condition, Tail->Id, false);
  Out.TrueTarget = Tail->Successors[0];
  Out.FalseTarget = Tail->Successors[1];
  return Out.Condition != nullptr;
}

bool nodeIsPureConditionBlock(const StructuredCFG &Cfg,
                              const MutableRegionNode &Node) {
  if (Node.ExternalPlaceholder || Node.StructuredRoot != InvalidNodeId ||
      !Node.ExternalSuccs.empty() || Node.Blocks.empty()) {
    return false;
  }
  for (BlockId BlockId : Node.Blocks) {
    const CFGBlock *Block = Cfg.getBlock(BlockId);
    if (Block == nullptr || !Block->Statements.empty()) {
      return false;
    }
    const CFGBlock *Body = Cfg.getBodyBlock(BlockId);
    if (Body != nullptr && !Body->Statements.empty()) {
      return false;
    }
  }
  return true;
}

bool sameGraphNodeSet(const std::vector<GraphNodeId> &Succs,
                      GraphNodeId Lhs, GraphNodeId Rhs) {
  if (Succs.size() != 2 || Lhs == InvalidGraphNodeId ||
      Rhs == InvalidGraphNodeId || Lhs == Rhs) {
    return false;
  }
  return (Succs[0] == Lhs && Succs[1] == Rhs) ||
         (Succs[0] == Rhs && Succs[1] == Lhs);
}

// I1-a: zero-copy acyclic short-circuit folding.  A branch node B0 whose one
// successor B1 is a pure condition block (no statements, single predecessor
// B0) and whose other successor Alt is also a successor of B1 can be coalesced
// into a single composed branch without duplicating any code.  Conditions are
// stored in StructuredCondition trees and later lowered by reduceIfOnce (or
// the fallback branch renderer) so all backends agree on the short-circuit
// boolean structure.
bool reduceShortCircuitOnce(const StructuredCFG &Cfg,
                            const RegionTree &Regions, const Region &R,
                            MutableRegionGraph &Graph, StructuredTree &Tree,
                            RegionOverlay *Overlay) {
  (void)Tree;
  // Fold only before any edge virtualization so an interior condition chain is
  // never rewritten into a composed branch that later virtualization has to
  // repair.  The folded non-shared target must already be a sink/structured
  // root, which keeps the merged branch consumable by reduceIfOnce.
  if (R.Kind == RegionKind::NaturalLoop || Graph.hasCycle() ||
      !Graph.virtualEdges().empty()) {
    return false;
  }
  for (GraphNodeId HeaderId : Graph.activeNodes()) {
    const MutableRegionNode *Header = Graph.getNode(HeaderId);
    if (Header == nullptr || Header->ExternalPlaceholder ||
        Header->Blocks.empty() || Header->Succs.size() != 2 ||
        !Header->ExternalSuccs.empty()) {
      continue;
    }
    ComposedBranchInfo HeaderBranch;
    if (!branchInfoForNode(Cfg, Graph, *Header, HeaderBranch)) {
      continue;
    }
    GraphNodeId HeaderTrueId = Graph.getNodeForBlock(HeaderBranch.TrueTarget);
    GraphNodeId HeaderFalseId = Graph.getNodeForBlock(HeaderBranch.FalseTarget);
    if (!sameGraphNodeSet(Header->Succs, HeaderTrueId, HeaderFalseId)) {
      continue;
    }

    for (int Polarity = 0; Polarity < 2; ++Polarity) {
      GraphNodeId FoldedId = Polarity == 0 ? HeaderTrueId : HeaderFalseId;
      GraphNodeId AltId = Polarity == 0 ? HeaderFalseId : HeaderTrueId;
      const MutableRegionNode *Folded = Graph.getNode(FoldedId);
      if (Folded == nullptr || FoldedId == HeaderId ||
          FoldedId == AltId) {
        continue;
      }
      if (Folded->Preds.size() != 1 || Folded->Preds[0] != HeaderId ||
          Folded->Succs.size() != 2 || !Folded->ExternalSuccs.empty() ||
          !nodeIsPureConditionBlock(Cfg, *Folded)) {
        continue;
      }
      if (std::find(Folded->Blocks.begin(), Folded->Blocks.end(), R.Head) !=
          Folded->Blocks.end()) {
        continue;
      }
      if (std::find(Folded->Succs.begin(), Folded->Succs.end(), FoldedId) !=
          Folded->Succs.end()) {
        continue;
      }
      ComposedBranchInfo FoldedBranch;
      if (!branchInfoForNode(Cfg, Graph, *Folded, FoldedBranch)) {
        continue;
      }
      GraphNodeId FoldedTrueId =
          Graph.getNodeForBlock(FoldedBranch.TrueTarget);
      GraphNodeId FoldedFalseId =
          Graph.getNodeForBlock(FoldedBranch.FalseTarget);
      if (!sameGraphNodeSet(Folded->Succs, FoldedTrueId, FoldedFalseId)) {
        continue;
      }
      GraphNodeId OtherId = InvalidGraphNodeId;
      bool FoldedTrueIsAlt = false;
      BlockId OtherBlock = InvalidBlockId;
      BlockId AltBlock = InvalidBlockId;
      if (FoldedTrueId == AltId) {
        OtherId = FoldedFalseId;
        FoldedTrueIsAlt = true;
        OtherBlock = FoldedBranch.FalseTarget;
        AltBlock = FoldedBranch.TrueTarget;
      } else if (FoldedFalseId == AltId) {
        OtherId = FoldedTrueId;
        FoldedTrueIsAlt = false;
        OtherBlock = FoldedBranch.TrueTarget;
        AltBlock = FoldedBranch.FalseTarget;
      } else {
        continue;
      }
      const MutableRegionNode *OtherNode = Graph.getNode(OtherId);
      if (OtherNode == nullptr || OtherNode->ExternalPlaceholder ||
          !OtherNode->Succs.empty() || !OtherNode->ExternalSuccs.empty() ||
          OtherId == HeaderId ||
          OtherId == FoldedId || AltId == HeaderId || AltId == FoldedId ||
          OtherId == AltId || OtherBlock == InvalidBlockId ||
          AltBlock == InvalidBlockId) {
        continue;
      }
      if (collapseCrossesNaturalLoopBoundary(Cfg, Regions, R, Graph,
                                             {HeaderId, FoldedId})) {
        continue;
      }

      StructuredConditionPtr NewCondition;
      if (Polarity == 0) {
        // B0 true -> B1, B0 false -> Alt.
        NewCondition = FoldedTrueIsAlt
                           ? makeStructuredConditionAnd(
                                 HeaderBranch.Condition,
                                 negateStructuredCondition(
                                     FoldedBranch.Condition))
                           : makeStructuredConditionAnd(
                                 HeaderBranch.Condition,
                                 FoldedBranch.Condition);
      } else {
        // B0 false -> B1, B0 true -> Alt.
        NewCondition = FoldedTrueIsAlt
                           ? makeStructuredConditionNot(
                                 makeStructuredConditionOr(
                                     HeaderBranch.Condition,
                                     FoldedBranch.Condition))
                           : makeStructuredConditionAnd(
                                 negateStructuredCondition(
                                     HeaderBranch.Condition),
                                 FoldedBranch.Condition);
      }
      if (NewCondition == nullptr || !NewCondition->isValid()) {
        continue;
      }

      GraphNodeId Merged = collapseNodesAndSyncOverlay(
          Cfg, Graph, Overlay, {HeaderId, FoldedId}, Header->Block,
          InvalidNodeId);
      if (MutableRegionNode *MergedNode = Graph.getNode(Merged)) {
        MergedNode->BranchCondition = NewCondition;
        // NewCondition is true when control reaches the non-shared target.
        MergedNode->BranchTrueTarget = OtherBlock;
        MergedNode->BranchFalseTarget = AltBlock;
        MergedNode->StructuredRoot = InvalidNodeId;
      }
      return true;
    }
  }
  return false;
}

bool reduceIfOnce(const StructuredCFG &Cfg, MutableRegionGraph &Graph,
                  const RegionTree &Regions, const Region &R,
                  StructuredTree &Tree, RegionOverlay *Overlay) {
  for (GraphNodeId HeaderId : Graph.activeNodes()) {
    const MutableRegionNode *Header = Graph.getNode(HeaderId);
    if (Header == nullptr || Header->Blocks.empty() ||
        Header->Succs.size() != 2) {
      continue;
    }
    const bool HasComposedCondition = Header->BranchCondition != nullptr;
    const CFGBlock *Tail = Cfg.getBlock(Header->Blocks.back());
    if (HasComposedCondition) {
      if (Header->StructuredRoot != InvalidNodeId ||
          Header->BranchTrueTarget == InvalidBlockId ||
          Header->BranchFalseTarget == InvalidBlockId) {
        continue;
      }
    } else {
      if (Tail == nullptr || Tail->Terminator != TerminatorKind::Branch ||
          Tail->Successors.size() != 2) {
        continue;
      }
      if (Header->StructuredRoot != InvalidNodeId &&
          nodeTreeRendersBranchAt(Tree, Header->StructuredRoot, Tail->Id)) {
        continue;
      }
    }

    BlockId TrueTargetBlock = HasComposedCondition
                                  ? Header->BranchTrueTarget
                                  : Tail->Successors[0];
    BlockId FalseTargetBlock = HasComposedCondition
                                   ? Header->BranchFalseTarget
                                   : Tail->Successors[1];
    GraphNodeId TrueId = Graph.getNodeForBlock(TrueTargetBlock);
    GraphNodeId FalseId = Graph.getNodeForBlock(FalseTargetBlock);
    const MutableRegionNode *TrueNode = Graph.getNode(TrueId);
    const MutableRegionNode *FalseNode = Graph.getNode(FalseId);
    if (TrueNode == nullptr || FalseNode == nullptr) {
      continue;
    }
    if (HasComposedCondition &&
        (TrueId == FalseId ||
         !sameGraphNodeSet(Header->Succs, TrueId, FalseId))) {
      continue;
    }
    GraphNodeId FollowId = InvalidGraphNodeId;
    GraphNodeId ThenId = InvalidGraphNodeId;
    GraphNodeId ElseId = InvalidGraphNodeId;
    bool NegateCondition = false;
    bool HasTerminalElse = false;
    int Pattern = 0;

    auto IsTerminalNode = [&](const MutableRegionNode *Node) {
      if (Node == nullptr || Node->ExternalPlaceholder ||
          !Node->Succs.empty() || Node->Blocks.empty()) {
        return false;
      }
      const CFGBlock *Block = Cfg.getBlock(Node->Blocks.back());
      return Block != nullptr &&
             (Block->Terminator == TerminatorKind::Return ||
              Block->Terminator == TerminatorKind::Unreachable ||
              (Block->Terminator == TerminatorKind::Fallthrough &&
               Block->Successors.empty()));
    };
    if (TrueNode->Preds.size() == 1 && TrueNode->Succs.size() == 1 &&
        TrueNode->Succs[0] == FalseId) {
      ThenId = TrueId;
      FollowId = FalseId;
      Pattern = 1;
    } else if (FalseNode->Preds.size() == 1 && FalseNode->Succs.size() == 1 &&
               FalseNode->Succs[0] == TrueId) {
      ThenId = FalseId;
      FollowId = TrueId;
      NegateCondition = true;
      Pattern = 2;
    } else if (TrueNode->Preds.size() == 1 && FalseNode->Preds.size() == 1 &&
               TrueNode->Succs.size() == 1 && FalseNode->Succs.size() == 1 &&
               TrueNode->Succs[0] == FalseNode->Succs[0]) {
      ThenId = TrueId;
      ElseId = FalseId;
      FollowId = TrueNode->Succs[0];
      Pattern = 3;
    } else if (TrueNode->Preds.size() == 1 && FalseNode->Preds.size() == 1 &&
               IsTerminalNode(TrueNode) && IsTerminalNode(FalseNode)) {
      ThenId = TrueId;
      ElseId = FalseId;
      HasTerminalElse = true;
      Pattern = 6;
    } else if (TrueNode->Preds.size() == 1 &&
               IsTerminalNode(TrueNode) &&
               (FalseNode->Succs.empty() ||
                (FalseNode->Succs.size() == 1 &&
                 FalseNode->Succs[0] != HeaderId &&
                 !Graph.hasEdge(FalseNode->Succs[0], HeaderId)))) {
      ThenId = TrueId;
      FollowId = FalseId;
      Pattern = 4;
    } else if (FalseNode->Preds.size() == 1 &&
               IsTerminalNode(FalseNode) &&
               (TrueNode->Succs.empty() ||
                (TrueNode->Succs.size() == 1 &&
                 TrueNode->Succs[0] != HeaderId &&
                 !Graph.hasEdge(TrueNode->Succs[0], HeaderId)))) {
      ThenId = FalseId;
      FollowId = TrueId;
      NegateCondition = true;
      Pattern = 5;
    } else {
      continue;
    }

    if (R.Kind == RegionKind::NaturalLoop && Header->Blocks.front() == R.Head &&
        Pattern != 3) {
      // A loop header branch is normally the loop condition and belongs to
      // the cyclic schemas.  A do/while body can, however, start with an
      // ordinary diamond whose two arms both stay inside the loop and meet
      // at the latch; skipping it leaves an unnecessary goto to the join.
      continue;
    }

    const MutableRegionNode *Then = Graph.getNode(ThenId);
    const MutableRegionNode *Else =
        ElseId == InvalidGraphNodeId ? nullptr : Graph.getNode(ElseId);
    if (Then == nullptr || Then->ExternalPlaceholder ||
        (!HasTerminalElse && Graph.getNode(FollowId) == nullptr) ||
        (ElseId != InvalidGraphNodeId &&
         (Else == nullptr || Else->ExternalPlaceholder))) {
      continue;
    }

    std::vector<GraphNodeId> Members = {HeaderId, ThenId};
    if (ElseId != InvalidGraphNodeId) {
      Members.push_back(ElseId);
    }
    if (collapseCrossesNaturalLoopBoundary(Cfg, Regions, R, Graph, Members)) {
      continue;
    }

    StructuredNode Sequence;
    Sequence.Kind = StructuredNodeKind::Sequence;
    appendSourceBody(Cfg, *Header, Sequence, Tree);

    StructuredNode IfNode;
    IfNode.Kind = StructuredNodeKind::If;
    IfNode.Block = HasComposedCondition
                       ? Header->Blocks.front()
                       : (Tail != nullptr ? Tail->Id : Header->Blocks.back());
    if (HasComposedCondition) {
      IfNode.ConditionTree = Header->BranchCondition;
    } else {
      IfNode.Condition = Tail->Condition;
    }
    IfNode.ConditionNegated = NegateCondition;
    IfNode.TrueTarget = TrueTargetBlock;
    IfNode.FalseTarget = FalseTargetBlock;
    IfNode.Then = Then->StructuredRoot != InvalidNodeId
                      ? Then->StructuredRoot
                      : buildLinearNode(Cfg, Then->Blocks, Tree);
    if (Else != nullptr) {
      IfNode.Else = Else->StructuredRoot != InvalidNodeId
                        ? Else->StructuredRoot
                        : buildLinearNode(Cfg, Else->Blocks, Tree);
    }
    Sequence.Children.push_back(Tree.addNode(std::move(IfNode)));

    NodeId Root = Tree.addNode(std::move(Sequence));
    if (structDebugEnabled()) {
      llvm::errs() << "[struct-if] pattern=" << Pattern
                   << " header=" << blockListText(Graph, HeaderId)
                   << " tail=" << (Tail != nullptr ? Tail->Id : InvalidBlockId)
                   << " then=" << blockListText(Graph, ThenId)
                   << " else="
                   << (ElseId == InvalidGraphNodeId
                           ? std::string("-")
                           : blockListText(Graph, ElseId))
                   << " follow="
                   << (FollowId == InvalidGraphNodeId
                           ? std::string("-")
                           : blockListText(Graph, FollowId))
                   << " negate=" << NegateCondition << "\n";
    }
    collapseNodesAndSyncOverlay(Cfg, Graph, Overlay, Members, Header->Block,
                                Root);
    return true;
  }
  return false;
}

NodeId buildSwitchCaseBody(const StructuredCFG &Cfg,
                           const MutableRegionNode *CaseNode,
                           StructuredTree &Tree,
                           BlockId FollowBlock = InvalidBlockId) {
  StructuredNode Body;
  Body.Kind = StructuredNodeKind::Sequence;
  bool NeedsBreak = true;
  if (CaseNode != nullptr) {
    if (CaseNode->StructuredRoot != InvalidNodeId) {
      NodeId StructuredRoot = CaseNode->StructuredRoot;
      if (FollowBlock != InvalidBlockId) {
        bool Changed = false;
        NodeId Rewritten = rewriteTrailingGotoToBreak(
            Tree, StructuredRoot, FollowBlock, Changed);
        if (Changed) {
          StructuredRoot = Rewritten;
        }
      }
      Body.Children.push_back(StructuredRoot);
      NeedsBreak = !endsWithUnconditionalRenderedTransfer(Tree, StructuredRoot);
    } else {
      for (BlockId Block : CaseNode->Blocks) {
        appendBlockLabel(Block, Body, Tree);
        appendBlockBody(Cfg, Block, Body, Tree);
      }
      const CFGBlock *Tail = Cfg.getBlock(CaseNode->TailBlock);
      NeedsBreak = Tail == nullptr ||
                   (Tail->Terminator != TerminatorKind::Return &&
                    Tail->Terminator != TerminatorKind::Unreachable);
    }
  }
  // A switch case normally needs an explicit C break. Terminal case bodies
  // already leave the function, so appending break would render dead code.
  if (NeedsBreak) {
    Body.Children.push_back(Tree.addNode(makeBreak()));
  }
  return Tree.addNode(std::move(Body));
}

bool reduceSwitchOnce(const StructuredCFG &Cfg, MutableRegionGraph &Graph,
                      const RegionTree &Regions, const Region &R,
                      StructuredTree &Tree, RegionOverlay *Overlay) {
  for (GraphNodeId HeaderId : Graph.activeNodes()) {
    const MutableRegionNode *Header = Graph.getNode(HeaderId);
    if (Header == nullptr || Header->Blocks.empty() ||
        Header->BranchCondition != nullptr) {
      continue;
    }

    const CFGBlock *Tail = Cfg.getBlock(Header->Blocks.back());
    if (Tail == nullptr || Tail->Terminator != TerminatorKind::Switch ||
        Tail->Successors.empty()) {
      continue;
    }
    if (Header->StructuredRoot != InvalidNodeId &&
        nodeTreeRendersBranchAt(Tree, Header->StructuredRoot, Tail->Id)) {
      continue;
    }

    GraphNodeId FollowId = InvalidGraphNodeId;
    bool Valid = true;
    std::vector<GraphNodeId> Targets;
    Targets.reserve(Tail->Successors.size());
    for (BlockId SuccBlock : Tail->Successors) {
      GraphNodeId TargetId = Graph.getNodeForBlock(SuccBlock);
      const MutableRegionNode *Target = Graph.getNode(TargetId);
      if (Target == nullptr) {
        Valid = false;
        break;
      }
      Targets.push_back(TargetId);

      if (Target->Succs.size() > 1) {
        Valid = false;
        break;
      }
      if (Target->Succs.empty()) {
        continue;
      }

      GraphNodeId TargetFollow = Target->Succs[0];
      if (TargetFollow == HeaderId) {
        Valid = false;
        break;
      }
      if (FollowId == InvalidGraphNodeId) {
        FollowId = TargetFollow;
      } else if (TargetId != FollowId && FollowId != TargetFollow) {
        Valid = false;
        break;
      }
    }
    bool HasTerminalCasesOnly = Valid && FollowId == InvalidGraphNodeId;
    if (!Valid || FollowId == InvalidGraphNodeId) {
      std::set<GraphNodeId> UniqueTargets(Targets.begin(), Targets.end());
      if (Valid && UniqueTargets.size() == 1) {
        FollowId = *UniqueTargets.begin();
        HasTerminalCasesOnly = false;
      } else if (HasTerminalCasesOnly) {
        for (GraphNodeId TargetId : Targets) {
          const MutableRegionNode *Target = Graph.getNode(TargetId);
          if (Target == nullptr || !Target->Succs.empty()) {
            Valid = false;
            break;
          }
        }
      } else {
        continue;
      }
    }
    if (!Valid) {
      continue;
    }

    std::set<GraphNodeId> Members;
    Members.insert(HeaderId);
    for (GraphNodeId TargetId : Targets) {
      if (TargetId == FollowId) {
        continue;
      }
      const MutableRegionNode *Target = Graph.getNode(TargetId);
      const CFGBlock *TargetTail =
          Target == nullptr ? nullptr : Cfg.getBlock(Target->TailBlock);
      bool TargetIsTerminal =
          TargetTail != nullptr &&
          (TargetTail->Terminator == TerminatorKind::Return ||
           TargetTail->Terminator == TerminatorKind::Unreachable);
      if (Target == nullptr || Target->ExternalPlaceholder) {
        Valid = false;
        break;
      }
      if (Target->Preds.size() != 1 ||
          Target->Preds[0] != HeaderId ||
          (HasTerminalCasesOnly
               ? !Target->Succs.empty()
               : (!TargetIsTerminal &&
                  (Target->Succs.size() != 1 ||
                   Target->Succs[0] != FollowId)))) {
        Valid = false;
        break;
      }
      Members.insert(TargetId);
    }
    if (!Valid) {
      continue;
    }

    std::vector<GraphNodeId> MemberList(Members.begin(), Members.end());
    if (collapseCrossesNaturalLoopBoundary(Cfg, Regions, R, Graph,
                                           MemberList)) {
      continue;
    }

    StructuredNode Sequence;
    Sequence.Kind = StructuredNodeKind::Sequence;
    appendSourceBody(Cfg, *Header, Sequence, Tree);

    StructuredNode SwitchNode;
    SwitchNode.Kind = StructuredNodeKind::Switch;
    SwitchNode.Block = Tail->Id;
    SwitchNode.Condition = Tail->Condition;

    GraphNodeId DefaultId = Targets.front();
    if (!Tail->Successors.empty()) {
    SwitchNode.DefaultTarget = Tail->Successors.front();
    }
    BlockId FollowBlock = InvalidBlockId;
    if (FollowId != InvalidGraphNodeId) {
      const MutableRegionNode *FollowNode = Graph.getNode(FollowId);
      if (FollowNode != nullptr && !FollowNode->Blocks.empty()) {
        FollowBlock = FollowNode->Blocks.front();
      }
    }
    // Cases sharing one target must reuse a single body NodeId;
    // building the body per case wraps the same StructuredRoot in
    // fresh Sequence nodes and renders its `structured_block_*`
    // labels once per case (redefinition errors in the printed C).
    std::map<BlockId, NodeId> CaseBodyByTarget;
    auto GetCaseBody = [&](GraphNodeId CaseId, BlockId Target) {
      auto It = CaseBodyByTarget.find(Target);
      if (It != CaseBodyByTarget.end()) {
        return It->second;
      }
      NodeId Body = buildSwitchCaseBody(
          Cfg, CaseId == FollowId ? nullptr : Graph.getNode(CaseId), Tree,
          FollowBlock);
      CaseBodyByTarget.emplace(Target, Body);
      return Body;
    };
    SwitchNode.Default = GetCaseBody(DefaultId, Tail->Successors.front());
    for (const SwitchCase &Case : Tail->Cases) {
      GraphNodeId CaseId = Graph.getNodeForBlock(Case.Target);
      SwitchNode.StructuredCases.push_back(
          {Case.Value, Case.Target, GetCaseBody(CaseId, Case.Target)});
    }
    Sequence.Children.push_back(Tree.addNode(std::move(SwitchNode)));

    collapseNodesAndSyncOverlay(Cfg, Graph, Overlay, MemberList,
                                Header->Block,
                                Tree.addNode(std::move(Sequence)));
    return true;
  }
  return false;
}

bool collectLinearLoopBody(const StructuredCFG &Cfg,
                           const MutableRegionGraph &Graph,
                           GraphNodeId HeaderId, GraphNodeId BodyEntryId,
                           std::vector<GraphNodeId> &BodyIds) {
  const MutableRegionNode *BodyEntry = Graph.getNode(BodyEntryId);
  if (BodyEntry == nullptr || BodyEntry->Preds.size() != 1 ||
      BodyEntry->Preds[0] != HeaderId) {
    return false;
  }

  std::set<GraphNodeId> Seen;
  GraphNodeId CurrentId = BodyEntryId;
  while (true) {
    if (CurrentId == HeaderId || !Seen.insert(CurrentId).second) {
      return false;
    }

    const MutableRegionNode *Current = Graph.getNode(CurrentId);
    if (Current == nullptr || Current->Succs.size() != 1) {
      return false;
    }
    BodyIds.push_back(CurrentId);

    GraphNodeId NextId = Current->Succs[0];
    if (NextId == HeaderId) {
      return true;
    }
    const MutableRegionNode *Next = Graph.getNode(NextId);
    if (Next == nullptr || Next->Preds.size() != 1 ||
        Next->Preds[0] != CurrentId ||
        !isFallthroughTo(Cfg, CurrentId, NextId, Graph)) {
      return false;
    }
    CurrentId = NextId;
  }
}

struct LoopBreakSite {
  GraphNodeId Node = InvalidGraphNodeId;
  GraphNodeId ExitNode = InvalidGraphNodeId;
  bool NegateCondition = false;
  bool InlineTerminal = false;
  bool EmitGoto = false;
  bool InlineBridge = false;
};

bool isTerminalGraphNode(const StructuredCFG &Cfg,
                         const MutableRegionGraph &Graph, GraphNodeId Id) {
  const MutableRegionNode *Node = Graph.getNode(Id);
  if (Node == nullptr || !Node->Succs.empty() || Node->Blocks.empty()) {
    return false;
  }

  const CFGBlock *Block = Cfg.getBlock(Node->Blocks.back());
  return Block != nullptr && (Block->Terminator == TerminatorKind::Return ||
                              Block->Terminator == TerminatorKind::Unreachable);
}

// Real (non-placeholder) single-predecessor terminal exits are inlined into
// the loop body so the branch executes the exit block's own body.
bool isInlineTerminalLoopExit(const StructuredCFG &Cfg,
                              const MutableRegionGraph &Graph,
                              GraphNodeId CandidateId, GraphNodeId FollowId,
                              GraphNodeId FromId) {
  if (CandidateId == FollowId) {
    return false;
  }
  const MutableRegionNode *Candidate = Graph.getNode(CandidateId);
  if (Candidate == nullptr || Candidate->ExternalPlaceholder ||
      Candidate->Preds.size() != 1 ||
      Candidate->Preds[0] != FromId) {
    return false;
  }
  if (Candidate->StructuredRoot == InvalidNodeId) {
    if (Candidate->Blocks.empty()) {
      return false;
    }
    for (std::size_t I = 0; I + 1 < Candidate->Blocks.size(); ++I) {
      const CFGBlock *Block = Cfg.getBlock(Candidate->Blocks[I]);
      if (Block == nullptr ||
          Block->Terminator != TerminatorKind::Fallthrough) {
        return false;
      }
    }
    const CFGBlock *Tail = Cfg.getBlock(Candidate->Blocks.back());
    return Tail != nullptr &&
           (Tail->Terminator == TerminatorKind::Return ||
            Tail->Terminator == TerminatorKind::Unreachable);
  }
  return isTerminalGraphNode(Cfg, Graph, CandidateId);
}

// J1-a-1: a single-predecessor exit bridge is a real CFG block whose only
// entry is the current loop branch, whose only successor is the loop's follow
// target, and whose terminator is an unconditional fallthrough.  It has no
// internal loop or side exit, so the loop reducer may execute its body inside
// the exiting branch and emit `break` to the follow block instead of a goto.
bool isInlineBridgeLoopExit(const StructuredCFG &Cfg,
                            const MutableRegionGraph &Graph,
                            GraphNodeId CandidateId, GraphNodeId FollowId,
                            GraphNodeId FromId) {
  if (CandidateId == FollowId || CandidateId == FromId) {
    return false;
  }
  const MutableRegionNode *Candidate = Graph.getNode(CandidateId);
  const MutableRegionNode *From = Graph.getNode(FromId);
  const MutableRegionNode *FollowNode = Graph.getNode(FollowId);
  if (Candidate == nullptr || From == nullptr || FollowNode == nullptr ||
      Candidate->ExternalPlaceholder || FollowNode->Blocks.empty() ||
      Candidate->Preds.size() != 1 ||
      Candidate->Preds[0] != FromId || Candidate->Succs.size() != 1 ||
      Candidate->Succs[0] != FollowId) {
    return false;
  }
  const BlockId FollowBlock = FollowNode->Blocks.front();
  for (BlockId ExternalSucc : Candidate->ExternalSuccs) {
    if (ExternalSucc != FollowBlock) {
      return false;
    }
  }
  if (Candidate->StructuredRoot != InvalidNodeId ||
      Candidate->Blocks.size() != 1) {
    return false;
  }
  const BlockId BridgeBlock = Candidate->Blocks.front();
  const CFGBlock *Bridge = Cfg.getBlock(BridgeBlock);
  if (Bridge == nullptr ||
      Bridge->Terminator != TerminatorKind::Fallthrough ||
      Bridge->Successors.size() != 1 ||
      Bridge->Successors.front() != FollowBlock) {
    return false;
  }
  // Re-check against the whole CFG: the bridge must be entered by exactly one
  // edge from the current loop branch, never from outside the loop.
  std::size_t PredEdgeCount = 0;
  BlockId PredBlock = InvalidBlockId;
  for (const CFGBlock &Block : Cfg.blocks()) {
    for (BlockId Succ : Block.Successors) {
      if (Succ == BridgeBlock) {
        ++PredEdgeCount;
        PredBlock = Block.Id;
      }
    }
    if (Block.Terminator == TerminatorKind::Switch) {
      for (const SwitchCase &Case : Block.Cases) {
        if (Case.Target == BridgeBlock) {
          return false;
        }
      }
    }
  }
  if (PredEdgeCount != 1 || PredBlock != From->TailBlock) {
    return false;
  }
  return true;
}

// Placeholder terminal exits live in the parent region.  The loop reducer
// routes them through a Goto (never a Break to FollowId); the parent cleanup
// then folds that single-reference terminal exit into the guard arm.
bool isPlaceholderTerminalLoopExit(const StructuredCFG &Cfg,
                                   const MutableRegionGraph &Graph,
                                   GraphNodeId CandidateId,
                                   GraphNodeId FollowId, GraphNodeId FromId) {
  if (CandidateId == FollowId) {
    return false;
  }
  const MutableRegionNode *Candidate = Graph.getNode(CandidateId);
  if (Candidate == nullptr || !Candidate->ExternalPlaceholder ||
      Candidate->Preds.size() != 1 || Candidate->Preds[0] != FromId) {
    return false;
  }
  return isTerminalGraphNode(Cfg, Graph, CandidateId);
}

// Legacy compatibility for placeholder Return exits whose Follow is also
// terminal: keep them as loop breaks so existing C structured output remains
// stable.
bool isPlaceholderTerminalReturnLoopExit(
    const StructuredCFG &Cfg, const MutableRegionGraph &Graph,
    GraphNodeId CandidateId, GraphNodeId FollowId, GraphNodeId FromId) {
  if (!isPlaceholderTerminalLoopExit(Cfg, Graph, CandidateId, FollowId,
                                     FromId)) {
    return false;
  }
  const MutableRegionNode *Candidate = Graph.getNode(CandidateId);
  const MutableRegionNode *Follow = Graph.getNode(FollowId);
  if (Candidate == nullptr || Follow == nullptr ||
      Candidate->Blocks.size() != 1 || Follow->Blocks.size() != 1) {
    return false;
  }
  return hasIdenticalReturnBlockSemantics(Cfg, Candidate->Blocks.back(),
                                          Follow->Blocks.back());
}

NodeId buildBreakIfNode(const CFGBlock &Block, bool NegateCondition,
                        StructuredTree &Tree) {
  StructuredNode BreakNode = makeBreak();

  StructuredNode IfNode;
  IfNode.Kind = StructuredNodeKind::If;
  IfNode.Block = Block.Id;
  IfNode.Condition = Block.Condition;
  IfNode.ConditionNegated = NegateCondition;
  if (!Block.Successors.empty()) {
    IfNode.TrueTarget = Block.Successors[0];
  }
  if (Block.Successors.size() > 1) {
    IfNode.FalseTarget = Block.Successors[1];
  }
  IfNode.Then = Tree.addNode(std::move(BreakNode));
  return Tree.addNode(std::move(IfNode));
}

NodeId buildLoopInlineExitBody(const StructuredCFG &Cfg,
                               const MutableRegionNode &ExitNode,
                               StructuredTree &Tree) {
  StructuredNode Body;
  Body.Kind = StructuredNodeKind::Sequence;
  if (ExitNode.StructuredRoot != InvalidNodeId) {
    Body.Children.push_back(ExitNode.StructuredRoot);
    return Tree.addNode(std::move(Body));
  }
  for (BlockId BlockId : ExitNode.Blocks) {
    appendBlockLabel(BlockId, Body, Tree);
    appendBlockBody(Cfg, BlockId, Body, Tree);
  }
  const CFGBlock *Tail = ExitNode.Blocks.empty()
                             ? nullptr
                             : Cfg.getBlock(ExitNode.Blocks.back());
  if (Tail != nullptr &&
      (Tail->Terminator == TerminatorKind::Return ||
       Tail->Terminator == TerminatorKind::Unreachable)) {
    StructuredNode Terminal;
    Terminal.Kind = Tail->Terminator == TerminatorKind::Return
                        ? StructuredNodeKind::Return
                        : StructuredNodeKind::Unreachable;
    Body.Children.push_back(Tree.addNode(std::move(Terminal)));
  }
  return Tree.addNode(std::move(Body));
}

NodeId buildLoopInlineExitIfNode(const StructuredCFG &Cfg,
                                 const MutableRegionNode &ExitNode,
                                 const CFGBlock &Block, bool NegateCondition,
                                 StructuredTree &Tree) {
  StructuredNode IfNode;
  IfNode.Kind = StructuredNodeKind::If;
  IfNode.Block = Block.Id;
  IfNode.Condition = Block.Condition;
  IfNode.ConditionNegated = NegateCondition;
  if (!Block.Successors.empty()) {
    IfNode.TrueTarget = Block.Successors[0];
  }
  if (Block.Successors.size() > 1) {
    IfNode.FalseTarget = Block.Successors[1];
  }
  IfNode.Then = buildLoopInlineExitBody(Cfg, ExitNode, Tree);
  return Tree.addNode(std::move(IfNode));
}

NodeId buildLoopBridgeExitBody(const StructuredCFG &Cfg,
                               const MutableRegionNode &ExitNode,
                               StructuredTree &Tree) {
  StructuredNode Body;
  Body.Kind = StructuredNodeKind::Sequence;
  if (ExitNode.StructuredRoot != InvalidNodeId) {
    Body.Children.push_back(ExitNode.StructuredRoot);
  } else {
    for (BlockId BlockId : ExitNode.Blocks) {
      appendBlockLabel(BlockId, Body, Tree);
      appendBlockBody(Cfg, BlockId, Body, Tree);
    }
  }
  Body.Children.push_back(Tree.addNode(makeBreak()));
  return Tree.addNode(std::move(Body));
}

NodeId buildLoopBridgeExitIfNode(const StructuredCFG &Cfg,
                                 const MutableRegionNode &ExitNode,
                                 const CFGBlock &Block, bool NegateCondition,
                                 StructuredTree &Tree) {
  StructuredNode IfNode;
  IfNode.Kind = StructuredNodeKind::If;
  IfNode.Block = Block.Id;
  IfNode.Condition = Block.Condition;
  IfNode.ConditionNegated = NegateCondition;
  if (!Block.Successors.empty()) {
    IfNode.TrueTarget = Block.Successors[0];
  }
  if (Block.Successors.size() > 1) {
    IfNode.FalseTarget = Block.Successors[1];
  }
  IfNode.Then = buildLoopBridgeExitBody(Cfg, ExitNode, Tree);
  return Tree.addNode(std::move(IfNode));
}

NodeId buildLoopGotoIfNode(const MutableRegionGraph &Graph,
                           const LoopBreakSite &Site, const CFGBlock &Block,
                           StructuredTree &Tree) {
  BlockId Target = graphNodeEntryBlock(Graph, Site.ExitNode);
  StructuredNode IfNode;
  IfNode.Kind = StructuredNodeKind::If;
  IfNode.Block = Block.Id;
  IfNode.Condition = Block.Condition;
  IfNode.ConditionNegated = Site.NegateCondition;
  if (!Block.Successors.empty()) {
    IfNode.TrueTarget = Block.Successors[0];
  }
  if (Block.Successors.size() > 1) {
    IfNode.FalseTarget = Block.Successors[1];
  }
  StructuredNode Goto;
  Goto.Kind = StructuredNodeKind::Goto;
  Goto.Target = Target;
  IfNode.Then = Tree.addNode(std::move(Goto));
  return Tree.addNode(std::move(IfNode));
}

NodeId buildLoopBodyWithBreak(const StructuredCFG &Cfg,
                              const MutableRegionGraph &Graph,
                              const std::vector<GraphNodeId> &BodyIds,
                              const std::vector<LoopBreakSite> &BreakSites,
                              StructuredTree &Tree,
                              const std::vector<BlockId> *HeaderBlocks = nullptr,
                              const CFGBlock *HeaderTail = nullptr,
                              bool HeaderBreakNegate = false) {
  StructuredNode Sequence;
  Sequence.Kind = StructuredNodeKind::Sequence;

  if (HeaderBlocks != nullptr && HeaderTail != nullptr) {
    for (BlockId Block : *HeaderBlocks) {
      appendBlockLabel(Block, Sequence, Tree);
      appendBlockBody(Cfg, Block, Sequence, Tree);
    }
    Sequence.Children.push_back(
        buildBreakIfNode(*HeaderTail, HeaderBreakNegate, Tree));
  }

  std::map<GraphNodeId, const LoopBreakSite *> SiteByNode;
  for (const LoopBreakSite &Site : BreakSites) {
    SiteByNode[Site.Node] = &Site;
  }

  for (GraphNodeId BodyId : BodyIds) {
    const MutableRegionNode *Node = Graph.getNode(BodyId);
    if (Node == nullptr) {
      continue;
    }
    appendRegionNode(Cfg, *Node, Sequence, Tree);

    auto SiteIt = SiteByNode.find(BodyId);
    if (SiteIt == SiteByNode.end() || Node->Blocks.empty()) {
      continue;
    }
    const LoopBreakSite &BreakSite = *SiteIt->second;
    const CFGBlock *Tail = Cfg.getBlock(Node->Blocks.back());
    if (Tail != nullptr) {
      if (BreakSite.InlineTerminal) {
        const MutableRegionNode *ExitNode = Graph.getNode(BreakSite.ExitNode);
        if (ExitNode != nullptr) {
          Sequence.Children.push_back(buildLoopInlineExitIfNode(
              Cfg, *ExitNode, *Tail, BreakSite.NegateCondition, Tree));
        }
      } else if (BreakSite.InlineBridge) {
        const MutableRegionNode *ExitNode = Graph.getNode(BreakSite.ExitNode);
        if (ExitNode != nullptr) {
          Sequence.Children.push_back(buildLoopBridgeExitIfNode(
              Cfg, *ExitNode, *Tail, BreakSite.NegateCondition, Tree));
        }
      } else if (BreakSite.EmitGoto) {
        Sequence.Children.push_back(
            buildLoopGotoIfNode(Graph, BreakSite, *Tail, Tree));
      } else {
        Sequence.Children.push_back(
            buildBreakIfNode(*Tail, BreakSite.NegateCondition, Tree));
      }
    }
  }

  return Tree.addNode(std::move(Sequence));
}

bool collectLinearLoopBodyWithBreak(
    const StructuredCFG &Cfg, const MutableRegionGraph &Graph,
    GraphNodeId HeaderId, GraphNodeId BodyEntryId, GraphNodeId FollowId,
    std::vector<GraphNodeId> &BodyIds,
    std::vector<LoopBreakSite> &BreakSites) {
  // This is a conservative fast path for linear loop bodies with early exits.
  // It accepts multiple breaks to FollowId and multiple single-predecessor
  // inline terminal exits; each branch must keep one linear continuation.
  const MutableRegionNode *BodyEntry = Graph.getNode(BodyEntryId);
  if (BodyEntry == nullptr || BodyEntry->Preds.size() != 1 ||
      BodyEntry->Preds[0] != HeaderId) {
    return false;
  }

  std::set<GraphNodeId> Seen;
  GraphNodeId CurrentId = BodyEntryId;
  while (true) {
    if (CurrentId == HeaderId || CurrentId == FollowId ||
        !Seen.insert(CurrentId).second) {
      return false;
    }

    const MutableRegionNode *Current = Graph.getNode(CurrentId);
    if (Current == nullptr || Current->Blocks.empty()) {
      return false;
    }
    BodyIds.push_back(CurrentId);

    if (Current->Succs.size() == 1) {
      GraphNodeId NextId = Current->Succs[0];
      if (NextId == HeaderId) {
        return !BreakSites.empty();
      }
      const MutableRegionNode *Next = Graph.getNode(NextId);
      if (Next == nullptr || Next->Preds.size() != 1 ||
          Next->Preds[0] != CurrentId ||
          !isFallthroughTo(Cfg, CurrentId, NextId, Graph)) {
        return false;
      }
      CurrentId = NextId;
      continue;
    }

    if (Current->Succs.size() != 2) {
      return false;
    }

    const CFGBlock *Tail = Cfg.getBlock(Current->Blocks.back());
    if (Tail == nullptr || Tail->Terminator != TerminatorKind::Branch ||
        Tail->Successors.size() != 2) {
      return false;
    }

    GraphNodeId TrueId = Graph.getNodeForBlock(Tail->Successors[0]);
    GraphNodeId FalseId = Graph.getNodeForBlock(Tail->Successors[1]);
    const bool TrueBreak = TrueId == FollowId;
    const bool FalseBreak = FalseId == FollowId;
    const bool TrueInline =
        isInlineTerminalLoopExit(Cfg, Graph, TrueId, FollowId, CurrentId);
    const bool FalseInline =
        isInlineTerminalLoopExit(Cfg, Graph, FalseId, FollowId, CurrentId);
    const bool TrueBridge =
        isInlineBridgeLoopExit(Cfg, Graph, TrueId, FollowId, CurrentId);
    const bool FalseBridge =
        isInlineBridgeLoopExit(Cfg, Graph, FalseId, FollowId, CurrentId);
    const bool TrueGoto =
        isPlaceholderTerminalLoopExit(Cfg, Graph, TrueId, FollowId, CurrentId);
    const bool FalseGoto = isPlaceholderTerminalLoopExit(
        Cfg, Graph, FalseId, FollowId, CurrentId);
    const bool TrueLegacy =
        isPlaceholderTerminalReturnLoopExit(Cfg, Graph, TrueId, FollowId,
                                            CurrentId);
    const bool FalseLegacy =
        isPlaceholderTerminalReturnLoopExit(Cfg, Graph, FalseId, FollowId,
                                            CurrentId);
    const bool TrueExit = TrueBreak || TrueInline || TrueBridge || TrueGoto;
    const bool FalseExit = FalseBreak || FalseInline || FalseBridge || FalseGoto;
    if (TrueExit == FalseExit) {
      return false;
    }
    if (TrueExit) {
      bool Inline = TrueInline;
      bool Bridge = TrueBridge;
      bool Goto = TrueGoto && !TrueLegacy;
      BreakSites.push_back(
          {CurrentId, TrueId, false, Inline, Goto, Bridge});
      CurrentId = FalseId;
    } else {
      bool Inline = FalseInline;
      bool Bridge = FalseBridge;
      bool Goto = FalseGoto && !FalseLegacy;
      BreakSites.push_back(
          {CurrentId, FalseId, true, Inline, Goto, Bridge});
      CurrentId = TrueId;
    }

    if (CurrentId == HeaderId) {
      return true;
    }
    const MutableRegionNode *Next = Graph.getNode(CurrentId);
    if (Next == nullptr || Next->Preds.size() != 1 ||
        Next->Preds[0] != Current->Id) {
      return false;
    }
  }
}

bool cyclicMembersPreserveRegionEntry(
    const Region &R, const MutableRegionGraph &Graph, GraphNodeId HeaderId,
    const std::vector<GraphNodeId> &Members) {
  const MutableRegionNode *Header = Graph.getNode(HeaderId);
  if (Header == nullptr || Header->Blocks.empty()) {
    return false;
  }
  if (std::find(Members.begin(), Members.end(), HeaderId) == Members.end()) {
    return false;
  }
  if (R.Kind == RegionKind::NaturalLoop) {
    // A cyclic schema collapses Members into a loop whose entry is Header.
    // Picking a later statementless block as Header absorbs the real loop
    // header into the loop body, skipping its statements and first condition.
    return Header->Blocks.front() == R.Head;
  }
  if (containsBlock(Header->Blocks, R.Head) && Header->Blocks.front() != R.Head) {
    // A non-loop collapse whose representative node contains the region entry
    // must still expose R.Head as the entry of the collapsed sequence.
    return false;
  }
  std::set<GraphNodeId> MemberSet(Members.begin(), Members.end());
  for (GraphNodeId Id : Members) {
    if (Id == HeaderId) {
      continue;
    }
    const MutableRegionNode *Node = Graph.getNode(Id);
    if (Node == nullptr) {
      return false;
    }
    if (containsBlock(Node->Blocks, R.Head)) {
      return false;
    }
    for (GraphNodeId Pred : Node->Preds) {
      if (MemberSet.count(Pred) == 0) {
        return false;
      }
    }
  }
  return true;
}

bool reduceLinearWhileOnce(const StructuredCFG &Cfg, const Region &R,
                           MutableRegionGraph &Graph, StructuredTree &Tree,
                           RegionOverlay *Overlay) {
  for (GraphNodeId HeaderId : Graph.activeNodes()) {
    const MutableRegionNode *Header = Graph.getNode(HeaderId);
    if (Header == nullptr || Header->Blocks.size() != 1 ||
        Header->Succs.size() != 2) {
      continue;
    }

    const CFGBlock *Tail = Cfg.getBlock(Header->Blocks.back());
    if (Tail == nullptr || Tail->Terminator != TerminatorKind::Branch ||
        !Tail->Statements.empty() || Tail->Successors.size() != 2) {
      continue;
    }

    GraphNodeId TrueId = Graph.getNodeForBlock(Tail->Successors[0]);
    GraphNodeId FalseId = Graph.getNodeForBlock(Tail->Successors[1]);
    const MutableRegionNode *TrueNode = Graph.getNode(TrueId);
    const MutableRegionNode *FalseNode = Graph.getNode(FalseId);
    if (TrueNode == nullptr || FalseNode == nullptr) {
      continue;
    }

    GraphNodeId BodyEntryId = InvalidGraphNodeId;
    GraphNodeId FollowId = InvalidGraphNodeId;
    bool NegateCondition = false;
    std::vector<GraphNodeId> BodyIds;
    if (collectLinearLoopBody(Cfg, Graph, HeaderId, TrueId, BodyIds)) {
      BodyEntryId = TrueId;
      FollowId = FalseId;
    } else {
      BodyIds.clear();
      if (collectLinearLoopBody(Cfg, Graph, HeaderId, FalseId, BodyIds)) {
        BodyEntryId = FalseId;
        FollowId = TrueId;
        NegateCondition = true;
      }
    }

    if (BodyEntryId == InvalidGraphNodeId ||
        Graph.getNode(FollowId) == nullptr) {
      continue;
    }

    std::vector<const MutableRegionNode *> BodyNodes;
    BodyNodes.reserve(BodyIds.size());
    for (GraphNodeId BodyId : BodyIds) {
      BodyNodes.push_back(Graph.getNode(BodyId));
    }

    std::vector<GraphNodeId> Members;
    Members.push_back(HeaderId);
    Members.insert(Members.end(), BodyIds.begin(), BodyIds.end());
    if (!cyclicMembersPreserveRegionEntry(R, Graph, HeaderId, Members)) {
      continue;
    }

    StructuredNode WhileNode;
    WhileNode.Kind = StructuredNodeKind::While;
    WhileNode.Block = Tail->Id;
    WhileNode.BreakTarget = graphNodeEntryBlock(Graph, FollowId);
    WhileNode.Condition = Tail->Condition;
    WhileNode.ConditionNegated = NegateCondition;
    WhileNode.Body = buildSequenceNode(Cfg, BodyNodes, Tree);

    collapseNodesAndSyncOverlay(Cfg, Graph, Overlay, Members, Header->Block,
                                Tree.addNode(std::move(WhileNode)),
                                /*SelfLoop=*/true,
                                /*DropRefinementMarks=*/true);
    return true;
  }
  return false;
}

bool reduceLinearWhileWithBreakOnce(const StructuredCFG &Cfg, const Region &R,
                                    MutableRegionGraph &Graph,
                                    StructuredTree &Tree,
                                    RegionOverlay *Overlay,
                                    bool AllowNonBridge) {
  for (GraphNodeId HeaderId : Graph.activeNodes()) {
    const MutableRegionNode *Header = Graph.getNode(HeaderId);
    if (Header == nullptr || Header->Blocks.size() != 1 ||
        Header->Succs.size() != 2) {
      continue;
    }

    const CFGBlock *Tail = Cfg.getBlock(Header->Blocks.back());
    if (Tail == nullptr || Tail->Terminator != TerminatorKind::Branch ||
        Tail->Successors.size() != 2) {
      continue;
    }

    GraphNodeId TrueId = Graph.getNodeForBlock(Tail->Successors[0]);
    GraphNodeId FalseId = Graph.getNodeForBlock(Tail->Successors[1]);
    if (Graph.getNode(TrueId) == nullptr || Graph.getNode(FalseId) == nullptr) {
      continue;
    }

    GraphNodeId BodyEntryId = InvalidGraphNodeId;
    GraphNodeId FollowId = InvalidGraphNodeId;
    bool NegateCondition = false;
    std::vector<LoopBreakSite> BreakSites;
    std::vector<GraphNodeId> BodyIds;
    if (collectLinearLoopBodyWithBreak(Cfg, Graph, HeaderId, TrueId, FalseId,
                                       BodyIds, BreakSites)) {
      BodyEntryId = TrueId;
      FollowId = FalseId;
    } else {
      BodyIds.clear();
      BreakSites.clear();
      if (collectLinearLoopBodyWithBreak(Cfg, Graph, HeaderId, FalseId, TrueId,
                                         BodyIds, BreakSites)) {
        BodyEntryId = FalseId;
        FollowId = TrueId;
        NegateCondition = true;
      }
    }

    if (BodyEntryId == InvalidGraphNodeId || FollowId == InvalidGraphNodeId) {
      continue;
    }
    const bool HasHeaderStatements = !Tail->Statements.empty();
    const bool HasInlineBridge = std::any_of(
        BreakSites.begin(), BreakSites.end(),
        [](const LoopBreakSite &Site) { return Site.InlineBridge; });
    if (!AllowNonBridge && !HasInlineBridge) {
      continue;
    }
    if (HasHeaderStatements && !HasInlineBridge) {
      // Preserve the established statementless-header while schema; only the
      // new exit-bridge inlining path may lower a statementful header into an
      // explicit infinite loop with a break guard below.
      continue;
    }

    std::vector<GraphNodeId> Members;
    Members.push_back(HeaderId);
    Members.insert(Members.end(), BodyIds.begin(), BodyIds.end());
    for (const LoopBreakSite &BreakSite : BreakSites) {
      if (BreakSite.ExitNode == InvalidGraphNodeId ||
          BreakSite.ExitNode == FollowId) {
        continue;
      }
      const MutableRegionNode *ExitNode = Graph.getNode(BreakSite.ExitNode);
      bool LegacyPlaceholderBreak =
          ExitNode != nullptr && ExitNode->ExternalPlaceholder &&
          !BreakSite.EmitGoto && !BreakSite.InlineTerminal &&
          !BreakSite.InlineBridge;
      if ((BreakSite.InlineTerminal || BreakSite.InlineBridge ||
           LegacyPlaceholderBreak) &&
          std::find(Members.begin(), Members.end(), BreakSite.ExitNode) ==
              Members.end()) {
        Members.push_back(BreakSite.ExitNode);
      }
    }
    if (!cyclicMembersPreserveRegionEntry(R, Graph, HeaderId, Members)) {
      continue;
    }

    StructuredNode LoopNode;
    if (HasHeaderStatements) {
      LoopNode.Kind = StructuredNodeKind::InfiniteLoop;
      LoopNode.Block = Header->Blocks.front();
      LoopNode.BreakTarget = graphNodeEntryBlock(Graph, FollowId);
      LoopNode.Body = buildLoopBodyWithBreak(
          Cfg, Graph, BodyIds, BreakSites, Tree, &Header->Blocks, Tail,
          /*HeaderBreakNegate=*/FollowId == FalseId);
    } else {
      LoopNode.Kind = StructuredNodeKind::While;
      LoopNode.Block = Tail->Id;
      LoopNode.BreakTarget = graphNodeEntryBlock(Graph, FollowId);
      LoopNode.Condition = Tail->Condition;
      LoopNode.ConditionNegated = NegateCondition;
      LoopNode.Body =
          buildLoopBodyWithBreak(Cfg, Graph, BodyIds, BreakSites, Tree);
    }

    collapseNodesAndSyncOverlay(Cfg, Graph, Overlay, Members, Header->Block,
                                Tree.addNode(std::move(LoopNode)),
                                /*SelfLoop=*/true,
                                /*DropRefinementMarks=*/true);
    return true;
  }
  return false;
}

bool collectLinearDoWhileBody(const StructuredCFG &Cfg,
                              const MutableRegionGraph &Graph,
                              GraphNodeId EntryId, GraphNodeId LatchId,
                              std::vector<GraphNodeId> &BodyIds) {
  if (EntryId == LatchId) {
    return false;
  }

  std::set<GraphNodeId> Seen;
  GraphNodeId CurrentId = EntryId;
  while (true) {
    if (!Seen.insert(CurrentId).second) {
      return false;
    }

    const MutableRegionNode *Current = Graph.getNode(CurrentId);
    if (Current == nullptr) {
      return false;
    }
    BodyIds.push_back(CurrentId);
    if (CurrentId == LatchId) {
      return true;
    }
    if (Current->Succs.size() != 1) {
      return false;
    }

    GraphNodeId NextId = Current->Succs[0];
    const MutableRegionNode *Next = Graph.getNode(NextId);
    if (Next == nullptr || Next->Preds.size() != 1 ||
        Next->Preds[0] != CurrentId ||
        !isFallthroughTo(Cfg, CurrentId, NextId, Graph)) {
      return false;
    }
    CurrentId = NextId;
  }
}

bool reduceLinearDoWhileOnce(const StructuredCFG &Cfg, const Region &R,
                             MutableRegionGraph &Graph, StructuredTree &Tree,
                             RegionOverlay *Overlay) {
  for (GraphNodeId LatchId : Graph.activeNodes()) {
    const MutableRegionNode *Latch = Graph.getNode(LatchId);
    if (Latch == nullptr || Latch->Blocks.empty() || Latch->Succs.size() != 2) {
      continue;
    }

    const CFGBlock *Tail = Cfg.getBlock(Latch->Blocks.back());
    if (Tail == nullptr || Tail->Terminator != TerminatorKind::Branch ||
        Tail->Successors.size() != 2) {
      continue;
    }

    GraphNodeId TrueId = Graph.getNodeForBlock(Tail->Successors[0]);
    GraphNodeId FalseId = Graph.getNodeForBlock(Tail->Successors[1]);
    if (Graph.getNode(TrueId) == nullptr || Graph.getNode(FalseId) == nullptr) {
      continue;
    }

    GraphNodeId EntryId = InvalidGraphNodeId;
    GraphNodeId FollowId = InvalidGraphNodeId;
    bool NegateCondition = false;
    std::vector<GraphNodeId> BodyIds;
    if (collectLinearDoWhileBody(Cfg, Graph, TrueId, LatchId, BodyIds)) {
      EntryId = TrueId;
      FollowId = FalseId;
    } else {
      BodyIds.clear();
      if (collectLinearDoWhileBody(Cfg, Graph, FalseId, LatchId, BodyIds)) {
        EntryId = FalseId;
        FollowId = TrueId;
        NegateCondition = true;
      }
    }

    const MutableRegionNode *Entry = Graph.getNode(EntryId);
    if (Entry == nullptr || EntryId == FollowId || Entry->Preds.size() < 2 ||
        Graph.getNode(FollowId) == nullptr) {
      continue;
    }

    std::vector<const MutableRegionNode *> BodyNodes;
    BodyNodes.reserve(BodyIds.size());
    bool Valid = true;
    for (GraphNodeId BodyId : BodyIds) {
      const MutableRegionNode *BodyNode = Graph.getNode(BodyId);
      if (BodyNode == nullptr) {
        Valid = false;
        break;
      }
      BodyNodes.push_back(BodyNode);
    }
    if (!Valid) {
      continue;
    }
    if (!cyclicMembersPreserveRegionEntry(R, Graph, EntryId, BodyIds)) {
      continue;
    }

    StructuredNode DoWhileNode;
    DoWhileNode.Kind = StructuredNodeKind::DoWhile;
    DoWhileNode.Block = Tail->Id;
    DoWhileNode.BreakTarget = graphNodeEntryBlock(Graph, FollowId);
    DoWhileNode.Condition = Tail->Condition;
    DoWhileNode.ConditionNegated = NegateCondition;
    DoWhileNode.Body = buildSequenceNode(Cfg, BodyNodes, Tree);
    collapseNodesAndSyncOverlay(Cfg, Graph, Overlay, BodyIds, Entry->Block,
                                Tree.addNode(std::move(DoWhileNode)),
                                /*SelfLoop=*/true,
                                /*DropRefinementMarks=*/true);
    return true;
  }
  return false;
}

bool reduceSelfLoopOnce(const StructuredCFG &Cfg, MutableRegionGraph &Graph,
                        StructuredTree &Tree, RegionOverlay *Overlay) {
  for (GraphNodeId HeaderId : Graph.activeNodes()) {
    const MutableRegionNode *Header = Graph.getNode(HeaderId);
    if (Header == nullptr || Header->Blocks.empty() ||
        !Graph.hasEdge(HeaderId, HeaderId)) {
      continue;
    }

    const CFGBlock *Tail = Cfg.getBlock(Header->Blocks.back());
    if (Tail == nullptr) {
      continue;
    }

    StructuredNode LoopNode;
    LoopNode.Block = Tail->Id;
    LoopNode.Body = buildLoopBody(Cfg, *Header, Tree);

    if (Header->Succs.size() == 1 && Tail->Successors.size() == 1) {
      LoopNode.Kind = StructuredNodeKind::InfiniteLoop;
    } else if ((Header->Succs.size() == 2 ||
                (Header->Succs.size() == 1 &&
                 Header->ExternalSuccs.size() == 1)) &&
               Tail->Terminator == TerminatorKind::Branch &&
               Tail->Successors.size() == 2) {
      bool HeadControlled = Tail->Statements.empty();
      if (Tail->Successors[0] == Header->Blocks.front()) {
        LoopNode.Kind = HeadControlled ? StructuredNodeKind::While
                                       : StructuredNodeKind::DoWhile;
        LoopNode.Condition = Tail->Condition;
        LoopNode.BreakTarget = Tail->Successors[1];
      } else if (Tail->Successors[1] == Header->Blocks.front()) {
        LoopNode.Kind = HeadControlled ? StructuredNodeKind::While
                                       : StructuredNodeKind::DoWhile;
        LoopNode.Condition = Tail->Condition;
        LoopNode.ConditionNegated = true;
        LoopNode.BreakTarget = Tail->Successors[0];
      } else {
        continue;
      }
    } else {
      continue;
    }

    foldTrailingContinueBreakIfToDoWhile(LoopNode, Tree);
    collapseNodesAndSyncOverlay(Cfg, Graph, Overlay, {HeaderId}, Header->Block,
                                Tree.addNode(std::move(LoopNode)),
                                /*SelfLoop=*/true,
                                /*DropRefinementMarks=*/true);
    return true;
  }
  return false;
}

std::vector<VirtualEdge>
collectVirtualizableEdges(const Region &R, const MutableRegionGraph &Graph) {
  std::vector<VirtualEdge> Edges;
  for (const MutableRegionNode &Node : Graph.nodes()) {
    if (!Node.Active) {
      continue;
    }
    for (GraphNodeId Succ : Node.Succs) {
      const MutableRegionNode *SuccNode = Graph.getNode(Succ);
      if (SuccNode == nullptr || !SuccNode->Active) {
        continue;
      }
      BlockId FromBlock =
          Node.Blocks.empty() ? InvalidBlockId : Node.Blocks.back();
      BlockId ToBlock =
          SuccNode->Blocks.empty() ? InvalidBlockId : SuccNode->Blocks.front();
      if (R.Kind == RegionKind::Acyclic && ToBlock == R.Follow) {
        continue;
      }
      VirtualEdgeKind Kind = VirtualEdgeKind::Goto;
      if (R.Kind == RegionKind::NaturalLoop && ToBlock == R.Head) {
        Kind = VirtualEdgeKind::Continue;
      }
      Edges.push_back({Node.Id, Succ, FromBlock, ToBlock, Kind});
    }
  }
  return Edges;
}

std::vector<VirtualEdge> collectOverlayVirtualizableEdges(
    const Region &R, const MutableRegionGraph &Graph,
    const RegionOverlay *Overlay) {
  if (Overlay == nullptr || Overlay->manager() == nullptr) {
    return collectVirtualizableEdges(R, Graph);
  }

  std::map<OverlayNodeKey, GraphNodeId> NodeBySource;
  for (const MutableRegionNode &Node : Graph.nodes()) {
    if (!Node.Active) {
      continue;
    }
    for (const OverlayNodeKey &Source : Node.SourceNodes) {
      NodeBySource.emplace(Source, Node.Id);
    }
  }

  std::vector<VirtualEdge> Edges;
  std::map<OverlayNodeKey, unsigned> NodeOrder =
      Overlay->manager()->quasiTopologicalNodeOrder(Overlay->id());
  for (const OverlayViewEdge &Edge :
       Overlay->manager()->quotientEdgesAcyclic(
           Overlay->id(), /*IncludeSuccessors=*/true, NodeOrder)) {
    if (!Edge.sourcesMember()) {
      continue;
    }
    OverlayNodeKey FromNode = Overlay->manager()->nodeKey(Edge.From);
    auto FromIt = NodeBySource.find(FromNode);
    if (FromIt == NodeBySource.end()) {
      continue;
    }

    OverlayNodeKey ToNode =
        Edge.targetsMember() ? Overlay->manager()->nodeKey(Edge.To)
                             : Edge.targetNode();
    auto ToIt = NodeBySource.find(ToNode);
    if (ToIt == NodeBySource.end()) {
      continue;
    }

    const MutableRegionNode *FromGraphNode = Graph.getNode(FromIt->second);
    const MutableRegionNode *ToGraphNode = Graph.getNode(ToIt->second);
    if (FromGraphNode == nullptr || ToGraphNode == nullptr ||
        FromGraphNode->ExternalPlaceholder || !FromGraphNode->Active ||
        !ToGraphNode->Active) {
      continue;
    }
    if (!Graph.hasEdge(FromGraphNode->Id, ToGraphNode->Id)) {
      continue;
    }

    BlockId FromBlock = FromGraphNode->Blocks.empty()
                            ? InvalidBlockId
                            : FromGraphNode->Blocks.back();
    BlockId ToBlock = ToGraphNode->Blocks.empty()
                          ? InvalidBlockId
                          : ToGraphNode->Blocks.front();
    if (R.Kind == RegionKind::Acyclic && ToBlock == R.Follow) {
      continue;
    }
    VirtualEdgeKind Kind = VirtualEdgeKind::Goto;
    if (R.Kind == RegionKind::NaturalLoop && ToBlock == R.Head) {
      Kind = VirtualEdgeKind::Continue;
    }
    Edges.push_back(
        {FromGraphNode->Id, ToGraphNode->Id, FromBlock, ToBlock, Kind});
  }

  return Edges;
}

std::vector<VirtualEdge>
filterByAngrLastResortPriority(const Region &R,
                               const MutableRegionGraphAnalysis &Analysis,
                               const std::vector<VirtualEdge> &Edges,
                               bool IncludeAcyclicDroppedEdges = true) {
  // Match Angr Phoenix's last-resort buckets: prefer edges where neither end
  // dominates the other, then edges whose source does not dominate the target,
  // then the remaining edges. If the root acyclic view had to drop
  // cycle-closing edges, use them only after the Angr buckets are empty. The
  // final per-bucket order is still delegated to Phoenix/SAILR.
  std::vector<VirtualEdge> NoDominanceEdges;
  std::vector<VirtualEdge> SecondaryEdges;
  std::vector<VirtualEdge> OtherEdges;

  for (const VirtualEdge &Edge : Edges) {
    bool FromDominatesTo = Analysis.dominates(Edge.From, Edge.To);
    bool ToDominatesFrom = Analysis.dominates(Edge.To, Edge.From);
    if (!FromDominatesTo && !ToDominatesFrom) {
      NoDominanceEdges.push_back(Edge);
    } else if (!FromDominatesTo) {
      SecondaryEdges.push_back(Edge);
    } else {
      OtherEdges.push_back(Edge);
    }
  }

  if (!NoDominanceEdges.empty()) {
    return NoDominanceEdges;
  }
  if (!SecondaryEdges.empty()) {
    return SecondaryEdges;
  }
  if (!OtherEdges.empty()) {
    return OtherEdges;
  }
  if (IncludeAcyclicDroppedEdges && R.Kind == RegionKind::Root) {
    return Analysis.AcyclicDroppedEdges;
  }
  return {};
}

std::map<GraphNodeId, std::vector<VirtualEdge>>
groupVirtualEdgesBySource(const MutableRegionGraph &Graph) {
  std::map<GraphNodeId, std::vector<VirtualEdge>> Result;
  for (const VirtualEdge &Edge : Graph.virtualEdges()) {
    Result[Edge.From].push_back(Edge);
  }
  return Result;
}

void syncVirtualEdgesToOverlay(const MutableRegionGraph &Graph,
                               RegionOverlay &Overlay) {
  OverlayManager *Manager = Overlay.manager();
  if (Manager == nullptr) {
    return;
  }
  for (const VirtualEdge &Edge : Graph.virtualEdges()) {
    if (Edge.FromBlock == InvalidBlockId || Edge.ToBlock == InvalidBlockId) {
      continue;
    }
    Manager->detachNodeEdge(OverlayNodeKey::block(Edge.FromBlock),
                            OverlayNodeKey::block(Edge.ToBlock));
  }
}

void applyOverlayNodeOrder(const MutableRegionGraph &Graph,
                           const RegionOverlay *Overlay,
                           MutableRegionGraphAnalysis &Analysis) {
  if (Overlay == nullptr || Overlay->manager() == nullptr) {
    return;
  }

  std::map<OverlayNodeKey, unsigned> OverlayOrder =
      Overlay->manager()->quasiTopologicalNodeOrder(Overlay->id());
  if (OverlayOrder.empty()) {
    return;
  }

  std::map<GraphNodeId, unsigned> MappedOrder = Analysis.NodeOrder;
  for (GraphNodeId Id : Graph.activeNodes()) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    if (Node == nullptr || Node->SourceNodes.empty()) {
      continue;
    }

    unsigned Best = std::numeric_limits<unsigned>::max();
    bool Found = false;
    for (const OverlayNodeKey &Source : Node->SourceNodes) {
      auto It = OverlayOrder.find(Source);
      if (It == OverlayOrder.end()) {
        continue;
      }
      Best = std::min(Best, It->second);
      Found = true;
    }
    if (Found) {
      MappedOrder[Id] = Best;
    }
  }
  Analysis.NodeOrder = std::move(MappedOrder);
}

std::vector<OverlayNodeKey>
collectSourceNodesForCollapse(const MutableRegionGraph &Graph,
                              const std::vector<GraphNodeId> &Members) {
  std::vector<OverlayNodeKey> SourceNodes;
  auto AppendUnique = [&](const OverlayNodeKey &Key) {
    if (std::find(SourceNodes.begin(), SourceNodes.end(), Key) ==
        SourceNodes.end()) {
      SourceNodes.push_back(Key);
    }
  };
  for (GraphNodeId Id : Members) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    if (Node == nullptr || !Node->Active) {
      continue;
    }
    for (const OverlayNodeKey &Key : Node->SourceNodes) {
      AppendUnique(Key);
    }
  }
  return SourceNodes;
}

bool isSameStructuredSource(const std::vector<OverlayNodeKey> &SourceNodes,
                            RegionId Region, NodeId Root) {
  return SourceNodes.size() == 1 &&
         SourceNodes.front() == OverlayNodeKey::structured(Root, Region);
}

GraphNodeId collapseNodesAndSyncOverlay(const StructuredCFG &Cfg,
                                        MutableRegionGraph &Graph,
                                        RegionOverlay *Overlay,
                                        const std::vector<GraphNodeId> &Members,
                                        BlockId RepresentativeBlock,
                                        NodeId StructuredRoot,
                                        bool SelfLoop,
                                        bool DropRefinementMarks,
                                        std::optional<OverlayNodeKey>
                                            AbsorbedSuccessor,
                                        BlockId PreferredTail) {
  std::vector<OverlayNodeKey> SourceNodes =
      Overlay == nullptr ? std::vector<OverlayNodeKey>{}
                         : collectSourceNodesForCollapse(Graph, Members);
  GraphNodeId Collapsed =
      Graph.collapseNodes(Members, RepresentativeBlock, StructuredRoot);
  if (Collapsed != InvalidGraphNodeId) {
    if (MutableRegionNode *CollapsedNode = Graph.getNode(Collapsed)) {
      // collapseNodes selects a tail from the mutable graph edges, but a
      // member's TailBlock can still refer to a block whose only physical CFG
      // successors were virtualized away or absorbed into the merged node.
      // Validate only against the collapsed node's live outgoing targets.
      llvm::SmallDenseSet<BlockId> BlockSet;
      for (BlockId Block : CollapsedNode->Blocks) {
        BlockSet.insert(Block);
      }
      llvm::SmallDenseSet<BlockId> ActiveOutgoingTargets;
      for (GraphNodeId SuccId : CollapsedNode->Succs) {
        const MutableRegionNode *Succ = Graph.getNode(SuccId);
        if (Succ == nullptr || Succ->Blocks.empty()) {
          continue;
        }
        BlockId Target = Succ->Blocks.front();
        if (BlockSet.count(Target) == 0) {
          ActiveOutgoingTargets.insert(Target);
        }
      }
      for (BlockId Target : CollapsedNode->ExternalSuccs) {
        if (BlockSet.count(Target) == 0) {
          ActiveOutgoingTargets.insert(Target);
        }
      }
      auto IsTerminalBlock = [&](BlockId Block) {
        const CFGBlock *CfgBlock = Cfg.getBlock(Block);
        return CfgBlock != nullptr &&
               (CfgBlock->Terminator == TerminatorKind::Return ||
                CfgBlock->Terminator == TerminatorKind::Unreachable);
      };
      auto MatchesActiveOutgoingTarget = [&](BlockId Block) {
        const CFGBlock *CfgBlock = Cfg.getBlock(Block);
        if (CfgBlock == nullptr) {
          return false;
        }
        for (BlockId Succ : CfgBlock->Successors) {
          if (ActiveOutgoingTargets.count(Succ) != 0) {
            return true;
          }
        }
        return false;
      };
      // A collapsed loop (or any node that still has live outgoing edges) must
      // never use an absorbed terminal leaf as its TailBlock.  Those leaves
      // were already rendered inside the structured body; selecting one makes
      // appendFallbackNode emit a duplicate Return/Unreachable after the loop.
      const bool IsLoopFold = PreferredTail != InvalidBlockId;
      const bool HasRealOutgoing =
          !CollapsedNode->Succs.empty() || !ActiveOutgoingTargets.empty();
      const bool DisallowTerminalTail = IsLoopFold || HasRealOutgoing;
      auto IsUsableTail = [&](BlockId Block) {
        if (Block == InvalidBlockId || BlockSet.count(Block) == 0) {
          return false;
        }
        return !(DisallowTerminalTail && IsTerminalBlock(Block));
      };
      // Prefer a block that actually drives a still-live outgoing edge of the
      // collapsed node, then the loop's Latch/Head, and only then any other
      // non-terminal block.  Never pick an absorbed terminal leaf for a loop
      // fold or a node with real outgoing edges.
      BlockId OutgoingTail = InvalidBlockId;
      if (MatchesActiveOutgoingTarget(CollapsedNode->TailBlock) &&
          IsUsableTail(CollapsedNode->TailBlock)) {
        OutgoingTail = CollapsedNode->TailBlock;
      }
      if (OutgoingTail == InvalidBlockId) {
        for (auto It = CollapsedNode->Blocks.rbegin();
             It != CollapsedNode->Blocks.rend(); ++It) {
          if (MatchesActiveOutgoingTarget(*It) && IsUsableTail(*It)) {
            OutgoingTail = *It;
            break;
          }
        }
      }
      BlockId NewTail = InvalidBlockId;
      if (OutgoingTail != InvalidBlockId) {
        NewTail = OutgoingTail;
      } else if (IsLoopFold && IsUsableTail(PreferredTail)) {
        NewTail = PreferredTail;
      } else if (IsUsableTail(CollapsedNode->TailBlock)) {
        NewTail = CollapsedNode->TailBlock;
      } else if (!CollapsedNode->Blocks.empty()) {
        for (auto It = CollapsedNode->Blocks.rbegin();
             It != CollapsedNode->Blocks.rend(); ++It) {
          if (IsUsableTail(*It)) {
            NewTail = *It;
            break;
          }
        }
      }
      if (NewTail != InvalidBlockId) {
        CollapsedNode->TailBlock = NewTail;
      }
    }
  }
  if (Overlay == nullptr || Collapsed == InvalidGraphNodeId ||
      StructuredRoot == InvalidNodeId || SourceNodes.empty()) {
    if (Overlay != nullptr && Collapsed != InvalidGraphNodeId &&
        StructuredRoot == InvalidNodeId && !SourceNodes.empty()) {
      syncVirtualEdgesToOverlay(Graph, *Overlay);
      bool AllBlockNodes = true;
      for (const OverlayNodeKey &Key : SourceNodes) {
        if (!Key.isBlock()) {
          AllBlockNodes = false;
          break;
        }
      }
      OverlayNodeKey RepresentativeKey =
          OverlayNodeKey::block(RepresentativeBlock);
      bool HasRepresentative =
          AllBlockNodes &&
          std::find(SourceNodes.begin(), SourceNodes.end(),
                    RepresentativeKey) != SourceNodes.end();
      if (HasRepresentative && Overlay->manager() != nullptr) {
        Overlay->manager()->mergeBlockMembers(Overlay->id(), SourceNodes,
                                              RepresentativeBlock);
        if (MutableRegionNode *CollapsedNode = Graph.getNode(Collapsed)) {
          CollapsedNode->SourceNodes = {RepresentativeKey};
        }
      }
    }
    return Collapsed;
  }

  syncVirtualEdgesToOverlay(Graph, *Overlay);
  if (!isSameStructuredSource(SourceNodes, Overlay->id(), StructuredRoot)) {
    Overlay->replaceNodes(SourceNodes, StructuredRoot, AbsorbedSuccessor,
                          SelfLoop);
  } else if (AbsorbedSuccessor) {
    Overlay->absorbSuccessorInto(
        OverlayEdgeEndpoint::external(*AbsorbedSuccessor),
        OverlayEdgeEndpoint::member(
            OverlayMember::structured(StructuredRoot, Overlay->id())));
  }
  if (DropRefinementMarks) {
    Overlay->dropEdgeMarksFrom(
        OverlayNodeKey::structured(StructuredRoot, Overlay->id()),
        "cyclic_refinement_outgoing");
  }

  // After the shared graph has been replaced, the next reducer step must refer
  // to the new structured overlay node, not to blocks that no longer exist.
  MutableRegionNode *CollapsedNode = Graph.getNode(Collapsed);
  if (CollapsedNode != nullptr) {
    CollapsedNode->SourceNodes = {
        OverlayNodeKey::structured(StructuredRoot, Overlay->id())};
  }
  return Collapsed;
}

void appendControlTransfer(StructuredNode &Root, StructuredTree &Tree,
                           BlockId Target, VirtualEdgeKind Kind) {
  if (Target == InvalidBlockId) {
    return;
  }

  Root.Children.push_back(Tree.addNode(makeControlTransfer(Target, Kind)));
}

bool isTerminalBlock(const StructuredCFG &Cfg, BlockId Target) {
  const CFGBlock *Block = Cfg.getBlock(Target);
  return Block != nullptr && (Block->Terminator == TerminatorKind::Return ||
                              Block->Terminator == TerminatorKind::Unreachable);
}

bool allSuccessorsAreTerminal(const StructuredCFG &Cfg, const Region &R) {
  if (R.Successors.empty()) {
    return false;
  }
  for (BlockId Succ : R.Successors) {
    if (!isTerminalBlock(Cfg, Succ)) {
      return false;
    }
  }
  return true;
}

VirtualEdgeKind classifyNaturalLoopExit(const StructuredCFG &Cfg,
                                        const Region &R, BlockId Target) {
  if (R.Kind == RegionKind::NaturalLoop) {
    if (Target == R.Head) {
      return VirtualEdgeKind::Continue;
    }
    if (containsBlock(R.Blocks, Target)) {
      // Targets that are still members of the loop body are internal labels,
      // not loop exits.  Classifying them as break/continue loses the
      // structured label or breaks out of the wrong construct.
      return VirtualEdgeKind::Goto;
    }
    if (R.Successors.size() == 1 && R.Successors.front() == Target) {
      return VirtualEdgeKind::Break;
    }
  }
  return VirtualEdgeKind::Goto;
}

VirtualEdgeKind classifyNaturalLoopExitInsideSwitch(const StructuredCFG &Cfg,
                                                    const Region &R,
                                                    BlockId Target) {
  (void)Cfg;
  if (R.Kind == RegionKind::NaturalLoop && Target == R.Head) {
    return VirtualEdgeKind::Continue;
  }
  // A plain `break` inside a switch exits the switch, not the enclosing
  // loop.  Loop exits reached from a switch arm must stay targeted gotos
  // (or continue when the target is the loop head).
  return VirtualEdgeKind::Goto;
}

bool hasSuccessorTarget(const CFGBlock &Block, BlockId Target) {
  return std::find(Block.Successors.begin(), Block.Successors.end(), Target) !=
         Block.Successors.end();
}

bool blockTargetsBlock(const CFGBlock &Block, BlockId Target) {
  if (hasSuccessorTarget(Block, Target)) {
    return true;
  }
  if (Block.Terminator == TerminatorKind::Switch) {
    for (const SwitchCase &Case : Block.Cases) {
      if (Case.Target == Target) {
        return true;
      }
    }
  }
  return false;
}

bool nodeHasSuccessorTarget(const StructuredCFG &Cfg,
                            const MutableRegionNode &Node, BlockId Target) {
  for (BlockId BlockId : Node.Blocks) {
    const CFGBlock *Block = Cfg.getBlock(BlockId);
    if (Block != nullptr && hasSuccessorTarget(*Block, Target)) {
      return true;
    }
  }
  return false;
}

bool nodeContainsBlock(const MutableRegionNode &Node, BlockId Target) {
  return std::find(Node.Blocks.begin(), Node.Blocks.end(), Target) !=
         Node.Blocks.end();
}

void appendSourceBody(const StructuredCFG &Cfg, const MutableRegionNode &Source,
                      StructuredNode &Sequence, StructuredTree &Tree) {
  if (Source.StructuredRoot != InvalidNodeId) {
    Sequence.Children.push_back(Source.StructuredRoot);
    return;
  }
  for (BlockId Block : Source.Blocks) {
    appendBlockLabel(Block, Sequence, Tree);
    appendBlockBody(Cfg, Block, Sequence, Tree);
  }
}

// Whether the subtree already renders the branch of Block as an If/Switch, so
// rebuilding the branch for a virtualized edge would emit it a second time.
bool nodeTreeRendersBranchAt(const StructuredTree &Tree, NodeId Id,
                             BlockId Block) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if ((Node->Kind == StructuredNodeKind::If ||
       Node->Kind == StructuredNodeKind::Switch ||
       ((Node->Kind == StructuredNodeKind::While ||
         Node->Kind == StructuredNodeKind::DoWhile) &&
        Node->ConditionTree != nullptr)) &&
      Node->Block == Block) {
    return true;
  }
  if ((Node->Kind == StructuredNodeKind::If ||
       Node->Kind == StructuredNodeKind::While ||
       Node->Kind == StructuredNodeKind::DoWhile) &&
      Node->ConditionTree != nullptr && Block != InvalidBlockId) {
    bool Matches = false;
    std::function<void(const StructuredConditionPtr &)> Visit =
        [&](const StructuredConditionPtr &Condition) {
          if (Condition == nullptr || Matches) {
            return;
          }
          if (Condition->NodeKind == StructuredCondition::Kind::Leaf) {
            if (Condition->SourceBlock == Block) {
              Matches = true;
            }
            return;
          }
          Visit(Condition->Left);
          Visit(Condition->Right);
        };
    Visit(Node->ConditionTree);
    if (Matches) {
      return true;
    }
  }
  for (NodeId Child : Node->Children) {
    if (nodeTreeRendersBranchAt(Tree, Child, Block)) {
      return true;
    }
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    if (nodeTreeRendersBranchAt(Tree, Case.Body, Block)) {
      return true;
    }
  }
  return nodeTreeRendersBranchAt(Tree, Node->Then, Block) ||
         nodeTreeRendersBranchAt(Tree, Node->Else, Block) ||
         nodeTreeRendersBranchAt(Tree, Node->Body, Block) ||
         nodeTreeRendersBranchAt(Tree, Node->Default, Block);
}

VirtualEdgeKind virtualEdgeRenderKind(const StructuredCFG &Cfg,
                                      const Region &R,
                                      const VirtualEdge &Edge,
                                      BlockId Target) {
  return Edge.Kind == VirtualEdgeKind::Goto
             ? classifyNaturalLoopExit(Cfg, R, Target)
             : Edge.Kind;
}

bool isStructuredLoopRoot(const StructuredTree &Tree, NodeId Root) {
  const StructuredNode *Node = Tree.getNode(Root);
  if (Node == nullptr) {
    return false;
  }
  return isStructuredLoopKind(Node->Kind) ||
         startsWithStructuredLoop(Tree, Root);
}

bool isOnlyRemainingSourceExit(const MutableRegionGraph &Graph,
                               const StructuredTree &Tree,
                               const MutableRegionNode &Source,
                               const VirtualEdge &Edge) {
  if (Source.StructuredRoot == InvalidNodeId ||
      std::find(Source.Succs.begin(), Source.Succs.end(), Edge.To) ==
          Source.Succs.end()) return false;
  if (Source.Succs.size() == 1) return true;
  for (GraphNodeId SuccId : Source.Succs) {
    if (SuccId == Edge.To) continue;
    const MutableRegionNode *Succ = Graph.getNode(SuccId);
    if (Succ == nullptr || Succ->Blocks.empty() ||
        !nodeTreeContainsBlock(Tree, Source.StructuredRoot,
                               Succ->Blocks.front())) return false;
  }
  return true;
}

NodeId appendStructuredSourceExit(const MutableRegionGraph &Graph,
                                  const MutableRegionNode &Source,
                                  const VirtualEdge &Edge,
                                  VirtualEdgeKind RenderKind,
                                  StructuredTree &Tree) {
  if (Source.StructuredRoot == InvalidNodeId ||
      !isOnlyRemainingSourceExit(Graph, Tree, Source, Edge))
    return InvalidNodeId;
  StructuredNode Sequence;
  Sequence.Kind = StructuredNodeKind::Sequence;
  Sequence.Children.push_back(Source.StructuredRoot);
  VirtualEdgeKind ExitKind =
      startsWithStructuredLoop(Tree, Source.StructuredRoot)
          ? VirtualEdgeKind::Goto
          : RenderKind;
  Sequence.Children.push_back(
      Tree.addNode(makeSyntheticExitTransfer(Edge.ToBlock, ExitKind)));
  return Tree.addNode(std::move(Sequence));
}

NodeId prepareStructuredVirtualizedSource(
    const StructuredCFG &Cfg, const Region &R,
    const MutableRegionNode &Source, const VirtualEdge &Edge, BlockId TailId,
    VirtualEdgeKind RenderKind, const MutableRegionGraph &Graph,
    StructuredTree &Tree, bool &Handled) {
  Handled = false;
  if (Source.StructuredRoot == InvalidNodeId) return InvalidNodeId;
  const CFGBlock *Tail = Cfg.getBlock(TailId);
  const bool TailIsBranchOrSwitch =
      Tail != nullptr && (Tail->Terminator == TerminatorKind::Branch ||
                          Tail->Terminator == TerminatorKind::Switch);
  if (TailIsBranchOrSwitch) {
    // The source root may already contain synthetic transfers to Edge.ToBlock
    // from an earlier block (for example after merging a structured source
    // with the next block).  Those unrelated transfers must not suppress the
    // branch that still has to be emitted for TailId itself.
    if (nodeTreeRendersBranchAt(Tree, Source.StructuredRoot, TailId)) {
      const bool TargetRendered =
          nodeTreeContainsBlock(Tree, Source.StructuredRoot, Edge.ToBlock) ||
          structuredSwitchRendersTarget(Tree, Source.StructuredRoot, TailId,
                                        Edge.ToBlock);
      if (!TargetRendered) {
        NodeId Rewritten = rewriteStructuredSourceTargetTransfer(
            Tree, Source.StructuredRoot, Edge.ToBlock, RenderKind);
        if (Rewritten != InvalidNodeId) {
          Handled = true;
          return Rewritten;
        }
        NodeId Exit =
            appendStructuredSourceExit(Graph, Source, Edge, RenderKind, Tree);
        if (Exit != InvalidNodeId) {
          Handled = true;
          return Exit;
        }
        return InvalidNodeId;
      }
      if (nodeTreeContainsBlock(Tree, Source.StructuredRoot, Edge.ToBlock)) {
        Handled = true;
        return Source.StructuredRoot;
      }
      NodeId Rewritten = rewriteStructuredSourceTargetTransfer(
          Tree, Source.StructuredRoot, Edge.ToBlock, RenderKind);
      Handled = true;
      return Rewritten != InvalidNodeId ? Rewritten : Source.StructuredRoot;
    }
    if (nodeTreeContainsControlAtBlock(Tree, Source.StructuredRoot, TailId)) {
      NodeId Rewritten = rewriteStructuredSourceTargetTransfer(
          Tree, Source.StructuredRoot, Edge.ToBlock, RenderKind);
      if (Rewritten != InvalidNodeId) {
        Handled = true;
        return Rewritten;
      }
      // The TailId control is already rendered in the source root; only a
      // structured loop root can safely append the remaining exit after it.
      if (isStructuredLoopRoot(Tree, Source.StructuredRoot)) {
        NodeId Exit =
            appendStructuredSourceExit(Graph, Source, Edge, RenderKind, Tree);
        if (Exit != InvalidNodeId) {
          Handled = true;
          return Exit;
        }
      }
      return InvalidNodeId;
    }
    // The TailId branch/control is not rendered anywhere in the source root.
    // A nested loop elsewhere in the tree must not let an unrelated earlier
    // synthetic transfer suppress the condition that still has to be emitted
    // for TailId; let the caller rebuild that branch normally.
    return InvalidNodeId;
  }
  if (nodeTreeContainsBlock(Tree, Source.StructuredRoot, Edge.ToBlock) ||
      structuredSwitchRendersTarget(Tree, Source.StructuredRoot, TailId,
                                    Edge.ToBlock)) {
    Handled = true; return Source.StructuredRoot;
  }
  NodeId Rewritten = rewriteStructuredSourceTargetTransfer(
      Tree, Source.StructuredRoot, Edge.ToBlock, RenderKind);
  if (Rewritten != InvalidNodeId) { Handled = true; return Rewritten; }
  if (isStructuredLoopRoot(Tree, Source.StructuredRoot) ||
      nodeTreeRendersBranchAt(Tree, Source.StructuredRoot, TailId) ||
      nodeTreeContainsControlAtBlock(Tree, Source.StructuredRoot, TailId) ||
      nodeTreeContainsBlock(Tree, Source.StructuredRoot, TailId)) {
    NodeId Exit =
        appendStructuredSourceExit(Graph, Source, Edge, RenderKind, Tree);
    if (Exit != InvalidNodeId) {
      Handled = true;
      return Exit;
    }
  }
  return InvalidNodeId;
}

NodeId buildVirtualizedComposedBranchSource(
    const MutableRegionNode &Source, const VirtualEdge &Edge, const Region &R,
    const StructuredCFG &Cfg, const MutableRegionGraph &Graph,
    StructuredTree &Tree) {
  if (Source.BranchCondition == nullptr ||
      Source.BranchTrueTarget == InvalidBlockId ||
      Source.BranchFalseTarget == InvalidBlockId) {
    return InvalidNodeId;
  }
  auto MatchesTarget = [&](BlockId TargetBlock) {
    if (TargetBlock == InvalidBlockId) {
      return false;
    }
    if (TargetBlock == Edge.ToBlock) {
      return true;
    }
    GraphNodeId TargetId = Graph.getNodeForBlock(TargetBlock);
    return TargetId != InvalidGraphNodeId && TargetId == Edge.To;
  };
  bool RemovedTrue = MatchesTarget(Source.BranchTrueTarget);
  bool RemovedFalse = MatchesTarget(Source.BranchFalseTarget);
  if (RemovedTrue == RemovedFalse) {
    return InvalidNodeId;
  }
  BlockId KeptTarget = RemovedTrue ? Source.BranchFalseTarget
                                   : Source.BranchTrueTarget;
  BlockId RemovedTarget = RemovedTrue ? Source.BranchTrueTarget
                                      : Source.BranchFalseTarget;
  VirtualEdgeKind RenderKind =
      virtualEdgeRenderKind(Cfg, R, Edge, RemovedTarget);
  StructuredNode Sequence;
  Sequence.Kind = StructuredNodeKind::Sequence;
  appendSourceBody(Cfg, Source, Sequence, Tree);
  StructuredNode IfNode;
  IfNode.Kind = StructuredNodeKind::If;
  IfNode.Block =
      Source.Blocks.empty() ? InvalidBlockId : Source.Blocks.front();
  IfNode.ConditionTree = Source.BranchCondition;
  IfNode.ConditionNegated = RemovedFalse;
  IfNode.TrueTarget = Source.BranchTrueTarget;
  IfNode.FalseTarget = Source.BranchFalseTarget;
  IfNode.Then = Tree.addNode(makeControlTransfer(RemovedTarget, RenderKind));
  Sequence.Children.push_back(Tree.addNode(std::move(IfNode)));
  Sequence.Children.push_back(Tree.addNode(makeControlTransfer(
      KeptTarget, classifyNaturalLoopExit(Cfg, R, KeptTarget))));
  return Tree.addNode(std::move(Sequence));
}

NodeId buildVirtualizedBranchSource(const CFGBlock &Tail,
                                    const MutableRegionNode &Source,
                                    const VirtualEdge &Edge, const Region &R,
                                    const StructuredCFG &Cfg,
                                    const MutableRegionGraph &Graph,
                                    StructuredTree &Tree) {
  VirtualEdgeKind RenderKind =
      virtualEdgeRenderKind(Cfg, R, Edge, Edge.ToBlock);

  bool Handled = false;
  NodeId Prepared = prepareStructuredVirtualizedSource(
      Cfg, R, Source, Edge, Tail.Id, RenderKind, Graph, Tree, Handled);
  if (Handled) return Prepared;

  // If the source root already renders the TailId branch/control, rebuilding
  // it unconditionally would duplicate the condition.  Abandon this
  // virtualization instead of masking the prepare failure as Handled.
  if (nodeTreeRendersBranchAt(Tree, Source.StructuredRoot, Tail.Id) ||
      nodeTreeContainsControlAtBlock(Tree, Source.StructuredRoot, Tail.Id)) {
    return InvalidNodeId;
  }
  if (Source.StructuredRoot != InvalidNodeId &&
      !nodeTreeContainsKind(Tree, Source.StructuredRoot,
                            StructuredNodeKind::BasicBlock) &&
      !nodeTreeContainsKind(Tree, Source.StructuredRoot,
                            StructuredNodeKind::Label)) {
    // A prebuilt loop shell with no rendered source blocks would make
    // appendSourceBody() silently drop Source.Blocks.  Treat it as unsafe.
    return InvalidNodeId;
  }

  bool RemovedTrue = Tail.Successors[0] == Edge.ToBlock;
  bool RemovedFalse = Tail.Successors[1] == Edge.ToBlock;
  if (!RemovedTrue && !RemovedFalse) {
    return InvalidNodeId;
  }

  BlockId KeptTarget = RemovedTrue ? Tail.Successors[1] : Tail.Successors[0];
  StructuredNode Sequence;
  Sequence.Kind = StructuredNodeKind::Sequence;
  appendSourceBody(Cfg, Source, Sequence, Tree);

  StructuredNode IfNode;
  IfNode.Kind = StructuredNodeKind::If;
  IfNode.Block = Tail.Id;
  IfNode.Condition = Tail.Condition;
  IfNode.ConditionNegated = RemovedFalse;
  if (!Tail.Successors.empty()) {
    IfNode.TrueTarget = Tail.Successors[0];
  }
  if (Tail.Successors.size() > 1) {
    IfNode.FalseTarget = Tail.Successors[1];
  }
  IfNode.Then = Tree.addNode(makeControlTransfer(Edge.ToBlock, RenderKind));
  Sequence.Children.push_back(Tree.addNode(std::move(IfNode)));
  Sequence.Children.push_back(Tree.addNode(makeControlTransfer(
      KeptTarget, classifyNaturalLoopExit(Cfg, R, KeptTarget))));
  return Tree.addNode(std::move(Sequence));
}

NodeId buildTerminalBlockBody(const StructuredCFG &Cfg, BlockId Target,
                              StructuredTree &Tree) {
  const CFGBlock *TargetBlock = Cfg.getBlock(Target);
  if (TargetBlock == nullptr ||
      (TargetBlock->Terminator != TerminatorKind::Return &&
       TargetBlock->Terminator != TerminatorKind::Unreachable)) {
    return InvalidNodeId;
  }

  StructuredNode Body;
  Body.Kind = StructuredNodeKind::Sequence;
  appendBlockBody(Cfg, Target, Body, Tree);

  StructuredNode Terminal;
  Terminal.Kind = TargetBlock->Terminator == TerminatorKind::Return
                      ? StructuredNodeKind::Return
                      : StructuredNodeKind::Unreachable;
  Body.Children.push_back(Tree.addNode(std::move(Terminal)));
  return Tree.addNode(std::move(Body));
}

NodeId buildSwitchTargetBody(const StructuredCFG &Cfg, const Region &R,
                             BlockId Target, VirtualEdgeKind Kind,
                             StructuredTree &Tree) {
  if (NodeId TerminalBody = buildTerminalBlockBody(Cfg, Target, Tree);
      TerminalBody != InvalidNodeId) {
    return TerminalBody;
  }
  if (Kind == VirtualEdgeKind::Break ||
      Kind == VirtualEdgeKind::Goto) {
    Kind = classifyNaturalLoopExitInsideSwitch(Cfg, R, Target);
  }
  return Tree.addNode(makeControlTransfer(Target, Kind));
}

NodeId buildVirtualizedSwitchSource(const CFGBlock &Tail,
                                    const MutableRegionNode &Source,
                                    const VirtualEdge &Edge, const Region &R,
                                    const StructuredCFG &Cfg,
                                    const MutableRegionGraph &Graph,
                                    StructuredTree &Tree) {
  VirtualEdgeKind EdgeRenderKind =
      virtualEdgeRenderKind(Cfg, R, Edge, Edge.ToBlock);
  bool Handled = false;
  NodeId Prepared = prepareStructuredVirtualizedSource(
      Cfg, R, Source, Edge, Tail.Id, EdgeRenderKind, Graph, Tree, Handled);
  if (Handled) return Prepared;

  // Likewise, a switch branch that is already rendered in the source root must
  // not be rebuilt as a second switch when the virtualized exit could not be
  // rewritten or appended.
  if (nodeTreeRendersBranchAt(Tree, Source.StructuredRoot, Tail.Id) ||
      nodeTreeContainsControlAtBlock(Tree, Source.StructuredRoot, Tail.Id)) {
    return InvalidNodeId;
  }

  if (R.Kind == RegionKind::NaturalLoop) {
    if (Source.StructuredRoot != InvalidNodeId &&
        sourceContainsStructuredSwitch(Source, Tree)) {
      return InvalidNodeId;
    }

    bool Matched = false;
    if (!Tail.Successors.empty() && Tail.Successors[0] == Edge.ToBlock) {
      Matched = true;
    }
    for (const SwitchCase &Case : Tail.Cases) {
      Matched |= Case.Target == Edge.ToBlock;
    }
    if (!Matched) {
      return InvalidNodeId;
    }

    StructuredNode Sequence;
    Sequence.Kind = StructuredNodeKind::Sequence;
    appendSourceBody(Cfg, Source, Sequence, Tree);

    StructuredNode SwitchNode;
    SwitchNode.Kind = StructuredNodeKind::Switch;
    SwitchNode.Block = Tail.Id;
    SwitchNode.Condition = Tail.Condition;

    auto TransferKindFor = [&](BlockId Target) {
      if (Target == Edge.ToBlock) {
        return EdgeRenderKind;
      }
      return classifyNaturalLoopExit(Cfg, R, Target);
    };

    if (!Tail.Successors.empty()) {
      SwitchNode.DefaultTarget = Tail.Successors[0];
      SwitchNode.Default =
          buildSwitchTargetBody(Cfg, R, Tail.Successors[0],
                                TransferKindFor(Tail.Successors[0]), Tree);
    }
    for (const SwitchCase &Case : Tail.Cases) {
      NodeId CaseBody = buildSwitchTargetBody(
          Cfg, R, Case.Target, TransferKindFor(Case.Target), Tree);
      SwitchNode.StructuredCases.push_back({Case.Value, Case.Target, CaseBody});
    }

    Sequence.Children.push_back(Tree.addNode(std::move(SwitchNode)));
    return Tree.addNode(std::move(Sequence));
  }

  bool Matched = false;
  if (!Tail.Successors.empty() && Tail.Successors[0] == Edge.ToBlock) {
    Matched = true;
  }
  for (const SwitchCase &Case : Tail.Cases) {
    Matched |= Case.Target == Edge.ToBlock;
  }
  if (!Matched) {
    return InvalidNodeId;
  }

  StructuredNode Sequence;
  Sequence.Kind = StructuredNodeKind::Sequence;
  appendSourceBody(Cfg, Source, Sequence, Tree);

  StructuredNode SwitchNode;
  SwitchNode.Kind = StructuredNodeKind::Switch;
  SwitchNode.Block = Tail.Id;
  SwitchNode.Condition = Tail.Condition;
  SwitchNode.Cases = Tail.Cases;
  if (!Tail.Successors.empty() && Tail.Successors[0] == Edge.ToBlock) {
    SwitchNode.DefaultTarget = Tail.Successors[0];
    SwitchNode.Default =
        Tree.addNode(makeControlTransfer(Edge.ToBlock, EdgeRenderKind));
  }
  for (const SwitchCase &Case : Tail.Cases) {
    if (Case.Target != Edge.ToBlock) {
      continue;
    }
    NodeId CaseBody =
        Tree.addNode(makeControlTransfer(Edge.ToBlock, EdgeRenderKind));
    SwitchNode.StructuredCases.push_back({Case.Value, Case.Target, CaseBody});
  }

  Sequence.Children.push_back(Tree.addNode(std::move(SwitchNode)));
  for (BlockId Succ : Tail.Successors) {
    if (Succ != Edge.ToBlock) {
      Sequence.Children.push_back(Tree.addNode(
          makeControlTransfer(Succ, classifyNaturalLoopExit(Cfg, R, Succ))));
    }
  }
  return Tree.addNode(std::move(Sequence));
}

NodeId buildVirtualizedFallthroughSource(const CFGBlock &Tail,
                                         const MutableRegionNode &Source,
                                         const VirtualEdge &Edge,
                                         const Region &R,
                                         const StructuredCFG &Cfg,
                                         const MutableRegionGraph &Graph,
                                         StructuredTree &Tree) {
  VirtualEdgeKind RenderKind =
      virtualEdgeRenderKind(Cfg, R, Edge, Edge.ToBlock);
  bool Handled = false;
  NodeId Prepared = prepareStructuredVirtualizedSource(
      Cfg, R, Source, Edge, Tail.Id, RenderKind, Graph, Tree, Handled);
  if (Handled) return Prepared;

  if (!hasSuccessorTarget(Tail, Edge.ToBlock)) {
    return InvalidNodeId;
  }

  StructuredNode Sequence;
  Sequence.Kind = StructuredNodeKind::Sequence;
  appendSourceBody(Cfg, Source, Sequence, Tree);
  Sequence.Children.push_back(
      Tree.addNode(makeSyntheticExitTransfer(Edge.ToBlock, RenderKind)));
  return Tree.addNode(std::move(Sequence));
}

NodeId buildVirtualizedSource(const StructuredCFG &Cfg,
                              const MutableRegionNode &Source,
                              const VirtualEdge &Edge, const Region &R,
                              const MutableRegionGraph &Graph,
                              StructuredTree &Tree) {
  if (Source.Blocks.empty()) {
    return InvalidNodeId;
  }

  BlockId TailBlock = Source.TailBlock;
  if (TailBlock == InvalidBlockId || !containsBlock(Source.Blocks, TailBlock)) {
    TailBlock = Source.Blocks.back();
  }
  const CFGBlock *Tail = Cfg.getBlock(TailBlock);
  if (Tail != nullptr && TailBlock != Source.Blocks.back()) {
    const CFGBlock *LastTail = Cfg.getBlock(Source.Blocks.back());
    // Match Switch case targets as well as Branch Successors here so a stale
    // TailBlock on a collapsed source cannot hide the real Switch tail that
    // owns the virtualized edge.
    if (LastTail != nullptr && blockTargetsBlock(*LastTail, Edge.ToBlock) &&
        !blockTargetsBlock(*Tail, Edge.ToBlock)) {
      TailBlock = Source.Blocks.back();
      Tail = LastTail;
    }
  }
  if (Tail == nullptr) {
    return InvalidNodeId;
  }
  if (Source.BranchCondition != nullptr &&
      Source.StructuredRoot == InvalidNodeId) {
    if (NodeId Composed = buildVirtualizedComposedBranchSource(
            Source, Edge, R, Cfg, Graph, Tree);
        Composed != InvalidNodeId) {
      return Composed;
    }
    return InvalidNodeId;
  }
  switch (Tail->Terminator) {
  case TerminatorKind::Branch:
    if (Tail->Successors.size() != 2) {
      return InvalidNodeId;
    }
    return buildVirtualizedBranchSource(*Tail, Source, Edge, R, Cfg, Graph,
                                        Tree);
  case TerminatorKind::Switch:
    return buildVirtualizedSwitchSource(*Tail, Source, Edge, R, Cfg, Graph,
                                        Tree);
  case TerminatorKind::Fallthrough:
    return buildVirtualizedFallthroughSource(*Tail, Source, Edge, R, Cfg, Graph,
                                             Tree);
  case TerminatorKind::Return:
  case TerminatorKind::Unreachable:
    return InvalidNodeId;
  }
  return InvalidNodeId;
}

std::vector<OverlayNodeKey>
overlayNodesForGraphNode(const MutableRegionNode *Node, BlockId FallbackBlock) {
  if (Node != nullptr && !Node->SourceNodes.empty()) {
    return Node->SourceNodes;
  }
  if (FallbackBlock != InvalidBlockId) {
    return {OverlayNodeKey::block(FallbackBlock)};
  }
  return {};
}

void detachOverlayVirtualEdge(RegionOverlay *Overlay,
                              const std::vector<OverlayNodeKey> &FromNodes,
                              const std::vector<OverlayNodeKey> &ToNodes) {
  if (Overlay == nullptr || Overlay->manager() == nullptr) {
    return;
  }
  for (const OverlayNodeKey &From : FromNodes) {
    for (const OverlayNodeKey &To : ToNodes) {
      Overlay->manager()->detachNodeEdge(From, To);
    }
  }
}

void eraseExternalSuccBlock(MutableRegionGraph &Graph, GraphNodeId NodeId,
                            BlockId Target) {
  if (Target == InvalidBlockId) {
    return;
  }
  MutableRegionNode *Node = Graph.getNode(NodeId);
  if (Node == nullptr) {
    return;
  }
  Node->ExternalSuccs.erase(
      std::remove(Node->ExternalSuccs.begin(), Node->ExternalSuccs.end(),
                  Target),
      Node->ExternalSuccs.end());
}

void markOverlayRefinementEdge(RegionOverlay *Overlay,
                               const std::vector<OverlayNodeKey> &FromNodes,
                               const std::vector<OverlayNodeKey> &ToNodes) {
  if (Overlay == nullptr || Overlay->manager() == nullptr) {
    return;
  }
  for (const OverlayNodeKey &From : FromNodes) {
    for (const OverlayNodeKey &To : ToNodes) {
      Overlay->manager()->markNodeEdge(Overlay->id(), From, To,
                                       "cyclic_refinement_outgoing");
    }
  }
}

bool installVirtualizedEdge(const StructuredCFG &Cfg, const Region &R,
                            MutableRegionGraph &Graph, StructuredTree &Tree,
                            RegionOverlay *Overlay,
                            const VirtualEdge &Edge,
                            bool RewriteSource = true) {
  if (!Graph.hasEdge(Edge.From, Edge.To)) {
    return false;
  }

  const MutableRegionNode *Source = Graph.getNode(Edge.From);
  const MutableRegionNode *Target = Graph.getNode(Edge.To);
  std::vector<BlockId> VirtualizedTargets;
  if (Edge.ToBlock != InvalidBlockId) {
    VirtualizedTargets.push_back(Edge.ToBlock);
  }
  if (Target != nullptr && !Target->Blocks.empty() &&
      Target->Blocks.front() != InvalidBlockId &&
      std::find(VirtualizedTargets.begin(), VirtualizedTargets.end(),
                Target->Blocks.front()) == VirtualizedTargets.end()) {
    VirtualizedTargets.push_back(Target->Blocks.front());
  }
  std::vector<OverlayNodeKey> FromNodes =
      overlayNodesForGraphNode(Source, Edge.FromBlock);
  std::vector<OverlayNodeKey> ToNodes =
      overlayNodesForGraphNode(Target, Edge.ToBlock);

  NodeId Replacement = InvalidNodeId;
  if (RewriteSource) {
    if (Source == nullptr) {
      return false;
    }
    Replacement = buildVirtualizedSource(Cfg, *Source, Edge, R, Graph, Tree);
    if (Replacement == InvalidNodeId) {
      // Never delete the graph edge without a replacement that renders the
      // control transfer explicitly.
      return false;
    }
    Graph.setStructuredRoot(Edge.From, Replacement);
  }

  // Angr detaches the graph edge before replace_nodes_both(). This lets the
  // replacement inherit only the remaining real outgoing edges while the
  // rewritten tree keeps the virtualized control transfer explicitly.
  Graph.virtualizeEdge(Edge.From, Edge.To, Edge.Kind);
  for (BlockId TargetBlock : VirtualizedTargets) {
    eraseExternalSuccBlock(Graph, Edge.From, TargetBlock);
  }
  detachOverlayVirtualEdge(Overlay, FromNodes, ToNodes);

  if (Overlay != nullptr && Replacement != InvalidNodeId &&
      !FromNodes.empty()) {
    Overlay->replaceNodes(FromNodes, Replacement);
    Graph.setSourceNodes(
        Edge.From, {OverlayNodeKey::structured(Replacement, Overlay->id())});
  }
  return true;
}

bool rewriteLoopSuccessorExits(const StructuredCFG &Cfg,
                               const Region &LoopRegion,
                               const std::set<GraphNodeId> &Members,
                               BlockId FollowBlock, GraphNodeId HeadId,
                               MutableRegionGraph &Graph,
                               StructuredTree &Tree, RegionOverlay *Overlay) {
  if (Overlay == nullptr || FollowBlock == InvalidBlockId) {
    return false;
  }

  bool Changed = false;
  for (GraphNodeId SourceId : Members) {
    const MutableRegionNode *Source = Graph.getNode(SourceId);
    if (Source == nullptr || SourceId == HeadId ||
        Source->TailBlock == LoopRegion.Latch) {
      continue;
    }

    for (GraphNodeId SuccId : Source->Succs) {
      if (Members.count(SuccId)) {
        continue;
      }
      const MutableRegionNode *Succ = Graph.getNode(SuccId);
      if (Succ == nullptr || Succ->Blocks.empty() ||
          Succ->Blocks.front() != FollowBlock) {
        continue;
      }

      std::vector<OverlayNodeKey> FromNodes =
          overlayNodesForGraphNode(Source, Source->TailBlock);
      std::vector<OverlayNodeKey> ToNodes =
          overlayNodesForGraphNode(Succ, FollowBlock);
      markOverlayRefinementEdge(Overlay, FromNodes, ToNodes);

      NodeId Replacement = InvalidNodeId;
      if (Source->StructuredRoot != InvalidNodeId) {
        Replacement = rewriteStructuredSourceTargetTransfer(
            Tree, Source->StructuredRoot, FollowBlock, VirtualEdgeKind::Break);
      }
      if (Replacement == InvalidNodeId &&
          !sourceContainsStructuredSwitch(*Source, Tree)) {
        VirtualEdge Edge{SourceId, SuccId, Source->TailBlock, FollowBlock,
                         VirtualEdgeKind::Break};
        Replacement = buildVirtualizedSource(Cfg, *Source, Edge, LoopRegion,
                                             Graph, Tree);
      }

      if (Replacement != InvalidNodeId && !FromNodes.empty()) {
        Graph.setStructuredRoot(SourceId, Replacement);
        Overlay->replaceNodes(FromNodes, Replacement);
        Graph.setSourceNodes(
            SourceId,
            {OverlayNodeKey::structured(Replacement, Overlay->id())});
        Graph.virtualizeEdge(SourceId, SuccId, VirtualEdgeKind::Break);
        eraseExternalSuccBlock(Graph, SourceId, FollowBlock);
        detachOverlayVirtualEdge(Overlay, FromNodes, ToNodes);
      }
      Changed = true;
    }
  }
  return Changed;
}

bool nodeTreeContainsKind(const StructuredTree &Tree, NodeId Id,
                          StructuredNodeKind Kind) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if (Node->Kind == Kind) {
    return true;
  }
  for (NodeId Child : Node->Children) {
    if (nodeTreeContainsKind(Tree, Child, Kind)) {
      return true;
    }
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    if (nodeTreeContainsKind(Tree, Case.Body, Kind)) {
      return true;
    }
  }
  return nodeTreeContainsKind(Tree, Node->Then, Kind) ||
         nodeTreeContainsKind(Tree, Node->Else, Kind) ||
         nodeTreeContainsKind(Tree, Node->Body, Kind) ||
         nodeTreeContainsKind(Tree, Node->Default, Kind);
}

template <typename Predicate>
bool nodeTreeFindMatch(const StructuredTree &Tree, NodeId Id, Predicate Match) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) return false;
  if (Match(*Node)) return true;
  for (NodeId Child : Node->Children)
    if (nodeTreeFindMatch(Tree, Child, Match)) return true;
  for (const StructuredSwitchCase &Case : Node->StructuredCases)
    if (nodeTreeFindMatch(Tree, Case.Body, Match)) return true;
  return nodeTreeFindMatch(Tree, Node->Then, Match) ||
         nodeTreeFindMatch(Tree, Node->Else, Match) ||
         nodeTreeFindMatch(Tree, Node->Body, Match) ||
         nodeTreeFindMatch(Tree, Node->Default, Match);
}

BlockId nodeTreeRenderedIfFollowTarget(const StructuredTree &Tree, NodeId Id,
                                       const CFGBlock &Tail) {
  if (Tail.Terminator != TerminatorKind::Branch ||
      Tail.Successors.size() != 2) {
    return InvalidBlockId;
  }
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return InvalidBlockId;
  }
  if (Node->Kind == StructuredNodeKind::If && Node->Block == Tail.Id) {
    BlockId TrueTarget = Node->TrueTarget != InvalidBlockId
                             ? Node->TrueTarget
                             : Tail.Successors[0];
    BlockId FalseTarget = Node->FalseTarget != InvalidBlockId
                              ? Node->FalseTarget
                              : Tail.Successors[1];
    return Node->ConditionNegated ? TrueTarget : FalseTarget;
  }
  for (NodeId Child : Node->Children) {
    BlockId Result = nodeTreeRenderedIfFollowTarget(Tree, Child, Tail);
    if (Result != InvalidBlockId) {
      return Result;
    }
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    BlockId Result = nodeTreeRenderedIfFollowTarget(Tree, Case.Body, Tail);
    if (Result != InvalidBlockId) {
      return Result;
    }
  }
  for (NodeId Child :
       {Node->Then, Node->Else, Node->Body, Node->Default}) {
    BlockId Result = nodeTreeRenderedIfFollowTarget(Tree, Child, Tail);
    if (Result != InvalidBlockId) {
      return Result;
    }
  }
  return InvalidBlockId;
}

bool nodeTreeContainsBlock(const StructuredTree &Tree, NodeId Id, BlockId Block) {
  return Block != InvalidBlockId &&
         nodeTreeFindMatch(Tree, Id, [&](const StructuredNode &Node) {
           return Node.Kind == StructuredNodeKind::BasicBlock &&
                  Node.Block == Block;
         });
}

bool nodeTreeContainsControlAtBlock(const StructuredTree &Tree, NodeId Id,
                                    BlockId Block) {
  return nodeTreeFindMatch(Tree, Id, [&](const StructuredNode &Node) {
    return Node.Block == Block && (Node.Kind == StructuredNodeKind::If ||
                                   Node.Kind == StructuredNodeKind::Switch ||
                                   Node.Kind == StructuredNodeKind::While ||
                                   Node.Kind == StructuredNodeKind::DoWhile ||
                                   Node.Kind == StructuredNodeKind::InfiniteLoop);
  });
}

bool nodeTreeTransfersToBlockWithEffectImpl(const StructuredTree &Tree,
                                            NodeId Id, BlockId Block,
                                            const StructuredNode *LoopCtx,
                                            bool InSwitch) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if (Node->Kind == StructuredNodeKind::Goto) {
    return Node->Target == Block;
  }
  if (Node->Kind == StructuredNodeKind::Break) {
    if (Node->Target != Block) {
      return false;
    }
    if (InSwitch) {
      return false;
    }
    if (LoopCtx != nullptr) {
      // Match StructuredTreeBuilder: a loop break with a distinct target is a
      // targeted goto, while a break to the loop's own BreakTarget is a plain
      // break that only exits the loop and falls through after it.
      return LoopCtx->BreakTarget != InvalidBlockId &&
             Node->Target != LoopCtx->BreakTarget;
    }
    return true;
  }
  if (Node->Kind == StructuredNodeKind::Continue) {
    return LoopCtx == nullptr && Node->Target == Block;
  }
  if (isStructuredLoopKind(Node->Kind)) {
    for (NodeId Child : Node->Children) {
      if (nodeTreeTransfersToBlockWithEffectImpl(
              Tree, Child, Block, Node, /*InSwitch=*/false)) {
        return true;
      }
    }
    for (const StructuredSwitchCase &Case : Node->StructuredCases) {
      if (nodeTreeTransfersToBlockWithEffectImpl(
              Tree, Case.Body, Block, Node, /*InSwitch=*/false)) {
        return true;
      }
    }
    return nodeTreeTransfersToBlockWithEffectImpl(
               Tree, Node->Then, Block, Node, /*InSwitch=*/false) ||
           nodeTreeTransfersToBlockWithEffectImpl(
               Tree, Node->Else, Block, Node, /*InSwitch=*/false) ||
           nodeTreeTransfersToBlockWithEffectImpl(
               Tree, Node->Body, Block, Node, /*InSwitch=*/false) ||
           nodeTreeTransfersToBlockWithEffectImpl(
               Tree, Node->Default, Block, Node, /*InSwitch=*/false);
  }
  const bool ChildInSwitch =
      InSwitch || Node->Kind == StructuredNodeKind::Switch;
  for (NodeId Child : Node->Children) {
    if (nodeTreeTransfersToBlockWithEffectImpl(
            Tree, Child, Block, LoopCtx, ChildInSwitch)) {
      return true;
    }
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    if (nodeTreeTransfersToBlockWithEffectImpl(
            Tree, Case.Body, Block, LoopCtx, ChildInSwitch)) {
      return true;
    }
  }
  bool Found =
      nodeTreeTransfersToBlockWithEffectImpl(Tree, Node->Then, Block, LoopCtx,
                                             ChildInSwitch) ||
      nodeTreeTransfersToBlockWithEffectImpl(Tree, Node->Else, Block, LoopCtx,
                                             ChildInSwitch) ||
      nodeTreeTransfersToBlockWithEffectImpl(Tree, Node->Body, Block, LoopCtx,
                                             ChildInSwitch) ||
      nodeTreeTransfersToBlockWithEffectImpl(Tree, Node->Default, Block,
                                             LoopCtx, ChildInSwitch);
  if (Found) {
    return true;
  }
  if (Node->Kind == StructuredNodeKind::If && Node->Children.empty() &&
      Node->Then == InvalidNodeId && Node->Else == InvalidNodeId &&
      (Node->TrueTarget == Block || Node->FalseTarget == Block)) {
    // Legacy fallback If nodes with no structured then/else/children render
    // direct branch gotos from TrueTarget/FalseTarget.  Nodes with Then/Else
    // children ignore these metadata fields in CF-GKAT and StructuringDriver.
    return true;
  }
  if (Node->Kind == StructuredNodeKind::Switch &&
      Node->StructuredCases.empty() && Node->Default == InvalidNodeId) {
    // Legacy fallback Switch nodes with no structured cases/default body render
    // direct gotos for Cases/DefaultTarget.
    if (Node->DefaultTarget == Block) {
      return true;
    }
    for (const SwitchCase &Case : Node->Cases) {
      if (Case.Target == Block) {
        return true;
      }
    }
  }
  return false;
}

bool nodeTreeTransfersToBlockOutsideLoops(const StructuredTree &Tree,
                                          NodeId Id, BlockId Block,
                                          const StructuredNode *OuterLoopCtx) {
  if (Block == InvalidBlockId) {
    return false;
  }
  return nodeTreeTransfersToBlockWithEffectImpl(
      Tree, Id, Block, OuterLoopCtx, /*InSwitch=*/false);
}

bool isTargetedControlTransfer(const StructuredNode &Node, BlockId Target) {
  return (Node.Kind == StructuredNodeKind::Goto ||
          Node.Kind == StructuredNodeKind::Break ||
          Node.Kind == StructuredNodeKind::Continue) &&
         Node.Target == Target;
}

NodeId copyReplacingTargetTransfer(StructuredTree &Tree, NodeId Id,
                                   BlockId Target, VirtualEdgeKind Kind,
                                   bool EnterLoops, bool &Changed) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return InvalidNodeId;
  }

  if (isTargetedControlTransfer(*Node, Target)) {
    Changed = true;
    StructuredNodeKind ExpectedKind =
        Kind == VirtualEdgeKind::Goto
            ? StructuredNodeKind::Goto
            : (Kind == VirtualEdgeKind::Break
                   ? StructuredNodeKind::Break
                   : StructuredNodeKind::Continue);
    if (Node->Kind == ExpectedKind) {
      // Already an explicit transfer of the requested kind; no rewrite needed.
      return Id;
    }
    return Tree.addNode(makeControlTransfer(Target, Kind));
  }

  if (Node->Kind == StructuredNodeKind::Switch ||
      (!EnterLoops && isStructuredLoopKind(Node->Kind))) {
    return Id;
  }

  StructuredNode Copy = *Node;
  bool LocalChanged = false;
  for (NodeId &Child : Copy.Children) {
    bool ChildChanged = false;
    NodeId NewChild = copyReplacingTargetTransfer(Tree, Child, Target, Kind,
                                                  EnterLoops, ChildChanged);
    if (ChildChanged) {
      Child = NewChild;
      LocalChanged = true;
    }
  }
  for (StructuredSwitchCase &Case : Copy.StructuredCases) {
    bool CaseChanged = false;
    NodeId NewBody = copyReplacingTargetTransfer(Tree, Case.Body, Target, Kind,
                                                 EnterLoops, CaseChanged);
    if (CaseChanged) {
      Case.Body = NewBody;
      LocalChanged = true;
    }
  }

  auto RewriteChild = [&](NodeId &Child) {
    bool ChildChanged = false;
    NodeId NewChild = copyReplacingTargetTransfer(Tree, Child, Target, Kind,
                                                  EnterLoops, ChildChanged);
    if (ChildChanged) {
      Child = NewChild;
      LocalChanged = true;
    }
  };
  RewriteChild(Copy.Then);
  RewriteChild(Copy.Else);
  RewriteChild(Copy.Body);
  RewriteChild(Copy.Default);

  if (!LocalChanged) {
    return Id;
  }
  Changed = true;
  return Tree.addNode(std::move(Copy));
}

NodeId rewriteStructuredSourceTargetTransfer(StructuredTree &Tree,
                                             NodeId SourceRoot,
                                             BlockId Target,
                                             VirtualEdgeKind Kind) {
  bool Changed = false;
  NodeId Replacement = copyReplacingTargetTransfer(
      Tree, SourceRoot, Target, Kind, /*EnterLoops=*/false, Changed);
  return Changed ? Replacement : InvalidNodeId;
}

bool sourceContainsStructuredSwitch(const MutableRegionNode &Source,
                                    const StructuredTree &Tree) {
  return Source.StructuredRoot != InvalidNodeId &&
         nodeTreeContainsKind(Tree, Source.StructuredRoot,
                              StructuredNodeKind::Switch);
}

bool switchArmRendersTarget(const StructuredTree &Tree, NodeId Id, BlockId Target) {
  const StructuredNode *Node = Tree.getNode(Id);
  // An unrelated nested switch must not claim that this arm renders Target.
  if (Node == nullptr || Node->Kind == StructuredNodeKind::Switch) return false;
  if (((Node->Kind == StructuredNodeKind::Goto ||
        Node->Kind == StructuredNodeKind::Break ||
        Node->Kind == StructuredNodeKind::Continue) && Node->Target == Target) ||
      (Node->Kind == StructuredNodeKind::BasicBlock && Node->Block == Target))
    return true;
  for (NodeId Child : Node->Children)
    if (switchArmRendersTarget(Tree, Child, Target)) return true;
  for (const StructuredSwitchCase &Case : Node->StructuredCases)
    if (switchArmRendersTarget(Tree, Case.Body, Target)) return true;
  return switchArmRendersTarget(Tree, Node->Then, Target) ||
         switchArmRendersTarget(Tree, Node->Else, Target) ||
         switchArmRendersTarget(Tree, Node->Body, Target) ||
         switchArmRendersTarget(Tree, Node->Default, Target);
}

bool structuredSwitchRendersTarget(const StructuredTree &Tree, NodeId Id,
                                   BlockId TailId, BlockId Target) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) return false;
  if (Node->Kind == StructuredNodeKind::Switch) {
    if (Node->Block != TailId) return false;
    if (Node->Default != InvalidNodeId &&
        switchArmRendersTarget(Tree, Node->Default, Target)) return true;
    for (const StructuredSwitchCase &Case : Node->StructuredCases)
      if (switchArmRendersTarget(Tree, Case.Body, Target)) return true;
    return false;
  }
  for (NodeId Child : Node->Children)
    if (structuredSwitchRendersTarget(Tree, Child, TailId, Target)) return true;
  for (const StructuredSwitchCase &Case : Node->StructuredCases)
    if (structuredSwitchRendersTarget(Tree, Case.Body, TailId, Target)) return true;
  return structuredSwitchRendersTarget(Tree, Node->Then, TailId, Target) ||
         structuredSwitchRendersTarget(Tree, Node->Else, TailId, Target) ||
         structuredSwitchRendersTarget(Tree, Node->Body, TailId, Target) ||
         structuredSwitchRendersTarget(Tree, Node->Default, TailId, Target);
}

// Collapsed nodes may keep an older TailBlock after an edge is virtualized.
// If that tail's CFG successor is already one of the collapsed blocks, rendering
// it again would create a fake re-entry goto into the node we just emitted.
bool isInternalFallbackTarget(const MutableRegionNode &Node, BlockId Target) {
  return Target == InvalidBlockId || nodeContainsBlock(Node, Target);
}

bool shouldAppendVirtualFallbackTransfer(const StructuredCFG &Cfg,
                                         const MutableRegionNode &Node,
                                         BlockId Target) {
  if (isInternalFallbackTarget(Node, Target)) {
    return false;
  }
  return Node.StructuredRoot == InvalidNodeId ||
         !nodeHasSuccessorTarget(Cfg, Node, Target);
}

void appendFallbackNode(const StructuredCFG &Cfg,
                        const MutableRegionGraph &Graph,
                        const MutableRegionNode &Node,
                        const std::vector<VirtualEdge> &VirtualEdges,
                        const Region &R, StructuredNode &Root,
                        StructuredTree &Tree,
                        bool SuppressTailBranch = false) {
  BlockId TailBlock = Node.TailBlock;
  if ((TailBlock == InvalidBlockId || !containsBlock(Node.Blocks, TailBlock)) &&
      !Node.Blocks.empty()) {
    TailBlock = Node.Blocks.back();
  }
  auto TargetBlockOf = [&](GraphNodeId Id) -> BlockId {
    const MutableRegionNode *Target = Graph.getNode(Id);
    return Target == nullptr || Target->Blocks.empty() ? InvalidBlockId
                                                       : Target->Blocks.front();
  };
  StructuredNode NaturalLoopWrapperCtx;
  const StructuredNode *OuterLoopCtx = nullptr;
  if (R.Kind == RegionKind::NaturalLoop &&
      !startsWithStructuredLoop(Tree, Node.StructuredRoot)) {
    // wrapNaturalLoopFallback() will put this root into an InfiniteLoop whose
    // BreakTarget is set only for a single region successor.  Pass that
    // context so top-level Break/Continue are not mistaken for unguarded gotos.
    NaturalLoopWrapperCtx.Kind = StructuredNodeKind::InfiniteLoop;
    if (R.Successors.size() == 1) {
      NaturalLoopWrapperCtx.BreakTarget = R.Successors.front();
    }
    OuterLoopCtx = &NaturalLoopWrapperCtx;
  }
  auto RendersTarget = [&](BlockId Target) {
    return Target != InvalidBlockId &&
           (nodeTreeContainsBlock(Tree, Node.StructuredRoot, Target) ||
            nodeTreeTransfersToBlockOutsideLoops(
                Tree, Node.StructuredRoot, Target, OuterLoopCtx));
  };
  auto AppendUnrendered = [&]() {
    std::set<BlockId> Seen;
    const CFGBlock *TailCfg = Cfg.getBlock(TailBlock);
    const BlockId FollowTarget =
        TailCfg == nullptr
            ? InvalidBlockId
            : nodeTreeRenderedIfFollowTarget(Tree, Node.StructuredRoot,
                                             *TailCfg);
    const bool RootFallsThrough =
        !endsWithUnconditionalRenderedTransfer(Tree, Node.StructuredRoot);
    auto SkipRenderedTarget = [&](BlockId Target) {
      if (!RendersTarget(Target)) {
        return false;
      }
      // A target rendered only in one arm of a structured If still needs an
      // explicit follow transfer for the other/fallthrough arm.
      return !(Target == FollowTarget && RootFallsThrough);
    };
    for (GraphNodeId SuccId : Node.Succs) {
      BlockId Target = TargetBlockOf(SuccId);
      if (Target != InvalidBlockId && !SkipRenderedTarget(Target) &&
          Seen.insert(Target).second) {
        VirtualEdgeKind Kind =
            startsWithStructuredLoop(Tree, Node.StructuredRoot)
                ? VirtualEdgeKind::Goto
                : classifyNaturalLoopExit(Cfg, R, Target);
        appendControlTransfer(Root, Tree, Target,
                              Kind);
      }
    }
    for (const VirtualEdge &Edge : VirtualEdges) {
      if (Edge.ToBlock != InvalidBlockId &&
          !SkipRenderedTarget(Edge.ToBlock) &&
          Seen.insert(Edge.ToBlock).second &&
          shouldAppendVirtualFallbackTransfer(Cfg, Node, Edge.ToBlock)) {
        VirtualEdgeKind Kind =
            startsWithStructuredLoop(Tree, Node.StructuredRoot)
                ? VirtualEdgeKind::Goto
                : (Edge.Kind == VirtualEdgeKind::Goto
                       ? classifyNaturalLoopExit(Cfg, R, Edge.ToBlock)
                       : Edge.Kind);
        appendControlTransfer(Root, Tree, Edge.ToBlock, Kind);
      }
    }
    if (R.Kind == RegionKind::NaturalLoop) {
      for (BlockId Succ : Node.ExternalSuccs) {
        if (isInternalFallbackTarget(Node, Succ) ||
            !Seen.insert(Succ).second || SkipRenderedTarget(Succ)) {
          continue;
        }
        // A transfer appended after a loop-starting structured root is outside
        // that loop and must stay a targeted goto; other roots classify the
        // exit against the enclosing natural loop like the Succs loop above.
        VirtualEdgeKind Kind =
            startsWithStructuredLoop(Tree, Node.StructuredRoot)
                ? VirtualEdgeKind::Goto
                : classifyNaturalLoopExit(Cfg, R, Succ);
        appendControlTransfer(Root, Tree, Succ, Kind);
      }
    }
  };
  if (Node.BranchCondition != nullptr && Node.StructuredRoot == InvalidNodeId) {
    for (BlockId Block : Node.Blocks) {
      appendBlockLabel(Block, Root, Tree);
      appendBlockBody(Cfg, Block, Root, Tree);
    }
    std::set<BlockId> HandledTargets;
    if (!SuppressTailBranch && Node.BranchTrueTarget != InvalidBlockId &&
        Node.BranchFalseTarget != InvalidBlockId) {
      StructuredNode IfNode;
      IfNode.Kind = StructuredNodeKind::If;
      IfNode.Block =
          Node.Blocks.empty() ? InvalidBlockId : Node.Blocks.front();
      IfNode.ConditionTree = Node.BranchCondition;
      IfNode.TrueTarget = Node.BranchTrueTarget;
      IfNode.FalseTarget = Node.BranchFalseTarget;
      IfNode.Then = Tree.addNode(makeControlTransfer(
          Node.BranchTrueTarget,
          classifyNaturalLoopExit(Cfg, R, Node.BranchTrueTarget)));
      IfNode.Else = Tree.addNode(makeControlTransfer(
          Node.BranchFalseTarget,
          classifyNaturalLoopExit(Cfg, R, Node.BranchFalseTarget)));
      Root.Children.push_back(Tree.addNode(std::move(IfNode)));
      HandledTargets.insert(Node.BranchTrueTarget);
      HandledTargets.insert(Node.BranchFalseTarget);
    }
    for (const VirtualEdge &Edge : VirtualEdges) {
      if (Edge.ToBlock == InvalidBlockId ||
          HandledTargets.count(Edge.ToBlock) != 0 ||
          !shouldAppendVirtualFallbackTransfer(Cfg, Node, Edge.ToBlock)) {
        continue;
      }
      VirtualEdgeKind Kind =
          startsWithStructuredLoop(Tree, Node.StructuredRoot)
              ? VirtualEdgeKind::Goto
              : (Edge.Kind == VirtualEdgeKind::Goto
                     ? classifyNaturalLoopExit(Cfg, R, Edge.ToBlock)
                     : Edge.Kind);
      appendControlTransfer(Root, Tree, Edge.ToBlock, Kind);
    }
    if (R.Kind == RegionKind::NaturalLoop) {
      for (BlockId Succ : Node.ExternalSuccs) {
        if (isInternalFallbackTarget(Node, Succ) ||
            HandledTargets.count(Succ) != 0) {
          continue;
        }
        VirtualEdgeKind Kind =
            startsWithStructuredLoop(Tree, Node.StructuredRoot)
                ? VirtualEdgeKind::Goto
                : classifyNaturalLoopExit(Cfg, R, Succ);
        appendControlTransfer(Root, Tree, Succ, Kind);
      }
    }
    return;
  }
  if (Node.StructuredRoot != InvalidNodeId) {
    Root.Children.push_back(Node.StructuredRoot);
    if (!Node.Blocks.empty() && TailBlock != Node.Blocks.back()) {
      const CFGBlock *LastTail = Cfg.getBlock(Node.Blocks.back());
      if (LastTail != nullptr &&
          (LastTail->Terminator == TerminatorKind::Branch ||
           LastTail->Terminator == TerminatorKind::Switch) &&
          !nodeTreeRendersBranchAt(Tree, Node.StructuredRoot, LastTail->Id) &&
          !nodeTreeContainsControlAtBlock(Tree, Node.StructuredRoot,
                                          LastTail->Id)) {
        TailBlock = Node.Blocks.back();
      }
    }
    const CFGBlock *Tail = Cfg.getBlock(TailBlock);
    if (Node.Blocks.empty() || Tail == nullptr || SuppressTailBranch) {
      return;
    }
    bool TailRendered =
        nodeTreeRendersBranchAt(Tree, Node.StructuredRoot, Tail->Id);
    bool TailControlRendered =
        nodeTreeContainsControlAtBlock(Tree, Node.StructuredRoot, Tail->Id);
    if ((Tail->Terminator == TerminatorKind::Return ||
         Tail->Terminator == TerminatorKind::Unreachable) &&
        nodeTreeContainsBlock(Tree, Node.StructuredRoot, Tail->Id)) {
      // The terminal block was already rendered as part of the structured root
      // (for example inside a While/DoWhile/InfiniteLoop/If body).  Emitting
      // another BlockId-less Return/Unreachable would add an unconditional
      // terminal after the root and hide the real continuation.
      AppendUnrendered();
      return;
    }
    if (Tail->Terminator == TerminatorKind::Branch ||
        Tail->Terminator == TerminatorKind::Switch) {
      // Never silently drop a branch tail's condition: AppendUnrendered is
      // only allowed when the structured root already rendered control at this
      // exact tail block.  Otherwise fall through to the switch below and
      // emit the If/Switch normally.
      if (TailRendered || TailControlRendered) {
        AppendUnrendered();
        return;
      }
    } else if (TailRendered || TailControlRendered ||
               endsWithUnconditionalRenderedTransfer(Tree,
                                                     Node.StructuredRoot)) {
      AppendUnrendered();
      return;
    }
  } else {
    for (BlockId Block : Node.Blocks) {
      appendBlockLabel(Block, Root, Tree);
      appendBlockBody(Cfg, Block, Root, Tree);
    }
  }

  if (Node.Blocks.empty()) {
    return;
  }
  const CFGBlock *Tail = Cfg.getBlock(TailBlock);
  if (Tail == nullptr) {
    return;
  }
  if (SuppressTailBranch) {
    return;
  }

  switch (Tail->Terminator) {
  case TerminatorKind::Branch: {
    StructuredNode IfNode;
    IfNode.Kind = StructuredNodeKind::If;
    IfNode.Block = Tail->Id;
    IfNode.Condition = Tail->Condition;
    if (!Tail->Successors.empty()) {
      IfNode.TrueTarget = Tail->Successors[0];
      IfNode.Then = Tree.addNode(
          makeControlTransfer(Tail->Successors[0],
                              classifyNaturalLoopExit(
                                  Cfg, R, Tail->Successors[0])));
    }
    if (Tail->Successors.size() > 1) {
      IfNode.FalseTarget = Tail->Successors[1];
      IfNode.Else = Tree.addNode(
          makeControlTransfer(Tail->Successors[1],
                              classifyNaturalLoopExit(
                                  Cfg, R, Tail->Successors[1])));
    }
    Root.Children.push_back(Tree.addNode(std::move(IfNode)));
    break;
  }
  case TerminatorKind::Switch: {
    StructuredNode SwitchNode;
    SwitchNode.Kind = StructuredNodeKind::Switch;
    SwitchNode.Block = Tail->Id;
    SwitchNode.Condition = Tail->Condition;
    SwitchNode.Cases = Tail->Cases;
    if (!Tail->Successors.empty()) {
      SwitchNode.DefaultTarget = Tail->Successors[0];
      SwitchNode.Default = Tree.addNode(
          makeControlTransfer(Tail->Successors[0],
                              classifyNaturalLoopExitInsideSwitch(
                                  Cfg, R, Tail->Successors[0])));
    }
    for (const auto &Case : Tail->Cases) {
      NodeId CaseBody = Tree.addNode(makeControlTransfer(
          Case.Target,
          classifyNaturalLoopExitInsideSwitch(Cfg, R, Case.Target)));
      SwitchNode.StructuredCases.push_back({Case.Value, Case.Target, CaseBody});
    }
    Root.Children.push_back(Tree.addNode(std::move(SwitchNode)));
    break;
  }
  case TerminatorKind::Fallthrough:
    for (BlockId Succ : Tail->Successors) {
      if (isInternalFallbackTarget(Node, Succ)) {
        continue;
      }
      Root.Children.push_back(Tree.addNode(
          makeControlTransfer(Succ, classifyNaturalLoopExit(Cfg, R, Succ))));
    }
    break;
  case TerminatorKind::Return: {
    StructuredNode Ret;
    Ret.Kind = StructuredNodeKind::Return;
    Root.Children.push_back(Tree.addNode(std::move(Ret)));
    break;
  }
  case TerminatorKind::Unreachable: {
    StructuredNode Unreachable;
    Unreachable.Kind = StructuredNodeKind::Unreachable;
    Root.Children.push_back(Tree.addNode(std::move(Unreachable)));
    break;
  }
  }

  for (const VirtualEdge &Edge : VirtualEdges) {
    if (shouldAppendVirtualFallbackTransfer(Cfg, Node, Edge.ToBlock) &&
        !blockTargetsBlock(*Tail, Edge.ToBlock)) {
      appendControlTransfer(Root, Tree, Edge.ToBlock,
                            Edge.Kind == VirtualEdgeKind::Goto
                                ? classifyNaturalLoopExit(Cfg, R, Edge.ToBlock)
                                : Edge.Kind);
    }
  }
  if (R.Kind == RegionKind::NaturalLoop) {
    for (BlockId Succ : Node.ExternalSuccs) {
      if (isInternalFallbackTarget(Node, Succ)) {
        continue;
      }
      appendControlTransfer(Root, Tree, Succ,
                            classifyNaturalLoopExit(Cfg, R, Succ));
    }
  }
}

bool hasDirectLoopControlTransfer(const StructuredTree &Tree, NodeId Id) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if (Node->Kind == StructuredNodeKind::Break ||
      Node->Kind == StructuredNodeKind::Continue) {
    return true;
  }
  for (NodeId Child : Node->Children) {
    if (hasDirectLoopControlTransfer(Tree, Child)) {
      return true;
    }
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    if (hasDirectLoopControlTransfer(Tree, Case.Body)) {
      return true;
    }
  }
  return hasDirectLoopControlTransfer(Tree, Node->Then) ||
         hasDirectLoopControlTransfer(Tree, Node->Else) ||
         hasDirectLoopControlTransfer(Tree, Node->Body) ||
         hasDirectLoopControlTransfer(Tree, Node->Default);
}

bool isStructuredLoopKind(StructuredNodeKind Kind) {
  return Kind == StructuredNodeKind::While ||
         Kind == StructuredNodeKind::DoWhile ||
         Kind == StructuredNodeKind::InfiniteLoop;
}

bool startsWithStructuredLoop(const StructuredTree &Tree, NodeId Id) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if (isStructuredLoopKind(Node->Kind)) {
    return true;
  }
  if (Node->Kind == StructuredNodeKind::Sequence && !Node->Children.empty()) {
    return startsWithStructuredLoop(Tree, Node->Children.front());
  }
  return false;
}

NodeId wrapNaturalLoopFallback(const Region &R, NodeId Body,
                               StructuredTree &Tree) {
  if (R.Kind != RegionKind::NaturalLoop ||
      startsWithStructuredLoop(Tree, Body) ||
      !hasDirectLoopControlTransfer(Tree, Body)) {
    return Body;
  }

  StructuredNode LoopNode;
  LoopNode.Kind = StructuredNodeKind::InfiniteLoop;
  LoopNode.Block = R.Head;
  if (R.Successors.size() == 1) {
    LoopNode.BreakTarget = R.Successors.front();
  }
  LoopNode.Body = Body;
  return Tree.addNode(std::move(LoopNode));
}

BlockId firstRenderedBlock(const StructuredTree &Tree, NodeId Id) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return InvalidBlockId;
  }
  if ((Node->Kind == StructuredNodeKind::Label ||
       Node->Kind == StructuredNodeKind::BasicBlock) &&
      Node->Block != InvalidBlockId) {
    return Node->Block;
  }
  // A While renders its condition block before its body, so the body's first
  // label is not the loop's entry.  Returning the condition block lets a
  // preceding "goto <header>" be recognized as falling into the loop.
  if (Node->Kind == StructuredNodeKind::While &&
      Node->Block != InvalidBlockId) {
    return Node->Block;
  }
  for (NodeId Child : Node->Children) {
    BlockId Block = firstRenderedBlock(Tree, Child);
    if (Block != InvalidBlockId) {
      return Block;
    }
  }
  return firstRenderedBlock(Tree, Node->Body);
}

BlockId structuredLoopEntryBlock(const StructuredTree &Tree, NodeId Id) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return InvalidBlockId;
  }
  if (Node->Kind == StructuredNodeKind::DoWhile ||
      Node->Kind == StructuredNodeKind::InfiniteLoop) {
    // These loops render the body before any loop-owned condition block.  The
    // node Block is only a representative for an infinite loop.
    BlockId BodyEntry = firstRenderedBlock(Tree, Node->Body);
    return BodyEntry != InvalidBlockId ? BodyEntry : Node->Block;
  }
  if (Node->Kind == StructuredNodeKind::While) {
    return Node->Block;
  }
  if (Node->Kind == StructuredNodeKind::Sequence && !Node->Children.empty()) {
    return structuredLoopEntryBlock(Tree, Node->Children.front());
  }
  return InvalidBlockId;
}

BlockId followingEntryBlock(const StructuredTree &Tree, NodeId Id) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node != nullptr && Node->Kind == StructuredNodeKind::Label) {
    return Node->Block;
  }
  if (Node != nullptr && Node->Kind == StructuredNodeKind::Sequence &&
      !Node->Children.empty()) {
    return followingEntryBlock(Tree, Node->Children.front());
  }
  return structuredLoopEntryBlock(Tree, Id);
}

bool isUnconditionalRenderedTransfer(const StructuredNode &Node) {
  return Node.Kind == StructuredNodeKind::Goto ||
         Node.Kind == StructuredNodeKind::Break ||
         Node.Kind == StructuredNodeKind::Continue;
}

bool endsWithUnconditionalRenderedTransfer(const StructuredTree &Tree,
                                           NodeId Id) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if (isUnconditionalRenderedTransfer(*Node)) {
    return true;
  }
  if (Node->Kind == StructuredNodeKind::Return ||
      Node->Kind == StructuredNodeKind::Unreachable) {
    return true;
  }
  if (Node->Kind == StructuredNodeKind::If &&
      Node->Then != InvalidNodeId && Node->Else != InvalidNodeId) {
    return endsWithUnconditionalRenderedTransfer(Tree, Node->Then) &&
           endsWithUnconditionalRenderedTransfer(Tree, Node->Else);
  }
  return Node->Kind == StructuredNodeKind::Sequence &&
         !Node->Children.empty() &&
         endsWithUnconditionalRenderedTransfer(Tree, Node->Children.back());
}

void rewriteInfiniteLoopEntryGotos(StructuredNode &Node, StructuredTree &Tree) {
  if (Node.Kind != StructuredNodeKind::InfiniteLoop ||
      Node.Body == InvalidNodeId) {
    return;
  }

  BlockId Entry = firstRenderedBlock(Tree, Node.Body);
  if (Entry == InvalidBlockId) {
    return;
  }

  bool Changed = false;
  NodeId NewBody = copyReplacingTargetTransfer(
      Tree, Node.Body, Entry, VirtualEdgeKind::Continue,
      /*EnterLoops=*/false, Changed);
  if (Changed) {
    Node.Body = NewBody;
  }
}

bool containsEnterableNodeImpl(const StructuredTree &Tree, NodeId Id,
                               const std::set<BlockId> &TargetedLabels,
                               llvm::DenseSet<NodeId> &Visited) {
  if (Id == InvalidNodeId || !Visited.insert(Id).second) {
    return false;
  }
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if (Node->Block != InvalidBlockId &&
      TargetedLabels.count(Node->Block) != 0) {
    return true;
  }
  if (Node->Kind == StructuredNodeKind::Label) {
    return false;
  }
  if (isStructuredLoopKind(Node->Kind)) {
    return true;
  }
  for (NodeId Child : Node->Children) {
    if (containsEnterableNodeImpl(Tree, Child, TargetedLabels, Visited)) {
      return true;
    }
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    if (containsEnterableNodeImpl(Tree, Case.Body, TargetedLabels, Visited)) {
      return true;
    }
  }
  return containsEnterableNodeImpl(Tree, Node->Then, TargetedLabels, Visited) ||
         containsEnterableNodeImpl(Tree, Node->Else, TargetedLabels, Visited) ||
         containsEnterableNodeImpl(Tree, Node->Body, TargetedLabels, Visited) ||
         containsEnterableNodeImpl(Tree, Node->Default, TargetedLabels,
                                   Visited);
}

bool containsEnterableNode(const StructuredTree &Tree, NodeId Id,
                           const std::set<BlockId> &TargetedLabels) {
  llvm::DenseSet<NodeId> Visited;
  return containsEnterableNodeImpl(Tree, Id, TargetedLabels, Visited);
}

bool subtreeContainsNode(const StructuredTree &Tree, NodeId Id, NodeId Want) {
  if (Id == InvalidNodeId || Want == InvalidNodeId) {
    return false;
  }
  if (Id == Want) {
    return true;
  }
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  for (NodeId Child : Node->Children) {
    if (subtreeContainsNode(Tree, Child, Want)) {
      return true;
    }
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    if (subtreeContainsNode(Tree, Case.Body, Want)) {
      return true;
    }
  }
  return subtreeContainsNode(Tree, Node->Then, Want) ||
         subtreeContainsNode(Tree, Node->Else, Want) ||
         subtreeContainsNode(Tree, Node->Body, Want) ||
         subtreeContainsNode(Tree, Node->Default, Want);
}

void collectLabelBlocks(const StructuredTree &Tree, NodeId Id,
                        std::set<BlockId> &Labels) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return;
  }
  if (Node->Kind == StructuredNodeKind::Label && Node->Block != InvalidBlockId) {
    Labels.insert(Node->Block);
  }
  for (NodeId Child : Node->Children) {
    collectLabelBlocks(Tree, Child, Labels);
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    collectLabelBlocks(Tree, Case.Body, Labels);
  }
  collectLabelBlocks(Tree, Node->Then, Labels);
  collectLabelBlocks(Tree, Node->Else, Labels);
  collectLabelBlocks(Tree, Node->Body, Labels);
  collectLabelBlocks(Tree, Node->Default, Labels);
}

void dropUnreachableAfterRenderedTransfer(
    StructuredNode &Node, StructuredTree &Tree,
    const std::set<BlockId> &GlobalTargetedLabels) {
  if (Node.Kind != StructuredNodeKind::Sequence || Node.Children.size() < 2) {
    return;
  }

  // Labels targeted by a goto anywhere in the whole tree must survive,
  // even when that goto lives outside this Sequence (collecting only
  // from Node.Children dropped such labels and produced undeclared
  // `structured_block_*` gotos in the rendered C).
  std::set<BlockId> TargetedLabels = GlobalTargetedLabels;
  for (NodeId Child : Node.Children) {
    collectGotoTargets(Tree, Child, TargetedLabels);
  }

  // This only removes straight-line siblings that cannot be entered by a
  // rendered label or loop entry; it is not a general CFG reachability pass.
  std::vector<NodeId> Filtered;
  Filtered.reserve(Node.Children.size());
  bool AfterTransfer = false;
  for (NodeId Child : Node.Children) {
    if (AfterTransfer && !containsEnterableNode(Tree, Child, TargetedLabels)) {
      continue;
    }

    AfterTransfer = false;
    Filtered.push_back(Child);
    if (endsWithUnconditionalRenderedTransfer(Tree, Child)) {
      AfterTransfer = true;
    }
  }
  Node.Children = std::move(Filtered);
}

NodeId dropTrailingSyntheticExitToTarget(StructuredTree &Tree, NodeId Id,
                                         BlockId Target, bool &Changed) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) return Id;
  if (Node->Kind == StructuredNodeKind::Goto &&
      Node->IsSyntheticExitTransfer && Node->Target == Target) {
    Changed = true;
    return InvalidNodeId;
  }
  if (Node->Kind == StructuredNodeKind::Sequence) {
    if (Node->Children.empty()) return Id;
    StructuredNode Copy = *Node;
    bool ChildChanged = false;
    NodeId NewLast = dropTrailingSyntheticExitToTarget(
        Tree, Copy.Children.back(), Target, ChildChanged);
    if (!ChildChanged) return Id;
    if (NewLast == InvalidNodeId) Copy.Children.pop_back();
    else Copy.Children.back() = NewLast;
    Changed = true;
    return Tree.addNode(std::move(Copy));
  }
  if (Node->Kind == StructuredNodeKind::If) {
    StructuredNode Copy = *Node;
    bool LocalChanged = false;
    for (NodeId *Branch : {&Copy.Then, &Copy.Else}) {
      if (*Branch == InvalidNodeId) continue;
      bool BranchChanged = false;
      NodeId NewBranch = dropTrailingSyntheticExitToTarget(
          Tree, *Branch, Target, BranchChanged);
      if (BranchChanged && NewBranch != InvalidNodeId) {
        *Branch = NewBranch;
        LocalChanged = true;
      }
    }
    if (!LocalChanged) return Id;
    Changed = true;
    return Tree.addNode(std::move(Copy));
  }
  return Id;
}

NodeId rewriteTrailingGotoToBreak(StructuredTree &Tree, NodeId Id,
                                  BlockId Target, bool &Changed) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return Id;
  }
  if (Node->Kind == StructuredNodeKind::Goto && Node->Target == Target) {
    Changed = true;
    StructuredNode Break;
    Break.Kind = StructuredNodeKind::Break;
    return Tree.addNode(std::move(Break));
  }
  if (Node->Kind != StructuredNodeKind::Sequence || Node->Children.empty()) {
    return Id;
  }
  StructuredNode Copy = *Node;
  bool ChildChanged = false;
  NodeId NewLast =
      rewriteTrailingGotoToBreak(Tree, Copy.Children.back(), Target,
                                 ChildChanged);
  if (!ChildChanged) {
    return Id;
  }
  Copy.Children.back() = NewLast;
  Changed = true;
  return Tree.addNode(std::move(Copy));
}

NodeId dropTrailingGotoToTarget(StructuredTree &Tree, NodeId Id,
                                BlockId Target, bool &Changed) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return Id;
  }
  if (Node->Kind == StructuredNodeKind::Goto && Node->Target == Target) {
    Changed = true;
    return InvalidNodeId;
  }
  if (Node->Kind != StructuredNodeKind::Sequence || Node->Children.empty()) {
    return Id;
  }
  StructuredNode Copy = *Node;
  bool ChildChanged = false;
  NodeId NewLast = dropTrailingGotoToTarget(Tree, Copy.Children.back(), Target,
                                            ChildChanged);
  if (!ChildChanged) {
    return Id;
  }
  Copy.Children.pop_back();
  if (NewLast != InvalidNodeId) {
    Copy.Children.push_back(NewLast);
  }
  Changed = true;
  return Tree.addNode(std::move(Copy));
}

void dropGotoIntoFollowingNode(StructuredNode &Node, StructuredTree &Tree) {
  if (Node.Kind != StructuredNodeKind::Sequence || Node.Children.size() < 2) {
    return;
  }

  std::vector<NodeId> Filtered;
  Filtered.reserve(Node.Children.size());
  for (unsigned Index = 0; Index < Node.Children.size(); ++Index) {
    const StructuredNode *Current = Tree.getNode(Node.Children[Index]);
    bool HasNext = Index + 1 < Node.Children.size();

    BlockId NextEntry =
        Index + 1 < Node.Children.size()
            ? followingEntryBlock(Tree, Node.Children[Index + 1])
            : InvalidBlockId;
    Node.Children[Index] =
        dropIfGotoToFollowingBranch(Tree, Node.Children[Index], NextEntry);
    Current = Tree.getNode(Node.Children[Index]);
    if (Current != nullptr && Current->Kind == StructuredNodeKind::Sequence &&
        NextEntry != InvalidBlockId && !Current->Children.empty()) {
      bool TransferChanged = false;
      NodeId NewCurrent = dropTrailingGotoToTarget(
          Tree, Node.Children[Index], NextEntry, TransferChanged);
      if (TransferChanged) {
        Node.Children[Index] = NewCurrent;
        Current = Tree.getNode(NewCurrent);
      }
    }
    if (Current != nullptr && NextEntry != InvalidBlockId &&
        (Current->Kind == StructuredNodeKind::Sequence ||
         Current->Kind == StructuredNodeKind::If)) {
      bool TransferChanged = false;
      NodeId NewCurrent = dropTrailingSyntheticExitToTarget(
          Tree, Node.Children[Index], NextEntry, TransferChanged);
      if (TransferChanged && NewCurrent != InvalidNodeId) {
        Node.Children[Index] = NewCurrent;
        Current = Tree.getNode(NewCurrent);
      }
    }
    if (Current != nullptr && HasNext &&
        Current->Kind == StructuredNodeKind::Goto &&
        Current->Target == NextEntry) {
      continue;
    }
    Filtered.push_back(Node.Children[Index]);
  }
  Node.Children = std::move(Filtered);
}

bool labelBlock(const StructuredTree &Tree, NodeId Id, BlockId &Block) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr || Node->Kind != StructuredNodeKind::Label) {
    return false;
  }
  Block = Node->Block;
  return true;
}

bool gotoTarget(const StructuredTree &Tree, NodeId Id, BlockId &Target) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr || Node->Kind != StructuredNodeKind::Goto) {
    return false;
  }
  Target = Node->Target;
  return true;
}

bool gotoTargetDeep(const StructuredTree &Tree, NodeId Id, BlockId &Target) {
  if (gotoTarget(Tree, Id, Target)) {
    return true;
  }
  const StructuredNode *Node = Tree.getNode(Id);
  return Node != nullptr && Node->Kind == StructuredNodeKind::Sequence &&
         Node->Children.size() == 1 &&
         gotoTarget(Tree, Node->Children.front(), Target);
}

NodeId dropIfGotoToFollowingBranch(StructuredTree &Tree, NodeId IfId,
                                   BlockId NextEntry) {
  const StructuredNode *IfNode = Tree.getNode(IfId);
  if (IfNode == nullptr || IfNode->Kind != StructuredNodeKind::If ||
      !IfNode->Children.empty() || NextEntry == InvalidBlockId) {
    return IfId;
  }

  BlockId ThenTarget = InvalidBlockId;
  BlockId ElseTarget = InvalidBlockId;
  bool ThenGotoNext = gotoTargetDeep(Tree, IfNode->Then, ThenTarget) &&
                      ThenTarget == NextEntry;
  bool ElseGotoNext = gotoTargetDeep(Tree, IfNode->Else, ElseTarget) &&
                      ElseTarget == NextEntry;
  if (ThenGotoNext == ElseGotoNext) {
    return IfId;
  }

  StructuredNode Copy = *IfNode;
  if (ElseGotoNext) {
    Copy.Else = InvalidNodeId;
  } else if (Copy.Else != InvalidNodeId) {
    Copy.ConditionNegated = !Copy.ConditionNegated;
    Copy.Then = Copy.Else;
    Copy.Else = InvalidNodeId;
  } else {
    return IfId;
  }
  return Tree.addNode(std::move(Copy));
}

void collectGotoTargets(const StructuredTree &Tree, NodeId Id,
                        std::set<BlockId> &Targets) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return;
  }
  if ((Node->Kind == StructuredNodeKind::Goto ||
       Node->Kind == StructuredNodeKind::Break ||
       Node->Kind == StructuredNodeKind::Continue) &&
      Node->Target != InvalidBlockId) {
    Targets.insert(Node->Target);
  }
  for (NodeId Child : Node->Children) {
    collectGotoTargets(Tree, Child, Targets);
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    collectGotoTargets(Tree, Case.Body, Targets);
  }
  collectGotoTargets(Tree, Node->Then, Targets);
  collectGotoTargets(Tree, Node->Else, Targets);
  collectGotoTargets(Tree, Node->Body, Targets);
  collectGotoTargets(Tree, Node->Default, Targets);
}

unsigned countControlTransferTargetRefs(const StructuredTree &Tree, NodeId Id,
                                        BlockId Target) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return 0;
  }

  unsigned Count = 0;
  if ((Node->Kind == StructuredNodeKind::Goto ||
       Node->Kind == StructuredNodeKind::Break ||
       Node->Kind == StructuredNodeKind::Continue) &&
      Node->Target == Target) {
    ++Count;
  }
  for (NodeId Child : Node->Children) {
    Count += countControlTransferTargetRefs(Tree, Child, Target);
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    Count += countControlTransferTargetRefs(Tree, Case.Body, Target);
  }
  Count += countControlTransferTargetRefs(Tree, Node->Then, Target);
  Count += countControlTransferTargetRefs(Tree, Node->Else, Target);
  Count += countControlTransferTargetRefs(Tree, Node->Body, Target);
  Count += countControlTransferTargetRefs(Tree, Node->Default, Target);
  return Count;
}

bool isStructuredIfNode(const StructuredNode &Node) {
  return Node.Kind == StructuredNodeKind::If && Node.Children.empty() &&
         (Node.Then != InvalidNodeId || Node.Else != InvalidNodeId);
}

bool isStructuredSwitchNode(const StructuredNode &Node) {
  return Node.Kind == StructuredNodeKind::Switch && Node.Children.empty() &&
         (!Node.StructuredCases.empty() || Node.Default != InvalidNodeId);
}

template <typename VisitChild>
void forEachStructuredChild(const StructuredNode &Node, VisitChild &&Visit) {
  for (NodeId Child : Node.Children) {
    Visit(Child);
  }
  for (const StructuredSwitchCase &Case : Node.StructuredCases) {
    Visit(Case.Body);
  }
  Visit(Node.Then);
  Visit(Node.Else);
  Visit(Node.Body);
  Visit(Node.Default);
}

void appendFallbackIfTargets(const StructuredCFG &Cfg,
                             const StructuredNode &Node,
                             std::vector<BlockId> &Targets) {
  BlockId TrueTarget = Node.TrueTarget;
  BlockId FalseTarget = Node.FalseTarget;
  if ((TrueTarget == InvalidBlockId || FalseTarget == InvalidBlockId) &&
      Node.Block != InvalidBlockId) {
    const CFGBlock *Block = Cfg.getBlock(Node.Block);
    if (Block != nullptr && Block->Successors.size() >= 2) {
      if (TrueTarget == InvalidBlockId) {
        TrueTarget = Block->Successors[0];
      }
      if (FalseTarget == InvalidBlockId) {
        FalseTarget = Block->Successors[1];
      }
    }
  }
  if (TrueTarget != InvalidBlockId) {
    Targets.push_back(TrueTarget);
  }
  if (FalseTarget != InvalidBlockId) {
    Targets.push_back(FalseTarget);
  }
}

BlockId fallbackSwitchDefaultTarget(const StructuredCFG &Cfg,
                                    const StructuredNode &Node) {
  BlockId DefaultTarget = Node.DefaultTarget;
  if (DefaultTarget == InvalidBlockId && Node.Block != InvalidBlockId) {
    const CFGBlock *Block = Cfg.getBlock(Node.Block);
    if (Block != nullptr && !Block->Successors.empty()) {
      DefaultTarget = Block->Successors.front();
    }
  }
  return DefaultTarget;
}

void collectStructuredNodeTargets(const StructuredCFG &Cfg,
                                  const StructuredNode &Node,
                                  std::set<BlockId> &Targets) {
  auto AddTarget = [&](BlockId Target) {
    if (Target != InvalidBlockId) {
      Targets.insert(Target);
    }
  };
  if (Node.Kind == StructuredNodeKind::Goto ||
      Node.Kind == StructuredNodeKind::Break ||
      Node.Kind == StructuredNodeKind::Continue) {
    AddTarget(Node.Target);
  }
  if (Node.Kind == StructuredNodeKind::If && !isStructuredIfNode(Node)) {
    std::vector<BlockId> BranchTargets;
    appendFallbackIfTargets(Cfg, Node, BranchTargets);
    for (BlockId Target : BranchTargets) {
      AddTarget(Target);
    }
  }
  if (Node.Kind == StructuredNodeKind::Switch &&
      !isStructuredSwitchNode(Node)) {
    AddTarget(fallbackSwitchDefaultTarget(Cfg, Node));
    for (const SwitchCase &Case : Node.Cases) {
      AddTarget(Case.Target);
    }
  }
}

template <typename VisitTarget>
void forEachStructuredNodeTargetRef(const StructuredCFG &Cfg,
                                    const StructuredNode &Node,
                                    VisitTarget &&Visit) {
  auto VisitIfValid = [&](BlockId Target) {
    if (Target != InvalidBlockId) {
      Visit(Target);
    }
  };
  if (Node.Kind == StructuredNodeKind::Goto ||
      Node.Kind == StructuredNodeKind::Break ||
      Node.Kind == StructuredNodeKind::Continue) {
    VisitIfValid(Node.Target);
  }
  if (Node.Kind == StructuredNodeKind::If && !isStructuredIfNode(Node)) {
    std::vector<BlockId> BranchTargets;
    appendFallbackIfTargets(Cfg, Node, BranchTargets);
    for (BlockId BranchTarget : BranchTargets) {
      VisitIfValid(BranchTarget);
    }
  }
  if (Node.Kind == StructuredNodeKind::Switch &&
      !isStructuredSwitchNode(Node)) {
    VisitIfValid(fallbackSwitchDefaultTarget(Cfg, Node));
    for (const SwitchCase &Case : Node.Cases) {
      VisitIfValid(Case.Target);
    }
  }
}

unsigned countStructuredNodeTargetRefs(const StructuredCFG &Cfg,
                                       const StructuredNode &Node,
                                       BlockId Target) {
  if (Target == InvalidBlockId) {
    return 0;
  }
  unsigned Count = 0;
  forEachStructuredNodeTargetRef(Cfg, Node, [&](BlockId RefTarget) {
    if (RefTarget == Target) {
      ++Count;
    }
  });
  return Count;
}

unsigned countRenderedTargetRefsInSubtree(
    const StructuredCFG &Cfg, const StructuredTree &Tree, NodeId Id,
    BlockId Target, std::vector<unsigned> &Memo,
    std::vector<std::uint8_t> &Computed,
    std::vector<std::uint8_t> &Active) {
  if (Id == InvalidNodeId) {
    return 0;
  }
  if (Id >= Memo.size()) {
    return 0;
  }
  if (Computed[Id]) {
    return Memo[Id];
  }
  if (Active[Id]) {
    return 0;
  }
  Active[Id] = 1;
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    Active[Id] = 0;
    Memo[Id] = 0;
    Computed[Id] = 1;
    return 0;
  }
  unsigned Count = countStructuredNodeTargetRefs(Cfg, *Node, Target);
  forEachStructuredChild(*Node, [&](NodeId Child) {
    Count += countRenderedTargetRefsInSubtree(Cfg, Tree, Child, Target, Memo,
                                              Computed, Active);
  });
  Active[Id] = 0;
  Memo[Id] = Count;
  Computed[Id] = 1;
  return Count;
}

unsigned countRenderedTargetRefsInTree(const StructuredCFG &Cfg,
                                       const StructuredTree &Tree,
                                       NodeId RootId, BlockId Target) {
  if (RootId == InvalidNodeId || Target == InvalidBlockId) {
    return 0;
  }
  std::vector<unsigned> Memo(Tree.nodes().size(), 0);
  std::vector<std::uint8_t> Computed(Tree.nodes().size(), 0);
  std::vector<std::uint8_t> Active(Tree.nodes().size(), 0);
  return countRenderedTargetRefsInSubtree(Cfg, Tree, RootId, Target, Memo,
                                          Computed, Active);
}

llvm::DenseMap<BlockId, unsigned>
collectAllRenderedTargetRefCounts(const StructuredCFG &Cfg,
                                  const StructuredTree &Tree, NodeId RootId) {
  llvm::DenseMap<BlockId, unsigned> Counts;
  if (RootId == InvalidNodeId) {
    return Counts;
  }
  const std::size_t NodeCount = Tree.nodes().size();
  if (RootId >= NodeCount) {
    return Counts;
  }
  std::vector<std::uint8_t> State(NodeCount, 0);
  std::vector<NodeId> PostOrder;
  bool HasCycle = false;
  auto Dfs = [&](auto &Self, NodeId Id) -> void {
    if (Id == InvalidNodeId || Id >= NodeCount) {
      return;
    }
    if (State[Id] == 1) {
      HasCycle = true;
      return;
    }
    if (State[Id] == 2) {
      return;
    }
    const StructuredNode *Node = Tree.getNode(Id);
    if (Node == nullptr) {
      State[Id] = 2;
      return;
    }
    State[Id] = 1;
    forEachStructuredChild(*Node, [&](NodeId Child) { Self(Self, Child); });
    State[Id] = 2;
    PostOrder.push_back(Id);
  };
  Dfs(Dfs, RootId);

  if (HasCycle) {
    std::set<BlockId> Targets;
    for (NodeId Id : PostOrder) {
      const StructuredNode *Node = Tree.getNode(Id);
      if (Node == nullptr) {
        continue;
      }
      forEachStructuredNodeTargetRef(Cfg, *Node, [&](BlockId Target) {
        Targets.insert(Target);
      });
    }
    for (BlockId Target : Targets) {
      Counts[Target] = countRenderedTargetRefsInTree(Cfg, Tree, RootId, Target);
    }
    return Counts;
  }

  std::vector<unsigned> Multiplicity(NodeCount, 0);
  Multiplicity[RootId] = 1;
  for (auto It = PostOrder.rbegin(); It != PostOrder.rend(); ++It) {
    NodeId Id = *It;
    const StructuredNode *Node = Tree.getNode(Id);
    if (Node == nullptr) {
      continue;
    }
    const unsigned Mult = Multiplicity[Id];
    forEachStructuredNodeTargetRef(Cfg, *Node, [&](BlockId Target) {
      Counts[Target] += Mult;
    });
    forEachStructuredChild(*Node, [&](NodeId Child) {
      if (Child == InvalidNodeId || Child >= NodeCount) {
        return;
      }
      Multiplicity[Child] += Mult;
    });
  }
  return Counts;
}

void collectReachableTargetsImpl(const StructuredCFG &Cfg,
                                 const StructuredTree &Tree, NodeId Id,
                                 NodeId SkipParent, unsigned SkipBegin,
                                 unsigned SkipEnd,
                                 llvm::DenseSet<NodeId> &Visited,
                                 std::set<BlockId> &Targets) {
  if (Id == InvalidNodeId || !Visited.insert(Id).second) {
    return;
  }
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return;
  }
  collectStructuredNodeTargets(Cfg, *Node, Targets);
  for (unsigned I = 0; I < Node->Children.size(); ++I) {
    if (Id == SkipParent && I >= SkipBegin && I < SkipEnd) {
      continue;
    }
    collectReachableTargetsImpl(Cfg, Tree, Node->Children[I], SkipParent,
                                SkipBegin, SkipEnd, Visited, Targets);
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    collectReachableTargetsImpl(Cfg, Tree, Case.Body, SkipParent, SkipBegin,
                                SkipEnd, Visited, Targets);
  }
  for (NodeId Child : {Node->Then, Node->Else, Node->Body, Node->Default}) {
    collectReachableTargetsImpl(Cfg, Tree, Child, SkipParent, SkipBegin,
                                SkipEnd, Visited, Targets);
  }
}

void collectReachableTargets(const StructuredCFG &Cfg,
                             const StructuredTree &Tree, NodeId RootId,
                             std::set<BlockId> &Targets) {
  if (RootId == InvalidNodeId) {
    return;
  }
  llvm::DenseSet<NodeId> Visited;
  collectReachableTargetsImpl(Cfg, Tree, RootId, InvalidNodeId, 0, 0, Visited,
                              Targets);
}

void collectReachableTargetsExcludingChildren(
    const StructuredCFG &Cfg, const StructuredTree &Tree, NodeId RootId,
    NodeId ExcludedParent, unsigned Begin, unsigned End,
    std::set<BlockId> &Targets) {
  if (RootId == InvalidNodeId) {
    return;
  }
  llvm::DenseSet<NodeId> Visited;
  collectReachableTargetsImpl(Cfg, Tree, RootId, ExcludedParent, Begin, End,
                              Visited, Targets);
}

void collectSubtreeBlocks(const StructuredTree &Tree, NodeId Id,
                          std::set<BlockId> &Blocks,
                          std::set<NodeId> &Visited) {
  if (Id == InvalidNodeId || !Visited.insert(Id).second) {
    return;
  }
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return;
  }
  if (Node->Block != InvalidBlockId) {
    Blocks.insert(Node->Block);
  }
  for (NodeId Child : Node->Children) {
    collectSubtreeBlocks(Tree, Child, Blocks, Visited);
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    collectSubtreeBlocks(Tree, Case.Body, Blocks, Visited);
  }
  collectSubtreeBlocks(Tree, Node->Then, Blocks, Visited);
  collectSubtreeBlocks(Tree, Node->Else, Blocks, Visited);
  collectSubtreeBlocks(Tree, Node->Body, Blocks, Visited);
  collectSubtreeBlocks(Tree, Node->Default, Blocks, Visited);
}

void collectStructuredBreakTargets(const StructuredTree &Tree, NodeId Id,
                                   std::set<BlockId> &Targets,
                                   std::vector<std::uint8_t> &Visited) {
  if (Id == InvalidNodeId || Id >= Visited.size() || Visited[Id]) {
    return;
  }
  Visited[Id] = 1;
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return;
  }
  if (Node->Kind == StructuredNodeKind::While ||
      Node->Kind == StructuredNodeKind::DoWhile ||
      Node->Kind == StructuredNodeKind::InfiniteLoop ||
      Node->Kind == StructuredNodeKind::Switch) {
    if (Node->BreakTarget != InvalidBlockId) {
      Targets.insert(Node->BreakTarget);
    }
  }
  for (NodeId Child : Node->Children) {
    collectStructuredBreakTargets(Tree, Child, Targets, Visited);
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    collectStructuredBreakTargets(Tree, Case.Body, Targets, Visited);
  }
  collectStructuredBreakTargets(Tree, Node->Then, Targets, Visited);
  collectStructuredBreakTargets(Tree, Node->Else, Targets, Visited);
  collectStructuredBreakTargets(Tree, Node->Body, Targets, Visited);
  collectStructuredBreakTargets(Tree, Node->Default, Targets, Visited);
}

NodeId buildSequenceFromRange(StructuredTree &Tree,
                              const std::vector<NodeId> &Children,
                              unsigned Begin, unsigned End);

// Fold a guard that jumps to a following terminal block before the real loop
// entry, e.g. "if goto return; goto loop; label return; return; loop".
bool foldGuardedTerminalIntoSequence(const StructuredCFG &Cfg,
                                     StructuredTree &Tree, NodeId RootId,
                                     NodeId SequenceId) {
  const StructuredNode *OldSequence = Tree.getNode(SequenceId);
  if (OldSequence == nullptr ||
      OldSequence->Kind != StructuredNodeKind::Sequence ||
      OldSequence->Children.size() < 4) {
    return false;
  }
  const std::vector<NodeId> OldChildren = OldSequence->Children;

  for (unsigned PrefixIndex = 0; PrefixIndex + 1 < OldChildren.size();
       ++PrefixIndex) {
    const StructuredNode *Prefix = Tree.getNode(OldChildren[PrefixIndex]);
    if (Prefix == nullptr || Prefix->Kind != StructuredNodeKind::Sequence ||
        Prefix->Children.size() < 2) {
      continue;
    }

    BlockId FollowTarget = InvalidBlockId;
    if (!gotoTargetDeep(Tree, Prefix->Children.back(), FollowTarget)) {
      continue;
    }

    const StructuredNode *IfNode =
        Tree.getNode(Prefix->Children[Prefix->Children.size() - 2]);
    if (IfNode == nullptr || IfNode->Kind != StructuredNodeKind::If) {
      continue;
    }

    BlockId ThenTarget = InvalidBlockId;
    BlockId ElseTarget = InvalidBlockId;
    bool ThenIsGoto = gotoTargetDeep(Tree, IfNode->Then, ThenTarget);
    bool ElseIsGoto = gotoTargetDeep(Tree, IfNode->Else, ElseTarget);
    if (ThenIsGoto == ElseIsGoto) {
      continue;
    }
    bool TerminalIsThen = ThenIsGoto;
    BlockId TerminalTarget = TerminalIsThen ? ThenTarget : ElseTarget;

    unsigned TerminalLabel = PrefixIndex + 1;
    BlockId Label = InvalidBlockId;
    if (!labelBlock(Tree, OldChildren[TerminalLabel], Label) ||
        Label != TerminalTarget) {
      continue;
    }
    if (countRenderedTargetRefsInTree(Cfg, Tree, RootId, TerminalTarget) != 1) {
      continue;
    }

    unsigned TerminalEnd = TerminalLabel + 1;
    while (TerminalEnd < OldChildren.size()) {
      if (endsWithUnconditionalRenderedTransfer(
              Tree, OldChildren[TerminalEnd])) {
        ++TerminalEnd;
        break;
      }
      ++TerminalEnd;
    }
    if (TerminalEnd >= OldChildren.size()) {
      continue;
    }

    BlockId NextEntry = followingEntryBlock(Tree, OldChildren[TerminalEnd]);
    if (NextEntry != FollowTarget) {
      continue;
    }

    StructuredNode FoldedIf = *IfNode;
    StructuredNode FoldedPrefix = *Prefix;
    NodeId TerminalBody = buildSequenceFromRange(
        Tree, OldChildren, TerminalLabel + 1, TerminalEnd);
    if (TerminalIsThen) {
      FoldedIf.Then = TerminalBody;
    } else {
      FoldedIf.Else = TerminalBody;
    }
    NodeId FoldedIfId = Tree.addNode(std::move(FoldedIf));

    FoldedPrefix.Children[FoldedPrefix.Children.size() - 2] = FoldedIfId;
    FoldedPrefix.Children.pop_back();
    NodeId FoldedPrefixId = Tree.addNode(std::move(FoldedPrefix));

    std::vector<NodeId> NewChildren;
    NewChildren.insert(NewChildren.end(), OldChildren.begin(),
                       OldChildren.begin() + PrefixIndex);
    NewChildren.push_back(FoldedPrefixId);
    NewChildren.insert(NewChildren.end(), OldChildren.begin() + TerminalEnd,
                       OldChildren.end());

    StructuredNode &Sequence = Tree.nodes()[SequenceId];
    Sequence.Children = std::move(NewChildren);
    return true;
  }
  return false;
}

bool hasExternalEntryIntoWrappedSegment(const StructuredCFG &Cfg,
                                        const std::set<BlockId> &WrappedBlocks,
                                        BlockId GuardBlock, BlockId SkipTarget) {
  const CFGBlock *GuardCfg =
      GuardBlock == InvalidBlockId ? nullptr : Cfg.getBlock(GuardBlock);
  for (BlockId Block : WrappedBlocks) {
    for (BlockId Pred : Cfg.predecessorsOf(Block)) {
      if (WrappedBlocks.count(Pred) != 0) {
        continue;
      }
      if (Pred == GuardBlock && GuardCfg != nullptr) {
        // The guard itself may only enter the wrapped segment through its
        // continuation edge (the arm that does not take the guarded skip).
        bool Allowed = false;
        if (GuardCfg->Terminator == TerminatorKind::Branch &&
            GuardCfg->Successors.size() == 2) {
          if ((GuardCfg->Successors[0] == Block &&
               GuardCfg->Successors[1] == SkipTarget) ||
              (GuardCfg->Successors[1] == Block &&
               GuardCfg->Successors[0] == SkipTarget)) {
            Allowed = true;
          }
        } else if (GuardCfg->Successors.size() == 1 &&
                   GuardCfg->Successors[0] == Block) {
          Allowed = true;
        }
        if (Allowed) {
          continue;
        }
      }
      return true;
    }
  }
  return false;
}

// Fold a forward guard that skips a non-empty wrapped segment:
// "if (c) goto L; S...; L:" becomes "if (!c) { S...; } L:".  The target label
// stays in place for subsequent or outer references.  Folding iterates from
// right to left so consecutive guards to the same label nest cleanly from the
// inside out.
void flattenSequenceChildrenForFold(const StructuredTree &Tree, NodeId Id,
                                    std::vector<NodeId> &Out,
                                    std::set<NodeId> &Active) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr || Node->Kind != StructuredNodeKind::Sequence) {
    Out.push_back(Id);
    return;
  }
  if (!Active.insert(Id).second) {
    Out.push_back(Id);
    return;
  }
  for (NodeId Child : Node->Children) {
    flattenSequenceChildrenForFold(Tree, Child, Out, Active);
  }
  Active.erase(Id);
}

bool foldGuardedForwardSkipIntoSequence(const StructuredCFG &Cfg,
                                        StructuredTree &Tree, NodeId RootId,
                                        NodeId SequenceId) {
  const StructuredNode *OldSequence = Tree.getNode(SequenceId);
  if (OldSequence == nullptr ||
      OldSequence->Kind != StructuredNodeKind::Sequence ||
      OldSequence->Children.size() < 3) {
    return false;
  }
  const std::vector<NodeId> OldChildren = OldSequence->Children;
  // Structuring nests plain Sequences as branch wrappers.  Flatten them for
  // matching only, and restore the original shape when nothing folds.
  std::vector<NodeId> Children;
  std::set<NodeId> Active;
  flattenSequenceChildrenForFold(Tree, SequenceId, Children, Active);
  if (Children.size() < 3) {
    return false;
  }
  Tree.nodes()[SequenceId].Children = Children;
  auto RestoreChildren = [&]() {
    Tree.nodes()[SequenceId].Children = OldChildren;
  };

  for (unsigned GuardIndex = Children.size(); GuardIndex-- > 0;) {
    const StructuredNode *GuardChild =
        Tree.getNode(Children[GuardIndex]);
    // flattenSequenceChildrenForFold already expanded nested Sequences, so a
    // guard candidate must be a plain If node.  Copy it before any addNode
    // call below can reallocate the tree's node storage.
    if (GuardChild == nullptr ||
        GuardChild->Kind != StructuredNodeKind::If) {
      continue;
    }
    const StructuredNode GuardSnapshot = *GuardChild;
    if (!GuardSnapshot.Children.empty() ||
        GuardSnapshot.Then == InvalidNodeId ||
        GuardSnapshot.Else != InvalidNodeId) {
      continue;
    }

    BlockId SkipTarget = InvalidBlockId;
    bool ThenIsPureGoto = false;
    std::vector<NodeId> ThenBodyChildren;
    BlockId OtherArmEntry = InvalidBlockId;
    if (gotoTargetDeep(Tree, GuardSnapshot.Then, SkipTarget)) {
      ThenIsPureGoto = true;
      OtherArmEntry = SkipTarget;
    } else {
      // Also fold a non-empty guard arm that ends in an unconditional jump to
      // the same forward skip target:
      // "if (c) { Body1...; goto L; } Body2...; L:"
      //   -> "if (c) { Body1...; } else { Body2...; } L:".
      const StructuredNode *ThenNode = Tree.getNode(GuardSnapshot.Then);
      if (ThenNode == nullptr ||
          ThenNode->Kind != StructuredNodeKind::Sequence ||
          ThenNode->Children.size() < 2) {
        continue;
      }
      if (!gotoTargetDeep(Tree, ThenNode->Children.back(), SkipTarget) ||
          SkipTarget == InvalidBlockId) {
        continue;
      }
      ThenBodyChildren.assign(ThenNode->Children.begin(),
                              ThenNode->Children.end() - 1);
      OtherArmEntry = followingEntryBlock(Tree, GuardSnapshot.Then);
      if (OtherArmEntry == InvalidBlockId) {
        continue;
      }
    }

    unsigned TargetIndex = Children.size();
    for (unsigned I = GuardIndex + 1; I < Children.size(); ++I) {
      if (followingEntryBlock(Tree, Children[I]) == SkipTarget) {
        TargetIndex = I;
        break;
      }
    }
    if (TargetIndex == Children.size() ||
        TargetIndex <= GuardIndex + 1) {
      continue;
    }

    // (a) Collect every block rendered inside the segment that would move
    // into the new If arm.
    std::set<BlockId> WrappedBlocks;
    std::set<NodeId> WrappedVisited;
    for (unsigned I = GuardIndex + 1; I < TargetIndex; ++I) {
      collectSubtreeBlocks(Tree, Children[I], WrappedBlocks,
                           WrappedVisited);
    }

    // The guard arm's own blocks must stay disjoint from the wrapped segment
    // and must not contain the skip target label.
    std::set<BlockId> ThenBlocks;
    std::set<NodeId> ThenVisited;
    collectSubtreeBlocks(Tree, GuardSnapshot.Then, ThenBlocks, ThenVisited);
    if (ThenBlocks.count(SkipTarget) != 0) {
      continue;
    }
    bool ThenOverlapsWrapped = false;
    for (BlockId Block : ThenBlocks) {
      if (WrappedBlocks.count(Block) != 0) {
        ThenOverlapsWrapped = true;
        break;
      }
    }
    if (ThenOverlapsWrapped) {
      continue;
    }

    // (b) Reject when an already rendered transfer outside the wrapped range
    // targets one of its blocks.  Moving those blocks under the guard would
    // change which path reaches them.
    std::set<BlockId> ExternalTargets;
    collectReachableTargetsExcludingChildren(
        Cfg, Tree, RootId, SequenceId, GuardIndex + 1, TargetIndex,
        ExternalTargets);
    bool ExternalRenderedReference = false;
    for (BlockId Block : WrappedBlocks) {
      if (ExternalTargets.count(Block) != 0) {
        ExternalRenderedReference = true;
        break;
      }
    }
    if (ExternalRenderedReference) {
      continue;
    }

    // (c) Reject when the CFG has any predecessor entering the wrapped segment
    // from outside the guard continuation.  This also protects against a
    // parent region later emitting a goto to a block whose label was moved
    // under the guard.
    if (hasExternalEntryIntoWrappedSegment(Cfg, WrappedBlocks,
                                           GuardSnapshot.Block,
                                           OtherArmEntry)) {
      continue;
    }

    // (d) Keep Children[TargetIndex] (the label for SkipTarget) in place.
    StructuredNode FoldedIf = GuardSnapshot;
    if (ThenIsPureGoto) {
      FoldedIf.ConditionNegated = !FoldedIf.ConditionNegated;
      FoldedIf.Then = buildSequenceFromRange(Tree, Children,
                                             GuardIndex + 1, TargetIndex);
    } else {
      FoldedIf.Then =
          buildSequenceFromRange(Tree, ThenBodyChildren, 0,
                                 ThenBodyChildren.size());
      FoldedIf.Else = buildSequenceFromRange(Tree, Children,
                                             GuardIndex + 1, TargetIndex);
    }
    NodeId ReplacementId = Tree.addNode(std::move(FoldedIf));

    std::vector<NodeId> NewChildren;
    NewChildren.insert(NewChildren.end(), Children.begin(),
                       Children.begin() + GuardIndex);
    NewChildren.push_back(ReplacementId);
    NewChildren.insert(NewChildren.end(), Children.begin() + TargetIndex,
                       Children.end());
    Tree.nodes()[SequenceId].Children = std::move(NewChildren);
    return true;
  }
  RestoreChildren();
  return false;
}

NodeId buildSequenceFromRange(StructuredTree &Tree,
                              const std::vector<NodeId> &Children,
                              unsigned Begin, unsigned End) {
  StructuredNode Sequence;
  Sequence.Kind = StructuredNodeKind::Sequence;
  for (unsigned I = Begin; I < End; ++I) {
    Sequence.Children.push_back(Children[I]);
  }
  return Tree.addNode(std::move(Sequence));
}

bool reachesJoinBlock(const StructuredCFG &Cfg, const StructuredTree &Tree,
                      NodeId Id, BlockId Join) {
  BlockId Target = InvalidBlockId;
  if (gotoTargetDeep(Tree, Id, Target)) {
    return Target == Join;
  }
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if (Node->Kind == StructuredNodeKind::BasicBlock) {
    const CFGBlock *Block = Cfg.getBlock(Node->Block);
    return Block != nullptr && hasSuccessorTarget(*Block, Join);
  }
  if (Node->Kind == StructuredNodeKind::Sequence && !Node->Children.empty()) {
    return reachesJoinBlock(Cfg, Tree, Node->Children.back(), Join);
  }
  return false;
}

bool isStraightLineTerminalChild(const StructuredCFG &Cfg,
                                 const StructuredTree &Tree, NodeId Id) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  switch (Node->Kind) {
  case StructuredNodeKind::Label:
  case StructuredNodeKind::Return:
  case StructuredNodeKind::Unreachable:
    return true;
  case StructuredNodeKind::BasicBlock: {
    const CFGBlock *Block = Cfg.getBlock(Node->Block);
    if (Block == nullptr) {
      Block = Cfg.getBodyBlock(Node->Block);
    }
    if (Block == nullptr) {
      return false;
    }
    return Block->Terminator == TerminatorKind::Fallthrough ||
           Block->Terminator == TerminatorKind::Return ||
           Block->Terminator == TerminatorKind::Unreachable;
  }
  case StructuredNodeKind::Sequence:
    for (NodeId Child : Node->Children) {
      if (!isStraightLineTerminalChild(Cfg, Tree, Child)) {
        return false;
      }
    }
    return true;
  default:
    return false;
  }
}

struct GotoSiteMatch {
  NodeId Id = InvalidNodeId;
  BlockId BranchBlock = InvalidBlockId;
  BlockId LoopBreakTarget = InvalidBlockId;
  unsigned Count = 0;
};

void findGotoSiteInSubtree(const StructuredTree &Tree, NodeId Id,
                           BlockId Target, BlockId EnclosingBlock, bool InLoop,
                           BlockId LoopBreakTarget, GotoSiteMatch &Match) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return;
  }
  if ((Node->Kind == StructuredNodeKind::Goto ||
       Node->Kind == StructuredNodeKind::Break) &&
      Node->Target == Target) {
    if (InLoop && Target != LoopBreakTarget) {
      ++Match.Count;
      if (Match.Count == 1) {
        Match.Id = Id;
        Match.BranchBlock = EnclosingBlock;
        Match.LoopBreakTarget = LoopBreakTarget;
      }
    }
    return;
  }
  BlockId NextEnclosing =
      Node->Kind == StructuredNodeKind::If && Node->Block != InvalidBlockId
          ? Node->Block
          : EnclosingBlock;
  bool IsLoop = Node->Kind == StructuredNodeKind::While ||
                Node->Kind == StructuredNodeKind::DoWhile ||
                Node->Kind == StructuredNodeKind::InfiniteLoop;
  bool NextInLoop = InLoop || IsLoop;
  BlockId NextLoopBreakTarget =
      IsLoop && Node->BreakTarget != InvalidBlockId ? Node->BreakTarget
                                                    : LoopBreakTarget;
  for (NodeId Child : Node->Children) {
    findGotoSiteInSubtree(Tree, Child, Target, NextEnclosing, NextInLoop,
                          NextLoopBreakTarget, Match);
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    findGotoSiteInSubtree(Tree, Case.Body, Target, NextEnclosing, NextInLoop,
                          NextLoopBreakTarget, Match);
  }
  for (NodeId Child : {Node->Then, Node->Else, Node->Body, Node->Default}) {
    if (Child != InvalidNodeId) {
      findGotoSiteInSubtree(Tree, Child, Target, NextEnclosing, NextInLoop,
                            NextLoopBreakTarget, Match);
    }
  }
}

NodeId replaceGotoWithReplacementCopy(StructuredTree &Tree, NodeId Id,
                                      BlockId Target, NodeId Replacement,
                                      bool &Changed) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return Id;
  }
  if ((Node->Kind == StructuredNodeKind::Goto ||
       Node->Kind == StructuredNodeKind::Break) &&
      Node->Target == Target) {
    Changed = true;
    return Replacement;
  }
  StructuredNode Copy = *Node;
  bool LocalChanged = false;
  for (NodeId &Child : Copy.Children) {
    bool ChildChanged = false;
    NodeId NewChild = replaceGotoWithReplacementCopy(
        Tree, Child, Target, Replacement, ChildChanged);
    if (ChildChanged) {
      Child = NewChild;
      LocalChanged = true;
    }
  }
  for (StructuredSwitchCase &Case : Copy.StructuredCases) {
    bool ChildChanged = false;
    NodeId NewBody = replaceGotoWithReplacementCopy(
        Tree, Case.Body, Target, Replacement, ChildChanged);
    if (ChildChanged) {
      Case.Body = NewBody;
      LocalChanged = true;
    }
  }
  for (NodeId *Slot : {&Copy.Then, &Copy.Else, &Copy.Body, &Copy.Default}) {
    if (*Slot == InvalidNodeId) {
      continue;
    }
    bool ChildChanged = false;
    NodeId NewChild = replaceGotoWithReplacementCopy(
        Tree, *Slot, Target, Replacement, ChildChanged);
    if (ChildChanged) {
      *Slot = NewChild;
      LocalChanged = true;
    }
  }
  if (!LocalChanged) {
    return Id;
  }
  Changed = true;
  return Tree.addNode(std::move(Copy));
}

// When a loop branch exits to a terminal block owned by an outer region, the
// reducer emits a goto to that block.  Once the outer sequence renders the
// terminal block right after the loop, move the single-reference terminal
// subtree into the goto site and delete the now-unreachable trailing copy.
// This is only done for a straight-line terminal exit whose sole rendered
// reference is the goto being replaced and whose CFG entry is that branch.
bool foldTerminalExitGotosIntoSubtree(const StructuredCFG &Cfg,
                                      StructuredTree &Tree, NodeId RootId,
                                      NodeId SequenceId) {
  const StructuredNode *OldSequence = Tree.getNode(SequenceId);
  if (OldSequence == nullptr ||
      OldSequence->Kind != StructuredNodeKind::Sequence ||
      OldSequence->Children.size() < 2) {
    return false;
  }
  const std::vector<NodeId> OldChildren = OldSequence->Children;
  std::vector<NodeId> Children;
  std::set<NodeId> Active;
  flattenSequenceChildrenForFold(Tree, SequenceId, Children, Active);
  if (Children.size() < 2) {
    return false;
  }
  Tree.nodes()[SequenceId].Children = Children;
  auto RestoreChildren = [&]() {
    Tree.nodes()[SequenceId].Children = OldChildren;
  };

  bool HasLabel = false;
  for (unsigned LabelIndex = 1; LabelIndex < Children.size(); ++LabelIndex) {
    const StructuredNode *ChildNode = Tree.getNode(Children[LabelIndex]);
    if (ChildNode != nullptr &&
        ChildNode->Kind == StructuredNodeKind::Label) {
      HasLabel = true;
      break;
    }
  }
  if (!HasLabel) {
    RestoreChildren();
    return false;
  }

  std::set<BlockId> EnclosingBreakTargets;
  std::vector<std::uint8_t> BreakTargetVisited(Tree.nodes().size(), 0);
  collectStructuredBreakTargets(Tree, RootId, EnclosingBreakTargets,
                                BreakTargetVisited);
  llvm::DenseMap<BlockId, unsigned> TargetRefCounts =
      collectAllRenderedTargetRefCounts(Cfg, Tree, RootId);

  for (unsigned LabelIndex = 1; LabelIndex < Children.size(); ++LabelIndex) {
    BlockId TargetBlock = InvalidBlockId;
    if (!labelBlock(Tree, Children[LabelIndex], TargetBlock)) {
      continue;
    }
    if (TargetBlock == InvalidBlockId) {
      continue;
    }
    // A block that is an implicit loop/switch break target may be reached by a
    // rendered `break` rather than an explicit goto; moving or deleting it would
    // change that path.
    if (EnclosingBreakTargets.count(TargetBlock) != 0) {
      continue;
    }
    auto RefCountIt = TargetRefCounts.find(TargetBlock);
    if (RefCountIt == TargetRefCounts.end() || RefCountIt->second != 1) {
      continue;
    }

    unsigned EndIndex = Children.size();
    bool FoundTerminal = false;
    bool NeedsTerminalNode = false;
    StructuredNodeKind ImplicitTerminalKind = StructuredNodeKind::Return;
    auto TerminalKindOfChild = [&](NodeId Id) -> StructuredNodeKind {
      const StructuredNode *Child = Tree.getNode(Id);
      if (Child == nullptr) {
        return StructuredNodeKind::Sequence;
      }
      while (Child->Kind == StructuredNodeKind::Sequence &&
             !Child->Children.empty()) {
        Child = Tree.getNode(Child->Children.back());
        if (Child == nullptr) {
          return StructuredNodeKind::Sequence;
        }
      }
      if (Child->Kind == StructuredNodeKind::Return ||
          Child->Kind == StructuredNodeKind::Unreachable) {
        return Child->Kind;
      }
      if (Child->Kind == StructuredNodeKind::BasicBlock) {
        const CFGBlock *Block = Cfg.getBlock(Child->Block);
        if (Block == nullptr) {
          Block = Cfg.getBodyBlock(Child->Block);
        }
        if (Block != nullptr &&
            Block->Terminator == TerminatorKind::Return) {
          return StructuredNodeKind::Return;
        }
        if (Block != nullptr &&
            Block->Terminator == TerminatorKind::Unreachable) {
          return StructuredNodeKind::Unreachable;
        }
      }
      return StructuredNodeKind::Sequence;
    };
    StructuredNodeKind PreviousTerminalKind =
        TerminalKindOfChild(Children[LabelIndex - 1]);
    if (!endsWithUnconditionalRenderedTransfer(Tree,
                                               Children[LabelIndex - 1]) &&
        PreviousTerminalKind != StructuredNodeKind::Return &&
        PreviousTerminalKind != StructuredNodeKind::Unreachable) {
      continue;
    }
    for (unsigned I = LabelIndex + 1; I < Children.size(); ++I) {
      if (!isStraightLineTerminalChild(Cfg, Tree, Children[I])) {
        break;
      }
      if (endsWithUnconditionalRenderedTransfer(Tree, Children[I])) {
        EndIndex = I + 1;
        FoundTerminal = true;
        break;
      }
      StructuredNodeKind TerminalKind = TerminalKindOfChild(Children[I]);
      if (TerminalKind == StructuredNodeKind::Return ||
          TerminalKind == StructuredNodeKind::Unreachable) {
        EndIndex = I + 1;
        FoundTerminal = true;
        NeedsTerminalNode = true;
        ImplicitTerminalKind = TerminalKind;
        break;
      }
    }
    if (!FoundTerminal) {
      continue;
    }

    GotoSiteMatch Match;
    for (unsigned I = 0; I < LabelIndex; ++I) {
      findGotoSiteInSubtree(Tree, Children[I], TargetBlock,
                            InvalidBlockId, /*InLoop=*/false,
                            InvalidBlockId, Match);
    }
    if (Match.Count != 1 || Match.Id == InvalidNodeId) {
      continue;
    }
    const StructuredNode *MatchNode = Tree.getNode(Match.Id);
    const CFGBlock *TargetCfg = Cfg.getBlock(TargetBlock);
    if (MatchNode != nullptr && TargetCfg != nullptr &&
        TargetCfg->Terminator == TerminatorKind::Return) {
      if (MatchNode->Kind == StructuredNodeKind::Goto) {
        // A goto to an outer terminal return block is only folded when the
        // rest of this sequence after the terminal is just redundant terminal
        // nodes.  A handler suffix (for example an unsafe trailing Break or an
        // externally-referenced label) would become reachable by fallthrough.
        bool TrailingOnlyTerminal = true;
        for (unsigned I = EndIndex; I < Children.size(); ++I) {
          const StructuredNode *TailChild = Tree.getNode(Children[I]);
          if (TailChild == nullptr) {
            continue;
          }
          if (TailChild->Kind != StructuredNodeKind::Return &&
              TailChild->Kind != StructuredNodeKind::Unreachable) {
            TrailingOnlyTerminal = false;
            break;
          }
        }
        if (!TrailingOnlyTerminal) {
          continue;
        }
      }
      if (MatchNode->Kind == StructuredNodeKind::Break &&
          Match.LoopBreakTarget != InvalidBlockId &&
          hasIdenticalReturnBlockSemantics(Cfg, TargetBlock,
                                           Match.LoopBreakTarget)) {
        continue;
      }
    }

    std::set<BlockId> MovedBlocks;
    std::set<NodeId> MovedVisited;
    for (unsigned I = LabelIndex; I < EndIndex; ++I) {
      collectSubtreeBlocks(Tree, Children[I], MovedBlocks, MovedVisited);
    }

    std::set<BlockId> ExternalTargets;
    collectReachableTargetsExcludingChildren(Cfg, Tree, RootId, SequenceId,
                                             LabelIndex, EndIndex,
                                             ExternalTargets);
    bool ReferencedExternally = false;
    for (BlockId Block : MovedBlocks) {
      if (Block == TargetBlock) {
        continue;
      }
      if (ExternalTargets.count(Block) != 0) {
        ReferencedExternally = true;
        break;
      }
    }
    if (ReferencedExternally) {
      continue;
    }

    bool ExternalEntry = false;
    for (BlockId Block : MovedBlocks) {
      for (BlockId Pred : Cfg.predecessorsOf(Block)) {
        if (MovedBlocks.count(Pred) != 0) {
          continue;
        }
        if (Block == TargetBlock && Pred == Match.BranchBlock) {
          continue;
        }
        ExternalEntry = true;
        break;
      }
      if (ExternalEntry) {
        break;
      }
    }
    if (ExternalEntry) {
      continue;
    }

    StructuredNode MovedSequence;
    MovedSequence.Kind = StructuredNodeKind::Sequence;
    for (unsigned I = LabelIndex; I < EndIndex; ++I) {
      MovedSequence.Children.push_back(Children[I]);
    }
    if (NeedsTerminalNode) {
      StructuredNode Terminal;
      Terminal.Kind = ImplicitTerminalKind;
      MovedSequence.Children.push_back(Tree.addNode(std::move(Terminal)));
    }
    NodeId MovedSequenceId = Tree.addNode(std::move(MovedSequence));

    std::vector<NodeId> UpdatedChildren = Children;
    bool Replaced = false;
    for (unsigned I = 0; I < LabelIndex; ++I) {
      bool ChildChanged = false;
      NodeId NewChild = replaceGotoWithReplacementCopy(
          Tree, UpdatedChildren[I], TargetBlock, MovedSequenceId,
          ChildChanged);
      if (ChildChanged) {
        UpdatedChildren[I] = NewChild;
        Replaced = true;
      }
    }
    if (!Replaced) {
      continue;
    }
    UpdatedChildren.erase(UpdatedChildren.begin() + LabelIndex,
                          UpdatedChildren.begin() + EndIndex);
    Tree.nodes()[SequenceId].Children = std::move(UpdatedChildren);
    return true;
  }
  RestoreChildren();
  return false;
}

bool foldGotoDiamond(const StructuredCFG &Cfg, StructuredTree &Tree,
                     NodeId RootId, NodeId SequenceId) {
  const StructuredNode *OldSequence = Tree.getNode(SequenceId);
  if (OldSequence == nullptr ||
      OldSequence->Kind != StructuredNodeKind::Sequence ||
      OldSequence->Children.size() < 6) {
    return false;
  }
  const std::vector<NodeId> OldChildren = OldSequence->Children;

  for (unsigned IfIndex = 0; IfIndex < OldChildren.size(); ++IfIndex) {
    const StructuredNode *IfNode = Tree.getNode(OldChildren[IfIndex]);
    if (IfNode == nullptr || IfNode->Kind != StructuredNodeKind::If ||
        IfNode->Then == InvalidNodeId || IfNode->Else == InvalidNodeId) {
      continue;
    }

    BlockId ThenTarget = InvalidBlockId;
    BlockId ElseTarget = InvalidBlockId;
    if (!gotoTargetDeep(Tree, IfNode->Then, ThenTarget) ||
        !gotoTargetDeep(Tree, IfNode->Else, ElseTarget)) {
      continue;
    }

    unsigned ThenLabel = OldChildren.size();
    unsigned ElseLabel = OldChildren.size();
    for (unsigned I = IfIndex + 1; I < OldChildren.size(); ++I) {
      BlockId Label = InvalidBlockId;
      if (!labelBlock(Tree, OldChildren[I], Label)) {
        continue;
      }
      if (Label == ThenTarget && ThenLabel == OldChildren.size()) {
        ThenLabel = I;
      }
      if (Label == ElseTarget && ElseLabel == OldChildren.size()) {
        ElseLabel = I;
      }
    }
    if (ThenLabel == OldChildren.size() || ElseLabel == OldChildren.size() ||
        ThenLabel == ElseLabel) {
      continue;
    }

    unsigned FirstLabel = std::min(ThenLabel, ElseLabel);
    unsigned SecondLabel = std::max(ThenLabel, ElseLabel);
    if (SecondLabel + 1 >= OldChildren.size()) {
      continue;
    }

    unsigned JoinLabel = OldChildren.size();
    for (unsigned I = SecondLabel + 1; I < OldChildren.size(); ++I) {
      BlockId Label = InvalidBlockId;
      if (!labelBlock(Tree, OldChildren[I], Label)) {
        continue;
      }
      if (reachesJoinBlock(Cfg, Tree, OldChildren[SecondLabel - 1],
                           Label) &&
          reachesJoinBlock(Cfg, Tree, OldChildren[I - 1], Label)) {
        JoinLabel = I;
        break;
      }
    }
    if (JoinLabel == OldChildren.size()) {
      continue;
    }

    StructuredNode FoldedIf = *IfNode;
    unsigned ThenBegin = ThenLabel + 1;
    unsigned ThenEnd = ThenLabel == FirstLabel ? SecondLabel : JoinLabel;
    unsigned ElseBegin = ElseLabel + 1;
    unsigned ElseEnd = ElseLabel == FirstLabel ? SecondLabel : JoinLabel;
    BlockId JoinBlock = InvalidBlockId;
    if (!labelBlock(Tree, OldChildren[JoinLabel], JoinBlock)) {
      continue;
    }
    BlockId TailTarget = InvalidBlockId;
    if (ThenEnd > ThenBegin &&
        gotoTarget(Tree, OldChildren[ThenEnd - 1], TailTarget) &&
        TailTarget == JoinBlock) {
      --ThenEnd;
    }
    TailTarget = InvalidBlockId;
    if (ElseEnd > ElseBegin &&
        gotoTarget(Tree, OldChildren[ElseEnd - 1], TailTarget) &&
        TailTarget == JoinBlock) {
      --ElseEnd;
    }
    if (ThenBegin >= ThenEnd || ElseBegin >= ElseEnd) {
      continue;
    }
    // Folding drops every child between the If and FirstLabel in addition to
    // the two branch labels. Reject when any dropped subtree defines a label
    // or block target still referenced by a transfer reachable from RootId
    // outside that dropped range; deleting it would leave an undeclared
    // structured_block_* goto. References that only live inside the dropped
    // prefix itself (or in unreachable/orphan nodes) do not keep it alive.
    std::set<BlockId> DroppedBlocks;
    std::set<NodeId> DroppedVisited;
    for (unsigned I = IfIndex + 1; I < FirstLabel; ++I) {
      collectSubtreeBlocks(Tree, OldChildren[I], DroppedBlocks,
                           DroppedVisited);
    }
    std::set<BlockId> ExternalTargets;
    collectReachableTargetsExcludingChildren(
        Cfg, Tree, RootId, SequenceId, IfIndex + 1, FirstLabel,
        ExternalTargets);
    bool DroppedTargetReferenced = false;
    for (BlockId Block : DroppedBlocks) {
      if (ExternalTargets.count(Block) != 0) {
        DroppedTargetReferenced = true;
        break;
      }
    }
    if (DroppedTargetReferenced) {
      continue;
    }
    // Folding deletes the Then/Else label nodes, so it is only sound
    // when the diamond's own transfers are the sole rendered references to
    // those blocks in the whole tree. Another transfer to the same block can
    // survive outside this Sequence subtree (e.g. in a loop-body copy
    // rewritten into do-while form); deleting the label would leave that
    // goto undeclared in the printed C.
    if (countRenderedTargetRefsInTree(Cfg, Tree, RootId, ThenTarget) != 1 ||
        countRenderedTargetRefsInTree(Cfg, Tree, RootId, ElseTarget) != 1) {
      continue;
    }
    FoldedIf.Then =
        buildSequenceFromRange(Tree, OldChildren, ThenBegin, ThenEnd);
    FoldedIf.Else =
        buildSequenceFromRange(Tree, OldChildren, ElseBegin, ElseEnd);
    NodeId FoldedIfId = Tree.addNode(std::move(FoldedIf));

    std::vector<NodeId> NewChildren;
    NewChildren.insert(NewChildren.end(), OldChildren.begin(),
                       OldChildren.begin() + IfIndex);
    NewChildren.push_back(FoldedIfId);
    NewChildren.insert(NewChildren.end(), OldChildren.begin() + JoinLabel,
                       OldChildren.end());
    StructuredNode &Sequence = Tree.nodes()[SequenceId];
    Sequence.Children = std::move(NewChildren);
    return true;
  }
  return false;
}

// --- F1-c: short-circuit cascade, forward-skip and 2-exit search loop folds --
//
// Conditions in the shared structured model are opaque payload ids, so a
// short-circuit `&&`/`||` cascade cannot be recomposed into one boolean
// expression (the legacy clang CFG did that in CompoundConditionBuilder).
// Instead these passes remove the cascade goto structurally:
//
//  * Forward skip: `if (c) goto L; T; L:` becomes `if (!c) { T } L:` where T is
//    moved (not copied), so a nonlinear SESE tail is allowed when its only
//    entry is the fallthrough from the If.
//  * Shared-arm cascade: `if (c0) { A } else { if (c1) goto A; B }` clones the
//    target arm A into the goto position (labels stripped) and moves B into
//    the opposite arm of `if (c1)`.  No path executes both copies of A; the
//    cloned arm must be acyclic, goto-free, TODO-free and bounded in size.
//  * Two-exit search loop: `while (c) { ...; if (f) goto FOUND; ... }
//    goto AFTER; FOUND: H; AFTER:` moves H into the break arm and drops both
//    gotos (`break` exits to AFTER on either path).

bool foldIsEmptySequence(const StructuredTree &Tree, NodeId Id,
                         unsigned Depth = 0) {
  if (Depth > 64) {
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
    if (!foldIsEmptySequence(Tree, Child, Depth + 1)) {
      return false;
    }
  }
  return true;
}

// Whether the leftmost rendered node of Id is the Label for Want.  Empty
// Sequence wrappers are skipped; every other control node refuses the check
// (the arm shapes handled here start directly with a Label).
bool foldStartsWithLabel(const StructuredTree &Tree, NodeId Id, BlockId Want,
                         unsigned Depth = 0) {
  if (Depth > 64 || Id == InvalidNodeId || Want == InvalidBlockId) {
    return false;
  }
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if (Node->Kind == StructuredNodeKind::Label) {
    return Node->Block == Want;
  }
  if (Node->Kind != StructuredNodeKind::Sequence) {
    return false;
  }
  for (NodeId Child : Node->Children) {
    if (foldIsEmptySequence(Tree, Child)) {
      continue;
    }
    return foldStartsWithLabel(Tree, Child, Want, Depth + 1);
  }
  return false;
}

bool foldLeftmostLabel(const StructuredTree &Tree, NodeId Id,
                       BlockId &Out, unsigned Depth = 0) {
  if (Depth > 64 || Id == InvalidNodeId) {
    return false;
  }
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if (Node->Kind == StructuredNodeKind::Label) {
    Out = Node->Block;
    return Out != InvalidBlockId;
  }
  if (Node->Kind != StructuredNodeKind::Sequence) {
    return false;
  }
  for (NodeId Child : Node->Children) {
    if (foldIsEmptySequence(Tree, Child)) {
      continue;
    }
    return foldLeftmostLabel(Tree, Child, Out, Depth + 1);
  }
  return false;
}

bool foldSubtreeContainsLabel(const StructuredTree &Tree, NodeId Id,
                              BlockId Want, unsigned Depth = 0) {
  if (Depth > 64 || Id == InvalidNodeId) {
    return false;
  }
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if (Node->Kind == StructuredNodeKind::Label) {
    return Node->Block == Want;
  }
  for (NodeId Child : Node->Children) {
    if (foldSubtreeContainsLabel(Tree, Child, Want, Depth + 1)) {
      return true;
    }
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    if (foldSubtreeContainsLabel(Tree, Case.Body, Want, Depth + 1)) {
      return true;
    }
  }
  return foldSubtreeContainsLabel(Tree, Node->Then, Want, Depth + 1) ||
         foldSubtreeContainsLabel(Tree, Node->Else, Want, Depth + 1) ||
         foldSubtreeContainsLabel(Tree, Node->Body, Want, Depth + 1) ||
         foldSubtreeContainsLabel(Tree, Node->Default, Want, Depth + 1);
}

bool foldSubtreeHasTodo(const StructuredCFG &Cfg, const StructuredTree &Tree,
                        NodeId Id, unsigned Depth = 0) {
  if (Depth > 64 || Id == InvalidNodeId) {
    return false;
  }
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  for (PayloadRef Ref : Node->Statements) {
    if (Ref.isValid() && Cfg.payloadHasTodo(Ref)) {
      return true;
    }
  }
  if (Node->Condition.isValid() && Cfg.payloadHasTodo(Node->Condition)) {
    return true;
  }
  bool ConditionTreeHasTodo = false;
  visitStructuredConditionPayloads(
      Node->ConditionTree, [&](PayloadRef Ref) {
        if (!ConditionTreeHasTodo && Cfg.payloadHasTodo(Ref)) {
          ConditionTreeHasTodo = true;
        }
      });
  if (ConditionTreeHasTodo) {
    return true;
  }
  for (const SwitchCase &Case : Node->Cases) {
    if (Case.Value.isValid() && Cfg.payloadHasTodo(Case.Value)) {
      return true;
    }
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    if (Case.Value.isValid() && Cfg.payloadHasTodo(Case.Value)) {
      return true;
    }
    if (foldSubtreeHasTodo(Cfg, Tree, Case.Body, Depth + 1)) {
      return true;
    }
  }
  for (NodeId Child : Node->Children) {
    if (foldSubtreeHasTodo(Cfg, Tree, Child, Depth + 1)) {
      return true;
    }
  }
  return foldSubtreeHasTodo(Cfg, Tree, Node->Then, Depth + 1) ||
         foldSubtreeHasTodo(Cfg, Tree, Node->Else, Depth + 1) ||
         foldSubtreeHasTodo(Cfg, Tree, Node->Body, Depth + 1) ||
         foldSubtreeHasTodo(Cfg, Tree, Node->Default, Depth + 1);
}

struct FoldCloneStats {
  std::size_t Blocks = 0;
  std::size_t Nodes = 0;
  std::size_t Statements = 0;
  bool HasSideEffect = false;
};

bool foldAnalyzeCloneCandidate(const StructuredCFG &Cfg,
                               const StructuredTree &Tree, NodeId Id,
                               FoldCloneStats &Stats, unsigned Depth = 0) {
  if (Depth > 64 || Id == InvalidNodeId) {
    return false;
  }
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  ++Stats.Nodes;
  // Observe side effects (storage writes, external calls, emitted events,
  // helper calls) including branch conditions and switch values.  The cascade
  // arms are mutually exclusive at runtime, so cloning a side-effecting arm
  // does not duplicate execution on any single path; instead callers tighten
  // the clone budget for such arms to bound code growth.
  for (PayloadRef Ref : Node->Statements) {
    if (Cfg.payloadHasSideEffect(Ref)) {
      Stats.HasSideEffect = true;
    }
  }
  if (Cfg.payloadHasSideEffect(Node->Condition)) {
    Stats.HasSideEffect = true;
  }
  visitStructuredConditionPayloads(
      Node->ConditionTree, [&](PayloadRef Ref) {
        if (Cfg.payloadHasSideEffect(Ref)) {
          Stats.HasSideEffect = true;
        }
      });
  for (const SwitchCase &Case : Node->Cases) {
    if (Cfg.payloadHasSideEffect(Case.Value)) {
      Stats.HasSideEffect = true;
    }
  }
  switch (Node->Kind) {
  case StructuredNodeKind::Label:
    return true; // labels are stripped from the clone
  case StructuredNodeKind::BasicBlock:
    ++Stats.Blocks;
    Stats.Statements += Node->Statements.size();
    return true;
  case StructuredNodeKind::Sequence:
    for (NodeId Child : Node->Children) {
      if (!foldAnalyzeCloneCandidate(Cfg, Tree, Child, Stats, Depth + 1)) {
        return false;
      }
    }
    return true;
  case StructuredNodeKind::If:
    if (!Node->Children.empty()) {
      return false;
    }
    if (Node->Then != InvalidNodeId &&
        !foldAnalyzeCloneCandidate(Cfg, Tree, Node->Then, Stats, Depth + 1)) {
      return false;
    }
    if (Node->Else != InvalidNodeId &&
        !foldAnalyzeCloneCandidate(Cfg, Tree, Node->Else, Stats, Depth + 1)) {
      return false;
    }
    return true;
  case StructuredNodeKind::Break:
  case StructuredNodeKind::Continue:
  case StructuredNodeKind::Return:
  case StructuredNodeKind::Unreachable:
  case StructuredNodeKind::SetIndicator:
    return true;
  case StructuredNodeKind::Goto:
  case StructuredNodeKind::While:
  case StructuredNodeKind::DoWhile:
  case StructuredNodeKind::InfiniteLoop:
  case StructuredNodeKind::Switch:
    return false;
  }
  return false;
}

NodeId foldCloneSubtree(StructuredTree &Tree, NodeId Id, unsigned Depth = 0) {
  if (Depth > 64 || Id == InvalidNodeId) {
    return InvalidNodeId;
  }
  StructuredNode Copy;
  {
    const StructuredNode *Node = Tree.getNode(Id);
    if (Node == nullptr) {
      return InvalidNodeId;
    }
    if (Node->Kind == StructuredNodeKind::Label) {
      StructuredNode Empty;
      Empty.Kind = StructuredNodeKind::Sequence;
      return Tree.addNode(std::move(Empty));
    }
    Copy = *Node;
  }
  // Snapshot every child edge before any recursive addNode can reallocate
  // Tree.nodes().  The Node pointer above is never dereferenced again.
  const std::vector<NodeId> OrigChildren = Copy.Children;
  const std::vector<StructuredSwitchCase> OrigCases = Copy.StructuredCases;
  const NodeId OrigThen = Copy.Then;
  const NodeId OrigElse = Copy.Else;
  const NodeId OrigBody = Copy.Body;
  const NodeId OrigDefault = Copy.Default;
  Copy.Children.clear();
  Copy.StructuredCases.clear();
  for (NodeId Child : OrigChildren) {
    NodeId NewChild = foldCloneSubtree(Tree, Child, Depth + 1);
    if (NewChild == InvalidNodeId) {
      return InvalidNodeId;
    }
    Copy.Children.push_back(NewChild);
  }
  auto CloneChild = [&](NodeId Child) -> NodeId {
    if (Child == InvalidNodeId) {
      return InvalidNodeId;
    }
    return foldCloneSubtree(Tree, Child, Depth + 1);
  };
  Copy.Then = CloneChild(OrigThen);
  if (OrigThen != InvalidNodeId && Copy.Then == InvalidNodeId) {
    return InvalidNodeId;
  }
  Copy.Else = CloneChild(OrigElse);
  if (OrigElse != InvalidNodeId && Copy.Else == InvalidNodeId) {
    return InvalidNodeId;
  }
  Copy.Body = CloneChild(OrigBody);
  if (OrigBody != InvalidNodeId && Copy.Body == InvalidNodeId) {
    return InvalidNodeId;
  }
  Copy.Default = CloneChild(OrigDefault);
  if (OrigDefault != InvalidNodeId && Copy.Default == InvalidNodeId) {
    return InvalidNodeId;
  }
  for (const StructuredSwitchCase &Case : OrigCases) {
    StructuredSwitchCase ClonedCase = Case;
    ClonedCase.Body = CloneChild(Case.Body);
    if (Case.Body != InvalidNodeId && ClonedCase.Body == InvalidNodeId) {
      return InvalidNodeId;
    }
    Copy.StructuredCases.push_back(ClonedCase);
  }
  return Tree.addNode(std::move(Copy));
}

bool foldEraseChild(StructuredTree &Tree, NodeId Parent, NodeId Child) {
  if (Parent == InvalidNodeId || Child == InvalidNodeId ||
      Parent >= Tree.nodes().size()) {
    return false;
  }
  std::vector<NodeId> &Children = Tree.nodes()[Parent].Children;
  auto It = std::find(Children.begin(), Children.end(), Child);
  if (It == Children.end()) {
    return false;
  }
  Children.erase(It);
  return true;
}

NodeId foldBuildSequence(StructuredTree &Tree, std::vector<NodeId> Children) {
  StructuredNode Sequence;
  Sequence.Kind = StructuredNodeKind::Sequence;
  Sequence.Children = std::move(Children);
  return Tree.addNode(std::move(Sequence));
}

void foldCollectParents(const StructuredTree &Tree, NodeId Id, NodeId Parent,
                        std::vector<NodeId> &Parents,
                        std::vector<char> &Visited) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr || Id >= Visited.size() || Visited[Id]) {
    return;
  }
  Visited[Id] = 1;
  if (Parents.size() <= Id) {
    Parents.resize(static_cast<std::size_t>(Id) + 1, InvalidNodeId);
  }
  Parents[Id] = Parent;
  for (NodeId Child : Node->Children) {
    foldCollectParents(Tree, Child, Id, Parents, Visited);
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    foldCollectParents(Tree, Case.Body, Id, Parents, Visited);
  }
  foldCollectParents(Tree, Node->Then, Id, Parents, Visited);
  foldCollectParents(Tree, Node->Else, Id, Parents, Visited);
  foldCollectParents(Tree, Node->Body, Id, Parents, Visited);
  foldCollectParents(Tree, Node->Default, Id, Parents, Visited);
}

void foldCollectPostOrder(const StructuredTree &Tree, NodeId Id,
                          std::vector<NodeId> &Order,
                          std::vector<char> &Visited, unsigned Depth = 0) {
  if (Depth > 256 || Id == InvalidNodeId) {
    return;
  }
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr || Id >= Visited.size() || Visited[Id]) {
    return;
  }
  Visited[Id] = 1;
  // Copy child ids before recursing in case callers append nodes later; this
  // collector itself does not mutate the tree.
  std::vector<NodeId> Children = Node->Children;
  for (NodeId Child : Children) {
    foldCollectPostOrder(Tree, Child, Order, Visited, Depth + 1);
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    foldCollectPostOrder(Tree, Case.Body, Order, Visited, Depth + 1);
  }
  foldCollectPostOrder(Tree, Node->Then, Order, Visited, Depth + 1);
  foldCollectPostOrder(Tree, Node->Else, Order, Visited, Depth + 1);
  foldCollectPostOrder(Tree, Node->Body, Order, Visited, Depth + 1);
  foldCollectPostOrder(Tree, Node->Default, Order, Visited, Depth + 1);
  Order.push_back(Id);
}

void foldCollectLabelBlocks(const StructuredTree &Tree, NodeId Id,
                            std::set<BlockId> &Out, unsigned Depth = 0) {
  if (Depth > 64 || Id == InvalidNodeId) {
    return;
  }
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return;
  }
  if (Node->Kind == StructuredNodeKind::Label &&
      Node->Block != InvalidBlockId) {
    Out.insert(Node->Block);
  }
  for (NodeId Child : Node->Children) {
    foldCollectLabelBlocks(Tree, Child, Out, Depth + 1);
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    foldCollectLabelBlocks(Tree, Case.Body, Out, Depth + 1);
  }
  foldCollectLabelBlocks(Tree, Node->Then, Out, Depth + 1);
  foldCollectLabelBlocks(Tree, Node->Else, Out, Depth + 1);
  foldCollectLabelBlocks(Tree, Node->Body, Out, Depth + 1);
  foldCollectLabelBlocks(Tree, Node->Default, Out, Depth + 1);
}

std::size_t foldCountGotoTarget(const StructuredTree &Tree, NodeId Id,
                                BlockId Want, unsigned Depth = 0) {
  if (Depth > 256 || Id == InvalidNodeId) {
    return 0;
  }
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return 0;
  }
  std::size_t Count = (Node->Kind == StructuredNodeKind::Goto &&
                       Node->Target == Want)
                          ? 1
                          : 0;
  for (NodeId Child : Node->Children) {
    Count += foldCountGotoTarget(Tree, Child, Want, Depth + 1);
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    Count += foldCountGotoTarget(Tree, Case.Body, Want, Depth + 1);
  }
  Count += foldCountGotoTarget(Tree, Node->Then, Want, Depth + 1);
  Count += foldCountGotoTarget(Tree, Node->Else, Want, Depth + 1);
  Count += foldCountGotoTarget(Tree, Node->Body, Want, Depth + 1);
  Count += foldCountGotoTarget(Tree, Node->Default, Want, Depth + 1);
  return Count;
}

// Forward skip: a Goto in one arm of If J whose target label renders later.
// The whole rendered tail between J and the label is moved into the opposite
// arm of J.  The Goto must be the last rendered node on its path so nothing
// after it in its own arm becomes newly reachable.  Crossing an enclosing If
// is only allowed when no nodes after that If are collected (its other arm
// could also fall into them), and loops/switches are never crossed.
void foldCollectGotoTargetsOutside(const StructuredTree &Tree, NodeId Id,
                                   const std::set<NodeId> &Excluded,
                                   std::set<BlockId> &Out, unsigned Depth = 0) {
  if (Depth > 256 || Id == InvalidNodeId || Excluded.count(Id) != 0) {
    return;
  }
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return;
  }
  if (Node->Kind == StructuredNodeKind::Goto &&
      Node->Target != InvalidBlockId) {
    Out.insert(Node->Target);
  }
  for (NodeId Child : Node->Children) {
    foldCollectGotoTargetsOutside(Tree, Child, Excluded, Out, Depth + 1);
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    foldCollectGotoTargetsOutside(Tree, Case.Body, Excluded, Out, Depth + 1);
  }
  foldCollectGotoTargetsOutside(Tree, Node->Then, Excluded, Out, Depth + 1);
  foldCollectGotoTargetsOutside(Tree, Node->Else, Excluded, Out, Depth + 1);
  foldCollectGotoTargetsOutside(Tree, Node->Body, Excluded, Out, Depth + 1);
  foldCollectGotoTargetsOutside(Tree, Node->Default, Excluded, Out, Depth + 1);
}

bool foldForwardGoto(const StructuredCFG &Cfg, StructuredTree &Tree,
                     NodeId RootId, NodeId GotoId,
                     const std::vector<NodeId> &Parents) {
  BlockId Target = InvalidBlockId;
  {
    const StructuredNode *GotoNode = Tree.getNode(GotoId);
    if (GotoNode == nullptr || GotoNode->Kind != StructuredNodeKind::Goto ||
        GotoNode->Target == InvalidBlockId) {
      return false;
    }
    Target = GotoNode->Target;
  }

  NodeId Current = GotoId;
  NodeId IfId = InvalidNodeId;
  NodeId ArmNode = InvalidNodeId;
  while (true) {
    NodeId ParentId =
        Parents.size() > Current ? Parents[Current] : InvalidNodeId;
    if (ParentId == InvalidNodeId) {
      return false;
    }
    const StructuredNode *Parent = Tree.getNode(ParentId);
    if (Parent == nullptr) {
      return false;
    }
    if (Parent->Kind == StructuredNodeKind::If) {
      if (!Parent->Children.empty()) {
        return false;
      }
      IfId = ParentId;
      ArmNode = Current;
      break;
    }
    if (Parent->Kind != StructuredNodeKind::Sequence) {
      return false;
    }
    auto It = std::find(Parent->Children.begin(), Parent->Children.end(),
                        Current);
    if (It == Parent->Children.end()) {
      return false;
    }
    for (++It; It != Parent->Children.end(); ++It) {
      if (!foldIsEmptySequence(Tree, *It)) {
        return false;
      }
    }
    Current = ParentId;
  }

  const StructuredNode *IfNode = Tree.getNode(IfId);
  if (IfNode == nullptr || IfNode->Children.empty() == false) {
    return false;
  }
  // Leave two-arm goto diamonds to the existing foldGotoDiamond cleanup.
  if (IfNode->Then != InvalidNodeId && IfNode->Else != InvalidNodeId) {
    const StructuredNode *ThenNode = Tree.getNode(IfNode->Then);
    const StructuredNode *ElseNode = Tree.getNode(IfNode->Else);
    if (ThenNode != nullptr && ElseNode != nullptr &&
        ThenNode->Kind == StructuredNodeKind::Goto &&
        ElseNode->Kind == StructuredNodeKind::Goto) {
      return false;
    }
  }
  const bool ArmIsThen = IfNode->Then == ArmNode;
  const bool ArmIsElse = IfNode->Else == ArmNode;
  if (!ArmIsThen && !ArmIsElse) {
    return false;
  }

  std::vector<NodeId> Tail;
  std::vector<std::pair<NodeId, NodeId>> Removals;
  Current = IfId;
  bool CrossedIf = false;
  bool Found = false;
  while (!Found) {
    NodeId ParentId =
        Parents.size() > Current ? Parents[Current] : InvalidNodeId;
    if (ParentId == InvalidNodeId) {
      return false;
    }
    const StructuredNode *Parent = Tree.getNode(ParentId);
    if (Parent == nullptr) {
      return false;
    }
    if (Parent->Kind == StructuredNodeKind::Sequence) {
      auto It = std::find(Parent->Children.begin(), Parent->Children.end(),
                          Current);
      if (It == Parent->Children.end()) {
        return false;
      }
      for (++It; It != Parent->Children.end(); ++It) {
        NodeId Sibling = *It;
        if (foldIsEmptySequence(Tree, Sibling)) {
          continue;
        }
        if (foldStartsWithLabel(Tree, Sibling, Target)) {
          Found = true;
          break;
        }
        if (foldSubtreeContainsLabel(Tree, Sibling, Target)) {
          return false;
        }
        if (CrossedIf) {
          return false;
        }
        Tail.push_back(Sibling);
        Removals.emplace_back(ParentId, Sibling);
      }
      if (Found) {
        break;
      }
      Current = ParentId;
      continue;
    }
    if (Parent->Kind == StructuredNodeKind::If && Parent->Children.empty()) {
      if (Parent->Then != Current && Parent->Else != Current) {
        return false;
      }
      CrossedIf = true;
      Current = ParentId;
      continue;
    }
    return false;
  }

  if (!Tail.empty()) {
    std::set<BlockId> WrappedBlocks;
    std::set<NodeId> WrappedVisited;
    for (NodeId TailNode : Tail) {
      collectSubtreeBlocks(Tree, TailNode, WrappedBlocks, WrappedVisited);
    }
    std::set<NodeId> Excluded(Tail.begin(), Tail.end());
    std::set<BlockId> ExternalTargets;
    foldCollectGotoTargetsOutside(Tree, RootId, Excluded, ExternalTargets);
    for (BlockId Block : WrappedBlocks) {
      if (ExternalTargets.count(Block) != 0) {
        return false;
      }
    }
    const StructuredNode *IfSnapshot = Tree.getNode(IfId);
    if (IfSnapshot == nullptr ||
        hasExternalEntryIntoWrappedSegment(Cfg, WrappedBlocks,
                                           IfSnapshot->Block, Target)) {
      return false;
    }
  }

  for (const auto &Removal : Removals) {
    foldEraseChild(Tree, Removal.first, Removal.second);
  }
  if (Tail.empty()) {
    // Remove a redundant fallthrough goto from its parent sequence directly so
    // no empty wrapper is left behind for the trailing-exit cleanup.
    const NodeId GotoParent =
        Parents.size() > GotoId ? Parents[GotoId] : InvalidNodeId;
    const StructuredNode *ParentNode = Tree.getNode(GotoParent);
    if (ParentNode != nullptr &&
        ParentNode->Kind == StructuredNodeKind::Sequence) {
      foldEraseChild(Tree, GotoParent, GotoId);
    }
  }
  NodeId TailSequence = InvalidNodeId;
  if (!Tail.empty()) {
    TailSequence = foldBuildSequence(Tree, Tail);
  }
  {
    StructuredNode Empty;
    Empty.Kind = StructuredNodeKind::Sequence;
    Tree.nodes()[GotoId] = std::move(Empty);
  }

  const bool ArmEmpty = foldIsEmptySequence(Tree, ArmNode);
  const NodeId OtherArm =
      ArmIsThen ? Tree.nodes()[IfId].Else : Tree.nodes()[IfId].Then;
  if (ArmEmpty) {
    NodeId Combined = InvalidNodeId;
    if (OtherArm == InvalidNodeId) {
      Combined = TailSequence;
    } else if (TailSequence == InvalidNodeId) {
      Combined = OtherArm;
    } else {
      Combined = foldBuildSequence(Tree, {OtherArm, TailSequence});
    }
    StructuredNode &IfMutable = Tree.nodes()[IfId];
    IfMutable.Then = Combined;
    IfMutable.Else = InvalidNodeId;
    if (ArmIsThen) {
      IfMutable.ConditionNegated = !IfMutable.ConditionNegated;
    }
  } else if (TailSequence != InvalidNodeId) {
    NodeId Combined = OtherArm == InvalidNodeId
                          ? TailSequence
                          : foldBuildSequence(Tree, {OtherArm, TailSequence});
    StructuredNode &IfMutable = Tree.nodes()[IfId];
    if (ArmIsThen) {
      IfMutable.Else = Combined;
    } else {
      IfMutable.Then = Combined;
    }
  }
  // If dropping the redundant goto left an armless/empty If, replace it with
  // an empty Sequence.  The C backend's clang::IfStmt::Create rejects a null
  // Then arm, so an empty If node must never survive cleanup.
  {
    StructuredNode &IfMutable = Tree.nodes()[IfId];
    if (IfMutable.Kind == StructuredNodeKind::If &&
        IfMutable.Children.empty() &&
        foldIsEmptySequence(Tree, IfMutable.Then) &&
        foldIsEmptySequence(Tree, IfMutable.Else)) {
      StructuredNode Empty;
      Empty.Kind = StructuredNodeKind::Sequence;
      Tree.nodes()[IfId] = std::move(Empty);
    }
  }
  return true;
}

void foldCollectNodeBlocks(const StructuredTree &Tree, NodeId Id,
                           std::set<BlockId> &Out, unsigned Depth = 0) {
  if (Depth > 64 || Id == InvalidNodeId) {
    return;
  }
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return;
  }
  if (Node->Block != InvalidBlockId) {
    Out.insert(Node->Block);
  }
  for (NodeId Child : Node->Children) {
    foldCollectNodeBlocks(Tree, Child, Out, Depth + 1);
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    foldCollectNodeBlocks(Tree, Case.Body, Out, Depth + 1);
  }
  foldCollectNodeBlocks(Tree, Node->Then, Out, Depth + 1);
  foldCollectNodeBlocks(Tree, Node->Else, Out, Depth + 1);
  foldCollectNodeBlocks(Tree, Node->Body, Out, Depth + 1);
  foldCollectNodeBlocks(Tree, Node->Default, Out, Depth + 1);
}

// A natural loop whose exit target block was laid out *before* the loop by the
// region fallback assembly emits `Goto Exit` after the loop even though Exit is
// a preceding sibling.  Move the exit block range to after the loop and drop
// the goto so the loop falls into its exit; this also fixes the rendered order
// (the fallthrough into the region now enters the loop header, matching the
// CFG, instead of entering the exit block first).
bool foldBackwardLoopExitGoto(const StructuredCFG &Cfg, StructuredTree &Tree,
                              NodeId RootId, NodeId GotoId,
                              const std::vector<NodeId> &Parents) {
  BlockId Target = InvalidBlockId;
  {
    const StructuredNode *GotoNode = Tree.getNode(GotoId);
    if (GotoNode == nullptr || GotoNode->Kind != StructuredNodeKind::Goto ||
        GotoNode->Target == InvalidBlockId) {
      return false;
    }
    Target = GotoNode->Target;
  }
  const NodeId P1 = Parents.size() > GotoId ? Parents[GotoId] : InvalidNodeId;
  if (P1 == InvalidNodeId) {
    return false;
  }
  {
    const StructuredNode *P1Node = Tree.getNode(P1);
    if (P1Node == nullptr || P1Node->Kind != StructuredNodeKind::Sequence) {
      return false;
    }
    NodeId LastNonEmpty = InvalidNodeId;
    for (NodeId Child : P1Node->Children) {
      if (!foldIsEmptySequence(Tree, Child)) {
        LastNonEmpty = Child;
      }
    }
    if (LastNonEmpty != GotoId) {
      return false;
    }
  }
  const NodeId SeqParent =
      Parents.size() > P1 ? Parents[P1] : InvalidNodeId;
  if (SeqParent == InvalidNodeId) {
    return false;
  }
  std::size_t P1Index = static_cast<std::size_t>(-1);
  {
    const StructuredNode *ParentNode = Tree.getNode(SeqParent);
    if (ParentNode == nullptr ||
        ParentNode->Kind != StructuredNodeKind::Sequence) {
      return false;
    }
    auto It = std::find(ParentNode->Children.begin(),
                        ParentNode->Children.end(), P1);
    if (It == ParentNode->Children.end()) {
      return false;
    }
    P1Index = static_cast<std::size_t>(
        std::distance(ParentNode->Children.begin(), It));
  }
  if (P1Index == 0) {
    return false;
  }
  // Find the range of siblings before P1 that starts with the exit label.
  std::size_t StartIndex = static_cast<std::size_t>(-1);
  {
    const StructuredNode *ParentNode = Tree.getNode(SeqParent);
    for (std::size_t I = P1Index; I-- > 0;) {
      NodeId Sibling = ParentNode->Children[I];
      if (foldIsEmptySequence(Tree, Sibling)) {
        continue;
      }
      if (foldStartsWithLabel(Tree, Sibling, Target)) {
        StartIndex = I;
        break;
      }
      if (foldSubtreeContainsLabel(Tree, Sibling, Target)) {
        return false;
      }
    }
  }
  if (StartIndex == static_cast<std::size_t>(-1)) {
    return false;
  }
  // The moved range must end in an unconditional transfer so that the
  // following siblings remain unreachable exactly as before.
  NodeId RangeLast = InvalidNodeId;
  {
    const StructuredNode *ParentNode = Tree.getNode(SeqParent);
    for (std::size_t I = StartIndex; I < P1Index; ++I) {
      if (!foldIsEmptySequence(Tree, ParentNode->Children[I])) {
        RangeLast = ParentNode->Children[I];
      }
    }
  }
  if (RangeLast == InvalidNodeId ||
      !endsWithUnconditionalRenderedTransfer(Tree, RangeLast)) {
    return false;
  }
  // If a non-empty sibling renders before the moved range, it must end in an
  // unconditional transfer; otherwise it could fall through into the old exit
  // range and would now fall into P1 instead.
  if (StartIndex > 0) {
    NodeId PrevNonEmpty = InvalidNodeId;
    const StructuredNode *ParentNode = Tree.getNode(SeqParent);
    for (std::size_t I = StartIndex; I-- > 0;) {
      NodeId Sibling = ParentNode->Children[I];
      if (foldIsEmptySequence(Tree, Sibling)) {
        continue;
      }
      PrevNonEmpty = Sibling;
      break;
    }
    if (PrevNonEmpty != InvalidNodeId &&
        !endsWithUnconditionalRenderedTransfer(Tree, PrevNonEmpty)) {
      return false;
    }
  }
  // Every block in the moved exit range (not only the range's first block)
  // must be reachable only from inside P1 or from within the range itself;
  // otherwise moving the range after P1 would change which path reaches an
  // interior block.
  std::set<BlockId> RangeBlocks;
  {
    const StructuredNode *ParentNode = Tree.getNode(SeqParent);
    for (std::size_t I = StartIndex; I < P1Index; ++I) {
      foldCollectNodeBlocks(Tree, ParentNode->Children[I], RangeBlocks);
    }
  }
  std::set<BlockId> P1Blocks;
  foldCollectNodeBlocks(Tree, P1, P1Blocks);
  for (BlockId Block : RangeBlocks) {
    const std::vector<BlockId> Predecessors = Cfg.predecessorsOf(Block);
    if (Predecessors.empty()) {
      return false;
    }
    for (BlockId Pred : Predecessors) {
      if (P1Blocks.count(Pred) == 0 && RangeBlocks.count(Pred) == 0) {
        return false;
      }
    }
  }
  if (foldCountGotoTarget(Tree, RootId, Target) != 1) {
    return false;
  }

  foldEraseChild(Tree, P1, GotoId);
  std::vector<NodeId> OldChildren = Tree.nodes()[SeqParent].Children;
  std::vector<NodeId> NewChildren;
  NewChildren.reserve(OldChildren.size());
  for (std::size_t I = 0; I < StartIndex; ++I) {
    NewChildren.push_back(OldChildren[I]);
  }
  NewChildren.push_back(P1);
  for (std::size_t I = StartIndex; I < P1Index; ++I) {
    NewChildren.push_back(OldChildren[I]);
  }
  for (std::size_t I = P1Index + 1; I < OldChildren.size(); ++I) {
    NewChildren.push_back(OldChildren[I]);
  }
  Tree.nodes()[SeqParent].Children = std::move(NewChildren);
  return true;
}

// Shared-arm cascade: If I's arm T starts with Label Target and the goto in
// the opposite arm jumps back to that target, duplicate T into the goto arm
// (labels stripped) and move the rest of that arm after an inner If J into
// J's opposite arm.
bool foldCascadeGoto(const StructuredCFG &Cfg, StructuredTree &Tree,
                     NodeId GotoId, const std::vector<NodeId> &Parents) {
  BlockId Target = InvalidBlockId;
  {
    const StructuredNode *GotoNode = Tree.getNode(GotoId);
    if (GotoNode == nullptr || GotoNode->Kind != StructuredNodeKind::Goto ||
        GotoNode->Target == InvalidBlockId) {
      return false;
    }
    Target = GotoNode->Target;
  }

  // Find the innermost If J containing the goto, with only Sequences between.
  NodeId Current = GotoId;
  NodeId IfJId = InvalidNodeId;
  NodeId ArmNodeJ = InvalidNodeId;
  while (true) {
    NodeId ParentId =
        Parents.size() > Current ? Parents[Current] : InvalidNodeId;
    if (ParentId == InvalidNodeId) {
      return false;
    }
    const StructuredNode *Parent = Tree.getNode(ParentId);
    if (Parent == nullptr) {
      return false;
    }
    if (Parent->Kind == StructuredNodeKind::If) {
      if (!Parent->Children.empty()) {
        return false;
      }
      IfJId = ParentId;
      ArmNodeJ = Current;
      break;
    }
    if (Parent->Kind != StructuredNodeKind::Sequence) {
      return false;
    }
    auto It = std::find(Parent->Children.begin(), Parent->Children.end(),
                        Current);
    if (It == Parent->Children.end()) {
      return false;
    }
    for (++It; It != Parent->Children.end(); ++It) {
      if (!foldIsEmptySequence(Tree, *It)) {
        return false;
      }
    }
    Current = ParentId;
  }

  bool ArmIsThenAtJ = false;
  NodeId JOtherArm = InvalidNodeId;
  {
    const StructuredNode *IfJ = Tree.getNode(IfJId);
    if (IfJ == nullptr) {
      return false;
    }
    if (IfJ->Then == ArmNodeJ) {
      ArmIsThenAtJ = true;
      JOtherArm = IfJ->Else;
    } else if (IfJ->Else == ArmNodeJ) {
      ArmIsThenAtJ = false;
      JOtherArm = IfJ->Then;
    } else {
      return false;
    }
  }

  // Find ancestor If I whose opposite arm starts with Label Target, collecting
  // siblings after J on the way (these form the suffix to move into J's other
  // arm).  J itself may be I (goto targets the sibling arm of the same If).
  NodeId TargetArm = InvalidNodeId;
  std::vector<NodeId> SuffixAbove;
  std::vector<std::pair<NodeId, NodeId>> Removals;
  bool CrossedIf = false;
  if (JOtherArm != InvalidNodeId &&
      foldStartsWithLabel(Tree, JOtherArm, Target)) {
    TargetArm = JOtherArm;
  } else {
    NodeId ArmCurrent = IfJId;
    while (true) {
      NodeId ParentId =
          Parents.size() > ArmCurrent ? Parents[ArmCurrent] : InvalidNodeId;
      if (ParentId == InvalidNodeId) {
        return false;
      }
      const StructuredNode *Parent = Tree.getNode(ParentId);
      if (Parent == nullptr) {
        return false;
      }
      if (Parent->Kind == StructuredNodeKind::Sequence) {
        auto It = std::find(Parent->Children.begin(), Parent->Children.end(),
                            ArmCurrent);
        if (It == Parent->Children.end()) {
          return false;
        }
        for (++It; It != Parent->Children.end(); ++It) {
          if (foldIsEmptySequence(Tree, *It)) {
            continue;
          }
          if (CrossedIf) {
            return false;
          }
          SuffixAbove.push_back(*It);
          Removals.emplace_back(ParentId, *It);
        }
        ArmCurrent = ParentId;
        continue;
      }
      if (Parent->Kind == StructuredNodeKind::If && Parent->Children.empty()) {
        if (Parent->Then != ArmCurrent && Parent->Else != ArmCurrent) {
          return false;
        }
        NodeId Other = Parent->Then == ArmCurrent ? Parent->Else
                                                  : Parent->Then;
        if (Other != InvalidNodeId &&
            foldStartsWithLabel(Tree, Other, Target)) {
          TargetArm = Other;
          break;
        }
        // An intermediate If above J does not block the search as long as no
        // suffix nodes are collected after it; its other arm would otherwise
        // fall into those nodes too.
        CrossedIf = true;
        ArmCurrent = ParentId;
        continue;
      }
      return false;
    }
  }

  // Validate the arm that will be duplicated.
  if (foldSubtreeHasTodo(Cfg, Tree, TargetArm)) {
    return false;
  }
  FoldCloneStats Stats;
  if (!foldAnalyzeCloneCandidate(Cfg, Tree, TargetArm, Stats) ||
      Stats.Blocks == 0 || Stats.Blocks > 12 || Stats.Nodes > 160 ||
      Stats.Statements > 160) {
    return false;
  }
  // The cloned target arm and the goto arm execute on mutually exclusive paths,
  // so side-effecting payloads (storage writes, calls, events) are not
  // executed twice on any single run.  Still, keep side-effecting clones on a
  // materially tighter budget than the general 12/160/160 clone cap to bound
  // code growth and limit the blast radius of shared-arm duplication.  On
  // pattern-103 the legitimate side-effecting cascade arms reach up to 10
  // blocks / 37 statements / 39 nodes, so anything beyond the caps below is
  // rejected instead of being duplicated.
  if (Stats.HasSideEffect &&
      (Stats.Blocks > 10 || Stats.Statements > 40 || Stats.Nodes > 48)) {
    return false;
  }

  NodeId CloneRoot = foldCloneSubtree(Tree, TargetArm);
  if (CloneRoot == InvalidNodeId) {
    return false;
  }
  for (const auto &Removal : Removals) {
    foldEraseChild(Tree, Removal.first, Removal.second);
  }
  {
    StructuredNode Cloned = Tree.nodes()[CloneRoot];
    Tree.nodes()[GotoId] = std::move(Cloned);
    StructuredNode Empty;
    Empty.Kind = StructuredNodeKind::Sequence;
    Tree.nodes()[CloneRoot] = std::move(Empty);
  }
  if (!SuffixAbove.empty()) {
    NodeId SuffixSequence = foldBuildSequence(Tree, SuffixAbove);
    const NodeId JOther =
        ArmIsThenAtJ ? Tree.nodes()[IfJId].Else : Tree.nodes()[IfJId].Then;
    NodeId Combined = JOther == InvalidNodeId
                          ? SuffixSequence
                          : foldBuildSequence(Tree, {JOther, SuffixSequence});
    StructuredNode &IfJ = Tree.nodes()[IfJId];
    if (ArmIsThenAtJ) {
      IfJ.Else = Combined;
    } else {
      IfJ.Then = Combined;
    }
  }
  return true;
}

bool foldCollectLoopGotos(const StructuredTree &Tree, NodeId Id,
                          BlockId Want, std::vector<NodeId> &Out,
                          unsigned Depth = 0) {
  if (Depth > 64) {
    return false;
  }
  if (Id == InvalidNodeId) {
    return true;
  }
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if (Node->Kind == StructuredNodeKind::Goto) {
    if (Node->Target == Want) {
      Out.push_back(Id);
    }
    return true;
  }
  if (Node->Kind == StructuredNodeKind::While ||
      Node->Kind == StructuredNodeKind::DoWhile ||
      Node->Kind == StructuredNodeKind::InfiniteLoop ||
      Node->Kind == StructuredNodeKind::Switch) {
    // A goto inside a nested loop/switch cannot be turned into a break of
    // the outer loop.
    return false;
  }
  for (NodeId Child : Node->Children) {
    if (!foldCollectLoopGotos(Tree, Child, Want, Out, Depth + 1)) {
      return false;
    }
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    if (!foldCollectLoopGotos(Tree, Case.Body, Want, Out, Depth + 1)) {
      return false;
    }
  }
  if (!foldCollectLoopGotos(Tree, Node->Then, Want, Out, Depth + 1) ||
      !foldCollectLoopGotos(Tree, Node->Else, Want, Out, Depth + 1) ||
      !foldCollectLoopGotos(Tree, Node->Body, Want, Out, Depth + 1) ||
      !foldCollectLoopGotos(Tree, Node->Default, Want, Out, Depth + 1)) {
    return false;
  }
  return true;
}

bool foldHandlerHasUnsafeTransfer(const StructuredTree &Tree, NodeId Id,
                                  unsigned InnerScopeDepth = 0,
                                  unsigned Depth = 0) {
  if (Depth > 64 || Id == InvalidNodeId) {
    return false;
  }
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  switch (Node->Kind) {
  case StructuredNodeKind::Goto:
    return true;
  case StructuredNodeKind::Break:
  case StructuredNodeKind::Continue:
    return InnerScopeDepth == 0;
  case StructuredNodeKind::While:
  case StructuredNodeKind::DoWhile:
  case StructuredNodeKind::InfiniteLoop: {
    for (NodeId Child : Node->Children) {
      if (foldHandlerHasUnsafeTransfer(Tree, Child, InnerScopeDepth + 1,
                                       Depth + 1)) {
        return true;
      }
    }
    for (const StructuredSwitchCase &Case : Node->StructuredCases) {
      if (foldHandlerHasUnsafeTransfer(Tree, Case.Body, InnerScopeDepth + 1,
                                       Depth + 1)) {
        return true;
      }
    }
    return foldHandlerHasUnsafeTransfer(Tree, Node->Then,
                                        InnerScopeDepth + 1, Depth + 1) ||
           foldHandlerHasUnsafeTransfer(Tree, Node->Else,
                                        InnerScopeDepth + 1, Depth + 1) ||
           foldHandlerHasUnsafeTransfer(Tree, Node->Body,
                                        InnerScopeDepth + 1, Depth + 1) ||
           foldHandlerHasUnsafeTransfer(Tree, Node->Default,
                                        InnerScopeDepth + 1, Depth + 1);
  }
  case StructuredNodeKind::Switch:
  default:
    break;
  }
  for (NodeId Child : Node->Children) {
    if (foldHandlerHasUnsafeTransfer(Tree, Child, InnerScopeDepth,
                                     Depth + 1)) {
      return true;
    }
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    if (foldHandlerHasUnsafeTransfer(Tree, Case.Body, InnerScopeDepth,
                                     Depth + 1)) {
      return true;
    }
  }
  return foldHandlerHasUnsafeTransfer(Tree, Node->Then, InnerScopeDepth,
                                      Depth + 1) ||
         foldHandlerHasUnsafeTransfer(Tree, Node->Else, InnerScopeDepth,
                                      Depth + 1) ||
         foldHandlerHasUnsafeTransfer(Tree, Node->Body, InnerScopeDepth,
                                      Depth + 1) ||
         foldHandlerHasUnsafeTransfer(Tree, Node->Default, InnerScopeDepth,
                                      Depth + 1);
}

// Two-exit search loop:
//   while (c) { ... if (f) goto FOUND; ... }
//   goto AFTER;        // natural loop exit skips the found handler
//   FOUND: H;
//   AFTER: ...
// becomes
//   while (c) { ... if (f) { H; break; } ... }
//   AFTER: ...
// Both paths leave the loop to AFTER.
bool foldTwoExitSearchLoop(const StructuredCFG &Cfg, StructuredTree &Tree,
                           NodeId RootId, NodeId LoopId,
                           const std::vector<NodeId> &Parents) {
  (void)Cfg;
  BlockId ExhaustTarget = InvalidBlockId;
  NodeId PostGotoId = InvalidNodeId;
  {
    const StructuredNode *Loop = Tree.getNode(LoopId);
    if (Loop == nullptr ||
        (Loop->Kind != StructuredNodeKind::While &&
         Loop->Kind != StructuredNodeKind::InfiniteLoop) ||
        Loop->Body == InvalidNodeId) {
      return false;
    }
    NodeId ParentId =
        Parents.size() > LoopId ? Parents[LoopId] : InvalidNodeId;
    if (ParentId == InvalidNodeId) {
      return false;
    }
    const StructuredNode *Parent = Tree.getNode(ParentId);
    if (Parent == nullptr || Parent->Kind != StructuredNodeKind::Sequence) {
      return false;
    }
    auto It = std::find(Parent->Children.begin(), Parent->Children.end(),
                        LoopId);
    if (It == Parent->Children.end()) {
      return false;
    }
    ++It;
    while (It != Parent->Children.end() &&
           foldIsEmptySequence(Tree, *It)) {
      ++It;
    }
    if (It == Parent->Children.end()) {
      return false;
    }
    PostGotoId = *It;
    const StructuredNode *PostGoto = Tree.getNode(PostGotoId);
    if (PostGoto == nullptr ||
        PostGoto->Kind != StructuredNodeKind::Goto ||
        PostGoto->Target == InvalidBlockId) {
      return false;
    }
    ExhaustTarget = PostGoto->Target;
  }

  // Collect the found handler between the post-loop goto and the label it
  // targets.  Only Sequences may be crossed here.
  std::vector<NodeId> Handler;
  std::vector<std::pair<NodeId, NodeId>> Removals;
  NodeId Current = PostGotoId;
  bool Found = false;
  while (!Found) {
    NodeId ParentId =
        Parents.size() > Current ? Parents[Current] : InvalidNodeId;
    if (ParentId == InvalidNodeId) {
      return false;
    }
    const StructuredNode *Parent = Tree.getNode(ParentId);
    if (Parent == nullptr || Parent->Kind != StructuredNodeKind::Sequence) {
      return false;
    }
    auto It = std::find(Parent->Children.begin(), Parent->Children.end(),
                        Current);
    if (It == Parent->Children.end()) {
      return false;
    }
    for (++It; It != Parent->Children.end(); ++It) {
      NodeId Sibling = *It;
      if (foldIsEmptySequence(Tree, Sibling)) {
        continue;
      }
      if (foldStartsWithLabel(Tree, Sibling, ExhaustTarget)) {
        Found = true;
        break;
      }
      if (foldSubtreeContainsLabel(Tree, Sibling, ExhaustTarget)) {
        return false;
      }
      Handler.push_back(Sibling);
      Removals.emplace_back(ParentId, Sibling);
    }
    if (Found) {
      break;
    }
    Current = ParentId;
  }
  if (Handler.empty()) {
    return false;
  }
  BlockId FoundTarget = InvalidBlockId;
  if (!foldLeftmostLabel(Tree, Handler.front(), FoundTarget)) {
    return false;
  }

  const NodeId LoopBody =
      Tree.getNode(LoopId) == nullptr ? InvalidNodeId : Tree.getNode(LoopId)->Body;
  std::vector<NodeId> FoundGotos;
  if (!foldCollectLoopGotos(Tree, LoopBody, FoundTarget, FoundGotos) ||
      FoundGotos.size() != 1) {
    return false;
  }
  const NodeId GotoId = FoundGotos.front();
  for (NodeId HandlerNode : Handler) {
    if (foldHandlerHasUnsafeTransfer(Tree, HandlerNode)) {
      return false;
    }
  }
  std::set<BlockId> HandlerLabels;
  for (NodeId HandlerNode : Handler) {
    foldCollectLabelBlocks(Tree, HandlerNode, HandlerLabels);
  }
  for (BlockId Label : HandlerLabels) {
    const std::size_t Expected = Label == FoundTarget ? 1 : 0;
    if (foldCountGotoTarget(Tree, RootId, Label) != Expected) {
      return false;
    }
  }

  // Transform: drop the post-loop goto, move the handler into the loop's
  // found arm before a break.
  NodeId LoopParentId =
      Parents.size() > LoopId ? Parents[LoopId] : InvalidNodeId;
  foldEraseChild(Tree, LoopParentId, PostGotoId);
  for (const auto &Removal : Removals) {
    foldEraseChild(Tree, Removal.first, Removal.second);
  }
  StructuredNode BreakNode;
  BreakNode.Kind = StructuredNodeKind::Break;
  NodeId BreakId = Tree.addNode(std::move(BreakNode));
  std::vector<NodeId> Children = Handler;
  Children.push_back(BreakId);
  StructuredNode HandlerSequence;
  HandlerSequence.Kind = StructuredNodeKind::Sequence;
  HandlerSequence.Children = std::move(Children);
  Tree.nodes()[GotoId] = std::move(HandlerSequence);
  return true;
}

bool foldShortCircuitAndLoopGotos(const StructuredCFG &Cfg,
                                  StructuredTree &Tree, NodeId RootId) {
  if (RootId == InvalidNodeId || Tree.getNode(RootId) == nullptr) {
    return false;
  }
  bool AnyChanged = false;
  constexpr unsigned MaxRounds = 1024;
  for (unsigned Round = 0; Round < MaxRounds; ++Round) {
    std::vector<NodeId> Parents;
    std::vector<char> ParentVisited(Tree.nodes().size(), 0);
    foldCollectParents(Tree, RootId, InvalidNodeId, Parents, ParentVisited);
    std::vector<NodeId> Order;
    std::vector<char> OrderVisited(Tree.nodes().size(), 0);
    foldCollectPostOrder(Tree, RootId, Order, OrderVisited);
    bool Changed = false;
    for (NodeId Id : Order) {
      const StructuredNode *Node = Tree.getNode(Id);
      if (Node == nullptr) {
        continue;
      }
      if (Node->Kind == StructuredNodeKind::Goto) {
        const BlockId Target = Node->Target;
        // Forward skip first: it never duplicates code.
        bool Folded = foldForwardGoto(Cfg, Tree, RootId, Id, Parents);
        if (Folded && structDebugEnabled()) {
          llvm::errs() << "[struct-fold] forward goto=" << Id
                       << " target=" << Target << "\n";
        }
        if (!Folded) {
          Folded = foldBackwardLoopExitGoto(Cfg, Tree, RootId, Id, Parents);
          if (Folded && structDebugEnabled()) {
            llvm::errs() << "[struct-fold] loop-exit goto=" << Id
                         << " target=" << Target << "\n";
          }
        }
        if (!Folded) {
          Folded = foldCascadeGoto(Cfg, Tree, Id, Parents);
          if (Folded && structDebugEnabled()) {
            llvm::errs() << "[struct-fold] cascade goto=" << Id
                         << " target=" << Target << "\n";
          }
        }
        if (Folded) {
          Changed = true;
          break;
        }
      } else if (Node->Kind == StructuredNodeKind::While ||
                 Node->Kind == StructuredNodeKind::InfiniteLoop) {
        if (foldTwoExitSearchLoop(Cfg, Tree, RootId, Id, Parents)) {
          Changed = true;
          break;
        }
      }
    }
    if (!Changed) {
      break;
    }
    AnyChanged = true;
  }
  return AnyChanged;
}

NodeId finishRootGotoFolds(const StructuredCFG &Cfg, StructuredTree &Tree,
                           NodeId RootId) {
  if (foldShortCircuitAndLoopGotos(Cfg, Tree, RootId) &&
      structDebugEnabled()) {
    llvm::errs() << "[struct-fold] final goto folds applied root=" << RootId
                 << "\n";
  }
  return RootId;
}

void cleanupStructuredGotosImpl(const StructuredCFG &Cfg, StructuredTree &Tree,
                                NodeId RootId, NodeId Id,
                                const std::set<BlockId> &GlobalTargetedLabels) {
  if (Id == InvalidNodeId || Id >= Tree.nodes().size()) {
    return;
  }
  StructuredNode NodeCopy = Tree.nodes()[Id];
  for (NodeId Child : NodeCopy.Children) {
    cleanupStructuredGotosImpl(Cfg, Tree, RootId, Child,
                               GlobalTargetedLabels);
  }
  for (const StructuredSwitchCase &Case : NodeCopy.StructuredCases) {
    cleanupStructuredGotosImpl(Cfg, Tree, RootId, Case.Body,
                               GlobalTargetedLabels);
  }
  cleanupStructuredGotosImpl(Cfg, Tree, RootId, NodeCopy.Then,
                             GlobalTargetedLabels);
  cleanupStructuredGotosImpl(Cfg, Tree, RootId, NodeCopy.Else,
                             GlobalTargetedLabels);
  cleanupStructuredGotosImpl(Cfg, Tree, RootId, NodeCopy.Body,
                             GlobalTargetedLabels);
  cleanupStructuredGotosImpl(Cfg, Tree, RootId, NodeCopy.Default,
                             GlobalTargetedLabels);
  rewriteInfiniteLoopEntryGotos(NodeCopy, Tree);
  dropGotoIntoFollowingNode(NodeCopy, Tree);
  dropUnreachableAfterRenderedTransfer(NodeCopy, Tree, GlobalTargetedLabels);
  Tree.nodes()[Id] = std::move(NodeCopy);
  while (foldGuardedTerminalIntoSequence(Cfg, Tree, RootId, Id) ||
         foldGuardedForwardSkipIntoSequence(Cfg, Tree, RootId, Id) ||
         foldTerminalExitGotosIntoSubtree(Cfg, Tree, RootId, Id) ||
         foldGotoDiamond(Cfg, Tree, RootId, Id)) {
    StructuredNode Updated = Tree.nodes()[Id];
    dropGotoIntoFollowingNode(Updated, Tree);
    dropUnreachableAfterRenderedTransfer(Updated, Tree,
                                         GlobalTargetedLabels);
    Tree.nodes()[Id] = std::move(Updated);
  }
}

void cleanupStructuredGotos(const StructuredCFG &Cfg, StructuredTree &Tree,
                            NodeId Id) {
  if (Id == InvalidNodeId || Id >= Tree.nodes().size()) {
    return;
  }
  // Collect goto targets once over the whole tree, so a Label nested
  // after a rendered transfer inside some Sequence is not dropped
  // merely because its only goto sits in a different subtree.
  // Regions are structured bottom-up: when a child region is cleaned
  // up, a parent region may not have emitted its goto to a label
  // inside this subtree yet, and Tree.root() is unset until the very
  // end. The CFG is complete from the start, so also treat every
  // Branch/Switch successor as targeted: a rendered goto to such a
  // block may still appear later, and dropping its label here would
  // produce an undeclared `structured_block_*` in the printed C.
  // (Retaining a label whose goto later gets structured away only
  // leaves unreachable -- but syntactically valid -- labelled code.)
  std::set<BlockId> GlobalTargetedLabels;
  collectReachableTargets(Cfg, Tree, Id, GlobalTargetedLabels);
  for (const CFGBlock &Block : Cfg.blocks()) {
    if (Block.Terminator == TerminatorKind::Branch ||
        Block.Terminator == TerminatorKind::Switch) {
      for (BlockId Succ : Block.Successors) {
        if (Succ != InvalidBlockId) {
          GlobalTargetedLabels.insert(Succ);
        }
      }
    }
  }
  const bool FoldChanged = foldShortCircuitAndLoopGotos(Cfg, Tree, Id);
  if (FoldChanged && structDebugEnabled()) {
    llvm::errs() << "[struct-fold] goto folds applied root=" << Id << "\n";
  }
  cleanupStructuredGotosImpl(Cfg, Tree, Id, Id, GlobalTargetedLabels);
  NodeId NormalizedRoot =
      normalizeLoopBreakTargets(Cfg, Tree, Id, InvalidBlockId);
  if (NormalizedRoot != Id && NormalizedRoot != InvalidNodeId) {
    Tree.nodes()[Id] = Tree.nodes()[NormalizedRoot];
  }
}

// Merge "do-while latch / nested infinite loop / switch" into one infinite
// loop by expanding switch arms through label tails; unsupported shapes roll back.
void flattenSequenceLeaves(const StructuredTree &Tree, NodeId Id,
                           std::vector<NodeId> &Leaves) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) return;
  if (Node->Kind != StructuredNodeKind::Sequence) { Leaves.push_back(Id); return; }
  for (NodeId Child : Node->Children)
    flattenSequenceLeaves(Tree, Child, Leaves);
}

bool isTerminalLatchArm(const StructuredTree &Tree, NodeId Id) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) return false;
  if (Node->Kind == StructuredNodeKind::Sequence) {
    for (NodeId Child : Node->Children)
      if (!isTerminalLatchArm(Tree, Child)) return false;
    return true;
  }
  return Node->Kind == StructuredNodeKind::Label ||
         Node->Kind == StructuredNodeKind::BasicBlock ||
         Node->Kind == StructuredNodeKind::Return ||
         Node->Kind == StructuredNodeKind::Unreachable;
}

void collectControlTransferTargetsExcluding(
    const StructuredTree &Tree, NodeId Id, NodeId ExcludedId,
    std::vector<std::uint8_t> &Visited, std::set<BlockId> &Targets) {
  if (Id == InvalidNodeId || Id == ExcludedId) return;
  if (Id >= Visited.size() || Visited[Id]) return;
  Visited[Id] = 1;
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) return;
  if ((Node->Kind == StructuredNodeKind::Goto ||
       Node->Kind == StructuredNodeKind::Break ||
       Node->Kind == StructuredNodeKind::Continue) &&
      Node->Target != InvalidBlockId) {
    Targets.insert(Node->Target);
  }
  for (NodeId Child : Node->Children) {
    collectControlTransferTargetsExcluding(Tree, Child, ExcludedId, Visited,
                                           Targets);
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    collectControlTransferTargetsExcluding(Tree, Case.Body, ExcludedId,
                                           Visited, Targets);
  }
  collectControlTransferTargetsExcluding(Tree, Node->Then, ExcludedId, Visited,
                                         Targets);
  collectControlTransferTargetsExcluding(Tree, Node->Else, ExcludedId, Visited,
                                         Targets);
  collectControlTransferTargetsExcluding(Tree, Node->Body, ExcludedId, Visited,
                                         Targets);
  collectControlTransferTargetsExcluding(Tree, Node->Default, ExcludedId,
                                         Visited, Targets);
}

std::set<BlockId>
collectExternalControlTransferTargets(const StructuredTree &Tree,
                                      NodeId RootId, NodeId ExcludedId) {
  std::vector<std::uint8_t> Visited(Tree.nodes().size(), 0);
  std::set<BlockId> Targets;
  collectControlTransferTargetsExcluding(Tree, RootId, ExcludedId, Visited,
                                         Targets);
  return Targets;
}

bool tryMergeLoopSwitchLatch(const StructuredCFG &Cfg, StructuredTree &Tree,
                             NodeId LoopId, NodeId &Replacement,
                             const std::set<BlockId> &ExternalTargets,
                             bool AllowOuterPrefixHoist) {
  const StructuredNode *LoopPtr = Tree.getNode(LoopId);
  if (LoopPtr == nullptr || LoopPtr->Kind != StructuredNodeKind::DoWhile ||
      LoopPtr->Body == InvalidNodeId ||
      !structuredNodeHasCondition(*LoopPtr) ||
      !isTerminalBlock(Cfg, LoopPtr->BreakTarget)) return false;
  StructuredNode Outer = *LoopPtr;
  std::vector<NodeId> OuterLeaves;
  flattenSequenceLeaves(Tree, Outer.Body, OuterLeaves);
  std::size_t InnerIndex = OuterLeaves.size();
  bool HasOuterPrefixStatements = false;
  std::set<BlockId> OuterPrefixLabels;
  for (std::size_t I = 0; I < OuterLeaves.size(); ++I) {
    const StructuredNode *Leaf = Tree.getNode(OuterLeaves[I]);
    if (Leaf == nullptr) return false;
    if (Leaf->Kind == StructuredNodeKind::InfiniteLoop) {
      if (InnerIndex != OuterLeaves.size()) return false;
      InnerIndex = I;
    } else if (I < InnerIndex) {
      if (Leaf->Kind == StructuredNodeKind::Label) {
        if (Leaf->Block != InvalidBlockId) OuterPrefixLabels.insert(Leaf->Block);
      } else if (Leaf->Kind == StructuredNodeKind::BasicBlock) {
        if (!Leaf->Children.empty()) return false;
        if (!Leaf->Statements.empty()) HasOuterPrefixStatements = true;
      } else {
        return false;
      }
    } else if (Leaf->Kind != StructuredNodeKind::Label &&
               Leaf->Kind != StructuredNodeKind::BasicBlock &&
               Leaf->Kind != StructuredNodeKind::Goto) return false;
  }
  // Moving executable outer-prefix blocks into the merged infinite loop would
  // re-run them on every inner continue.  Direct region callers reject that
  // shape; the overlay pipeline can hoist the prefix outside the loop and
  // replay it only on outer-loop re-entry.
  if (HasOuterPrefixStatements && !AllowOuterPrefixHoist) return false;
  if (InnerIndex >= OuterLeaves.size()) return false;
  StructuredNode Inner = *Tree.getNode(OuterLeaves[InnerIndex]);
  if (Inner.Body == InvalidNodeId) return false;
  std::vector<NodeId> InnerLeaves;
  flattenSequenceLeaves(Tree, Inner.Body, InnerLeaves);
  std::size_t SwitchIndex = InnerLeaves.size();
  for (std::size_t I = 0; I < InnerLeaves.size(); ++I) {
    const StructuredNode *Leaf = Tree.getNode(InnerLeaves[I]);
    if (Leaf == nullptr) return false;
    if (Leaf->Kind == StructuredNodeKind::Switch) {
      if (SwitchIndex != InnerLeaves.size()) return false;
      SwitchIndex = I;
    } else if (I < SwitchIndex &&
               Leaf->Kind != StructuredNodeKind::Label &&
               Leaf->Kind != StructuredNodeKind::BasicBlock) return false;
  }
  if (SwitchIndex + 5 != InnerLeaves.size()) return false;
  const StructuredNode *TailLabelPtr =
      Tree.getNode(InnerLeaves[SwitchIndex + 1]);
  const StructuredNode *TailBodyPtr =
      Tree.getNode(InnerLeaves[SwitchIndex + 2]);
  const StructuredNode *TailIfPtr = Tree.getNode(InnerLeaves[SwitchIndex + 3]);
  const StructuredNode *TailContinuePtr =
      Tree.getNode(InnerLeaves[SwitchIndex + 4]);
  const StructuredNode *TailExitPtr =
      TailIfPtr == nullptr ? nullptr : Tree.getNode(TailIfPtr->Then);
  if (!TailLabelPtr || TailLabelPtr->Kind != StructuredNodeKind::Label ||
      !TailBodyPtr || TailBodyPtr->Kind != StructuredNodeKind::BasicBlock ||
      !TailIfPtr || TailIfPtr->Kind != StructuredNodeKind::If ||
      TailIfPtr->Else != InvalidNodeId || !TailExitPtr ||
      TailExitPtr->Kind != StructuredNodeKind::Goto ||
      !isTerminalBlock(Cfg, TailExitPtr->Target) || !TailContinuePtr ||
      TailContinuePtr->Kind != StructuredNodeKind::Continue ||
      TailContinuePtr->Target != Inner.Block) return false;
  StructuredNode TailLabel = *TailLabelPtr;
  StructuredNode TailBody = *TailBodyPtr;
  StructuredNode TailIf = *TailIfPtr;
  StructuredNode TailContinue = *TailContinuePtr;
  StructuredNode TailExit = *TailExitPtr;
  const StructuredNode *SwitchPtr = Tree.getNode(InnerLeaves[SwitchIndex]);
  if (SwitchPtr == nullptr || SwitchPtr->Kind != StructuredNodeKind::Switch ||
      SwitchPtr->Default == InvalidNodeId) return false;
  StructuredNode Switch = *SwitchPtr;
  std::map<BlockId, std::size_t> OuterLabels;
  for (std::size_t I = InnerIndex + 1; I < OuterLeaves.size(); ++I) {
    const StructuredNode *Leaf = Tree.getNode(OuterLeaves[I]);
    if (Leaf == nullptr) return false;
    if (Leaf->Kind == StructuredNodeKind::Label && Leaf->Block != InvalidBlockId)
      OuterLabels.emplace(Leaf->Block, I);
  }
  if (OuterLabels.empty()) return false;
  std::set<BlockId> DeletedTargets;
  if (TailLabel.Block != InvalidBlockId) {
    DeletedTargets.insert(TailLabel.Block);
  }
  for (const auto &Entry : OuterLabels) {
    DeletedTargets.insert(Entry.first);
  }
  for (BlockId Target : DeletedTargets) {
    if (ExternalTargets.count(Target) != 0) return false;
  }
  // The outer tail and switch arms are expanded/consumed below; only the
  // preserved prefix subtrees can keep a control transfer into a deleted
  // label alive inside this loop.
  std::set<BlockId> PreservedTargets;
  for (std::size_t I = 0; I < InnerIndex; ++I)
    collectGotoTargets(Tree, OuterLeaves[I], PreservedTargets);
  for (std::size_t I = 0; I < SwitchIndex; ++I)
    collectGotoTargets(Tree, InnerLeaves[I], PreservedTargets);
  for (BlockId Target : DeletedTargets) {
    if (PreservedTargets.count(Target) != 0) return false;
  }
  bool HoistOuterPrefix = HasOuterPrefixStatements;
  if (HoistOuterPrefix) {
    for (BlockId Target : OuterPrefixLabels) {
      if (ExternalTargets.count(Target) != 0 ||
          countControlTransferTargetRefs(Tree, LoopId, Target) != 0) {
        return false;
      }
    }
  }
  auto Terminal = [&](BlockId Target) {
    return buildTerminalBlockBody(Cfg, Target, Tree);
  };
  std::size_t Saved = Tree.nodes().size();
  bool Ok = true;
  auto MakeInnerTail = [&]() {
    StructuredNode BodyCopy = TailBody, IfCopy = TailIf;
    IfCopy.Then = Terminal(TailExit.Target);
    StructuredNode ContinueCopy = TailContinue, Seq;
    Seq.Kind = StructuredNodeKind::Sequence;
    Seq.Children = {Tree.addNode(std::move(BodyCopy)),
                    Tree.addNode(std::move(IfCopy)),
                    Tree.addNode(std::move(ContinueCopy))};
    return Tree.addNode(std::move(Seq));
  };
  auto HoistedPrefixBranch = [&](NodeId ContinueId) -> NodeId {
    if (!HoistOuterPrefix) return ContinueId;
    StructuredNode Seq;
    Seq.Kind = StructuredNodeKind::Sequence;
    for (std::size_t I = 0; I < InnerIndex; ++I) {
      const StructuredNode *LeafPtr = Tree.getNode(OuterLeaves[I]);
      if (LeafPtr == nullptr) { Ok = false; return ContinueId; }
      if (LeafPtr->Kind != StructuredNodeKind::BasicBlock ||
          LeafPtr->Statements.empty()) continue;
      StructuredNode Copy = *LeafPtr;
      Seq.Children.push_back(Tree.addNode(std::move(Copy)));
    }
    Seq.Children.push_back(ContinueId);
    return Tree.addNode(std::move(Seq));
  };
  auto ExpandOuter = [&](BlockId Start) -> NodeId {
    std::vector<NodeId> Stmts;
    std::size_t Index = OuterLabels.at(Start), Budget = OuterLeaves.size() + 8;
    while (true) {
      if (Index >= OuterLeaves.size()) {
        StructuredNode IfNode, ContinueNode;
        IfNode.Kind = StructuredNodeKind::If; IfNode.Block = Outer.Block;
        IfNode.Condition = Outer.Condition;
        IfNode.ConditionTree = Outer.ConditionTree;
        IfNode.ConditionNegated = Outer.ConditionNegated;
        ContinueNode.Kind = StructuredNodeKind::Continue;
        ContinueNode.Target = Inner.Block;
        NodeId ContinueId = Tree.addNode(std::move(ContinueNode));
        IfNode.Then = HoistedPrefixBranch(ContinueId);
        IfNode.Else = Terminal(Outer.BreakTarget);
        Stmts.push_back(Tree.addNode(std::move(IfNode)));
        break;
      }
      if (--Budget == 0) { Ok = false; return InvalidNodeId; }
      const StructuredNode *LeafPtr = Tree.getNode(OuterLeaves[Index]);
      if (LeafPtr == nullptr) { Ok = false; return InvalidNodeId; }
      StructuredNode Leaf = *LeafPtr;
      if (Leaf.Kind == StructuredNodeKind::Label) { ++Index; continue; }
      if (Leaf.Kind == StructuredNodeKind::BasicBlock) {
        Stmts.push_back(Tree.addNode(std::move(Leaf))); ++Index; continue;
      }
      if (Leaf.Kind == StructuredNodeKind::Goto) {
        if (OuterLabels.count(Leaf.Target) != 0) {
          Index = OuterLabels.at(Leaf.Target); continue;
        }
        if (Leaf.Target == TailLabel.Block) {
          Stmts.push_back(MakeInnerTail()); break;
        }
        if (isTerminalBlock(Cfg, Leaf.Target)) {
          Stmts.push_back(Terminal(Leaf.Target)); break;
        }
      }
      Ok = false; return InvalidNodeId;
    }
    StructuredNode Body;
    Body.Kind = StructuredNodeKind::Sequence;
    Body.Children = std::move(Stmts);
    return Tree.addNode(std::move(Body));
  };
  auto MaterializeArm = [&](NodeId Arm) -> NodeId {
    if (!Ok) return InvalidNodeId;
    BlockId Target = InvalidBlockId;
    if (!gotoTargetDeep(Tree, Arm, Target)) {
      if (Arm != InvalidNodeId && isTerminalLatchArm(Tree, Arm) &&
          endsWithUnconditionalRenderedTransfer(Tree, Arm)) return Arm;
      Ok = false; return InvalidNodeId;
    }
    if (Target == TailLabel.Block) return MakeInnerTail();
    if (OuterLabels.count(Target) != 0) return ExpandOuter(Target);
    if (isTerminalBlock(Cfg, Target)) return Terminal(Target);
    Ok = false; return InvalidNodeId;
  };
  StructuredNode NewSwitch = Switch;
  NewSwitch.Default = MaterializeArm(NewSwitch.Default);
  for (StructuredSwitchCase &Case : NewSwitch.StructuredCases)
    Case.Body = MaterializeArm(Case.Body);
  if (!Ok || NewSwitch.Default == InvalidNodeId) {
    Tree.nodes().resize(Saved); return false;
  }
  NodeId NewSwitchId = Tree.addNode(std::move(NewSwitch));
  StructuredNode Body, NewLoop;
  Body.Kind = StructuredNodeKind::Sequence;
  if (!HoistOuterPrefix) {
    for (std::size_t I = 0; I < InnerIndex; ++I)
      Body.Children.push_back(OuterLeaves[I]);
  }
  for (std::size_t I = 0; I < SwitchIndex; ++I)
    Body.Children.push_back(InnerLeaves[I]);
  Body.Children.push_back(NewSwitchId);
  NewLoop.Kind = StructuredNodeKind::InfiniteLoop; NewLoop.Block = Inner.Block;
  NewLoop.BreakTarget = Outer.BreakTarget;
  NewLoop.Body = Tree.addNode(std::move(Body));
  NodeId NewLoopId = Tree.addNode(std::move(NewLoop));
  if (HoistOuterPrefix) {
    StructuredNode Wrapper;
    Wrapper.Kind = StructuredNodeKind::Sequence;
    for (std::size_t I = 0; I < InnerIndex; ++I)
      Wrapper.Children.push_back(OuterLeaves[I]);
    Wrapper.Children.push_back(NewLoopId);
    Replacement = Tree.addNode(std::move(Wrapper));
  } else {
    Replacement = NewLoopId;
  }
  return true;
}

// A straight-line switch arm that only jumps to a label block can be folded
// back into readable C when the label block is private to that one arm and
// belongs to the same loop.  Only arms that explicitly terminate with a
// same-loop Continue or a non-self Goto are inlined; fallthrough, Break,
// Return and Unreachable arms stay as gotos because moving them into a C
// switch would either re-enter the loop or fall through to the next case.
bool subtreeContainsBreakNode(const StructuredTree &Tree, NodeId Id) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if (Node->Kind == StructuredNodeKind::Break) {
    return true;
  }
  for (NodeId Child : Node->Children) {
    if (subtreeContainsBreakNode(Tree, Child)) {
      return true;
    }
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    if (subtreeContainsBreakNode(Tree, Case.Body)) {
      return true;
    }
  }
  return subtreeContainsBreakNode(Tree, Node->Then) ||
         subtreeContainsBreakNode(Tree, Node->Else) ||
         subtreeContainsBreakNode(Tree, Node->Body) ||
         subtreeContainsBreakNode(Tree, Node->Default);
}

// Like endsWithUnconditionalRenderedTransfer, but a Break does not count:
// when evaluating the arms of a Switch, Break leaves that Switch and resumes
// after it, so the Switch itself can still fall through.
bool endsWithNonBreakUnconditionalTransfer(const StructuredTree &Tree,
                                           NodeId Id) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if (Node->Kind == StructuredNodeKind::Goto ||
      Node->Kind == StructuredNodeKind::Continue ||
      Node->Kind == StructuredNodeKind::Return ||
      Node->Kind == StructuredNodeKind::Unreachable) {
    return true;
  }
  if (Node->Kind == StructuredNodeKind::If &&
      Node->Then != InvalidNodeId && Node->Else != InvalidNodeId) {
    return endsWithNonBreakUnconditionalTransfer(Tree, Node->Then) &&
           endsWithNonBreakUnconditionalTransfer(Tree, Node->Else);
  }
  return Node->Kind == StructuredNodeKind::Sequence &&
         !Node->Children.empty() &&
         endsWithNonBreakUnconditionalTransfer(Tree, Node->Children.back());
}

bool nodeCannotFallThroughImpl(const StructuredTree &Tree, NodeId Id,
                               std::set<NodeId> &Active,
                               bool BreakExitsEnclosing) {
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return false;
  }
  if (BreakExitsEnclosing) {
    if (endsWithNonBreakUnconditionalTransfer(Tree, Id)) {
      return true;
    }
  } else if (endsWithUnconditionalRenderedTransfer(Tree, Id)) {
    return true;
  }
  if (Node->Kind == StructuredNodeKind::Break) {
    return !BreakExitsEnclosing;
  }
  if (Node->Kind == StructuredNodeKind::Return ||
      Node->Kind == StructuredNodeKind::Unreachable) {
    return true;
  }
  if (!Active.insert(Id).second) {
    return false;
  }
  bool Result = false;
  if (Node->Kind == StructuredNodeKind::Sequence) {
    if (!Node->Children.empty()) {
      Result = nodeCannotFallThroughImpl(
          Tree, Node->Children.back(), Active, BreakExitsEnclosing);
    }
  } else if (Node->Kind == StructuredNodeKind::If) {
    Result = Node->Then != InvalidNodeId && Node->Else != InvalidNodeId &&
             nodeCannotFallThroughImpl(Tree, Node->Then, Active,
                                       BreakExitsEnclosing) &&
             nodeCannotFallThroughImpl(Tree, Node->Else, Active,
                                       BreakExitsEnclosing);
  } else if (Node->Kind == StructuredNodeKind::Switch) {
    if (Node->Children.empty() && Node->Default != InvalidNodeId) {
      Result = true;
      for (const StructuredSwitchCase &Case : Node->StructuredCases) {
        if (!nodeCannotFallThroughImpl(Tree, Case.Body, Active,
                                       /*BreakExitsEnclosing=*/true)) {
          Result = false;
          break;
        }
      }
      if (Result &&
          !nodeCannotFallThroughImpl(Tree, Node->Default, Active,
                                     /*BreakExitsEnclosing=*/true)) {
        Result = false;
      }
    }
  } else if (Node->Kind == StructuredNodeKind::InfiniteLoop) {
    // An infinite loop only falls through when a break in its body can leave
    // the loop.  Being conservative here is fine: the CFG predecessor check
    // still rejects unsafe arm inlining, this only guards the preceding
    // sibling against falling into a deleted label block.
    Result = Node->Body != InvalidNodeId &&
             !subtreeContainsBreakNode(Tree, Node->Body);
  }
  Active.erase(Id);
  return Result;
}

bool nodeCannotFallThrough(const StructuredTree &Tree, NodeId Id) {
  std::set<NodeId> Active;
  return nodeCannotFallThroughImpl(Tree, Id, Active,
                                   /*BreakExitsEnclosing=*/false);
}

struct InlineArmLoopContext {
  NodeId LoopNode = InvalidNodeId;
  BlockId Header = InvalidBlockId;
  BlockId BreakTarget = InvalidBlockId;
  StructuredNodeKind Kind = StructuredNodeKind::Sequence;
  bool LegacyChildren = false;
};

struct InlineArmParentPos {
  NodeId Sequence = InvalidNodeId;
  unsigned Index = 0;
};

struct InlineArmLabelInfo {
  bool Valid = false;
  NodeId LabelNode = InvalidNodeId;
  NodeId ParentSequence = InvalidNodeId;
  NodeId Container = InvalidNodeId;
  unsigned RemoveStart = 0;
  unsigned RemoveEnd = 0;
  std::vector<NodeId> ContentNodes;
  NodeId TerminalNode = InvalidNodeId;
  bool HasTerminal = false;
  NodeId EnclosingLoop = InvalidNodeId;
};

struct InlineArmPlan {
  BlockId Target = InvalidBlockId;
  NodeId SwitchNode = InvalidNodeId;
  NodeId GotoNode = InvalidNodeId;
  std::vector<NodeId> ContentNodes;
  NodeId TerminalNode = InvalidNodeId;
  bool HasTerminal = false;
  NodeId ParentSequence = InvalidNodeId;
  unsigned RemoveStart = 0;
  unsigned RemoveEnd = 0;
  NodeId Container = InvalidNodeId;
};

bool isInlineArmTerminal(const StructuredNode &Node) {
  return Node.Children.empty() &&
         (Node.Kind == StructuredNodeKind::Goto ||
          Node.Kind == StructuredNodeKind::Break ||
          Node.Kind == StructuredNodeKind::Continue ||
          Node.Kind == StructuredNodeKind::Return ||
          Node.Kind == StructuredNodeKind::Unreachable);
}

bool unwrapSingleGoto(const StructuredTree &Tree, NodeId Id,
                      NodeId &GotoId) {
  const StructuredNode *Node = Tree.getNode(Id);
  for (unsigned Guard = 0; Node != nullptr && Guard < 16; ++Guard) {
    if (Node->Kind == StructuredNodeKind::Goto) {
      GotoId = Id;
      return true;
    }
    if (Node->Kind != StructuredNodeKind::Sequence ||
        Node->Children.size() != 1) {
      return false;
    }
    Id = Node->Children.front();
    Node = Tree.getNode(Id);
  }
  return false;
}

bool parseSimpleLabelContent(const StructuredTree &Tree, BlockId Block,
                             const std::vector<NodeId> &Children,
                             unsigned Start, unsigned End,
                             std::vector<NodeId> &ContentNodes,
                             NodeId &TerminalNode) {
  bool SawBasicBlock = false;
  bool SawTerminal = false;
  for (unsigned I = Start; I < End; ++I) {
    const StructuredNode *Node = Tree.getNode(Children[I]);
    if (Node == nullptr || SawTerminal) {
      return false;
    }
    if (Node->Kind == StructuredNodeKind::BasicBlock) {
      if (SawBasicBlock || Node->Block != Block || !Node->Children.empty()) {
        return false;
      }
      SawBasicBlock = true;
      ContentNodes.push_back(Children[I]);
    } else if (isInlineArmTerminal(*Node)) {
      SawTerminal = true;
      TerminalNode = Children[I];
      ContentNodes.push_back(Children[I]);
    } else {
      return false;
    }
  }
  return !ContentNodes.empty();
}

bool parseDirectLabelContent(const StructuredTree &Tree,
                             const StructuredNode &Parent, unsigned LabelIndex,
                             BlockId Block, std::vector<NodeId> &ContentNodes,
                             NodeId &TerminalNode, unsigned &RemoveEnd) {
  const std::vector<NodeId> &Children = Parent.Children;
  unsigned Index = LabelIndex + 1;
  if (Index < Children.size()) {
    const StructuredNode *Node = Tree.getNode(Children[Index]);
    if (Node != nullptr && Node->Kind == StructuredNodeKind::BasicBlock &&
        Node->Block == Block && Node->Children.empty()) {
      ContentNodes.push_back(Children[Index]);
      ++Index;
    }
  }
  if (Index < Children.size()) {
    const StructuredNode *Node = Tree.getNode(Children[Index]);
    if (Node != nullptr && isInlineArmTerminal(*Node)) {
      TerminalNode = Children[Index];
      ContentNodes.push_back(Children[Index]);
      ++Index;
    }
  }
  if (ContentNodes.empty()) {
    return false;
  }
  if (Index < Children.size()) {
    const StructuredNode *Next = Tree.getNode(Children[Index]);
    if (Next == nullptr) {
      return false;
    }
    bool StartsLabel = Next->Kind == StructuredNodeKind::Label;
    if (!StartsLabel && Next->Kind == StructuredNodeKind::Sequence &&
        !Next->Children.empty()) {
      const StructuredNode *First = Tree.getNode(Next->Children.front());
      StartsLabel = First != nullptr &&
                    First->Kind == StructuredNodeKind::Label;
    }
    if (!StartsLabel) {
      return false;
    }
  }
  RemoveEnd = Index;
  return true;
}

class InlineLoopSwitchArmInliner {
public:
  InlineLoopSwitchArmInliner(const StructuredCFG &Cfg, StructuredTree &Tree)
      : Cfg(Cfg), Tree(Tree) {}

  NodeId run(NodeId RootId) {
    if (RootId == InvalidNodeId) {
      return RootId;
    }
    Root = RootId;
    std::vector<InlineArmLoopContext> Loops;
    visit(RootId, Loops);
    collectPlans();
    if (PlansByGoto.empty()) {
      return RootId;
    }
    return rewrite(RootId);
  }

private:
  const StructuredCFG &Cfg;
  StructuredTree &Tree;
  NodeId Root = InvalidNodeId;
  std::map<NodeId, unsigned> VisitCounts;
  std::map<BlockId, unsigned> TargetRefCounts;
  std::map<NodeId, InlineArmParentPos> ParentPos;
  std::map<NodeId, InlineArmLoopContext> EnclosingLoop;
  std::map<BlockId, std::vector<NodeId>> LabelsByBlock;
  std::vector<NodeId> Switches;
  std::map<BlockId, InlineArmLabelInfo> LabelInfos;
  std::map<NodeId, InlineArmPlan> PlansByGoto;
  std::map<NodeId, std::set<unsigned>> RemovedChildIndices;

  void visit(NodeId Id, const std::vector<InlineArmLoopContext> &Loops) {
    const StructuredNode *Node = Tree.getNode(Id);
    if (Node == nullptr) {
      return;
    }
    ++VisitCounts[Id];
    InlineArmLoopContext CurrentLoop;
    if (!Loops.empty()) {
      CurrentLoop = Loops.back();
    }
    EnclosingLoop.emplace(Id, CurrentLoop);

    auto AddRef = [&](BlockId Target) {
      if (Target != InvalidBlockId) {
        ++TargetRefCounts[Target];
      }
    };
    if ((Node->Kind == StructuredNodeKind::Goto ||
         Node->Kind == StructuredNodeKind::Break ||
         Node->Kind == StructuredNodeKind::Continue) &&
        Node->Target != InvalidBlockId) {
      AddRef(Node->Target);
    }
    if (Node->Kind == StructuredNodeKind::If &&
        (!Node->Children.empty() ||
         (Node->Then == InvalidNodeId && Node->Else == InvalidNodeId))) {
      BlockId TrueTarget = Node->TrueTarget;
      BlockId FalseTarget = Node->FalseTarget;
      if ((TrueTarget == InvalidBlockId ||
           FalseTarget == InvalidBlockId) &&
          Node->Block != InvalidBlockId) {
        const CFGBlock *Block = Cfg.getBlock(Node->Block);
        if (Block != nullptr && Block->Successors.size() >= 2) {
          if (TrueTarget == InvalidBlockId) {
            TrueTarget = Block->Successors[0];
          }
          if (FalseTarget == InvalidBlockId) {
            FalseTarget = Block->Successors[1];
          }
        }
      }
      AddRef(TrueTarget);
      AddRef(FalseTarget);
    }
    if (Node->Kind == StructuredNodeKind::Switch) {
      bool IsStructuredSwitch =
          Node->Children.empty() &&
          (!Node->StructuredCases.empty() ||
           Node->Default != InvalidNodeId);
      if (!IsStructuredSwitch) {
        BlockId DefaultTarget = Node->DefaultTarget;
        if (DefaultTarget == InvalidBlockId &&
            Node->Block != InvalidBlockId) {
          const CFGBlock *Block = Cfg.getBlock(Node->Block);
          if (Block != nullptr && !Block->Successors.empty()) {
            DefaultTarget = Block->Successors.front();
          }
        }
        AddRef(DefaultTarget);
        for (const SwitchCase &Case : Node->Cases) {
          AddRef(Case.Target);
        }
      } else {
        Switches.push_back(Id);
      }
    }
    if (Node->Kind == StructuredNodeKind::Label &&
        Node->Block != InvalidBlockId) {
      LabelsByBlock[Node->Block].push_back(Id);
    }

    auto VisitChildren = [&](const std::vector<InlineArmLoopContext> &Ctx,
                             bool RecordPositions) {
      for (unsigned I = 0; I < Node->Children.size(); ++I) {
        NodeId Child = Node->Children[I];
        if (RecordPositions) {
          ParentPos.emplace(Child, InlineArmParentPos{Id, I});
        }
        visit(Child, Ctx);
      }
    };
    auto VisitSemantic = [&](NodeId Child,
                             const std::vector<InlineArmLoopContext> &Ctx) {
      if (Child != InvalidNodeId) {
        visit(Child, Ctx);
      }
    };

    if (Node->Kind == StructuredNodeKind::Sequence) {
      VisitChildren(Loops, true);
    } else if (Node->Kind == StructuredNodeKind::While ||
               Node->Kind == StructuredNodeKind::DoWhile ||
               Node->Kind == StructuredNodeKind::InfiniteLoop) {
      InlineArmLoopContext LoopCtx;
      LoopCtx.LoopNode = Id;
      LoopCtx.Header = Node->Block;
      LoopCtx.BreakTarget = Node->BreakTarget;
      LoopCtx.Kind = Node->Kind;
      LoopCtx.LegacyChildren =
          Node->Body == InvalidNodeId && !Node->Children.empty();
      std::vector<InlineArmLoopContext> BodyLoops = Loops;
      BodyLoops.push_back(LoopCtx);
      for (NodeId Child : Node->Children) {
        if (Child != Node->Body) {
          // Legacy loops store their body directly in Children instead of
          // Body; keep the loop context for them too (and reject inlining
          // such switches in collectPlans).
          visit(Child, LoopCtx.LegacyChildren ? BodyLoops : Loops);
        }
      }
      VisitSemantic(Node->Body, BodyLoops);
    } else {
      VisitChildren(Loops, false);
    }
    for (const StructuredSwitchCase &Case : Node->StructuredCases) {
      VisitSemantic(Case.Body, Loops);
    }
    VisitSemantic(Node->Then, Loops);
    VisitSemantic(Node->Else, Loops);
    if (Node->Kind != StructuredNodeKind::While &&
        Node->Kind != StructuredNodeKind::DoWhile &&
        Node->Kind != StructuredNodeKind::InfiniteLoop) {
      VisitSemantic(Node->Body, Loops);
    }
    VisitSemantic(Node->Default, Loops);
  }

  bool buildLabelInfo(BlockId Block, InlineArmLabelInfo &Info) {
    auto Cached = LabelInfos.find(Block);
    if (Cached != LabelInfos.end()) {
      Info = Cached->second;
      return Info.Valid;
    }
    InlineArmLabelInfo Result;
    auto It = LabelsByBlock.find(Block);
    if (It == LabelsByBlock.end() || It->second.size() != 1) {
      LabelInfos.emplace(Block, Result);
      Info = Result;
      return false;
    }
    NodeId LabelId = It->second.front();
    if (VisitCounts[LabelId] != 1) {
      LabelInfos.emplace(Block, Result);
      Info = Result;
      return false;
    }
    auto PosIt = ParentPos.find(LabelId);
    if (PosIt == ParentPos.end()) {
      LabelInfos.emplace(Block, Result);
      Info = Result;
      return false;
    }
    NodeId ImmediateSeqId = PosIt->second.Sequence;
    unsigned LabelIndex = PosIt->second.Index;
    const StructuredNode *ImmediateSeq = Tree.getNode(ImmediateSeqId);
    if (ImmediateSeq == nullptr ||
        ImmediateSeq->Kind != StructuredNodeKind::Sequence ||
        VisitCounts[ImmediateSeqId] != 1 ||
        LabelIndex >= ImmediateSeq->Children.size()) {
      LabelInfos.emplace(Block, Result);
      Info = Result;
      return false;
    }
    Result.LabelNode = LabelId;
    auto LoopIt = EnclosingLoop.find(LabelId);
    if (LoopIt != EnclosingLoop.end()) {
      Result.EnclosingLoop = LoopIt->second.LoopNode;
    }

    std::vector<NodeId> Content;
    NodeId Terminal = InvalidNodeId;
    bool Wrapped = false;
    if (LabelIndex == 0 && ImmediateSeq->Children.size() >= 2) {
      std::vector<NodeId> WrapperContent;
      NodeId WrapperTerminal = InvalidNodeId;
      if (parseSimpleLabelContent(Tree, Block, ImmediateSeq->Children, 1,
                                  ImmediateSeq->Children.size(),
                                  WrapperContent, WrapperTerminal)) {
        auto WrapperPos = ParentPos.find(ImmediateSeqId);
        if (WrapperPos != ParentPos.end()) {
          NodeId OuterSeqId = WrapperPos->second.Sequence;
          unsigned WrapperIndex = WrapperPos->second.Index;
          const StructuredNode *OuterSeq = Tree.getNode(OuterSeqId);
          if (OuterSeq != nullptr &&
              OuterSeq->Kind == StructuredNodeKind::Sequence &&
              VisitCounts[OuterSeqId] == 1 &&
              WrapperIndex < OuterSeq->Children.size() &&
              OuterSeq->Children[WrapperIndex] == ImmediateSeqId) {
            Content = std::move(WrapperContent);
            Terminal = WrapperTerminal;
            Result.ParentSequence = OuterSeqId;
            Result.Container = ImmediateSeqId;
            Result.RemoveStart = WrapperIndex;
            Result.RemoveEnd = WrapperIndex + 1;
            Wrapped = true;
          }
        }
      }
    }
    if (!Wrapped) {
      std::vector<NodeId> DirectContent;
      NodeId DirectTerminal = InvalidNodeId;
      unsigned RemoveEnd = 0;
      if (!parseDirectLabelContent(Tree, *ImmediateSeq, LabelIndex, Block,
                                   DirectContent, DirectTerminal, RemoveEnd)) {
        LabelInfos.emplace(Block, Result);
        Info = Result;
        return false;
      }
      Content = std::move(DirectContent);
      Terminal = DirectTerminal;
      Result.ParentSequence = ImmediateSeqId;
      Result.RemoveStart = LabelIndex;
      Result.RemoveEnd = RemoveEnd;
    }
    Result.ContentNodes = std::move(Content);
    Result.TerminalNode = Terminal;
    Result.HasTerminal = Terminal != InvalidNodeId;
    Result.Valid = true;
    LabelInfos.emplace(Block, Result);
    Info = Result;
    return true;
  }

  bool precedingSiblingCannotFallThrough(const InlineArmLabelInfo &Info) {
    const StructuredNode *Parent = Tree.getNode(Info.ParentSequence);
    if (Parent == nullptr ||
        Parent->Kind != StructuredNodeKind::Sequence ||
        Info.RemoveStart == 0 ||
        Info.RemoveStart > Parent->Children.size()) {
      return false;
    }
    NodeId PrevId = Parent->Children[Info.RemoveStart - 1];
    return nodeCannotFallThrough(Tree, PrevId);
  }

  void collectPlans() {
    std::set<NodeId> SeenSwitches;
    for (NodeId SwitchId : Switches) {
      if (!SeenSwitches.insert(SwitchId).second ||
          VisitCounts[SwitchId] != 1) {
        continue;
      }
      const StructuredNode *Switch = Tree.getNode(SwitchId);
      if (Switch == nullptr || Switch->Kind != StructuredNodeKind::Switch ||
          !Switch->Children.empty() || Switch->Block == InvalidBlockId) {
        continue;
      }
      const CFGBlock *SwitchBlock = Cfg.getBlock(Switch->Block);
      if (SwitchBlock == nullptr ||
          SwitchBlock->Terminator != TerminatorKind::Switch) {
        continue;
      }
      InlineArmLoopContext SwitchLoop;
      auto LoopIt = EnclosingLoop.find(SwitchId);
      if (LoopIt != EnclosingLoop.end()) {
        SwitchLoop = LoopIt->second;
      }

      auto TryArm = [&](NodeId BodyId) {
        NodeId GotoId = InvalidNodeId;
        if (!unwrapSingleGoto(Tree, BodyId, GotoId) ||
            VisitCounts[GotoId] != 1) {
          return;
        }
        const StructuredNode *Goto = Tree.getNode(GotoId);
        if (Goto == nullptr || Goto->Kind != StructuredNodeKind::Goto ||
            Goto->Target == InvalidBlockId ||
            Goto->Target == Switch->Block) {
          return;
        }
        BlockId Target = Goto->Target;
        auto RefCount = TargetRefCounts.find(Target);
        if (RefCount == TargetRefCounts.end() || RefCount->second != 1) {
          return;
        }
        InlineArmLabelInfo Info;
        if (!buildLabelInfo(Target, Info)) {
          return;
        }
        for (NodeId ContentId : Info.ContentNodes) {
          if (VisitCounts[ContentId] != 1) {
            return;
          }
        }
        const CFGBlock *TargetBlock = Cfg.getBlock(Target);
        if (TargetBlock == nullptr) {
          return;
        }
        std::vector<BlockId> Preds = Cfg.predecessorsOf(Target);
        if (Preds.size() != 1 || Preds[0] != Switch->Block) {
          return;
        }
        if (SwitchLoop.LoopNode == InvalidNodeId ||
            SwitchLoop.LegacyChildren ||
            Info.EnclosingLoop != SwitchLoop.LoopNode) {
          return;
        }
        if (!Info.HasTerminal) {
          // A fallthrough arm has no transfer node of its own; moving it into
          // the switch would re-enter the loop instead of exiting it.
          return;
        }
        const StructuredNode *Terminal = Tree.getNode(Info.TerminalNode);
        if (Terminal == nullptr) {
          return;
        }
        if (Terminal->Kind == StructuredNodeKind::Continue) {
          if (SwitchLoop.Header == InvalidBlockId ||
              Terminal->Target != SwitchLoop.Header) {
            return;
          }
        } else if (Terminal->Kind == StructuredNodeKind::Goto) {
          if (Terminal->Target == InvalidBlockId ||
              Terminal->Target == Target) {
            return;
          }
        } else {
          // Break would be rebound to the C switch instead of the loop, and
          // Return/Unreachable nodes emit no statement in the C renderer,
          // which would let the case fall through to the next one.
          return;
        }
        if (!precedingSiblingCannotFallThrough(Info)) {
          return;
        }
        auto RemovedIt = RemovedChildIndices.find(Info.ParentSequence);
        if (RemovedIt != RemovedChildIndices.end()) {
          for (unsigned I = Info.RemoveStart; I < Info.RemoveEnd; ++I) {
            if (RemovedIt->second.count(I) != 0) {
              return;
            }
          }
        }
        InlineArmPlan Plan;
        Plan.Target = Target;
        Plan.SwitchNode = SwitchId;
        Plan.GotoNode = GotoId;
        Plan.ContentNodes = Info.ContentNodes;
        Plan.TerminalNode = Info.TerminalNode;
        Plan.HasTerminal = Info.HasTerminal;
        Plan.ParentSequence = Info.ParentSequence;
        Plan.RemoveStart = Info.RemoveStart;
        Plan.RemoveEnd = Info.RemoveEnd;
        Plan.Container = Info.Container;
        auto &Removed = RemovedChildIndices[Info.ParentSequence];
        for (unsigned I = Info.RemoveStart; I < Info.RemoveEnd; ++I) {
          Removed.insert(I);
        }
        PlansByGoto.emplace(GotoId, std::move(Plan));
      };

      for (const StructuredSwitchCase &Case : Switch->StructuredCases) {
        TryArm(Case.Body);
      }
      if (Switch->Default != InvalidNodeId) {
        TryArm(Switch->Default);
      }
    }
  }

  NodeId buildInlineCaseBody(const InlineArmPlan &Plan) {
    StructuredNode Body;
    Body.Kind = StructuredNodeKind::Sequence;
    for (NodeId ContentId : Plan.ContentNodes) {
      const StructuredNode *Content = Tree.getNode(ContentId);
      if (Content != nullptr) {
        StructuredNode ContentCopy = *Content;
        Body.Children.push_back(Tree.addNode(std::move(ContentCopy)));
      }
    }
    return Tree.addNode(std::move(Body));
  }

  NodeId replaceSwitchArm(NodeId SwitchId, NodeId BodyId) {
    NodeId GotoId = InvalidNodeId;
    if (unwrapSingleGoto(Tree, BodyId, GotoId)) {
      auto It = PlansByGoto.find(GotoId);
      if (It != PlansByGoto.end() && It->second.SwitchNode == SwitchId) {
        return buildInlineCaseBody(It->second);
      }
    }
    return rewrite(BodyId);
  }

  NodeId rewrite(NodeId Id) {
    const StructuredNode *Node = Tree.getNode(Id);
    if (Node == nullptr) {
      return Id;
    }
    // Copy the node by value: every recursive call below may append nodes to
    // Tree.Nodes and reallocate the backing vector, invalidating `Node`.
    StructuredNode Copy = *Node;
    bool Changed = false;
    if (Copy.Kind == StructuredNodeKind::Sequence) {
      std::vector<NodeId> NewChildren;
      NewChildren.reserve(Copy.Children.size());
      auto RemovedIt = RemovedChildIndices.find(Id);
      for (unsigned I = 0; I < Copy.Children.size(); ++I) {
        if (RemovedIt != RemovedChildIndices.end() &&
            RemovedIt->second.count(I) != 0) {
          Changed = true;
          continue;
        }
        NodeId OldChild = Copy.Children[I];
        NodeId NewChild = rewrite(OldChild);
        if (NewChild != OldChild) {
          Changed = true;
        }
        NewChildren.push_back(NewChild);
      }
      Copy.Children = std::move(NewChildren);
    } else {
      for (unsigned I = 0; I < Copy.Children.size(); ++I) {
        NodeId OldChild = Copy.Children[I];
        NodeId NewChild = rewrite(OldChild);
        if (NewChild != OldChild) {
          Copy.Children[I] = NewChild;
          Changed = true;
        }
      }
    }
    for (StructuredSwitchCase &Case : Copy.StructuredCases) {
      NodeId OldBody = Case.Body;
      NodeId NewBody = Copy.Kind == StructuredNodeKind::Switch
                           ? replaceSwitchArm(Id, OldBody)
                           : rewrite(OldBody);
      if (NewBody != OldBody) {
        Case.Body = NewBody;
        Changed = true;
      }
    }
    auto ReplaceChild = [&](NodeId &Child) {
      if (Child == InvalidNodeId) {
        return;
      }
      NodeId OldChild = Child;
      NodeId NewChild = rewrite(OldChild);
      if (NewChild != OldChild) {
        Child = NewChild;
        Changed = true;
      }
    };
    if (Copy.Kind != StructuredNodeKind::While &&
        Copy.Kind != StructuredNodeKind::DoWhile &&
        Copy.Kind != StructuredNodeKind::InfiniteLoop) {
      ReplaceChild(Copy.Body);
    } else if (Copy.Body != InvalidNodeId) {
      NodeId OldBody = Copy.Body;
      NodeId NewBody = rewrite(OldBody);
      if (NewBody != OldBody) {
        Copy.Body = NewBody;
        Changed = true;
      }
    }
    ReplaceChild(Copy.Then);
    ReplaceChild(Copy.Else);
    if (Copy.Kind == StructuredNodeKind::Switch &&
        Copy.Default != InvalidNodeId) {
      NodeId OldDefault = Copy.Default;
      NodeId NewDefault = replaceSwitchArm(Id, OldDefault);
      if (NewDefault != OldDefault) {
        Copy.Default = NewDefault;
        Changed = true;
      }
    } else {
      ReplaceChild(Copy.Default);
    }
    if (!Changed) {
      return Id;
    }
    return Tree.addNode(std::move(Copy));
  }
};

NodeId inlineLoopSwitchArmGotos(const StructuredCFG &Cfg, StructuredTree &Tree,
                                NodeId RootId) {
  return InlineLoopSwitchArmInliner(Cfg, Tree).run(RootId);
}

NodeId finalizeRootLoopSwitchLatch(const StructuredCFG &Cfg,
                                    StructuredTree &Tree, NodeId RootId,
                                    bool AllowOuterPrefixHoist) {
  bool Changed = false;
  std::map<NodeId, NodeId> Memo;
  auto Merge = [&](auto &Self, NodeId Id) -> NodeId {
    auto MemoIt = Memo.find(Id);
    if (MemoIt != Memo.end()) return MemoIt->second;
    const StructuredNode *Node = Tree.getNode(Id);
    if (Node == nullptr) {
      Memo[Id] = Id;
      return Id;
    }
    StructuredNode Copy = *Node;
    bool LocalChanged = false;
    auto Recurse = [&](NodeId &Child) {
      if (Child == InvalidNodeId) return;
      NodeId NewChild = Self(Self, Child);
      if (NewChild != Child) { Child = NewChild; LocalChanged = true; }
    };
    for (NodeId &Child : Copy.Children) Recurse(Child);
    for (StructuredSwitchCase &Case : Copy.StructuredCases) Recurse(Case.Body);
    Recurse(Copy.Then); Recurse(Copy.Else);
    Recurse(Copy.Body); Recurse(Copy.Default);
    NodeId Current = LocalChanged ? Tree.addNode(std::move(Copy)) : Id;
    const StructuredNode *CurNode = Tree.getNode(Current);
    if (CurNode == nullptr ||
        CurNode->Kind != StructuredNodeKind::DoWhile ||
        CurNode->Body == InvalidNodeId ||
        !structuredNodeHasCondition(*CurNode) ||
        !isTerminalBlock(Cfg, CurNode->BreakTarget)) {
      Memo[Id] = Current;
      return Current;
    }
    NodeId Replacement = InvalidNodeId;
    std::set<BlockId> ExternalTargets =
        collectExternalControlTransferTargets(Tree, RootId, Id);
    if (tryMergeLoopSwitchLatch(Cfg, Tree, Current, Replacement,
                                ExternalTargets, AllowOuterPrefixHoist)) {
      Changed = true;
      Memo[Id] = Replacement;
      return Replacement;
    }
    Memo[Id] = Current;
    return Current;
  };
  NodeId NewRoot = Merge(Merge, RootId);
  if (!Changed) return RootId;
  cleanupStructuredGotos(Cfg, Tree, NewRoot);
  return NewRoot;
}

bool nodeIntersectsRegion(const MutableRegionNode &Node, const Region &R) {
  for (BlockId Block : Node.Blocks) {
    if (std::find(R.Blocks.begin(), R.Blocks.end(), Block) != R.Blocks.end()) {
      return true;
    }
  }
  return false;
}

bool nodeContainedByRegion(const MutableRegionNode &Node, const Region &R) {
  for (BlockId Block : Node.Blocks) {
    if (std::find(R.Blocks.begin(), R.Blocks.end(), Block) == R.Blocks.end()) {
      return false;
    }
  }
  return true;
}

bool regionAlreadyStructured(const MutableRegionGraph &Graph,
                             const Region &Loop, const StructuredTree &Tree) {
  for (GraphNodeId Id : Graph.activeNodes()) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    if (Node == nullptr || !nodeIntersectsRegion(*Node, Loop) ||
        Node->StructuredRoot == InvalidNodeId) {
      continue;
    }
    if (nodeTreeContainsKind(Tree, Node->StructuredRoot,
                             StructuredNodeKind::While) ||
        nodeTreeContainsKind(Tree, Node->StructuredRoot,
                             StructuredNodeKind::DoWhile) ||
        nodeTreeContainsKind(Tree, Node->StructuredRoot,
                             StructuredNodeKind::InfiniteLoop)) {
      return true;
    }
  }
  return false;
}

bool regionContainsSwitchTerminator(const StructuredCFG &Cfg,
                                    const Region &R) {
  for (BlockId Id : R.Blocks) {
    const CFGBlock *Block = Cfg.getBlock(Id);
    if (Block != nullptr && Block->Terminator == TerminatorKind::Switch) {
      return true;
    }
  }
  return false;
}

bool collectNaturalLoopMembers(const MutableRegionGraph &Graph,
                               const MutableRegionGraphAnalysis &Analysis,
                               GraphNodeId HeadId, GraphNodeId LatchId,
                               std::set<GraphNodeId> &Members) {
  if (!Analysis.dominates(HeadId, LatchId)) {
    return false;
  }

  Members.clear();
  Members.insert(HeadId);
  std::vector<GraphNodeId> Worklist = {LatchId};
  while (!Worklist.empty()) {
    GraphNodeId CurrentId = Worklist.back();
    Worklist.pop_back();
    if (!Members.insert(CurrentId).second) {
      continue;
    }

    const MutableRegionNode *Current = Graph.getNode(CurrentId);
    if (Current == nullptr || Current->ExternalPlaceholder ||
        !Analysis.dominates(HeadId, CurrentId)) {
      return false;
    }
    for (GraphNodeId PredId : Current->Preds) {
      if (PredId != HeadId) {
        Worklist.push_back(PredId);
      }
    }
  }
  return Members.size() > 1;
}

std::vector<BlockId>
collectNaturalLoopSuccessors(const MutableRegionGraph &Graph,
                             const std::set<GraphNodeId> &Members) {
  std::vector<BlockId> Successors;
  std::set<BlockId> MemberBlocks;
  for (GraphNodeId Id : Members) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    if (Node != nullptr) {
      MemberBlocks.insert(Node->Blocks.begin(), Node->Blocks.end());
    }
  }
  auto IsMemberBlock = [&](BlockId Block) {
    return Block != InvalidBlockId && MemberBlocks.count(Block) != 0;
  };
  auto VirtualEdgeLeavesMembers = [&](const VirtualEdge &Edge) {
    if (Edge.FromBlock == InvalidBlockId || Edge.ToBlock == InvalidBlockId ||
        IsMemberBlock(Edge.ToBlock)) {
      return false;
    }
    if (Members.count(Edge.From) != 0) {
      return true;
    }
    return IsMemberBlock(Edge.FromBlock);
  };
  for (GraphNodeId Id : Members) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    if (Node == nullptr) {
      continue;
    }
    for (GraphNodeId SuccId : Node->Succs) {
      if (Members.count(SuccId)) {
        continue;
      }
      const MutableRegionNode *Succ = Graph.getNode(SuccId);
      if (Succ != nullptr && !Succ->Blocks.empty() &&
          !containsBlock(Successors, Succ->Blocks.front())) {
        Successors.push_back(Succ->Blocks.front());
      }
    }
    for (BlockId Succ : Node->ExternalSuccs) {
      if (!containsBlock(Successors, Succ)) {
        Successors.push_back(Succ);
      }
    }
  }
  // Virtualized exits are no longer graph edges and their stale ExternalSuccs
  // entries are cleared when the edge is virtualized.  Keep them visible to
  // loop-exit selection from Graph.virtualEdges(), which is the authoritative
  // record of explicitly rendered control transfers.
  for (const VirtualEdge &Edge : Graph.virtualEdges()) {
    if (!VirtualEdgeLeavesMembers(Edge)) {
      continue;
    }
    if (!containsBlock(Successors, Edge.ToBlock)) {
      Successors.push_back(Edge.ToBlock);
    }
  }
  return Successors;
}

BlockId chooseNaturalLoopSuccessor(const MutableRegionGraph &Graph,
                                   const std::set<GraphNodeId> &Members,
                                   const std::vector<BlockId> &Successors) {
  if (Successors.empty()) {
    return InvalidBlockId;
  }

  std::set<BlockId> MemberBlocks;
  for (GraphNodeId Id : Members) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    if (Node != nullptr) {
      MemberBlocks.insert(Node->Blocks.begin(), Node->Blocks.end());
    }
  }
  auto IsMemberBlock = [&](BlockId Block) {
    return Block != InvalidBlockId && MemberBlocks.count(Block) != 0;
  };
  auto VirtualEdgeLeavesMembers = [&](const VirtualEdge &Edge) {
    if (Edge.FromBlock == InvalidBlockId || Edge.ToBlock == InvalidBlockId ||
        IsMemberBlock(Edge.ToBlock)) {
      return false;
    }
    if (Members.count(Edge.From) != 0) {
      return true;
    }
    return IsMemberBlock(Edge.FromBlock);
  };
  std::map<BlockId, unsigned> EdgeCounts;
  for (BlockId Successor : Successors) {
    EdgeCounts[Successor] = 0;
  }
  for (GraphNodeId Id : Members) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    if (Node == nullptr) {
      continue;
    }
    for (GraphNodeId SuccId : Node->Succs) {
      if (Members.count(SuccId)) {
        continue;
      }
      const MutableRegionNode *Succ = Graph.getNode(SuccId);
      if (Succ != nullptr && !Succ->Blocks.empty()) {
        ++EdgeCounts[Succ->Blocks.front()];
      }
    }
    for (BlockId Succ : Node->ExternalSuccs) {
      ++EdgeCounts[Succ];
    }
  }
  for (const VirtualEdge &Edge : Graph.virtualEdges()) {
    if (VirtualEdgeLeavesMembers(Edge)) {
      ++EdgeCounts[Edge.ToBlock];
    }
  }

  return *std::min_element(
      Successors.begin(), Successors.end(), [&](BlockId A, BlockId B) {
        unsigned ACount = EdgeCounts[A];
        unsigned BCount = EdgeCounts[B];
        if (ACount != BCount) {
          return ACount > BCount;
        }
        return A < B;
      });
}

bool isBlockInGraphMembers(const MutableRegionGraph &Graph,
                           const std::set<GraphNodeId> &MemberSet,
                           BlockId Block) {
  if (Block == InvalidBlockId) {
    return false;
  }
  for (GraphNodeId MemberId : MemberSet) {
    const MutableRegionNode *Node = Graph.getNode(MemberId);
    if (Node != nullptr && containsBlock(Node->Blocks, Block)) {
      return true;
    }
  }
  return false;
}

BlockId findGraphWhileSuccessor(const StructuredCFG &Cfg,
                                const MutableRegionGraph &Graph,
                                const std::set<GraphNodeId> &MemberSet,
                                GraphNodeId HeadId) {
  const MutableRegionNode *Head = Graph.getNode(HeadId);
  if (Head == nullptr || Head->Blocks.empty()) {
    return InvalidBlockId;
  }

  const CFGBlock *HeadBlock = Cfg.getBlock(Head->Blocks.back());
  if (HeadBlock == nullptr || HeadBlock->Terminator != TerminatorKind::Branch ||
      !HeadBlock->Statements.empty() || HeadBlock->Successors.size() != 2) {
    return InvalidBlockId;
  }
  for (BlockId PrefixBlock : std::vector<BlockId>(Head->Blocks.begin(),
                                                  Head->Blocks.end() - 1)) {
    const CFGBlock *Block = Cfg.getBlock(PrefixBlock);
    if (Block == nullptr || !Block->Statements.empty()) {
      return InvalidBlockId;
    }
  }

  GraphNodeId TrueId = Graph.getNodeForBlock(HeadBlock->Successors[0]);
  GraphNodeId FalseId = Graph.getNodeForBlock(HeadBlock->Successors[1]);
  bool TrueInLoop = MemberSet.count(TrueId) != 0;
  bool FalseInLoop = MemberSet.count(FalseId) != 0;
  if (TrueInLoop == FalseInLoop) {
    return InvalidBlockId;
  }
  BlockId ExitBlock =
      TrueInLoop ? HeadBlock->Successors[1] : HeadBlock->Successors[0];
  if (isBlockInGraphMembers(Graph, MemberSet, ExitBlock)) {
    return InvalidBlockId;
  }
  return ExitBlock;
}

BlockId findGraphDoWhileSuccessor(const StructuredCFG &Cfg,
                                  const MutableRegionGraph &Graph,
                                  const std::set<GraphNodeId> &MemberSet,
                                  BlockId LatchBlockId,
                                  GraphNodeId HeadId) {
  if (LatchBlockId == InvalidBlockId) {
    return InvalidBlockId;
  }

  const MutableRegionNode *Head = Graph.getNode(HeadId);
  const CFGBlock *LatchBlock = Cfg.getBlock(LatchBlockId);
  if (Head == nullptr || Head->Blocks.empty() || LatchBlock == nullptr ||
      LatchBlock->Terminator != TerminatorKind::Branch ||
      LatchBlock->Successors.size() != 2) {
    return InvalidBlockId;
  }

  bool TrueIsHead = LatchBlock->Successors[0] == Head->Blocks.front();
  bool FalseIsHead = LatchBlock->Successors[1] == Head->Blocks.front();
  if (TrueIsHead == FalseIsHead) {
    return InvalidBlockId;
  }
  BlockId ExitBlock =
      TrueIsHead ? LatchBlock->Successors[1] : LatchBlock->Successors[0];
  if (isBlockInGraphMembers(Graph, MemberSet, ExitBlock)) {
    return InvalidBlockId;
  }
  return ExitBlock;
}

struct NonFollowExitVirtualizationResult {
  bool Changed = false;
  bool AllVirtualized = true;
};

NonFollowExitVirtualizationResult virtualizeNonFollowLoopExits(
    const StructuredCFG &Cfg, const Region &LoopRegion,
    const std::set<GraphNodeId> &Members, BlockId FollowBlock,
    MutableRegionGraph &Graph, StructuredTree &Tree, RegionOverlay *Overlay) {
  NonFollowExitVirtualizationResult Result;
  std::vector<VirtualEdge> Edges;
  for (GraphNodeId Id : Members) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    if (Node == nullptr) {
      continue;
    }
    for (GraphNodeId SuccId : Node->Succs) {
      if (Members.count(SuccId)) {
        continue;
      }
      const MutableRegionNode *Succ = Graph.getNode(SuccId);
      if (Succ == nullptr || Succ->Blocks.empty() ||
          Succ->Blocks.front() == FollowBlock) {
        continue;
      }
      Edges.push_back({Id, SuccId, Node->TailBlock, Succ->Blocks.front(),
                       VirtualEdgeKind::Goto});
    }
  }

  for (const VirtualEdge &Edge : Edges) {
    if (installVirtualizedEdge(Cfg, LoopRegion, Graph, Tree, Overlay, Edge)) {
      Result.Changed = true;
    } else {
      Result.AllVirtualized = false;
    }
  }
  return Result;
}

bool virtualizeTerminalSwitchLoopExits(const StructuredCFG &Cfg,
                                       const Region &LoopRegion,
                                       const std::set<GraphNodeId> &Members,
                                       MutableRegionGraph &Graph,
                                       StructuredTree &Tree,
                                       RegionOverlay *Overlay) {
  std::vector<VirtualEdge> Edges;
  for (GraphNodeId Id : Members) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    if (Node == nullptr ||
        !nodeTreeContainsKind(Tree, Node->StructuredRoot,
                              StructuredNodeKind::Switch)) {
      continue;
    }
    for (GraphNodeId SuccId : Node->Succs) {
      if (Members.count(SuccId)) {
        continue;
      }
      const MutableRegionNode *Succ = Graph.getNode(SuccId);
      if (Succ == nullptr || Succ->Blocks.empty() ||
          !isTerminalBlock(Cfg, Succ->Blocks.front())) {
        continue;
      }
      Edges.push_back({Id, SuccId, Node->TailBlock, Succ->Blocks.front(),
                       VirtualEdgeKind::Break});
    }
  }

  bool Changed = false;
  for (const VirtualEdge &Edge : Edges) {
    Changed |= installVirtualizedEdge(Cfg, LoopRegion, Graph, Tree, Overlay,
                                      Edge, /*RewriteSource=*/false);
  }
  return Changed;
}

bool isSimpleLoopContinueSwitchArm(const StructuredCFG &Cfg,
                                   const MutableRegionGraph &Graph,
                                   const Region &LoopRegion,
                                   GraphNodeId HeadId,
                                   GraphNodeId ArmId) {
  const MutableRegionNode *Arm = Graph.getNode(ArmId);
  if (Arm == nullptr || Arm->ExternalPlaceholder || Arm->Blocks.empty() ||
      Arm->Preds.size() != 1 || Arm->Preds[0] != HeadId ||
      Arm->Succs.size() != 1 || Arm->Succs[0] != HeadId) {
    return false;
  }

  const CFGBlock *Tail = Cfg.getBlock(Arm->TailBlock);
  return Tail != nullptr && Tail->Terminator == TerminatorKind::Fallthrough &&
         Tail->Successors.size() == 1 &&
         Tail->Successors.front() == LoopRegion.Head;
}

NodeId buildLoopSwitchContinueArmBody(const StructuredCFG &Cfg,
                                      const MutableRegionNode &Arm,
                                      StructuredTree &Tree) {
  StructuredNode Body;
  Body.Kind = StructuredNodeKind::Sequence;
  if (Arm.StructuredRoot != InvalidNodeId) {
    Body.Children.push_back(Arm.StructuredRoot);
  } else {
    for (BlockId Block : Arm.Blocks) {
      appendBlockLabel(Block, Body, Tree);
      appendBlockBody(Cfg, Block, Body, Tree);
    }
  }
  Body.Children.push_back(
      Tree.addNode(makeControlTransfer(Arm.TailBlock, VirtualEdgeKind::Continue)));
  return Tree.addNode(std::move(Body));
}

bool isSimpleLoopSwitchSharedLatchArm(const StructuredCFG &Cfg,
                                      const MutableRegionGraph &Graph,
                                      GraphNodeId HeadId,
                                      GraphNodeId LatchId,
                                      GraphNodeId ArmId) {
  const MutableRegionNode *Arm = Graph.getNode(ArmId);
  const MutableRegionNode *Latch = Graph.getNode(LatchId);
  if (Arm == nullptr || Latch == nullptr || Arm->ExternalPlaceholder ||
      Arm->Blocks.empty() || Latch->Blocks.empty() || ArmId == LatchId ||
      Arm->Preds.size() != 1 || Arm->Preds[0] != HeadId ||
      Arm->Succs.size() != 1 || Arm->Succs[0] != LatchId) {
    return false;
  }

  const CFGBlock *Tail = Cfg.getBlock(Arm->TailBlock);
  return Tail != nullptr && Tail->Terminator == TerminatorKind::Fallthrough &&
         Tail->Successors.size() == 1 &&
         Tail->Successors.front() == Latch->Blocks.front();
}

NodeId buildLoopSwitchSharedLatchArmBody(const StructuredCFG &Cfg,
                                         const MutableRegionNode &Arm,
                                         StructuredTree &Tree) {
  StructuredNode Body;
  Body.Kind = StructuredNodeKind::Sequence;
  if (Arm.StructuredRoot != InvalidNodeId) {
    Body.Children.push_back(Arm.StructuredRoot);
  } else {
    for (BlockId Block : Arm.Blocks) {
      appendBlockLabel(Block, Body, Tree);
      appendBlockBody(Cfg, Block, Body, Tree);
    }
  }
  // This break only exits the switch. The shared latch is emitted as the next
  // loop-body node, so the case must not target the loop break block.
  Body.Children.push_back(Tree.addNode(makeBreak()));
  return Tree.addNode(std::move(Body));
}

NodeId buildLoopSwitchCaseBody(const StructuredCFG &Cfg,
                               const MutableRegionGraph &Graph,
                               const Region &LoopRegion,
                               const std::set<GraphNodeId> &CollapsedArms,
                               BlockId Target, StructuredTree &Tree) {
  if (Target == LoopRegion.Head) {
    return Tree.addNode(
        makeControlTransfer(Target, VirtualEdgeKind::Continue));
  }

  GraphNodeId TargetId = Graph.getNodeForBlock(Target);
  if (CollapsedArms.count(TargetId) != 0) {
    const MutableRegionNode *Arm = Graph.getNode(TargetId);
    if (Arm != nullptr) {
      return buildLoopSwitchContinueArmBody(Cfg, *Arm, Tree);
    }
  }

  return Tree.addNode(makeControlTransfer(
      Target, classifyNaturalLoopExitInsideSwitch(Cfg, LoopRegion, Target)));
}

NodeId buildLoopSwitchSharedLatchCaseBody(
    const StructuredCFG &Cfg, const MutableRegionGraph &Graph,
    GraphNodeId LatchId, const std::set<GraphNodeId> &CollapsedArms,
    BlockId Target, StructuredTree &Tree) {
  GraphNodeId TargetId = Graph.getNodeForBlock(Target);
  if (TargetId == LatchId) {
    return Tree.addNode(makeBreak());
  }

  if (CollapsedArms.count(TargetId) != 0) {
    const MutableRegionNode *Arm = Graph.getNode(TargetId);
    if (Arm != nullptr) {
      return buildLoopSwitchSharedLatchArmBody(Cfg, *Arm, Tree);
    }
  }

  if (NodeId TerminalBody = buildTerminalBlockBody(Cfg, Target, Tree);
      TerminalBody != InvalidNodeId) {
    return TerminalBody;
  }

  return InvalidNodeId;
}

bool reduceLoopHeaderSwitchSharedLatchArms(
    const StructuredCFG &Cfg, const Region &LoopRegion,
    const std::set<GraphNodeId> &MemberSet, GraphNodeId HeadId,
    MutableRegionGraph &Graph, StructuredTree &Tree, RegionOverlay *Overlay) {
  const MutableRegionNode *Head = Graph.getNode(HeadId);
  if (Head == nullptr || Head->Blocks.empty() ||
      Head->Blocks.front() != LoopRegion.Head ||
      Head->StructuredRoot != InvalidNodeId ||
      LoopRegion.Latch == InvalidBlockId) {
    return false;
  }

  GraphNodeId LatchId = Graph.getNodeForBlock(LoopRegion.Latch);
  if (LatchId == InvalidGraphNodeId || LatchId == HeadId ||
      MemberSet.count(LatchId) == 0) {
    return false;
  }

  const CFGBlock *Tail = Cfg.getBlock(Head->TailBlock);
  if (Tail == nullptr || Tail->Terminator != TerminatorKind::Switch ||
      Tail->Successors.empty()) {
    return false;
  }

  std::set<GraphNodeId> CollapsedArms;
  bool Valid = true;
  auto CheckTarget = [&](BlockId Target) {
    GraphNodeId TargetId = Graph.getNodeForBlock(Target);
    if (TargetId == LatchId) {
      return;
    }
    if (TargetId != InvalidGraphNodeId &&
        MemberSet.count(TargetId) != 0 &&
        isSimpleLoopSwitchSharedLatchArm(Cfg, Graph, HeadId, LatchId,
                                         TargetId)) {
      CollapsedArms.insert(TargetId);
      return;
    }
    if (isTerminalBlock(Cfg, Target)) {
      return;
    }
    Valid = false;
  };

  for (BlockId Succ : Tail->Successors) {
    CheckTarget(Succ);
  }
  for (const SwitchCase &Case : Tail->Cases) {
    CheckTarget(Case.Target);
  }
  if (!Valid || CollapsedArms.empty()) {
    return false;
  }

  StructuredNode Sequence;
  Sequence.Kind = StructuredNodeKind::Sequence;
  for (BlockId Block : Head->Blocks) {
    appendBlockLabel(Block, Sequence, Tree);
    appendBlockBody(Cfg, Block, Sequence, Tree);
  }

  StructuredNode SwitchNode;
  SwitchNode.Kind = StructuredNodeKind::Switch;
  SwitchNode.Block = Tail->Id;
  SwitchNode.Condition = Tail->Condition;
  if (!Tail->Successors.empty()) {
    SwitchNode.DefaultTarget = Tail->Successors.front();
  }
  // Reuse one body NodeId per shared target (see reduceSwitchOnce):
  // rendering the same arm body under several case labels would
  // duplicate its `structured_block_*` labels.
  std::map<BlockId, NodeId> CaseBodyByTarget;
  auto GetCaseBody = [&](BlockId Target) {
    auto It = CaseBodyByTarget.find(Target);
    if (It != CaseBodyByTarget.end()) {
      return It->second;
    }
    NodeId Body = buildLoopSwitchSharedLatchCaseBody(
        Cfg, Graph, LatchId, CollapsedArms, Target, Tree);
    if (Body != InvalidNodeId) {
      CaseBodyByTarget.emplace(Target, Body);
    }
    return Body;
  };
  SwitchNode.Default = GetCaseBody(Tail->Successors.front());
  if (SwitchNode.Default == InvalidNodeId) {
    return false;
  }
  for (const SwitchCase &Case : Tail->Cases) {
    NodeId CaseBody = GetCaseBody(Case.Target);
    if (CaseBody == InvalidNodeId) {
      return false;
    }
    SwitchNode.StructuredCases.push_back({Case.Value, Case.Target, CaseBody});
  }
  Sequence.Children.push_back(Tree.addNode(std::move(SwitchNode)));

  std::vector<GraphNodeId> Members = {HeadId};
  Members.insert(Members.end(), CollapsedArms.begin(), CollapsedArms.end());
  collapseNodesAndSyncOverlay(Cfg, Graph, Overlay, Members, LoopRegion.Head,
                              Tree.addNode(std::move(Sequence)),
                              /*SelfLoop=*/true,
                              /*DropRefinementMarks=*/false);
  return true;
}

bool reduceLoopHeaderSwitchContinueArms(
    const StructuredCFG &Cfg, const Region &LoopRegion,
    const std::set<GraphNodeId> &MemberSet, GraphNodeId HeadId,
    MutableRegionGraph &Graph, StructuredTree &Tree, RegionOverlay *Overlay) {
  const MutableRegionNode *Head = Graph.getNode(HeadId);
  if (Head == nullptr || Head->Blocks.empty() ||
      Head->Blocks.front() != LoopRegion.Head ||
      Head->StructuredRoot != InvalidNodeId) {
    return false;
  }

  const CFGBlock *Tail = Cfg.getBlock(Head->TailBlock);
  if (Tail == nullptr || Tail->Terminator != TerminatorKind::Switch ||
      Tail->Successors.empty()) {
    return false;
  }

  std::set<GraphNodeId> CollapsedArms;
  auto TryCollectArm = [&](BlockId Target) {
    GraphNodeId TargetId = Graph.getNodeForBlock(Target);
    if (TargetId == InvalidGraphNodeId || TargetId == HeadId ||
        MemberSet.count(TargetId) == 0) {
      return;
    }
    if (isSimpleLoopContinueSwitchArm(Cfg, Graph, LoopRegion, HeadId,
                                      TargetId)) {
      CollapsedArms.insert(TargetId);
    }
  };

  for (BlockId Succ : Tail->Successors) {
    TryCollectArm(Succ);
  }
  for (const SwitchCase &Case : Tail->Cases) {
    TryCollectArm(Case.Target);
  }

  if (CollapsedArms.empty()) {
    return false;
  }

  StructuredNode Sequence;
  Sequence.Kind = StructuredNodeKind::Sequence;
  for (BlockId Block : Head->Blocks) {
    appendBlockLabel(Block, Sequence, Tree);
    appendBlockBody(Cfg, Block, Sequence, Tree);
  }

  StructuredNode SwitchNode;
  SwitchNode.Kind = StructuredNodeKind::Switch;
  SwitchNode.Block = Tail->Id;
  SwitchNode.Condition = Tail->Condition;
  if (!Tail->Successors.empty()) {
    SwitchNode.DefaultTarget = Tail->Successors.front();
  }
  // Reuse one body NodeId per shared target (see reduceSwitchOnce):
  // rendering the same arm body under several case labels would
  // duplicate its `structured_block_*` labels.
  std::map<BlockId, NodeId> CaseBodyByTarget;
  auto GetCaseBody = [&](BlockId Target) {
    auto It = CaseBodyByTarget.find(Target);
    if (It != CaseBodyByTarget.end()) {
      return It->second;
    }
    NodeId Body = buildLoopSwitchCaseBody(Cfg, Graph, LoopRegion,
                                          CollapsedArms, Target, Tree);
    CaseBodyByTarget.emplace(Target, Body);
    return Body;
  };
  SwitchNode.Default = GetCaseBody(Tail->Successors.front());
  for (const SwitchCase &Case : Tail->Cases) {
    SwitchNode.StructuredCases.push_back(
        {Case.Value, Case.Target, GetCaseBody(Case.Target)});
  }
  Sequence.Children.push_back(Tree.addNode(std::move(SwitchNode)));

  std::vector<GraphNodeId> Members = {HeadId};
  Members.insert(Members.end(), CollapsedArms.begin(), CollapsedArms.end());
  collapseNodesAndSyncOverlay(Cfg, Graph, Overlay, Members, LoopRegion.Head,
                              Tree.addNode(std::move(Sequence)),
                              /*SelfLoop=*/true,
                              /*DropRefinementMarks=*/false);
  return true;
}

bool wouldDetachAllPredecessorsOfNonFollowSuccessor(
    const StructuredCFG &Cfg, const MutableRegionGraph &Graph,
    const std::set<GraphNodeId> &Members, BlockId FollowBlock,
    bool AllowExternalPlaceholderTargets) {
  std::map<GraphNodeId, unsigned> RemovedPredsByTarget;
  for (GraphNodeId Id : Members) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    if (Node == nullptr) {
      continue;
    }
    for (GraphNodeId SuccId : Node->Succs) {
      if (Members.count(SuccId)) {
        continue;
      }
      const MutableRegionNode *Succ = Graph.getNode(SuccId);
      if (Succ == nullptr || Succ->Blocks.empty() ||
          Succ->Blocks.front() == FollowBlock) {
        continue;
      }
      ++RemovedPredsByTarget[SuccId];
    }
  }

  for (const auto &Entry : RemovedPredsByTarget) {
    const MutableRegionNode *Target = Graph.getNode(Entry.first);
    if (Target != nullptr && !Target->Blocks.empty() &&
        isTerminalBlock(Cfg, Target->Blocks.front())) {
      continue;
    }
    // A child natural-loop region observes the parent's blocks as external
    // placeholders.  When the loop head forms a structured while, its
    // non-follow exit is explicitly virtualized as a break/goto into that
    // parent-owned block; removing the view-local edge does not orphan the
    // real block.  Rejecting the refinement here would leave the loop to the
    // fallback virtualizer, which can split the loop head out of the loop.
    if (AllowExternalPlaceholderTargets && Target != nullptr &&
        Target->ExternalPlaceholder) {
      continue;
    }
    if (Target != nullptr && Target->Preds.size() == Entry.second) {
      return true;
    }
  }
  return false;
}

bool virtualizeExtraContinueEdges(const StructuredCFG &Cfg,
                                  const Region &LoopRegion,
                                  const std::set<GraphNodeId> &Members,
                                  GraphNodeId HeadId,
                                  const MutableRegionGraphAnalysis &Analysis,
                                  MutableRegionGraph &Graph,
                                  StructuredTree &Tree,
                                  RegionOverlay *Overlay) {
  std::vector<GraphNodeId> ContinueSources;
  for (GraphNodeId Id : Members) {
    if (Id != HeadId && Graph.hasEdge(Id, HeadId)) {
      ContinueSources.push_back(Id);
    }
  }
  if (ContinueSources.size() <= 1) {
    return false;
  }

  std::sort(ContinueSources.begin(), ContinueSources.end(),
            [&](GraphNodeId A, GraphNodeId B) {
              unsigned AOrder = Analysis.NodeOrder.count(A) == 0
                                    ? 0
                                    : Analysis.NodeOrder.at(A);
              unsigned BOrder = Analysis.NodeOrder.count(B) == 0
                                    ? 0
                                    : Analysis.NodeOrder.at(B);
              if (AOrder != BOrder) {
                return AOrder < BOrder;
              }
              const MutableRegionNode *ANode = Graph.getNode(A);
              const MutableRegionNode *BNode = Graph.getNode(B);
              BlockId ABlock = (ANode == nullptr || ANode->Blocks.empty())
                                   ? InvalidBlockId
                                   : ANode->Blocks.front();
              BlockId BBlock = (BNode == nullptr || BNode->Blocks.empty())
                                   ? InvalidBlockId
                                   : BNode->Blocks.front();
              return ABlock < BBlock;
            });
  ContinueSources.pop_back();

  bool Changed = false;
  for (GraphNodeId SourceId : ContinueSources) {
    const MutableRegionNode *Source = Graph.getNode(SourceId);
    const MutableRegionNode *Head = Graph.getNode(HeadId);
    if (Source == nullptr || Head == nullptr || Head->Blocks.empty()) {
      continue;
    }
    VirtualEdge Edge{SourceId, HeadId, Source->TailBlock, Head->Blocks.front(),
                     VirtualEdgeKind::Continue};
    Changed |= installVirtualizedEdge(
        Cfg, LoopRegion, Graph, Tree, Overlay, Edge,
        /*RewriteSource=*/!sourceContainsStructuredSwitch(*Source, Tree));
  }
  return Changed;
}

bool makeGraphWhileLoop(const StructuredCFG &Cfg,
                        const MutableRegionGraph &Graph,
                        const std::vector<GraphNodeId> &Members,
                        const std::set<GraphNodeId> &MemberSet,
                        const Region &LoopRegion, GraphNodeId HeadId,
                        StructuredTree &Tree, StructuredNode &LoopNode) {
  const MutableRegionNode *Head = Graph.getNode(HeadId);
  if (Head == nullptr || Head->Blocks.empty() ||
      LoopRegion.Successors.size() != 1) {
    return false;
  }

  const CFGBlock *HeadBlock = Cfg.getBlock(Head->Blocks.back());
  if (HeadBlock == nullptr || HeadBlock->Terminator != TerminatorKind::Branch ||
      !HeadBlock->Statements.empty() || HeadBlock->Successors.size() != 2) {
    return false;
  }
  for (BlockId PrefixBlock : std::vector<BlockId>(Head->Blocks.begin(),
                                                  Head->Blocks.end() - 1)) {
    const CFGBlock *Block = Cfg.getBlock(PrefixBlock);
    if (Block == nullptr || !Block->Statements.empty()) {
      return false;
    }
  }

  GraphNodeId TrueId = Graph.getNodeForBlock(HeadBlock->Successors[0]);
  GraphNodeId FalseId = Graph.getNodeForBlock(HeadBlock->Successors[1]);
  bool TrueInLoop = MemberSet.count(TrueId) != 0;
  bool FalseInLoop = MemberSet.count(FalseId) != 0;
  if (TrueInLoop == FalseInLoop) {
    return false;
  }

  BlockId ExitBlock = TrueInLoop ? HeadBlock->Successors[1]
                                 : HeadBlock->Successors[0];
  if (ExitBlock != LoopRegion.Successors.front()) {
    return false;
  }

  StructuredNode Body;
  Body.Kind = StructuredNodeKind::Sequence;
  static const std::vector<VirtualEdge> EmptyVirtualEdges;
  for (GraphNodeId Id : Members) {
    if (Id == HeadId) {
      continue;
    }
    const MutableRegionNode *Node = Graph.getNode(Id);
    if (Node != nullptr) {
      appendFallbackNode(Cfg, Graph, *Node, EmptyVirtualEdges, LoopRegion,
                         Body, Tree);
    }
  }

  LoopNode.Kind = StructuredNodeKind::While;
  LoopNode.Block = HeadBlock->Id;
  LoopNode.BreakTarget = ExitBlock;
  LoopNode.Condition = HeadBlock->Condition;
  LoopNode.ConditionNegated = !TrueInLoop;
  LoopNode.Body = Tree.addNode(std::move(Body));
  return true;
}

bool makeGraphDoWhileLoop(const StructuredCFG &Cfg,
                          const MutableRegionGraph &Graph,
                          const std::vector<GraphNodeId> &Members,
                          const Region &LoopRegion, GraphNodeId HeadId,
                          StructuredTree &Tree, StructuredNode &LoopNode) {
  if (LoopRegion.Latch == InvalidBlockId ||
      LoopRegion.Successors.size() != 1) {
    return false;
  }

  GraphNodeId LatchId = Graph.getNodeForBlock(LoopRegion.Latch);
  const MutableRegionNode *Latch = Graph.getNode(LatchId);
  const MutableRegionNode *Head = Graph.getNode(HeadId);
  if (Latch == nullptr || Head == nullptr || Head->Blocks.empty()) {
    return false;
  }

  const CFGBlock *LatchBlock = Cfg.getBlock(Latch->Blocks.back());
  if (LatchBlock == nullptr ||
      LatchBlock->Terminator != TerminatorKind::Branch ||
      LatchBlock->Successors.size() != 2) {
    return false;
  }

  bool TrueIsHead = LatchBlock->Successors[0] == Head->Blocks.front();
  bool FalseIsHead = LatchBlock->Successors[1] == Head->Blocks.front();
  if (TrueIsHead == FalseIsHead) {
    return false;
  }
  BlockId ExitBlock =
      TrueIsHead ? LatchBlock->Successors[1] : LatchBlock->Successors[0];
  if (std::find(LoopRegion.Blocks.begin(), LoopRegion.Blocks.end(),
                ExitBlock) != LoopRegion.Blocks.end()) {
    return false;
  }
  if (ExitBlock != LoopRegion.Successors.front()) {
    return false;
  }

  StructuredNode Body;
  Body.Kind = StructuredNodeKind::Sequence;
  static const std::vector<VirtualEdge> EmptyVirtualEdges;
  std::vector<GraphNodeId> OrderedMembers = Members;
  auto LatchIt = std::find(OrderedMembers.begin(), OrderedMembers.end(),
                           LatchId);
  if (LatchIt != OrderedMembers.end()) {
    OrderedMembers.erase(LatchIt);
    OrderedMembers.push_back(LatchId);
  }
  for (GraphNodeId Id : OrderedMembers) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    if (Node != nullptr) {
      // The latch branch is rendered as the do-while condition; omitting its
      // fallback If avoids emitting a duplicate `if (cond) break; else
      // continue;` at the end of the loop body.
      appendFallbackNode(Cfg, Graph, *Node, EmptyVirtualEdges, LoopRegion,
                         Body, Tree, Id == LatchId);
    }
  }

  LoopNode.Kind = StructuredNodeKind::DoWhile;
  LoopNode.Block = LatchBlock->Id;
  LoopNode.BreakTarget = ExitBlock;
  LoopNode.Condition = LatchBlock->Condition;
  LoopNode.ConditionNegated = !TrueIsHead;
  dropGotoIntoFollowingNode(Body, Tree);
  LoopNode.Body = Tree.addNode(std::move(Body));
  return true;
}

StructuredNode makeGraphInfiniteLoop(const StructuredCFG &Cfg,
                                     const MutableRegionGraph &Graph,
                                     const std::vector<GraphNodeId> &Members,
                                     const Region &LoopRegion,
                                     StructuredTree &Tree) {
  StructuredNode Body;
  Body.Kind = StructuredNodeKind::Sequence;
  static const std::vector<VirtualEdge> EmptyVirtualEdges;
  for (GraphNodeId Id : Members) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    if (Node != nullptr) {
      appendFallbackNode(Cfg, Graph, *Node, EmptyVirtualEdges, LoopRegion,
                         Body, Tree);
    }
  }

  StructuredNode LoopNode;
  LoopNode.Kind = StructuredNodeKind::InfiniteLoop;
  LoopNode.Block = LoopRegion.Head;
  if (LoopRegion.Successors.size() == 1) {
    LoopNode.BreakTarget = LoopRegion.Successors.front();
  }
  LoopNode.Body = Tree.addNode(std::move(Body));
  return LoopNode;
}

bool reduceGraphNaturalLoopOnce(const StructuredCFG &Cfg, const Region &R,
                                MutableRegionGraph &Graph,
                                StructuredTree &Tree, RegionOverlay *Overlay) {
  MutableRegionGraphAnalysis Analysis = Graph.analyze();
  bool HasSwitchTerminator = regionContainsSwitchTerminator(Cfg, R);
  for (GraphNodeId HeadId : Graph.activeNodes()) {
    const MutableRegionNode *Head = Graph.getNode(HeadId);
    if (Head == nullptr || Head->ExternalPlaceholder || Head->Blocks.empty()) {
      continue;
    }
    if (R.Kind == RegionKind::NaturalLoop && Head->Blocks.front() != R.Head &&
        !HasSwitchTerminator) {
      // Child loops have already been handled by the overlay recursion. Inside
      // a non-switch natural-loop region, reducing a different head can invert
      // the parent loop and hide the real latch body.
      continue;
    }

    std::set<GraphNodeId> MemberSet;
    BlockId LatchBlock = InvalidBlockId;
    unsigned BackEdgeCount = 0;
    for (GraphNodeId LatchId : Head->Preds) {
      if (!Graph.hasEdge(LatchId, HeadId)) {
        continue;
      }

      std::set<GraphNodeId> BackEdgeMembers;
      if (!collectNaturalLoopMembers(Graph, Analysis, HeadId, LatchId,
                                     BackEdgeMembers)) {
        continue;
      }
      MemberSet.insert(BackEdgeMembers.begin(), BackEdgeMembers.end());
      ++BackEdgeCount;

      const MutableRegionNode *Latch = Graph.getNode(LatchId);
      if (Latch != nullptr && !Latch->Blocks.empty()) {
        LatchBlock = Latch->Blocks.back();
      }
    }
    // H1-a may have absorbed loop-private terminal blocks (Unreachable /
    // empty-Fallthrough leaves and their private prep chain) into this
    // natural-loop region.  Those nodes are not part of the graph cycle, so
    // collectNaturalLoopMembers leaves them outside MemberSet.  If they stay
    // outside, their incoming edges look like loop exits, chooseNaturalLoopSuccessor
    // can select a terminal member as the loop's follow/break target, and the
    // terminal nodes are emitted outside the reduced loop node.  Pull the
    // private terminal DAG into MemberSet so it is rendered inside the loop
    // body and never mistaken for the loop exit.
    if (R.Kind == RegionKind::NaturalLoop) {
      auto IsContainedInRegion = [&](const MutableRegionNode &Node) {
        if (Node.Blocks.empty()) {
          return false;
        }
        for (BlockId Block : Node.Blocks) {
          if (std::find(R.Blocks.begin(), R.Blocks.end(), Block) ==
              R.Blocks.end()) {
            return false;
          }
        }
        return true;
      };
      auto IsLoopPrivateTerminalLeaf = [&](const MutableRegionNode &Node) {
        if (!Node.Succs.empty() || !Node.ExternalSuccs.empty() ||
            Node.Blocks.empty()) {
          return false;
        }
        llvm::SmallDenseSet<BlockId> NodeBlockSet;
        for (BlockId Id : Node.Blocks) {
          NodeBlockSet.insert(Id);
        }
        for (BlockId Id : Node.Blocks) {
          const CFGBlock *Block = Cfg.getBlock(Id);
          if (Block == nullptr) {
            return false;
          }
          // A multi-block subregion (for example a collapsed prep -> revert
          // chain) may have internal edges.  Only blocks with no successor
          // inside this node are leaves; those must be real CFG leaves with
          // Unreachable/empty-Fallthrough terminators.
          bool HasInternalSuccessor = false;
          for (BlockId Succ : Block->Successors) {
            if (NodeBlockSet.count(Succ) != 0) {
              HasInternalSuccessor = true;
              break;
            }
          }
          if (HasInternalSuccessor) {
            continue;
          }
          if (!Block->Successors.empty()) {
            return false;
          }
          switch (Block->Terminator) {
          case TerminatorKind::Unreachable:
          case TerminatorKind::Fallthrough:
            break;
          default:
            return false;
          }
        }
        return true;
      };
      std::set<GraphNodeId> Candidates;
      for (GraphNodeId Id : Graph.activeNodes()) {
        const MutableRegionNode *Node = Graph.getNode(Id);
        if (Node == nullptr || Node->ExternalPlaceholder ||
            !Node->ExternalSuccs.empty() ||
            MemberSet.count(Id) != 0 || !IsContainedInRegion(*Node)) {
          continue;
        }
        Candidates.insert(Id);
      }
      std::set<GraphNodeId> PrivateTerminals;
      bool Changed = true;
      while (Changed) {
        Changed = false;
        for (GraphNodeId Id : Candidates) {
          if (PrivateTerminals.count(Id) != 0) {
            continue;
          }
          const MutableRegionNode *Node = Graph.getNode(Id);
          if (Node == nullptr || !Node->ExternalSuccs.empty()) {
            continue;
          }
          bool PredsOk = !Node->Preds.empty();
          for (GraphNodeId Pred : Node->Preds) {
            if (MemberSet.count(Pred) == 0 &&
                PrivateTerminals.count(Pred) == 0) {
              PredsOk = false;
              break;
            }
          }
          if (!PredsOk) {
            continue;
          }
          bool SuccsOk = true;
          if (Node->Succs.empty()) {
            SuccsOk = IsLoopPrivateTerminalLeaf(*Node);
          } else {
            for (GraphNodeId Succ : Node->Succs) {
              if (PrivateTerminals.count(Succ) == 0) {
                SuccsOk = false;
                break;
              }
            }
          }
          if (SuccsOk) {
            PrivateTerminals.insert(Id);
            Changed = true;
          }
        }
      }
      MemberSet.insert(PrivateTerminals.begin(), PrivateTerminals.end());
    }
    if (MemberSet.size() <= 1) {
      continue;
    }

    std::vector<BlockId> Successors =
        collectNaturalLoopSuccessors(Graph, MemberSet);
    BlockId WhileFollowBlock =
        findGraphWhileSuccessor(Cfg, Graph, MemberSet, HeadId);
    BlockId DoWhileFollowBlock =
        BackEdgeCount == 1
            ? findGraphDoWhileSuccessor(Cfg, Graph, MemberSet, LatchBlock,
                                        HeadId)
            : InvalidBlockId;
    if (isBlockInGraphMembers(Graph, MemberSet, WhileFollowBlock)) {
      WhileFollowBlock = InvalidBlockId;
    }
    if (isBlockInGraphMembers(Graph, MemberSet, DoWhileFollowBlock)) {
      DoWhileFollowBlock = InvalidBlockId;
    }
    bool PreferDoWhile = WhileFollowBlock == InvalidBlockId &&
                         DoWhileFollowBlock != InvalidBlockId;

    BlockId FollowBlock = PreferDoWhile ? DoWhileFollowBlock : WhileFollowBlock;
    if (FollowBlock == InvalidBlockId) {
      FollowBlock = chooseNaturalLoopSuccessor(Graph, MemberSet, Successors);
    }
    if (isBlockInGraphMembers(Graph, MemberSet, FollowBlock)) {
      FollowBlock = InvalidBlockId;
    }

    Region LoopRegion;
    LoopRegion.Kind = RegionKind::NaturalLoop;
    LoopRegion.Head = Head->Blocks.front();
    LoopRegion.Latch = LatchBlock;
    if (FollowBlock != InvalidBlockId) {
      LoopRegion.Follow = FollowBlock;
      LoopRegion.Successors = {FollowBlock};
    }

    std::vector<GraphNodeId> Members(MemberSet.begin(), MemberSet.end());
    std::sort(Members.begin(), Members.end(), [&](GraphNodeId A,
                                                  GraphNodeId B) {
      const MutableRegionNode *ANode = Graph.getNode(A);
      const MutableRegionNode *BNode = Graph.getNode(B);
      BlockId ABlock = (ANode == nullptr || ANode->Blocks.empty())
                           ? InvalidBlockId
                           : ANode->Blocks.front();
      BlockId BBlock = (BNode == nullptr || BNode->Blocks.empty())
                           ? InvalidBlockId
                           : BNode->Blocks.front();
      return ABlock < BBlock;
    });
    for (GraphNodeId Id : Members) {
      const MutableRegionNode *Node = Graph.getNode(Id);
      if (Node != nullptr) {
        LoopRegion.Blocks.insert(LoopRegion.Blocks.end(),
                                 Node->Blocks.begin(), Node->Blocks.end());
      }
    }

    if (reduceLoopHeaderSwitchContinueArms(Cfg, LoopRegion, MemberSet, HeadId,
                                           Graph, Tree, Overlay)) {
      return true;
    }
    if (reduceLoopHeaderSwitchSharedLatchArms(Cfg, LoopRegion, MemberSet,
                                              HeadId, Graph, Tree, Overlay)) {
      return true;
    }

    const bool AllowExternalPlaceholderTargets =
        WhileFollowBlock != InvalidBlockId;
    if (Successors.size() > 1 &&
        wouldDetachAllPredecessorsOfNonFollowSuccessor(
            Cfg, Graph, MemberSet, FollowBlock,
            AllowExternalPlaceholderTargets)) {
      continue;
    }

    std::size_t ReductionCheckpoint = Graph.checkpoint();
    std::size_t OverlayReductionCheckpoint =
        Overlay == nullptr ? 0 : Overlay->manager()->checkpoint();

    rewriteLoopSuccessorExits(Cfg, LoopRegion, MemberSet, FollowBlock, HeadId,
                              Graph, Tree, Overlay);

    bool AllNonFollowExitsVirtualized = true;
    if (Successors.size() > 1) {
      AllNonFollowExitsVirtualized =
          virtualizeNonFollowLoopExits(Cfg, LoopRegion, MemberSet, FollowBlock,
                                       Graph, Tree, Overlay)
              .AllVirtualized;
    }
    if (AllowExternalPlaceholderTargets && !AllNonFollowExitsVirtualized) {
      Graph.rollback(ReductionCheckpoint);
      Graph.commit(ReductionCheckpoint);
      if (Overlay != nullptr) {
        Overlay->manager()->rollback(OverlayReductionCheckpoint);
        Overlay->manager()->commit(OverlayReductionCheckpoint);
      }
      continue;
    }
    Graph.commit(ReductionCheckpoint);
    if (Overlay != nullptr) {
      Overlay->manager()->commit(OverlayReductionCheckpoint);
    }
    virtualizeTerminalSwitchLoopExits(Cfg, LoopRegion, MemberSet, Graph, Tree,
                                      Overlay);
    virtualizeExtraContinueEdges(Cfg, LoopRegion, MemberSet, HeadId, Analysis,
                                 Graph, Tree, Overlay);

    StructuredNode LoopNode;
    bool CanTryDoWhile =
        PreferDoWhile ||
        (Successors.size() <= 1 && DoWhileFollowBlock != InvalidBlockId);
    if ((!PreferDoWhile &&
         makeGraphWhileLoop(Cfg, Graph, Members, MemberSet, LoopRegion, HeadId,
                            Tree, LoopNode)) ||
        (CanTryDoWhile &&
         makeGraphDoWhileLoop(Cfg, Graph, Members, LoopRegion, HeadId, Tree,
                              LoopNode))) {
      // LoopNode was filled by one of the schema builders.
    } else {
      LoopNode = makeGraphInfiniteLoop(Cfg, Graph, Members, LoopRegion, Tree);
    }
    BlockId LoopTailBlock = LoopRegion.Latch != InvalidBlockId
                                ? LoopRegion.Latch
                                : LoopRegion.Head;
    collapseNodesAndSyncOverlay(
        Cfg, Graph, Overlay, Members, LoopRegion.Head,
        Tree.addNode(std::move(LoopNode)),
        /*SelfLoop=*/true, /*DropRefinementMarks=*/true,
        /*AbsorbedSuccessor=*/std::nullopt, LoopTailBlock);
    return true;
  }
  return false;
}

bool reduceNaturalLoopFallbackOnce(const StructuredCFG &Cfg,
                                   const RegionTree &Regions,
                                   const Region &Parent,
                                   MutableRegionGraph &Graph,
                                   StructuredTree &Tree,
                                   RegionOverlay *Overlay) {
  if (Parent.Kind != RegionKind::Root) {
    return false;
  }

  for (RegionId ChildId : Parent.Children) {
    const Region *Loop = Regions.getRegion(ChildId);
    if (Loop == nullptr || Loop->Kind != RegionKind::NaturalLoop ||
        regionAlreadyStructured(Graph, *Loop, Tree)) {
      continue;
    }

    std::vector<GraphNodeId> Members;
    for (GraphNodeId Id : Graph.activeNodes()) {
      const MutableRegionNode *Node = Graph.getNode(Id);
      if (Node == nullptr || !nodeIntersectsRegion(*Node, *Loop)) {
        continue;
      }
      if (!nodeContainedByRegion(*Node, *Loop)) {
        continue;
      }
      Members.push_back(Id);
    }
    if (Members.empty()) {
      continue;
    }

    std::sort(Members.begin(), Members.end(),
              [&](GraphNodeId A, GraphNodeId B) {
                const MutableRegionNode *ANode = Graph.getNode(A);
                const MutableRegionNode *BNode = Graph.getNode(B);
                BlockId ABlock = (ANode == nullptr || ANode->Blocks.empty())
                                     ? InvalidBlockId
                                     : ANode->Blocks.front();
                BlockId BBlock = (BNode == nullptr || BNode->Blocks.empty())
                                     ? InvalidBlockId
                                     : BNode->Blocks.front();
                return ABlock < BBlock;
              });

    StructuredNode Body;
    Body.Kind = StructuredNodeKind::Sequence;
    static const std::vector<VirtualEdge> EmptyVirtualEdges;
    for (GraphNodeId Id : Members) {
      const MutableRegionNode *Node = Graph.getNode(Id);
      if (Node != nullptr) {
        appendFallbackNode(Cfg, Graph, *Node, EmptyVirtualEdges, *Loop, Body,
                           Tree);
      }
    }

    StructuredNode LoopNode;
    LoopNode.Kind = StructuredNodeKind::InfiniteLoop;
    LoopNode.Block = Loop->Head;
    if (Loop->Successors.size() == 1) {
      LoopNode.BreakTarget = Loop->Successors.front();
    }
    LoopNode.Body = Tree.addNode(std::move(Body));
    collapseNodesAndSyncOverlay(Cfg, Graph, Overlay, Members, Loop->Head,
                                Tree.addNode(std::move(LoopNode)),
                                /*SelfLoop=*/true,
                                /*DropRefinementMarks=*/true);
    return true;
  }
  return false;
}

void collectGotoTargetsAndLabelBlocksImpl(
    const StructuredTree &Tree, NodeId Id, std::set<NodeId> &Visited,
    std::set<BlockId> &GotoTargets, std::set<BlockId> &LabelBlocks) {
  if (Id == InvalidNodeId || !Visited.insert(Id).second) {
    return;
  }
  const StructuredNode *Node = Tree.getNode(Id);
  if (Node == nullptr) {
    return;
  }
  if (Node->Kind == StructuredNodeKind::Goto &&
      Node->Target != InvalidBlockId) {
    GotoTargets.insert(Node->Target);
  } else if (Node->Kind == StructuredNodeKind::Label &&
             Node->Block != InvalidBlockId) {
    LabelBlocks.insert(Node->Block);
  }
  for (NodeId Child : Node->Children) {
    collectGotoTargetsAndLabelBlocksImpl(Tree, Child, Visited, GotoTargets,
                                         LabelBlocks);
  }
  for (const StructuredSwitchCase &Case : Node->StructuredCases) {
    collectGotoTargetsAndLabelBlocksImpl(Tree, Case.Body, Visited,
                                         GotoTargets, LabelBlocks);
  }
  collectGotoTargetsAndLabelBlocksImpl(Tree, Node->Then, Visited, GotoTargets,
                                       LabelBlocks);
  collectGotoTargetsAndLabelBlocksImpl(Tree, Node->Else, Visited, GotoTargets,
                                       LabelBlocks);
  collectGotoTargetsAndLabelBlocksImpl(Tree, Node->Body, Visited, GotoTargets,
                                       LabelBlocks);
  collectGotoTargetsAndLabelBlocksImpl(Tree, Node->Default, Visited,
                                       GotoTargets, LabelBlocks);
}

bool isLabelHostNode(const StructuredNode &Node) {
  return Node.Block != InvalidBlockId &&
         (Node.Kind == StructuredNodeKind::BasicBlock ||
          Node.Kind == StructuredNodeKind::If ||
          Node.Kind == StructuredNodeKind::Switch ||
          Node.Kind == StructuredNodeKind::While ||
          Node.Kind == StructuredNodeKind::InfiniteLoop);
}

NodeId ensureTargetedBlockLabelsImpl(
    StructuredTree &Tree, NodeId Id, const std::set<BlockId> &MissingTargets,
    std::set<BlockId> &Placed, std::map<NodeId, NodeId> &Memo) {
  if (Id == InvalidNodeId) {
    return Id;
  }
  auto MemoIt = Memo.find(Id);
  if (MemoIt != Memo.end()) {
    return MemoIt->second;
  }
  const StructuredNode *Existing = Tree.getNode(Id);
  if (Existing == nullptr) {
    return Id;
  }
  StructuredNode Copy = *Existing;
  const BlockId CopyBlock = Copy.Block;
  bool Changed = false;
  auto RewriteSlot = [&](NodeId &Slot) {
    if (Slot == InvalidNodeId) {
      return;
    }
    NodeId NewSlot = ensureTargetedBlockLabelsImpl(
        Tree, Slot, MissingTargets, Placed, Memo);
    if (NewSlot != Slot) {
      Slot = NewSlot;
      Changed = true;
    }
  };
  for (NodeId &Child : Copy.Children) {
    RewriteSlot(Child);
  }
  for (StructuredSwitchCase &Case : Copy.StructuredCases) {
    RewriteSlot(Case.Body);
  }
  RewriteSlot(Copy.Then);
  RewriteSlot(Copy.Else);
  RewriteSlot(Copy.Body);
  RewriteSlot(Copy.Default);

  // A do-while's Block is the latch/condition block.  Targeting it must jump
  // to the end of the body so the condition is evaluated without re-running
  // the body, matching renderDoWhile's placement.  Wait until children have
  // been visited so an existing block host inside Body claims the label first.
  if (Copy.Kind == StructuredNodeKind::DoWhile &&
      Copy.Block != InvalidBlockId &&
      MissingTargets.count(Copy.Block) != 0 &&
      Placed.insert(Copy.Block).second) {
    StructuredNode Label;
    Label.Kind = StructuredNodeKind::Label;
    Label.Block = Copy.Block;
    NodeId LabelId = Tree.addNode(std::move(Label));
    if (Copy.Body == InvalidNodeId) {
      Copy.Body = LabelId;
    } else {
      StructuredNode Sequence;
      Sequence.Kind = StructuredNodeKind::Sequence;
      Sequence.Children = {Copy.Body, LabelId};
      Copy.Body = Tree.addNode(std::move(Sequence));
    }
    Changed = true;
  }

  const bool WrapSelf =
      isLabelHostNode(Copy) && Copy.Block != InvalidBlockId &&
      MissingTargets.count(Copy.Block) != 0 &&
      Placed.insert(Copy.Block).second;
  NodeId Result = Id;
  if (Changed) {
    Result = Tree.addNode(std::move(Copy));
  }
  if (WrapSelf) {
    StructuredNode Label;
    Label.Kind = StructuredNodeKind::Label;
    Label.Block = CopyBlock;
    NodeId LabelId = Tree.addNode(std::move(Label));
    StructuredNode Wrapper;
    Wrapper.Kind = StructuredNodeKind::Sequence;
    Wrapper.Children = {LabelId, Result};
    Result = Tree.addNode(std::move(Wrapper));
  }
  Memo[Id] = Result;
  return Result;
}

void ensureTargetedBlockLabels(StructuredTree &Tree, NodeId Root) {
  if (Root == InvalidNodeId || Tree.getNode(Root) == nullptr) {
    return;
  }
  std::set<NodeId> Visited;
  std::set<BlockId> GotoTargets;
  std::set<BlockId> LabelBlocks;
  collectGotoTargetsAndLabelBlocksImpl(Tree, Root, Visited, GotoTargets,
                                       LabelBlocks);
  std::set<BlockId> MissingTargets;
  for (BlockId Target : GotoTargets) {
    if (LabelBlocks.count(Target) == 0) {
      MissingTargets.insert(Target);
    }
  }
  if (MissingTargets.empty()) {
    return;
  }
  std::set<BlockId> Placed;
  std::map<NodeId, NodeId> Memo;
  NodeId NewRoot = ensureTargetedBlockLabelsImpl(
      Tree, Root, MissingTargets, Placed, Memo);
  if (NewRoot != Root) {
    Tree.setRoot(NewRoot);
  }
}

} // namespace

std::vector<VirtualEdge> PhoenixStructurer::orderVirtualizableEdges(
    const StructuredCFG &Cfg, const MutableRegionGraph &Graph,
    const MutableRegionGraphAnalysis &Analysis,
    std::vector<VirtualEdge> Edges) const {
  (void)Cfg;
  std::sort(
      Edges.begin(), Edges.end(),
      [&](const VirtualEdge &A, const VirtualEdge &B) {
        auto OrderOf = [&](GraphNodeId Id) {
          auto It = Analysis.NodeOrder.find(Id);
          return It == Analysis.NodeOrder.end() ? 0U : It->second;
        };
        auto InDegreeOf = [&](GraphNodeId Id) {
          const MutableRegionNode *Node = Graph.getNode(Id);
          return Node == nullptr ? 0U
                                 : static_cast<unsigned>(Node->Preds.size());
        };
        auto OutDegreeOf = [&](GraphNodeId Id) {
          const MutableRegionNode *Node = Graph.getNode(Id);
          return Node == nullptr ? 0U
                                 : static_cast<unsigned>(Node->Succs.size());
        };

        return std::make_tuple(OrderOf(A.To), InDegreeOf(A.To),
                               OutDegreeOf(A.From), A.FromBlock, A.ToBlock) <
               std::make_tuple(OrderOf(B.To), InDegreeOf(B.To),
                               OutDegreeOf(B.From), B.FromBlock, B.ToBlock);
      });
  return Edges;
}

std::vector<VirtualEdge> PhoenixStructurer::edgeVirtualizationHints(
    const StructuredCFG &Cfg, const MutableRegionGraph &Graph,
    const MutableRegionGraphAnalysis &Analysis) const {
  (void)Cfg;
  (void)Graph;
  (void)Analysis;
  return {};
}

bool PhoenixStructurer::analyzeAcyclic(const StructuredCFG &Cfg,
                                       const RegionTree &Regions,
                                       const Region &R,
                                       MutableRegionGraph &Graph,
                                       StructuredTree &Tree,
                                       RegionOverlay *Overlay) const {
  if (reduceSwitchOnce(Cfg, Graph, Regions, R, Tree, Overlay)) {
    if (structDebugEnabled()) {
      llvm::errs() << "[struct] reduceSwitchOnce\n";
    }
    return true;
  }
  if (reduceSequenceOnce(Cfg, Graph, Regions, R, Tree, Overlay)) {
    if (structDebugEnabled()) {
      llvm::errs() << "[struct] reduceSequenceOnce\n";
    }
    return true;
  }
  if (reduceShortCircuitOnce(Cfg, Regions, R, Graph, Tree, Overlay)) {
    if (structDebugEnabled()) {
      llvm::errs() << "[struct] reduceShortCircuitOnce\n";
    }
    return true;
  }
  if (reduceIfOnce(Cfg, Graph, Regions, R, Tree, Overlay)) {
    if (structDebugEnabled()) {
      llvm::errs() << "[struct] reduceIfOnce\n";
    }
    return true;
  }
  return false;
}

bool PhoenixStructurer::analyzeCyclic(const StructuredCFG &Cfg,
                                      const Region &R,
                                      MutableRegionGraph &Graph,
                                      StructuredTree &Tree,
                                      RegionOverlay *Overlay) const {
  if (reduceLinearWhileOnce(Cfg, R, Graph, Tree, Overlay)) {
    return true;
  }
  if (reduceLinearWhileWithBreakOnce(Cfg, R, Graph, Tree, Overlay,
                                     useImprovedCyclicSchemas())) {
    return true;
  }
  if (reduceLinearDoWhileOnce(Cfg, R, Graph, Tree, Overlay)) {
    return true;
  }
  return reduceSelfLoopOnce(Cfg, Graph, Tree, Overlay);
}

bool PhoenixStructurer::refineCyclic(const StructuredCFG &Cfg,
                                     const RegionTree &Regions, const Region &R,
                                     MutableRegionGraph &Graph,
                                     StructuredTree &Tree,
                                     RegionOverlay *Overlay) const {
  std::size_t Checkpoint = Graph.checkpoint();
  std::size_t OverlayCheckpoint =
      Overlay == nullptr ? 0 : Overlay->manager()->checkpoint();
  if (reduceGraphNaturalLoopOnce(Cfg, R, Graph, Tree, Overlay)) {
    Graph.commit(Checkpoint);
    if (Overlay != nullptr) {
      Overlay->manager()->commit(OverlayCheckpoint);
    }
    return true;
  }
  if (reduceNaturalLoopFallbackOnce(Cfg, Regions, R, Graph, Tree, Overlay)) {
    Graph.commit(Checkpoint);
    if (Overlay != nullptr) {
      Overlay->manager()->commit(OverlayCheckpoint);
    }
    return true;
  }
  Graph.rollback(Checkpoint);
  if (Overlay != nullptr) {
    Overlay->manager()->rollback(OverlayCheckpoint);
    Overlay->manager()->commit(OverlayCheckpoint);
  }
  Graph.commit(Checkpoint);
  return false;
}

bool PhoenixStructurer::lastResortRefinement(const StructuredCFG &Cfg,
                                             const Region &R,
                                             MutableRegionGraph &Graph,
                                             StructuredTree &Tree,
                                             RegionOverlay *Overlay) const {
  if (Graph.activeNodes().size() <= 1) {
    return false;
  }
  std::size_t OverlayCheckpoint =
      Overlay == nullptr ? 0 : Overlay->manager()->checkpoint();
  if (virtualizeOneEdge(Cfg, R, Graph, Tree, Overlay)) {
    if (Overlay != nullptr) {
      syncVirtualEdgesToOverlay(Graph, *Overlay);
      Overlay->manager()->commit(OverlayCheckpoint);
    }
    return true;
  }
  if (Overlay != nullptr) {
    Overlay->manager()->rollback(OverlayCheckpoint);
    Overlay->manager()->commit(OverlayCheckpoint);
  }
  return false;
}

bool PhoenixStructurer::virtualizeOneEdge(const StructuredCFG &Cfg,
                                          const Region &R,
                                          MutableRegionGraph &Graph,
                                          StructuredTree &Tree,
                                          RegionOverlay *Overlay) const {
  MutableRegionGraphAnalysis Analysis = Graph.analyze();
  applyOverlayNodeOrder(Graph, Overlay, Analysis);
  for (const VirtualEdge &Hint :
       edgeVirtualizationHints(Cfg, Graph, Analysis)) {
    if (!Graph.hasEdge(Hint.From, Hint.To)) {
      continue;
    }
    if (installVirtualizedEdge(Cfg, R, Graph, Tree, Overlay, Hint)) {
      return true;
    }
  }

  std::vector<VirtualEdge> CandidateEdges =
      Overlay == nullptr ? collectVirtualizableEdges(R, Graph)
                         : collectOverlayVirtualizableEdges(R, Graph, Overlay);
  std::vector<VirtualEdge> Candidates =
      filterByAngrLastResortPriority(
          R, Analysis, CandidateEdges,
          /*IncludeAcyclicDroppedEdges=*/Overlay == nullptr);
  std::vector<VirtualEdge> Edges =
      orderVirtualizableEdges(Cfg, Graph, Analysis, std::move(Candidates));
  if (Edges.empty()) {
    return false;
  }

  for (const VirtualEdge &Edge : Edges) {
    if (structDebugEnabled()) {
      llvm::errs() << "[struct-virt] edge " << blockListText(Graph, Edge.From)
                   << " -> " << blockListText(Graph, Edge.To)
                   << " (kind=" << static_cast<int>(Edge.Kind) << ")"
                   << " candidates=" << Edges.size() << "\n";
    }
    if (installVirtualizedEdge(Cfg, R, Graph, Tree, Overlay, Edge)) {
      return true;
    }
  }
  return false;
}

StructuredTree PhoenixStructurer::structure(const StructuredCFG &Cfg) {
  OverlayManager Manager = RegionIdentifier::identifyOverlay(Cfg);
  if (structDebugEnabled()) {
    static unsigned StructureCalls = 0;
    RegionTree Regions = Manager.visibleRegionTree();
    llvm::errs() << "[struct-regions] call=" << StructureCalls++
                 << " root=" << Regions.root()
                 << " count=" << Regions.regions().size() << "\n";
    for (const Region &Reg : Regions.regions()) {
      llvm::errs() << "  region " << Reg.Id
                   << " kind=" << static_cast<int>(Reg.Kind)
                   << " head=" << Reg.Head << " blocks=" << Reg.Blocks.size()
                   << " children=" << Reg.Children.size() << "\n";
    }
  }
  StructuredTree Tree = RecursiveStructurer().structure(Cfg, Manager, *this);
  ensureTargetedBlockLabels(Tree, Tree.root());
  return Tree;
}

NodeId PhoenixStructurer::structureRegion(const StructuredCFG &Cfg,
                                          const Region &R,
                                          StructuredTree &Tree) {
  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, R);
  dumpRegionGraph(Cfg, Graph, R, "build");

  unsigned Iterations = 0;
  bool Changed = false;
  Changed = preprocessRegionGraph(Cfg, R, Graph);
  dumpRegionGraph(Cfg, Graph, R, "preprocess");
  do {
    Changed = false;
    bool HasCycle = Graph.hasCycle();
    static const RegionTree EmptyRegions;
    if (analyzeAcyclic(Cfg, EmptyRegions, R, Graph, Tree)) {
      Changed = true;
    }
    if (HasCycle && analyzeCyclic(Cfg, R, Graph, Tree)) {
      Changed = true;
    }
    if (!Changed && HasCycle &&
        refineCyclic(Cfg, EmptyRegions, R, Graph, Tree)) {
      Changed = true;
    }
    if (!Changed && lastResortRefinement(Cfg, R, Graph, Tree)) {
      Changed = true;
    }
    ++Iterations;
  } while (Changed && Iterations < 1000);

  std::vector<GraphNodeId> FinalActive = Graph.activeNodes();
  if (FinalActive.size() == 1) {
    const MutableRegionNode *Node = Graph.getNode(FinalActive.front());
    if (Node != nullptr && Node->StructuredRoot != InvalidNodeId) {
      NodeId RootId = wrapNaturalLoopFallback(R, Node->StructuredRoot, Tree);
      cleanupStructuredGotos(Cfg, Tree, RootId);
      if (R.Kind == RegionKind::Root) {
        RootId = finalizeRootLoopSwitchLatch(Cfg, Tree, RootId,
                                             /*AllowOuterPrefixHoist=*/false);
        RootId = inlineLoopSwitchArmGotos(Cfg, Tree, RootId);
        RootId = finishRootGotoFolds(Cfg, Tree, RootId);
      }
      return RootId;
    }
  }

  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;
  std::map<GraphNodeId, std::vector<VirtualEdge>> VirtualEdgesBySource =
      groupVirtualEdgesBySource(Graph);

  std::vector<GraphNodeId> Active = Graph.activeNodes();
  std::sort(Active.begin(), Active.end(), [&](GraphNodeId A, GraphNodeId B) {
    const MutableRegionNode *ANode = Graph.getNode(A);
    const MutableRegionNode *BNode = Graph.getNode(B);
    BlockId ABlock = (ANode == nullptr || ANode->Blocks.empty())
                         ? InvalidBlockId
                         : ANode->Blocks.front();
    BlockId BBlock = (BNode == nullptr || BNode->Blocks.empty())
                         ? InvalidBlockId
                         : BNode->Blocks.front();
    return ABlock < BBlock;
  });

  for (GraphNodeId Id : Active) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    if (Node != nullptr && !Node->ExternalPlaceholder) {
      auto It = VirtualEdgesBySource.find(Id);
      static const std::vector<VirtualEdge> EmptyVirtualEdges;
      appendFallbackNode(Cfg, Graph, *Node,
                         It == VirtualEdgesBySource.end() ? EmptyVirtualEdges
                                                          : It->second,
                         R, Root, Tree);
    }
  }

  dropGotoIntoFollowingNode(Root, Tree);
  NodeId RootId = Tree.addNode(std::move(Root));
  RootId = wrapNaturalLoopFallback(R, RootId, Tree);
  cleanupStructuredGotos(Cfg, Tree, RootId);
  if (R.Kind == RegionKind::Root) {
    RootId = finalizeRootLoopSwitchLatch(Cfg, Tree, RootId,
                                         /*AllowOuterPrefixHoist=*/false);
    RootId = inlineLoopSwitchArmGotos(Cfg, Tree, RootId);
    RootId = finishRootGotoFolds(Cfg, Tree, RootId);
  }
  return RootId;
}

NodeId PhoenixStructurer::structureRegion(const StructuredCFG &Cfg,
                                          RegionOverlay &Overlay,
                                          StructuredTree &Tree) {
  const Region *R = Overlay.region();
  if (R == nullptr) {
    return InvalidNodeId;
  }
  RegionTree VisibleRegions = Overlay.manager()->visibleRegionTree();

  if (structDebugEnabled()) {
    static unsigned RegionCalls = 0;
    llvm::errs() << "[struct-region] call=" << RegionCalls++
                 << " overlay=" << Overlay.id()
                 << " region=" << R->Id << " head=" << R->Head
                 << " kind=" << static_cast<int>(R->Kind)
                 << " blocks=" << R->Blocks.size()
                 << " members=" << Overlay.manager()->members(Overlay.id()).size()
                 << "\n";
  }

  MutableRegionGraph Graph = MutableRegionGraph::build(Cfg, Overlay);
  dumpRegionGraph(Cfg, Graph, *R, "build-overlay");

  unsigned Iterations = 0;
  bool Changed = false;
  Changed = preprocessRegionGraph(Cfg, *R, Graph);
  dumpRegionGraph(Cfg, Graph, *R, "preprocess-overlay");
  do {
    Changed = false;
    bool HasCycle = Graph.hasCycle();
    if (analyzeAcyclic(Cfg, VisibleRegions, *R, Graph, Tree, &Overlay)) {
      Changed = true;
    }
    if (HasCycle && analyzeCyclic(Cfg, *R, Graph, Tree, &Overlay)) {
      Changed = true;
    }
    if (!Changed && HasCycle &&
        refineCyclic(Cfg, VisibleRegions, *R, Graph, Tree, &Overlay)) {
      Changed = true;
    }
    if (!Changed && lastResortRefinement(Cfg, *R, Graph, Tree, &Overlay)) {
      Changed = true;
    }
    ++Iterations;
  } while (Changed && Iterations < 1000);

  dumpRegionGraph(Cfg, Graph, *R, "final-overlay");
  std::vector<GraphNodeId> FinalActive = Graph.activeNodes();
  // External placeholders model successors outside this region.  When every
  // real member was folded into one structured node, that node's root already
  // represents all paths inside the region; the parent region will place the
  // external follow node immediately after it.  Falling into the fallback
  // assembly here would append an explicit goto to that follow block for every
  // Acyclic child region boundary, even though the structured root already
  // falls through to it.
  std::vector<GraphNodeId> NonPlaceholderActive;
  for (GraphNodeId Id : FinalActive) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    if (Node != nullptr && !Node->ExternalPlaceholder) {
      NonPlaceholderActive.push_back(Id);
    }
  }
  const bool SingleStructuredActive =
      R->Kind == RegionKind::Acyclic &&
      NonPlaceholderActive.size() == 1 &&
      Graph.getNode(NonPlaceholderActive.front()) != nullptr &&
      Graph.getNode(NonPlaceholderActive.front())->StructuredRoot !=
          InvalidNodeId;
  if (FinalActive.size() == 1 || SingleStructuredActive) {
    const MutableRegionNode *Node =
        Graph.getNode(FinalActive.size() == 1 ? FinalActive.front()
                                              : NonPlaceholderActive.front());
    if (Node != nullptr && Node->StructuredRoot != InvalidNodeId) {
      NodeId RootId = wrapNaturalLoopFallback(*R, Node->StructuredRoot, Tree);
      if (!Node->SourceNodes.empty()) {
        syncVirtualEdgesToOverlay(Graph, Overlay);
        if (!isSameStructuredSource(Node->SourceNodes, Overlay.id(), RootId)) {
          Overlay.replaceNodes(Node->SourceNodes, RootId);
        }
      }
      cleanupStructuredGotos(Cfg, Tree, RootId);
      if (R->Kind == RegionKind::Root) {
        RootId = finalizeRootLoopSwitchLatch(Cfg, Tree, RootId,
                                             /*AllowOuterPrefixHoist=*/true);
        RootId = inlineLoopSwitchArmGotos(Cfg, Tree, RootId);
        RootId = finishRootGotoFolds(Cfg, Tree, RootId);
      }
      return RootId;
    }
  }

  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;
  std::map<GraphNodeId, std::vector<VirtualEdge>> VirtualEdgesBySource =
      groupVirtualEdgesBySource(Graph);

  std::vector<GraphNodeId> Active = Graph.activeNodes();
  std::sort(Active.begin(), Active.end(), [&](GraphNodeId A, GraphNodeId B) {
    const MutableRegionNode *ANode = Graph.getNode(A);
    const MutableRegionNode *BNode = Graph.getNode(B);
    BlockId ABlock = (ANode == nullptr || ANode->Blocks.empty())
                         ? InvalidBlockId
                         : ANode->Blocks.front();
    BlockId BBlock = (BNode == nullptr || BNode->Blocks.empty())
                         ? InvalidBlockId
                         : BNode->Blocks.front();
    return ABlock < BBlock;
  });

  for (GraphNodeId Id : Active) {
    const MutableRegionNode *Node = Graph.getNode(Id);
    if (Node != nullptr && !Node->ExternalPlaceholder) {
      auto It = VirtualEdgesBySource.find(Id);
      static const std::vector<VirtualEdge> EmptyVirtualEdges;
      appendFallbackNode(Cfg, Graph, *Node,
                         It == VirtualEdgesBySource.end() ? EmptyVirtualEdges
                                                          : It->second,
                         *R, Root, Tree);
    }
  }

  dropGotoIntoFollowingNode(Root, Tree);
  NodeId RootId = Tree.addNode(std::move(Root));
  RootId = wrapNaturalLoopFallback(*R, RootId, Tree);
  if (structDebugEnabled()) {
    std::set<BlockId> Before;
    collectLabelBlocks(Tree, RootId, Before);
    cleanupStructuredGotos(Cfg, Tree, RootId);
    std::set<BlockId> After;
    collectLabelBlocks(Tree, RootId, After);
    for (BlockId Block : Before) {
      if (After.count(Block) == 0) {
        llvm::errs() << "[struct-lost-label] block=" << Block << "\n";
      }
    }
    for (GraphNodeId Id : Graph.activeNodes()) {
      const MutableRegionNode *Node = Graph.getNode(Id);
      if (Node == nullptr) {
        continue;
      }
      std::set<BlockId> RootLabels;
      collectLabelBlocks(Tree, Node->StructuredRoot, RootLabels);
      for (BlockId Block : Node->Blocks) {
        if (After.count(Block) == 0) {
          llvm::errs() << "[struct-missing-block] block=" << Block
                       << " node=" << Id << " root=" << Node->StructuredRoot
                       << " rootInTree="
                       << subtreeContainsNode(Tree, RootId, Node->StructuredRoot)
                       << " rootHasBlock=" << RootLabels.count(Block)
                       << "\n";
        }
      }
    }
  } else {
    cleanupStructuredGotos(Cfg, Tree, RootId);
  }
  if (R->Kind == RegionKind::Root) {
    RootId = finalizeRootLoopSwitchLatch(Cfg, Tree, RootId,
                                         /*AllowOuterPrefixHoist=*/true);
    RootId = inlineLoopSwitchArmGotos(Cfg, Tree, RootId);
    RootId = finishRootGotoFolds(Cfg, Tree, RootId);
  }
  return RootId;
}

} // namespace notdec::backend::structuring
