#include "notdec-backends/Structuring/IndicatorFallback.h"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <map>
#include <optional>
#include <set>
#include <utility>
#include <vector>

namespace notdec::backend::structuring {
namespace {

constexpr std::uint32_t FallbackIndicatorVar = 0;
constexpr unsigned MaxDepth = 1024;
constexpr std::size_t MaxStates = 512;

bool isLoopNodeKind(StructuredNodeKind Kind) {
  return Kind == StructuredNodeKind::While ||
         Kind == StructuredNodeKind::DoWhile ||
         Kind == StructuredNodeKind::InfiniteLoop;
}

enum class SlotKind {
  Root,
  ChildIndex,
  Then,
  Else,
  Body,
  Default,
  StructuredCase,
};

struct ParentSlot {
  NodeId Parent = InvalidNodeId;
  SlotKind Kind = SlotKind::Root;
  std::size_t Index = 0;
};

struct TraverseContext {
  bool InLoop = false;
  bool InSwitch = false;
  BlockId LoopBreakTarget = InvalidBlockId;
  NodeId BreakOwner = InvalidNodeId;
  NodeId ContinueOwner = InvalidNodeId;
};

struct NodeMeta {
  bool Visited = false;
  ParentSlot Parent;
  TraverseContext Context;
  unsigned Depth = 0;
  std::size_t Tin = 0;
  std::size_t Tout = 0;
};

struct ChildRef {
  NodeId Id = InvalidNodeId;
  SlotKind Slot = SlotKind::Root;
  std::size_t Index = 0;
};

void collectChildRefs(const StructuredNode &Node, std::vector<ChildRef> &Out) {
  Out.clear();
  switch (Node.Kind) {
  case StructuredNodeKind::Sequence:
    for (std::size_t I = 0; I < Node.Children.size(); ++I) {
      if (Node.Children[I] != InvalidNodeId) {
        Out.push_back({Node.Children[I], SlotKind::ChildIndex, I});
      }
    }
    break;
  case StructuredNodeKind::If:
    if (Node.Then != InvalidNodeId || Node.Else != InvalidNodeId) {
      if (Node.Then != InvalidNodeId) {
        Out.push_back({Node.Then, SlotKind::Then, 0});
      }
      if (Node.Else != InvalidNodeId) {
        Out.push_back({Node.Else, SlotKind::Else, 0});
      }
    } else {
      for (std::size_t I = 0; I < Node.Children.size(); ++I) {
        if (Node.Children[I] != InvalidNodeId) {
          Out.push_back({Node.Children[I], SlotKind::ChildIndex, I});
        }
      }
    }
    break;
  case StructuredNodeKind::Switch:
    if (!Node.StructuredCases.empty() || Node.Default != InvalidNodeId) {
      for (std::size_t I = 0; I < Node.StructuredCases.size(); ++I) {
        if (Node.StructuredCases[I].Body != InvalidNodeId) {
          Out.push_back(
              {Node.StructuredCases[I].Body, SlotKind::StructuredCase, I});
        }
      }
      if (Node.Default != InvalidNodeId) {
        Out.push_back({Node.Default, SlotKind::Default, 0});
      }
    } else {
      for (std::size_t I = 0; I < Node.Children.size(); ++I) {
        if (Node.Children[I] != InvalidNodeId) {
          Out.push_back({Node.Children[I], SlotKind::ChildIndex, I});
        }
      }
    }
    break;
  case StructuredNodeKind::While:
  case StructuredNodeKind::DoWhile:
  case StructuredNodeKind::InfiniteLoop:
    if (Node.Body != InvalidNodeId) {
      Out.push_back({Node.Body, SlotKind::Body, 0});
    } else {
      for (std::size_t I = 0; I < Node.Children.size(); ++I) {
        if (Node.Children[I] != InvalidNodeId) {
          Out.push_back({Node.Children[I], SlotKind::ChildIndex, I});
        }
      }
    }
    break;
  default:
    break;
  }
}

struct ControlSite {
  enum class Kind {
    Goto,
    TargetedBreak,
    SwitchTargetedBreak,
    OutsideBreak,
    ContinueOutsideLoop,
  };
  NodeId Id = InvalidNodeId;
  Kind SiteKind = Kind::Goto;
  BlockId Target = InvalidBlockId;
  bool IsResidual = false;
};

struct TreeAnalysis {
  struct AnchorResolution {
    NodeId Id = InvalidNodeId;
    bool DoWhileCond = false;
  };

  const StructuredTree *Tree = nullptr;
  std::vector<NodeMeta> Meta;
  std::vector<NodeId> Order;
  std::map<BlockId, NodeId> ExplicitLabel;
  std::map<BlockId, NodeId> ImplicitAnchor;
  std::map<BlockId, NodeId> DoWhileAnchor;
  std::map<NodeId, ControlSite> Sites;
  std::set<NodeId> ResidualSites;
  bool Failed = false;

  explicit TreeAnalysis(const StructuredTree &InputTree)
      : Tree(&InputTree), Meta(InputTree.nodes().size()) {
    if (Tree->root() != InvalidNodeId) {
      std::size_t Timer = 0;
      Visit(Tree->root(), ParentSlot{}, TraverseContext{}, 0, Timer);
    }
    if (!Failed) {
      CollectSites();
    }
  }

  void Visit(NodeId Id, ParentSlot Slot, TraverseContext Context,
             unsigned Depth, std::size_t &Timer) {
    if (Failed) {
      return;
    }
    if (Depth > MaxDepth) {
      Failed = true;
      return;
    }
    if (Id == InvalidNodeId || Id >= Meta.size()) {
      return;
    }
    if (Meta[Id].Visited) {
      return;
    }
    const StructuredNode *Node = Tree->getNode(Id);
    if (Node == nullptr) {
      return;
    }
    // The fallback and CF-GKAT read structured If/Switch children from
    // Then/Else or StructuredCases/Default while BodyRender prefers
    // Children.  A node carrying both representations is malformed and would
    // let one consumer silently skip part of the control flow, so reject it
    // instead of lowering a partial subtree.
    if (Node->Kind == StructuredNodeKind::If &&
        (Node->Then != InvalidNodeId || Node->Else != InvalidNodeId) &&
        !Node->Children.empty()) {
      Failed = true;
      return;
    }
    if (Node->Kind == StructuredNodeKind::Switch &&
        (!Node->StructuredCases.empty() ||
         Node->Default != InvalidNodeId) &&
        !Node->Children.empty()) {
      Failed = true;
      return;
    }
    NodeMeta &M = Meta[Id];
    M.Visited = true;
    M.Parent = Slot;
    M.Context = Context;
    M.Depth = Depth;
    M.Tin = Timer++;
    Order.push_back(Id);

    if (Node->Kind == StructuredNodeKind::Label &&
        Node->Block != InvalidBlockId &&
        ExplicitLabel.count(Node->Block) == 0) {
      ExplicitLabel[Node->Block] = Id;
    }
    if (Node->Block != InvalidBlockId) {
      bool ImplicitKind =
          Node->Kind == StructuredNodeKind::BasicBlock ||
          Node->Kind == StructuredNodeKind::If ||
          Node->Kind == StructuredNodeKind::Switch ||
          Node->Kind == StructuredNodeKind::While ||
          Node->Kind == StructuredNodeKind::InfiniteLoop;
      if (ImplicitKind && ImplicitAnchor.count(Node->Block) == 0) {
        ImplicitAnchor[Node->Block] = Id;
      } else if (Node->Kind == StructuredNodeKind::DoWhile &&
                 DoWhileAnchor.count(Node->Block) == 0) {
        DoWhileAnchor[Node->Block] = Id;
      }
    }

    TraverseContext ChildContext = Context;
    if (isLoopNodeKind(Node->Kind)) {
      ChildContext.InLoop = true;
      ChildContext.InSwitch = false;
      ChildContext.LoopBreakTarget = Node->BreakTarget;
      ChildContext.BreakOwner = Id;
      ChildContext.ContinueOwner = Id;
    } else if (Node->Kind == StructuredNodeKind::Switch) {
      ChildContext.InSwitch = true;
      ChildContext.BreakOwner = Id;
    }

    std::vector<ChildRef> Children;
    collectChildRefs(*Node, Children);
    for (const ChildRef &Child : Children) {
      Visit(Child.Id, ParentSlot{Id, Child.Slot, Child.Index}, ChildContext,
            Depth + 1, Timer);
      if (Failed) {
        return;
      }
    }
    M.Tout = Timer++;
  }

  void CollectSites() {
    for (NodeId Id : Order) {
      const StructuredNode *Node = Tree->getNode(Id);
      if (Node == nullptr) {
        continue;
      }
      const NodeMeta &M = Meta[Id];
      if (Node->Kind == StructuredNodeKind::Goto &&
          Node->Target != InvalidBlockId) {
        Sites[Id] = ControlSite{Id, ControlSite::Kind::Goto, Node->Target,
                                true};
        ResidualSites.insert(Id);
        continue;
      }
      if (Node->Kind == StructuredNodeKind::Break) {
        if (M.Context.InSwitch) {
          if (Node->Target != InvalidBlockId) {
            Sites[Id] = ControlSite{
                Id, ControlSite::Kind::SwitchTargetedBreak, Node->Target,
                true};
            ResidualSites.insert(Id);
          }
        } else if (M.Context.InLoop) {
          if (Node->Target != InvalidBlockId &&
              M.Context.LoopBreakTarget != InvalidBlockId &&
              Node->Target != M.Context.LoopBreakTarget) {
            Sites[Id] = ControlSite{Id, ControlSite::Kind::TargetedBreak,
                                    Node->Target, true};
            ResidualSites.insert(Id);
          }
        } else if (Node->Target != InvalidBlockId) {
          Sites[Id] = ControlSite{Id, ControlSite::Kind::OutsideBreak,
                                  Node->Target, true};
          ResidualSites.insert(Id);
        }
        continue;
      }
      if (Node->Kind == StructuredNodeKind::Continue &&
          !M.Context.InLoop && Node->Target != InvalidBlockId) {
        Sites[Id] = ControlSite{Id,
                                ControlSite::Kind::ContinueOutsideLoop,
                                Node->Target, true};
        ResidualSites.insert(Id);
      }
    }
  }

  std::optional<AnchorResolution> anchorFor(BlockId Target) const {
    if (Target == InvalidBlockId) {
      return std::nullopt;
    }
    auto It = ExplicitLabel.find(Target);
    if (It != ExplicitLabel.end()) {
      return AnchorResolution{It->second, false};
    }
    auto ImplicitIt = ImplicitAnchor.find(Target);
    auto DoWhileIt = DoWhileAnchor.find(Target);
    if (ImplicitIt != ImplicitAnchor.end() &&
        DoWhileIt != DoWhileAnchor.end()) {
      // Match CFGKAT's label placement order: ordinary control nodes try to
      // place implicit labels pre-order, while DoWhile tries after its body
      // children.  The earlier placement wins when a block is shared by both.
      const NodeMeta &ImplicitMeta = Meta[ImplicitIt->second];
      const NodeMeta &DoWhileMeta = Meta[DoWhileIt->second];
      if (DoWhileMeta.Visited && ImplicitMeta.Visited &&
          DoWhileMeta.Tout < ImplicitMeta.Tin) {
        return AnchorResolution{DoWhileIt->second, true};
      }
      return AnchorResolution{ImplicitIt->second, false};
    }
    if (ImplicitIt != ImplicitAnchor.end()) {
      return AnchorResolution{ImplicitIt->second, false};
    }
    if (DoWhileIt != DoWhileAnchor.end()) {
      // CF-GKAT places a DoWhile's implicit label after Body and before the
      // condition; a jump to this anchor must evaluate the condition rather
      // than re-enter the loop body.
      return AnchorResolution{DoWhileIt->second, true};
    }
    return std::nullopt;
  }

  bool isDescendant(NodeId Ancestor, NodeId Node) const {
    if (Ancestor == InvalidNodeId || Node == InvalidNodeId ||
        Ancestor >= Meta.size() || Node >= Meta.size()) {
      return false;
    }
    const NodeMeta &A = Meta[Ancestor];
    const NodeMeta &N = Meta[Node];
    if (!A.Visited || !N.Visited) {
      return false;
    }
    return A.Tin <= N.Tin && N.Tout <= A.Tout;
  }

  NodeId lca(NodeId A, NodeId B) const {
    if (A == InvalidNodeId) {
      return B;
    }
    if (B == InvalidNodeId) {
      return A;
    }
    while (A != B) {
      if (Meta[A].Depth > Meta[B].Depth) {
        A = Meta[A].Parent.Parent;
      } else if (Meta[B].Depth > Meta[A].Depth) {
        B = Meta[B].Parent.Parent;
      } else {
        A = Meta[A].Parent.Parent;
        B = Meta[B].Parent.Parent;
      }
      if (A == InvalidNodeId || B == InvalidNodeId) {
        return InvalidNodeId;
      }
    }
    return A;
  }
};

struct ArmSpec {
  bool Inline = false;
  NodeId Atomic = InvalidNodeId;
  bool Terminates = false;
  int State = -1;
  int After = -1;

  static ArmSpec InlineEmpty(int AfterState) {
    ArmSpec Result;
    Result.Inline = true;
    Result.Atomic = InvalidNodeId;
    Result.Terminates = false;
    Result.After = AfterState;
    return Result;
  }

  static ArmSpec InlineNode(NodeId Id, bool Terminates, int AfterState) {
    ArmSpec Result;
    Result.Inline = true;
    Result.Atomic = Id;
    Result.Terminates = Terminates;
    Result.After = AfterState;
    return Result;
  }

  static ArmSpec StateArm(int StateId) {
    ArmSpec Result;
    Result.Inline = false;
    Result.State = StateId;
    return Result;
  }
};

struct PendingItem {
  enum class Kind { Atomic, IfDispatch, SwitchDispatch };
  Kind ItemKind = Kind::Atomic;
  NodeId AtomicId = InvalidNodeId;
  StructuredNode Base;
  ArmSpec ThenArm;
  ArmSpec ElseArm;
  std::vector<ArmSpec> CaseArms;
  ArmSpec DefaultArm;
};

struct BuildState {
  std::vector<PendingItem> Items;
  enum class TermKind { Open, Go, BreakRegion, Terminal };
  TermKind Term = TermKind::Open;
  int Target = -1;
};

struct Scope {
  enum class Kind { Loop, Switch };
  Kind ScopeKind = Kind::Loop;
  int BreakCont = -1;
  BlockId LoopBreakTarget = InvalidBlockId;
};

struct ControlContext {
  std::vector<Scope> Scopes;
  int ContinueCont = -1;
};

class RegionLowerer {
public:
  RegionLowerer(const StructuredTree &InputTree, NodeId RootId,
                const TreeAnalysis &InputAnalysis,
                const std::map<BlockId, NodeId> &InputAnchors,
                const std::set<BlockId> &InputDoWhileCondAnchors)
      : Tree(const_cast<StructuredTree &>(InputTree)), Root(RootId),
        Analysis(InputAnalysis), RegionAnchors(InputAnchors),
        DoWhileCondAnchors(InputDoWhileCondAnchors) {
    for (const auto &Entry : RegionAnchors) {
      TargetState[Entry.first] = -1;
      AnchorNodeToBlock[Entry.second] = Entry.first;
    }
    StrictUnsafeMemo.assign(Tree.nodes().size(), -1);
    FreeMaskMemo.assign(Tree.nodes().size() * 4, -1);
    EntryState = NewState();
    ExitState = NewState();
    States[ExitState].Term = BuildState::TermKind::BreakRegion;
    CurrentState = EntryState;
    TargetBlocks.clear();
    for (const auto &Entry : RegionAnchors) {
      TargetBlocks.insert(Entry.first);
    }
    for (NodeId SiteId : Analysis.ResidualSites) {
      if (Analysis.isDescendant(Root, SiteId)) {
        RegionResidual.insert(SiteId);
      }
    }
    for (const auto &Entry : RegionAnchors) {
      NodeId AnchorId = Entry.second;
      const bool IsDoWhileCond =
          DoWhileCondAnchors.count(Entry.first) != 0;
      if (AnchorId == Root && !IsDoWhileCond) {
        TargetState[Entry.first] = EntryState;
      } else {
        TargetState[Entry.first] = NewState();
      }
    }
  }

  std::optional<NodeId> Run() {
    CompileSubtree(Root, ControlContext{}, ExitState);
    if (Failed) {
      return std::nullopt;
    }
    if (States[EntryState].Term == BuildState::TermKind::Open) {
      CloseState(EntryState, BuildState::TermKind::Go, ExitState);
    }
    return Finalize();
  }

  std::size_t stateCount() const { return FinalStateCount; }

private:
  StructuredTree &Tree;
  NodeId Root = InvalidNodeId;
  const TreeAnalysis &Analysis;
  const std::map<BlockId, NodeId> &RegionAnchors;
  const std::set<BlockId> &DoWhileCondAnchors;
  std::map<BlockId, int> TargetState;
  std::map<NodeId, BlockId> AnchorNodeToBlock;
  std::set<NodeId> RegionResidual;
  std::set<BlockId> TargetBlocks;
  std::vector<BuildState> States;
  int EntryState = -1;
  int ExitState = -1;
  int CurrentState = -1;
  bool Failed = false;
  std::vector<int> StrictUnsafeMemo;
  std::vector<int> FreeMaskMemo;
  std::size_t FinalStateCount = 0;
  unsigned CompileDepth = 0;

  struct CompileDepthGuard {
    unsigned &Depth;
    explicit CompileDepthGuard(unsigned &D) : Depth(D) { ++Depth; }
    ~CompileDepthGuard() { --Depth; }
  };

  int NewState() {
    if (States.size() >= MaxStates) {
      Failed = true;
      return EntryState >= 0 ? EntryState : 0;
    }
    int Id = static_cast<int>(States.size());
    States.emplace_back();
    return Id;
  }

  void CloseState(int StateId, BuildState::TermKind Kind, int Target = -1) {
    if (StateId < 0 || StateId >= static_cast<int>(States.size())) {
      return;
    }
    BuildState &S = States[StateId];
    if (S.Term != BuildState::TermKind::Open) {
      return;
    }
    S.Term = Kind;
    S.Target = Target;
    if (CurrentState == StateId) {
      CurrentState = -1;
    }
  }

  int EnsureOpenState() {
    if (CurrentState != -1 &&
        States[CurrentState].Term == BuildState::TermKind::Open) {
      return CurrentState;
    }
    CurrentState = NewState();
    return CurrentState;
  }

  void FinishAfter(int After) {
    if (CurrentState == -1) {
      return;
    }
    if (States[CurrentState].Term == BuildState::TermKind::Open) {
      CloseState(CurrentState, BuildState::TermKind::Go, After);
    }
  }

  std::vector<NodeId> childNodeIds(NodeId Id) const {
    std::vector<NodeId> Result;
    const StructuredNode *Node = Tree.getNode(Id);
    if (Node == nullptr) {
      return Result;
    }
    std::vector<ChildRef> Refs;
    collectChildRefs(*Node, Refs);
    for (const ChildRef &Ref : Refs) {
      Result.push_back(Ref.Id);
    }
    return Result;
  }

  bool getStrictUnsafe(NodeId Id) {
    if (Id == InvalidNodeId || Id >= StrictUnsafeMemo.size()) {
      return true;
    }
    int &Memo = StrictUnsafeMemo[Id];
    if (Memo != -1) {
      return Memo != 0;
    }
    Memo = 0;
    bool Unsafe =
        RegionResidual.count(Id) != 0 || AnchorNodeToBlock.count(Id) != 0;
    if (!Unsafe) {
      for (NodeId Child : childNodeIds(Id)) {
        if (getStrictUnsafe(Child)) {
          Unsafe = true;
          break;
        }
      }
    }
    Memo = Unsafe ? 1 : 0;
    return Unsafe;
  }

  bool getUnsafeExcludingSelfAnchor(NodeId Id) {
    if (Id == InvalidNodeId) {
      return true;
    }
    if (RegionResidual.count(Id) != 0) {
      return true;
    }
    for (NodeId Child : childNodeIds(Id)) {
      if (getStrictUnsafe(Child)) {
        return true;
      }
    }
    return false;
  }

  int getFreeMask(NodeId Id, int Flags) {
    if (Id == InvalidNodeId || Id >= Tree.nodes().size()) {
      return 4;
    }
    std::size_t Key = static_cast<std::size_t>(Id) * 4 +
                      static_cast<std::size_t>(Flags & 3);
    int &Memo = FreeMaskMemo[Key];
    if (Memo != -1) {
      return Memo;
    }
    Memo = 0;
    const StructuredNode *Node = Tree.getNode(Id);
    if (Node == nullptr) {
      Memo = 4;
      return Memo;
    }
    if (Node->Kind == StructuredNodeKind::Break) {
      Memo = (Flags & 2) != 0 ? 0 : 1;
      return Memo;
    }
    if (Node->Kind == StructuredNodeKind::Continue) {
      Memo = (Flags & 1) != 0 ? 0 : 2;
      return Memo;
    }
    if (Node->Kind == StructuredNodeKind::Goto) {
      Memo = 4;
      return Memo;
    }
    int ChildFlags = Flags;
    if (isLoopNodeKind(Node->Kind)) {
      ChildFlags = 3;
    } else if (Node->Kind == StructuredNodeKind::Switch) {
      ChildFlags = Flags | 2;
    }
    int Mask = 0;
    for (NodeId Child : childNodeIds(Id)) {
      Mask |= getFreeMask(Child, ChildFlags);
      if (Mask == 7) {
        break;
      }
    }
    Memo = Mask;
    return Mask;
  }

  bool canInlineAtCompile(NodeId Id) {
    if (isDoWhileCondAnchorNode(Id)) {
      return false;
    }
    return !getUnsafeExcludingSelfAnchor(Id) && getFreeMask(Id, 0) == 0;
  }

  bool canInlineAsArm(NodeId Id) {
    if (isDoWhileCondAnchorNode(Id)) {
      return false;
    }
    return !getStrictUnsafe(Id) && getFreeMask(Id, 0) == 0;
  }

  bool isDoWhileCondAnchorNode(NodeId Id) const {
    auto It = AnchorNodeToBlock.find(Id);
    return It != AnchorNodeToBlock.end() &&
           DoWhileCondAnchors.count(It->second) != 0;
  }

  bool definitelyExitsFunction(NodeId Id) const {
    const StructuredNode *Node = Tree.getNode(Id);
    if (Node == nullptr) {
      return false;
    }
    switch (Node->Kind) {
    case StructuredNodeKind::Return:
    case StructuredNodeKind::Unreachable:
      return true;
    case StructuredNodeKind::Goto:
    case StructuredNodeKind::Break:
    case StructuredNodeKind::Continue:
      return false;
    case StructuredNodeKind::Sequence:
      for (NodeId Child : Node->Children) {
        if (definitelyExitsFunction(Child)) {
          return true;
        }
      }
      return false;
    case StructuredNodeKind::If:
      if (Node->Then != InvalidNodeId || Node->Else != InvalidNodeId) {
        return Node->Then != InvalidNodeId && Node->Else != InvalidNodeId &&
               definitelyExitsFunction(Node->Then) &&
               definitelyExitsFunction(Node->Else);
      }
      return false;
    case StructuredNodeKind::Switch:
      if (Node->Default == InvalidNodeId) {
        return false;
      }
      for (const StructuredSwitchCase &Case : Node->StructuredCases) {
        if (!definitelyExitsFunction(Case.Body)) {
          return false;
        }
      }
      return definitelyExitsFunction(Node->Default);
    case StructuredNodeKind::While:
    case StructuredNodeKind::DoWhile:
    case StructuredNodeKind::InfiniteLoop:
      return false;
    default:
      return false;
    }
  }

  int anchorStateFor(BlockId Target) {
    auto It = TargetState.find(Target);
    if (It == TargetState.end() || It->second < 0) {
      Failed = true;
      return ExitState;
    }
    return It->second;
  }

  void EmitGoState(int TargetStateId) {
    int S = EnsureOpenState();
    CloseState(S, BuildState::TermKind::Go, TargetStateId);
  }

  ArmSpec BuildArm(NodeId ArmId, int After, const ControlContext &Ctx) {
    if (Failed) {
      return ArmSpec::InlineEmpty(After);
    }
    if (ArmId == InvalidNodeId) {
      return ArmSpec::InlineEmpty(After);
    }
    if (canInlineAsArm(ArmId)) {
      return ArmSpec::InlineNode(ArmId, definitelyExitsFunction(ArmId), After);
    }
    int ArmState = NewState();
    int Saved = CurrentState;
    CurrentState = ArmState;
    CompileSubtree(ArmId, Ctx, After);
    CurrentState = Saved;
    return ArmSpec::StateArm(ArmState);
  }

  void CompileSubtree(NodeId Id, const ControlContext &Ctx, int After) {
    if (Failed) {
      return;
    }
    if (Id == InvalidNodeId) {
      FinishAfter(After);
      return;
    }
    CompileNode(Id, Ctx, After);
    FinishAfter(After);
  }

  void CompileSequence(const std::vector<NodeId> &Children, std::size_t Index,
                       const ControlContext &Ctx, int After) {
    if (Failed) {
      return;
    }
    for (std::size_t I = Index; I < Children.size(); ++I) {
      if (Failed) {
        return;
      }
      NodeId ChildId = Children[I];
      const StructuredNode *Child = Tree.getNode(ChildId);
      if (Child == nullptr) {
        continue;
      }
      if (canInlineAtCompile(ChildId)) {
        CompileNode(ChildId, Ctx, After);
        continue;
      }
      if (Child->Kind == StructuredNodeKind::Sequence) {
        bool HasRest = I + 1 < Children.size();
        if (HasRest) {
          int RestState = NewState();
          CompileSequence(Child->Children, 0, Ctx, RestState);
          CurrentState = RestState;
          CompileSequence(Children, I + 1, Ctx, After);
        } else {
          CompileSequence(Child->Children, 0, Ctx, After);
        }
        return;
      }
      bool HasRest = I + 1 < Children.size();
      int RestState = -1;
      int RestAfter = After;
      if (HasRest) {
        RestState = NewState();
        RestAfter = RestState;
      }
      CompileNode(ChildId, Ctx, RestAfter);
      FinishAfter(RestAfter);
      if (HasRest) {
        CurrentState = RestState;
        CompileSequence(Children, I + 1, Ctx, After);
      } else {
        FinishAfter(After);
      }
      return;
    }
    FinishAfter(After);
  }

  void CompileIf(const StructuredNode &NodeCopy, const ControlContext &Ctx,
                 int After) {
    if (Failed) {
      return;
    }
    int Outer = CurrentState;
    if (Outer == -1) {
      Outer = EnsureOpenState();
    }
    ArmSpec ThenArm;
    ArmSpec ElseArm;
    if (NodeCopy.Then == InvalidNodeId && NodeCopy.Else == InvalidNodeId &&
        !NodeCopy.Children.empty()) {
      int ThenState = NewState();
      int Saved = CurrentState;
      CurrentState = ThenState;
      CompileSequence(NodeCopy.Children, 0, Ctx, After);
      CurrentState = Saved;
      ThenArm = ArmSpec::StateArm(ThenState);
      ElseArm = ArmSpec::InlineEmpty(After);
    } else {
      ThenArm = BuildArm(NodeCopy.Then, After, Ctx);
      if (Failed) {
        return;
      }
      ElseArm = BuildArm(NodeCopy.Else, After, Ctx);
      if (Failed) {
        return;
      }
    }
    PendingItem Item;
    Item.ItemKind = PendingItem::Kind::IfDispatch;
    Item.Base = NodeCopy;
    Item.Base.Then = InvalidNodeId;
    Item.Base.Else = InvalidNodeId;
    Item.Base.Children.clear();
    Item.ThenArm = ThenArm;
    Item.ElseArm = ElseArm;
    States[Outer].Items.push_back(std::move(Item));
    CloseState(Outer, BuildState::TermKind::Terminal);
    CurrentState = -1;
  }

  void CompileSwitch(const StructuredNode &NodeCopy,
                     const ControlContext &Ctx, int After) {
    if (Failed) {
      return;
    }
    int Outer = CurrentState;
    if (Outer == -1) {
      Outer = EnsureOpenState();
    }
    bool Semantic = !NodeCopy.StructuredCases.empty() ||
                    NodeCopy.Default != InvalidNodeId;
    if (!Semantic) {
      if (!NodeCopy.Children.empty()) {
        CompileSequence(NodeCopy.Children, 0, Ctx, After);
        return;
      }
      Failed = true;
      CloseState(Outer, BuildState::TermKind::Go, ExitState);
      return;
    }
    ControlContext ArmCtx = Ctx;
    Scope SwitchScope;
    SwitchScope.ScopeKind = Scope::Kind::Switch;
    SwitchScope.BreakCont = After;
    ArmCtx.Scopes.push_back(SwitchScope);
    std::vector<ArmSpec> CaseArms;
    CaseArms.reserve(NodeCopy.StructuredCases.size());
    for (const StructuredSwitchCase &Case : NodeCopy.StructuredCases) {
      CaseArms.push_back(BuildArm(Case.Body, After, ArmCtx));
      if (Failed) {
        return;
      }
    }
    ArmSpec DefaultArm;
    if (NodeCopy.Default != InvalidNodeId) {
      DefaultArm = BuildArm(NodeCopy.Default, After, ArmCtx);
      if (Failed) {
        return;
      }
    } else {
      DefaultArm = ArmSpec::InlineEmpty(After);
    }
    PendingItem Item;
    Item.ItemKind = PendingItem::Kind::SwitchDispatch;
    Item.Base = NodeCopy;
    Item.Base.Children.clear();
    Item.Base.Default = InvalidNodeId;
    Item.CaseArms = std::move(CaseArms);
    Item.DefaultArm = DefaultArm;
    States[Outer].Items.push_back(std::move(Item));
    CloseState(Outer, BuildState::TermKind::Terminal);
    CurrentState = -1;
  }

  void CompileWhile(const StructuredNode &NodeCopy,
                    const ControlContext &Ctx, int After) {
    if (Failed) {
      return;
    }
    int Outer = CurrentState;
    if (Outer == -1) {
      Outer = EnsureOpenState();
    }
    int Header = NewState();
    int BodyState = NewState();
    if (Failed) {
      return;
    }
    CloseState(Outer, BuildState::TermKind::Go, Header);

    PendingItem Guard;
    Guard.ItemKind = PendingItem::Kind::IfDispatch;
    Guard.Base.Kind = StructuredNodeKind::If;
    Guard.Base.Block = NodeCopy.Block;
    Guard.Base.Condition = NodeCopy.Condition;
    Guard.Base.ConditionTree = NodeCopy.ConditionTree;
    Guard.Base.ConditionNegated = NodeCopy.ConditionNegated;
    Guard.ThenArm = ArmSpec::StateArm(BodyState);
    Guard.ElseArm = ArmSpec::StateArm(After);
    States[Header].Items.push_back(std::move(Guard));
    CloseState(Header, BuildState::TermKind::Terminal);

    ControlContext BodyCtx = Ctx;
    Scope LoopScope;
    LoopScope.ScopeKind = Scope::Kind::Loop;
    LoopScope.BreakCont = After;
    LoopScope.LoopBreakTarget = NodeCopy.BreakTarget;
    BodyCtx.Scopes.push_back(LoopScope);
    BodyCtx.ContinueCont = Header;

    CurrentState = BodyState;
    if (NodeCopy.Body != InvalidNodeId) {
      CompileSubtree(NodeCopy.Body, BodyCtx, Header);
    } else if (!NodeCopy.Children.empty()) {
      CompileSequence(NodeCopy.Children, 0, BodyCtx, Header);
    } else {
      FinishAfter(Header);
    }
    CurrentState = -1;
  }

  void CompileDoWhile(const StructuredNode &NodeCopy,
                      const ControlContext &Ctx, int After) {
    if (Failed) {
      return;
    }
    int Outer = CurrentState;
    if (Outer == -1) {
      Outer = EnsureOpenState();
    }
    int CondState = -1;
    const bool HasCondAnchor =
        NodeCopy.Block != InvalidBlockId &&
        DoWhileCondAnchors.count(NodeCopy.Block) != 0;
    if (HasCondAnchor) {
      auto It = TargetState.find(NodeCopy.Block);
      if (It != TargetState.end() && It->second >= 0) {
        CondState = It->second;
      }
    }
    if (CondState < 0) {
      CondState = NewState();
      if (HasCondAnchor && NodeCopy.Block != InvalidBlockId) {
        TargetState[NodeCopy.Block] = CondState;
      }
    }
    int BodyState = NewState();
    if (Failed) {
      return;
    }
    CloseState(Outer, BuildState::TermKind::Go, BodyState);

    PendingItem Guard;
    Guard.ItemKind = PendingItem::Kind::IfDispatch;
    Guard.Base.Kind = StructuredNodeKind::If;
    Guard.Base.Block = NodeCopy.Block;
    Guard.Base.Condition = NodeCopy.Condition;
    Guard.Base.ConditionTree = NodeCopy.ConditionTree;
    Guard.Base.ConditionNegated = NodeCopy.ConditionNegated;
    Guard.ThenArm = ArmSpec::StateArm(BodyState);
    Guard.ElseArm = ArmSpec::StateArm(After);
    States[CondState].Items.push_back(std::move(Guard));
    CloseState(CondState, BuildState::TermKind::Terminal);

    ControlContext BodyCtx = Ctx;
    Scope LoopScope;
    LoopScope.ScopeKind = Scope::Kind::Loop;
    LoopScope.BreakCont = After;
    LoopScope.LoopBreakTarget = NodeCopy.BreakTarget;
    BodyCtx.Scopes.push_back(LoopScope);
    BodyCtx.ContinueCont = CondState;

    CurrentState = BodyState;
    if (NodeCopy.Body != InvalidNodeId) {
      CompileSubtree(NodeCopy.Body, BodyCtx, CondState);
    } else if (!NodeCopy.Children.empty()) {
      CompileSequence(NodeCopy.Children, 0, BodyCtx, CondState);
    } else {
      FinishAfter(CondState);
    }
    CurrentState = -1;
  }

  void CompileInfiniteLoop(const StructuredNode &NodeCopy,
                           const ControlContext &Ctx, int After) {
    if (Failed) {
      return;
    }
    int Outer = CurrentState;
    if (Outer == -1) {
      Outer = EnsureOpenState();
    }
    int BodyState = NewState();
    if (Failed) {
      return;
    }
    CloseState(Outer, BuildState::TermKind::Go, BodyState);

    ControlContext BodyCtx = Ctx;
    Scope LoopScope;
    LoopScope.ScopeKind = Scope::Kind::Loop;
    LoopScope.BreakCont = After;
    LoopScope.LoopBreakTarget = NodeCopy.BreakTarget;
    BodyCtx.Scopes.push_back(LoopScope);
    BodyCtx.ContinueCont = BodyState;

    CurrentState = BodyState;
    if (NodeCopy.Body != InvalidNodeId) {
      CompileSubtree(NodeCopy.Body, BodyCtx, BodyState);
    } else if (!NodeCopy.Children.empty()) {
      CompileSequence(NodeCopy.Children, 0, BodyCtx, BodyState);
    } else {
      FinishAfter(BodyState);
    }
    CurrentState = -1;
  }

  void CompileBreak(const StructuredNode &NodeCopy,
                    const ControlContext &Ctx) {
    if (Failed) {
      return;
    }
    int S = EnsureOpenState();
    if (!Ctx.Scopes.empty()) {
      const Scope &Top = Ctx.Scopes.back();
      if (Top.ScopeKind == Scope::Kind::Switch) {
        // CF-GKAT and BodyRender both treat any Break inside a Switch as a
        // natural exit from the switch, ignoring Node->Target.  The fallback
        // must follow the same contract instead of jumping to the target.
        CloseState(S, BuildState::TermKind::Go, Top.BreakCont);
        return;
      }
      if (NodeCopy.Target != InvalidBlockId &&
          Top.LoopBreakTarget != InvalidBlockId &&
          NodeCopy.Target != Top.LoopBreakTarget) {
        if (TargetState.count(NodeCopy.Target) != 0) {
          CloseState(S, BuildState::TermKind::Go,
                     anchorStateFor(NodeCopy.Target));
          return;
        }
        Failed = true;
      }
      CloseState(S, BuildState::TermKind::Go, Top.BreakCont);
      return;
    }
    if (NodeCopy.Target != InvalidBlockId &&
        TargetState.count(NodeCopy.Target) != 0) {
      CloseState(S, BuildState::TermKind::Go,
                 anchorStateFor(NodeCopy.Target));
      return;
    }
    Failed = true;
    CloseState(S, BuildState::TermKind::Go, ExitState);
  }

  void CompileContinue(const StructuredNode &NodeCopy,
                       const ControlContext &Ctx) {
    if (Failed) {
      return;
    }
    int S = EnsureOpenState();
    if (Ctx.ContinueCont >= 0) {
      CloseState(S, BuildState::TermKind::Go, Ctx.ContinueCont);
      return;
    }
    if (NodeCopy.Target != InvalidBlockId &&
        TargetState.count(NodeCopy.Target) != 0) {
      CloseState(S, BuildState::TermKind::Go,
                 anchorStateFor(NodeCopy.Target));
      return;
    }
    Failed = true;
    CloseState(S, BuildState::TermKind::Go, ExitState);
  }

  void CompileNode(NodeId Id, const ControlContext &Ctx, int After) {
    if (Failed) {
      return;
    }
    if (CompileDepth >= MaxDepth) {
      Failed = true;
      return;
    }
    CompileDepthGuard DepthGuard(CompileDepth);
    std::optional<int> AnchorState;
    auto AnchorIt = AnchorNodeToBlock.find(Id);
    if (AnchorIt != AnchorNodeToBlock.end() &&
        DoWhileCondAnchors.count(AnchorIt->second) == 0) {
      auto StateIt = TargetState.find(AnchorIt->second);
      if (StateIt != TargetState.end()) {
        AnchorState = StateIt->second;
      }
    }
    if (CurrentState == -1) {
      if (AnchorState.has_value()) {
        CurrentState = *AnchorState;
      } else {
        CurrentState = NewState();
      }
    }
    if (AnchorState.has_value() && CurrentState != *AnchorState) {
      CloseState(CurrentState, BuildState::TermKind::Go, *AnchorState);
      CurrentState = *AnchorState;
    }
    const StructuredNode *NodePtr = Tree.getNode(Id);
    if (NodePtr == nullptr) {
      return;
    }
    StructuredNode NodeCopy = *NodePtr;
    if (canInlineAtCompile(Id)) {
      PendingItem Item;
      Item.ItemKind = PendingItem::Kind::Atomic;
      Item.AtomicId = Id;
      States[CurrentState].Items.push_back(std::move(Item));
      if (definitelyExitsFunction(Id)) {
        CloseState(CurrentState, BuildState::TermKind::Terminal);
      }
      return;
    }
    switch (NodeCopy.Kind) {
    case StructuredNodeKind::Sequence:
      CompileSequence(NodeCopy.Children, 0, Ctx, After);
      return;
    case StructuredNodeKind::If:
      CompileIf(NodeCopy, Ctx, After);
      return;
    case StructuredNodeKind::Switch:
      CompileSwitch(NodeCopy, Ctx, After);
      return;
    case StructuredNodeKind::While:
      CompileWhile(NodeCopy, Ctx, After);
      return;
    case StructuredNodeKind::DoWhile:
      CompileDoWhile(NodeCopy, Ctx, After);
      return;
    case StructuredNodeKind::InfiniteLoop:
      CompileInfiniteLoop(NodeCopy, Ctx, After);
      return;
    case StructuredNodeKind::Goto:
      if (NodeCopy.Target == InvalidBlockId ||
          TargetState.count(NodeCopy.Target) == 0) {
        Failed = true;
        EmitGoState(ExitState);
      } else {
        EmitGoState(anchorStateFor(NodeCopy.Target));
      }
      return;
    case StructuredNodeKind::Break:
      CompileBreak(NodeCopy, Ctx);
      return;
    case StructuredNodeKind::Continue:
      CompileContinue(NodeCopy, Ctx);
      return;
    case StructuredNodeKind::Return:
    case StructuredNodeKind::Unreachable: {
      PendingItem Item;
      Item.ItemKind = PendingItem::Kind::Atomic;
      Item.AtomicId = Id;
      int S = EnsureOpenState();
      States[S].Items.push_back(std::move(Item));
      CloseState(S, BuildState::TermKind::Terminal);
      return;
    }
    default: {
      PendingItem Item;
      Item.ItemKind = PendingItem::Kind::Atomic;
      Item.AtomicId = Id;
      int S = EnsureOpenState();
      States[S].Items.push_back(std::move(Item));
      return;
    }
    }
  }

  NodeId MakeTransitionSequence(int TargetStateId) {
    StructuredNode Set;
    Set.Kind = StructuredNodeKind::SetIndicator;
    Set.IndicatorVar = FallbackIndicatorVar;
    Set.IndicatorValue = TargetStateId;
    NodeId SetId = Tree.addNode(std::move(Set));
    StructuredNode Cont;
    Cont.Kind = StructuredNodeKind::Continue;
    NodeId ContId = Tree.addNode(std::move(Cont));
    StructuredNode Seq;
    Seq.Kind = StructuredNodeKind::Sequence;
    Seq.Children = {SetId, ContId};
    return Tree.addNode(std::move(Seq));
  }

  void AppendTransition(std::vector<NodeId> &Out, int TargetStateId) {
    StructuredNode Set;
    Set.Kind = StructuredNodeKind::SetIndicator;
    Set.IndicatorVar = FallbackIndicatorVar;
    Set.IndicatorValue = TargetStateId;
    Out.push_back(Tree.addNode(std::move(Set)));
    StructuredNode Cont;
    Cont.Kind = StructuredNodeKind::Continue;
    Out.push_back(Tree.addNode(std::move(Cont)));
  }

  NodeId BuildArmBody(const ArmSpec &Arm) {
    std::vector<NodeId> Kids;
    if (Arm.Inline) {
      if (Arm.Atomic != InvalidNodeId) {
        Kids.push_back(Arm.Atomic);
      }
      if (!Arm.Terminates) {
        AppendTransition(Kids, Arm.After);
      }
    } else {
      AppendTransition(Kids, Arm.State);
    }
    if (Kids.empty()) {
      StructuredNode Seq;
      Seq.Kind = StructuredNodeKind::Sequence;
      return Tree.addNode(std::move(Seq));
    }
    if (Kids.size() == 1) {
      return Kids.front();
    }
    StructuredNode Seq;
    Seq.Kind = StructuredNodeKind::Sequence;
    Seq.Children = std::move(Kids);
    return Tree.addNode(std::move(Seq));
  }

  NodeId BuildItem(const PendingItem &Item) {
    if (Item.ItemKind == PendingItem::Kind::Atomic) {
      return Item.AtomicId;
    }
    if (Item.ItemKind == PendingItem::Kind::IfDispatch) {
      StructuredNode IfNode = Item.Base;
      IfNode.Kind = StructuredNodeKind::If;
      IfNode.Children.clear();
      IfNode.Then = BuildArmBody(Item.ThenArm);
      IfNode.Else = BuildArmBody(Item.ElseArm);
      return Tree.addNode(std::move(IfNode));
    }
    StructuredNode SwitchNode = Item.Base;
    SwitchNode.Kind = StructuredNodeKind::Switch;
    SwitchNode.Children.clear();
    if (SwitchNode.StructuredCases.size() != Item.CaseArms.size()) {
      Failed = true;
      return InvalidNodeId;
    }
    for (std::size_t I = 0; I < SwitchNode.StructuredCases.size(); ++I) {
      SwitchNode.StructuredCases[I].Body = BuildArmBody(Item.CaseArms[I]);
    }
    SwitchNode.Default = BuildArmBody(Item.DefaultArm);
    return Tree.addNode(std::move(SwitchNode));
  }

  NodeId BuildStateBody(int StateId) {
    if (Failed) {
      return InvalidNodeId;
    }
    std::vector<NodeId> Kids;
    for (const PendingItem &Item : States[StateId].Items) {
      NodeId ItemId = BuildItem(Item);
      if (ItemId == InvalidNodeId) {
        return InvalidNodeId;
      }
      Kids.push_back(ItemId);
    }
    BuildState &S = States[StateId];
    if (S.Term == BuildState::TermKind::Go) {
      AppendTransition(Kids, S.Target);
    } else if (S.Term == BuildState::TermKind::BreakRegion) {
      StructuredNode Break;
      Break.Kind = StructuredNodeKind::Break;
      Kids.push_back(Tree.addNode(std::move(Break)));
    } else if (S.Term == BuildState::TermKind::Open) {
      Failed = true;
      return InvalidNodeId;
    }
    if (Kids.empty()) {
      StructuredNode Seq;
      Seq.Kind = StructuredNodeKind::Sequence;
      return Tree.addNode(std::move(Seq));
    }
    if (Kids.size() == 1) {
      return Kids.front();
    }
    StructuredNode Seq;
    Seq.Kind = StructuredNodeKind::Sequence;
    Seq.Children = std::move(Kids);
    return Tree.addNode(std::move(Seq));
  }

  std::optional<NodeId> Finalize() {
    if (Failed) {
      return std::nullopt;
    }
    const int Count = static_cast<int>(States.size());
    std::vector<int> Resolve(Count);
    for (int I = 0; I < Count; ++I) {
      int Cur = I;
      std::set<int> Seen;
      while (Cur >= 0 && Cur < Count) {
        if (!Seen.insert(Cur).second) {
          Cur = I;
          break;
        }
        BuildState &S = States[Cur];
        if (S.Items.empty() && S.Term == BuildState::TermKind::Go &&
            S.Target != Cur) {
          Cur = S.Target;
          continue;
        }
        break;
      }
      Resolve[I] = Cur;
    }
    auto MapState = [&](int State) {
      return State >= 0 && State < Count ? Resolve[State] : State;
    };
    for (int I = 0; I < Count; ++I) {
      BuildState &S = States[I];
      if (S.Term == BuildState::TermKind::Go) {
        S.Target = MapState(S.Target);
      }
      for (PendingItem &Item : S.Items) {
        auto MapArm = [&](ArmSpec &Arm) {
          if (Arm.Inline) {
            Arm.After = MapState(Arm.After);
          } else {
            Arm.State = MapState(Arm.State);
          }
        };
        if (Item.ItemKind == PendingItem::Kind::IfDispatch) {
          MapArm(Item.ThenArm);
          MapArm(Item.ElseArm);
        } else if (Item.ItemKind == PendingItem::Kind::SwitchDispatch) {
          for (ArmSpec &Arm : Item.CaseArms) {
            MapArm(Arm);
          }
          MapArm(Item.DefaultArm);
        }
      }
    }
    int RootState = MapState(EntryState);
    std::set<int> Reachable;
    std::vector<int> Work;
    Work.push_back(RootState);
    while (!Work.empty()) {
      int S = Work.back();
      Work.pop_back();
      if (S < 0 || S >= Count || !Reachable.insert(S).second) {
        continue;
      }
      BuildState &BS = States[S];
      if (BS.Term == BuildState::TermKind::Go) {
        Work.push_back(BS.Target);
      }
      for (const PendingItem &Item : BS.Items) {
        auto PushArm = [&](const ArmSpec &Arm) {
          if (Arm.Inline) {
            if (!Arm.Terminates) {
              Work.push_back(Arm.After);
            }
          } else {
            Work.push_back(Arm.State);
          }
        };
        if (Item.ItemKind == PendingItem::Kind::IfDispatch) {
          PushArm(Item.ThenArm);
          PushArm(Item.ElseArm);
        } else if (Item.ItemKind == PendingItem::Kind::SwitchDispatch) {
          for (const ArmSpec &Arm : Item.CaseArms) {
            PushArm(Arm);
          }
          PushArm(Item.DefaultArm);
        }
      }
    }
    std::vector<int> Kept;
    Kept.push_back(RootState);
    for (int I = 0; I < Count; ++I) {
      if (I != RootState && Reachable.count(I) != 0) {
        Kept.push_back(I);
      }
    }
    std::map<int, int> FinalId;
    for (std::size_t I = 0; I < Kept.size(); ++I) {
      FinalId[Kept[I]] = static_cast<int>(I);
    }
    auto FinalState = [&](int State) {
      auto It = FinalId.find(State);
      if (It == FinalId.end()) {
        Failed = true;
        return 0;
      }
      return It->second;
    };
    for (int I : Kept) {
      BuildState &S = States[I];
      if (S.Term == BuildState::TermKind::Go) {
        S.Target = FinalState(S.Target);
      }
      for (PendingItem &Item : S.Items) {
        auto MapArm = [&](ArmSpec &Arm) {
          if (Arm.Inline) {
            if (!Arm.Terminates) {
              Arm.After = FinalState(Arm.After);
            }
          } else {
            Arm.State = FinalState(Arm.State);
          }
        };
        if (Item.ItemKind == PendingItem::Kind::IfDispatch) {
          MapArm(Item.ThenArm);
          MapArm(Item.ElseArm);
        } else if (Item.ItemKind == PendingItem::Kind::SwitchDispatch) {
          for (ArmSpec &Arm : Item.CaseArms) {
            MapArm(Arm);
          }
          MapArm(Item.DefaultArm);
        }
      }
    }
    if (Failed) {
      return std::nullopt;
    }
    FinalStateCount = Kept.size();

    std::vector<NodeId> StateBodyIds;
    StateBodyIds.reserve(Kept.size());
    for (int OldState : Kept) {
      NodeId BodyId = BuildStateBody(OldState);
      if (BodyId == InvalidNodeId || Failed) {
        return std::nullopt;
      }
      StateBodyIds.push_back(BodyId);
    }

    std::vector<NodeId> Guards;
    Guards.reserve(Kept.size());
    for (std::size_t I = 0; I < Kept.size(); ++I) {
      StructuredNode Guard;
      Guard.Kind = StructuredNodeKind::If;
      Guard.ConditionTree = makeStructuredConditionIndicatorEq(
          FallbackIndicatorVar, static_cast<int>(I));
      Guard.ConditionNegated = false;
      Guard.Then = StateBodyIds[I];
      NodeId GuardId = Tree.addNode(std::move(Guard));
      Guards.push_back(GuardId);
    }
    StructuredNode DispatcherBody;
    DispatcherBody.Kind = StructuredNodeKind::Sequence;
    DispatcherBody.Children = std::move(Guards);
    NodeId DispatcherBodyId = Tree.addNode(std::move(DispatcherBody));
    StructuredNode Loop;
    Loop.Kind = StructuredNodeKind::InfiniteLoop;
    Loop.Body = DispatcherBodyId;
    Loop.BreakTarget = InvalidBlockId;
    Loop.IsIndicatorFallback = true;
    NodeId LoopId = Tree.addNode(std::move(Loop));

    StructuredNode EntrySet;
    EntrySet.Kind = StructuredNodeKind::SetIndicator;
    EntrySet.IndicatorVar = FallbackIndicatorVar;
    EntrySet.IndicatorValue = 0;
    NodeId EntrySetId = Tree.addNode(std::move(EntrySet));
    StructuredNode Replacement;
    Replacement.Kind = StructuredNodeKind::Sequence;
    Replacement.Children = {EntrySetId, LoopId};
    return Tree.addNode(std::move(Replacement));
  }
};

void ReplaceNodeAtSlot(StructuredTree &Tree, const ParentSlot &Slot,
                       NodeId NewId) {
  if (Slot.Kind == SlotKind::Root || Slot.Parent == InvalidNodeId) {
    Tree.setRoot(NewId);
    return;
  }
  if (Slot.Parent >= Tree.nodes().size()) {
    return;
  }
  StructuredNode &Parent = Tree.nodes()[Slot.Parent];
  switch (Slot.Kind) {
  case SlotKind::ChildIndex:
    if (Slot.Index < Parent.Children.size()) {
      Parent.Children[Slot.Index] = NewId;
    }
    break;
  case SlotKind::Then:
    Parent.Then = NewId;
    break;
  case SlotKind::Else:
    Parent.Else = NewId;
    break;
  case SlotKind::Body:
    Parent.Body = NewId;
    break;
  case SlotKind::Default:
    Parent.Default = NewId;
    break;
  case SlotKind::StructuredCase:
    if (Slot.Index < Parent.StructuredCases.size()) {
      Parent.StructuredCases[Slot.Index].Body = NewId;
    }
    break;
  case SlotKind::Root:
    break;
  }
}

void CompactReachableTree(StructuredTree &Tree) {
  NodeId OldRoot = Tree.root();
  if (OldRoot == InvalidNodeId || Tree.getNode(OldRoot) == nullptr) {
    return;
  }
  std::vector<NodeId> Order;
  std::map<NodeId, NodeId> Remap;
  auto Visit = [&](auto &&Self, NodeId Id) -> void {
    if (Id == InvalidNodeId || Remap.count(Id) != 0) {
      return;
    }
    const StructuredNode *Node = Tree.getNode(Id);
    if (Node == nullptr) {
      return;
    }
    Remap[Id] = static_cast<NodeId>(Order.size());
    Order.push_back(Id);
    std::vector<ChildRef> Refs;
    collectChildRefs(*Node, Refs);
    for (const ChildRef &Ref : Refs) {
      Self(Self, Ref.Id);
    }
  };
  Visit(Visit, OldRoot);
  auto RemapId = [&](NodeId Id) {
    auto It = Remap.find(Id);
    return It == Remap.end() ? InvalidNodeId : It->second;
  };
  std::vector<StructuredNode> NewNodes;
  NewNodes.reserve(Order.size());
  for (NodeId OldId : Order) {
    StructuredNode Copy = *Tree.getNode(OldId);
    for (NodeId &Child : Copy.Children) {
      Child = RemapId(Child);
    }
    Copy.Then = RemapId(Copy.Then);
    Copy.Else = RemapId(Copy.Else);
    Copy.Body = RemapId(Copy.Body);
    Copy.Default = RemapId(Copy.Default);
    for (StructuredSwitchCase &Case : Copy.StructuredCases) {
      Case.Body = RemapId(Case.Body);
    }
    NewNodes.push_back(std::move(Copy));
  }
  NodeId NewRoot = RemapId(OldRoot);
  Tree.nodes() = std::move(NewNodes);
  Tree.setRoot(NewRoot);
}

} // namespace

IndicatorFallbackStats
runIndicatorFallback(const StructuredCFG &Cfg, StructuredTree &Tree) {
  (void)Cfg;
  const std::size_t SavedNodeCount = Tree.nodes().size();
  auto Fail = [&]() -> IndicatorFallbackStats {
    if (Tree.nodes().size() > SavedNodeCount) {
      Tree.nodes().resize(SavedNodeCount);
    }
    IndicatorFallbackStats FailedStats;
    FailedStats.Failed = true;
    return FailedStats;
  };
  if (Tree.root() == InvalidNodeId || Tree.getNode(Tree.root()) == nullptr) {
    return IndicatorFallbackStats{};
  }
  TreeAnalysis Analysis(Tree);
  if (Analysis.Failed) {
    return Fail();
  }
  if (Analysis.ResidualSites.empty()) {
    return IndicatorFallbackStats{};
  }

  auto ComputeClosure = [&](NodeId Start, NodeId &RootOut) -> bool {
    NodeId R = Start;
    if (R == InvalidNodeId) {
      return false;
    }
    bool Changed = true;
    while (Changed) {
      Changed = false;
      for (NodeId Id : Analysis.Order) {
        if (!Analysis.isDescendant(R, Id)) {
          continue;
        }
        auto SiteIt = Analysis.Sites.find(Id);
        if (SiteIt != Analysis.Sites.end()) {
          const ControlSite &Site = SiteIt->second;
          if (Site.SiteKind == ControlSite::Kind::SwitchTargetedBreak) {
            // A Break inside a Switch follows CF-GKAT/BodyRender natural
            // switch-exit semantics; its Target is ignored and must not pull
            // an unrelated anchor into the region.
          } else {
            std::optional<TreeAnalysis::AnchorResolution> Anchor =
                Analysis.anchorFor(Site.Target);
            if (!Anchor.has_value()) {
              return false;
            }
            if (!Analysis.isDescendant(R, Anchor->Id)) {
              R = Analysis.lca(R, Anchor->Id);
              Changed = true;
              break;
            }
          }
        }
        const StructuredNode *Node = Tree.getNode(Id);
        if (Node == nullptr) {
          continue;
        }
        const NodeMeta &M = Analysis.Meta[Id];
        if (Node->Kind == StructuredNodeKind::Break) {
          if (M.Context.InSwitch) {
            if (M.Context.BreakOwner == InvalidNodeId) {
              return false;
            }
            if (M.Context.BreakOwner != InvalidNodeId &&
                !Analysis.isDescendant(R, M.Context.BreakOwner)) {
              R = Analysis.lca(R, M.Context.BreakOwner);
              Changed = true;
              break;
            }
          } else if (M.Context.InLoop) {
            bool TargetedGoto =
                Node->Target != InvalidBlockId &&
                M.Context.LoopBreakTarget != InvalidBlockId &&
                Node->Target != M.Context.LoopBreakTarget;
            if (!TargetedGoto && M.Context.BreakOwner != InvalidNodeId &&
                !Analysis.isDescendant(R, M.Context.BreakOwner)) {
              R = Analysis.lca(R, M.Context.BreakOwner);
              Changed = true;
              break;
            }
          }
        } else if (Node->Kind == StructuredNodeKind::Continue &&
                   M.Context.InLoop && M.Context.ContinueOwner != InvalidNodeId &&
                   !Analysis.isDescendant(R, M.Context.ContinueOwner)) {
          R = Analysis.lca(R, M.Context.ContinueOwner);
          Changed = true;
          break;
        }
      }
    }
    RootOut = R;
    return true;
  };

  std::vector<NodeId> CandidateRoots;
  for (NodeId SiteId : Analysis.Order) {
    if (Analysis.ResidualSites.count(SiteId) == 0) {
      continue;
    }
    NodeId R = InvalidNodeId;
    if (!ComputeClosure(SiteId, R) || R == InvalidNodeId) {
      return Fail();
    }
    CandidateRoots.push_back(R);
  }
  std::sort(CandidateRoots.begin(), CandidateRoots.end());
  CandidateRoots.erase(
      std::unique(CandidateRoots.begin(), CandidateRoots.end()),
      CandidateRoots.end());
  std::vector<NodeId> RegionRoots;
  for (NodeId R : CandidateRoots) {
    bool Covered = false;
    for (NodeId Other : CandidateRoots) {
      if (Other != R && Analysis.isDescendant(Other, R)) {
        Covered = true;
        break;
      }
    }
    if (!Covered) {
      RegionRoots.push_back(R);
    }
  }
  if (RegionRoots.empty()) {
    return IndicatorFallbackStats{};
  }

  struct RegionPlan {
    NodeId Root = InvalidNodeId;
    ParentSlot Slot;
    std::map<BlockId, NodeId> Anchors;
    std::set<BlockId> DoWhileCondAnchors;
  };
  std::vector<RegionPlan> Plans;
  for (NodeId R : RegionRoots) {
    RegionPlan Plan;
    Plan.Root = R;
    Plan.Slot = Analysis.Meta[R].Parent;
    for (NodeId Id : Analysis.Order) {
      if (!Analysis.isDescendant(R, Id)) {
        continue;
      }
      auto SiteIt = Analysis.Sites.find(Id);
      if (SiteIt == Analysis.Sites.end()) {
        continue;
      }
      const ControlSite &Site = SiteIt->second;
      if (Site.SiteKind == ControlSite::Kind::SwitchTargetedBreak) {
        continue;
      }
      std::optional<TreeAnalysis::AnchorResolution> Anchor =
          Analysis.anchorFor(Site.Target);
      if (!Anchor.has_value()) {
        return Fail();
      }
      if (!Analysis.isDescendant(R, Anchor->Id)) {
        return Fail();
      }
      Plan.Anchors[Site.Target] = Anchor->Id;
      if (Anchor->DoWhileCond) {
        Plan.DoWhileCondAnchors.insert(Site.Target);
      }
    }
    Plans.push_back(std::move(Plan));
  }

  struct PendingReplace {
    ParentSlot Slot;
    NodeId Replacement = InvalidNodeId;
  };
  std::vector<PendingReplace> Replacements;
  std::vector<std::size_t> RegionStateCounts;
  for (const RegionPlan &Plan : Plans) {
    RegionLowerer Lowerer(Tree, Plan.Root, Analysis, Plan.Anchors,
                          Plan.DoWhileCondAnchors);
    std::optional<NodeId> Replacement = Lowerer.Run();
    if (!Replacement.has_value()) {
      return Fail();
    }
    Replacements.push_back({Plan.Slot, *Replacement});
    RegionStateCounts.push_back(Lowerer.stateCount());
  }
  for (const PendingReplace &Replacement : Replacements) {
    ReplaceNodeAtSlot(Tree, Replacement.Slot, Replacement.Replacement);
  }
  CompactReachableTree(Tree);
  IndicatorFallbackStats Stats;
  Stats.RegionCount = Replacements.size();
  for (std::size_t StateCount : RegionStateCounts) {
    Stats.StateCount += StateCount;
    Stats.MaxRegionStates = std::max(Stats.MaxRegionStates, StateCount);
  }
  Stats.IndicatorVars.insert(FallbackIndicatorVar);
  Stats.Changed = Stats.RegionCount > 0;
  return Stats;
}

} // namespace notdec::backend::structuring
