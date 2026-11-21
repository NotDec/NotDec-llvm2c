// goto 管理（GotoManager、GotoStructurer）
//
// 用例来自原 structuring_analysis_test.cpp；夹具在
// structuring_analysis_test_helpers.h，调用顺序在 main 里保持原样。

#include "structuring_analysis_test_helpers.h"

void testGotoManagerCollectsSequenceGotoSources() {
  StructuredTree Tree;
  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;

  StructuredNode Body;
  Body.Kind = StructuredNodeKind::BasicBlock;
  Body.Block = 10;
  Root.Children.push_back(Tree.addNode(std::move(Body)));

  StructuredNode Goto;
  Goto.Kind = StructuredNodeKind::Goto;
  Goto.Target = 20;
  Root.Children.push_back(Tree.addNode(std::move(Goto)));

  Tree.setRoot(Tree.addNode(std::move(Root)));

  GotoManager Manager = GotoManager::collect(Tree);
  assert(Manager.size() == 1);
  assert(Manager.isGotoEdge(10, 20));
  assert(!Manager.isGotoEdge(20, 10));
  std::vector<StructuredGoto> Gotos = Manager.gotosInBlock(10);
  assert(Gotos.size() == 1);
  assert(Gotos.front().Source == 10);
  assert(Gotos.front().Target == 20);
}
void testGotoManagerCollectsIfGotoSources() {
  StructuredTree Tree;
  StructuredNode Goto;
  Goto.Kind = StructuredNodeKind::Goto;
  Goto.Target = 30;
  NodeId GotoId = Tree.addNode(std::move(Goto));

  StructuredNode IfNode;
  IfNode.Kind = StructuredNodeKind::If;
  IfNode.Block = 11;
  IfNode.Then = GotoId;

  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;
  Root.Children.push_back(Tree.addNode(std::move(IfNode)));
  Tree.setRoot(Tree.addNode(std::move(Root)));

  GotoManager Manager = GotoManager::collect(Tree);
  assert(Manager.size() == 1);
  assert(Manager.isGotoEdge(11, 30));
  assert(Manager.gotosInBlock(10).empty());
}
void testGotoManagerCollectsSwitchGotoEdgeKinds() {
  StructuredTree Tree;

  StructuredNode DefaultGoto;
  DefaultGoto.Kind = StructuredNodeKind::Goto;
  DefaultGoto.Target = 20;
  NodeId DefaultId = Tree.addNode(std::move(DefaultGoto));

  StructuredNode CaseGoto;
  CaseGoto.Kind = StructuredNodeKind::Goto;
  CaseGoto.Target = 30;
  NodeId CaseId = Tree.addNode(std::move(CaseGoto));

  StructuredNode Switch;
  Switch.Kind = StructuredNodeKind::Switch;
  Switch.Block = 10;
  Switch.Default = DefaultId;
  Switch.StructuredCases.push_back({{}, 30, CaseId});
  Tree.setRoot(Tree.addNode(std::move(Switch)));

  GotoManager Manager = GotoManager::collect(Tree);
  assert(Manager.size() == 2);

  std::vector<StructuredGoto> Gotos = Manager.gotosInBlock(10);
  assert(Gotos.size() == 1);
  bool SawDefault = false;
  for (const StructuredGoto &Goto : Gotos) {
    if (Goto.Target == 20) {
      SawDefault = Goto.EdgeKind == StructuredGotoEdgeKind::SwitchDefault;
    }
  }
  assert(SawDefault);

  Gotos = Manager.gotosInBlock(30);
  assert(Gotos.size() == 1);
  bool SawCase = false;
  for (const StructuredGoto &Goto : Gotos) {
    if (Goto.Target == 30) {
      SawCase = Goto.EdgeKind == StructuredGotoEdgeKind::SwitchCase;
    }
  }
  assert(SawCase);
}
void testGotoManagerKeepsSwitchEdgeKindsThroughLinearBodies() {
  StructuredTree Tree;

  StructuredNode DefaultBody;
  DefaultBody.Kind = StructuredNodeKind::Sequence;

  StructuredNode DefaultBlock;
  DefaultBlock.Kind = StructuredNodeKind::BasicBlock;
  DefaultBlock.Block = 20;
  DefaultBody.Children.push_back(Tree.addNode(std::move(DefaultBlock)));

  StructuredNode DefaultGoto;
  DefaultGoto.Kind = StructuredNodeKind::Goto;
  DefaultGoto.Target = 50;
  DefaultBody.Children.push_back(Tree.addNode(std::move(DefaultGoto)));
  NodeId DefaultId = Tree.addNode(std::move(DefaultBody));

  StructuredNode CaseBody;
  CaseBody.Kind = StructuredNodeKind::Sequence;

  StructuredNode CaseBlock;
  CaseBlock.Kind = StructuredNodeKind::BasicBlock;
  CaseBlock.Block = 30;
  CaseBody.Children.push_back(Tree.addNode(std::move(CaseBlock)));

  StructuredNode CaseGoto;
  CaseGoto.Kind = StructuredNodeKind::Goto;
  CaseGoto.Target = 60;
  CaseBody.Children.push_back(Tree.addNode(std::move(CaseGoto)));
  NodeId CaseId = Tree.addNode(std::move(CaseBody));

  StructuredNode Switch;
  Switch.Kind = StructuredNodeKind::Switch;
  Switch.Block = 10;
  Switch.Default = DefaultId;
  Switch.StructuredCases.push_back({{}, 30, CaseId});
  Tree.setRoot(Tree.addNode(std::move(Switch)));

  GotoManager Manager = GotoManager::collect(Tree);
  assert(Manager.size() == 2);

  std::vector<StructuredGoto> DefaultGotos = Manager.gotosInBlock(20);
  assert(DefaultGotos.size() == 1);
  assert(DefaultGotos.front().Target == 50);
  assert(DefaultGotos.front().EdgeKind ==
         StructuredGotoEdgeKind::SwitchDefault);

  std::vector<StructuredGoto> CaseGotos = Manager.gotosInBlock(30);
  assert(CaseGotos.size() == 1);
  assert(CaseGotos.front().Target == 60);
  assert(CaseGotos.front().EdgeKind == StructuredGotoEdgeKind::SwitchCase);
}
void testGotoManagerDoesNotDoubleCountSwitchHelperChildren() {
  StructuredTree Tree;

  StructuredNode DefaultGoto;
  DefaultGoto.Kind = StructuredNodeKind::Goto;
  DefaultGoto.Target = 20;
  NodeId DefaultId = Tree.addNode(std::move(DefaultGoto));

  StructuredNode CaseGoto;
  CaseGoto.Kind = StructuredNodeKind::Goto;
  CaseGoto.Target = 30;
  NodeId CaseId = Tree.addNode(std::move(CaseGoto));

  StructuredNode Switch;
  Switch.Kind = StructuredNodeKind::Switch;
  Switch.Block = 10;
  Switch.Default = DefaultId;
  Switch.StructuredCases.push_back({{}, 30, CaseId});
  Switch.Children.push_back(DefaultId);
  Switch.Children.push_back(CaseId);
  Tree.setRoot(Tree.addNode(std::move(Switch)));

  GotoManager Manager = GotoManager::collect(Tree);
  assert(Manager.size() == 2);

  std::vector<StructuredGoto> DefaultGotos = Manager.gotosInBlock(10);
  assert(DefaultGotos.size() == 1);
  assert(DefaultGotos.front().Target == 20);
  assert(DefaultGotos.front().EdgeKind ==
         StructuredGotoEdgeKind::SwitchDefault);

  std::vector<StructuredGoto> CaseGotos = Manager.gotosInBlock(30);
  assert(CaseGotos.size() == 1);
  assert(CaseGotos.front().Target == 30);
  assert(CaseGotos.front().EdgeKind == StructuredGotoEdgeKind::SwitchCase);
}
void testGotoStructurerRendersVirtualBlockBodySource() {
  StructuredCFG Cfg;
  CFGBlock Source = block(10, {});
  Source.Statements.push_back({7});
  Cfg.addBlock(std::move(Source));

  CFGBlock Virtual = block(20, {});
  Virtual.BodyBlock = 10;
  Cfg.addBlock(std::move(Virtual));

  StructuredTree Tree = GotoStructurer().structure(Cfg);
  bool FoundVirtualBody = false;
  for (const StructuredNode &Node : Tree.nodes()) {
    if (Node.Kind == StructuredNodeKind::BasicBlock && Node.Block == 20) {
      FoundVirtualBody = true;
      assert(hasSinglePayload(Node.Statements, 7));
    }
  }
  assert(FoundVirtualBody);
}
void testGotoStructurerRendersSyntheticForwarder() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(10, {}));
  BlockId Synthetic = Cfg.createSyntheticBlock({10});

  StructuredTree Tree = GotoStructurer().structure(Cfg);
  bool FoundSyntheticBody = false;
  for (const StructuredNode &Node : Tree.nodes()) {
    if (Node.Kind == StructuredNodeKind::BasicBlock &&
        Node.Block == Synthetic) {
      FoundSyntheticBody = true;
      assert(Node.Statements.empty());
    }
  }

  assert(FoundSyntheticBody);
}
void testGotoStructurerRendersSyntheticGoto() {
  StructuredCFG Cfg;
  Cfg.addBlock(block(10, {}));
  BlockId Synthetic = Cfg.createSyntheticGotoEdge(20, 10);

  StructuredTree Tree = GotoStructurer().structure(Cfg);
  bool FoundSyntheticBody = false;
  std::size_t SyntheticGotoCount = 0;
  for (const StructuredNode &Node : Tree.nodes()) {
    if (Node.Kind == StructuredNodeKind::BasicBlock &&
        Node.Block == Synthetic) {
      FoundSyntheticBody = true;
      assert(Node.Statements.empty());
    }
    if (Node.Kind == StructuredNodeKind::Goto && Node.Target == 10) {
      ++SyntheticGotoCount;
    }
  }

  assert(FoundSyntheticBody);
  assert(SyntheticGotoCount == 1);
}
