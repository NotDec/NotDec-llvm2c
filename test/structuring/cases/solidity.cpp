// Solidity 后端的表达式/语句渲染
//
// 用例来自原 structuring_analysis_test.cpp；夹具在
// structuring_analysis_test_helpers.h，调用顺序在 main 里保持原样。

#include "structuring_analysis_test_helpers.h"

void testSolidityBodyBuilderRendersVirtualBlockBodySource() {
  using namespace notdec::backend::solidity;

  std::vector<BodyBuilder::Payload> Payloads = {
      Statement{CommentStatement{"copy-body"}}};
  StructuredTree Tree;

  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;

  StructuredNode Label;
  Label.Kind = StructuredNodeKind::Label;
  Label.Block = 20;
  Root.Children.push_back(Tree.addNode(std::move(Label)));

  StructuredNode Body;
  Body.Kind = StructuredNodeKind::BasicBlock;
  Body.Block = 20;
  Body.Statements.push_back({0});
  Root.Children.push_back(Tree.addNode(std::move(Body)));

  Tree.setRoot(Tree.addNode(std::move(Root)));

  std::vector<std::string> Out = renderSolidityBodyLines(
      BodyBuilder::renderStructuredBody(Tree, Payloads));
  assert(std::find(Out.begin(), Out.end(), "// block_20:") != Out.end());
  assert(std::find(Out.begin(), Out.end(), "copy-body") != Out.end());
}
void testSolidityBodyBuilderRendersSyntheticForwarder() {
  using namespace notdec::backend::solidity;

  std::vector<BodyBuilder::Payload> Payloads;
  StructuredTree Tree;

  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;

  StructuredNode Label;
  Label.Kind = StructuredNodeKind::Label;
  Label.Block = 20;
  Root.Children.push_back(Tree.addNode(std::move(Label)));

  StructuredNode Body;
  Body.Kind = StructuredNodeKind::BasicBlock;
  Body.Block = 20;
  Root.Children.push_back(Tree.addNode(std::move(Body)));

  StructuredNode Goto;
  Goto.Kind = StructuredNodeKind::Goto;
  Goto.Target = 10;
  Root.Children.push_back(Tree.addNode(std::move(Goto)));

  Tree.setRoot(Tree.addNode(std::move(Root)));

  std::vector<std::string> Out = renderSolidityBodyLines(
      BodyBuilder::renderStructuredBody(Tree, Payloads));
  assert(std::find(Out.begin(), Out.end(), "// block_20:") != Out.end());
  assert(std::find(Out.begin(), Out.end(), "// goto block_10") != Out.end());
  assert(std::find(Out.begin(), Out.end(), "unknown") == Out.end());
}
void testSolidityBodyBuilderReadsSharedPhiAssignments() {
  llvm::LLVMContext Context;
  llvm::Module Module("solidity-shared-phi-test", Context);
  llvm::Function *F = makeSharedPhiFunction(Context, Module);

  std::vector<std::string> Out = renderSolidityBodyLines(
      notdec::backend::solidity::BodyBuilder::readBody(*F));

  assert(containsLineSubstring(Out, "x = a;"));
  assert(containsLineSubstring(Out, "x = b;"));
}
void testSolidityBodyBuilderReadsSwitchSharedPhiAssignments() {
  llvm::LLVMContext Context;
  llvm::Module Module("solidity-switch-shared-phi-test", Context);
  llvm::Function *F = makeSharedPhiSwitchFunction(Context, Module);

  std::vector<std::string> Out = renderSolidityBodyLines(
      notdec::backend::solidity::BodyBuilder::readBody(*F));

  // The switch arms reach the shared phi block through the dephication edge
  // blocks, which assign the phi's variable per case.  The SAILR pipeline folds
  // the shared block into the surrounding sequence instead of duplicating it,
  // so the surviving merge reads the same variable back; both the assignment
  // targets and the read need the declared local (no "_copyN" rename is
  // materialized for this shape).
  assert(containsLineSubstring(Out, "uint256 p;"));
  assert(containsLineSubstring(Out, "p = a;"));
  assert(containsLineSubstring(Out, "p = b;"));
  assert(containsLineSubstring(Out, "return p;"));
  assert(!containsLineSubstring(Out, "TODO: unresolved value: p"));
}
void testSolidityBodyBuilderRewritesCopiedDephicationVVars() {
  using notdec::backend::solidity::Block;
  using notdec::backend::solidity::BodyBuilder;
  using notdec::backend::solidity::IfStatement;
  using notdec::backend::solidity::Statement;

  std::vector<std::pair<std::string, std::string>> Copies = {{"p", "p_copy1"}};

  // "p = a;" is rewritten to the dephication copy variable.
  assert(containsLineSubstring(
      renderSolidityPayloadLines(BodyBuilder::rewriteCopiedDephicationVVars(
          solAssignment("p", "a"), Copies)),
      "p_copy1 = a;"));

  // The same rewrite reaches an if condition, mirroring "if (p) {".
  Statement IfStmt = Statement{IfStatement{
      solIdentifier("p"),
      std::make_shared<Block>(Block{}),
      nullptr}};
  assert(containsLineSubstring(
      renderSolidityPayloadLines(
          BodyBuilder::rewriteCopiedDephicationVVars(IfStmt, Copies)),
      "if (p_copy1) {"));

  // A different identifier that merely contains "p" is left alone.
  assert(containsLineSubstring(
      renderSolidityPayloadLines(BodyBuilder::rewriteCopiedDephicationVVars(
          solAssignment("panic", "p_copy0"), Copies)),
      "panic = p_copy0;"));
}

void testSolidityBodyRenderSwitchBreakInsideLoop() {
  using namespace notdec::backend::solidity;

  auto MakeBreak = [](StructuredNodeKind Kind, BlockId Target = InvalidBlockId) {
    StructuredNode Node;
    Node.Kind = Kind;
    Node.Target = Target;
    return Node;
  };
  auto MakePayloadBlock = [](BlockId Block, PayloadId Payload) {
    StructuredNode Node;
    Node.Kind = StructuredNodeKind::BasicBlock;
    Node.Block = Block;
    Node.Statements.push_back(PayloadRef{Payload});
    return Node;
  };

  {
    std::vector<BodyBuilder::Payload> Payloads = {
        Expression{LiteralExpr{"true", ""}},
        Expression{IdentifierExpr{"selector"}},
        Expression{LiteralExpr{"1", ""}},
        Expression{LiteralExpr{"2", ""}},
        Statement{CommentStatement{"case-one"}},
        Statement{CommentStatement{"case-two"}},
        Statement{CommentStatement{"default"}},
    };
    StructuredTree Tree;
    StructuredNode Case1Body;
    Case1Body.Kind = StructuredNodeKind::Sequence;
    Case1Body.Children.push_back(Tree.addNode(MakePayloadBlock(101, 4)));
    Case1Body.Children.push_back(Tree.addNode(MakeBreak(
        StructuredNodeKind::Break)));
    NodeId Case1Id = Tree.addNode(std::move(Case1Body));

    StructuredNode Case2Body;
    Case2Body.Kind = StructuredNodeKind::Sequence;
    Case2Body.Children.push_back(Tree.addNode(MakePayloadBlock(102, 5)));
    Case2Body.Children.push_back(Tree.addNode(MakeBreak(
        StructuredNodeKind::Break, 7)));
    NodeId Case2Id = Tree.addNode(std::move(Case2Body));

    StructuredNode DefaultBody;
    DefaultBody.Kind = StructuredNodeKind::Sequence;
    DefaultBody.Children.push_back(Tree.addNode(MakePayloadBlock(103, 6)));
    DefaultBody.Children.push_back(Tree.addNode(MakeBreak(
        StructuredNodeKind::Break)));
    NodeId DefaultId = Tree.addNode(std::move(DefaultBody));

    StructuredNode SwitchNode;
    SwitchNode.Kind = StructuredNodeKind::Switch;
    SwitchNode.Block = 2;
    SwitchNode.Condition = PayloadRef{1};
    SwitchNode.DefaultTarget = 20;
    SwitchNode.Default = DefaultId;
    SwitchNode.StructuredCases.push_back(
        {PayloadRef{2}, 10, Case1Id});
    SwitchNode.StructuredCases.push_back(
        {PayloadRef{3}, 11, Case2Id});
    NodeId SwitchId = Tree.addNode(std::move(SwitchNode));

    StructuredNode LoopBody;
    LoopBody.Kind = StructuredNodeKind::Sequence;
    LoopBody.Children.push_back(SwitchId);
    NodeId LoopBodyId = Tree.addNode(std::move(LoopBody));

    StructuredNode WhileNode;
    WhileNode.Kind = StructuredNodeKind::While;
    WhileNode.Block = 1;
    WhileNode.Condition = PayloadRef{0};
    WhileNode.BreakTarget = 9;
    WhileNode.Body = LoopBodyId;
    NodeId WhileId = Tree.addNode(std::move(WhileNode));

    StructuredNode Root;
    Root.Kind = StructuredNodeKind::Sequence;
    Root.Children.push_back(WhileId);
    Tree.setRoot(Tree.addNode(std::move(Root)));

    std::vector<std::string> Out = renderSolidityBodyLines(
        BodyBuilder::renderStructuredBody(Tree, Payloads));
    assert(containsLineSubstring(Out, "while (true)"));
    assert(containsLineSubstring(Out, "selector) == (1"));
    assert(containsLineSubstring(Out, "selector) == (2"));
    // A plain switch-arm Break must vanish in the if/else chain instead of
    // breaking the enclosing loop; a distinct targeted Break stays explicit.
    assert(!containsLineSubstring(Out, "break;"));
    assert(containsLineSubstring(Out, "// goto block_7"));
  }

  {
    std::vector<BodyBuilder::Payload> Payloads = {
        Expression{LiteralExpr{"true", ""}},
    };
    StructuredTree Tree;
    StructuredNode Body;
    Body.Kind = StructuredNodeKind::Sequence;
    Body.Children.push_back(Tree.addNode(MakeBreak(
        StructuredNodeKind::Break, 3)));
    Body.Children.push_back(Tree.addNode(MakeBreak(
        StructuredNodeKind::Break, 9)));
    NodeId BodyId = Tree.addNode(std::move(Body));

    StructuredNode WhileNode;
    WhileNode.Kind = StructuredNodeKind::While;
    WhileNode.Block = 1;
    WhileNode.Condition = PayloadRef{0};
    WhileNode.BreakTarget = 9;
    WhileNode.Body = BodyId;
    NodeId WhileId = Tree.addNode(std::move(WhileNode));

    StructuredNode Root;
    Root.Kind = StructuredNodeKind::Sequence;
    Root.Children.push_back(WhileId);
    Tree.setRoot(Tree.addNode(std::move(Root)));

    std::vector<std::string> Out = renderSolidityBodyLines(
        BodyBuilder::renderStructuredBody(Tree, Payloads));
    // Distinct loop break target is not a plain break; matching BreakTarget is.
    assert(containsLineSubstring(Out, "// goto block_3"));
    assert(containsLineSubstring(Out, "break;"));
    assert(!containsLineSubstring(Out, "// goto block_9"));
  }
}
