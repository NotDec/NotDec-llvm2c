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
