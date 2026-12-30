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

namespace {

std::vector<std::string> renderConditionTreeFixture(
    const StructuredConditionPtr &Condition, bool Negated) {
  using namespace notdec::backend::solidity;

  std::vector<BodyBuilder::Payload> Payloads = {
      Expression{IdentifierExpr{"a"}},
      Expression{IdentifierExpr{"b"}},
      Expression{IdentifierExpr{"c"}},
      Expression{IdentifierExpr{"d"}},
      Statement{CommentStatement{"body"}},
  };
  StructuredTree Tree;
  StructuredNode Root;
  Root.Kind = StructuredNodeKind::Sequence;

  StructuredNode IfNode;
  IfNode.Kind = StructuredNodeKind::If;
  IfNode.Block = 10;
  IfNode.ConditionTree = Condition;
  IfNode.ConditionNegated = Negated;
  IfNode.TrueTarget = 11;
  IfNode.FalseTarget = 12;

  StructuredNode ThenBody;
  ThenBody.Kind = StructuredNodeKind::BasicBlock;
  ThenBody.Block = 11;
  ThenBody.Statements.push_back(PayloadRef{4});
  IfNode.Then = Tree.addNode(std::move(ThenBody));

  Root.Children.push_back(Tree.addNode(std::move(IfNode)));
  Tree.setRoot(Tree.addNode(std::move(Root)));
  return renderSolidityBodyLines(
      BodyBuilder::renderStructuredBody(Tree, Payloads));
}

} // namespace

void testSolidityBodyRenderStructuredConditionTree() {
  StructuredConditionPtr A = makeStructuredConditionLeaf(PayloadRef{0}, 0);
  StructuredConditionPtr B = makeStructuredConditionLeaf(PayloadRef{1}, 0);
  StructuredConditionPtr C = makeStructuredConditionLeaf(PayloadRef{2}, 0);
  StructuredConditionPtr D = makeStructuredConditionLeaf(PayloadRef{3}, 0);

  StructuredConditionPtr OrAnd =
      makeStructuredConditionOr(makeStructuredConditionAnd(A, B),
                                makeStructuredConditionAnd(C, D));
  std::vector<std::string> OrLines =
      renderConditionTreeFixture(OrAnd, false);
  assert(containsLineSubstring(OrLines, "if (a && b || c && d)"));

  StructuredConditionPtr AndOr =
      makeStructuredConditionAnd(makeStructuredConditionOr(A, B), C);
  std::vector<std::string> AndLines =
      renderConditionTreeFixture(AndOr, false);
  assert(containsLineSubstring(AndLines, "if ((a || b) && c)"));

  std::vector<std::string> NegatedLines =
      renderConditionTreeFixture(OrAnd, true);
  assert(containsLineSubstring(
      NegatedLines, "if (!(a && b || c && d))"));

  StructuredConditionPtr NegLeaf =
      makeStructuredConditionLeaf(PayloadRef{0}, 0, /*Negated=*/true);
  std::vector<std::string> LeafLines =
      renderConditionTreeFixture(NegLeaf, false);
  assert(containsLineSubstring(LeafLines, "if (!a)"));
}

namespace {

llvm::Function *
makeMixedShortCircuitFunction(llvm::LLVMContext &Context, llvm::Module &Module,
                              bool LeftUnchecked) {
  llvm::Type *I256 = llvm::Type::getIntNTy(Context, 256);
  llvm::Type *Void = llvm::Type::getVoidTy(Context);
  auto *Marker = llvm::Function::Create(
      llvm::FunctionType::get(Void, {I256, I256, I256}, false),
      llvm::GlobalValue::ExternalLinkage,
      "notdec_solidity_rewrite_checked_add", Module);
  auto *F = llvm::Function::Create(
      llvm::FunctionType::get(I256, {I256, I256, I256, I256, I256}, false),
      llvm::GlobalValue::ExternalLinkage,
      LeftUnchecked ? "mixed_left_unchecked" : "mixed_right_unchecked",
      Module);
  auto ArgIt = F->arg_begin();
  llvm::Value *A = &*ArgIt++;
  A->setName("a");
  llvm::Value *B = &*ArgIt++;
  B->setName("b");
  llvm::Value *C = &*ArgIt++;
  C->setName("c");
  llvm::Value *D = &*ArgIt++;
  D->setName("d");
  llvm::Value *Z = &*ArgIt++;
  Z->setName("z");

  auto *Entry = llvm::BasicBlock::Create(Context, "entry", F);
  auto *B1 = llvm::BasicBlock::Create(Context, "b1", F);
  auto *Then = llvm::BasicBlock::Create(Context, "then", F);
  auto *Else = llvm::BasicBlock::Create(Context, "else", F);

  llvm::IRBuilder<> Builder(Context);
  Builder.SetInsertPoint(Entry);
  llvm::Value *H = Builder.CreateAdd(A, B, "h");
  if (!LeftUnchecked) {
    Builder.CreateCall(Marker, {A, B, H});
  }
  llvm::Value *HCond =
      Builder.CreateICmpNE(H, llvm::ConstantInt::get(I256, 0), "hcond");
  Builder.CreateCondBr(HCond, B1, Else);

  Builder.SetInsertPoint(B1);
  llvm::Value *Sum = Builder.CreateAdd(C, D, "sum");
  if (LeftUnchecked) {
    Builder.CreateCall(Marker, {C, D, Sum});
  }
  llvm::Value *FCond = Builder.CreateICmpUGT(Sum, Z, "fcond");
  Builder.CreateCondBr(FCond, Then, Else);

  Builder.SetInsertPoint(Then);
  Builder.CreateRet(llvm::ConstantInt::get(I256, 1));
  Builder.SetInsertPoint(Else);
  Builder.CreateRet(llvm::ConstantInt::get(I256, 0));
  return F;
}

std::string joinLines(const std::vector<std::string> &Lines) {
  std::string Joined;
  for (const std::string &Line : Lines) {
    Joined += Line;
    Joined += '\n';
  }
  return Joined;
}

} // namespace

void testSolidityMixedShortCircuitConditionHoisting() {
  using namespace notdec::backend::solidity;
  std::vector<std::string> ArgNames = {"arg0", "arg1", "arg2", "arg3", "arg4"};
  ParameterTypeMap ParamTypes;
  for (const std::string &Name : ArgNames) {
    ParamTypes[Name] = "uint256";
  }
  {
    llvm::LLVMContext Context;
    llvm::Module Module("solidity-mixed-left-unchecked", Context);
    llvm::Function *F = makeMixedShortCircuitFunction(Context, Module,
                                                       /*LeftUnchecked=*/true);
    std::vector<std::string> Out =
        renderSolidityBodyLines(
            BodyBuilder::readBody(*F, nullptr, &ArgNames, &ParamTypes));
    std::string Joined = joinLines(Out);
    std::string::size_type IfPos = Joined.find("if (");
    assert(IfPos != std::string::npos);
    std::string::size_type LeftPos = Joined.find("arg0 + arg1");
    std::string::size_type RightPos = Joined.find("arg2 + arg3");
    assert(LeftPos != std::string::npos && LeftPos < IfPos);
    assert(RightPos != std::string::npos && RightPos > IfPos);
    assert(containsLineSubstring(Out, "unchecked"));
  }
  {
    llvm::LLVMContext Context;
    llvm::Module Module("solidity-mixed-right-unchecked", Context);
    llvm::Function *F = makeMixedShortCircuitFunction(Context, Module,
                                                       /*LeftUnchecked=*/false);
    std::vector<std::string> Out =
        renderSolidityBodyLines(
            BodyBuilder::readBody(*F, nullptr, &ArgNames, &ParamTypes));
    std::string Joined = joinLines(Out);
    std::string::size_type GuardPos = Joined.find("if (");
    assert(GuardPos != std::string::npos);
    std::string::size_type LeftPos = Joined.find("arg0 + arg1");
    std::string::size_type RightPos = Joined.find("arg2 + arg3");
    assert(LeftPos != std::string::npos && LeftPos < GuardPos);
    assert(RightPos != std::string::npos && RightPos > GuardPos);
    std::string::size_type UncheckedPos = Joined.find("unchecked");
    assert(UncheckedPos != std::string::npos && UncheckedPos > GuardPos);
    assert(containsLineSubstring(Out, "unchecked"));
  }
}
