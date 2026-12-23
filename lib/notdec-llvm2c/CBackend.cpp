#include "notdec-llvm2c/Interface.h"

#include <llvm/ADT/SmallString.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/Verifier.h>
#include <llvm/IRReader/IRReader.h>
#include <llvm/Passes/StandardInstrumentations.h>
#include <llvm/Passes/PassBuilder.h>
#include <llvm/Support/FileSystem.h>
#include <llvm/Support/MemoryBuffer.h>
#include <llvm/Support/SourceMgr.h>
#include <llvm/Transforms/Utils.h>

#include <algorithm>

#include "notdec-backends/Structuring/InteractiveStructuring.h"
#include "notdec-backends/Structuring/RegionIdentifier.h"
#include "notdec-llvm2c/ASTPrinter/DeclPrinter.h"
#include "notdec-llvm2c/ASTPrinter/StmtPrinter.h"
#include "notdec-llvm2c/StructuralAnalysis.h"
#include "notdec-llvm2c/StructuringDriver.h"
#include "notdec-llvm2c/TypeManager.h"
#include "notdec-llvm2c/Utils.h"

#define DEBUG_TYPE "c-backend"

static constexpr llvm::StringLiteral kValueCTypesFile = "ValueCTypes.txt";

namespace notdec::llvm2c {

// C 后端驱动：IR 预处理（demote SSA + 恢复类型修剪）和 decompileModule。
// 具体翻译在 CFGBuilder/ExprBuilder/TypeBuilder，这里只负责生命周期和诊断。


void demoteSSAFixHT(llvm::Module &M, llvm::ModuleAnalysisManager &MAM,
                    HTypeResult &HT, const char *DebugDir) {
  // Keep both the demoted stack slot type and the original Phi type name.
  // The stack slot carries a pointer to the original Phi type; later passes
  // only need to see that demoted slot, not the deleted Phi node itself.
  std::map<std::pair<llvm::Function *, std::string>, HType *>
      SlotNameMapUpper;
  std::map<std::pair<llvm::Function *, std::string>, HType *>
      SlotNameMapLower;
  std::set<std::pair<llvm::Function *, std::string>> ContraVariantNameSet;
  std::set<const llvm::Value *> DemotedValues;
  auto PointerSize = M.getDataLayout().getPointerSize();
  // first find all phi and its address. move the type to name map.
  for (llvm::Function &F : M) {
    for (llvm::BasicBlock &BB : F) {
      for (llvm::Instruction &I : BB) {
        if (llvm::isa<llvm::PHINode>(&I)) {
          llvm::PHINode &PN = llvm::cast<llvm::PHINode>(I);
          // The demote pass names the new alloca from the PHI name. Unnamed
          // PHIs all have an empty string here, so give them stable per-function
          // names before using the name as the HType handoff key.
          if (!PN.hasName()) {
            PN.setName("notdec.phi");
          }
          auto wrapDemotedType = [&](HType *Ty) {
            if (Ty == nullptr) {
              return Ty;
            }
            return HT.HTCtx->getPointerType(false, PointerSize, Ty);
          };
          auto NameKey = std::make_pair(&F, PN.getName().str());
          HType *RawUpper = HT.getValueType(&PN, false);
          HType *RawLower = HT.getValueType(&PN, true);
          // 与 HTypeResult::getDefaultValueType 的 bottom->upper 回退保持一致：
          // 若先包装成 PointerType(bottom)，isBottomType() 即失效，降级出的
          // alloca 会丢失 upper 的结构体指针类型。
          if (RawLower != nullptr && RawLower->isBottomType() &&
              RawUpper != nullptr) {
            RawLower = RawUpper;
          }
          auto *UpperTy = wrapDemotedType(RawUpper);
          auto *LowerTy = wrapDemotedType(RawLower);
          if (HT.ContraVariantValues.count(&PN) != 0) {
            ContraVariantNameSet.insert(NameKey);
          }
          DemotedValues.insert(&PN);
          auto ItUpper = SlotNameMapUpper.insert({NameKey, UpperTy});
          auto ItLower = SlotNameMapLower.insert({NameKey, LowerTy});
          assert(ItUpper.second && "decompileModule: duplicate phi name?");
          assert(ItLower.second && "decompileModule: duplicate phi name?");
        }
      }
    }
  }

  HT.eraseTypesForDemotedValues(DemotedValues);

  std::set<const llvm::AllocaInst *> AllocasBeforeDemote;
  for (llvm::Function &F : M) {
    for (llvm::BasicBlock &BB : F) {
      for (llvm::Instruction &I : BB) {
        if (auto *AI = llvm::dyn_cast<llvm::AllocaInst>(&I)) {
          AllocasBeforeDemote.insert(AI);
        }
      }
    }
  }

  // Two PHIs may share a demoted stack slot only when their recovered
  // upper/lower types and contravariant polarity agree, so the shared
  // `<Rep>.reg2mem` slot can inherit the representative PHI's HType safely.
  PhiCoalesceFn CanCoalesce =
      [&](const llvm::PHINode *P1, const llvm::PHINode *P2) -> bool {
    if (P1 == nullptr || P2 == nullptr) {
      return false;
    }
    if (P1->getType() != P2->getType()) {
      return false;
    }
    llvm::Function *F1 = const_cast<llvm::Function *>(
        P1->getParent()->getParent());
    llvm::Function *F2 = const_cast<llvm::Function *>(
        P2->getParent()->getParent());
    if (F1 == nullptr || F1 != F2) {
      return false;
    }
    auto Key1 = std::make_pair(F1, P1->getName().str());
    auto Key2 = std::make_pair(F1, P2->getName().str());
    auto Upper1 = SlotNameMapUpper.find(Key1);
    auto Upper2 = SlotNameMapUpper.find(Key2);
    auto Lower1 = SlotNameMapLower.find(Key1);
    auto Lower2 = SlotNameMapLower.find(Key2);
    if (Upper1 == SlotNameMapUpper.end() ||
        Upper2 == SlotNameMapUpper.end() ||
        Lower1 == SlotNameMapLower.end() ||
        Lower2 == SlotNameMapLower.end()) {
      return false;
    }
    if (Upper1->second != Upper2->second || Lower1->second != Lower2->second) {
      return false;
    }
    bool Contra1 = ContraVariantNameSet.count(Key1) != 0;
    bool Contra2 = ContraVariantNameSet.count(Key2) != 0;
    return Contra1 == Contra2;
  };

  if (DebugDir) {
    // demote SSA using reg2mem
    printModule(M, join(DebugDir, "llvm2c-before-demotessa.ll").c_str());
  }
  notdec::llvm2c::demoteSSA(M, MAM, CanCoalesce);
  if (DebugDir) {
    // demote SSA using reg2mem
    printModule(M, join(DebugDir, "llvm2c-after-demotessa.ll").c_str());
  }

  // find all phi alloca and phi reload, set type as previous.
  for (llvm::Function &F : M) {
    for (llvm::BasicBlock &BB : F) {
      for (llvm::Instruction &I : BB) {
        if (llvm::isa<llvm::AllocaInst>(&I)) {
          llvm::AllocaInst &AI = llvm::cast<llvm::AllocaInst>(I);
          bool IsNewAlloca = AllocasBeforeDemote.count(&AI) == 0;
          if (IsNewAlloca ||
              (!HT.hasValueType(&AI, false) &&
               !HT.hasValueType(&AI, true))) {
            auto N1 = AI.getName().str();
            if (!llvm::StringRef(N1).ends_with(".reg2mem")) {
              continue;
            }
            auto N = N1.substr(0, N1.length() - 8);
            auto Key = std::make_pair(&F, N);
            auto UpperIt = SlotNameMapUpper.find(Key);
            auto LowerIt = SlotNameMapLower.find(Key);
            if (UpperIt == SlotNameMapUpper.end() ||
                LowerIt == SlotNameMapLower.end()) {
              continue;
            }
            if (IsNewAlloca &&
                (HT.hasValueType(&AI, false) || HT.hasValueType(&AI, true))) {
              // An erased instruction's HType entry may have been attached to
              // this freshly allocated alloca through pointer-address reuse;
              // discard it before installing the demoted PHI's type.
              HT.ValueTypesUpper.erase(&AI);
              HT.ValueTypesLower.erase(&AI);
              HT.ContraVariantValues.erase(&AI);
            }
            AI.setName(N);
            auto UpperTy = UpperIt->second;
            auto LowerTy = LowerIt->second;
            if (UpperTy != nullptr) {
              auto I1 = HT.ValueTypesUpper.insert({&AI, UpperTy});
              assert(I1.second && "decompileModule: duplicate alloca name?");
            }
            if (LowerTy != nullptr) {
              auto I1 = HT.ValueTypesLower.insert({&AI, LowerTy});
              assert(I1.second && "decompileModule: duplicate alloca name?");
            }
            if (ContraVariantNameSet.count({&F, N}) != 0) {
              HT.ContraVariantValues.insert(&AI);
            }
          }
        }
      }
    }
  }
}

namespace {

// 收集模块里所有"活着的" llvm::Value，用于在 IR 变换之后清理 HType 结果里
// 指向已删除值的条目。只做指针比较，不解引用被删掉的对象。
std::set<const llvm::Value *> collectModuleValues(const llvm::Module &M) {
  std::set<const llvm::Value *> Values;
  for (const llvm::GlobalVariable &GV : M.globals()) {
    Values.insert(&GV);
    if (GV.hasInitializer()) {
      for (const llvm::Value *Op : GV.getInitializer()->operand_values()) {
        Values.insert(Op);
      }
    }
  }
  for (const llvm::Function &F : M) {
    Values.insert(&F);
    for (const llvm::Argument &Arg : F.args()) {
      Values.insert(&Arg);
    }
    for (const llvm::BasicBlock &BB : F) {
      Values.insert(&BB);
      for (const llvm::Instruction &I : BB) {
        Values.insert(&I);
        for (const llvm::Value *Op : I.operand_values()) {
          Values.insert(Op);
        }
      }
    }
  }
  return Values;
}

// 把结果里指向"曾经在模块里、现在不在了"的条目标记为过期。
bool isStaleValue(const ExtValuePtr &Value,
                  const std::set<const llvm::Value *> &Before,
                  const std::set<const llvm::Value *> &After) {
  auto Gone = [&](const llvm::Value *V) {
    return V != nullptr && Before.count(V) != 0 && After.count(V) == 0;
  };
  if (auto *V = std::get_if<llvm::Value *>(&Value)) {
    return Gone(*V);
  }
  if (auto *C = std::get_if<UConstant>(&Value)) {
    return Gone(C->Val) || Gone(C->User);
  }
  if (auto *S = std::get_if<StackObject>(&Value)) {
    return Gone(S->Allocator);
  }
  if (auto *H = std::get_if<HeapObject>(&Value)) {
    return Gone(H->Allocator);
  }
  if (auto *R = std::get_if<ReturnValue>(&Value)) {
    return Gone(R->Func);
  }
  return false;
}

namespace st = notdec::backend::structuring;
namespace sk = notdec::backend::structuring::skeleton;
namespace inter = notdec::backend::structuring::interactive;

struct InteractiveSessionArtifacts {
  st::StructuredCFG Cfg;
  st::RegionTree Regions;
  std::map<st::BlockId, std::string> BlockSummaries;
  std::map<st::PayloadId, std::string> PayloadTexts;
  std::string FunctionC;
};

std::string normalizeSingleLine(std::string Text) {
  std::string Out;
  bool PendingSpace = false;
  for (char Ch : Text) {
    if (Ch == '\n' || Ch == '\r' || Ch == '\t') {
      PendingSpace = !Out.empty();
      continue;
    }
    if (Ch == ' ') {
      if (!Out.empty()) {
        PendingSpace = true;
      }
      continue;
    }
    if (PendingSpace) {
      Out.push_back(' ');
      PendingSpace = false;
    }
    Out.push_back(Ch);
  }
  return Out;
}

std::string printPayloadWithStmtPrinter(clang::Stmt *Stmt,
                                        clang::ASTContext &Ctx,
                                        bool ExprOnly) {
  if (Stmt == nullptr) {
    return {};
  }
  std::string Text;
  llvm::raw_string_ostream OS(Text);
  clang::PrintingPolicy Policy = Ctx.getPrintingPolicy();
  StmtPrinter Printer(OS, nullptr, Policy, 0, "\n", &Ctx, MyPrintingPolicy());
  if (ExprOnly) {
    if (auto *Expr = llvm::dyn_cast<clang::Expr>(Stmt)) {
      Printer.PrintExpr(Expr);
    } else {
      Printer.PrintStmt(Stmt);
    }
  } else {
    Printer.PrintStmt(Stmt);
  }
  OS.flush();
  return Text;
}

std::string summarizeStatementList(
    const std::vector<st::PayloadRef> &Statements,
    const std::vector<clang::Stmt *> &Payloads,
    clang::ASTContext &Ctx) {
  std::vector<std::string> Lines;
  bool Truncated = false;
  for (st::PayloadRef Ref : Statements) {
    if (!Ref.isValid() || Ref.Id >= Payloads.size()) {
      continue;
    }
    std::string Printed =
        normalizeSingleLine(printPayloadWithStmtPrinter(
            Payloads[Ref.Id], Ctx, /*ExprOnly=*/false));
    if (Printed.empty()) {
      continue;
    }
    if (Lines.size() >= 3) {
      Truncated = true;
      break;
    }
    Lines.push_back(std::move(Printed));
  }
  if (Lines.empty()) {
    return "empty";
  }
  std::string Out;
  for (std::size_t I = 0; I < Lines.size(); ++I) {
    if (I != 0) {
      Out += "\n";
    }
    Out += Lines[I];
  }
  if (Truncated) {
    Out += " ...";
  }
  return Out;
}

bool runSingleFunctionSession(const std::string &InputPath, Options Opts,
                              const std::string &FunctionName,
                              InteractiveSessionArtifacts &Artifacts,
                              std::string &Error) {
  llvm::LLVMContext CtxIR;
  llvm::SMDiagnostic ParseErr;
  std::unique_ptr<llvm::Module> M =
      llvm::parseIRFile(InputPath, ParseErr, CtxIR);
  if (!M) {
    llvm::raw_string_ostream OS(Error);
    ParseErr.print("IR parsing failed: ", OS);
    OS.flush();
    return false;
  }

  llvm::LoopAnalysisManager LAM;
  llvm::FunctionAnalysisManager FAM;
  llvm::CGSCCAnalysisManager SCCAM;
  llvm::ModuleAnalysisManager MAM;
  llvm::PassInstrumentationCallbacks PIC;
  llvm::StandardInstrumentations SI(CtxIR, ::llvm::DebugFlag, false,
                                    llvm::PrintPassOptions{.SkipAnalyses = true});
  SI.registerCallbacks(PIC, &MAM);
  llvm::PassBuilder PB(nullptr, llvm::PipelineTuningOptions(), std::nullopt,
                       &PIC);
  PB.registerModuleAnalyses(MAM);
  PB.registerCGSCCAnalyses(SCCAM);
  PB.registerFunctionAnalyses(FAM);
  PB.registerLoopAnalyses(LAM);
  PB.crossRegisterProxies(LAM, FAM, SCCAM, MAM);

  if (llvm::verifyModule(*M, &llvm::errs())) {
    Error = "input module does not verify";
    return false;
  }
  if (!Opts.noDemoteSSA &&
      Opts.sailrDephicationMode == SAILRDephicationMode::LegacyDemoteSSA) {
    demoteSSA(*M, MAM);
  }
  if (Opts.canonicalizeGEP) {
    llvm::ModulePassManager GEPMPM;
    GEPMPM.addPass(
        llvm::createModuleToFunctionPassAdaptor(CanonicalizeGEPPass()));
    GEPMPM.run(*M, MAM);
  }

  std::string Triple = M->getTargetTriple().str();
  std::shared_ptr<clang::ASTUnit> AST = buildAST(M->getName(), Triple);
  std::error_code EC;
  llvm::raw_fd_ostream NullOS("/dev/null", EC, llvm::sys::fs::OF_None);
  if (EC) {
    Error = "cannot open /dev/null: " + EC.message();
    return false;
  }
  std::shared_ptr<ASTManager> AM = std::make_shared<ASTManager>(NullOS, AST);
  CodegenDiagnostics Diags;
  std::shared_ptr<ClangTypeResult> CT = nullptr;
  SAContext SA(*M, MAM, AM, Opts, CT, Diags);
  SA.createDecls();

  llvm::Function *F = M->getFunction(FunctionName);
  if (F == nullptr) {
    Error = "function '" + FunctionName + "' not found in input IR";
    return false;
  }
  if (F->isDeclaration()) {
    Error = "function '" + FunctionName + "' is only a declaration";
    return false;
  }

  InteractiveCFGCapture Capture;
  Capture.Active = true;
  Capture.FunctionName = FunctionName;
  setActiveInteractiveCFGCapture(&Capture);
  SAFuncContext *FCtxPtr = nullptr;
  try {
    SAFuncContext &FCtx = SA.getFuncContext(*F);
    FCtxPtr = &FCtx;
    FCtx.run();
  } catch (const std::exception &E) {
    setActiveInteractiveCFGCapture(nullptr);
    Error = E.what();
    return false;
  }
  setActiveInteractiveCFGCapture(nullptr);
  if (!Capture.Captured) {
    Error = "structuring driver did not capture the function CFG";
    return false;
  }

  Artifacts.Cfg = std::move(Capture.Cfg);
  Artifacts.Regions = std::move(Capture.Regions);
  const std::vector<clang::Stmt *> &Payloads = Capture.Payloads;
  clang::ASTContext &ClangCtx = SA.getASTContext();
  for (std::size_t I = 0; I < Payloads.size(); ++I) {
    Artifacts.PayloadTexts[I] =
        normalizeSingleLine(printPayloadWithStmtPrinter(
            Payloads[I], ClangCtx, /*ExprOnly=*/true));
  }
  for (const st::CFGBlock &Block : Artifacts.Cfg.blocks()) {
    const st::CFGBlock *Body = Artifacts.Cfg.getBodyBlock(Block.Id);
    if (Body == nullptr) {
      Body = &Block;
    }
    Artifacts.BlockSummaries[Block.Id] =
        summarizeStatementList(Body->Statements, Payloads, ClangCtx);
  }

  clang::FunctionDecl *FD = FCtxPtr != nullptr ? FCtxPtr->getFunctionDecl()
                                               : nullptr;
  if (FD != nullptr && FD->doesThisDeclarationHaveABody()) {
    std::string Text;
    llvm::raw_string_ostream OS(Text);
    clang::PrintingPolicy Policy = ClangCtx.getPrintingPolicy();
    DeclPrinter DP(OS, Policy, ClangCtx, 0, MyPrintingPolicy(), nullptr);
    DP.VisitFunctionDecl(FD);
    OS.flush();
    Artifacts.FunctionC = std::move(Text);
  }
  return true;
}

bool buildInteractiveView(const InteractiveSessionArtifacts &Artifacts,
                          const InteractiveStructuringRequest &Request,
                          inter::RegionView &View, std::string &Error) {
  inter::RegionViewCallbacks Callbacks;
  Callbacks.RenderBlockSummary =
      [&Artifacts](st::BlockId Id,
                   const st::StructuredCFG &) -> std::string {
    auto It = Artifacts.BlockSummaries.find(Id);
    return It == Artifacts.BlockSummaries.end() ? std::string("empty")
                                                : It->second;
  };
  Callbacks.RenderCondition =
      [&Artifacts](st::PayloadRef Payload,
                   const st::StructuredCFG &) -> std::string {
    if (!Payload.isValid()) {
      return "none";
    }
    auto It = Artifacts.PayloadTexts.find(Payload.Id);
    if (It != Artifacts.PayloadTexts.end() && !It->second.empty()) {
      return It->second;
    }
    return "payload#" + std::to_string(Payload.Id);
  };
  if (Request.TargetBlock.has_value()) {
    st::BlockId Id = static_cast<st::BlockId>(*Request.TargetBlock);
    if (Artifacts.Cfg.getBlock(Id) == nullptr) {
      Error = "block id " + std::to_string(Id) + " does not exist";
      return false;
    }
    View = inter::extractRegionView(Artifacts.Cfg, Artifacts.Regions, Id,
                                    Request.ExpandLevel, Request.FoldClean,
                                    Callbacks);
    if (View.Region != st::InvalidRegionId) {
      // --cfg-check/--cfg-apply later persist an override for View.Region and
      // StructuringDriver reconstructs that view with
      // extractRegionViewForRegion(..., FoldClean). Rebuild here with the same
      // region-based folding strategy so the target-path exemption from
      // extractRegionView cannot make check pass while apply preview rejects a
      // block that the driver folded into R<id>.
      View = inter::extractRegionViewForRegion(
          Artifacts.Cfg, Artifacts.Regions, View.Region, 0,
          Request.FoldClean, Callbacks);
    }
  } else {
    View = inter::extractRegionViewForRegion(
        Artifacts.Cfg, Artifacts.Regions, Artifacts.Regions.root(),
        Request.ExpandLevel, Request.FoldClean, Callbacks);
  }
  return true;
}

std::string markdownCellText(std::string Text) {
  std::string Out;
  for (char Ch : Text) {
    switch (Ch) {
    case '|':
      Out += "\\|";
      break;
    case '\n':
      Out += "<br/>";
      break;
    case '\r':
      break;
    default:
      Out.push_back(Ch);
      break;
    }
  }
  return Out;
}

const char *terminatorText(st::TerminatorKind Kind) {
  switch (Kind) {
  case st::TerminatorKind::Fallthrough:
    return "Fallthrough";
  case st::TerminatorKind::Branch:
    return "Branch";
  case st::TerminatorKind::Switch:
    return "Switch";
  case st::TerminatorKind::Return:
    return "Return";
  case st::TerminatorKind::Unreachable:
    return "Unreachable";
  }
  return "Unknown";
}

std::string regionViewTargetText(const inter::RegionView &View,
                                 st::BlockId Target) {
  // Match formatRegionViewMermaid's mermaidNodeId mapping: switch case targets
  // are view-local node ids, so folded subregions must print as R<id> instead
  // of leaking their synthetic high BlockId.
  if (View.Exit.has_value() && *View.Exit == Target) {
    return "Exit";
  }
  if (const inter::RegionViewNode *Node = View.findNode(Target)) {
    if (Node->Folded) {
      return "R" + std::to_string(Node->FoldedRegion);
    }
    return "B" + std::to_string(Node->Id);
  }
  return "X_" + std::to_string(Target);
}

void appendRegionViewTables(llvm::raw_ostream &Out,
                            const inter::RegionView &View) {
  Out << "\n### Blocks\n";
  Out << "| Node | Kind | Source | Summary | Terminator | Condition |\n";
  Out << "| --- | --- | --- | --- | --- | --- |\n";
  for (const inter::RegionViewNode &Node : View.Nodes) {
    const std::string Kind = Node.Folded ? "folded region" : "block";
    const std::string Source =
        Node.Folded ? "R" + std::to_string(Node.FoldedRegion)
                    : "B" + std::to_string(Node.SourceBlock);
    std::string ConditionRef = "-";
    if (Node.Terminator == st::TerminatorKind::Branch &&
        Node.Cond != sk::InvalidCondId) {
      ConditionRef = "c" + std::to_string(Node.Cond);
    } else if (Node.Terminator == st::TerminatorKind::Switch &&
               Node.Switch != sk::InvalidSwitchId) {
      ConditionRef = "s" + std::to_string(Node.Switch);
    }
    Out << "| " << markdownCellText(Node.Label) << " | " << Kind << " | "
        << markdownCellText(Source) << " | "
        << markdownCellText(Node.Summary) << " | "
        << terminatorText(Node.Terminator) << " | " << ConditionRef << " |\n";
  }
  Out << "\n### Conditions\n";
  Out << "| Ref | Payload | Source Block | Expression |\n";
  Out << "| --- | --- | --- | --- |\n";
  if (View.Conditions.empty()) {
    Out << "| - | - | - | (none) |\n";
  } else {
    for (const inter::RegionViewCondition &Condition : View.Conditions) {
      Out << "| c" << Condition.Id << " | payload#"
          << Condition.Payload.Id << " | B" << Condition.SourceBlock << " | "
          << markdownCellText(Condition.Text) << " |\n";
    }
  }
  Out << "\n### Switches\n";
  Out << "| Ref | Payload | Source Block | Expression |\n";
  Out << "| --- | --- | --- | --- |\n";
  if (View.Switches.empty()) {
    Out << "| - | - | - | (none) |\n";
  } else {
    for (const inter::RegionViewSwitch &Switch : View.Switches) {
      Out << "| s" << Switch.Id << " | payload#" << Switch.Payload.Id << " | B"
          << Switch.SourceBlock << " | "
          << markdownCellText(Switch.Text) << " |\n";
    }
    Out << "\n| Switch | Case Key | Payload | Target |\n";
    Out << "| --- | --- | --- | --- |\n";
    for (const inter::RegionViewSwitch &Switch : View.Switches) {
      for (const inter::RegionViewSwitchCase &Case : Switch.Cases) {
        Out << "| s" << Switch.Id << " | " << Case.Key << " | payload#"
            << Case.Payload.Id << " | "
            << markdownCellText(regionViewTargetText(View, Case.Target))
            << " |\n";
      }
    }
  }
}

void reportMismatch(const inter::RegionView &View,
                    const inter::RegionCheckResult &Result,
                    llvm::raw_ostream &OS) {
  OS << "MISMATCH\n";
  if (!Result.ParseDiagnostics.empty()) {
    for (const sk::SkeletonDiagnostic &Diag : Result.ParseDiagnostics) {
      OS << "  " << Diag.toString() << "\n";
    }
  }
  if (!Result.Verify.Error.empty()) {
    OS << "  verification error: " << Result.Verify.Error << "\n";
  }
  if (Result.Verify.Witness.has_value()) {
    OS << inter::formatCounterexample(View, *Result.Verify.Witness,
                                      Result.IndicatorNames)
       << "\n";
  }
  if (Result.ParseDiagnostics.empty() && Result.Verify.Error.empty() &&
      !Result.Verify.Witness.has_value()) {
    OS << "  no counterexample available\n";
  }
}

std::vector<st::BlockId>
normalizedBlockSet(const std::vector<st::BlockId> &Blocks) {
  std::vector<st::BlockId> Normalized = Blocks;
  std::sort(Normalized.begin(), Normalized.end());
  Normalized.erase(std::unique(Normalized.begin(), Normalized.end()),
                   Normalized.end());
  return Normalized;
}

bool sameOverrideRegion(const inter::StructuringOverride &Lhs,
                        const inter::StructuringOverride &Rhs) {
  return Lhs.RegionEntry == Rhs.RegionEntry &&
         Lhs.RegionExit == Rhs.RegionExit &&
         normalizedBlockSet(Lhs.Blocks) == normalizedBlockSet(Rhs.Blocks);
}

} // namespace

int runInteractiveStructuring(const InteractiveStructuringRequest &Request,
                              llvm::raw_ostream &Out, llvm::raw_ostream &Err) {
  if (Request.InputPath.empty() || Request.FunctionName.empty()) {
    Err << "Error: --cfg-inspect/--cfg-check/--cfg-apply require an input IR "
           "and a function name\n";
    return 1;
  }
  if (Request.Format != "mermaid" && Request.Format != "dot") {
    Err << "Error: --cfg-format must be 'mermaid' or 'dot', got '"
        << Request.Format << "'\n";
    return 1;
  }

  Options BaseOpts = Request.BaseOpts;
  BaseOpts.StructuringConfigPath.clear();
  InteractiveSessionArtifacts Artifacts;
  std::string Error;
  if (!runSingleFunctionSession(Request.InputPath, BaseOpts,
                                Request.FunctionName, Artifacts, Error)) {
    Err << "Error: " << Error << "\n";
    return 1;
  }
  inter::RegionView View;
  if (!buildInteractiveView(Artifacts, Request, View, Error)) {
    Err << "Error: " << Error << "\n";
    return 1;
  }

  if (Request.RequestMode == InteractiveStructuringRequest::Mode::Inspect) {
    if (Request.Format == "dot") {
      Out << inter::formatRegionViewDot(View);
      appendRegionViewTables(Out, View);
    } else {
      Out << inter::formatRegionViewMermaid(View);
    }
    Out << "\n### Structured C\n";
    Out << Artifacts.FunctionC;
    if (Artifacts.FunctionC.empty() || Artifacts.FunctionC.back() != '\n') {
      Out << "\n";
    }
    return 0;
  }

  if (Request.SkeletonPath.empty()) {
    Err << "Error: --cfg-skeleton=<file> is required for --cfg-check/"
           "--cfg-apply\n";
    return 1;
  }
  llvm::ErrorOr<std::unique_ptr<llvm::MemoryBuffer>> SkeletonBuffer =
      llvm::MemoryBuffer::getFile(Request.SkeletonPath);
  if (!SkeletonBuffer) {
    Err << "Error: cannot read skeleton file '" << Request.SkeletonPath
        << "': " << SkeletonBuffer.getError().message() << "\n";
    return 1;
  }
  std::string Skeleton = (*SkeletonBuffer)->getBuffer().str();
  inter::RegionCheckResult Check =
      inter::verifyRegionSkeleton(Artifacts.Cfg, View, Skeleton);

  if (Request.RequestMode == InteractiveStructuringRequest::Mode::Check) {
    if (!Check.Ok) {
      reportMismatch(View, Check, Out);
      return 1;
    }
    Out << "EQUIVALENT\n";
    Out << "goto_count: " << Check.Metrics.GotoCount << "\n";
    Out << "label_count: " << Check.Metrics.LabelCount << "\n";
    Out << "block_copies: " << Check.Metrics.BlockCopies << "\n";
    Out << "max_nesting_depth: " << Check.Metrics.MaxNestingDepth << "\n";
    Out << "indicator_count: " << Check.Metrics.IndicatorCount << "\n";
    return 0;
  }

  // Apply mode: refuse to modify structuring.json unless CF-GKAT passed.
  if (!Check.Ok) {
    reportMismatch(View, Check, Err);
    return 1;
  }
  if (Request.ConfigPath.empty()) {
    Err << "Error: --structuring-config=<json> is required for --cfg-apply\n";
    return 1;
  }

  inter::StructuringConfig Config;
  if (llvm::sys::fs::exists(Request.ConfigPath)) {
    std::optional<inter::StructuringConfig> Loaded =
        inter::loadStructuringConfigFile(Request.ConfigPath, &Error);
    if (!Loaded.has_value()) {
      Err << "Error: failed to load structuring config '"
          << Request.ConfigPath << "': " << Error << "\n";
      return 1;
    }
    Config = std::move(*Loaded);
  } else {
    Config.Version = 1;
  }

  inter::StructuringOverride Override;
  Override.RegionEntry = View.EntrySourceBlock != st::InvalidBlockId
                             ? View.EntrySourceBlock
                             : View.Entry;
  Override.RegionExit =
      View.Exit.has_value() ? *View.Exit : st::InvalidBlockId;
  Override.Blocks = View.RegionBlocks;
  Override.Skeleton = Skeleton;
  Override.FoldClean = Request.FoldClean;
  inter::StructuringFunctionConfig &FunctionConfig =
      Config.Functions[Request.FunctionName];
  bool Replaced = false;
  for (inter::StructuringOverride &Existing : FunctionConfig.Overrides) {
    if (sameOverrideRegion(Existing, Override)) {
      Existing = Override;
      Replaced = true;
      break;
    }
  }
  if (!Replaced) {
    FunctionConfig.Overrides.push_back(std::move(Override));
  }

  // Write the proposed config to a sibling temporary file, validate it by
  // running the real build/render path, and only then atomically rename it
  // over the target config. Any failure removes the temporary file and leaves
  // the existing configuration untouched.
  llvm::SmallString<256> TempPath;
  std::string TempModel = Request.ConfigPath + ".tmp-%%%%%%";
  std::error_code TempEC =
      llvm::sys::fs::createUniqueFile(TempModel, TempPath);
  if (TempEC) {
    Err << "Error: cannot create temporary config file for '"
        << Request.ConfigPath << "': " << TempEC.message() << "\n";
    return 1;
  }
  const std::string TempConfigPath = TempPath.str().str();
  auto CleanupTemp = [&]() {
    llvm::sys::fs::remove(TempConfigPath);
  };
  if (!inter::saveStructuringConfigFile(TempConfigPath, Config, &Error)) {
    CleanupTemp();
    Err << "Error: " << Error << "\n";
    return 1;
  }

  Options PreviewOpts = Request.BaseOpts;
  PreviewOpts.StructuringConfigPath = TempConfigPath;
  InteractiveSessionArtifacts PreviewArtifacts;
  if (!runSingleFunctionSession(Request.InputPath, PreviewOpts,
                                Request.FunctionName, PreviewArtifacts,
                                Error)) {
    CleanupTemp();
    Err << "Error: failed to validate structuring config before apply: "
        << Error << "\n";
    return 1;
  }

  if (!Request.PreviewPath.empty()) {
    std::error_code EC;
    llvm::raw_fd_ostream PreviewOS(Request.PreviewPath, EC,
                                   llvm::sys::fs::OF_Text);
    if (EC) {
      CleanupTemp();
      Err << "Error: cannot open preview file '" << Request.PreviewPath
          << "': " << EC.message() << "\n";
      return 1;
    }
    PreviewOS << PreviewArtifacts.FunctionC;
    if (PreviewArtifacts.FunctionC.empty() ||
        PreviewArtifacts.FunctionC.back() != '\n') {
      PreviewOS << "\n";
    }
    PreviewOS.close();
    if (PreviewOS.has_error()) {
      CleanupTemp();
      Err << "Error: failed to write preview file '" << Request.PreviewPath
          << "'\n";
      return 1;
    }
  }

  std::error_code RenameEC =
      llvm::sys::fs::rename(TempConfigPath, Request.ConfigPath);
  if (RenameEC) {
    CleanupTemp();
    Err << "Error: failed to atomically replace structuring config '"
        << Request.ConfigPath << "': " << RenameEC.message() << "\n";
    return 1;
  }

  Out << "APPLIED " << Request.FunctionName << " -> " << Request.ConfigPath
      << "\n";
  Out << "goto_count: " << Check.Metrics.GotoCount << "\n";
  Out << "label_count: " << Check.Metrics.LabelCount << "\n";
  Out << "block_copies: " << Check.Metrics.BlockCopies << "\n";
  Out << "max_nesting_depth: " << Check.Metrics.MaxNestingDepth << "\n";
  if (!Request.PreviewPath.empty()) {
    Out << "Preview written to " << Request.PreviewPath << "\n";
  }
  return 0;
}

/// Decompile the module to c and print to a file.
CodegenDiagnostics decompileModule(CodegenRequest Req,
                                   llvm::raw_fd_ostream &OS) {
  llvm::Module &M = Req.M;
  llvm::ModuleAnalysisManager &MAM = Req.MAM;
  Options opts = std::move(Req.Opts);
  std::unique_ptr<HTypeResult> HT = std::move(Req.Types);
  CodegenDiagnostics Diags;

  auto WorkDir = opts.workDir.empty() ? nullptr : opts.workDir.c_str();
  if (WorkDir) {
    if (std::error_code EC = llvm::sys::fs::create_directories(WorkDir)) {
      llvm::errs() << "Error: failed to create work directory '" << WorkDir
                   << "': " << EC.message() << "\n";
      std::abort();
    }
  }

  if (llvm::verifyModule(M, &llvm::errs())) {
    Diags.error("", M.getName(), "input module does not verify");
  }

  // 之后会改 IR（demote SSA、GEP 规范化）。先记下当前所有值，改完再把
  // HTypeResult 里指向已删除值的条目清掉——否则打印阶段会解引用悬空指针
  // （实测：-g 触发 writeValueCTypes 时 SIGSEGV）。
  std::set<const llvm::Value *> ValuesBefore;
  if (HT != nullptr) {
    ValuesBefore = collectModuleValues(M);
  }

  bool UseLegacyPhiDemotion =
      opts.sailrDephicationMode == SAILRDephicationMode::LegacyDemoteSSA;
  if (!opts.noDemoteSSA && UseLegacyPhiDemotion) {
    if (HT) {
      demoteSSAFixHT(M, MAM, *HT, WorkDir);
    } else {
      demoteSSA(M, MAM);
    }
  }

  if (llvm::verifyModule(M, &llvm::errs())) {
    Diags.error("", M.getName(), "module does not verify after SSA demotion");
  }

  if (opts.canonicalizeGEP) {
    // GEP 规范化和降级放在 SSA demote 之后、结构分析之前：新插入的 i64
    // 偏移算术不需要恢复类型，backend 会按 IR 类型打印它们。
    llvm::ModulePassManager GEPMPM;
    GEPMPM.addPass(
        llvm::createModuleToFunctionPassAdaptor(CanonicalizeGEPPass()));
    GEPMPM.run(M, MAM);
    if (llvm::verifyModule(M, &llvm::errs())) {
      Diags.error("", M.getName(),
                  "module does not verify after GEP canonicalization");
    }
  }

  if (HT != nullptr && !ValuesBefore.empty()) {
    const std::set<const llvm::Value *> ValuesAfter = collectModuleValues(M);
    const std::size_t Erased = HT->eraseValueTypesIf(
        [&](const ExtValuePtr &V) {
          return isStaleValue(V, ValuesBefore, ValuesAfter);
        });
    if (Erased != 0) {
      Diags.note("", M.getName(),
                 "dropped " + std::to_string(Erased) +
                     " recovered type entr(ies) for values removed by IR "
                     "preparation (SSA demotion / GEP canonicalization)");
    }
  }

  LLVM_DEBUG(
      llvm::dbgs() << "\n========= IR before structural analysis =========\n");
  LLVM_DEBUG(llvm::dbgs() << M);
  LLVM_DEBUG(llvm::dbgs()
             << "\n========= End IR before structural analysis =========\n");

  // convert to shared ptr for easier usage
  std::shared_ptr<HTypeResult> HTR = (HT == nullptr ? nullptr : std::move(HT));
  // 用模块自己的 triple 建 AST；空 triple 退回历史默认 wasm32 并告警，
  // 因为那意味着后续所有布局计算都按 32 位指针走。
  std::string Triple = M.getTargetTriple().str();
  if (Triple.empty()) {
    Diags.warning("", M.getName(),
                  "module has no target triple; building the clang AST for "
                  "wasm32, which can disagree with the module data layout");
  }
  std::shared_ptr<ASTUnit> AST = buildAST(M.getName(), Triple);
  std::shared_ptr<ASTManager> AM = std::make_shared<ASTManager>(OS, AST);
  std::shared_ptr<ClangTypeResult> CT =
      HTR == nullptr ? nullptr : std::make_shared<ClangTypeResult>(HTR, AM);
  if (CT != nullptr) {
    CT->setDiagnostics(&Diags);
  }

  // 布局一致性是 C 产物可用的前提：AST 里的指针宽度必须等于模块 DataLayout。
  {
    clang::ASTContext &ASTCtx = AM->getASTContext();
    const unsigned ASTPtrBits =
        static_cast<unsigned>(ASTCtx.getTypeSize(ASTCtx.VoidPtrTy));
    const unsigned ModPtrBits = M.getDataLayout().getPointerSizeInBits();
    if (ASTPtrBits != ModPtrBits) {
      Diags.error("", M.getName(),
                  llvm::Twine("clang target pointer width ")
                          .concat(llvm::Twine(ASTPtrBits))
                          .concat(" bits disagrees with module data layout ")
                          .concat(llvm::Twine(ModPtrBits))
                          .concat(" bits")
                          .str());
    }
  }

  if (CT != nullptr) {
    CT->defineDecls();
    if (WorkDir) {
      CT->writeValueCTypes(join(WorkDir, kValueCTypesFile.str()));
    }
  }

  SAContext Ctx(const_cast<llvm::Module &>(M), MAM, AM, opts, CT, Diags);
  Ctx.createDecls();

  for (const llvm::Function &F : M) {
    if (F.isDeclaration()) {
      continue;
    }
    SAFuncContext &FuncCtx =
        Ctx.getFuncContext(const_cast<llvm::Function &>(F));

    FuncCtx.run();
    LLVM_DEBUG(llvm::dbgs() << "Function: " << F.getName() << "\n");
    // LLVM_DEBUG(FuncCtx.getFunctionDecl()->dump());
  }

  // Print the AST
  DeclPrinter DP(OS, Ctx.getASTContext().getPrintingPolicy(),
                 Ctx.getASTContext(), 0, MyPrintingPolicy(), CT);
  AM->print(DP, opts.filterUnusedDefinitions);

  Diags.printSummary(llvm::errs());
  if (!opts.diagnosticsPath.empty()) {
    std::string Error;
    if (!Diags.writeJSON(opts.diagnosticsPath, Error)) {
      llvm::errs() << "Error: " << Error << "\n";
    }
  }
  return Diags;
}

} // namespace notdec::llvm2c
