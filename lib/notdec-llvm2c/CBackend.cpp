#include "notdec-llvm2c/Interface.h"

#include <llvm/IR/Module.h>
#include <llvm/IR/Verifier.h>
#include <llvm/Passes/PassBuilder.h>
#include <llvm/Transforms/Utils.h>

#include "notdec-llvm2c/StructuralAnalysis.h"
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

} // namespace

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
