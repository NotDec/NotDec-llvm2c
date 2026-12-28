#include "notdec-llvm2c/SSADemotion.h"

#include <cassert>
#include <map>
#include <set>
#include <string>
#include <utility>

#include <llvm/ADT/StringRef.h>
#include <llvm/IR/BasicBlock.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/Module.h>

#include "notdec-llvm2c/Passes.h"
#include "notdec-llvm2c/Utils.h"

namespace notdec::llvm2c {

/// Run the RegToMemPass to demote SSA to memory, i.e., eliminate Phi nodes.
void demoteSSA(llvm::Module &M, llvm::ModuleAnalysisManager &MAM) {
  demoteSSA(M, MAM, PhiCoalesceFn());
}

void demoteSSA(llvm::Module &M, llvm::ModuleAnalysisManager &MAM,
               PhiCoalesceFn CanCoalesce) {
  // llvm::errs() << "demoteSSA\n";
  using namespace llvm;

  ModulePassManager MPM;

  MPM.addPass(createModuleToFunctionPassAdaptor(AdjustCFGPass()));
  // MPM.addPass(VerifierPass());
  MPM.addPass(createModuleToFunctionPassAdaptor(RetDupPass()));
  // MPM.addPass(VerifierPass());
  MPM.addPass(createModuleToFunctionPassAdaptor(ColdTailDupPass()));
  // MPM.addPass(VerifierPass());
  MPM.addPass(
      createModuleToFunctionPassAdaptor(DemotePhiPass(std::move(CanCoalesce))));
  // MPM.addPass(VerifierPass());
  MPM.addPass(createModuleToFunctionPassAdaptor(AdjustCFGPass()));
  MPM.run(M, MAM);
}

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

} // namespace notdec::llvm2c
