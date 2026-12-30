#include "notdec-llvm2c/StructuralAnalysis.h"

#include <cassert>
#include <memory>
#include <string>
#include <vector>

#include <llvm/ADT/SmallPtrSet.h>
#include <llvm/ADT/SmallVector.h>
#include <llvm/TargetParser/Triple.h>
#include <llvm/IR/BasicBlock.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/LLVMContext.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/PassManager.h>
#include <llvm/IR/Verifier.h>
#include <llvm/Passes/PassBuilder.h>
#include <llvm/Support/Casting.h>
#include <llvm/Support/raw_ostream.h>

namespace {

bool hasPhi(const llvm::Function &F) {
  for (const llvm::BasicBlock &BB : F) {
    for (const llvm::Instruction &I : BB) {
      if (llvm::isa<llvm::PHINode>(&I)) {
        return true;
      }
    }
  }
  return false;
}

bool verifies(llvm::Function &F) {
  return !llvm::verifyFunction(F, &llvm::errs());
}

unsigned countAllocas(const llvm::Function &F) {
  unsigned Count = 0;
  for (const llvm::BasicBlock &BB : F) {
    for (const llvm::Instruction &I : BB) {
      if (llvm::isa<llvm::AllocaInst>(&I)) {
        ++Count;
      }
    }
  }
  return Count;
}

unsigned countDupBlocks(const llvm::Function &F) {
  unsigned Count = 0;
  for (const llvm::BasicBlock &BB : F) {
    if (BB.getName().ends_with("_dup")) {
      ++Count;
    }
  }
  return Count;
}

unsigned countReturns(const llvm::Function &F) {
  unsigned Count = 0;
  for (const llvm::BasicBlock &BB : F) {
    if (const llvm::Instruction *Term = BB.getTerminator()) {
      if (llvm::isa<llvm::ReturnInst>(Term)) {
        ++Count;
      }
    }
  }
  return Count;
}

void assertStructInsertValueChain(llvm::ReturnInst *Ret, llvm::Value *V0,
                                  llvm::Value *V1, llvm::Value *V2) {
  auto *IV2 = llvm::dyn_cast<llvm::InsertValueInst>(Ret->getReturnValue());
  assert(IV2 != nullptr);
  assert(IV2->getNumIndices() == 1 && IV2->getIndices()[0] == 2);
  assert(IV2->getInsertedValueOperand() == V2);
  auto *IV1 =
      llvm::dyn_cast<llvm::InsertValueInst>(IV2->getAggregateOperand());
  assert(IV1 != nullptr);
  assert(IV1->getNumIndices() == 1 && IV1->getIndices()[0] == 1);
  assert(IV1->getInsertedValueOperand() == V1);
  auto *IV0 =
      llvm::dyn_cast<llvm::InsertValueInst>(IV1->getAggregateOperand());
  assert(IV0 != nullptr);
  assert(IV0->getNumIndices() == 1 && IV0->getIndices()[0] == 0);
  assert(IV0->getInsertedValueOperand() == V0);
}

void assertRetBlockNotDuplicated(llvm::Function &F, llvm::BasicBlock *Common,
                                 bool ExpectValid = true) {
  llvm::FunctionAnalysisManager FAM;
  notdec::llvm2c::RetDupPass Pass;
  (void)Pass.run(F, FAM);
  if (ExpectValid) {
    assert(verifies(F));
  }
  bool CommonPresent = false;
  for (llvm::BasicBlock &BB : F) {
    if (&BB == Common) {
      CommonPresent = true;
    }
    assert(!BB.getName().ends_with("_dup"));
  }
  assert(CommonPresent);
}

void runDemoteSSAFixHT(llvm::Module &M,
                       notdec::llvm2c::HTypeResult &HT) {
  llvm::LoopAnalysisManager LAM;
  llvm::FunctionAnalysisManager FAM;
  llvm::CGSCCAnalysisManager CGAM;
  llvm::ModuleAnalysisManager MAM;
  llvm::PassBuilder PB;
  PB.registerModuleAnalyses(MAM);
  PB.registerCGSCCAnalyses(CGAM);
  PB.registerFunctionAnalyses(FAM);
  PB.registerLoopAnalyses(LAM);
  PB.crossRegisterProxies(LAM, FAM, CGAM, MAM);
  notdec::llvm2c::demoteSSAFixHT(M, MAM, HT, nullptr);
}

void testDemoteSSAFixHTKeepsUnnamedPhiTypes() {
  llvm::LLVMContext Ctx;
  llvm::Module M("phi-demote-test", Ctx);
  M.setDataLayout("e-p:32:32");

  llvm::Type *I1 = llvm::Type::getInt1Ty(Ctx);
  llvm::Type *I32 = llvm::Type::getInt32Ty(Ctx);
  auto *SinkTy =
      llvm::FunctionType::get(llvm::Type::getVoidTy(Ctx), {I32}, false);
  auto *Sink = llvm::Function::Create(
      SinkTy, llvm::GlobalValue::ExternalLinkage, "sink", M);
  auto *FTy = llvm::FunctionType::get(I32, {I1, I32, I32}, false);
  auto *F = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                   "with_unnamed_phi", M);

  auto ArgIt = F->arg_begin();
  llvm::Argument *Cond = &*ArgIt++;
  llvm::Argument *A = &*ArgIt++;
  llvm::Argument *B = &*ArgIt++;

  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  auto *Then = llvm::BasicBlock::Create(Ctx, "then", F);
  auto *Else = llvm::BasicBlock::Create(Ctx, "else", F);
  auto *Merge = llvm::BasicBlock::Create(Ctx, "merge", F);

  llvm::IRBuilder<> Builder(Entry);
  Builder.CreateCondBr(Cond, Then, Else);
  Builder.SetInsertPoint(Then);
  Builder.CreateBr(Merge);
  Builder.SetInsertPoint(Else);
  Builder.CreateBr(Merge);
  Builder.SetInsertPoint(Merge);

  auto *Phi0 = Builder.CreatePHI(I32, 2);
  Phi0->addIncoming(A, Then);
  Phi0->addIncoming(B, Else);
  auto *Phi1 = Builder.CreatePHI(I32, 2);
  Phi1->addIncoming(B, Then);
  Phi1->addIncoming(A, Else);
  // Keep a side-effecting call in the merge block so RetDup does not fold
  // these PHIs away; this test covers the HType handoff of demoted PHIs.
  Builder.CreateCall(Sink, {Phi0});
  Builder.CreateRet(Builder.CreateAdd(Phi0, Phi1));

  notdec::llvm2c::HTypeResult HT;
  HT.HTCtx = std::make_shared<notdec::ast::HTypeContext>();
  auto *I32Ty = HT.HTCtx->getIntegerType(false, 32, false);
  HT.ValueTypesLower.insert({Phi0, I32Ty});
  HT.ValueTypesUpper.insert({Phi0, I32Ty});
  HT.ValueTypesLower.insert({Phi1, I32Ty});
  HT.ValueTypesUpper.insert({Phi1, I32Ty});
  HT.ContraVariantValues.insert(Phi1);

  llvm::LoopAnalysisManager LAM;
  llvm::FunctionAnalysisManager FAM;
  llvm::CGSCCAnalysisManager CGAM;
  llvm::ModuleAnalysisManager MAM;
  llvm::PassBuilder PB;
  PB.registerModuleAnalyses(MAM);
  PB.registerCGSCCAnalyses(CGAM);
  PB.registerFunctionAnalyses(FAM);
  PB.registerLoopAnalyses(LAM);
  PB.crossRegisterProxies(LAM, FAM, CGAM, MAM);

  notdec::llvm2c::demoteSSAFixHT(M, MAM, HT, nullptr);

  assert(!hasPhi(*F));
  assert(!HT.hasValueType(Phi0, true));
  assert(!HT.hasValueType(Phi0, false));
  assert(!HT.hasValueType(Phi1, true));
  assert(!HT.hasValueType(Phi1, false));
  assert(!HT.prefersUpperValueType(Phi0));
  assert(!HT.prefersUpperValueType(Phi1));
  assert(HT.ValueTypesLower.count(Phi0) == 0);
  assert(HT.ValueTypesUpper.count(Phi0) == 0);
  assert(HT.ValueTypesLower.count(Phi1) == 0);
  assert(HT.ValueTypesUpper.count(Phi1) == 0);

  bool FoundPhi = false;
  bool FoundPhi1 = false;
  bool FoundContraVariant = false;
  for (llvm::BasicBlock &BB : *F) {
    for (llvm::Instruction &I : BB) {
      auto *AI = llvm::dyn_cast<llvm::AllocaInst>(&I);
      if (AI == nullptr || !AI->getAllocatedType()->isIntegerTy()) {
        continue;
      }

      auto *LowerTy = HT.getValueType(AI, true);
      auto *UpperTy = HT.getValueType(AI, false);
      if (LowerTy == nullptr || UpperTy == nullptr) {
        continue;
      }
      if (!LowerTy->isPointerType() || !UpperTy->isPointerType()) {
        continue;
      }
      if (LowerTy->getPointeeType() != I32Ty ||
          UpperTy->getPointeeType() != I32Ty) {
        continue;
      }

      if (AI->getName() == "notdec.phi") {
        FoundPhi = true;
      } else if (AI->getName() == "notdec.phi1") {
        FoundPhi1 = true;
      }
      if (HT.ContraVariantValues.count(AI) != 0) {
        FoundContraVariant = true;
      }
    }
  }

  assert(FoundPhi);
  assert(FoundPhi1);
  assert(FoundContraVariant);
}

void testDemoteSSAFixHTDropsPhiRefsFromWrittenTypes() {
  llvm::LLVMContext Ctx;
  llvm::Module M("phi-demote-test-write-filter", Ctx);
  M.setDataLayout("e-p:32:32");

  llvm::Type *I1 = llvm::Type::getInt1Ty(Ctx);
  llvm::Type *I32 = llvm::Type::getInt32Ty(Ctx);
  auto *FTy = llvm::FunctionType::get(I32, {I1, I32, I32}, false);
  auto *F = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                   "filter_phi_refs", M);

  auto ArgIt = F->arg_begin();
  llvm::Argument *Cond = &*ArgIt++;
  llvm::Argument *A = &*ArgIt++;
  llvm::Argument *B = &*ArgIt++;

  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  auto *Then = llvm::BasicBlock::Create(Ctx, "then", F);
  auto *Else = llvm::BasicBlock::Create(Ctx, "else", F);
  auto *Merge = llvm::BasicBlock::Create(Ctx, "merge", F);

  llvm::IRBuilder<> Builder(Entry);
  Builder.CreateCondBr(Cond, Then, Else);
  Builder.SetInsertPoint(Then);
  Builder.CreateBr(Merge);
  Builder.SetInsertPoint(Else);
  Builder.CreateBr(Merge);
  Builder.SetInsertPoint(Merge);

  auto *Phi = Builder.CreatePHI(I32, 2);
  Phi->addIncoming(A, Then);
  Phi->addIncoming(B, Else);
  Builder.CreateRet(Phi);

  notdec::llvm2c::HTypeResult HT;
  HT.HTCtx = std::make_shared<notdec::ast::HTypeContext>();
  auto *I32Ty = HT.HTCtx->getIntegerType(false, 32, false);
  HT.ValueTypesLower.insert({Phi, I32Ty});
  HT.ValueTypesUpper.insert({Phi, I32Ty});
  HT.ContraVariantValues.insert(Phi);
  HT.ValueTypesLower.insert({A, I32Ty});

  llvm::LoopAnalysisManager LAM;
  llvm::FunctionAnalysisManager FAM;
  llvm::CGSCCAnalysisManager CGAM;
  llvm::ModuleAnalysisManager MAM;
  llvm::PassBuilder PB;
  PB.registerModuleAnalyses(MAM);
  PB.registerCGSCCAnalyses(CGAM);
  PB.registerFunctionAnalyses(FAM);
  PB.registerLoopAnalyses(LAM);
  PB.crossRegisterProxies(LAM, FAM, CGAM, MAM);

  notdec::llvm2c::demoteSSAFixHT(M, MAM, HT, nullptr);

  assert(!HT.hasValueType(Phi, true));
  assert(!HT.hasValueType(Phi, false));
  assert(!HT.prefersUpperValueType(Phi));
  assert(HT.ValueTypesLower.count(Phi) == 0);
  assert(HT.ValueTypesUpper.count(Phi) == 0);
  assert(HT.hasValueType(A, true));
}

void testDemoteSSAFixHTMovesNamedPhiTypesToDemotedAlloca() {
  llvm::LLVMContext Ctx;
  llvm::Module M("phi-demote-test-named", Ctx);
  M.setDataLayout("e-p:32:32");

  auto *SinkTy = llvm::FunctionType::get(llvm::Type::getVoidTy(Ctx),
                                         {llvm::Type::getInt32Ty(Ctx)}, false);
  auto *Sink = llvm::Function::Create(SinkTy, llvm::GlobalValue::ExternalLinkage,
                                      "sink", M);
  llvm::Type *I1 = llvm::Type::getInt1Ty(Ctx);
  llvm::Type *I32 = llvm::Type::getInt32Ty(Ctx);
  auto *FTy = llvm::FunctionType::get(I32, {I1, I32, I32}, false);
  auto *F = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                   "named_phi", M);

  auto ArgIt = F->arg_begin();
  llvm::Argument *Cond = &*ArgIt++;
  llvm::Argument *A = &*ArgIt++;
  llvm::Argument *B = &*ArgIt++;

  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  auto *Then = llvm::BasicBlock::Create(Ctx, "then", F);
  auto *Else = llvm::BasicBlock::Create(Ctx, "else", F);
  auto *Merge = llvm::BasicBlock::Create(Ctx, "merge", F);

  llvm::IRBuilder<> Builder(Entry);
  Builder.CreateCondBr(Cond, Then, Else);
  Builder.SetInsertPoint(Then);
  Builder.CreateBr(Merge);
  Builder.SetInsertPoint(Else);
  Builder.CreateBr(Merge);
  Builder.SetInsertPoint(Merge);

  auto *Phi = Builder.CreatePHI(I32, 2, "mergev");
  Phi->addIncoming(A, Then);
  Phi->addIncoming(B, Else);
  Builder.CreateCall(Sink, {Phi});
  Builder.CreateRet(Builder.CreateAdd(Phi, llvm::ConstantInt::get(I32, 1)));

  notdec::llvm2c::HTypeResult HT;
  HT.HTCtx = std::make_shared<notdec::ast::HTypeContext>();
  auto *I32Ty = HT.HTCtx->getIntegerType(false, 32, false);
  HT.ValueTypesLower.insert({Phi, I32Ty});
  HT.ValueTypesUpper.insert({Phi, I32Ty});
  HT.ContraVariantValues.insert(Phi);

  llvm::LoopAnalysisManager LAM;
  llvm::FunctionAnalysisManager FAM;
  llvm::CGSCCAnalysisManager CGAM;
  llvm::ModuleAnalysisManager MAM;
  llvm::PassBuilder PB;
  PB.registerModuleAnalyses(MAM);
  PB.registerCGSCCAnalyses(CGAM);
  PB.registerFunctionAnalyses(FAM);
  PB.registerLoopAnalyses(LAM);
  PB.crossRegisterProxies(LAM, FAM, CGAM, MAM);

  notdec::llvm2c::demoteSSAFixHT(M, MAM, HT, nullptr);

  assert(!hasPhi(*F));
  llvm::AllocaInst *PhiSlot = nullptr;
  for (llvm::BasicBlock &BB : *F) {
    for (llvm::Instruction &I : BB) {
      if (auto *AI = llvm::dyn_cast<llvm::AllocaInst>(&I)) {
        if (AI->getAllocatedType()->isIntegerTy()) {
          PhiSlot = AI;
        }
      }
    }
  }

  assert(PhiSlot != nullptr);
  assert(HT.hasValueType(PhiSlot, true));
  assert(HT.hasValueType(PhiSlot, false));
  assert(HT.getValueType(PhiSlot, true) != nullptr);
  assert(HT.getValueType(PhiSlot, false) != nullptr);
  assert(HT.getValueType(PhiSlot, true)->isPointerType());
  assert(HT.getValueType(PhiSlot, false)->isPointerType());
  assert(HT.getValueType(PhiSlot, true)->getPointeeType() == I32Ty);
  assert(HT.getValueType(PhiSlot, false)->getPointeeType() == I32Ty);
  assert(HT.prefersUpperValueType(PhiSlot));
  assert(HT.ContraVariantValues.count(PhiSlot) != 0);
  assert(HT.ValueTypesLower.count(Phi) == 0);
  assert(HT.ValueTypesUpper.count(Phi) == 0);
  (void)Sink;
}

void testHTypeResultErasesTypesForDemotedValues() {
  llvm::LLVMContext Ctx;
  llvm::Module M("phi-demote-htype-cleanup", Ctx);
  M.setDataLayout("e-p:32:32");

  llvm::Type *I1 = llvm::Type::getInt1Ty(Ctx);
  llvm::Type *I32 = llvm::Type::getInt32Ty(Ctx);
  auto *FTy = llvm::FunctionType::get(I32, {I1}, false);
  auto *F = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                   "cleanup_refs", M);

  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  llvm::IRBuilder<> Builder(Entry);
  auto *Alloca = Builder.CreateAlloca(I32, nullptr, "slot");
  auto *Constant = llvm::ConstantInt::get(I32, 7);
  auto *Callee = llvm::Function::Create(
      llvm::FunctionType::get(llvm::Type::getVoidTy(Ctx), false),
      llvm::GlobalValue::ExternalLinkage, "callee", M);
  auto *Call = Builder.CreateCall(Callee);
  Builder.CreateRet(Constant);

  notdec::llvm2c::HTypeResult HT;
  HT.HTCtx = std::make_shared<notdec::ast::HTypeContext>();
  auto *I32Ty = HT.HTCtx->getIntegerType(false, 32, false);

  HT.ValueTypesLower.emplace(Alloca, I32Ty);
  HT.ValueTypesUpper.emplace(Alloca, I32Ty);
  HT.ValueTypesLower.emplace(notdec::UConstant{Constant, Call, 0}, I32Ty);
  HT.ValueTypesUpper.emplace(notdec::UConstant{Constant, Call, 0}, I32Ty);
  HT.ValueTypesLower.emplace(notdec::StackObject{Alloca}, I32Ty);
  HT.ValueTypesUpper.emplace(notdec::StackObject{Alloca}, I32Ty);
  HT.ValueTypesLower.emplace(notdec::HeapObject{Call}, I32Ty);
  HT.ValueTypesUpper.emplace(notdec::HeapObject{Call}, I32Ty);
  HT.ContraVariantValues.insert(Alloca);
  HT.ContraVariantValues.insert(notdec::UConstant{Constant, Call, 0});
  HT.ContraVariantValues.insert(notdec::StackObject{Alloca});
  HT.ContraVariantValues.insert(notdec::HeapObject{Call});

  std::set<const llvm::Value *> DemotedValues;
  DemotedValues.insert(Alloca);
  DemotedValues.insert(Constant);
  DemotedValues.insert(Call);
  HT.eraseTypesForDemotedValues(DemotedValues);

  assert(!HT.hasValueType(Alloca, true));
  assert(!HT.hasValueType(notdec::StackObject{Alloca}, true));
  assert(!HT.hasValueType(notdec::HeapObject{Call}, true));
  assert(!HT.hasValueType(notdec::UConstant{Constant, Call, 0}, true));
  assert(!HT.prefersUpperValueType(Alloca));
  assert(!HT.prefersUpperValueType(notdec::StackObject{Alloca}));
  assert(!HT.prefersUpperValueType(notdec::HeapObject{Call}));
  assert(!HT.prefersUpperValueType(notdec::UConstant{Constant, Call, 0}));
}

void testColdTailDupUnreachableExit() {
  llvm::LLVMContext Ctx;
  llvm::Module M("cold-tail-dup-unreachable", Ctx);
  llvm::Type *VoidTy = llvm::Type::getVoidTy(Ctx);
  llvm::Type *I1 = llvm::Type::getInt1Ty(Ctx);
  llvm::Type *I32 = llvm::Type::getInt32Ty(Ctx);
  llvm::Type *I64 = llvm::Type::getInt64Ty(Ctx);

  auto *Sink = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {I64}, false),
      llvm::GlobalValue::ExternalLinkage, "sink", M);
  auto *ExitFn = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {I32}, false),
      llvm::GlobalValue::ExternalLinkage, "exit_fn", M);
  auto *F = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {I1, I64, I64}, false),
      llvm::GlobalValue::ExternalLinkage, "cold_unreachable", M);

  auto ArgIt = F->arg_begin();
  llvm::Argument *Cond = &*ArgIt++;
  llvm::Argument *A = &*ArgIt++;
  llvm::Argument *B = &*ArgIt++;

  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  auto *Then = llvm::BasicBlock::Create(Ctx, "then", F);
  auto *Else = llvm::BasicBlock::Create(Ctx, "else", F);
  auto *Other = llvm::BasicBlock::Create(Ctx, "other", F);
  auto *Cold = llvm::BasicBlock::Create(Ctx, "cold", F);

  llvm::IRBuilder<> Builder(Entry);
  Builder.CreateCondBr(Cond, Then, Else);
  Builder.SetInsertPoint(Then);
  auto *TV = Builder.CreateAdd(A, llvm::ConstantInt::get(I64, 1), "tv");
  Builder.CreateBr(Cold);
  Builder.SetInsertPoint(Else);
  auto *EV = Builder.CreateAdd(B, llvm::ConstantInt::get(I64, 2), "ev");
  Builder.CreateCondBr(Cond, Other, Cold);
  Builder.SetInsertPoint(Other);
  Builder.CreateRetVoid();
  Builder.SetInsertPoint(Cold);
  auto *Phi = Builder.CreatePHI(I64, 2, "coldval");
  Phi->addIncoming(TV, Then);
  Phi->addIncoming(EV, Else);
  Builder.CreateCall(Sink, {Phi});
  Builder.CreateCall(ExitFn, {llvm::ConstantInt::get(I32, 1)});
  Builder.CreateUnreachable();

  llvm::FunctionAnalysisManager FAM;
  notdec::llvm2c::ColdTailDupPass Pass;
  (void)Pass.run(*F, FAM);

  assert(verifies(*F));
  assert(!hasPhi(*F));
  assert(llvm::isa<llvm::UnreachableInst>(Then->getTerminator()));

  llvm::BasicBlock *Dup = nullptr;
  bool ColdStillPresent = false;
  unsigned SinkCalls = 0;
  unsigned ExitCalls = 0;
  unsigned UnreachableCount = 0;
  for (llvm::BasicBlock &BB : *F) {
    if (BB.getName() == "cold") {
      ColdStillPresent = true;
    }
    if (BB.getName().ends_with("_dup")) {
      Dup = &BB;
    }
    for (llvm::Instruction &I : BB) {
      if (auto *CI = llvm::dyn_cast<llvm::CallInst>(&I)) {
        if (CI->getCalledFunction() == Sink) {
          ++SinkCalls;
        } else if (CI->getCalledFunction() == ExitFn) {
          ++ExitCalls;
        }
      }
      if (llvm::isa<llvm::UnreachableInst>(&I)) {
        ++UnreachableCount;
      }
    }
  }
  assert(!ColdStillPresent);
  assert(Dup != nullptr);
  assert(SinkCalls == 2);
  assert(ExitCalls == 2);
  assert(UnreachableCount == 2);

  llvm::CallInst *ThenSink = nullptr;
  for (llvm::Instruction &I : *Then) {
    if (auto *CI = llvm::dyn_cast<llvm::CallInst>(&I)) {
      if (CI->getCalledFunction() == Sink) {
        ThenSink = CI;
      }
    }
  }
  assert(ThenSink != nullptr);
  assert(ThenSink->getCalledFunction() == Sink);
  assert(ThenSink->getArgOperand(0) == TV);

  auto *ElseBr = llvm::dyn_cast<llvm::BranchInst>(Else->getTerminator());
  assert(ElseBr != nullptr && ElseBr->isConditional());
  bool BranchesToDup = false;
  for (unsigned i = 0; i < ElseBr->getNumSuccessors(); ++i) {
    if (ElseBr->getSuccessor(i) == Dup) {
      BranchesToDup = true;
    }
  }
  assert(BranchesToDup);

  llvm::CallInst *DupSink = nullptr;
  for (llvm::Instruction &I : *Dup) {
    if (auto *CI = llvm::dyn_cast<llvm::CallInst>(&I)) {
      if (CI->getCalledFunction() == Sink) {
        DupSink = CI;
      }
    }
  }
  assert(DupSink != nullptr);
  assert(DupSink->getArgOperand(0) == EV);
}

void testColdTailDupBranchToExitBlock() {
  llvm::LLVMContext Ctx;
  llvm::Module M("cold-tail-dup-br", Ctx);
  llvm::Type *VoidTy = llvm::Type::getVoidTy(Ctx);
  llvm::Type *I1 = llvm::Type::getInt1Ty(Ctx);
  llvm::Type *I32 = llvm::Type::getInt32Ty(Ctx);
  llvm::Type *I64 = llvm::Type::getInt64Ty(Ctx);

  auto *Sink = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {I64}, false),
      llvm::GlobalValue::ExternalLinkage, "sink", M);
  auto *ExitFn = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {I32}, false),
      llvm::GlobalValue::ExternalLinkage, "exit_fn", M);
  auto *F = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {I1, I64, I64}, false),
      llvm::GlobalValue::ExternalLinkage, "cold_br_exit", M);

  auto ArgIt = F->arg_begin();
  llvm::Argument *Cond = &*ArgIt++;
  llvm::Argument *A = &*ArgIt++;
  llvm::Argument *B = &*ArgIt++;

  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  auto *P1 = llvm::BasicBlock::Create(Ctx, "p1", F);
  auto *P2 = llvm::BasicBlock::Create(Ctx, "p2", F);
  auto *Cold = llvm::BasicBlock::Create(Ctx, "cold", F);
  auto *ExitBB = llvm::BasicBlock::Create(Ctx, "exit_bb", F);

  llvm::IRBuilder<> Builder(Entry);
  Builder.CreateCondBr(Cond, P1, P2);
  Builder.SetInsertPoint(P1);
  Builder.CreateBr(Cold);
  Builder.SetInsertPoint(P2);
  Builder.CreateBr(Cold);
  Builder.SetInsertPoint(Cold);
  auto *Phi = Builder.CreatePHI(I64, 2, "coldval");
  Phi->addIncoming(A, P1);
  Phi->addIncoming(B, P2);
  Builder.CreateCall(Sink, {Phi});
  Builder.CreateBr(ExitBB);
  Builder.SetInsertPoint(ExitBB);
  Builder.CreateCall(ExitFn, {llvm::ConstantInt::get(I32, 1)});
  Builder.CreateUnreachable();

  llvm::FunctionAnalysisManager FAM;
  notdec::llvm2c::ColdTailDupPass Pass;
  (void)Pass.run(*F, FAM);

  assert(verifies(*F));
  assert(!hasPhi(*F));
  bool ColdStillPresent = false;
  for (llvm::BasicBlock &BB : *F) {
    if (BB.getName() == "cold") {
      ColdStillPresent = true;
    }
  }
  assert(!ColdStillPresent);
  assert(llvm::cast<llvm::BranchInst>(P1->getTerminator())->getSuccessor(0) ==
         ExitBB);
  assert(llvm::cast<llvm::BranchInst>(P2->getTerminator())->getSuccessor(0) ==
         ExitBB);

  unsigned SinkCalls = 0;
  unsigned ExitCalls = 0;
  for (llvm::BasicBlock &BB : *F) {
    for (llvm::Instruction &I : BB) {
      if (auto *CI = llvm::dyn_cast<llvm::CallInst>(&I)) {
        if (CI->getCalledFunction() == Sink) {
          ++SinkCalls;
        } else if (CI->getCalledFunction() == ExitFn) {
          ++ExitCalls;
        }
      }
    }
  }
  assert(SinkCalls == 2);
  assert(ExitCalls == 1);
  auto *P1Sink = llvm::cast<llvm::CallInst>(&P1->front());
  assert(P1Sink->getCalledFunction() == Sink);
  assert(P1Sink->getArgOperand(0) == A);
  auto *P2Sink = llvm::cast<llvm::CallInst>(&P2->front());
  assert(P2Sink->getCalledFunction() == Sink);
  assert(P2Sink->getArgOperand(0) == B);
}

void testColdTailDupSkipsNoPhiSharedColdBlock() {
  llvm::LLVMContext Ctx;
  llvm::Module M("cold-tail-dup-no-phi", Ctx);
  llvm::Type *VoidTy = llvm::Type::getVoidTy(Ctx);
  llvm::Type *I1 = llvm::Type::getInt1Ty(Ctx);
  llvm::Type *I32 = llvm::Type::getInt32Ty(Ctx);
  llvm::Type *I64 = llvm::Type::getInt64Ty(Ctx);

  auto *Sink = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {I64}, false),
      llvm::GlobalValue::ExternalLinkage, "sink", M);
  auto *ExitFn = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {I32}, false),
      llvm::GlobalValue::ExternalLinkage, "exit_fn", M);
  auto *F = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {I1, I64}, false),
      llvm::GlobalValue::ExternalLinkage, "cold_no_phi", M);

  auto ArgIt = F->arg_begin();
  llvm::Argument *Cond = &*ArgIt++;
  llvm::Argument *A = &*ArgIt++;

  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  auto *P1 = llvm::BasicBlock::Create(Ctx, "p1", F);
  auto *P2 = llvm::BasicBlock::Create(Ctx, "p2", F);
  auto *Cold = llvm::BasicBlock::Create(Ctx, "cold", F);

  llvm::IRBuilder<> Builder(Entry);
  Builder.CreateCondBr(Cond, P1, P2);
  Builder.SetInsertPoint(P1);
  Builder.CreateBr(Cold);
  Builder.SetInsertPoint(P2);
  Builder.CreateBr(Cold);
  Builder.SetInsertPoint(Cold);
  Builder.CreateCall(Sink, {A});
  Builder.CreateCall(ExitFn, {llvm::ConstantInt::get(I32, 1)});
  Builder.CreateUnreachable();

  llvm::FunctionAnalysisManager FAM;
  notdec::llvm2c::ColdTailDupPass Pass;
  (void)Pass.run(*F, FAM);

  assert(verifies(*F));
  bool ColdStillPresent = false;
  bool HasDup = false;
  unsigned SinkCalls = 0;
  unsigned ExitCalls = 0;
  for (llvm::BasicBlock &BB : *F) {
    if (BB.getName() == "cold") {
      ColdStillPresent = true;
    }
    if (BB.getName().ends_with("_dup")) {
      HasDup = true;
    }
    for (llvm::Instruction &I : BB) {
      if (auto *CI = llvm::dyn_cast<llvm::CallInst>(&I)) {
        if (CI->getCalledFunction() == Sink) {
          ++SinkCalls;
        } else if (CI->getCalledFunction() == ExitFn) {
          ++ExitCalls;
        }
      }
    }
  }
  assert(ColdStillPresent);
  assert(!HasDup);
  assert(SinkCalls == 1);
  assert(ExitCalls == 1);
  assert(llvm::cast<llvm::BranchInst>(P1->getTerminator())->getSuccessor(0) ==
         Cold);
  assert(llvm::cast<llvm::BranchInst>(P2->getTerminator())->getSuccessor(0) ==
         Cold);
}

void testColdTailDupMergesIdenticalNoPhiColdBlocks() {
  llvm::LLVMContext Ctx;
  llvm::Module M("cold-tail-merge-no-phi", Ctx);
  llvm::Type *VoidTy = llvm::Type::getVoidTy(Ctx);
  llvm::Type *I1 = llvm::Type::getInt1Ty(Ctx);
  llvm::Type *I32 = llvm::Type::getInt32Ty(Ctx);
  llvm::Type *I64 = llvm::Type::getInt64Ty(Ctx);

  auto *Sink = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {I64}, false),
      llvm::GlobalValue::ExternalLinkage, "sink", M);
  auto *ExitFn = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {I32}, false),
      llvm::GlobalValue::ExternalLinkage, "exit_fn", M);
  auto *F = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {I1, I64}, false),
      llvm::GlobalValue::ExternalLinkage, "cold_merge_no_phi", M);

  auto ArgIt = F->arg_begin();
  llvm::Argument *Cond = &*ArgIt++;
  llvm::Argument *A = &*ArgIt++;

  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  auto *P1 = llvm::BasicBlock::Create(Ctx, "p1", F);
  auto *P2 = llvm::BasicBlock::Create(Ctx, "p2", F);
  auto *Cold1 = llvm::BasicBlock::Create(Ctx, "cold1", F);
  auto *Cold2 = llvm::BasicBlock::Create(Ctx, "cold2", F);

  llvm::IRBuilder<> Builder(Entry);
  Builder.CreateCondBr(Cond, P1, P2);
  Builder.SetInsertPoint(P1);
  Builder.CreateBr(Cold1);
  Builder.SetInsertPoint(P2);
  Builder.CreateBr(Cold2);
  auto buildCold = [&](llvm::BasicBlock *BB) {
    Builder.SetInsertPoint(BB);
    auto *Add = Builder.CreateAdd(A, llvm::ConstantInt::get(I64, 32), "off");
    auto *Ptr = Builder.CreateIntToPtr(Add, llvm::PointerType::getUnqual(Ctx),
                                       "ptr");
    auto *Load = Builder.CreateLoad(I64, Ptr, "val");
    Builder.CreateCall(Sink, {Load});
    Builder.CreateCall(ExitFn, {llvm::ConstantInt::get(I32, 1)});
    Builder.CreateUnreachable();
  };
  buildCold(Cold1);
  buildCold(Cold2);

  llvm::FunctionAnalysisManager FAM;
  notdec::llvm2c::ColdTailDupPass Pass;
  (void)Pass.run(*F, FAM);

  assert(verifies(*F));
  unsigned ColdBlocks = 0;
  unsigned SinkCalls = 0;
  unsigned ExitCalls = 0;
  llvm::BasicBlock *Merged = nullptr;
  for (llvm::BasicBlock &BB : *F) {
    if (BB.getName().starts_with("cold")) {
      ++ColdBlocks;
      Merged = &BB;
    }
    if (BB.getName().ends_with("_dup")) {
      Merged = nullptr;
    }
    for (llvm::Instruction &I : BB) {
      if (auto *CI = llvm::dyn_cast<llvm::CallInst>(&I)) {
        if (CI->getCalledFunction() == Sink) {
          ++SinkCalls;
        } else if (CI->getCalledFunction() == ExitFn) {
          ++ExitCalls;
        }
      }
    }
  }
  assert(ColdBlocks == 1);
  assert(Merged != nullptr);
  assert(SinkCalls == 1);
  assert(ExitCalls == 1);
  assert(llvm::cast<llvm::BranchInst>(P1->getTerminator())->getSuccessor(0) ==
         Merged);
  assert(llvm::cast<llvm::BranchInst>(P2->getTerminator())->getSuccessor(0) ==
         Merged);
}

void testEvmColdTailDupExcludesZeroCodegenMarkers() {
  llvm::LLVMContext Ctx;
  llvm::Module M("evm-cold-tail-dup-markers", Ctx);
  M.setTargetTriple(llvm::Triple("evm-unknown-unknown"));
  llvm::Type *VoidTy = llvm::Type::getVoidTy(Ctx);
  llvm::Type *I1 = llvm::Type::getInt1Ty(Ctx);
  llvm::Type *I256 = llvm::Type::getIntNTy(Ctx, 256);
  llvm::Type *PtrTy = llvm::PointerType::getUnqual(Ctx);

  auto *Revert = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {PtrTy, I256, I256}, false),
      llvm::GlobalValue::ExternalLinkage, "evm_revert", M);
  auto makeMarker = [&](const char *Name) {
    return llvm::Function::Create(
        llvm::FunctionType::get(VoidTy, {I256}, false),
        llvm::GlobalValue::ExternalLinkage, Name, M);
  };
  auto *Hidden = makeMarker("notdec_solidity_rewrite_hidden");
  auto *PanicMarker = makeMarker("notdec_solidity_rewrite_revert_panic");
  auto *RevertMarker = makeMarker("notdec_solidity_rewrite_revert");

  auto *F = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {PtrTy, I1, I256}, false),
      llvm::GlobalValue::ExternalLinkage, "evm_panic_tail", M);
  auto ArgIt = F->arg_begin();
  llvm::Argument *Mem = &*ArgIt++;
  llvm::Argument *Cond = &*ArgIt++;
  llvm::Argument *Seed = &*ArgIt++;

  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  auto *P1 = llvm::BasicBlock::Create(Ctx, "p1", F);
  auto *P2 = llvm::BasicBlock::Create(Ctx, "p2", F);
  auto *Panic = llvm::BasicBlock::Create(Ctx, "panic", F);

  llvm::IRBuilder<> Builder(Entry);
  llvm::Value *Acc = Seed;
  for (int i = 0; i < 30; ++i) {
    Acc = Builder.CreateAdd(Acc, llvm::ConstantInt::get(I256, i + 1));
  }
  Builder.CreateCondBr(Cond, P1, P2);
  Builder.SetInsertPoint(P1);
  Builder.CreateBr(Panic);
  Builder.SetInsertPoint(P2);
  Builder.CreateBr(Panic);

  Builder.SetInsertPoint(Panic);
  // 4 effective instructions + 3 zero-codegen marker calls (7 > 6 total,
  // 4 <= 6 effective) followed by unreachable.
  auto *A = Builder.CreateAdd(Seed, llvm::ConstantInt::get(I256, 1), "a");
  Builder.CreateStore(A, Mem);
  Builder.CreateStore(llvm::ConstantInt::get(I256, 65), Mem);
  Builder.CreateCall(
      Revert, {Mem, llvm::ConstantInt::get(I256, 0),
               llvm::ConstantInt::get(I256, 36)});
  Builder.CreateCall(Hidden, {llvm::ConstantInt::get(I256, 298807568701158885)});
  Builder.CreateCall(PanicMarker, {llvm::ConstantInt::get(I256, 65)});
  Builder.CreateCall(RevertMarker,
                     {llvm::ConstantInt::get(I256, 5004776367445734928)});
  Builder.CreateUnreachable();

  llvm::FunctionAnalysisManager FAM;
  notdec::llvm2c::ColdTailDupPass Pass;
  (void)Pass.run(*F, FAM);

  assert(verifies(*F));
  assert(!hasPhi(*F));
  unsigned RevertBlocks = 0;
  unsigned DupBlocks = 0;
  unsigned MarkerCalls = 0;
  for (llvm::BasicBlock &BB : *F) {
    if (BB.getName().contains("_evmdup")) {
      ++DupBlocks;
    }
    for (llvm::Instruction &I : BB) {
      if (auto *CB = llvm::dyn_cast<llvm::CallBase>(&I)) {
        const llvm::Function *Callee = CB->getCalledFunction();
        if (Callee == nullptr) {
          continue;
        }
        if (Callee == Revert) {
          ++RevertBlocks;
        } else if (Callee->getName().starts_with("notdec_solidity_")) {
          ++MarkerCalls;
        }
      }
    }
  }
  assert(DupBlocks == 1);
  assert(RevertBlocks == 2);
  assert(MarkerCalls == 6);
  llvm::BasicBlock *P1Tail =
      llvm::cast<llvm::BranchInst>(P1->getTerminator())->getSuccessor(0);
  llvm::BasicBlock *P2Tail =
      llvm::cast<llvm::BranchInst>(P2->getTerminator())->getSuccessor(0);
  assert(P1Tail != P2Tail);
  assert(P1Tail->hasNPredecessors(1));
  assert(P2Tail->hasNPredecessors(1));
}

void testEvmColdTailDupRevertTailWith12Preds() {
  llvm::LLVMContext Ctx;
  llvm::Module M("evm-cold-tail-dup-revert-preds", Ctx);
  M.setTargetTriple(llvm::Triple("evm-unknown-unknown"));
  llvm::Type *VoidTy = llvm::Type::getVoidTy(Ctx);
  llvm::Type *I32 = llvm::Type::getInt32Ty(Ctx);
  llvm::Type *I256 = llvm::Type::getIntNTy(Ctx, 256);
  llvm::Type *PtrTy = llvm::PointerType::getUnqual(Ctx);

  auto *Revert = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {PtrTy, I256, I256}, false),
      llvm::GlobalValue::ExternalLinkage, "evm_revert", M);
  auto *F = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {PtrTy, I32, I256}, false),
      llvm::GlobalValue::ExternalLinkage, "revert_many_preds", M);
  auto ArgIt = F->arg_begin();
  llvm::Argument *Mem = &*ArgIt++;
  llvm::Argument *Sel = &*ArgIt++;
  llvm::Argument *Seed = &*ArgIt++;

  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  llvm::SmallVector<llvm::BasicBlock *, 12> Preds;
  for (unsigned i = 0; i < 12; ++i) {
    Preds.push_back(llvm::BasicBlock::Create(Ctx, "pred", F));
  }
  auto *RevertBB = llvm::BasicBlock::Create(Ctx, "revert_tail", F);

  llvm::IRBuilder<> Builder(Entry);
  llvm::Value *Acc = Seed;
  for (int i = 0; i < 90; ++i) {
    Acc = Builder.CreateAdd(Acc, llvm::ConstantInt::get(I256, i + 1));
  }
  auto *SI = Builder.CreateSwitch(Sel, Preds[11], 11);
  for (unsigned i = 0; i < 11; ++i) {
    SI->addCase(llvm::ConstantInt::get(llvm::cast<llvm::IntegerType>(I32), i),
                Preds[i]);
  }
  for (unsigned i = 0; i < 12; ++i) {
    Builder.SetInsertPoint(Preds[i]);
    Builder.CreateBr(RevertBB);
  }
  Builder.SetInsertPoint(RevertBB);
  Builder.CreateCall(
      Revert, {Mem, llvm::ConstantInt::get(I256, 0),
               llvm::ConstantInt::get(I256, 0)});
  Builder.CreateUnreachable();

  llvm::FunctionAnalysisManager FAM;
  notdec::llvm2c::ColdTailDupPass Pass;
  (void)Pass.run(*F, FAM);

  assert(verifies(*F));
  assert(!hasPhi(*F));
  unsigned RevertBlocks = 0;
  unsigned DupBlocks = 0;
  llvm::SmallPtrSet<llvm::BasicBlock *, 16> Tails;
  for (llvm::BasicBlock &BB : *F) {
    if (BB.getName().contains("_evmdup")) {
      ++DupBlocks;
    }
    for (llvm::Instruction &I : BB) {
      if (auto *CB = llvm::dyn_cast<llvm::CallBase>(&I)) {
        if (CB->getCalledFunction() == Revert) {
          ++RevertBlocks;
          assert(BB.hasNPredecessors(1));
        }
      }
    }
  }
  assert(DupBlocks == 11);
  assert(RevertBlocks == 12);
  for (llvm::BasicBlock *Pred : Preds) {
    llvm::BasicBlock *Tail =
        llvm::cast<llvm::BranchInst>(Pred->getTerminator())->getSuccessor(0);
    assert(Tails.insert(Tail).second);
    assert(Tail->hasNPredecessors(1));
  }
  assert(Tails.size() == 12);
}

void testEvmColdTailDupSkipsNonRevertRetTailWith12Preds() {
  llvm::LLVMContext Ctx;
  llvm::Module M("evm-cold-tail-dup-plain-ret-preds", Ctx);
  M.setTargetTriple(llvm::Triple("evm-unknown-unknown"));
  llvm::Type *VoidTy = llvm::Type::getVoidTy(Ctx);
  llvm::Type *I32 = llvm::Type::getInt32Ty(Ctx);

  auto *F = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {I32}, false),
      llvm::GlobalValue::ExternalLinkage, "plain_ret_many_preds", M);
  llvm::Argument *Sel = &*F->arg_begin();

  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  llvm::SmallVector<llvm::BasicBlock *, 12> Preds;
  for (unsigned i = 0; i < 12; ++i) {
    Preds.push_back(llvm::BasicBlock::Create(Ctx, "pred", F));
  }
  auto *RetBB = llvm::BasicBlock::Create(Ctx, "ret_tail", F);

  llvm::IRBuilder<> Builder(Entry);
  // 45 live adds keep the clone budget (OriginalInstrCount / 3 = 19) above
  // the 11-instruction replication cost, so the non-revert 8-predecessor
  // limit (not the budget) is what rejects cloning this tail.
  llvm::Value *SelVal = Sel;
  for (int i = 0; i < 45; ++i) {
    SelVal = Builder.CreateAdd(SelVal, llvm::ConstantInt::get(I32, i + 1));
  }
  auto *SI = Builder.CreateSwitch(SelVal, Preds[11], 11);
  for (unsigned i = 0; i < 11; ++i) {
    SI->addCase(llvm::ConstantInt::get(llvm::cast<llvm::IntegerType>(I32), i),
                Preds[i]);
  }
  for (unsigned i = 0; i < 12; ++i) {
    Builder.SetInsertPoint(Preds[i]);
    Builder.CreateBr(RetBB);
  }
  Builder.SetInsertPoint(RetBB);
  Builder.CreateRetVoid();

  llvm::FunctionAnalysisManager FAM;
  notdec::llvm2c::ColdTailDupPass Pass;
  (void)Pass.run(*F, FAM);

  assert(verifies(*F));
  assert(!hasPhi(*F));
  unsigned DupBlocks = 0;
  unsigned RetBlocks = 0;
  for (llvm::BasicBlock &BB : *F) {
    if (BB.getName().contains("_evmdup")) {
      ++DupBlocks;
    }
    if (llvm::isa<llvm::ReturnInst>(BB.getTerminator())) {
      ++RetBlocks;
    }
  }
  assert(DupBlocks == 0);
  assert(RetBlocks == 1);
  assert(RetBB->hasNPredecessors(12));
  for (llvm::BasicBlock *Pred : Preds) {
    assert(llvm::cast<llvm::BranchInst>(Pred->getTerminator())
               ->getSuccessor(0) == RetBB);
  }
}

void testEvmColdTailDupSkipsOneHopDominanceMarkerBlock() {
  llvm::LLVMContext Ctx;
  llvm::Module M("evm-cold-tail-dup-one-hop-dominance-marker", Ctx);
  M.setTargetTriple(llvm::Triple("evm-unknown-unknown"));
  llvm::Type *VoidTy = llvm::Type::getVoidTy(Ctx);
  llvm::Type *I1 = llvm::Type::getInt1Ty(Ctx);
  llvm::Type *I256 = llvm::Type::getIntNTy(Ctx, 256);

  auto *CheckedAdd = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {I256, I256, I256}, false),
      llvm::GlobalValue::ExternalLinkage,
      "notdec_solidity_rewrite_checked_add", M);
  auto *F = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {I1, I256}, false),
      llvm::GlobalValue::ExternalLinkage, "one_hop_marker_tail", M);
  auto ArgIt = F->arg_begin();
  llvm::Argument *Cond = &*ArgIt++;
  llvm::Argument *Seed = &*ArgIt++;

  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  auto *P1 = llvm::BasicBlock::Create(Ctx, "p1", F);
  auto *P2 = llvm::BasicBlock::Create(Ctx, "p2", F);
  auto *MarkerBB = llvm::BasicBlock::Create(Ctx, "marker_tail", F);
  auto *RetBB = llvm::BasicBlock::Create(Ctx, "ret_tail", F);

  llvm::IRBuilder<> Builder(Entry);
  llvm::Value *Acc = Seed;
  for (int i = 0; i < 45; ++i) {
    Acc = Builder.CreateAdd(Acc, llvm::ConstantInt::get(I256, i + 1));
  }
  Builder.CreateCondBr(Cond, P1, P2);
  Builder.SetInsertPoint(P1);
  Builder.CreateBr(MarkerBB);
  Builder.SetInsertPoint(P2);
  Builder.CreateBr(MarkerBB);
  Builder.SetInsertPoint(MarkerBB);
  Builder.CreateCall(CheckedAdd, {Seed, Acc, Seed});
  Builder.CreateBr(RetBB);
  Builder.SetInsertPoint(RetBB);
  Builder.CreateRetVoid();

  llvm::FunctionAnalysisManager FAM;
  notdec::llvm2c::ColdTailDupPass Pass;
  (void)Pass.run(*F, FAM);

  assert(verifies(*F));
  assert(!hasPhi(*F));
  unsigned DupBlocks = 0;
  unsigned MarkerCalls = 0;
  for (llvm::BasicBlock &BB : *F) {
    if (BB.getName().contains("_evmdup")) {
      ++DupBlocks;
    }
    for (llvm::Instruction &I : BB) {
      if (auto *CB = llvm::dyn_cast<llvm::CallBase>(&I)) {
        if (CB->getCalledFunction() == CheckedAdd) {
          ++MarkerCalls;
        }
      }
    }
  }
  assert(DupBlocks == 0);
  assert(MarkerCalls == 1);
  assert(MarkerBB->hasNPredecessors(2));
  assert(llvm::cast<llvm::BranchInst>(P1->getTerminator())->getSuccessor(0) ==
         MarkerBB);
  assert(llvm::cast<llvm::BranchInst>(P2->getTerminator())->getSuccessor(0) ==
         MarkerBB);
}

void testEvmColdTailDupSkipsOversizedRevertTail() {
  llvm::LLVMContext Ctx;
  llvm::Module M("evm-cold-tail-dup-oversized-revert", Ctx);
  M.setTargetTriple(llvm::Triple("evm-unknown-unknown"));
  llvm::Type *VoidTy = llvm::Type::getVoidTy(Ctx);
  llvm::Type *I1 = llvm::Type::getInt1Ty(Ctx);
  llvm::Type *I256 = llvm::Type::getIntNTy(Ctx, 256);
  llvm::Type *PtrTy = llvm::PointerType::getUnqual(Ctx);

  auto *Revert = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {PtrTy, I256, I256}, false),
      llvm::GlobalValue::ExternalLinkage, "evm_revert", M);
  auto *Hidden = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {I256}, false),
      llvm::GlobalValue::ExternalLinkage, "notdec_solidity_rewrite_hidden", M);
  auto *RevertMarker = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {I256}, false),
      llvm::GlobalValue::ExternalLinkage, "notdec_solidity_rewrite_revert", M);
  auto *F = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {PtrTy, I1, I256}, false),
      llvm::GlobalValue::ExternalLinkage, "oversized_revert_tail", M);
  auto ArgIt = F->arg_begin();
  llvm::Argument *Mem = &*ArgIt++;
  llvm::Argument *Cond = &*ArgIt++;
  llvm::Argument *Seed = &*ArgIt++;

  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  auto *P1 = llvm::BasicBlock::Create(Ctx, "p1", F);
  auto *P2 = llvm::BasicBlock::Create(Ctx, "p2", F);
  auto *Tail = llvm::BasicBlock::Create(Ctx, "oversized_tail", F);

  llvm::IRBuilder<> Builder(Entry);
  Builder.CreateCondBr(Cond, P1, P2);
  Builder.SetInsertPoint(P1);
  Builder.CreateBr(Tail);
  Builder.SetInsertPoint(P2);
  Builder.CreateBr(Tail);

  Builder.SetInsertPoint(Tail);
  // 7 effective instructions (excluding markers and terminator) > 6.
  llvm::Value *Acc = Seed;
  for (int i = 0; i < 6; ++i) {
    Acc = Builder.CreateAdd(Acc, llvm::ConstantInt::get(I256, i + 1));
  }
  Builder.CreateCall(
      Revert, {Mem, llvm::ConstantInt::get(I256, 0),
               llvm::ConstantInt::get(I256, 36)});
  Builder.CreateCall(Hidden, {llvm::ConstantInt::get(I256, 1)});
  Builder.CreateCall(RevertMarker, {llvm::ConstantInt::get(I256, 2)});
  Builder.CreateUnreachable();

  llvm::FunctionAnalysisManager FAM;
  notdec::llvm2c::ColdTailDupPass Pass;
  (void)Pass.run(*F, FAM);

  assert(verifies(*F));
  assert(!hasPhi(*F));
  unsigned DupBlocks = 0;
  for (llvm::BasicBlock &BB : *F) {
    if (BB.getName().contains("_evmdup")) {
      ++DupBlocks;
    }
  }
  assert(DupBlocks == 0);
  assert(Tail->hasNPredecessors(2));
  assert(llvm::cast<llvm::BranchInst>(P1->getTerminator())->getSuccessor(0) ==
         Tail);
  assert(llvm::cast<llvm::BranchInst>(P2->getTerminator())->getSuccessor(0) ==
         Tail);
}

void testRetDupMultiPhiStructReturn() {
  using namespace llvm;
  LLVMContext Ctx;
  Module M("ret-dup-multi-phi-struct", Ctx);
  M.setTargetTriple(llvm::Triple("evm-unknown-unknown"));
  Type *I1 = Type::getInt1Ty(Ctx);
  Type *I256 = Type::getIntNTy(Ctx, 256);
  auto *RetTy = StructType::get(Ctx, {I256, I256, I256});
  auto *FTy = FunctionType::get(RetTy, {I1, I256, I256, I256}, false);
  Function *F = Function::Create(FTy, GlobalValue::ExternalLinkage,
                                 "multi_phi_struct", M);
  auto ArgIt = F->arg_begin();
  auto *Cond = &*ArgIt++;
  auto *X = &*ArgIt++;
  auto *Y = &*ArgIt++;
  auto *Z = &*ArgIt++;

  BasicBlock *Entry = BasicBlock::Create(Ctx, "entry", F);
  BasicBlock *P1 = BasicBlock::Create(Ctx, "p1", F);
  BasicBlock *P2 = BasicBlock::Create(Ctx, "p2", F);
  BasicBlock *P3 = BasicBlock::Create(Ctx, "p3", F);
  BasicBlock *Common = BasicBlock::Create(Ctx, "common.ret", F);

  IRBuilder<> B(Entry);
  B.CreateCondBr(Cond, P1, P2);

  B.SetInsertPoint(P1);
  Value *A0 = B.CreateAdd(X, ConstantInt::get(I256, 1), "a0");
  Value *A1 = B.CreateAdd(X, ConstantInt::get(I256, 2), "a1");
  Value *A2 = B.CreateAdd(X, ConstantInt::get(I256, 3), "a2");
  B.CreateBr(Common);

  B.SetInsertPoint(P2);
  Value *B0 = B.CreateAdd(Y, ConstantInt::get(I256, 4), "b0");
  Value *B1 = B.CreateAdd(Y, ConstantInt::get(I256, 5), "b1");
  Value *B2 = B.CreateAdd(Y, ConstantInt::get(I256, 6), "b2");
  B.CreateCondBr(Cond, Common, P3);

  B.SetInsertPoint(P3);
  Value *C0 = B.CreateAdd(Z, ConstantInt::get(I256, 7), "c0");
  Value *C1 = B.CreateAdd(Z, ConstantInt::get(I256, 8), "c1");
  Value *C2 = B.CreateAdd(Z, ConstantInt::get(I256, 9), "c2");
  B.CreateBr(Common);

  B.SetInsertPoint(Common);
  PHINode *Phi0 = B.CreatePHI(I256, 3, "phi0");
  PHINode *Phi1 = B.CreatePHI(I256, 3, "phi1");
  PHINode *Phi2 = B.CreatePHI(I256, 3, "phi2");
  Phi0->addIncoming(A0, P1);
  Phi0->addIncoming(B0, P2);
  Phi0->addIncoming(C0, P3);
  Phi1->addIncoming(A1, P1);
  Phi1->addIncoming(B1, P2);
  Phi1->addIncoming(C1, P3);
  Phi2->addIncoming(A2, P1);
  Phi2->addIncoming(B2, P2);
  Phi2->addIncoming(C2, P3);
  Value *IV0 = B.CreateInsertValue(PoisonValue::get(RetTy), Phi0, {0}, "iv0");
  Value *IV1 = B.CreateInsertValue(IV0, Phi1, {1}, "iv1");
  Value *IV2 = B.CreateInsertValue(IV1, Phi2, {2}, "iv2");
  B.CreateRet(IV2);

  assert(verifies(*F));

  FunctionAnalysisManager FAM;
  notdec::llvm2c::RetDupPass Pass;
  (void)Pass.run(*F, FAM);

  assert(verifies(*F));
  assert(!hasPhi(*F));
  assert(countDupBlocks(*F) == 1);
  assert(countReturns(*F) == 3);
  for (BasicBlock &BB : *F) {
    assert(BB.getName() != "common.ret");
  }

  auto *P1Ret = dyn_cast<ReturnInst>(P1->getTerminator());
  auto *P3Ret = dyn_cast<ReturnInst>(P3->getTerminator());
  assert(P1Ret != nullptr && P3Ret != nullptr);
  assertStructInsertValueChain(P1Ret, A0, A1, A2);
  assertStructInsertValueChain(P3Ret, C0, C1, C2);

  auto *P2Br = dyn_cast<BranchInst>(P2->getTerminator());
  assert(P2Br != nullptr && P2Br->isConditional());
  BasicBlock *Dup = nullptr;
  for (BasicBlock &BB : *F) {
    if (BB.getName().ends_with("_dup")) {
      Dup = &BB;
    }
  }
  assert(Dup != nullptr);
  assert(P2Br->getSuccessor(0) == Dup);
  assert(P2Br->getSuccessor(1) == P3);
  auto *DupRet = dyn_cast<ReturnInst>(Dup->getTerminator());
  assert(DupRet != nullptr);
  assertStructInsertValueChain(DupRet, B0, B1, B2);
}

void testRetDupPureChainNoPhi() {
  using namespace llvm;
  LLVMContext Ctx;
  Module M("ret-dup-pure-chain", Ctx);
  M.setTargetTriple(llvm::Triple("evm-unknown-unknown"));
  Type *I1 = Type::getInt1Ty(Ctx);
  Type *I32 = Type::getInt32Ty(Ctx);
  Type *I64 = Type::getInt64Ty(Ctx);
  auto *FTy = FunctionType::get(I32, {I1, I64, I64}, false);
  Function *F = Function::Create(FTy, GlobalValue::ExternalLinkage,
                                 "pure_chain_ret", M);
  auto ArgIt = F->arg_begin();
  auto *Cond = &*ArgIt++;
  auto *X = &*ArgIt++;
  auto *Y = &*ArgIt++;

  BasicBlock *Entry = BasicBlock::Create(Ctx, "entry", F);
  BasicBlock *P1 = BasicBlock::Create(Ctx, "p1", F);
  BasicBlock *P2 = BasicBlock::Create(Ctx, "p2", F);
  BasicBlock *Common = BasicBlock::Create(Ctx, "common.ret", F);

  IRBuilder<> B(Entry);
  B.CreateCondBr(Cond, P1, P2);
  B.SetInsertPoint(P1);
  B.CreateBr(Common);
  B.SetInsertPoint(P2);
  B.CreateBr(Common);
  B.SetInsertPoint(Common);
  Value *Add = B.CreateAdd(X, Y, "add");
  Value *Cmp = B.CreateICmpULT(Add, ConstantInt::get(I64, 100), "cmp");
  Value *Sel = B.CreateSelect(Cmp, X, Y, "sel");
  Value *Tr = B.CreateTrunc(Sel, I32, "tr");
  B.CreateRet(Tr);

  assert(verifies(*F));

  FunctionAnalysisManager FAM;
  notdec::llvm2c::RetDupPass Pass;
  (void)Pass.run(*F, FAM);

  assert(verifies(*F));
  assert(!hasPhi(*F));
  assert(countDupBlocks(*F) == 0);
  assert(countReturns(*F) == 2);
  for (BasicBlock &BB : *F) {
    assert(BB.getName() != "common.ret");
  }
  auto *R1 = dyn_cast<ReturnInst>(P1->getTerminator());
  auto *R2 = dyn_cast<ReturnInst>(P2->getTerminator());
  assert(R1 != nullptr && R2 != nullptr);
  auto *T1 = dyn_cast<TruncInst>(R1->getReturnValue());
  auto *T2 = dyn_cast<TruncInst>(R2->getReturnValue());
  assert(T1 != nullptr && T2 != nullptr && T1 != T2);
  auto *S1 = dyn_cast<SelectInst>(T1->getOperand(0));
  assert(S1 != nullptr);
  auto *C1 = dyn_cast<ICmpInst>(S1->getCondition());
  assert(C1 != nullptr);
  auto *A1 = dyn_cast<BinaryOperator>(C1->getOperand(0));
  assert(A1 != nullptr && A1->getOpcode() == Instruction::Add);
  assert(A1->getOperand(0) == X && A1->getOperand(1) == Y);
}

void testRetDupVoidReturn() {
  using namespace llvm;
  LLVMContext Ctx;
  Module M("ret-dup-void-return", Ctx);
  M.setTargetTriple(llvm::Triple("evm-unknown-unknown"));
  Type *I1 = Type::getInt1Ty(Ctx);
  auto *FTy = FunctionType::get(Type::getVoidTy(Ctx), {I1}, false);
  Function *F = Function::Create(FTy, GlobalValue::ExternalLinkage,
                                 "void_common_ret", M);
  auto *Cond = &*F->arg_begin();

  BasicBlock *Entry = BasicBlock::Create(Ctx, "entry", F);
  BasicBlock *P1 = BasicBlock::Create(Ctx, "p1", F);
  BasicBlock *P2 = BasicBlock::Create(Ctx, "p2", F);
  BasicBlock *P3 = BasicBlock::Create(Ctx, "p3", F);
  BasicBlock *Common = BasicBlock::Create(Ctx, "common.ret", F);

  IRBuilder<> B(Entry);
  B.CreateCondBr(Cond, P1, P2);
  B.SetInsertPoint(P1);
  B.CreateBr(Common);
  B.SetInsertPoint(P2);
  B.CreateCondBr(Cond, Common, P3);
  B.SetInsertPoint(P3);
  B.CreateBr(Common);
  B.SetInsertPoint(Common);
  B.CreateRetVoid();

  assert(verifies(*F));

  FunctionAnalysisManager FAM;
  notdec::llvm2c::RetDupPass Pass;
  (void)Pass.run(*F, FAM);

  assert(verifies(*F));
  assert(!hasPhi(*F));
  assert(countDupBlocks(*F) == 1);
  assert(countReturns(*F) == 3);
  for (BasicBlock &BB : *F) {
    assert(BB.getName() != "common.ret");
  }
  assert(isa<ReturnInst>(P1->getTerminator()));
  assert(isa<ReturnInst>(P3->getTerminator()));
  auto *P2Br = dyn_cast<BranchInst>(P2->getTerminator());
  assert(P2Br != nullptr && P2Br->isConditional());
  BasicBlock *Dup = nullptr;
  for (BasicBlock &BB : *F) {
    if (BB.getName().ends_with("_dup")) {
      Dup = &BB;
    }
  }
  assert(Dup != nullptr);
  assert(P2Br->getSuccessor(0) == Dup);
  assert(P2Br->getSuccessor(1) == P3);
  auto *DupRet = dyn_cast<ReturnInst>(Dup->getTerminator());
  assert(DupRet != nullptr);
  assert(DupRet->getReturnValue() == nullptr);
}

void testRetDupMultiEdgeSameIncoming() {
  using namespace llvm;
  LLVMContext Ctx;
  Module M("ret-dup-multiedge-same", Ctx);
  M.setTargetTriple(llvm::Triple("evm-unknown-unknown"));
  Type *I1 = Type::getInt1Ty(Ctx);
  Type *I32 = Type::getInt32Ty(Ctx);
  auto *FTy = FunctionType::get(I32, {I1, I32, I32}, false);
  Function *F = Function::Create(FTy, GlobalValue::ExternalLinkage,
                                 "multiedge_same", M);
  auto ArgIt = F->arg_begin();
  auto *Cond = &*ArgIt++;
  auto *X = &*ArgIt++;
  auto *Y = &*ArgIt++;

  BasicBlock *Entry = BasicBlock::Create(Ctx, "entry", F);
  BasicBlock *Multi = BasicBlock::Create(Ctx, "multi", F);
  BasicBlock *Other = BasicBlock::Create(Ctx, "other", F);
  BasicBlock *Common = BasicBlock::Create(Ctx, "common.ret", F);

  IRBuilder<> B(Entry);
  B.CreateCondBr(Cond, Multi, Other);
  B.SetInsertPoint(Multi);
  B.CreateCondBr(Cond, Common, Common);
  B.SetInsertPoint(Other);
  B.CreateBr(Common);
  B.SetInsertPoint(Common);
  PHINode *Phi = B.CreatePHI(I32, 3, "p");
  Phi->addIncoming(X, Multi);
  Phi->addIncoming(X, Multi);
  Phi->addIncoming(Y, Other);
  B.CreateRet(Phi);

  assert(verifies(*F));

  FunctionAnalysisManager FAM;
  notdec::llvm2c::RetDupPass Pass;
  (void)Pass.run(*F, FAM);

  assert(verifies(*F));
  assert(!hasPhi(*F));
  assert(countDupBlocks(*F) == 1);
  assert(countReturns(*F) == 2);
  for (BasicBlock &BB : *F) {
    assert(BB.getName() != "common.ret");
  }
  auto *MultiBr = dyn_cast<BranchInst>(Multi->getTerminator());
  assert(MultiBr != nullptr && MultiBr->isConditional());
  assert(MultiBr->getNumSuccessors() == 2);
  BasicBlock *Dup = nullptr;
  for (BasicBlock &BB : *F) {
    if (BB.getName().ends_with("_dup")) {
      Dup = &BB;
    }
  }
  assert(Dup != nullptr);
  assert(MultiBr->getSuccessor(0) == Dup);
  assert(MultiBr->getSuccessor(1) == Dup);
  auto *DupRet = dyn_cast<ReturnInst>(Dup->getTerminator());
  assert(DupRet != nullptr && DupRet->getReturnValue() == X);
  auto *OtherRet = dyn_cast<ReturnInst>(Other->getTerminator());
  assert(OtherRet != nullptr && OtherRet->getReturnValue() == Y);
}

void testRetDupNonEvmPreservesVoidAndPureChain() {
  using namespace llvm;
  LLVMContext Ctx;
  Module M("ret-dup-non-evm", Ctx);
  Type *I1 = Type::getInt1Ty(Ctx);
  Type *I32 = Type::getInt32Ty(Ctx);

  auto CreateDiamond = [&](const char *Name, Type *RetTy, BasicBlock *&P1,
                           BasicBlock *&P2, BasicBlock *&Common) -> Function * {
    Function *F = Function::Create(
        FunctionType::get(RetTy, {I1, I32, I32}, false),
        GlobalValue::ExternalLinkage, Name, M);
    BasicBlock *Entry = BasicBlock::Create(Ctx, "entry", F);
    P1 = BasicBlock::Create(Ctx, "p1", F);
    P2 = BasicBlock::Create(Ctx, "p2", F);
    Common = BasicBlock::Create(Ctx, "common.ret", F);
    IRBuilder<> B(Entry);
    B.CreateCondBr(F->getArg(0), P1, P2);
    B.SetInsertPoint(P1);
    B.CreateBr(Common);
    B.SetInsertPoint(P2);
    B.CreateBr(Common);
    return F;
  };

  BasicBlock *P1 = nullptr;
  BasicBlock *P2 = nullptr;
  BasicBlock *Common = nullptr;

  // Non-EVM: do not duplicate a ret void block.
  Function *VoidF = CreateDiamond("non_evm_void", Type::getVoidTy(Ctx), P1,
                                   P2, Common);
  {
    IRBuilder<> B(Common);
    B.CreateRetVoid();
  }
  assert(verifies(*VoidF));
  assertRetBlockNotDuplicated(*VoidF, Common);
  assert(countReturns(*VoidF) == 1);

  // Non-EVM: do not duplicate a block containing non-PHI instructions.
  Function *ChainF = CreateDiamond("non_evm_chain", I32, P1, P2, Common);
  {
    IRBuilder<> B(Common);
    PHINode *Phi = B.CreatePHI(I32, 2, "p");
    Phi->addIncoming(ChainF->getArg(1), P1);
    Phi->addIncoming(ChainF->getArg(2), P2);
    Value *Add = B.CreateAdd(Phi, ConstantInt::get(I32, 1), "r");
    B.CreateRet(Add);
  }
  assert(verifies(*ChainF));
  assertRetBlockNotDuplicated(*ChainF, Common);
  assert(hasPhi(*ChainF));
  assert(countReturns(*ChainF) == 1);

  // Non-EVM: still duplicate a bare ret i32 0 block.
  Function *ConstF = CreateDiamond("non_evm_const_ret", I32, P1, P2, Common);
  {
    IRBuilder<> B(Common);
    B.CreateRet(ConstantInt::get(I32, 0));
  }
  assert(verifies(*ConstF));
  {
    FunctionAnalysisManager FAM;
    notdec::llvm2c::RetDupPass Pass;
    (void)Pass.run(*ConstF, FAM);
  }
  assert(verifies(*ConstF));
  assert(!hasPhi(*ConstF));
  assert(countDupBlocks(*ConstF) == 0);
  assert(countReturns(*ConstF) == 2);
  for (BasicBlock &BB : *ConstF) {
    assert(BB.getName() != "common.ret");
  }
  auto *R1 = dyn_cast<ReturnInst>(P1->getTerminator());
  auto *R2 = dyn_cast<ReturnInst>(P2->getTerminator());
  assert(R1 != nullptr && R2 != nullptr);
  assert(R1->getReturnValue() == ConstantInt::get(I32, 0));
  assert(R2->getReturnValue() == ConstantInt::get(I32, 0));

  // Non-EVM: still duplicate a single-use phi + ret %phi block.
  Function *PhiF = CreateDiamond("non_evm_phi_ret", I32, P1, P2, Common);
  {
    IRBuilder<> B(Common);
    PHINode *Phi = B.CreatePHI(I32, 2, "p");
    Phi->addIncoming(PhiF->getArg(1), P1);
    Phi->addIncoming(PhiF->getArg(2), P2);
    B.CreateRet(Phi);
  }
  assert(verifies(*PhiF));
  {
    FunctionAnalysisManager FAM;
    notdec::llvm2c::RetDupPass Pass;
    (void)Pass.run(*PhiF, FAM);
  }
  assert(verifies(*PhiF));
  assert(!hasPhi(*PhiF));
  assert(countDupBlocks(*PhiF) == 0);
  assert(countReturns(*PhiF) == 2);
  for (BasicBlock &BB : *PhiF) {
    assert(BB.getName() != "common.ret");
  }
  auto *PR1 = dyn_cast<ReturnInst>(P1->getTerminator());
  auto *PR2 = dyn_cast<ReturnInst>(P2->getTerminator());
  assert(PR1 != nullptr && PR2 != nullptr);
  assert(PR1->getReturnValue() == PhiF->getArg(1));
  assert(PR2->getReturnValue() == PhiF->getArg(2));

  // Non-EVM: still duplicate a bare ret i32 0 block with 17 predecessors
  // (the 16-predecessor cap only applies to EVM).
  Function *WideF = Function::Create(
      FunctionType::get(I32, {I32}, false), GlobalValue::ExternalLinkage,
      "non_evm_wide_ret", M);
  BasicBlock *WEntry = BasicBlock::Create(Ctx, "entry", WideF);
  BasicBlock *WCommon = BasicBlock::Create(Ctx, "common.ret", WideF);
  SmallVector<BasicBlock *, 17> WPreds;
  for (unsigned I = 0; I < 17; ++I) {
    WPreds.push_back(BasicBlock::Create(Ctx, "pred", WideF));
  }
  {
    IRBuilder<> B(WEntry);
    SwitchInst *SI = B.CreateSwitch(WideF->getArg(0), WPreds[16], 16);
    for (unsigned I = 0; I < 16; ++I) {
      SI->addCase(B.getInt32(I), WPreds[I]);
    }
    for (unsigned I = 0; I < 17; ++I) {
      B.SetInsertPoint(WPreds[I]);
      B.CreateBr(WCommon);
    }
    B.SetInsertPoint(WCommon);
    B.CreateRet(ConstantInt::get(I32, 0));
  }
  assert(verifies(*WideF));
  {
    FunctionAnalysisManager FAM;
    notdec::llvm2c::RetDupPass Pass;
    (void)Pass.run(*WideF, FAM);
  }
  assert(verifies(*WideF));
  assert(countDupBlocks(*WideF) == 0);
  assert(countReturns(*WideF) == 17);
  for (BasicBlock *Pred : WPreds) {
    auto *Ret = dyn_cast<ReturnInst>(Pred->getTerminator());
    assert(Ret != nullptr && Ret->getReturnValue() == ConstantInt::get(I32, 0));
  }
}

void testRetDupSkipsImpureReturnBlocks() {
  using namespace llvm;
  LLVMContext Ctx;
  Module M("ret-dup-reject-impure", Ctx);
  M.setTargetTriple(llvm::Triple("evm-unknown-unknown"));
  Type *I1 = Type::getInt1Ty(Ctx);
  Type *I32 = Type::getInt32Ty(Ctx);
  Type *PtrTy = PointerType::getUnqual(Ctx);
  Function *Sink = Function::Create(
      FunctionType::get(I32, {I32}, false), GlobalValue::ExternalLinkage,
      "sink", M);

  auto createFunction = [&](const char *Name, ArrayRef<Type *> ArgTys,
                            Type *RetTy, BasicBlock *&Common) -> Function * {
    Function *F = Function::Create(FunctionType::get(RetTy, ArgTys, false),
                                   GlobalValue::ExternalLinkage, Name, M);
    BasicBlock *Entry = BasicBlock::Create(Ctx, "entry", F);
    BasicBlock *P1 = BasicBlock::Create(Ctx, "p1", F);
    BasicBlock *P2 = BasicBlock::Create(Ctx, "p2", F);
    Common = BasicBlock::Create(Ctx, "common.ret", F);
    IRBuilder<> B(Entry);
    B.CreateCondBr(&*F->arg_begin(), P1, P2);
    B.SetInsertPoint(P1);
    B.CreateBr(Common);
    B.SetInsertPoint(P2);
    B.CreateBr(Common);
    return F;
  };

  BasicBlock *Common = nullptr;
  Function *LoadF = createFunction("neg_load", {I1, PtrTy}, I32, Common);
  {
    IRBuilder<> B(Common);
    Value *V = B.CreateLoad(I32, LoadF->getArg(1), "v");
    B.CreateRet(V);
  }
  assertRetBlockNotDuplicated(*LoadF, Common);

  Common = nullptr;
  Function *CallF = createFunction("neg_call", {I1, I32}, I32, Common);
  {
    IRBuilder<> B(Common);
    Value *V = B.CreateCall(Sink, {CallF->getArg(1)}, "v");
    B.CreateRet(V);
  }
  assertRetBlockNotDuplicated(*CallF, Common);

  Common = nullptr;
  Function *StoreF =
      createFunction("neg_store", {I1, I32, PtrTy}, I32, Common);
  {
    IRBuilder<> B(Common);
    B.CreateStore(StoreF->getArg(1), StoreF->getArg(2));
    B.CreateRet(StoreF->getArg(1));
  }
  assertRetBlockNotDuplicated(*StoreF, Common);

  Common = nullptr;
  Function *AllocaF = createFunction("neg_alloca", {I1}, I32, Common);
  {
    IRBuilder<> B(Common);
    B.CreateAlloca(I32, nullptr, "slot");
    B.CreateRet(ConstantInt::get(I32, 0));
  }
  assertRetBlockNotDuplicated(*AllocaF, Common);
}

void testRetDupSkipsExternallyUsedReturnBlock() {
  using namespace llvm;
  LLVMContext Ctx;
  Module M("ret-dup-reject-external-user", Ctx);
  M.setTargetTriple(llvm::Triple("evm-unknown-unknown"));
  Type *I1 = Type::getInt1Ty(Ctx);
  Type *I32 = Type::getInt32Ty(Ctx);
  auto *FTy = FunctionType::get(I32, {I1, I32, I32}, false);
  Function *F = Function::Create(FTy, GlobalValue::ExternalLinkage,
                                 "neg_external_user", M);
  auto ArgIt = F->arg_begin();
  auto *Cond = &*ArgIt++;
  auto *X = &*ArgIt++;
  auto *Y = &*ArgIt++;

  BasicBlock *Entry = BasicBlock::Create(Ctx, "entry", F);
  BasicBlock *P1 = BasicBlock::Create(Ctx, "p1", F);
  BasicBlock *P2 = BasicBlock::Create(Ctx, "p2", F);
  BasicBlock *Common = BasicBlock::Create(Ctx, "common.ret", F);
  BasicBlock *Other = BasicBlock::Create(Ctx, "other", F);

  IRBuilder<> B(Entry);
  B.CreateCondBr(Cond, P1, P2);
  B.SetInsertPoint(P1);
  B.CreateBr(Common);
  B.SetInsertPoint(P2);
  B.CreateBr(Common);
  B.SetInsertPoint(Common);
  Value *Sum = B.CreateAdd(X, Y, "sum");
  B.CreateRet(Sum);
  // The verifier allows this use from an unreachable block; it still makes
  // the common return block unsafe to clone because Sum escapes the block.
  B.SetInsertPoint(Other);
  Value *V = B.CreateAdd(Sum, ConstantInt::get(I32, 1), "v");
  B.CreateRet(V);

  assert(verifies(*F));
  assertRetBlockNotDuplicated(*F, Common);
  bool OtherPresent = false;
  for (BasicBlock &BB : *F) {
    if (&BB == Other) {
      OtherPresent = true;
    }
  }
  assert(OtherPresent);
}

void testRetDupSkipsPhiUsingBlockLocalValue() {
  using namespace llvm;
  LLVMContext Ctx;
  Module M("ret-dup-reject-block-local-phi", Ctx);
  M.setTargetTriple(llvm::Triple("evm-unknown-unknown"));
  Type *I1 = Type::getInt1Ty(Ctx);
  Type *I32 = Type::getInt32Ty(Ctx);
  auto *FTy = FunctionType::get(I32, {I1, I32, I32}, false);
  Function *F = Function::Create(FTy, GlobalValue::ExternalLinkage,
                                 "neg_phi_block_def", M);
  auto ArgIt = F->arg_begin();
  auto *Cond = &*ArgIt++;
  auto *X = &*ArgIt++;
  auto *Y = &*ArgIt++;

  BasicBlock *Entry = BasicBlock::Create(Ctx, "entry", F);
  BasicBlock *Dead = BasicBlock::Create(Ctx, "dead", F);
  BasicBlock *P1 = BasicBlock::Create(Ctx, "p1", F);
  BasicBlock *P2 = BasicBlock::Create(Ctx, "p2", F);
  BasicBlock *Common = BasicBlock::Create(Ctx, "common.ret", F);

  IRBuilder<> B(Entry);
  B.CreateRet(ConstantInt::get(I32, 0));
  B.SetInsertPoint(Dead);
  B.CreateCondBr(Cond, P1, P2);
  B.SetInsertPoint(P1);
  B.CreateBr(Common);
  B.SetInsertPoint(P2);
  B.CreateBr(Common);
  B.SetInsertPoint(Common);
  PHINode *Phi = B.CreatePHI(I32, 2, "p");
  Value *Add = B.CreateAdd(X, ConstantInt::get(I32, 1), "add");
  Phi->addIncoming(Add, P1);
  Phi->addIncoming(Y, P2);
  B.CreateRet(Phi);

  assert(verifies(*F));
  assertRetBlockNotDuplicated(*F, Common);
  assert(hasPhi(*F));
}

void testRetDupRejectsMultiEdgeDifferingPhiValues() {
  using namespace llvm;
  LLVMContext Ctx;
  Module M("ret-dup-reject-multiedge-diff", Ctx);
  M.setTargetTriple(llvm::Triple("evm-unknown-unknown"));
  Type *I1 = Type::getInt1Ty(Ctx);
  Type *I32 = Type::getInt32Ty(Ctx);
  auto *FTy = FunctionType::get(I32, {I1, I32, I32}, false);
  Function *F = Function::Create(FTy, GlobalValue::ExternalLinkage,
                                 "neg_multiedge_diff", M);
  auto ArgIt = F->arg_begin();
  auto *Cond = &*ArgIt++;
  auto *X = &*ArgIt++;
  auto *Y = &*ArgIt++;

  BasicBlock *Entry = BasicBlock::Create(Ctx, "entry", F);
  BasicBlock *Multi = BasicBlock::Create(Ctx, "multi", F);
  BasicBlock *Other = BasicBlock::Create(Ctx, "other", F);
  BasicBlock *Common = BasicBlock::Create(Ctx, "common.ret", F);

  IRBuilder<> B(Entry);
  B.CreateCondBr(Cond, Multi, Other);
  B.SetInsertPoint(Multi);
  B.CreateCondBr(Cond, Common, Common);
  B.SetInsertPoint(Other);
  B.CreateBr(Common);
  B.SetInsertPoint(Common);
  PHINode *Phi = B.CreatePHI(I32, 3, "p");
  Phi->addIncoming(X, Multi);
  Phi->addIncoming(Y, Multi);
  Phi->addIncoming(X, Other);
  B.CreateRet(Phi);

  // LLVM's verifier rejects differing PHI values for duplicate edges from the
  // same predecessor, so this shape is built directly to exercise RetDup's
  // defensive consistency check rather than through verifier-clean IR.
  assertRetBlockNotDuplicated(*F, Common, false);
  assert(hasPhi(*F));
}

void testRetDupSkipsSelfLoopBlock() {
  using namespace llvm;
  LLVMContext Ctx;
  Module M("ret-dup-reject-self-loop", Ctx);
  Type *I1 = Type::getInt1Ty(Ctx);
  Type *I32 = Type::getInt32Ty(Ctx);
  auto *FTy = FunctionType::get(I32, {I1, I32}, false);
  Function *F = Function::Create(FTy, GlobalValue::ExternalLinkage,
                                 "self_loop_block", M);
  auto ArgIt = F->arg_begin();
  auto *Cond = &*ArgIt++;
  auto *X = &*ArgIt++;

  BasicBlock *Entry = BasicBlock::Create(Ctx, "entry", F);
  BasicBlock *Loop = BasicBlock::Create(Ctx, "loop", F);
  BasicBlock *Exit = BasicBlock::Create(Ctx, "exit", F);

  // A return block cannot have a CFG self-edge (ReturnInst has no
  // successors), so cover the defensive skip on a verifiable self-loop block.
  IRBuilder<> B(Entry);
  B.CreateBr(Loop);
  B.SetInsertPoint(Loop);
  PHINode *Phi = B.CreatePHI(I32, 2, "p");
  Phi->addIncoming(X, Entry);
  Phi->addIncoming(Phi, Loop);
  B.CreateCondBr(Cond, Loop, Exit);
  B.SetInsertPoint(Exit);
  B.CreateRet(Phi);

  assert(verifies(*F));

  FunctionAnalysisManager FAM;
  notdec::llvm2c::RetDupPass Pass;
  (void)Pass.run(*F, FAM);

  assert(verifies(*F));
  assert(hasPhi(*F));
  bool LoopPresent = false;
  for (BasicBlock &BB : *F) {
    if (&BB == Loop) {
      LoopPresent = true;
    }
  }
  assert(LoopPresent);
  assert(countDupBlocks(*F) == 0);
  assert(countReturns(*F) == 1);
}

void testDemoteSSAFixHTFoldsCommonRetPhis() {
  using namespace llvm;
  LLVMContext Ctx;
  Module M("ret-dup-demote-ht", Ctx);
  M.setTargetTriple(llvm::Triple("evm-unknown-unknown"));
  M.setDataLayout("e-p:32:32");
  Type *I1 = Type::getInt1Ty(Ctx);
  Type *I32 = Type::getInt32Ty(Ctx);
  auto *RetTy = StructType::get(Ctx, {I32, I32});
  auto *FTy = FunctionType::get(RetTy, {I1, I32, I32, I32}, false);
  Function *F = Function::Create(FTy, GlobalValue::ExternalLinkage,
                                 "common_ret_phi_ht", M);
  auto ArgIt = F->arg_begin();
  auto *Cond = &*ArgIt++;
  auto *A = &*ArgIt++;
  auto *B = &*ArgIt++;
  auto *C = &*ArgIt++;

  BasicBlock *Entry = BasicBlock::Create(Ctx, "entry", F);
  BasicBlock *Left = BasicBlock::Create(Ctx, "left", F);
  BasicBlock *Right = BasicBlock::Create(Ctx, "right", F);
  BasicBlock *Merge = BasicBlock::Create(Ctx, "merge", F);
  BasicBlock *P1 = BasicBlock::Create(Ctx, "p1", F);
  BasicBlock *P2 = BasicBlock::Create(Ctx, "p2", F);
  BasicBlock *Common = BasicBlock::Create(Ctx, "common.ret", F);

  IRBuilder<> Builder(Entry);
  Builder.CreateCondBr(Cond, Left, Right);
  Builder.SetInsertPoint(Left);
  Builder.CreateBr(Merge);
  Builder.SetInsertPoint(Right);
  Builder.CreateBr(Merge);
  Builder.SetInsertPoint(Merge);
  PHINode *Normal = Builder.CreatePHI(I32, 2, "normalv");
  Normal->addIncoming(A, Left);
  Normal->addIncoming(B, Right);
  Builder.CreateCondBr(Cond, P1, P2);
  Builder.SetInsertPoint(P1);
  Value *V1 = Builder.CreateAdd(Normal, ConstantInt::get(I32, 1), "v1");
  Builder.CreateBr(Common);
  Builder.SetInsertPoint(P2);
  Value *V2 = Builder.CreateAdd(Normal, ConstantInt::get(I32, 2), "v2");
  Builder.CreateBr(Common);
  Builder.SetInsertPoint(Common);
  PHINode *R0 = Builder.CreatePHI(I32, 2, "r0");
  PHINode *R1 = Builder.CreatePHI(I32, 2, "r1");
  R0->addIncoming(V1, P1);
  R0->addIncoming(V2, P2);
  R1->addIncoming(Normal, P1);
  R1->addIncoming(C, P2);
  Value *IV0 =
      Builder.CreateInsertValue(PoisonValue::get(RetTy), R0, {0}, "iv0");
  Value *IV1 = Builder.CreateInsertValue(IV0, R1, {1}, "iv1");
  Builder.CreateRet(IV1);

  assert(verifies(*F));

  notdec::llvm2c::HTypeResult HT;
  HT.HTCtx = std::make_shared<notdec::ast::HTypeContext>();
  auto *I32Ty = HT.HTCtx->getIntegerType(false, 32, false);
  for (PHINode *P : {Normal, R0, R1}) {
    HT.ValueTypesLower.insert({P, I32Ty});
    HT.ValueTypesUpper.insert({P, I32Ty});
  }
  HT.ContraVariantValues.insert(Normal);

  runDemoteSSAFixHT(M, HT);

  assert(verifies(*F));
  assert(!hasPhi(*F));
  assert(countDupBlocks(*F) == 0);
  assert(countReturns(*F) == 2);
  unsigned IntegerAllocaCount = 0;
  AllocaInst *NormalSlot = nullptr;
  for (BasicBlock &BB : *F) {
    assert(BB.getName() != "common.ret");
    for (Instruction &I : BB) {
      if (auto *AI = dyn_cast<AllocaInst>(&I)) {
        if (AI->getAllocatedType()->isIntegerTy()) {
          ++IntegerAllocaCount;
          if (AI->getName() == "normalv") {
            NormalSlot = AI;
          }
        }
      }
    }
  }
  assert(IntegerAllocaCount == 1);
  assert(NormalSlot != nullptr);
  assert(HT.hasValueType(NormalSlot, true));
  assert(HT.hasValueType(NormalSlot, false));
  assert(HT.getValueType(NormalSlot, true)->isPointerType());
  assert(HT.getValueType(NormalSlot, false)->isPointerType());
  assert(HT.getValueType(NormalSlot, true)->getPointeeType() == I32Ty);
  assert(HT.getValueType(NormalSlot, false)->getPointeeType() == I32Ty);
  assert(HT.prefersUpperValueType(NormalSlot));
  assert(HT.ContraVariantValues.count(NormalSlot) != 0);
  assert(!HT.hasValueType(Normal, true));
  assert(!HT.hasValueType(Normal, false));
  assert(!HT.hasValueType(R0, true));
  assert(!HT.hasValueType(R0, false));
  assert(!HT.hasValueType(R1, true));
  assert(!HT.hasValueType(R1, false));
}

void testDemotePhiSelfCopyFilter() {
  llvm::LLVMContext Ctx;
  llvm::Module M("phi-self-copy", Ctx);
  llvm::Type *I1 = llvm::Type::getInt1Ty(Ctx);
  llvm::Type *I32 = llvm::Type::getInt32Ty(Ctx);
  auto *F = llvm::Function::Create(
      llvm::FunctionType::get(I32, {I1, I32}, false),
      llvm::GlobalValue::ExternalLinkage, "self_copy_loop", M);

  auto ArgIt = F->arg_begin();
  llvm::Argument *Cond = &*ArgIt++;
  llvm::Argument *Init = &*ArgIt++;

  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  auto *Loop = llvm::BasicBlock::Create(Ctx, "loop", F);
  auto *Exit = llvm::BasicBlock::Create(Ctx, "exit", F);

  llvm::IRBuilder<> Builder(Entry);
  Builder.CreateBr(Loop);
  Builder.SetInsertPoint(Loop);
  auto *Phi = Builder.CreatePHI(I32, 2, "selfv");
  Phi->addIncoming(Init, Entry);
  Phi->addIncoming(Phi, Loop);
  Builder.CreateCondBr(Cond, Loop, Exit);
  Builder.SetInsertPoint(Exit);
  Builder.CreateRet(Phi);

  llvm::FunctionAnalysisManager FAM;
  notdec::llvm2c::DemotePhiPass Pass;
  (void)Pass.run(*F, FAM);

  assert(verifies(*F));
  assert(!hasPhi(*F));
  assert(countAllocas(*F) == 1);
  unsigned Stores = 0;
  unsigned Loads = 0;
  for (llvm::BasicBlock &BB : *F) {
    for (llvm::Instruction &I : BB) {
      if (auto *SI = llvm::dyn_cast<llvm::StoreInst>(&I)) {
        ++Stores;
        assert(SI->getValueOperand() == Init);
      } else if (llvm::isa<llvm::LoadInst>(&I)) {
        ++Loads;
      }
    }
  }
  assert(Stores == 1);
  assert(Loads == 1);
}

void testDemotePhiCoalescesCopyChain() {
  llvm::LLVMContext Ctx;
  llvm::Module M("phi-copy-chain", Ctx);
  llvm::Type *I1 = llvm::Type::getInt1Ty(Ctx);
  llvm::Type *I32 = llvm::Type::getInt32Ty(Ctx);
  auto *F = llvm::Function::Create(
      llvm::FunctionType::get(I32, {I1, I32, I32}, false),
      llvm::GlobalValue::ExternalLinkage, "copy_chain", M);

  auto ArgIt = F->arg_begin();
  llvm::Argument *Cond = &*ArgIt++;
  llvm::Argument *A = &*ArgIt++;
  llvm::Argument *B = &*ArgIt++;

  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  auto *Left = llvm::BasicBlock::Create(Ctx, "left", F);
  auto *Right = llvm::BasicBlock::Create(Ctx, "right", F);
  auto *Join = llvm::BasicBlock::Create(Ctx, "join", F);

  llvm::IRBuilder<> Builder(Entry);
  Builder.CreateCondBr(Cond, Left, Right);
  Builder.SetInsertPoint(Left);
  auto *P0 = Builder.CreatePHI(I32, 1, "p0");
  P0->addIncoming(A, Entry);
  Builder.CreateBr(Join);
  Builder.SetInsertPoint(Right);
  Builder.CreateBr(Join);
  Builder.SetInsertPoint(Join);
  auto *P1 = Builder.CreatePHI(I32, 2, "p1");
  P1->addIncoming(P0, Left);
  P1->addIncoming(B, Right);
  Builder.CreateRet(P1);

  llvm::FunctionAnalysisManager FAM;
  notdec::llvm2c::DemotePhiPass Pass;
  (void)Pass.run(*F, FAM);

  assert(verifies(*F));
  assert(!hasPhi(*F));
  assert(countAllocas(*F) == 1);
  llvm::AllocaInst *Slot = nullptr;
  unsigned Stores = 0;
  unsigned Loads = 0;
  for (llvm::BasicBlock &BB : *F) {
    for (llvm::Instruction &I : BB) {
      if (auto *AI = llvm::dyn_cast<llvm::AllocaInst>(&I)) {
        Slot = AI;
      } else if (llvm::isa<llvm::StoreInst>(&I)) {
        ++Stores;
      } else if (llvm::isa<llvm::LoadInst>(&I)) {
        ++Loads;
      }
    }
  }
  assert(Slot != nullptr);
  assert(Slot->getName() == "p0.reg2mem");
  assert(Stores == 2);
  assert(Loads == 1);
}

void testDemotePhiPreservesSwap() {
  llvm::LLVMContext Ctx;
  llvm::Module M("phi-swap", Ctx);
  llvm::Type *I1 = llvm::Type::getInt1Ty(Ctx);
  llvm::Type *I32 = llvm::Type::getInt32Ty(Ctx);
  auto *F = llvm::Function::Create(
      llvm::FunctionType::get(I32, {I1, I32, I32}, false),
      llvm::GlobalValue::ExternalLinkage, "swap_loop", M);

  auto ArgIt = F->arg_begin();
  llvm::Argument *Cond = &*ArgIt++;
  llvm::Argument *X = &*ArgIt++;
  llvm::Argument *Y = &*ArgIt++;

  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  auto *Loop = llvm::BasicBlock::Create(Ctx, "loop", F);
  auto *Body = llvm::BasicBlock::Create(Ctx, "body", F);
  auto *Exit = llvm::BasicBlock::Create(Ctx, "exit", F);

  llvm::IRBuilder<> Builder(Entry);
  Builder.CreateBr(Loop);
  Builder.SetInsertPoint(Loop);
  auto *PA = Builder.CreatePHI(I32, 2, "a");
  auto *PB = Builder.CreatePHI(I32, 2, "b");
  PA->addIncoming(X, Entry);
  PA->addIncoming(PB, Body);
  PB->addIncoming(Y, Entry);
  PB->addIncoming(PA, Body);
  Builder.CreateCondBr(Cond, Body, Exit);
  Builder.SetInsertPoint(Body);
  Builder.CreateBr(Loop);
  Builder.SetInsertPoint(Exit);
  auto *Sum = Builder.CreateAdd(PA, PB, "sum");
  Builder.CreateRet(Sum);

  llvm::FunctionAnalysisManager FAM;
  notdec::llvm2c::DemotePhiPass Pass;
  (void)Pass.run(*F, FAM);

  assert(verifies(*F));
  assert(!hasPhi(*F));
  assert(countAllocas(*F) == 2);

  unsigned BodyStores = 0;
  for (llvm::Instruction &I : *Body) {
    if (auto *SI = llvm::dyn_cast<llvm::StoreInst>(&I)) {
      ++BodyStores;
      auto *LI = llvm::dyn_cast<llvm::LoadInst>(SI->getValueOperand());
      assert(LI != nullptr);
      assert(LI->getParent() == Loop);
    }
  }
  assert(BodyStores == 2);
  auto *Add = llvm::dyn_cast<llvm::BinaryOperator>(&Exit->front());
  assert(Add != nullptr);
  for (unsigned i = 0; i < Add->getNumOperands(); ++i) {
    auto *LI = llvm::dyn_cast<llvm::LoadInst>(Add->getOperand(i));
    assert(LI != nullptr);
    assert(LI->getParent() == Loop);
  }
}

enum class CopyChainHTMode { Compatible, DifferentType, DifferentContra };

void runCopyChainHTTest(CopyChainHTMode Mode) {
  llvm::LLVMContext Ctx;
  llvm::Module M("phi-copy-chain-ht", Ctx);
  M.setDataLayout("e-p:32:32");
  llvm::Type *VoidTy = llvm::Type::getVoidTy(Ctx);
  llvm::Type *I1 = llvm::Type::getInt1Ty(Ctx);
  llvm::Type *I32 = llvm::Type::getInt32Ty(Ctx);

  auto *Sink = llvm::Function::Create(
      llvm::FunctionType::get(VoidTy, {I32}, false),
      llvm::GlobalValue::ExternalLinkage, "sink", M);
  auto *F = llvm::Function::Create(
      llvm::FunctionType::get(I32, {I1, I32, I32}, false),
      llvm::GlobalValue::ExternalLinkage, "copy_chain_ht", M);

  auto ArgIt = F->arg_begin();
  llvm::Argument *Cond = &*ArgIt++;
  llvm::Argument *A = &*ArgIt++;
  llvm::Argument *B = &*ArgIt++;

  auto *Entry = llvm::BasicBlock::Create(Ctx, "entry", F);
  auto *Left = llvm::BasicBlock::Create(Ctx, "left", F);
  auto *Right = llvm::BasicBlock::Create(Ctx, "right", F);
  auto *Join = llvm::BasicBlock::Create(Ctx, "join", F);

  llvm::IRBuilder<> Builder(Entry);
  Builder.CreateCondBr(Cond, Left, Right);
  Builder.SetInsertPoint(Left);
  auto *P0 = Builder.CreatePHI(I32, 1, "p0");
  P0->addIncoming(A, Entry);
  Builder.CreateBr(Join);
  Builder.SetInsertPoint(Right);
  Builder.CreateBr(Join);
  Builder.SetInsertPoint(Join);
  auto *P1 = Builder.CreatePHI(I32, 2, "p1");
  P1->addIncoming(P0, Left);
  P1->addIncoming(B, Right);
  Builder.CreateCall(Sink, {P1});
  Builder.CreateRet(P1);

  notdec::llvm2c::HTypeResult HT;
  HT.HTCtx = std::make_shared<notdec::ast::HTypeContext>();
  auto *I32Ty = HT.HTCtx->getIntegerType(false, 32, false);
  auto *I64Ty = HT.HTCtx->getIntegerType(false, 64, false);
  HT.ValueTypesLower.insert({P0, I32Ty});
  HT.ValueTypesUpper.insert({P0, I32Ty});
  auto *P1Ty = Mode == CopyChainHTMode::DifferentType ? I64Ty : I32Ty;
  HT.ValueTypesLower.insert({P1, P1Ty});
  HT.ValueTypesUpper.insert({P1, P1Ty});
  if (Mode == CopyChainHTMode::DifferentContra) {
    HT.ContraVariantValues.insert(P1);
  }

  runDemoteSSAFixHT(M, HT);

  assert(verifies(*F));
  assert(!hasPhi(*F));
  std::vector<llvm::AllocaInst *> IntegerSlots;
  for (llvm::BasicBlock &BB : *F) {
    for (llvm::Instruction &I : BB) {
      if (auto *AI = llvm::dyn_cast<llvm::AllocaInst>(&I)) {
        if (AI->getAllocatedType()->isIntegerTy()) {
          IntegerSlots.push_back(AI);
        }
      }
    }
  }
  if (Mode == CopyChainHTMode::Compatible) {
    assert(IntegerSlots.size() == 1);
    llvm::AllocaInst *Slot = IntegerSlots[0];
    assert(Slot->getName() == "p0");
    assert(HT.hasValueType(Slot, true));
    assert(HT.hasValueType(Slot, false));
    assert(HT.getValueType(Slot, true) != nullptr);
    assert(HT.getValueType(Slot, false) != nullptr);
    assert(HT.getValueType(Slot, true)->isPointerType());
    assert(HT.getValueType(Slot, false)->isPointerType());
    assert(HT.getValueType(Slot, true)->getPointeeType() == I32Ty);
    assert(HT.getValueType(Slot, false)->getPointeeType() == I32Ty);
    assert(HT.ContraVariantValues.count(Slot) == 0);
  } else {
    assert(IntegerSlots.size() == 2);
    unsigned ContraSlots = 0;
    bool HasI64Slot = false;
    for (llvm::AllocaInst *Slot : IntegerSlots) {
      assert(HT.hasValueType(Slot, true));
      assert(HT.hasValueType(Slot, false));
      auto *Ty = HT.getValueType(Slot, false);
      assert(Ty != nullptr && Ty->isPointerType());
      if (Ty->getPointeeType() == I64Ty) {
        HasI64Slot = true;
      }
      if (HT.ContraVariantValues.count(Slot) != 0) {
        ++ContraSlots;
      }
    }
    if (Mode == CopyChainHTMode::DifferentType) {
      assert(HasI64Slot);
    } else {
      assert(ContraSlots == 1);
    }
  }
  assert(!HT.hasValueType(P0, true));
  assert(!HT.hasValueType(P0, false));
  assert(!HT.hasValueType(P1, true));
  assert(!HT.hasValueType(P1, false));
  (void)B;
}

void testDemoteSSAFixHTRespectsHTypeCompatibility() {
  runCopyChainHTTest(CopyChainHTMode::Compatible);
  runCopyChainHTTest(CopyChainHTMode::DifferentType);
  runCopyChainHTTest(CopyChainHTMode::DifferentContra);
}

} // namespace

int main() {
  testDemoteSSAFixHTKeepsUnnamedPhiTypes();
  testDemoteSSAFixHTDropsPhiRefsFromWrittenTypes();
  testDemoteSSAFixHTMovesNamedPhiTypesToDemotedAlloca();
  testHTypeResultErasesTypesForDemotedValues();
  testColdTailDupUnreachableExit();
  testColdTailDupBranchToExitBlock();
  testColdTailDupSkipsNoPhiSharedColdBlock();
  testColdTailDupMergesIdenticalNoPhiColdBlocks();
  testEvmColdTailDupExcludesZeroCodegenMarkers();
  testEvmColdTailDupRevertTailWith12Preds();
  testEvmColdTailDupSkipsNonRevertRetTailWith12Preds();
  testEvmColdTailDupSkipsOneHopDominanceMarkerBlock();
  testEvmColdTailDupSkipsOversizedRevertTail();
  testRetDupMultiPhiStructReturn();
  testRetDupPureChainNoPhi();
  testRetDupVoidReturn();
  testRetDupMultiEdgeSameIncoming();
  testRetDupSkipsImpureReturnBlocks();
  testRetDupSkipsExternallyUsedReturnBlock();
  testRetDupSkipsPhiUsingBlockLocalValue();
  testRetDupRejectsMultiEdgeDifferingPhiValues();
  testRetDupSkipsSelfLoopBlock();
  testRetDupNonEvmPreservesVoidAndPureChain();
  testDemoteSSAFixHTFoldsCommonRetPhis();
  testDemotePhiSelfCopyFilter();
  testDemotePhiCoalescesCopyChain();
  testDemotePhiPreservesSwap();
  testDemoteSSAFixHTRespectsHTypeCompatibility();
  return 0;
}
