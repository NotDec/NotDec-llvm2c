#include "notdec-llvm2c/StructuralAnalysis.h"

#include <cassert>
#include <memory>
#include <string>
#include <vector>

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

void testRetDupMultiPhiStructReturn() {
  using namespace llvm;
  LLVMContext Ctx;
  Module M("ret-dup-multi-phi-struct", Ctx);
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

void testRetDupSkipsImpureReturnBlocks() {
  using namespace llvm;
  LLVMContext Ctx;
  Module M("ret-dup-reject-impure", Ctx);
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
  testRetDupMultiPhiStructReturn();
  testRetDupPureChainNoPhi();
  testRetDupVoidReturn();
  testRetDupMultiEdgeSameIncoming();
  testRetDupSkipsImpureReturnBlocks();
  testRetDupSkipsExternallyUsedReturnBlock();
  testRetDupSkipsPhiUsingBlockLocalValue();
  testRetDupRejectsMultiEdgeDifferingPhiValues();
  testRetDupSkipsSelfLoopBlock();
  testDemoteSSAFixHTFoldsCommonRetPhis();
  testDemotePhiSelfCopyFilter();
  testDemotePhiCoalescesCopyChain();
  testDemotePhiPreservesSwap();
  testDemoteSSAFixHTRespectsHTypeCompatibility();
  return 0;
}
