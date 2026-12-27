// ExternalDeclPrototypePlan per-parameter override regression tests.
//
// Exercises planExternalDeclPrototype's ParamTypeOverrides path:
//   - valid slots are lowered and applied;
//   - an unlowerable HType only skips its own slot;
//   - aggregate/vector/double call-site arguments skip the slot;
//   - the pointee-const safety gate rejects non-const pointer targets when a
//     call site's recovered C type is a pointer to const (and conservatively
//     skips unknown pointer operands);
//   - function address escape rejects the whole plan;
//   - empty slots fall back to the default TypeBuilder::getParamType.

#include "notdec-backends/Core/CodegenDiagnostics.h"
#include "notdec-backends/Core/HType.h"
#include "notdec-backends/Core/HTypeResult.h"
#include "notdec-llvm2c/StructuralAnalysis.h"
#include "notdec-llvm2c/TypeManager.h"
#include "notdec-llvm2c/Utils.h"

#include <cstdlib>
#include <memory>
#include <string>
#include <vector>

#include <clang/AST/ASTContext.h>
#include <clang/AST/Decl.h>
#include <clang/AST/Type.h>
#include <llvm/ADT/SmallVector.h>
#include <llvm/ADT/StringSet.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/LLVMContext.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/Type.h>
#include <llvm/Support/raw_ostream.h>
#include <llvm/TargetParser/Triple.h>

namespace {

using notdec::ExtValuePtr;
using notdec::ReturnValue;
using notdec::ast::HType;
using notdec::ast::HTypeContext;
using notdec::llvm2c::ClangTypeResult;
using notdec::llvm2c::ExternalDeclPrototypeOverride;
using notdec::llvm2c::ExternalDeclPrototypePlan;
using notdec::llvm2c::HTypeResult;

int Failures = 0;
int Passed = 0;

void check(const char *What, bool Cond) {
  if (!Cond) {
    llvm::errs() << "FAIL: " << What << "\n";
    ++Failures;
  } else {
    ++Passed;
  }
}

struct TestEnv {
  std::error_code EC;
  llvm::raw_fd_ostream OS{"/dev/null", EC};
  std::shared_ptr<clang::ASTUnit> AST{
      notdec::llvm2c::buildAST("external-decl-prototype-test.c",
                               "x86_64-unknown-linux-gnu")
          .release()};
  std::shared_ptr<notdec::llvm2c::ASTManager> AM{
      std::make_shared<notdec::llvm2c::ASTManager>(OS, AST)};
  std::shared_ptr<HTypeResult> Result{std::make_shared<HTypeResult>()};
  std::shared_ptr<HTypeContext> HTCtx{
      std::make_shared<HTypeContext>()};
  llvm::LLVMContext LLVMCtx;
  std::unique_ptr<llvm::Module> M;
  std::shared_ptr<ClangTypeResult> CT;
  llvm::StringSet<> Names;
  notdec::llvm2c::IdentifierNamer VN;
  std::unique_ptr<notdec::llvm2c::TypeBuilder> TB;

  TestEnv() {
    Result->HTCtx = HTCtx;
    M = std::make_unique<llvm::Module>("external-decl-prototype-test",
                                       LLVMCtx);
    M->setTargetTriple(llvm::Triple("x86_64-unknown-linux-gnu"));
    M->setDataLayout("e-p:64:64");
    CT = std::make_shared<ClangTypeResult>(Result, AM);
    CT->defineDecls();
    TB = std::make_unique<notdec::llvm2c::TypeBuilder>(
        clangCtx(), VN, Names, AM, CT, M->getDataLayout());
  }

  clang::ASTContext &clangCtx() { return AM->getASTContext(); }
  HType *VoidPtr() { return HTCtx->getPointerType(false, 64, nullptr); }
  HType *ConstVoidPtr() {
    return HTCtx->getPointerType(false, 64, nullptr,
                                 /*PointeeConst=*/true);
  }
  HType *U64() { return HTCtx->getIntegerType(false, 64, true); }
  HType *CharPtr() {
    return HTCtx->getPointerType(false, 64, HTCtx->getChar(), false);
  }
  HType *ConstCharPtr() {
    HType *ConstChar =
        HTCtx->getIntegerType(/*IsConst=*/true, 8, /*IsUnsigned=*/false);
    return HTCtx->getPointerType(false, 64, ConstChar, false);
  }
  HType *CharPtrPtr() {
    return HTCtx->getPointerType(false, 64, CharPtr(), false);
  }
  HType *ConstCharPtrPtr() {
    return HTCtx->getPointerType(false, 64, ConstCharPtr(), false);
  }
  HType *CharPtrConstPtr() {
    HType *ConstCharPtr = HTCtx->getPointerType(
        /*IsConst=*/true, 64, HTCtx->getChar(), false);
    return HTCtx->getPointerType(false, 64, ConstCharPtr, false);
  }
  HType *ConstCharArray8() {
    HType *ConstChar =
        HTCtx->getIntegerType(/*IsConst=*/true, 8, /*IsUnsigned=*/false);
    return HTCtx->getArrayType(false, ConstChar, 8);
  }
  HType *DoubleHType() { return HTCtx->getFloatType(false, 64); }
  HType *FloatHType() { return HTCtx->getFloatType(false, 32); }
};

bool isVoidPtr(TestEnv &E, clang::QualType QT) {
  return !QT.isNull() && QT->isPointerType() &&
         QT->getPointeeType().getUnqualifiedType() == E.clangCtx().VoidTy &&
         !QT->getPointeeType().isConstQualified();
}

bool isConstVoidPtr(TestEnv &E, clang::QualType QT) {
  return !QT.isNull() && QT->isPointerType() &&
         QT->getPointeeType().getUnqualifiedType() == E.clangCtx().VoidTy &&
         QT->getPointeeType().isConstQualified();
}

bool hasNoteContaining(const notdec::llvm2c::CodegenDiagnostics &Diag,
                       llvm::StringRef Needle) {
  for (const auto &Entry : Diag.entries()) {
    if (Entry.Message.find(Needle.str()) != std::string::npos) {
      return true;
    }
  }
  return false;
}

ExternalDeclPrototypePlan planFor(TestEnv &E, llvm::Function &F,
                                  notdec::llvm2c::CodegenDiagnostics *Diag) {
  return notdec::llvm2c::planExternalDeclPrototype(F, *E.CT, E.clangCtx(),
                                                   Diag);
}

struct OneArgProto {
  llvm::Function *Tgt = nullptr;
  llvm::Function *Caller = nullptr;
  llvm::CallInst *Call = nullptr;
};

OneArgProto makeOneArgProto(TestEnv &E, const char *Name, llvm::Type *ArgTy,
                            llvm::Type *RetTy = nullptr) {
  if (RetTy == nullptr) {
    RetTy = llvm::Type::getInt64Ty(E.LLVMCtx);
  }
  auto *Tgt = llvm::Function::Create(
      llvm::FunctionType::get(RetTy, {ArgTy}, false),
      llvm::Function::ExternalLinkage, Name, E.M.get());
  auto *Caller = llvm::Function::Create(
      llvm::FunctionType::get(RetTy, {ArgTy}, false),
      llvm::Function::ExternalLinkage,
      (std::string(Name) + "_caller").c_str(), E.M.get());
  auto *Entry = llvm::BasicBlock::Create(E.LLVMCtx, "entry", Caller);
  llvm::IRBuilder<> B(Entry);
  auto *Call = B.CreateCall(Tgt, {Caller->getArg(0)});
  if (RetTy->isVoidTy()) {
    B.CreateRetVoid();
  } else {
    B.CreateRet(Call);
  }
  return {Tgt, Caller, Call};
}

void testValidAndDefaultFallback() {
  TestEnv E;
  auto *I64 = llvm::Type::getInt64Ty(E.LLVMCtx);
  auto *Tgt = llvm::Function::Create(
      llvm::FunctionType::get(I64, {I64, I64}, false),
      llvm::Function::ExternalLinkage, "proto_tgt", E.M.get());
  auto *Caller = llvm::Function::Create(
      llvm::FunctionType::get(I64, {I64, I64}, false),
      llvm::Function::ExternalLinkage, "proto_caller", E.M.get());
  auto *Entry = llvm::BasicBlock::Create(E.LLVMCtx, "entry", Caller);
  llvm::IRBuilder<> B(Entry);
  auto *Call = B.CreateCall(Tgt, {Caller->getArg(0), Caller->getArg(1)});
  B.CreateRet(Call);

  auto &Override = E.Result->ExternalDeclPrototypes[Tgt];
  Override.ParamTypeOverrides = {E.VoidPtr(), E.ConstVoidPtr()};

  auto Plan = planFor(E, *Tgt, nullptr);
  check("valid overrides cover both fixed slots",
        Plan.ParamTypeOverrides.size() == 2);
  check("slot0 lowered to void*",
        Plan.ParamTypeOverrides.size() >= 1 &&
            isVoidPtr(E, Plan.ParamTypeOverrides[0]));
  check("slot1 lowered to const void*",
        Plan.ParamTypeOverrides.size() >= 2 &&
            isConstVoidPtr(E, Plan.ParamTypeOverrides[1]));
  check("getParamType uses slot0 override",
        isVoidPtr(E, E.TB->getParamType(*Tgt->getArg(0))));
  check("getParamType uses slot1 override",
        isConstVoidPtr(E, E.TB->getParamType(*Tgt->getArg(1))));
  check("no whole-function fixed-param upgrade for non-vararg",
        !Plan.ApplyFixedParams);
}

void testInvalidSlotAndFallback() {
  TestEnv E;
  auto *I64 = llvm::Type::getInt64Ty(E.LLVMCtx);
  auto *Tgt = llvm::Function::Create(
      llvm::FunctionType::get(I64, {I64, I64}, false),
      llvm::Function::ExternalLinkage, "proto_bad_tgt", E.M.get());
  auto *Caller = llvm::Function::Create(
      llvm::FunctionType::get(I64, {I64, I64}, false),
      llvm::Function::ExternalLinkage, "proto_bad_caller", E.M.get());
  auto *Entry = llvm::BasicBlock::Create(E.LLVMCtx, "entry", Caller);
  llvm::IRBuilder<> B(Entry);
  auto *Call = B.CreateCall(Tgt, {Caller->getArg(0), Caller->getArg(1)});
  B.CreateRet(Call);

  auto *BadDecl = notdec::ast::RecordDecl::Create(*E.HTCtx, "NoClangLower");
  HType *BadTy = E.HTCtx->getRecordType(false, BadDecl);
  auto &Override = E.Result->ExternalDeclPrototypes[Tgt];
  Override.ParamTypeOverrides = {BadTy, E.VoidPtr()};

  // Give slot0's default getParamType a concrete recovered type (u64).
  ExtValuePtr Arg0Key = notdec::getExtValuePtr(
      Call->getArgOperand(0), Call, 0);
  E.Result->ValueTypesLower[Arg0Key] = E.U64();
  E.Result->ValueTypesUpper[Arg0Key] = E.U64();
  Override.ParamTypeOverrides.clear();
  clang::QualType DefaultArg0Qt = E.TB->getParamType(*Tgt->getArg(0));
  Override.ParamTypeOverrides = {BadTy, E.VoidPtr()};

  notdec::llvm2c::CodegenDiagnostics Diag;
  auto Plan = planFor(E, *Tgt, &Diag);
  check("unlowerable slot keeps per-slot vector aligned",
        Plan.ParamTypeOverrides.size() == 2);
  check("unlowerable slot stays null",
        Plan.ParamTypeOverrides.size() >= 1 &&
            Plan.ParamTypeOverrides[0].isNull());
  check("valid sibling slot still applied",
        Plan.ParamTypeOverrides.size() >= 2 &&
            isVoidPtr(E, Plan.ParamTypeOverrides[1]));
  check("invalid slot records a diagnostic note",
        hasNoteContaining(
            Diag, "skip external prototype fixed parameter override"));
  check("null slot falls back to default getParamType",
        E.TB->getParamType(*Tgt->getArg(0)) == DefaultArg0Qt &&
            !E.TB->getParamType(*Tgt->getArg(0)).isNull());
  check("overridden sibling uses override in getParamType",
        isVoidPtr(E, E.TB->getParamType(*Tgt->getArg(1))));
}

void testUnsafeCallSiteTypes() {
  {
    TestEnv E;
    auto *I64 = llvm::Type::getInt64Ty(E.LLVMCtx);
    auto *StructTy = llvm::StructType::get(E.LLVMCtx, {I64, I64});
    auto *Tgt = llvm::Function::Create(
        llvm::FunctionType::get(I64, {StructTy}, false),
        llvm::Function::ExternalLinkage, "proto_agg_tgt", E.M.get());
    auto *Caller = llvm::Function::Create(
        llvm::FunctionType::get(I64, {StructTy}, false),
        llvm::Function::ExternalLinkage, "proto_agg_caller", E.M.get());
    auto *Entry = llvm::BasicBlock::Create(E.LLVMCtx, "entry", Caller);
    llvm::IRBuilder<> B(Entry);
    auto *Call = B.CreateCall(Tgt, {Caller->getArg(0)});
    B.CreateRet(Call);
    E.Result->ExternalDeclPrototypes[Tgt].ParamTypeOverrides = {E.VoidPtr()};
    notdec::llvm2c::CodegenDiagnostics Diag;
    auto Plan = planFor(E, *Tgt, &Diag);
    check("aggregate call-site argument skips pointer override",
          Plan.ParamTypeOverrides.empty());
    check("aggregate skip records note",
          hasNoteContaining(
              Diag, "skip external prototype fixed parameter override"));
  }
  {
    TestEnv E;
    auto *I64 = llvm::Type::getInt64Ty(E.LLVMCtx);
    auto *VecTy = llvm::FixedVectorType::get(I64, 2);
    auto *Tgt = llvm::Function::Create(
        llvm::FunctionType::get(I64, {VecTy}, false),
        llvm::Function::ExternalLinkage, "proto_vec_tgt", E.M.get());
    auto *Caller = llvm::Function::Create(
        llvm::FunctionType::get(I64, {VecTy}, false),
        llvm::Function::ExternalLinkage, "proto_vec_caller", E.M.get());
    auto *Entry = llvm::BasicBlock::Create(E.LLVMCtx, "entry", Caller);
    llvm::IRBuilder<> B(Entry);
    auto *Call = B.CreateCall(Tgt, {Caller->getArg(0)});
    B.CreateRet(Call);
    E.Result->ExternalDeclPrototypes[Tgt].ParamTypeOverrides = {E.VoidPtr()};
    auto Plan = planFor(E, *Tgt, nullptr);
    check("vector call-site argument skips pointer override",
          Plan.ParamTypeOverrides.empty());
  }
  {
    TestEnv E;
    auto *I64 = llvm::Type::getInt64Ty(E.LLVMCtx);
    auto *Double = llvm::Type::getDoubleTy(E.LLVMCtx);
    auto *Tgt = llvm::Function::Create(
        llvm::FunctionType::get(I64, {Double}, false),
        llvm::Function::ExternalLinkage, "proto_dbl_tgt", E.M.get());
    auto *Caller = llvm::Function::Create(
        llvm::FunctionType::get(I64, {Double}, false),
        llvm::Function::ExternalLinkage, "proto_dbl_caller", E.M.get());
    auto *Entry = llvm::BasicBlock::Create(E.LLVMCtx, "entry", Caller);
    llvm::IRBuilder<> B(Entry);
    auto *Call = B.CreateCall(Tgt, {Caller->getArg(0)});
    B.CreateRet(Call);
    E.Result->ExternalDeclPrototypes[Tgt].ParamTypeOverrides = {E.VoidPtr()};
    auto Plan = planFor(E, *Tgt, nullptr);
    check("double call-site argument skips pointer override",
          Plan.ParamTypeOverrides.empty());
  }
}

void testConstGate() {
  TestEnv E;
  auto *I64 = llvm::Type::getInt64Ty(E.LLVMCtx);
  auto *PtrTy = llvm::PointerType::getUnqual(E.LLVMCtx);
  auto *Tgt = llvm::Function::Create(
      llvm::FunctionType::get(I64, {PtrTy}, false),
      llvm::Function::ExternalLinkage, "proto_const_tgt", E.M.get());
  auto *Caller = llvm::Function::Create(
      llvm::FunctionType::get(I64, {PtrTy}, false),
      llvm::Function::ExternalLinkage, "proto_const_caller", E.M.get());
  auto *Entry = llvm::BasicBlock::Create(E.LLVMCtx, "entry", Caller);
  llvm::IRBuilder<> B(Entry);
  auto *Call = B.CreateCall(Tgt, {Caller->getArg(0)});
  B.CreateRet(Call);
  ExtValuePtr ArgKey =
      notdec::getExtValuePtr(Call->getArgOperand(0), Call, 0);
  auto ClearRecoveredType = [&] {
    E.Result->ValueTypesLower.erase(ArgKey);
    E.Result->ValueTypesUpper.erase(ArgKey);
  };
  auto SetRecoveredType = [&](HType *Ty) {
    E.Result->ValueTypesLower[ArgKey] = Ty;
    E.Result->ValueTypesUpper[ArgKey] = Ty;
  };

  E.Result->ExternalDeclPrototypes[Tgt].ParamTypeOverrides = {E.VoidPtr()};
  SetRecoveredType(E.ConstCharPtr());
  check("non-const pointer target rejects const recovered argument",
        planFor(E, *Tgt, nullptr).ParamTypeOverrides.empty());

  SetRecoveredType(E.CharPtr());
  {
    auto Plan = planFor(E, *Tgt, nullptr);
    check("non-const pointer target accepts non-const recovered argument",
          Plan.ParamTypeOverrides.size() == 1 &&
              isVoidPtr(E, Plan.ParamTypeOverrides[0]));
  }

  ClearRecoveredType();
  check("unknown recovered pointer argument is conservatively skipped",
        planFor(E, *Tgt, nullptr).ParamTypeOverrides.empty());

  E.Result->ExternalDeclPrototypes[Tgt].ParamTypeOverrides = {
      E.ConstVoidPtr()};
  SetRecoveredType(E.ConstCharPtr());
  {
    auto Plan = planFor(E, *Tgt, nullptr);
    check("const void* target accepts const recovered argument",
          Plan.ParamTypeOverrides.size() == 1 &&
              isConstVoidPtr(E, Plan.ParamTypeOverrides[0]));
  }

  // Unknown recovered type for an integer IR argument is not an unknown
  // pointer, so a void* target may still apply.
  TestEnv E2;
  auto *I642 = llvm::Type::getInt64Ty(E2.LLVMCtx);
  auto *Tgt2 = llvm::Function::Create(
      llvm::FunctionType::get(I642, {I642}, false),
      llvm::Function::ExternalLinkage, "proto_const_int_tgt", E2.M.get());
  auto *Caller2 = llvm::Function::Create(
      llvm::FunctionType::get(I642, {I642}, false),
      llvm::Function::ExternalLinkage, "proto_const_int_caller",
      E2.M.get());
  auto *Entry2 = llvm::BasicBlock::Create(E2.LLVMCtx, "entry", Caller2);
  llvm::IRBuilder<> B2(Entry2);
  auto *Call2 = B2.CreateCall(Tgt2, {Caller2->getArg(0)});
  B2.CreateRet(Call2);
  E2.Result->ExternalDeclPrototypes[Tgt2].ParamTypeOverrides = {
      E2.VoidPtr()};
  {
    auto Plan = planFor(E2, *Tgt2, nullptr);
    check("unknown recovered integer argument allows void* override",
          Plan.ParamTypeOverrides.size() == 1 &&
              isVoidPtr(E2, Plan.ParamTypeOverrides[0]));
  }
}

void testAddressEscapeSkipsWholePlan() {
  TestEnv E;
  auto *I64 = llvm::Type::getInt64Ty(E.LLVMCtx);
  auto *Void = llvm::Type::getVoidTy(E.LLVMCtx);
  auto *PtrTy = llvm::PointerType::getUnqual(E.LLVMCtx);
  auto *Tgt = llvm::Function::Create(
      llvm::FunctionType::get(Void, {I64}, false),
      llvm::Function::ExternalLinkage, "proto_esc_tgt", E.M.get());
  auto *Caller = llvm::Function::Create(
      llvm::FunctionType::get(Void, {I64}, false),
      llvm::Function::ExternalLinkage, "proto_esc_caller", E.M.get());
  auto *Entry = llvm::BasicBlock::Create(E.LLVMCtx, "entry", Caller);
  llvm::IRBuilder<> B(Entry);
  B.CreateCall(Tgt, {Caller->getArg(0)});
  B.CreateRetVoid();
  auto *Taker = llvm::Function::Create(
      llvm::FunctionType::get(Void, {PtrTy}, false),
      llvm::Function::ExternalLinkage, "proto_esc_taker", E.M.get());
  auto *Escaper = llvm::Function::Create(
      llvm::FunctionType::get(Void, {}, false),
      llvm::Function::ExternalLinkage, "proto_esc_escaper", E.M.get());
  auto *EscEntry = llvm::BasicBlock::Create(E.LLVMCtx, "entry", Escaper);
  llvm::IRBuilder<> EB(EscEntry);
  EB.CreateCall(Taker, {Tgt});
  EB.CreateRetVoid();

  auto &Override = E.Result->ExternalDeclPrototypes[Tgt];
  Override.ParamTypeOverrides = {E.VoidPtr()};
  Override.ReturnType = E.VoidPtr();
  notdec::llvm2c::CodegenDiagnostics Diag;
  auto Plan = planFor(E, *Tgt, &Diag);
  check("address escape skips return upgrade", !Plan.ApplyReturnType);
  check("address escape returns empty fixed-param plan",
        !Plan.ApplyFixedParams && Plan.FixedParamTypes.empty());
  check("address escape returns empty per-param overrides",
        Plan.ParamTypeOverrides.empty());
  check("address escape records diagnostic note",
        hasNoteContaining(Diag, "function address escapes"));
}

void testQualifierGateMultiLevelAndArrays() {
  TestEnv E;
  auto *PtrTy = llvm::PointerType::getUnqual(E.LLVMCtx);
  OneArgProto P = makeOneArgProto(E, "proto_const2_tgt", PtrTy);
  ExtValuePtr ArgKey =
      notdec::getExtValuePtr(P.Call->getArgOperand(0), P.Call, 0);
  auto SetRecoveredType = [&](HType *Ty) {
    E.Result->ValueTypesLower[ArgKey] = Ty;
    E.Result->ValueTypesUpper[ArgKey] = Ty;
  };
  auto &Override = E.Result->ExternalDeclPrototypes[P.Tgt];

  Override.ParamTypeOverrides = {E.CharPtrPtr()};
  SetRecoveredType(E.ConstCharPtrPtr());
  check("const char ** -> char ** rejected",
        planFor(E, *P.Tgt, nullptr).ParamTypeOverrides.empty());

  Override.ParamTypeOverrides = {E.CharPtrConstPtr()};
  SetRecoveredType(E.ConstCharPtrPtr());
  check("const char ** -> char *const * rejected",
        planFor(E, *P.Tgt, nullptr).ParamTypeOverrides.empty());

  Override.ParamTypeOverrides = {E.ConstVoidPtr()};
  SetRecoveredType(E.ConstCharPtr());
  {
    auto Plan = planFor(E, *P.Tgt, nullptr);
    check("const char * -> const void * allowed",
          Plan.ParamTypeOverrides.size() == 1 &&
              isConstVoidPtr(E, Plan.ParamTypeOverrides[0]));
  }
  SetRecoveredType(E.CharPtr());
  {
    auto Plan = planFor(E, *P.Tgt, nullptr);
    check("char * -> const void * allowed",
          Plan.ParamTypeOverrides.size() == 1 &&
              isConstVoidPtr(E, Plan.ParamTypeOverrides[0]));
  }

  Override.ParamTypeOverrides = {E.VoidPtr()};
  SetRecoveredType(E.ConstCharArray8());
  check("const char[8] -> void * rejected via array decay",
        planFor(E, *P.Tgt, nullptr).ParamTypeOverrides.empty());
  SetRecoveredType(E.CharPtr());
  {
    auto Plan = planFor(E, *P.Tgt, nullptr);
    check("char * -> void * allowed",
          Plan.ParamTypeOverrides.size() == 1 &&
              isVoidPtr(E, Plan.ParamTypeOverrides[0]));
  }
}

void testScalarCategoryAndWidthGate() {
  {
    TestEnv E;
    auto *DoubleTy = llvm::Type::getDoubleTy(E.LLVMCtx);
    OneArgProto P = makeOneArgProto(E, "proto_float_to_int_tgt", DoubleTy);
    E.Result->ExternalDeclPrototypes[P.Tgt].ParamTypeOverrides = {E.U64()};
    check("double -> integer override rejected",
          planFor(E, *P.Tgt, nullptr).ParamTypeOverrides.empty());
  }
  {
    TestEnv E;
    auto *I64Ty = llvm::Type::getInt64Ty(E.LLVMCtx);
    OneArgProto P = makeOneArgProto(E, "proto_int_to_double_tgt", I64Ty);
    E.Result->ExternalDeclPrototypes[P.Tgt].ParamTypeOverrides = {
        E.DoubleHType()};
    check("integer -> double override rejected",
          planFor(E, *P.Tgt, nullptr).ParamTypeOverrides.empty());
  }
  {
    TestEnv E;
    auto *DoubleTy = llvm::Type::getDoubleTy(E.LLVMCtx);
    OneArgProto P = makeOneArgProto(E, "proto_float_width_tgt", DoubleTy);
    E.Result->ExternalDeclPrototypes[P.Tgt].ParamTypeOverrides = {
        E.FloatHType()};
    check("double -> float width mismatch rejected",
          planFor(E, *P.Tgt, nullptr).ParamTypeOverrides.empty());
  }
  {
    TestEnv E;
    auto *PtrTy = llvm::PointerType::getUnqual(E.LLVMCtx);
    OneArgProto P = makeOneArgProto(E, "proto_ptr_to_int_tgt", PtrTy);
    E.Result->ExternalDeclPrototypes[P.Tgt].ParamTypeOverrides = {E.U64()};
    check("ptr -> integer override rejected",
          planFor(E, *P.Tgt, nullptr).ParamTypeOverrides.empty());
  }
  {
    TestEnv E;
    auto *I32Ty = llvm::Type::getInt32Ty(E.LLVMCtx);
    OneArgProto P = makeOneArgProto(E, "proto_i32_to_ptr_tgt", I32Ty);
    E.Result->ExternalDeclPrototypes[P.Tgt].ParamTypeOverrides = {
        E.VoidPtr()};
    notdec::llvm2c::CodegenDiagnostics Diag;
    auto Plan = planFor(E, *P.Tgt, &Diag);
    check("i32 -> void * width mismatch rejected",
          Plan.ParamTypeOverrides.empty());
    check("i32 -> void * records diagnostic note",
          hasNoteContaining(
              Diag, "skip external prototype fixed parameter override"));
  }
}

void testPrecomputedPlanReuseAndParamConsistency() {
  {
    TestEnv E;
    auto *I32Ty = llvm::Type::getInt32Ty(E.LLVMCtx);
    OneArgProto P = makeOneArgProto(E, "proto_reuse_tgt", I32Ty);
    E.Result->ExternalDeclPrototypes[P.Tgt].ParamTypeOverrides = {
        E.VoidPtr()};
    notdec::llvm2c::CodegenDiagnostics Diag;
    E.TB->setDiagnostics(&Diag);
    auto Plan = planFor(E, *P.Tgt, &Diag);
    check("reuse test plan skips unsafe slot",
          Plan.ParamTypeOverrides.empty());
    check("single planning emits diagnostic",
          !Diag.entries().empty());
    const size_t CountAfterPlan = Diag.entries().size();
    (void)E.TB->getParamType(*P.Tgt->getArg(0), &Plan);
    clang::FunctionProtoType::ExtProtoInfo EPI;
    (void)E.TB->getFunctionType(*P.Tgt, EPI, &Plan);
    check("precomputed plan does not re-emit diagnostics",
          Diag.entries().size() == CountAfterPlan);
  }
  {
    TestEnv E;
    auto *I64Ty = llvm::Type::getInt64Ty(E.LLVMCtx);
    auto *PtrTy = llvm::PointerType::getUnqual(E.LLVMCtx);
    auto *Tgt = llvm::Function::Create(
        llvm::FunctionType::get(I64Ty, {PtrTy, PtrTy}, false),
        llvm::Function::ExternalLinkage, "proto_consistency_tgt",
        E.M.get());
    auto *Caller = llvm::Function::Create(
        llvm::FunctionType::get(I64Ty, {PtrTy, PtrTy}, false),
        llvm::Function::ExternalLinkage, "proto_consistency_caller",
        E.M.get());
    auto *Entry = llvm::BasicBlock::Create(E.LLVMCtx, "entry", Caller);
    llvm::IRBuilder<> B(Entry);
    auto *Call =
        B.CreateCall(Tgt, {Caller->getArg(0), Caller->getArg(1)});
    B.CreateRet(Call);
    for (unsigned I = 0; I < 2; ++I) {
      ExtValuePtr ArgKey =
          notdec::getExtValuePtr(Call->getArgOperand(I), Call, I);
      E.Result->ValueTypesLower[ArgKey] = E.CharPtr();
      E.Result->ValueTypesUpper[ArgKey] = E.CharPtr();
    }
    E.Result->ExternalDeclPrototypes[Tgt].ParamTypeOverrides = {
        E.VoidPtr(), nullptr};
    auto Plan = planFor(E, *Tgt, nullptr);
    check("mixed plan has two aligned slots",
          Plan.ParamTypeOverrides.size() == 2 &&
              !Plan.ParamTypeOverrides[0].isNull() &&
              Plan.ParamTypeOverrides[1].isNull());
    clang::FunctionProtoType::ExtProtoInfo EPI;
    clang::QualType FnTy = E.TB->getFunctionType(*Tgt, EPI, &Plan);
    auto *FPT = FnTy.isNull()
                    ? nullptr
                    : FnTy->getAs<clang::FunctionProtoType>();
    check("getFunctionType returns FunctionProtoType",
          FPT != nullptr && FPT->getNumParams() == 2);
    clang::ASTContext &AC = E.clangCtx();
    auto *FD = clang::FunctionDecl::Create(
        AC, AC.getTranslationUnitDecl(), clang::SourceLocation(),
        clang::SourceLocation(),
        clang::DeclarationName(&AC.Idents.get("proto_consistency_decl")),
        FnTy, nullptr, clang::SC_None);
    llvm::SmallVector<clang::ParmVarDecl *, 2> PVDs;
    for (unsigned I = 0; I < 2; ++I) {
      std::string ArgName = "arg" + std::to_string(I);
      PVDs.push_back(clang::ParmVarDecl::Create(
          AC, FD, clang::SourceLocation(), clang::SourceLocation(),
          &AC.Idents.get(ArgName),
          E.TB->getParamType(*Tgt->getArg(I), &Plan), nullptr,
          clang::SC_None, nullptr));
    }
    FD->setParams(PVDs);
    check("FunctionProtoType and ParmVarDecl param0 match",
          FPT != nullptr && FPT->getNumParams() == 2 &&
              PVDs[0]->getType() == FPT->getParamType(0));
    check("FunctionProtoType and ParmVarDecl param1 match",
          FPT != nullptr && FPT->getNumParams() == 2 &&
              PVDs[1]->getType() == FPT->getParamType(1));
  }
}

void testReturnTypeOverrideAndGates() {
  {
    TestEnv E;
    auto *I64Ty = llvm::Type::getInt64Ty(E.LLVMCtx);
    auto *VoidTy = llvm::Type::getVoidTy(E.LLVMCtx);
    OneArgProto P =
        makeOneArgProto(E, "proto_ret_void_upgrade_tgt", I64Ty, VoidTy);
    E.Result->ExternalDeclPrototypes[P.Tgt].ReturnType = E.VoidPtr();
    auto Plan = planFor(E, *P.Tgt, nullptr);
    check("void return upgrade still applies",
          Plan.ApplyReturnType && isVoidPtr(E, Plan.ReturnType));
  }
  {
    TestEnv E;
    auto *I64Ty = llvm::Type::getInt64Ty(E.LLVMCtx);
    OneArgProto P =
        makeOneArgProto(E, "proto_ret_nonvoid_tgt", I64Ty, I64Ty);
    E.Result->ExternalDeclPrototypes[P.Tgt].ReturnType = E.VoidPtr();
    auto Plan = planFor(E, *P.Tgt, nullptr);
    check("non-void i64 -> void* return override applies",
          Plan.ApplyReturnType && isVoidPtr(E, Plan.ReturnType));
  }
  {
    TestEnv E;
    auto *I32Ty = llvm::Type::getInt32Ty(E.LLVMCtx);
    auto *I64Ty = llvm::Type::getInt64Ty(E.LLVMCtx);
    OneArgProto P =
        makeOneArgProto(E, "proto_ret_i32_tgt", I64Ty, I32Ty);
    E.Result->ExternalDeclPrototypes[P.Tgt].ReturnType = E.VoidPtr();
    check("non-void i32 -> void* return override rejected by width gate",
          !planFor(E, *P.Tgt, nullptr).ApplyReturnType);
  }
  {
    TestEnv E;
    auto *DoubleTy = llvm::Type::getDoubleTy(E.LLVMCtx);
    auto *I64Ty = llvm::Type::getInt64Ty(E.LLVMCtx);
    OneArgProto P =
        makeOneArgProto(E, "proto_ret_double_tgt", I64Ty, DoubleTy);
    E.Result->ExternalDeclPrototypes[P.Tgt].ReturnType = E.VoidPtr();
    check("non-void double -> void* return override rejected by category gate",
          !planFor(E, *P.Tgt, nullptr).ApplyReturnType);
  }
  {
    TestEnv E;
    auto *PtrTy = llvm::PointerType::getUnqual(E.LLVMCtx);
    auto *I64Ty = llvm::Type::getInt64Ty(E.LLVMCtx);
    OneArgProto P =
        makeOneArgProto(E, "proto_ret_ptr_const_tgt", I64Ty, PtrTy);
    ExtValuePtr RetKey(ReturnValue{.Func = P.Tgt});
    E.Result->ValueTypesLower[RetKey] = E.ConstCharPtr();
    E.Result->ValueTypesUpper[RetKey] = E.ConstCharPtr();
    E.Result->ExternalDeclPrototypes[P.Tgt].ReturnType = E.VoidPtr();
    check("recovered const char* return -> void* rejected",
          !planFor(E, *P.Tgt, nullptr).ApplyReturnType);
    E.Result->ExternalDeclPrototypes[P.Tgt].ReturnType = E.ConstVoidPtr();
    auto Plan = planFor(E, *P.Tgt, nullptr);
    check("recovered const char* return -> const void* allowed",
          Plan.ApplyReturnType && isConstVoidPtr(E, Plan.ReturnType));
  }
}

} // namespace

int main() {
  testValidAndDefaultFallback();
  testInvalidSlotAndFallback();
  testUnsafeCallSiteTypes();
  testConstGate();
  testAddressEscapeSkipsWholePlan();
  testQualifierGateMultiLevelAndArrays();
  testScalarCategoryAndWidthGate();
  testPrecomputedPlanReuseAndParamConsistency();
  testReturnTypeOverrideAndGates();
  llvm::errs() << "external-decl-prototype-test: " << Passed
               << " checks passed, " << Failures << " failed\n";
  return Failures == 0 ? 0 : 1;
}
