// lowerSetLikeType 同位宽 tie-breaking 的回归测试。
//
// 通过 ClangTypeResult 的公共入口 getType() 走真实的 convertType ->
// lowerSetLikeType 路径（不直接调内部 rank 函数）：
//   {u64, struct Foo*} 两种顺序都应选 struct Foo*（而非同宽的 u64）；
//   {u64, void*} 应选 void*；
//   {u32, u64} 仍按更宽位宽选 u64。
// 附加覆盖：SetUnion 形状、DualPointer 指向 struct、浮点高于整数（同宽）。

#include "notdec-llvm2c/TypeManager.h"
#include "notdec-llvm2c/Utils.h"

#include <cassert>
#include <cstdint>
#include <memory>
#include <string>

#include <clang/AST/ASTContext.h>
#include <clang/AST/Type.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/LLVMContext.h>
#include <llvm/IR/Module.h>
#include <llvm/Support/raw_ostream.h>

namespace {

using notdec::ast::HType;

struct Fixture {
  std::error_code EC;
  llvm::raw_fd_ostream OS{"/dev/null", EC};
  std::shared_ptr<clang::ASTUnit> AST{
      notdec::llvm2c::buildAST("type-manager-set-lowering-test.c",
                               "x86_64-unknown-linux-gnu")
          .release()};
  std::shared_ptr<notdec::llvm2c::ASTManager> AM{
      std::make_shared<notdec::llvm2c::ASTManager>(OS, AST)};
  std::shared_ptr<notdec::llvm2c::HTypeResult> Result{
      std::make_shared<notdec::llvm2c::HTypeResult>()};
  std::shared_ptr<notdec::ast::HTypeContext> HTCtx{
      std::make_shared<notdec::ast::HTypeContext>()};

  llvm::LLVMContext LLVMCtx;
  std::unique_ptr<llvm::Module> Module;
  llvm::Argument *Arg = nullptr;
  std::unique_ptr<notdec::llvm2c::ClangTypeResult> CTR;

  HType *RecordTy = nullptr; // struct Foo
  HType *RecordPtrTy = nullptr; // struct Foo*
  HType *DualRecordPtrTy = nullptr; // DualPointer{load/store = struct Foo}
  HType *VoidPtrTy = nullptr; // void*
  HType *U64Ty = nullptr;
  HType *U32Ty = nullptr;
  HType *F64Ty = nullptr;

  Fixture() {
    Result->HTCtx = HTCtx;

    auto *RecordDecl = notdec::ast::RecordDecl::Create(*HTCtx, "Foo");
    RecordTy = HTCtx->getRecordType(false, RecordDecl);
    RecordPtrTy = HTCtx->getPointerType(false, 64, RecordTy);
    DualRecordPtrTy =
        HTCtx->getDualPointerType(false, 64, RecordTy, RecordTy);
    VoidPtrTy = HTCtx->getPointerType(false, 64, nullptr);
    U64Ty = HTCtx->getIntegerType(false, 64, /*IsUnsigned=*/true);
    U32Ty = HTCtx->getIntegerType(false, 32, /*IsUnsigned=*/true);
    F64Ty = HTCtx->getFloatType(false, 64);

    Module = std::make_unique<llvm::Module>("type-manager-set-lowering-test",
                                            LLVMCtx);
    auto *FTy = llvm::FunctionType::get(
        llvm::Type::getInt64Ty(LLVMCtx),
        {llvm::Type::getInt64Ty(LLVMCtx)}, /*isVarArg=*/false);
    auto *Func = llvm::Function::Create(FTy, llvm::GlobalValue::ExternalLinkage,
                                        "dummy", *Module);
    Arg = &*Func->arg_begin();

    CTR = std::make_unique<notdec::llvm2c::ClangTypeResult>(Result, AM);
    CTR->defineDecls();
  }

  clang::QualType lower(HType *SetLikeTy) {
    llvm::Value *Key = Arg;
    Result->ValueTypesLower[Key] = SetLikeTy;
    Result->ValueTypesUpper[Key] = SetLikeTy;
    return CTR->getType(Key);
  }

  HType *inter(HType *A, HType *B) {
    return HTCtx->getSetInterType(false, A, B);
  }
  HType *unite(HType *A, HType *B) {
    return HTCtx->getSetUnionType(false, A, B);
  }

  clang::ASTContext &clangCtx() { return AM->getASTContext(); }

  bool isRecordPtr(clang::QualType QT) {
    return QT->isPointerType() && QT->getPointeeType()->isRecordType() &&
           notdec::llvm2c::clangObjToString(QT).find("Foo") !=
               std::string::npos;
  }
  bool isVoidPtr(clang::QualType QT) {
    return QT == clangCtx().VoidPtrTy;
  }
  bool isU64(clang::QualType QT) {
    return QT->isIntegralOrEnumerationType() &&
           clangCtx().getTypeSize(QT) == 64 &&
           notdec::llvm2c::clangObjToString(QT).find("long") !=
               std::string::npos;
  }
  bool isF64(clang::QualType QT) {
    return QT == clangCtx().DoubleTy;
  }
};

void expect(const char *What, bool Cond) {
  if (!Cond) {
    llvm::errs() << "FAIL: " << What << "\n";
  }
  assert(Cond && What);
}

} // namespace

int main() {
  Fixture F;
  int Passed = 0;
  auto Check = [&](const char *What, bool Cond) {
    expect(What, Cond);
    ++Passed;
  };

  // {u64, struct Foo*}：同为 64-bit，与出现顺序无关，都选 struct Foo*。
  Check("{u64, struct Foo*} (inter) -> struct Foo*",
        F.isRecordPtr(F.lower(F.inter(F.U64Ty, F.RecordPtrTy))));
  Check("{struct Foo*, u64} (inter) -> struct Foo*",
        F.isRecordPtr(F.lower(F.inter(F.RecordPtrTy, F.U64Ty))));
  Check("{u64, struct Foo*} (union) -> struct Foo*",
        F.isRecordPtr(F.lower(F.unite(F.U64Ty, F.RecordPtrTy))));
  Check("{struct Foo*, u64} (union) -> struct Foo*",
        F.isRecordPtr(F.lower(F.unite(F.RecordPtrTy, F.U64Ty))));

  // DualPointer 的 load/store 指向 struct 时同样最高优先（同宽 64）。
  Check("{u64, DualPtr(struct Foo)} -> struct Foo*",
        F.isRecordPtr(F.lower(F.inter(F.U64Ty, F.DualRecordPtrTy))));
  Check("{DualPtr(struct Foo), u64} -> struct Foo*",
        F.isRecordPtr(F.lower(F.inter(F.DualRecordPtrTy, F.U64Ty))));

  // {u64, void*}：同宽时 void* 高于普通整数。
  Check("{u64, void*} -> void*",
        F.isVoidPtr(F.lower(F.inter(F.U64Ty, F.VoidPtrTy))));
  Check("{void*, u64} -> void*",
        F.isVoidPtr(F.lower(F.inter(F.VoidPtrTy, F.U64Ty))));

  // 位宽仍是第一判据：{u32, u64} 选更宽的 u64。
  Check("{u32, u64} -> u64",
        F.isU64(F.lower(F.inter(F.U32Ty, F.U64Ty))));
  Check("{u64, u32} -> u64",
        F.isU64(F.lower(F.inter(F.U64Ty, F.U32Ty))));

  // 同宽时浮点高于整数。
  Check("{u64, f64} -> double",
        F.isF64(F.lower(F.inter(F.U64Ty, F.F64Ty))));
  Check("{f64, u64} -> double",
        F.isF64(F.lower(F.inter(F.F64Ty, F.U64Ty))));

  llvm::errs() << "type-manager-set-lowering-test: " << Passed
               << " checks passed\n";
  return 0;
}
