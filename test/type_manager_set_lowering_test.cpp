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
#include "notdec-llvm2c/StructuralAnalysis.h"

#include <cassert>
#include <cstdint>
#include <memory>
#include <string>
#include <vector>

#include <clang/AST/ASTContext.h>
#include <clang/AST/Type.h>
#include <clang/Basic/TargetInfo.h>
#include <llvm/ADT/StringSet.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/LLVMContext.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/Type.h>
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
  std::shared_ptr<notdec::llvm2c::ClangTypeResult> CTR;
  llvm::StringSet<> Names;
  notdec::llvm2c::IdentifierNamer VN;
  std::unique_ptr<notdec::llvm2c::TypeBuilder> TB;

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

    CTR = std::make_shared<notdec::llvm2c::ClangTypeResult>(Result, AM);
    CTR->defineDecls();
    TB = std::make_unique<notdec::llvm2c::TypeBuilder>(
        clangCtx(), VN, Names, AM, CTR, Module->getDataLayout());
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
  clang::QualType expectedF16() {
    auto &Ctx = clangCtx();
    if (!Ctx.Float16Ty.isNull()) {
      return Ctx.Float16Ty;
    }
    if (!Ctx.HalfTy.isNull()) {
      return Ctx.HalfTy;
    }
    return Ctx.FloatTy;
  }
  clang::QualType expectedF128() {
    auto &Ctx = clangCtx();
    if (Ctx.getTargetInfo().hasFloat128Type() && !Ctx.Float128Ty.isNull()) {
      return Ctx.Float128Ty;
    }
    return Ctx.LongDoubleTy;
  }
};

void expect(const char *What, bool Cond) {
  if (!Cond) {
    llvm::errs() << "FAIL: " << What << "\n";
  }
  assert(Cond && What);
}

clang::QualType lowerFunctionReturn(Fixture &F, HType *FuncTy) {
  clang::QualType FuncClangTy = F.lower(FuncTy);
  auto *FPT = FuncClangTy->getAs<clang::FunctionProtoType>();
  expect("function type lowered to FunctionProtoType", FPT != nullptr);
  if (FPT == nullptr) {
    return clang::QualType();
  }
  return FPT->getReturnType();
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

  // ast::FloatingType 位宽降级。
  auto *F16Ty = F.HTCtx->getFloatType(false, 16);
  auto *F32Ty = F.HTCtx->getFloatType(false, 32);
  auto *F80Ty = F.HTCtx->getFloatType(false, 80);
  auto *F128Ty = F.HTCtx->getFloatType(false, 128);
  auto *F24Ty = F.HTCtx->getFloatType(false, 24);
  auto &Ctx = F.clangCtx();
  Check("f16 -> Float16Ty/HalfTy/FloatTy",
        F.lower(F16Ty) == F.expectedF16());
  Check("f32 -> FloatTy", F.lower(F32Ty) == Ctx.FloatTy);
  Check("f64 -> DoubleTy", F.lower(F.F64Ty) == Ctx.DoubleTy);
  Check("f80 -> LongDoubleTy", F.lower(F80Ty) == Ctx.LongDoubleTy);
  Check("f128 -> Float128Ty/LongDoubleTy",
        F.lower(F128Ty) == F.expectedF128());
  Check("unknown f24 -> DoubleTy (no abort)",
        F.lower(F24Ty) == Ctx.DoubleTy);

  // LLVM IR 浮点类型降级。
  Check("IR half -> Float16Ty/HalfTy/FloatTy",
        F.TB->visitType(*llvm::Type::getHalfTy(F.LLVMCtx)) ==
            F.expectedF16());
  Check("IR bfloat -> BFloat16Ty/Float16Ty",
        F.TB->visitType(*llvm::Type::getBFloatTy(F.LLVMCtx)) ==
            (Ctx.BFloat16Ty.isNull() ? Ctx.Float16Ty : Ctx.BFloat16Ty));
  Check("IR float -> FloatTy",
        F.TB->visitType(*llvm::Type::getFloatTy(F.LLVMCtx)) == Ctx.FloatTy);
  Check("IR double -> DoubleTy",
        F.TB->visitType(*llvm::Type::getDoubleTy(F.LLVMCtx)) == Ctx.DoubleTy);
  Check("IR x86_fp80 -> LongDoubleTy",
        F.TB->visitType(*llvm::Type::getX86_FP80Ty(F.LLVMCtx)) ==
            Ctx.LongDoubleTy);
  Check("IR fp128 -> Float128Ty/LongDoubleTy",
        F.TB->visitType(*llvm::Type::getFP128Ty(F.LLVMCtx)) ==
            F.expectedF128());

  // 函数返回数组类型（包括 top:256 降级得到的 char[32]）必须在返回位置
  // 衰变为 char*，否则 C 会报 function cannot return array type。
  HType *Top256Ty = F.HTCtx->getTopType(false, 256);
  HType *FnTop256Ty =
      F.HTCtx->getFunctionType(false, std::vector<HType *>{Top256Ty}, {});
  clang::QualType TopRet = lowerFunctionReturn(F, FnTop256Ty);
  Check("function returning top:256 has decayed char* return type",
        !TopRet.isNull() && !TopRet->isArrayType() && TopRet->isPointerType() &&
            TopRet->getPointeeType() == F.clangCtx().CharTy);

  HType *Array32Ty = F.HTCtx->getArrayType(false, F.HTCtx->getChar(), 32);
  HType *FnArray32Ty =
      F.HTCtx->getFunctionType(false, std::vector<HType *>{Array32Ty}, {});
  clang::QualType ArrayRet = lowerFunctionReturn(F, FnArray32Ty);
  Check("function returning ast::ArrayType has decayed char* return type",
        !ArrayRet.isNull() && !ArrayRet->isArrayType() &&
            ArrayRet->isPointerType() &&
            ArrayRet->getPointeeType() == F.clangCtx().CharTy);

  llvm::errs() << "type-manager-set-lowering-test: " << Passed
               << " checks passed\n";
  return 0;
}
