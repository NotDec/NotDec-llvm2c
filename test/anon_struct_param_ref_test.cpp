// 回归测试：B3b 匿名结构体单次使用分析必须统计函数声明/定义参数类型引用。
//
// 合成 AST 中所有 FunctionDecl::Create 都传入 TypeSourceInfo = nullptr，
// Clang 22 RecursiveASTVisitor 默认不会遍历 D->parameters()。若
// RecordUseCounter 只统计局部 VarDecl，就会把同时出现在函数参数中的
// struct_N 误判为"单次局部使用"并匿名内联，同时抑制顶层 struct_N 定义：
//   - coreutils/tail：extern fstatfs(..., struct struct_16332 *) +
//     局部 struct struct_16332 -> incompatible pointer types；
//   - coreutils/printf：static 函数声明/定义参数 struct struct_14999 * +
//     另一函数局部 struct struct_14999 -> conflicting types / incomplete
//     definition。
// 同时验证真正的单次局部使用结构体仍按 B3b 匿名内联，并覆盖
// FilterUnusedDefinitions 的 true/false 两条打印路径。

#include "notdec-llvm2c/ASTManager.h"
#include "notdec-llvm2c/ASTPrinter/DeclPrinter.h"
#include "notdec-llvm2c/Utils.h"

#include <cassert>
#include <memory>
#include <string>

#include <clang/AST/ASTContext.h>
#include <clang/AST/Decl.h>
#include <clang/AST/Expr.h>
#include <clang/AST/Stmt.h>
#include <clang/AST/Type.h>
#include <clang/Basic/SourceLocation.h>
#include <llvm/ADT/ArrayRef.h>
#include <llvm/ADT/SmallVector.h>
#include <llvm/Support/raw_ostream.h>

namespace {

namespace llvm2c = notdec::llvm2c;

int Passed = 0;

void check(const char *What, bool Cond, const std::string &Output = "") {
  if (!Cond) {
    llvm::errs() << "FAIL: " << What << "\n";
    if (!Output.empty())
      llvm::errs() << "----- output -----\n" << Output << "\n------------------\n";
  }
  assert(Cond && What);
  ++Passed;
}

bool contains(const std::string &Haystack, llvm::StringRef Needle) {
  return Haystack.find(Needle.str()) != std::string::npos;
}

struct Fixture {
  std::error_code EC;
  llvm::raw_fd_ostream Dummy{"/dev/null", EC};
  std::shared_ptr<clang::ASTUnit> AST{
      llvm2c::buildAST("anon-struct-param-ref-test.c",
                       "x86_64-unknown-linux-gnu")
          .release()};
  std::shared_ptr<llvm2c::ASTManager> AM{
      std::make_shared<llvm2c::ASTManager>(Dummy, AST)};

  clang::ASTContext &Ctx() { return AM->getASTContext(); }
  clang::SourceLocation Loc() { return clang::SourceLocation(); }
  clang::IdentifierInfo *II(const char *Name) {
    return &Ctx().Idents.get(Name);
  }

  clang::QualType RecordTy(clang::RecordDecl *RD) {
    return Ctx().getTagType(clang::ElaboratedTypeKeyword::Struct,
                            std::nullopt, RD, false);
  }

  clang::RecordDecl *makeRecord(clang::TranslationUnitDecl *TU,
                                const char *Name,
                                llvm::ArrayRef<clang::QualType> FieldTys,
                                llvm::ArrayRef<const char *> FieldNames) {
    auto *RD = clang::RecordDecl::Create(
        Ctx(), clang::TagTypeKind::Struct, TU, Loc(), Loc(), II(Name),
        nullptr);
    RD->startDefinition();
    for (unsigned I = 0; I < FieldTys.size(); ++I) {
      auto *FD = clang::FieldDecl::Create(
          Ctx(), RD, Loc(), Loc(), II(FieldNames[I]), FieldTys[I], nullptr,
          nullptr, false, clang::ICIS_NoInit);
      RD->addDecl(FD);
    }
    RD->completeDefinition();
    TU->addDecl(RD);
    return RD;
  }

  clang::FunctionDecl *
  makeFunction(clang::TranslationUnitDecl *TU, const char *Name,
               clang::QualType RetTy, llvm::ArrayRef<clang::QualType> ParamTys,
               llvm::ArrayRef<const char *> ParamNames,
               clang::StorageClass SC) {
    clang::FunctionProtoType::ExtProtoInfo EPI;
    auto FTy = Ctx().getFunctionType(RetTy, ParamTys, EPI);
    auto *FD = clang::FunctionDecl::Create(
        Ctx(), TU, Loc(), Loc(), II(Name), FTy, /*TInfo=*/nullptr, SC);
    llvm::SmallVector<clang::ParmVarDecl *, 4> Params;
    for (unsigned I = 0; I < ParamTys.size(); ++I) {
      auto *PV = clang::ParmVarDecl::Create(
          Ctx(), FD, Loc(), Loc(), II(ParamNames[I]), ParamTys[I],
          /*TInfo=*/nullptr, clang::SC_None, nullptr);
      Params.push_back(PV);
    }
    FD->setParams(Params);
    TU->addDecl(FD);
    return FD;
  }

  clang::VarDecl *makeLocalVar(clang::FunctionDecl *FD, const char *Name,
                               clang::QualType Ty) {
    auto *VD = clang::VarDecl::Create(
        Ctx(), FD, Loc(), Loc(), II(Name), Ty, /*TInfo=*/nullptr,
        clang::SC_None);
    FD->addDecl(VD);
    return VD;
  }

  clang::DeclStmt *makeDeclStmt(clang::VarDecl *VD) {
    return new (Ctx()) clang::DeclStmt(clang::DeclGroupRef(VD), Loc(), Loc());
  }

  clang::DeclRefExpr *makeRef(clang::ValueDecl *D) {
    return clang::DeclRefExpr::Create(
        Ctx(), clang::NestedNameSpecifierLoc(), Loc(), D,
        /*RefersToEnclosingVariableOrCapture=*/false, Loc(),
        D->getType().getNonReferenceType(), clang::VK_LValue);
  }

  void setBody(clang::FunctionDecl *FD, llvm::ArrayRef<clang::Stmt *> Stmts) {
    FD->setBody(clang::CompoundStmt::Create(
        Ctx(), Stmts, clang::FPOptionsOverride(), Loc(), Loc()));
  }

  std::string print(bool FilterUnusedDefinitions) {
    std::string Str;
    llvm::raw_string_ostream OS(Str);
    llvm2c::DeclPrinter DP(OS, Ctx().getPrintingPolicy(), Ctx(), 0,
                           llvm2c::MyPrintingPolicy(), nullptr);
    AM->print(DP, FilterUnusedDefinitions);
    OS.flush();
    return Str;
  }
};

void testExternDeclParamTailLike() {
  for (bool Filter : {false, true}) {
    Fixture F;
    auto *TUDefs = F.AM->getTypeDefinitions();
    const clang::QualType FieldTys[] = {F.Ctx().IntTy, F.Ctx().IntTy};
    const char *FieldNames[] = {"field_0", "field_1"};
    auto *RD = F.makeRecord(TUDefs, "struct_16332", FieldTys, FieldNames);
    auto RecTy = F.RecordTy(RD);
    auto RecPtrTy = F.Ctx().getPointerType(RecTy);

    const clang::QualType ParamTys[] = {F.Ctx().UnsignedLongTy, RecPtrTy};
    const char *ParamNames[] = {"arg_0", "arg_1"};
    auto *Fstatfs = F.makeFunction(
        F.AM->getFunctionDeclarations(), "fstatfs", F.Ctx().LongTy, ParamTys,
        ParamNames, clang::SC_Extern);

    auto *DefTU = F.AM->getFunctionDefinitions();
    auto *Caller = F.makeFunction(DefTU, "FUN_95a0", F.Ctx().LongTy, {},
                                  {}, clang::SC_None);
    auto *Local = F.makeLocalVar(Caller, "notdec_stack_native", RecTy);
    auto *DS = F.makeDeclStmt(Local);
    auto *Arg1 = clang::UnaryOperator::Create(
        F.Ctx(), F.makeRef(Local), clang::UO_AddrOf, RecPtrTy,
        clang::VK_PRValue, clang::OK_Ordinary, F.Loc(),
        /*CanOverflow=*/false, clang::FPOptionsOverride());
    auto *Arg0 = clang::IntegerLiteral::Create(
        F.Ctx(), llvm::APInt(64, 1), F.Ctx().UnsignedLongTy, F.Loc());
    clang::Expr *CallArgs[] = {Arg0, Arg1};
    auto *Call = clang::CallExpr::Create(
        F.Ctx(), F.makeRef(Fstatfs), CallArgs, Fstatfs->getReturnType(),
        clang::VK_PRValue, F.Loc(), clang::FPOptionsOverride());
    auto *Ret = clang::ReturnStmt::Create(F.Ctx(), F.Loc(), Call, nullptr);
    clang::Stmt *Body[] = {DS, Ret};
    F.setBody(Caller, Body);

    std::string Out = F.print(Filter);
    const char *Tag = Filter ? "tail/filter=true" : "tail/filter=false";
    check((std::string(Tag) + ": retains top-level struct_16332 definition")
              .c_str(),
          contains(Out, "struct struct_16332 {"), Out);
    check((std::string(Tag) + ": local stays named struct struct_16332")
              .c_str(),
          contains(Out, "struct struct_16332 notdec_stack_native;"), Out);
    check((std::string(Tag) + ": no anonymous inline body").c_str(),
          !contains(Out, "struct {"), Out);
    check((std::string(Tag) + ": extern decl keeps pointer parameter").c_str(),
          contains(Out, "struct struct_16332 *arg_1"), Out);
  }
}

void testStaticDeclDefParamPrintfLike() {
  for (bool Filter : {false, true}) {
    Fixture F;
    auto *TUDefs = F.AM->getTypeDefinitions();
    const clang::QualType FieldTys[] = {F.Ctx().IntTy, F.Ctx().IntTy};
    const char *FieldNames[] = {"field_0", "field_1"};
    auto *RD = F.makeRecord(TUDefs, "struct_14999", FieldTys, FieldNames);
    auto RecTy = F.RecordTy(RD);
    auto RecPtrTy = F.Ctx().getPointerType(RecTy);
    auto *Field0 = llvm::cast<clang::FieldDecl>(*RD->field_begin());

    const clang::QualType ParamTys[] = {RecPtrTy};
    const char *ParamNames[] = {"arg_1"};
    auto *Decl = F.makeFunction(
        F.AM->getFunctionDeclarations(), "FUN_4440", F.Ctx().IntTy, ParamTys,
        ParamNames, clang::SC_Static);

    auto *DefTU = F.AM->getFunctionDefinitions();
    auto *Def = F.makeFunction(DefTU, "FUN_4440", F.Ctx().IntTy, ParamTys,
                               ParamNames, clang::SC_Static);
    Def->setPreviousDeclaration(Decl);
    Def->setParams(Decl->parameters());
    auto *Param = Decl->getParamDecl(0);
    auto *Member = clang::MemberExpr::CreateImplicit(
        F.Ctx(), F.makeRef(Param), /*IsArrow=*/true, Field0, Field0->getType(),
        clang::VK_LValue, clang::OK_Ordinary);
    auto *Ret = clang::ReturnStmt::Create(F.Ctx(), F.Loc(), Member, nullptr);
    clang::Stmt *Body[] = {Ret};
    F.setBody(Def, Body);

    auto *Other = F.makeFunction(DefTU, "FUN_70d0", F.Ctx().IntTy, {}, {},
                                 clang::SC_None);
    auto *Local = F.makeLocalVar(Other, "notdec_stack_native", RecTy);
    auto *DS = F.makeDeclStmt(Local);
    auto *Zero = clang::IntegerLiteral::Create(
        F.Ctx(), llvm::APInt(32, 0), F.Ctx().IntTy, F.Loc());
    auto *Ret2 = clang::ReturnStmt::Create(F.Ctx(), F.Loc(), Zero, nullptr);
    clang::Stmt *OtherBody[] = {DS, Ret2};
    F.setBody(Other, OtherBody);

    std::string Out = F.print(Filter);
    const char *Tag = Filter ? "printf/filter=true" : "printf/filter=false";
    check((std::string(Tag) + ": retains top-level struct_14999 definition")
              .c_str(),
          contains(Out, "struct struct_14999 {"), Out);
    check((std::string(Tag) + ": other function local stays named").c_str(),
          contains(Out, "struct struct_14999 notdec_stack_native;"), Out);
    check((std::string(Tag) + ": no anonymous inline body").c_str(),
          !contains(Out, "struct {"), Out);
    check((std::string(Tag) + ": static decl keeps pointer parameter").c_str(),
          contains(Out, "static int FUN_4440(struct struct_14999 *arg_1)"),
          Out);
    check((std::string(Tag) + ": body dereferences parameter field").c_str(),
          contains(Out, "arg_1->field_0"), Out);
  }
}

void testSingleLocalUseStillInlines() {
  for (bool Filter : {false, true}) {
    Fixture F;
    auto *TUDefs = F.AM->getTypeDefinitions();
    const clang::QualType FieldTys[] = {F.Ctx().IntTy, F.Ctx().IntTy};
    const char *FieldNames[] = {"field_0", "field_1"};
    auto *RD = F.makeRecord(TUDefs, "struct_999", FieldTys, FieldNames);
    auto RecTy = F.RecordTy(RD);

    auto *DefTU = F.AM->getFunctionDefinitions();
    auto *Fn = F.makeFunction(DefTU, "main", F.Ctx().IntTy, {}, {},
                              clang::SC_None);
    auto *Local = F.makeLocalVar(Fn, "local", RecTy);
    auto *DS = F.makeDeclStmt(Local);
    auto *Zero = clang::IntegerLiteral::Create(
        F.Ctx(), llvm::APInt(32, 0), F.Ctx().IntTy, F.Loc());
    auto *Ret = clang::ReturnStmt::Create(F.Ctx(), F.Loc(), Zero, nullptr);
    clang::Stmt *Body[] = {DS, Ret};
    F.setBody(Fn, Body);

    std::string Out = F.print(Filter);
    const char *Tag = Filter ? "positive/filter=true" : "positive/filter=false";
    check((std::string(Tag) + ": local inlines as anonymous struct").c_str(),
          contains(Out, "struct {") && contains(Out, "} local;"), Out);
    check((std::string(Tag) + ": no top-level struct_999 definition").c_str(),
          !contains(Out, "struct struct_999 {"), Out);
    check((std::string(Tag) + ": no named local declaration").c_str(),
          !contains(Out, "struct struct_999 local;"), Out);
  }
}

} // namespace

int main() {
  testExternDeclParamTailLike();
  testStaticDeclDefParamPrintfLike();
  testSingleLocalUseStillInlines();
  llvm::errs() << "anon-struct-param-ref-test: " << Passed << " checks passed\n";
  return 0;
}
