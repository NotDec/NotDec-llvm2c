
#ifndef _NOTDEC_BACKEND_ASTMANAGER_H_
#define _NOTDEC_BACKEND_ASTMANAGER_H_

#include "ASTPrinter/DeclPrinter.h"
#include <clang/AST/Decl.h>
#include <clang/AST/DeclBase.h>
#include <clang/AST/Type.h>
#include <clang/Frontend/ASTUnit.h>
#include <memory>
#include <set>
#include <vector>
namespace notdec::llvm2c {

// Replace the Compilation Unit Decls for better printing.
class ASTManager {
  llvm::raw_fd_ostream &OS;
  std::shared_ptr<clang::ASTUnit> AST;
  TranslationUnitDecl *TypeDeclarations;
  TranslationUnitDecl *FunctionDeclarations;
  TranslationUnitDecl *GlobalDeclarations;
  TranslationUnitDecl *GlobalDefinitions;
  TranslationUnitDecl *TypeDefinitions;
  TranslationUnitDecl *FunctionDefinitions;
  // Explicit provenance for locals lowered from LLVM stack-frame allocas
  // (%notdec_stack*, %frame*, %stack).  Record inlining must not depend on
  // later user-renamed variable/record names.
  std::set<const clang::VarDecl *> StackFrameVarDecls;

public:
  ASTManager(llvm::raw_fd_ostream &OS, std::shared_ptr<clang::ASTUnit> AST)
      : OS(OS), AST(AST) {
    TypeDeclarations = TranslationUnitDecl::Create(getASTContext());
    FunctionDeclarations = TranslationUnitDecl::Create(getASTContext());
    GlobalDeclarations = TranslationUnitDecl::Create(getASTContext());
    GlobalDefinitions = TranslationUnitDecl::Create(getASTContext());
    TypeDefinitions = TranslationUnitDecl::Create(getASTContext());
    FunctionDefinitions = TranslationUnitDecl::Create(getASTContext());
  }

  clang::ASTContext &getASTContext() { return AST->getASTContext(); }

  TranslationUnitDecl *getTypeDeclarations() { return TypeDeclarations; }
  TranslationUnitDecl *getFunctionDeclarations() {
    return FunctionDeclarations;
  }
  TranslationUnitDecl *getGlobalDeclarations() { return GlobalDeclarations; }
  TranslationUnitDecl *getGlobalDefinitions() { return GlobalDefinitions; }
  TranslationUnitDecl *getTypeDefinitions() { return TypeDefinitions; }
  TranslationUnitDecl *getFunctionDefinitions() { return FunctionDefinitions; }

  clang::FunctionDecl *getFuncDeclaration(const char *Name);
  clang::NamedDecl *getNamedDecl(const char *Name);

  void markStackFrameVarDecl(const clang::VarDecl *VD) {
    if (VD != nullptr) {
      StackFrameVarDecls.insert(VD);
    }
  }
  bool isStackFrameVarDecl(const clang::VarDecl *VD) const {
    return VD != nullptr && StackFrameVarDecls.count(VD) != 0;
  }

  void print(DeclPrinter &Printer, bool FilterUnusedDefinitions = false);
};

} // namespace notdec::llvm2c

#endif
