
#include "notdec-llvm2c/ASTPrinter/DeclPrinter.h"
#include "ASTPrinter/StmtPrinter.h"
#include "ASTPrinter/TypePrinter.h"
#include "notdec-llvm2c/TypeManager.h"

#include <clang/AST/Attr.h>
#include <clang/AST/PrettyPrinter.h>
#include <clang/AST/RecursiveASTVisitor.h>
#include <clang/AST/Stmt.h>
#include <clang/AST/Type.h>
#include <llvm/Support/Casting.h>

namespace notdec::llvm2c {

using namespace clang;

namespace {

// Print cv-qualifiers of a (direct-record) type before an inline anonymous
// struct/union specifier: `const struct { ... } x;` is valid C11.
void printInlineTypeQualifiers(QualType T, raw_ostream &Out) {
  Qualifiers Q = T.getQualifiers();
  if (Q.hasConst())
    Out << "const ";
  if (Q.hasVolatile())
    Out << "volatile ";
  if (Q.hasRestrict())
    Out << "restrict ";
}

// B3b: local VarDecls inside function bodies are normally printed by
// StmtPrinter through clang's Decl::printGroup, which knows nothing about
// inline-anon records. This PrinterHelper intercepts DeclStmts that
// contain an inline-anon VarDecl and prints them through DeclPrinter
// instead. IndentMap records the StmtPrinter indent level (in 2-space
// units) of each DeclStmt, computed from compound nesting, so the
// closing brace of an inlined struct aligns with the variable.
class InlineDeclStmtHelper : public PrinterHelper {
  DeclPrinter *DP;
  std::map<const DeclStmt *, unsigned> IndentMap;
  unsigned FallbackIndent;

public:
  InlineDeclStmtHelper(DeclPrinter *DP_, unsigned Fallback)
      : DP(DP_), FallbackIndent(Fallback) {}
  void setIndentMap(const std::map<const DeclStmt *, unsigned> &Map) {
    IndentMap = Map;
  }
  bool handledStmt(Stmt *S, raw_ostream &OS) override {
    auto *DS = dyn_cast<DeclStmt>(S);
    if (DS == nullptr || DP == nullptr ||
        DP->getInlineAnonRecords().empty())
      return false;
    bool AnyInline = false;
    for (Decl *D : DS->decls())
      if (auto *VD = dyn_cast<VarDecl>(D))
        if (DP->isInlineAnonVarDecl(VD)) {
          AnyInline = true;
          break;
        }
    if (!AnyInline)
      return false;
    unsigned Ind = FallbackIndent;
    auto It = IndentMap.find(DS);
    if (It != IndentMap.end())
      Ind = It->second;
    // Print each declarator as its own declaration statement. This keeps
    // grouped DeclStmts valid even when only some declarators inline.
    for (Decl *D : DS->decls()) {
      for (unsigned i = 0; i < Ind; ++i)
        OS << "  ";
      DeclPrinter Sub(OS, DP->getPrintingPolicy(), DP->getASTContextRef(),
                      Ind, DP->getMyPrintingPolicy(),
                      DP->getClangTypeResult());
      Sub.setInlineAnonRecords(DP->getInlineAnonRecords());
      Sub.Visit(D);
      OS << ";\n";
    }
    return true;
  }
};

class DeclStmtIndentCollector
    : public RecursiveASTVisitor<DeclStmtIndentCollector> {
  unsigned Depth = 0;
  unsigned Base;
  unsigned Step;

public:
  std::map<const DeclStmt *, unsigned> Map;
  DeclStmtIndentCollector(unsigned Base_, unsigned Step_)
      : Base(Base_), Step(Step_) {}
  bool TraverseCompoundStmt(CompoundStmt *S) {
    ++Depth;
    bool R = RecursiveASTVisitor::TraverseCompoundStmt(S);
    --Depth;
    return R;
  }
  bool VisitDeclStmt(DeclStmt *S) {
    Map[S] = Base + Step * (Depth != 0 ? Depth : 1);
    return true;
  }
  void collect(Stmt *S) { TraverseStmt(S); }
};

} // namespace

std::optional<std::string>
DeclPrinter::getForcedFieldTypeString(FieldDecl *D) const {
  if (!CT)
    return std::nullopt;
  return CT->getForcedFieldTypeString(D);
}

void DeclPrinter::printAnonymousRecordDecl(RecordDecl *Def) {
  std::string Name = Def->getNameAsString();
  if (InlineAnonInProgress.count(Name) != 0) {
    // Defensive only: eligibility analysis rejects cyclic records, so an
    // in-progress revisit would be a bug. Fall back to the named tag
    // rather than recursing forever.
    Out << Def->getKindName() << ' ' << Name;
    return;
  }
  InlineAnonInProgress.insert(Name);
  Out << Def->getKindName();
  if (Def->hasAttr<PackedAttr>())
    Out << ' ';
  prettyPrintAttributes(Def);
  if (!Name.empty() && !isAutoAnonRecordName(Name))
    Out << ' ' << Name;
  printDeclComments(Def);
  Out << " {\n";
  VisitDeclContext(Def);
  Indent() << "}";
  InlineAnonInProgress.erase(Name);
}

static QualType GetBaseType(QualType T) {
  // FIXME: This should be on the Type class!
  QualType BaseType = T;
  while (!BaseType->isSpecifierType()) {
    if (const PointerType *PTy = BaseType->getAs<PointerType>())
      BaseType = PTy->getPointeeType();
    else if (const ObjCObjectPointerType *OPT =
                 BaseType->getAs<ObjCObjectPointerType>())
      BaseType = OPT->getPointeeType();
    else if (const BlockPointerType *BPy = BaseType->getAs<BlockPointerType>())
      BaseType = BPy->getPointeeType();
    else if (const ArrayType *ATy = dyn_cast<ArrayType>(BaseType))
      BaseType = ATy->getElementType();
    else if (const FunctionType *FTy = BaseType->getAs<FunctionType>())
      BaseType = FTy->getReturnType();
    else if (const VectorType *VTy = BaseType->getAs<VectorType>())
      BaseType = VTy->getElementType();
    else if (const ReferenceType *RTy = BaseType->getAs<ReferenceType>())
      BaseType = RTy->getPointeeType();
    else if (const AutoType *ATy = BaseType->getAs<AutoType>())
      BaseType = ATy->getDeducedType();
    else if (const ParenType *PTy = BaseType->getAs<ParenType>())
      BaseType = PTy->desugar();
    else
      // This must be a syntax error.
      break;
  }
  return BaseType;
}

static QualType getDeclType(Decl *D) {
  if (TypedefNameDecl *TDD = dyn_cast<TypedefNameDecl>(D))
    return TDD->getUnderlyingType();
  if (ValueDecl *VD = dyn_cast<ValueDecl>(D))
    return VD->getType();
  return QualType();
}

raw_ostream &DeclPrinter::Indent(unsigned Indentation) {
  for (unsigned i = 0; i != Indentation; ++i)
    Out << "  ";
  return Out;
}

void DeclPrinter::prettyPrintAttributes(Decl *D) {

  if (D->hasAttrs()) {
    AttrVec &Attrs = D->getAttrs();
    for (auto *A : Attrs) {
      if (A->isInherited() || A->isImplicit())
        continue;
      switch (A->getKind()) {
#define ATTR(X)
#define PRAGMA_SPELLING_ATTR(X) case attr::X:
#include "clang/Basic/AttrList.inc"
        break;
      default:
        A->printPretty(Out, Policy);
        break;
      }
    }
  }
}

void DeclPrinter::prettyPrintPragmas(Decl *D) {
  if (Policy.PolishForDeclaration)
    return;

  if (D->hasAttrs()) {
    AttrVec &Attrs = D->getAttrs();
    for (auto *A : Attrs) {
      switch (A->getKind()) {
#define ATTR(X)
#define PRAGMA_SPELLING_ATTR(X) case attr::X:
#include "clang/Basic/AttrList.inc"
        A->printPretty(Out, Policy);
        Indent();
        break;
      default:
        break;
      }
    }
  }
}

void DeclPrinter::printDeclType(QualType T, StringRef DeclName, bool Pack) {
  // Normally, a PackExpansionType is written as T[3]... (for instance, as a
  // template argument), but if it is the type of a declaration, the ellipsis
  // is placed before the name being declared.
  if (auto *PET = T->getAs<PackExpansionType>()) {
    Pack = true;
    T = PET->getPattern();
  }
  // Use our TypePrinter to print the type
  // T.print(Out, Policy, (Pack ? "..." : "") + DeclName, Indentation);
  Twine PlaceHolder = Pack ? "..." : "" + DeclName;

  SmallString<128> PHBuf;
  StringRef PH = PlaceHolder.toStringRef(PHBuf);

  if (Policy.PrintAsCanonical)
    T = T.getCanonicalType();
  auto ty = T.split();

  TypePrinter(Policy, Indentation, MyPolicy, CT)
      .print(ty.Ty, ty.Quals, Out, PH);
}

void DeclPrinter::VisitDeclContext(DeclContext *DC, bool Indent, std::function<bool(Decl*)> Filter) {

  if (Indent)
    Indentation += Policy.Indentation;

  SmallVector<Decl *, 2> Decls;
  for (DeclContext::decl_iterator D = DC->decls_begin(), DEnd = DC->decls_end();
       D != DEnd; ++D) {

    // B3b: records selected for anonymous inlining are printed at their
    // sole host (var/field) instead of as top-level declarations. Skip
    // them here -- before the grouping logic below -- in every context.
    if (auto *RD = dyn_cast<RecordDecl>(*D)) {
      if (hasInlineAnonRecord(RD->getNameAsString()))
        continue;
    }

    // Skip over implicit declarations in pretty-printing mode.
    if (D->isImplicit())
      continue;

    // The next bits of code handle stuff like "struct {int x;} a,b"; we're
    // forced to merge the declarations because there's no other way to
    // refer to the struct in question.  When that struct is named instead, we
    // also need to merge to avoid splitting off a stand-alone struct
    // declaration that produces the warning ext_no_declarators in some
    // contexts.
    //
    // This limited merging is safe without a bunch of other checks because it
    // only merges declarations directly referring to the tag, not typedefs.
    //
    // Check whether the current declaration should be grouped with a previous
    // non-free-standing tag declaration.
    QualType CurDeclType = getDeclType(*D);
    if (!Decls.empty() && !CurDeclType.isNull()) {
      QualType BaseType = GetBaseType(CurDeclType);
      if (!BaseType.isNull()) {
        if (const auto *TT = BaseType->getAs<TagType>();
            TT != nullptr && TT->isTagOwned() && TT->getDecl() == Decls[0]) {
          Decls.push_back(*D);
          continue;
        }
      }
    }

    // If we have a merged group waiting to be handled, handle it now.
    if (!Decls.empty())
      ProcessDeclGroup(Decls);

    // If the current declaration is not a free standing declaration, save it
    // so we can merge it with the subsequent declaration(s) using it.
    if (isa<TagDecl>(*D) && !cast<TagDecl>(*D)->isFreeStanding()) {
      Decls.push_back(*D);
      continue;
    }

    // skip the function by filter
    if (Filter && !Filter(*D)) {
      continue;
    }

    this->Indent();
    Visit(*D);

    // FIXME: Need to be able to tell the DeclPrinter when
    const char *Terminator = nullptr;
    if (auto FD = dyn_cast<FunctionDecl>(*D)) {
      if (FD->isThisDeclarationADefinition())
        Terminator = nullptr;
      else
        Terminator = ";";
    } else if (isa<EnumConstantDecl>(*D)) {
      DeclContext::decl_iterator Next = D;
      ++Next;
      if (Next != DEnd)
        Terminator = ",";
    } else
      Terminator = ";";

    if (Terminator)
      Out << Terminator;
    if (isa<FunctionDecl>(*D) &&
        cast<FunctionDecl>(*D)->doesThisDeclarationHaveABody())
      ; // StmtPrinter already added '\n' after CompoundStmt.
    else
      Out << "\n";
  }

  if (!Decls.empty())
    ProcessDeclGroup(Decls);

  if (Indent)
    Indentation -= Policy.Indentation;
}

void DeclPrinter::ProcessDeclGroup(SmallVectorImpl<Decl *> &Decls) {
  this->Indent();
  Decl **Begin = Decls.data();
  unsigned NumDecls = Decls.size();
  if (NumDecls == 1) {
    Visit(*Begin);
    Out << ";\n";
    Decls.clear();
    return;
  }

  Decl **End = Begin + NumDecls;
  TagDecl *TD = dyn_cast<TagDecl>(*Begin);
  if (TD)
    ++Begin;

  clang::PrintingPolicy SubPolicy(Policy);

  bool isFirst = true;
  for (; Begin != End; ++Begin) {
    if (isFirst) {
      if (TD)
        SubPolicy.IncludeTagDefinition = true;
      SubPolicy.SuppressSpecifiers = false;
      isFirst = false;
    } else {
      if (!isFirst)
        Out << ", ";
      SubPolicy.IncludeTagDefinition = false;
      SubPolicy.SuppressSpecifiers = true;
    }

    DeclPrinter SubPrinter(Out, SubPolicy, Context, Indentation, MyPolicy, CT);
    SubPrinter.setInlineAnonRecords(InlineAnonRecords);
    SubPrinter.Visit(const_cast<Decl *>(*Begin));
  }
  Out << ";\n";
  Decls.clear();
}

void DeclPrinter::VisitTranslationUnitDecl(TranslationUnitDecl *D) {
  VisitDeclContext(D, false);
}

void DeclPrinter::VisitClassTemplateDecl(ClassTemplateDecl *D) {
  Out << "template <";
  bool First = true;
  for (auto *Param : *D->getTemplateParameters()) {
    if (!First) {
      Out << ", ";
    }
    First = false;
    if (auto *TyParam = dyn_cast<TemplateTypeParmDecl>(Param)) {
      VisitTemplateTypeParmDecl(TyParam);
      continue;
    }
    assert(false && "Unsupported template parameter kind");
  }
  Out << "> ";
  VisitRecordDecl(D->getTemplatedDecl());
}

void DeclPrinter::VisitTemplateTypeParmDecl(TemplateTypeParmDecl *D) {
  Out << (D->wasDeclaredWithTypename() ? "typename " : "class ");
  if (D->getIdentifier()) {
    Out << D->getName();
  }
}

void DeclPrinter::printDeclComments(Decl *D) {
  if (CT) {
    std::string Comment = CT->getComment(D);
    if (!Comment.empty()) {
      Out << " /* " << Comment << " */ ";
    }
  }
}

void DeclPrinter::VisitTypedefDecl(TypedefDecl *D) {
  Out << "typedef ";
  QualType Ty = D->getTypeSourceInfo()->getType();
  Ty.print(Out, Policy, D->getName(), Indentation);
  prettyPrintAttributes(D);
  printDeclComments(D);
}

void DeclPrinter::VisitEnumDecl(EnumDecl *D) {
  Out << "enum";
  if (D->isScoped()) {
    if (D->isScopedUsingClassTag())
      Out << " class";
    else
      Out << " struct";
  }

  prettyPrintAttributes(D);

  if (D->getDeclName())
    Out << ' ' << D->getDeclName();

  if (D->isFixed())
    Out << " : " << D->getIntegerType().stream(Policy);

  printDeclComments(D);
  if (D->isCompleteDefinition()) {
    Out << " {\n";
    VisitDeclContext(D);
    Indent() << "}";
  }
}

void DeclPrinter::VisitRecordDecl(RecordDecl *D) {
  // Defensive: top-level visits of inline-anon records are skipped in
  // VisitDeclContext, but if one reaches here (e.g. via a group), print
  // the anonymous body rather than the named tag.
  if (RecordDecl *Def = getInlineAnonRecordDef(D->getNameAsString())) {
    printAnonymousRecordDecl(Def);
    return;
  }
  Out << D->getKindName();

  if (D->hasAttr<PackedAttr>())
    Out << ' ';
  prettyPrintAttributes(D);

  if (D->getIdentifier() && !D->isAnonymousStructOrUnion())
    Out << ' ' << *D;

  printDeclComments(D);
  if (D->isCompleteDefinition()) {
    Out << " {\n";
    VisitDeclContext(D);
    Indent() << "}";
  }
}

void DeclPrinter::VisitEnumConstantDecl(EnumConstantDecl *D) {
  Out << *D;
  prettyPrintAttributes(D);
  if (Expr *Init = D->getInitExpr()) {
    Out << " = ";
    Init->printPretty(Out, nullptr, Policy, Indentation, "\n", &Context);
  }
  printDeclComments(D);
}

void DeclPrinter::VisitEmptyDecl(EmptyDecl *D) { prettyPrintAttributes(D); }

void DeclPrinter::VisitFunctionDecl(FunctionDecl *D) {
  if (!D->getDescribedFunctionTemplate() &&
      !D->isFunctionTemplateSpecialization())
    prettyPrintPragmas(D);

  if (!Policy.SuppressSpecifiers) {
    switch (D->getStorageClass()) {
    case SC_None:
      break;
    case SC_Extern:
      Out << "extern ";
      break;
    case SC_Static:
      Out << "static ";
      break;
    case SC_PrivateExtern:
      Out << "__private_extern__ ";
      break;
    case SC_Auto:
    case SC_Register:
      llvm_unreachable("invalid for functions");
    }

    if (D->isInlineSpecified())
      Out << "inline ";
    if (D->isVirtualAsWritten())
      Out << "virtual ";
    if (D->isModulePrivate())
      Out << "__module_private__ ";
    if (D->isConstexprSpecified() && !D->isExplicitlyDefaulted())
      Out << "constexpr ";
    if (D->isConsteval())
      Out << "consteval ";
  }

  PrintingPolicy SubPolicy(Policy);
  SubPolicy.SuppressSpecifiers = false;
  std::string Proto;

  if (Policy.FullyQualifiedName) {
    Proto += D->getQualifiedNameAsString();
  } else {
    llvm::raw_string_ostream OS(Proto);
    if (!Policy.SuppressScope) {
      if (auto NS = D->getQualifier()) {
        NS.print(OS, Policy);
      }
    }
    D->getNameInfo().printName(OS, Policy);
  }

  QualType Ty = D->getType();
  while (const ParenType *PT = dyn_cast<ParenType>(Ty)) {
    Proto = '(' + Proto + ')';
    Ty = PT->getInnerType();
  }

  if (const FunctionType *AFT = Ty->getAs<FunctionType>()) {
    const FunctionProtoType *FT = nullptr;
    if (D->hasWrittenPrototype())
      FT = dyn_cast<FunctionProtoType>(AFT);

    Proto += "(";
    if (FT) {
      llvm::raw_string_ostream POut(Proto);
      DeclPrinter ParamPrinter(POut, SubPolicy, Context, Indentation, MyPolicy,
                               CT);
      ParamPrinter.setInlineAnonRecords(InlineAnonRecords);
      for (unsigned i = 0, e = D->getNumParams(); i != e; ++i) {
        if (i)
          POut << ", ";
        ParamPrinter.VisitParmVarDecl(D->getParamDecl(i));
      }

      // A variadic prototype with no named parameter is ill-formed
      // ISO C (`(...)` alone); print an unprototyped `()` instead.
      if (FT->isVariadic() && D->getNumParams()) {
        POut << ", ...";
      } else if (FT->getNumParams() == 0 && D->getNumParams() == 0 &&
                 !FT->isVariadic() && Policy.UseVoidForZeroParams) {
        // Match TypePrinter's `(void)` spelling for prototyped C functions
        // with zero parameters (ISO C: `()` is an unprototyped declaration).
        POut << "void";
      }
    } else if (D->doesThisDeclarationHaveABody() && !D->hasPrototype()) {
      for (unsigned i = 0, e = D->getNumParams(); i != e; ++i) {
        if (i)
          Proto += ", ";
        Proto += D->getParamDecl(i)->getNameAsString();
      }
    }

    Proto += ")";

    if (FT) {
      if (FT->isConst())
        Proto += " const";
      if (FT->isVolatile())
        Proto += " volatile";
      if (FT->isRestrict())
        Proto += " restrict";

      switch (FT->getRefQualifier()) {
      case RQ_None:
        break;
      case RQ_LValue:
        Proto += " &";
        break;
      case RQ_RValue:
        Proto += " &&";
        break;
      }
    }

    if (FT && FT->hasDynamicExceptionSpec()) {
      Proto += " throw(";
      if (FT->getExceptionSpecType() == EST_MSAny)
        Proto += "...";
      else
        for (unsigned I = 0, N = FT->getNumExceptions(); I != N; ++I) {
          if (I)
            Proto += ", ";

          Proto += FT->getExceptionType(I).getAsString(SubPolicy);
        }
      Proto += ")";
    } else if (FT && isNoexceptExceptionSpec(FT->getExceptionSpecType())) {
      Proto += " noexcept";
      if (isComputedNoexcept(FT->getExceptionSpecType())) {
        Proto += "(";
        llvm::raw_string_ostream EOut(Proto);
        FT->getNoexceptExpr()->printPretty(EOut, nullptr, SubPolicy,
                                           Indentation, "\n", &Context);
        EOut.flush();
        Proto += ")";
      }
    }

    AFT->getReturnType().print(Out, Policy, Proto);
    Proto.clear();

    Out << Proto;

    if (const AssociatedConstraint &TrailingRequiresClause =
            D->getTrailingRequiresClause();
        TrailingRequiresClause) {
      Out << " requires ";
      TrailingRequiresClause.ConstraintExpr->printPretty(
          Out, nullptr, SubPolicy, Indentation, "\n", &Context);
    }
  } else {
    Ty.print(Out, Policy, Proto);
  }

  prettyPrintAttributes(D);
  printDeclComments(D);

  if (D->isPureVirtual())
    Out << " = 0";
  else if (D->isDeletedAsWritten())
    Out << " = delete";
  else if (D->isExplicitlyDefaulted())
    Out << " = default";
  else if (D->doesThisDeclarationHaveABody()) {
    if (!Policy.TerseOutput) {
      if (!D->hasPrototype() && D->getNumParams()) {
        // This is a K&R function definition, so we need to print the
        // parameters.
        Out << '\n';
        DeclPrinter ParamPrinter(Out, SubPolicy, Context, Indentation);
        ParamPrinter.setInlineAnonRecords(InlineAnonRecords);
        Indentation += Policy.Indentation;
        for (unsigned i = 0, e = D->getNumParams(); i != e; ++i) {
          Indent();
          ParamPrinter.VisitParmVarDecl(D->getParamDecl(i));
          Out << ";\n";
        }
        Indentation -= Policy.Indentation;
      }

      if (D->getBody()) {
        InlineDeclStmtHelper Helper(this, Indentation + Policy.Indentation);
        {
          DeclStmtIndentCollector Collector(Indentation, Policy.Indentation);
          Collector.collect(const_cast<Stmt *>(D->getBody()));
          Helper.setIndentMap(Collector.Map);
        }
        StmtPrinter P(Out, &Helper, Policy, Indentation, "\n", &Context,
                      MyPolicy);
        P.PrintControlledStmt(const_cast<Stmt *>(D->getBody()));
      }
    } else {
      if (!Policy.TerseOutput && isa<CXXConstructorDecl>(*D))
        Out << " {}";
    }
  }
}

void DeclPrinter::VisitFieldDecl(FieldDecl *D) {
  // FIXME: add printing of pragma attributes if required.
  if (!Policy.SuppressSpecifiers && D->isMutable())
    Out << "mutable ";
  if (!Policy.SuppressSpecifiers && D->isModulePrivate())
    Out << "__module_private__ ";

  if (CT) {
    if (auto ForcedTy = CT->getForcedFieldTypeString(D)) {
      Out << *ForcedTy << " " << D->getName();
      prettyPrintAttributes(D);
      printDeclComments(D);
      return;
    }
  }

  // B3b: a field whose direct type is an inline-anon record prints the
  // nested anonymous definition, e.g. `union { ... } field_k;`.
  if (RecordDecl *Def =
          getInlineAnonRecordDefForType(D->getType())) {
    printInlineTypeQualifiers(D->getType(), Out);
    printAnonymousRecordDecl(Def);
    Out << " " << D->getName();
  } else {
    Out << D->getASTContext()
               .getUnqualifiedObjCPointerType(D->getType())
               .stream(Policy, D->getName(), Indentation);
  }

  if (D->isBitField()) {
    Out << " : ";
    D->getBitWidth()->printPretty(Out, nullptr, Policy, Indentation, "\n",
                                  &Context);
  }

  Expr *Init = D->getInClassInitializer();
  if (!Policy.SuppressInitializers && Init) {
    if (D->getInClassInitStyle() == ICIS_ListInit)
      Out << " ";
    else
      Out << " = ";
    Init->printPretty(Out, nullptr, Policy, Indentation, "\n", &Context);
  }
  prettyPrintAttributes(D);
  printDeclComments(D);
}

void DeclPrinter::VisitLabelDecl(LabelDecl *D) { Out << *D << ":"; }

void DeclPrinter::VisitVarDecl(VarDecl *D) {
  prettyPrintPragmas(D);

  QualType T =
      D->getTypeSourceInfo()
          ? D->getTypeSourceInfo()->getType()
          : D->getASTContext().getUnqualifiedObjCPointerType(D->getType());

  if (!Policy.SuppressSpecifiers) {
    StorageClass SC = D->getStorageClass();
    if (SC != SC_None)
      Out << VarDecl::getStorageClassSpecifierString(SC) << " ";

    switch (D->getTSCSpec()) {
    case TSCS_unspecified:
      break;
    case TSCS___thread:
      Out << "__thread ";
      break;
    case TSCS__Thread_local:
      Out << "_Thread_local ";
      break;
    case TSCS_thread_local:
      Out << "thread_local ";
      break;
    }

    if (D->isModulePrivate())
      Out << "__module_private__ ";

    if (D->isConstexpr()) {
      Out << "constexpr ";
      T.removeLocalConst();
    }
  }

  // B3b: a non-parameter var whose direct type is an inline-anon record
  // prints the anonymous definition at the declaration, e.g.
  // `struct { ... } notdec_stack_native;` (storage class above is kept).
  bool PrintedInlineAnon = false;
  if (!isa<ParmVarDecl>(D)) {
    if (RecordDecl *Def = getInlineAnonRecordDefForType(T)) {
      printInlineTypeQualifiers(T, Out);
      printAnonymousRecordDecl(Def);
      Out << " " << D->getName();
      PrintedInlineAnon = true;
    }
  }
  if (!PrintedInlineAnon) {
    printDeclType(T, (isa<ParmVarDecl>(D) && Policy.CleanUglifiedParameters &&
                      D->getIdentifier())
                         ? D->getIdentifier()->deuglifiedName()
                         : D->getName());
  }
  Expr *Init = D->getInit();
  if (!Policy.SuppressInitializers && Init) {
    bool ImplicitInit = false;
    if (!ImplicitInit) {
      if ((D->getInitStyle() == VarDecl::CallInit) && !isa<ParenListExpr>(Init))
        Out << "(";
      else if (D->getInitStyle() == VarDecl::CInit) {
        Out << " = ";
      }
      PrintingPolicy SubPolicy(Policy);
      SubPolicy.SuppressSpecifiers = false;
      SubPolicy.IncludeTagDefinition = false;
      // Init->printPretty(Out, nullptr, SubPolicy, Indentation, "\n", &Context);
      InlineDeclStmtHelper Helper(this, Indentation + Policy.Indentation);
      StmtPrinter P(Out, &Helper, SubPolicy, Indentation, "\n", &Context);
      P.Visit(Init);
      if ((D->getInitStyle() == VarDecl::CallInit) && !isa<ParenListExpr>(Init))
        Out << ")";
    }
  }
  prettyPrintAttributes(D);
  printDeclComments(D);
}

void DeclPrinter::VisitParmVarDecl(ParmVarDecl *D) { VisitVarDecl(D); }

} // namespace notdec::llvm2c
