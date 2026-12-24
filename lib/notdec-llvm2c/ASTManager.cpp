#include "notdec-llvm2c/ASTManager.h"
#include "ASTPrinter/DeclPrinter.h"
#include <clang/AST/Expr.h>
#include "clang/AST/RecursiveASTVisitor.h"
#include <clang/AST/Stmt.h>
#include <llvm/Support/Casting.h>
#include <algorithm>
#include <cstdlib>
#include <map>
#include <set>
#include <string>
#include <vector>

namespace notdec::llvm2c {

class TypeRefCollector : public RecursiveASTVisitor<TypeRefCollector> {
public:
  explicit TypeRefCollector() {}

  // 对外接口：传入 TranslationUnitDecl*
  void collect(TranslationUnitDecl *TU) { TraverseDecl(TU); }

  // 最终结果：所有被引用过的 struct/union/typedef 名字
  const std::set<std::string> &getReferencedNames() const { return Referenced; }
  size_t size() { return Referenced.size(); }
  auto count(const std::string &Str) { return Referenced.count(Str); }

  // —— 一类：所有带 QualType 的节点 —— //

  bool VisitValueDecl(ValueDecl *VD) {
    processType(VD->getType());
    return true;
  }

  bool VisitCastExpr(CastExpr *CE) {
    processType(CE->getType());
    return true;
  }

  bool VisitVAArgExpr(VAArgExpr *E) {
    // VAArgExpr 的类型只写在 WrittenTypeInfo 里，TypeLoc 遍历不会走
    // processType；不收集的话 --filter-unused-definitions 会把 va_arg
    // 用到的 struct 类型定义过滤掉。返回 true 继续遍历子表达式。
    processType(E->getType());
    if (auto *TSI = E->getWrittenTypeInfo()) {
      processType(TSI->getType());
    }
    return true;
  }

  bool VisitCompoundLiteralExpr(CompoundLiteralExpr *CLE) {
    processType(CLE->getType());
    return true;
  }

  bool VisitOffsetOfExpr(OffsetOfExpr *OOE) {
    // offsetof(struct S, field) 里，getTypeSourceInfo() 一定 NON-NULL
    if (auto *TSI = OOE->getTypeSourceInfo())
      processType(TSI->getType());
    return true;
  }

  // —— 另一类：定义新类型的节点 —— //

  bool VisitTypedefNameDecl(TypedefNameDecl *TD) {
    // typedef Foo Bar;
    processType(TD->getUnderlyingType());
    // 自身也是一个被引用（别名）！
    Referenced.insert(TD->getNameAsString());
    return true;
  }

  bool VisitRecordDecl(RecordDecl *RD) {
    // struct/union 定义里，成员也可能引用新类型
    for (auto *FD : RD->fields())
      processType(FD->getType());
    return true;
  }

private:
  // ASTContext &Context;
  std::set<std::string> Referenced;

  // 把各种复合类型都拆开
  void processType(QualType QT) {
    if (QT.isNull())
      return;

    if (auto *TT = QT->getAs<TypedefType>()) {
      auto *TD = TT->getDecl();
      auto Ent = Referenced.insert(TD->getNameAsString());
      if (Ent.second) {
        processType(TD->getUnderlyingType());
      }
      return;
    } else if (const auto *TST = QT->getAs<TemplateSpecializationType>()) {
      if (auto *TD = TST->getTemplateName().getAsTemplateDecl()) {
        Referenced.insert(TD->getNameAsString());
      }
      for (const auto &Arg : TST->template_arguments()) {
        if (Arg.getKind() == TemplateArgument::Type) {
          processType(Arg.getAsType());
        }
      }
      return;
    } else if (auto *FT = QT->getAs<FunctionType>()) {
      // 返回值
      processType(FT->getReturnType());
      // 如果是带参数原型的，就一并处理每个参数
      if (auto *FPT = dyn_cast<FunctionProtoType>(FT)) {
        for (auto ParamTy : FPT->param_types())
          processType(ParamTy);
      }
      return;
    } else if (auto *PT = QT->getAs<PointerType>()) {
      processType(PT->getPointeeType());
    } else if (auto *RT = QT->getAs<ReferenceType>()) {
      processType(RT->getPointeeType());
    } else if (auto *AT = QT->getAsArrayTypeUnsafe()) {
      processType(AT->getElementType());
    } else if (auto *RT = QT->getAs<RecordType>()) {
      auto *RD = RT->getDecl();
      auto Ent = Referenced.insert(RD->getNameAsString());
      if (Ent.second) {
        VisitRecordDecl(RD);
      }
    } else if (auto *ET = QT->getAs<EnumType>()) {
      // enum 定义本身不引用 struct/union/typedef 名字（枚举值是整数常量），
      // 只需记录名字以便过滤时保留其定义；匿名 enum 无名可记，安全忽略。
      if (auto *ED = ET->getDecl()) {
        auto Name = ED->getNameAsString();
        if (!Name.empty())
          Referenced.insert(Name);
      }
    } else if (auto *VT = QT->getAs<VectorType>()) {
      // 覆盖 VectorType 与其子类 ExtVectorType，只需递归元素类型。
      processType(VT->getElementType());
    } else if (auto *CT = QT->getAs<ComplexType>()) {
      processType(CT->getElementType());
    } else if (auto *AtomicT = QT->getAs<AtomicType>()) {
      processType(AtomicT->getValueType());
    } else if (QT->getAs<BitIntType>() || QT->getAs<DependentBitIntType>()) {
      // _BitInt(N) 是叶子类型（无内部命名类型），与内置整型同样安全忽略。
      // TypeBuilder/ExprBuilder 会为窄整型片段生成 _BitInt(56) 等类型，
      // 真实 bin2llvm IR（fortune）上此前正是在此类上触发 Unhandled Type。
    } else if (auto *MPT = QT->getAs<MemberPointerType>()) {
      processType(MPT->getPointeeType());
    } else if (auto *BPT = QT->getAs<BlockPointerType>()) {
      processType(BPT->getPointeeType());
    } else if (auto *MT = QT->getAs<MatrixType>()) {
      processType(MT->getElementType());
    } else if (auto *PipeT = QT->getAs<PipeType>()) {
      processType(PipeT->getElementType());
    } else if (auto *DVT = QT->getAs<DependentVectorType>()) {
      processType(DVT->getElementType());
    } else if (auto *DSVT = QT->getAs<DependentSizedExtVectorType>()) {
      processType(DSVT->getElementType());
    } else if (auto *ParenT = dyn_cast<ParenType>(QT.getTypePtr())) {
      // Clang 22 已无独立的 ElaboratedType 节点：elaborated specifier
      // （struct/union/enum/class 前缀）直接记录在 RecordType/EnumType/
      // TypedefType 等 TypeWithKeyword 的 keyword 中，由上面的分支覆盖。
      processType(ParenT->getInnerType());
    } else if (auto *AdjT = dyn_cast<AdjustedType>(QT.getTypePtr())) {
      // AdjustedType 涵盖其子类 DecayedType（数组/函数衰变为指针）。
      // adjusted 是实际使用的指针/函数类型，original 保留衰变/调整前的
      // 写法（如数组元素、typedef 名），两者都可能引用命名类型，需都处理；
      // 相等时只处理一次，避免无谓重复与自递归。
      processType(AdjT->getAdjustedType());
      if (AdjT->getOriginalType() != AdjT->getAdjustedType())
        processType(AdjT->getOriginalType());
    } else if (auto *AttrT = QT->getAs<AttributedType>()) {
      // modified 是书写时的类型（可能含 typedef 名），equivalent 是等价的
      // 脱糖类型（如 vector_size 对应的 VectorType），两者都可能引用命名
      // 类型；相等时只处理一次。
      processType(AttrT->getModifiedType());
      if (AttrT->getEquivalentType() != AttrT->getModifiedType())
        processType(AttrT->getEquivalentType());
    } else if (auto *BoundsT = QT->getAs<BoundsAttributedType>()) {
      // 涵盖 CountAttributedType 等带界属性的糖衣类型，脱糖到被包裹类型。
      processType(BoundsT->desugar());
    } else if (auto *BTFT = QT->getAs<BTFTagAttributedType>()) {
      processType(BTFT->getWrappedType());
    } else if (auto *MQT = QT->getAs<MacroQualifiedType>()) {
      processType(MQT->getUnderlyingType());
    } else if (auto *UsingT = QT->getAs<UsingType>()) {
      processType(UsingT->desugar());
    } else if (QT->isBuiltinType() || QT->isVoidType()) {
      // do nothing
    } else {
      // 通用兜底：其余糖衣类型（如 typeof/decltype/auto/subst 展开结果等）
      // 在 Clang 22 中没有基类统一的 desugar() 入口，其规范类型即脱糖后的
      // 结构类型，递归处理规范类型；规范类型与自身相同则不是糖衣。
      bool HandledAsSugar = false;
      QualType Canonical = QT.getCanonicalType();
      if (Canonical != QT) {
        processType(Canonical);
        HandledAsSugar = true;
      }
      if (!HandledAsSugar) {
        // 非糖衣且无上文分支覆盖的类型才是真正未处理的合法类型，保留
        // 日志（打印类名与类型串便于定位）与断言，避免静默丢引用。
        llvm::errs() << "TypeRefCollector::processType Unhandled QualType, class="
                     << QT->getTypeClassName() << " canonicalClass="
                     << QT.getCanonicalType()->getTypeClassName() << " type=";
        QT.dump();
        llvm::errs() << "\n";
        assert(false && "Unhandled Type!");
      }
    }
  }
};

// B3b strict single-use analysis for anonymous-record inlining.
//
// Counts every *printed* occurrence of a RecordType in the whole TU:
// VarDecl/ParmVarDecl/FieldDecl types, FunctionDecl types including both
// the return type and parameter types, TypedefDecl underlying types, and
// the written/result types of casts and other exprs whose type is actually
// printed (explicit casts, compound literals, sizeof/alignof with a type
// argument, va_arg, offsetof, _Generic associations). ImplicitCastExpr
// types are not printed (StmtPrinter forwards to the subexpression), and
// subexpression result types (DeclRefExpr, `&x`, member accesses) are not
// printed either, so they are deliberately not counted: e.g. the many
// `(char *)&notdec_stack_native` occurrences do not mention the tag.
// FunctionDecl parameter types must be counted explicitly (both through
// D->getType() and D->parameters()) because the synthesized AST passes
// TypeSourceInfo = nullptr to FunctionDecl::Create, so Clang 22's
// RecursiveASTVisitor skips D->parameters() when shouldVisitImplicitCode()
// is false. VisitValueDecl also deliberately skips FunctionDecl.
// Any record occurring inside a counted type (pointee, array element,
// function arg, ...) increments its count. A record is eligible only
// when its total count is exactly 1 and that occurrence is the direct
// value type of a non-parameter VarDecl (or, recursively, of a FieldDecl
// in an already-inlined parent), it has a complete definition, no
// TypedefDecl points at it, its auto-generated name matches
// struct_<n>/union_<n>/Us_<n>, and its field-type graph cannot reach
// itself. Anything unhandled disables inlining entirely (soundness).
enum class RecordHostKind { Other, Var, Field };

struct RecordUseInfo {
  unsigned Count = 0;
  RecordHostKind Host = RecordHostKind::Other;
  const Decl *HostDecl = nullptr;
  std::string ParentRecordName;
};

class RecordUseCounter : public RecursiveASTVisitor<RecordUseCounter> {
public:
  std::map<std::string, RecordUseInfo> Uses;
  std::set<std::string> TypedefTargets;
  bool UnhandledType = false;

  void collect(TranslationUnitDecl *TU) { TraverseDecl(TU); }

  // -- stmt stack, to classify local VarDecl hosts --
  struct StmtGuard {
    RecordUseCounter &Self;
    StmtGuard(RecordUseCounter &S, const Stmt *St) : Self(S) {
      Self.StmtStack.push_back(St);
    }
    ~StmtGuard() { Self.StmtStack.pop_back(); }
  };
#define B3B_TRAVERSE_STMT(Name, Type)                                          \
  bool Traverse##Name(Type *S) {                                               \
    StmtGuard Guard(*this, S);                                                 \
    return RecursiveASTVisitor::Traverse##Name(S);                             \
  }
  B3B_TRAVERSE_STMT(CompoundStmt, CompoundStmt)
  B3B_TRAVERSE_STMT(DeclStmt, DeclStmt)
  B3B_TRAVERSE_STMT(IfStmt, IfStmt)
  B3B_TRAVERSE_STMT(ForStmt, ForStmt)
  B3B_TRAVERSE_STMT(WhileStmt, WhileStmt)
  B3B_TRAVERSE_STMT(DoStmt, DoStmt)
  B3B_TRAVERSE_STMT(SwitchStmt, SwitchStmt)
  B3B_TRAVERSE_STMT(CaseStmt, CaseStmt)
  B3B_TRAVERSE_STMT(DefaultStmt, DefaultStmt)
  B3B_TRAVERSE_STMT(LabelStmt, LabelStmt)
  B3B_TRAVERSE_STMT(CXXForRangeStmt, CXXForRangeStmt)
  B3B_TRAVERSE_STMT(CXXCatchStmt, CXXCatchStmt)
  B3B_TRAVERSE_STMT(StmtExpr, StmtExpr)
#undef B3B_TRAVERSE_STMT

  // -- counted (printed) type positions --
  bool VisitValueDecl(ValueDecl *VD) {
    if (isa<FunctionDecl>(VD))
      return true; // handled by VisitFunctionDecl (return type only)
    if (auto *PV = dyn_cast<ParmVarDecl>(VD)) {
      countType(PV->getType(), RecordHostKind::Other, nullptr, false);
    } else if (auto *FD = dyn_cast<FieldDecl>(VD)) {
      countType(FD->getType(), RecordHostKind::Field, FD, true);
    } else if (auto *V = dyn_cast<VarDecl>(VD)) {
      RecordHostKind HK = isVarHostEligible(V) ? RecordHostKind::Var
                                               : RecordHostKind::Other;
      countType(V->getType(), HK, V, HK == RecordHostKind::Var);
    } else {
      countType(VD->getType(), RecordHostKind::Other, nullptr, false);
    }
    return true;
  }

  bool VisitFunctionDecl(FunctionDecl *D) {
    // Count the full function type (return type + FunctionProtoType
    // param_types) as well as each ParmVarDecl type explicitly, since
    // synthesized FunctionDecls have null TypeSourceInfo and the default
    // RecursiveASTVisitor traversal does not visit their parameters.
    countType(D->getType(), RecordHostKind::Other, nullptr, false);
    for (const ParmVarDecl *PV : D->parameters())
      if (PV)
        countType(PV->getType(), RecordHostKind::Other, nullptr, false);
    // Exception specifier types are also printed by VisitFunctionDecl.
    if (auto *FPT = dyn_cast<FunctionProtoType>(D->getType()))
      for (unsigned i = 0, e = FPT->getNumExceptions(); i < e; ++i)
        countType(FPT->getExceptionType(i), RecordHostKind::Other, nullptr,
                  false);
    return true;
  }

  bool VisitTypedefNameDecl(TypedefNameDecl *TD) {
    countType(TD->getUnderlyingType(), RecordHostKind::Other, nullptr,
              false);
    collectRecordNames(TD->getUnderlyingType(), TypedefTargets);
    return true;
  }

  bool VisitExplicitCastExpr(ExplicitCastExpr *E) {
    countType(E->getTypeAsWritten(), RecordHostKind::Other, nullptr, false);
    return true;
  }

  bool VisitCompoundLiteralExpr(CompoundLiteralExpr *E) {
    countType(E->getType(), RecordHostKind::Other, nullptr, false);
    return true;
  }

  bool VisitUnaryExprOrTypeTraitExpr(UnaryExprOrTypeTraitExpr *E) {
    if (E->isArgumentType())
      countType(E->getArgumentType(), RecordHostKind::Other, nullptr, false);
    return true;
  }

  bool VisitVAArgExpr(VAArgExpr *E) {
    countType(E->getType(), RecordHostKind::Other, nullptr, false);
    if (auto *TSI = E->getWrittenTypeInfo())
      countType(TSI->getType(), RecordHostKind::Other, nullptr, false);
    return true;
  }

  bool VisitOffsetOfExpr(OffsetOfExpr *E) {
    if (auto *TSI = E->getTypeSourceInfo())
      countType(TSI->getType(), RecordHostKind::Other, nullptr, false);
    return true;
  }

  bool VisitGenericSelectionExpr(GenericSelectionExpr *E) {
    for (const auto &Assoc : E->associations())
      if (!Assoc.getType().isNull())
        countType(Assoc.getType(), RecordHostKind::Other, nullptr, false);
    return true;
  }

  bool VisitCXXTemporaryObjectExpr(CXXTemporaryObjectExpr *E) {
    countType(E->getType(), RecordHostKind::Other, nullptr, false);
    return true;
  }

  bool VisitCXXScalarValueInitExpr(CXXScalarValueInitExpr *E) {
    if (auto *TSI = E->getTypeSourceInfo())
      countType(TSI->getType(), RecordHostKind::Other, nullptr, false);
    else
      countType(E->getType(), RecordHostKind::Other, nullptr, false);
    return true;
  }

  // -- type decomposition helpers (counting + name collection share the
  //    same branch structure as TypeRefCollector::processType) --
  void collectRecordNames(QualType QT, std::set<std::string> &Out,
                          unsigned Depth = 0) {
    if (QT.isNull())
      return;
    if (Depth > 128) {
      UnhandledType = true;
      return;
    }
    const Type *T = QT.getTypePtr();
    auto Rec = [&](QualType Inner) {
      collectRecordNames(Inner, Out, Depth + 1);
    };
    if (auto *RT = dyn_cast<RecordType>(T)) {
      std::string Name = RT->getDecl()->getNameAsString();
      if (!Name.empty())
        Out.insert(Name);
    } else if (auto *TT = dyn_cast<TypedefType>(T)) {
      Rec(TT->getDecl()->getUnderlyingType());
    } else if (auto *TST = dyn_cast<TemplateSpecializationType>(T)) {
      for (const auto &Arg : TST->template_arguments())
        if (Arg.getKind() == TemplateArgument::Type)
          Rec(Arg.getAsType());
    } else if (auto *FT = dyn_cast<FunctionType>(T)) {
      Rec(FT->getReturnType());
      if (auto *FPT = dyn_cast<FunctionProtoType>(T))
        for (auto ParamTy : FPT->param_types())
          Rec(ParamTy);
    } else if (auto *PT = dyn_cast<PointerType>(T)) {
      Rec(PT->getPointeeType());
    } else if (auto *RT2 = dyn_cast<ReferenceType>(T)) {
      Rec(RT2->getPointeeType());
    } else if (auto *AT = dyn_cast<ArrayType>(T)) {
      Rec(AT->getElementType());
    } else if (auto *VT = dyn_cast<VectorType>(T)) {
      Rec(VT->getElementType());
    } else if (auto *CT = dyn_cast<ComplexType>(T)) {
      Rec(CT->getElementType());
    } else if (auto *AtT = dyn_cast<AtomicType>(T)) {
      Rec(AtT->getValueType());
    } else if (auto *MPT = dyn_cast<MemberPointerType>(T)) {
      Rec(MPT->getPointeeType());
    } else if (auto *BPT = dyn_cast<BlockPointerType>(T)) {
      Rec(BPT->getPointeeType());
    } else if (auto *MT = dyn_cast<MatrixType>(T)) {
      Rec(MT->getElementType());
    } else if (auto *PiT = dyn_cast<PipeType>(T)) {
      Rec(PiT->getElementType());
    } else if (auto *DVT = dyn_cast<DependentVectorType>(T)) {
      Rec(DVT->getElementType());
    } else if (auto *DSVT = dyn_cast<DependentSizedExtVectorType>(T)) {
      Rec(DSVT->getElementType());
    } else if (auto *PaT = dyn_cast<ParenType>(T)) {
      Rec(PaT->getInnerType());
    } else if (auto *AdT = dyn_cast<AdjustedType>(T)) {
      Rec(AdT->getAdjustedType());
      if (AdT->getOriginalType() != AdT->getAdjustedType())
        Rec(AdT->getOriginalType());
    } else if (auto *At2 = dyn_cast<AttributedType>(T)) {
      Rec(At2->getModifiedType());
      if (At2->getEquivalentType() != At2->getModifiedType())
        Rec(At2->getEquivalentType());
    } else if (auto *BoT = dyn_cast<BoundsAttributedType>(T)) {
      Rec(BoT->desugar());
    } else if (auto *BTFT = dyn_cast<BTFTagAttributedType>(T)) {
      Rec(BTFT->getWrappedType());
    } else if (auto *MQT = dyn_cast<MacroQualifiedType>(T)) {
      Rec(MQT->getUnderlyingType());
    } else if (auto *UsT = dyn_cast<UsingType>(T)) {
      Rec(UsT->desugar());
    } else if (QT->isBuiltinType() || QT->isVoidType() ||
               dyn_cast<EnumType>(T) || dyn_cast<BitIntType>(T) ||
               dyn_cast<DependentBitIntType>(T)) {
      return;
    } else {
      QualType Canon = QT.getCanonicalType();
      if (Canon != QT)
        Rec(Canon);
      else
        UnhandledType = true;
    }
  }

private:
  SmallVector<const Stmt *, 16> StmtStack;

  // A local VarDecl is an eligible inline host only when its DeclStmt is
  // printed through StmtPrinter::VisitDeclStmt (which DeclPrinter can
  // intercept): a plain DeclStmt child (compound/then/case/label/...),
  // never a for/if/while/switch init or condition DeclStmt (those bypass
  // VisitDeclStmt). TU-level vars are printed by DeclPrinter directly.
  bool isVarHostEligible(VarDecl *VD) {
    if (isa<ParmVarDecl>(VD))
      return false;
    DeclContext *DC = VD->getDeclContext();
    if (DC != nullptr && isa<TranslationUnitDecl>(DC))
      return true;
    int Idx = -1;
    for (int i = static_cast<int>(StmtStack.size()) - 1; i >= 0; --i)
      if (isa<DeclStmt>(StmtStack[i])) {
        Idx = i;
        break;
      }
    if (Idx <= 0)
      return false;
    const Stmt *DS = StmtStack[Idx];
    const Stmt *Parent = StmtStack[Idx - 1];
    if (isa<CompoundStmt>(Parent))
      return true;
    if (auto *If = dyn_cast<IfStmt>(Parent))
      return If->getInit() != DS && If->getConditionVariableDeclStmt() != DS;
    if (auto *For = dyn_cast<ForStmt>(Parent))
      return For->getInit() != DS;
    if (auto *While = dyn_cast<WhileStmt>(Parent))
      return While->getConditionVariableDeclStmt() != DS;
    if (auto *Sw = dyn_cast<SwitchStmt>(Parent))
      return Sw->getInit() != DS && Sw->getConditionVariableDeclStmt() != DS;
    if (isa<CXXForRangeStmt>(Parent) || isa<CXXCatchStmt>(Parent))
      return false;
    return true;
  }

  void recordUse(RecordDecl *RD, RecordHostKind Host, const Decl *HostDecl,
                 bool DirectHope) {
    std::string Name = RD->getNameAsString();
    if (Name.empty())
      return;
    RecordUseInfo &Info = Uses[Name];
    bool First = Info.Count == 0;
    ++Info.Count;
    if (First && DirectHope && Host != RecordHostKind::Other) {
      Info.Host = Host;
      Info.HostDecl = HostDecl;
      if (Host == RecordHostKind::Field) {
        if (auto *FD = dyn_cast<FieldDecl>(HostDecl))
          if (auto *Parent = dyn_cast<RecordDecl>(FD->getDeclContext()))
            Info.ParentRecordName = Parent->getNameAsString();
      }
    }
  }

  void countType(QualType QT, RecordHostKind Host, const Decl *HostDecl,
                 bool DirectHope, unsigned Depth = 0) {
    if (QT.isNull())
      return;
    if (Depth > 128) {
      UnhandledType = true;
      return;
    }
    const Type *T = QT.getTypePtr();
    auto RecOther = [&](QualType Inner) {
      countType(Inner, RecordHostKind::Other, nullptr, false, Depth + 1);
    };
    auto RecKeep = [&](QualType Inner) {
      countType(Inner, Host, HostDecl, DirectHope, Depth + 1);
    };
    if (auto *RT = dyn_cast<RecordType>(T)) {
      recordUse(RT->getDecl(), Host, HostDecl, DirectHope);
    } else if (auto *TT = dyn_cast<TypedefType>(T)) {
      RecOther(TT->getDecl()->getUnderlyingType());
    } else if (auto *TST = dyn_cast<TemplateSpecializationType>(T)) {
      for (const auto &Arg : TST->template_arguments())
        if (Arg.getKind() == TemplateArgument::Type)
          RecOther(Arg.getAsType());
    } else if (auto *FT = dyn_cast<FunctionType>(T)) {
      RecOther(FT->getReturnType());
      if (auto *FPT = dyn_cast<FunctionProtoType>(T))
        for (auto ParamTy : FPT->param_types())
          RecOther(ParamTy);
    } else if (auto *PT = dyn_cast<PointerType>(T)) {
      RecOther(PT->getPointeeType());
    } else if (auto *RT2 = dyn_cast<ReferenceType>(T)) {
      RecOther(RT2->getPointeeType());
    } else if (auto *AT = dyn_cast<ArrayType>(T)) {
      RecOther(AT->getElementType());
    } else if (auto *VT = dyn_cast<VectorType>(T)) {
      RecOther(VT->getElementType());
    } else if (auto *CT = dyn_cast<ComplexType>(T)) {
      RecOther(CT->getElementType());
    } else if (auto *AtT = dyn_cast<AtomicType>(T)) {
      RecOther(AtT->getValueType());
    } else if (auto *MPT = dyn_cast<MemberPointerType>(T)) {
      RecOther(MPT->getPointeeType());
    } else if (auto *BPT = dyn_cast<BlockPointerType>(T)) {
      RecOther(BPT->getPointeeType());
    } else if (auto *MT = dyn_cast<MatrixType>(T)) {
      RecOther(MT->getElementType());
    } else if (auto *PiT = dyn_cast<PipeType>(T)) {
      RecOther(PiT->getElementType());
    } else if (auto *DVT = dyn_cast<DependentVectorType>(T)) {
      RecOther(DVT->getElementType());
    } else if (auto *DSVT = dyn_cast<DependentSizedExtVectorType>(T)) {
      RecOther(DSVT->getElementType());
    } else if (auto *PaT = dyn_cast<ParenType>(T)) {
      RecKeep(PaT->getInnerType());
    } else if (auto *AdT = dyn_cast<AdjustedType>(T)) {
      RecKeep(AdT->getAdjustedType());
      if (AdT->getOriginalType() != AdT->getAdjustedType())
        RecOther(AdT->getOriginalType());
    } else if (auto *At2 = dyn_cast<AttributedType>(T)) {
      RecKeep(At2->getModifiedType());
      if (At2->getEquivalentType() != At2->getModifiedType())
        RecOther(At2->getEquivalentType());
    } else if (auto *BoT = dyn_cast<BoundsAttributedType>(T)) {
      RecKeep(BoT->desugar());
    } else if (auto *BTFT = dyn_cast<BTFTagAttributedType>(T)) {
      RecKeep(BTFT->getWrappedType());
    } else if (auto *MQT = dyn_cast<MacroQualifiedType>(T)) {
      RecKeep(MQT->getUnderlyingType());
    } else if (auto *UsT = dyn_cast<UsingType>(T)) {
      RecOther(UsT->desugar());
    } else if (QT->isBuiltinType() || QT->isVoidType() ||
               dyn_cast<EnumType>(T) || dyn_cast<BitIntType>(T) ||
               dyn_cast<DependentBitIntType>(T)) {
      return;
    } else {
      QualType Canon = QT.getCanonicalType();
      if (Canon != QT)
        RecOther(Canon);
      else
        UnhandledType = true;
    }
  }
};

// Named stack-frame records are the one exception to auto-anonymity: after
// the interactive pipeline renames a single-use local frame struct (e.g.
// `struct_123` -> `main_stack_frame`), it must keep its inline rendering
// instead of promoting the whole nested record tree to top-level c_decls.
// The heuristic is deliberately narrow: the record must already satisfy all
// strict single-use safety conditions, be the direct non-pointer value type
// of a local non-static variable inside a function body, and carry a clear
// stack-frame provenance: the host VarDecl was explicitly marked as coming
// from an LLVM stack-frame alloca (%notdec_stack* / %frame* / %stack), or as a
// pure-AST fallback the record itself is explicitly named `stack_frame` /
// `*_stack_frame`. Variable names are never guessed: an ordinary
// `struct FILEDESC frame;` must keep its top-level definition.
static bool isNamedStackFrameInlineRecord(clang::RecordDecl *RD,
                                          const RecordUseInfo &Info,
                                          const ASTManager &AM) {
  if (Info.Host != RecordHostKind::Var || Info.HostDecl == nullptr)
    return false;
  auto *VD = llvm::dyn_cast<VarDecl>(Info.HostDecl);
  if (VD == nullptr || isa<ParmVarDecl>(VD))
    return false;
  // Local non-static variable in a function body (not a global/TU var).
  if (!isa<FunctionDecl>(VD->getDeclContext()) || !VD->hasLocalStorage())
    return false;
  // Direct non-pointer value type: reject pointer/array/typedef wrappers.
  RecordDecl *Direct = getDirectRecordDecl(VD->getType());
  if (Direct == nullptr ||
      Direct->getNameAsString() != RD->getNameAsString())
    return false;
  if (AM.isStackFrameVarDecl(VD))
    return true;
  llvm::StringRef RecName(RD->getName());
  return RecName == "stack_frame" || RecName.ends_with("_stack_frame");
}

void ASTManager::print(DeclPrinter &Printer, bool FilterUnusedDefinitions) {
  // auto &Ctx = FunctionDefinitions->getASTContext();
  std::optional<TypeRefCollector> Collector;
  if (FilterUnusedDefinitions) {
    Collector.emplace();
    Collector->collect(GlobalDefinitions);
    Collector->collect(FunctionDefinitions);
    Collector->collect(FunctionDeclarations);
  }

  // B3b: compute the inline-anon record set (see RecordUseCounter).
  // NOTDEC_DISABLE_ANON_INLINE_STRUCT=1 restores named top-level output.
  std::map<std::string, clang::RecordDecl *> InlineAnonRecords;
  {
    const char *DisableEnv =
        std::getenv("NOTDEC_DISABLE_ANON_INLINE_STRUCT");
    bool Disabled = DisableEnv != nullptr && DisableEnv[0] != '\0' &&
                    DisableEnv[0] != '0';
    if (!Disabled) {
      RecordUseCounter Counter;
      Counter.collect(GlobalDefinitions);
      Counter.collect(FunctionDefinitions);
      Counter.collect(FunctionDeclarations);
      Counter.collect(TypeDefinitions);
      // GlobalDeclarations clones (previous decls of globals) are also
      // printed, so a use there must veto inlining just like any other.
      Counter.collect(GlobalDeclarations);
      // Complete definitions by name (TypeDefinitions wins over
      // GlobalDefinitions, which holds TypeBuilder/memory records).
      std::map<std::string, clang::RecordDecl *> DefByName;
      auto ScanDefs = [&](TranslationUnitDecl *TU) {
        for (Decl *D : TU->decls())
          if (auto *RD = llvm::dyn_cast<clang::RecordDecl>(D))
            if (RD->isCompleteDefinition() && !RD->getName().empty())
              DefByName.emplace(RD->getNameAsString(), RD);
      };
      ScanDefs(TypeDefinitions);
      ScanDefs(GlobalDefinitions);
      // TypedefDecls live in TypeDeclarations; collect their targets.
      for (Decl *D : TypeDeclarations->decls())
        if (auto *TD = llvm::dyn_cast<clang::TypedefNameDecl>(D))
          Counter.collectRecordNames(TD->getUnderlyingType(),
                                     Counter.TypedefTargets);
      // Field-type graph for the non-recursion condition.
      std::map<std::string, std::set<std::string>> Edges;
      for (auto &Ent : DefByName) {
        std::set<std::string> Targets;
        for (auto *FD : Ent.second->fields()) {
          Counter.collectRecordNames(FD->getType(), Targets);
          if (auto Forced = Printer.getForcedFieldTypeString(FD)) {
            auto Pos = Forced->rfind(' ');
            if (Pos != std::string::npos)
              Targets.insert(Forced->substr(Pos + 1));
          }
        }
        Edges[Ent.first] = Targets;
      }
      if (Counter.UnhandledType) {
        llvm::errs() << "[B3b] unhandled type in use counting; "
                        "anonymous-struct inlining disabled\n";
      } else {
        auto ReachesSelf = [&](const std::string &Start) {
          std::set<std::string> Visited;
          std::vector<std::string> Work;
          auto It = Edges.find(Start);
          if (It != Edges.end())
            for (auto &N : It->second)
              Work.push_back(N);
          while (!Work.empty()) {
            std::string Cur = Work.back();
            Work.pop_back();
            if (Cur == Start)
              return true;
            if (!Visited.insert(Cur).second)
              continue;
            auto It2 = Edges.find(Cur);
            if (It2 != Edges.end())
              for (auto &N : It2->second)
                Work.push_back(N);
          }
          return false;
        };
        std::map<std::string, std::string> FieldParent;
        for (auto &Ent : DefByName) {
          const std::string &Name = Ent.first;
          const bool AutoAnon = isAutoAnonRecordName(Name);
          if (!AutoAnon) {
            // Named records are only eligible as semantic stack-frame locals;
            // nested named records are not propagated through FieldParent.
            auto It = Counter.Uses.find(Name);
            if (It == Counter.Uses.end() ||
                !isNamedStackFrameInlineRecord(Ent.second, It->second, *this))
              continue;
          }
          if (Counter.TypedefTargets.count(Name) != 0)
            continue;
          auto It = Counter.Uses.find(Name);
          if (It == Counter.Uses.end() || It->second.Count != 1)
            continue;
          if (ReachesSelf(Name))
            continue;
          if (It->second.Host == RecordHostKind::Var)
            InlineAnonRecords[Name] = Ent.second;
          else if (AutoAnon &&
                   It->second.Host == RecordHostKind::Field)
            FieldParent[Name] = It->second.ParentRecordName;
        }
        bool Changed = true;
        while (Changed) {
          Changed = false;
          for (auto &Ent : FieldParent) {
            if (InlineAnonRecords.count(Ent.first) == 0 &&
                InlineAnonRecords.count(Ent.second) != 0) {
              InlineAnonRecords[Ent.first] = DefByName[Ent.first];
              Changed = true;
            }
          }
        }
      }
    }
  }
  Printer.setInlineAnonRecords(InlineAnonRecords);
  const bool HasInline = !InlineAnonRecords.empty();
  auto IsInlineAnon = [&](Decl *D) -> bool {
    if (auto *RD = llvm::dyn_cast<clang::RecordDecl>(D))
      return InlineAnonRecords.count(RD->getNameAsString()) != 0;
    return false;
  };

  // // 处理类型内引用其他类型的情况，递归访问类型
  // auto Size = Collector.size();
  // std::set<std::string> Visited;
  // do {
  //   Size = Collector.size();
  //   for (auto &Str : Collector.getReferencedNames()) {
  //     if (Visited.count(Str)) {
  //       continue;
  //     }
  //     Visited.insert(Str);
  //     if (auto Decl = getNamedDecl(Str.c_str())) {
  //       Collector.VisitDecl(Decl);
  //     }
  //   }
  // } while (Collector.size() > Size);

  // 根据引用情况打印

  OS << "#include <stdbool.h>\n\n";

  OS << "// ====== Type Declarations ======\n";
  if (FilterUnusedDefinitions || HasInline) {
    Printer.VisitDeclContext(TypeDeclarations, false, [&](Decl *D) -> bool {
      if (IsInlineAnon(D))
        return false;
      if (!FilterUnusedDefinitions)
        return true;
      if (auto ND = llvm::dyn_cast<NamedDecl>(D)) {
        return Collector->count(ND->getNameAsString()) != 0;
      }
      return false;
    });
  } else {
    Printer.VisitTranslationUnitDecl(TypeDeclarations);
  }
  OS << "// ====== End of Type Declarations ======\n\n";

  OS << "// ====== Function Declarations ======\n";
  Printer.VisitDeclContext(FunctionDeclarations, false, [](Decl *D) -> bool {
    if (auto *FD = llvm::dyn_cast<clang::FunctionDecl>(D)) {
      // 伪保活调用已被 CFGBuilder 跳过，不再发出外部前置声明。
      llvm::StringRef Name = FD->getName();
      if (Name == "notdec_register_native_frame_keep" ||
          Name == "notdec.register.native_frame.keep") {
        return false;
      }
    }
    return true;
  });
  OS << "// ====== End of Function Declarations ======\n\n";

  OS << "// ====== Type Definitions ======\n";
  if (FilterUnusedDefinitions || HasInline) {
    Printer.VisitDeclContext(TypeDefinitions, false, [&](Decl *D) -> bool {
      if (IsInlineAnon(D))
        return false;
      if (!FilterUnusedDefinitions)
        return true;
      if (auto ND = llvm::dyn_cast<NamedDecl>(D)) {
        return Collector->count(ND->getNameAsString()) != 0;
      }
      return false;
    });
  } else {
    Printer.VisitTranslationUnitDecl(TypeDefinitions);
  }
  OS << "// ====== End of Type Definitions ======\n\n";

  OS << "// ====== Global Declarations ======\n";
  Printer.VisitTranslationUnitDecl(GlobalDeclarations);
  OS << "// ====== End of Global Declarations ======\n\n";

  OS << "// ====== Global Definitions ======\n";
  if (HasInline) {
    Printer.VisitDeclContext(GlobalDefinitions, false,
                             [&](Decl *D) -> bool {
                               return !IsInlineAnon(D);
                             });
  } else {
    Printer.VisitTranslationUnitDecl(GlobalDefinitions);
  }
  OS << "// ====== End of Global Definitions ======\n\n";

  OS << "// ====== Function Definitions ======\n";
  Printer.VisitTranslationUnitDecl(FunctionDefinitions);
  OS << "// ====== End of Function Definitions ======\n\n";
}

clang::NamedDecl *ASTManager::getNamedDecl(const char *Name) {
  for (auto *Decl : TypeDefinitions->decls()) {
    if (auto ND = llvm::dyn_cast<NamedDecl>(Decl)) {
      if (ND->getDeclName().getAsString() == Name) {
        return ND;
      }
    }
  }
  return nullptr;
}

clang::FunctionDecl *ASTManager::getFuncDeclaration(const char *Name) {
  for (auto *Decl : FunctionDeclarations->decls()) {
    if (auto *FuncDecl = Decl->getAsFunction()) {
      if (FuncDecl->getName() == Name) {
        return FuncDecl;
      }
    }
  }
  return nullptr;
}
} // namespace notdec::llvm2c
