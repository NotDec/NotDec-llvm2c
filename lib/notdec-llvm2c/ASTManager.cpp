#include "notdec-llvm2c/ASTManager.h"
#include "ASTPrinter/DeclPrinter.h"
#include <clang/AST/Expr.h>
#include "clang/AST/RecursiveASTVisitor.h"
#include <llvm/Support/Casting.h>
#include <string>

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

void ASTManager::print(DeclPrinter &Printer, bool FilterUnusedDefinitions) {
  // auto &Ctx = FunctionDefinitions->getASTContext();
  std::optional<TypeRefCollector> Collector;
  if (FilterUnusedDefinitions) {
    Collector.emplace();
    Collector->collect(GlobalDefinitions);
    Collector->collect(FunctionDefinitions);
    Collector->collect(FunctionDeclarations);
  }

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
  if (FilterUnusedDefinitions) {
    Printer.VisitDeclContext(TypeDeclarations, false, [&](Decl *D) -> bool {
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
  Printer.VisitTranslationUnitDecl(FunctionDeclarations);
  OS << "// ====== End of Function Declarations ======\n\n";

  OS << "// ====== Type Definitions ======\n";
  if (FilterUnusedDefinitions) {
    Printer.VisitDeclContext(TypeDefinitions, false, [&](Decl *D) -> bool {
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
  Printer.VisitTranslationUnitDecl(GlobalDefinitions);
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
