#ifndef NOTDEC_LLVMC_GEP_LOWERING_H
#define NOTDEC_LLVMC_GEP_LOWERING_H

// GEP 降低：结构化访问（p->field / p[i]）优先，形状对不上就退回字节偏移。
//
// 独立成编译单元的原因：这一段是 C 后端里唯一"同时读 IR 类型和 clang 类型"
// 的代码，和语句发射（CFGBuilder/ExprBuilder）没有共享状态，拆出来后
// StructuralAnalysis.cpp 可以继续按语句/表达式/类型继续拆。
// 依赖方向：这里依赖 ExprBuilder/TypeBuilder；反过来它们只通过 handleGEP
// 这一个入口回调，所以头文件只做前置声明。

#include <llvm/ADT/StringRef.h>

#include <clang/AST/Expr.h>

namespace llvm {
class GEPOperator;
}

namespace notdec::llvm2c {

class ExprBuilder;
class TypeBuilder;

// 把一条 GEP 变成 clang 地址表达式。永远不会返回 nullptr：结构化路径不可用时
// 退回 `(T*)((char*)base + off)`；两条路都失败时记录 error 并返回基地址。
clang::Expr *handleGEP(clang::ASTContext &Ctx, ExprBuilder &EB, TypeBuilder &TB,
                       llvm::GEPOperator &I, llvm::StringRef FunctionName);

} // namespace notdec::llvm2c

#endif
