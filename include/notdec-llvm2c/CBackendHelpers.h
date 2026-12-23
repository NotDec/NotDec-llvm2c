#ifndef NOTDEC_LLVMC_C_BACKEND_HELPERS_H
#define NOTDEC_LLVMC_C_BACKEND_HELPERS_H

// C 后端里被多个编译单元共用的小工具。
//
// 这些函数原来都是 `StructuralAnalysis.cpp` 里的 static 辅助函数，拆 TU 后
// CFGBuilder 需要它们，所以显式声明在这里；定义仍留在 `StructuralAnalysis.cpp`
// （或随下一次拆分移动）。只放"没有状态、没有 clang 上下文依赖"的判断/改名类
// 工具，避免这个头变成第二个 StructuralAnalysis.h。

#include <optional>
#include <set>
#include <string>

#include <llvm/ADT/StringRef.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/InstrTypes.h>
#include <llvm/IR/Intrinsics.h>

namespace clang {
class ASTContext;
class FunctionDecl;
}

namespace llvm {
class BasicBlock;
}

namespace notdec::llvm2c {

// entry block 或"只有唯一后继/前驱"的骨架块：alloca 在这里按局部变量处理。
bool isEntryLikeBlock(llvm::BasicBlock &bb);

// 带 HighTypes 时可以忽略的 cast（ptrtoint/inttoptr/bitcast）。
bool canIgnore(llvm::Instruction::CastOps OpCode);

// `{value, overflow}` 形式的 LLVM 溢出 intrinsic：value 半边按普通算术处理，
// overflow 半边用伪造的 helper 调用表达。
std::optional<llvm::Instruction::BinaryOps>
overflowIntrinsicBinaryOp(llvm::Intrinsic::ID ID);
bool isHandledOverflowIntrinsic(const llvm::Function &F);
llvm::StringRef overflowIntrinsicHelperPrefix(llvm::Intrinsic::ID ID);
// 从伪造 helper 名反推类型后缀（`llvm_sadd_is_overflow_i32` -> `i32`）。
std::optional<std::string> overflowHelperTypeSuffix(llvm::StringRef FName);

// 共享变量名：`llvm.dbg` 之类的元数据值没有有意义的 IR 名，用用户可见名兜底。
std::string sharedValueName(llvm::Value &Val);

// 保守的局部临时变量 coalescing / 冗余 copy 清理选项。
//
// ProtectedVarNames 收集交互式 locals[] 覆盖命中的默认名/目标名，以及 IR
// 语义名（IdentifierNamer::SemanticNames）。这些变量在优化中既不会被改名，
// 也不会被合并掉或删除，从而保持 names-applied.json 与输出变量一致。
struct LocalVarCoalescingOptions {
  std::set<std::string> ProtectedVarNames;
  // 单元测试直接构造 AST 时允许任意合法标量/指针局部名参与优化；正常
  // llvm2c 流水线保持 false，只优化自动短名临时变量（vN/pN/sN/fN/bufN）。
  bool AllowAllScalarTemps = false;
};

// 对已渲染完成的 C 函数 AST 做严格保语义的局部临时变量优化：
//   1) 局部变量间无干扰赋值拷贝的 copy propagation 与紧邻 copy 合并；
//   2) 冗余自赋值 / 死赋值与未引用候选 VarDecl 清理；
//   3) 基于 CFG 活跃变量分析 + 干涉图的同精确 QualType 变量复用
//      （先按直接 copy 边做 move coalescing，再做贪心着色）。
// 被取地址变量、数组/结构体聚合缓冲区、参数、语义命名变量与 locals[]
// 覆盖变量不会被合并或删除。
void coalesceLocalVariables(
    clang::ASTContext &Ctx, clang::FunctionDecl *FD,
    const LocalVarCoalescingOptions &Opts = LocalVarCoalescingOptions());

} // namespace notdec::llvm2c

#endif
