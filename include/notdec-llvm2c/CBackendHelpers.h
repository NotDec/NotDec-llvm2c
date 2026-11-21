#ifndef NOTDEC_LLVMC_C_BACKEND_HELPERS_H
#define NOTDEC_LLVMC_C_BACKEND_HELPERS_H

// C 后端里被多个编译单元共用的小工具。
//
// 这些函数原来都是 `StructuralAnalysis.cpp` 里的 static 辅助函数，拆 TU 后
// CFGBuilder 需要它们，所以显式声明在这里；定义仍留在 `StructuralAnalysis.cpp`
// （或随下一次拆分移动）。只放"没有状态、没有 clang 上下文依赖"的判断/改名类
// 工具，避免这个头变成第二个 StructuralAnalysis.h。

#include <optional>
#include <string>

#include <llvm/ADT/StringRef.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/InstrTypes.h>
#include <llvm/IR/Intrinsics.h>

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

} // namespace notdec::llvm2c

#endif
