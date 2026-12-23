/// The main interface headers

#ifndef _NOTDEC_BACKEND_INTERFACE_H_
#define _NOTDEC_BACKEND_INTERFACE_H_

#include <memory>
#include <map>
#include <string>
#include <vector>

#include <llvm/IR/Module.h>
#include <llvm/IR/PassManager.h>
#include <llvm/Support/raw_ostream.h>

#include "notdec-backends/Core/CodegenDiagnostics.h"
#include "notdec-backends/Core/HTypeResult.h"

namespace notdec::llvm2c {

enum class SAILRDefaultRewriteMode {
  SyntheticGoto,
  SyntheticForwarder,
};

enum class SAILRDephicationMode {
  LegacyDemoteSSA,
  AngrSharedDephication,
};

inline SAILRDefaultRewriteMode
normalizeSAILRDefaultRewriteMode(bool UseSyntheticForwarder,
                                 SAILRDefaultRewriteMode SelectedMode) {
  return UseSyntheticForwarder ? SAILRDefaultRewriteMode::SyntheticForwarder
                               : SelectedMode;
}

// 一次函数级局部名覆盖的解析结果。llvm2c 在每次命中映射键时记录一条（声明
// 与定义对同一默认名的重复命中由上层或本结构去重）；上层据此把成功项写入
// names-applied.json 的 applied，把冲突拒绝/未命中项写成诊断。
struct LocalNameOverrideEvent {
  std::string Function;
  std::string DefaultName;
  std::string TargetName;
  bool Applied = false;
  std::string Reason;
};

struct Options {
  bool noDemoteSSA = false;
  bool enableColor = false;
  bool filterUnusedDefinitions = false;
  SAILRDephicationMode sailrDephicationMode =
      SAILRDephicationMode::LegacyDemoteSSA;
  SAILRDefaultRewriteMode sailrDefaultRewriteMode =
      SAILRDefaultRewriteMode::SyntheticGoto;
  std::string structurer;
  std::string workDir;
  // Optional path to structuring.json interactive Skeleton overrides.
  std::string StructuringConfigPath;
  // 空表示不写诊断文件。交互式工作流把它指到 out/ 下的 JSON。
  std::string diagnosticsPath;
  // structuring.json 的 functions 键仍可能使用 names.json 重命名前的 IR
  // 函数名。键为 llvm2c 实际看到的函数名，值为对应的原始 IR 函数名列表；
  // StructuringDriver 按当前函数名查表时同时考虑这些别名。
  std::map<std::string, std::vector<std::string>>
      structuring_function_aliases;
  // GEP 规范化：把 IR 层无法表达"可读访问"的 GEP 折叠成 gep i8 + 字节偏移。
  // 关掉只用于 A/B 对比，后端本身两条路径都支持。
  bool canonicalizeGEP = true;
  // strict=true 保留旧的 abort/assert 语义：不支持的构造直接中断，用于回归
  // 测试确认降级路径没有掩盖新问题。默认 best-effort：降级 + 诊断。
  bool strict = false;
  // 调试开关：保留 IR 原始变量/参数名，关闭短名规范化。
  bool preserve_ir_names = false;
  // 函数作用域 C 局部变量/形参重命名：函数名 -> {默认生成 C 名 -> 目标 C 名}。
  // 空 map 时行为与未引入本功能前完全一致。
  std::map<std::string, std::map<std::string, std::string>>
      local_name_overrides;
  // 可选收集器：为空时不记录；非空时由 decompileModule 填充实际命中的结果。
  std::shared_ptr<std::vector<LocalNameOverrideEvent>>
      local_name_override_events;
};

// 后端输入。把 IR、恢复类型和选项打包成一个显式请求，替代"参数列表 + 全局
// 状态"的隐式契约；后续要加值名覆盖/函数子集时只动这里。
struct CodegenRequest {
  llvm::Module &M;
  llvm::ModuleAnalysisManager &MAM;
  // 可为空：tr-level < 2 时不带类型恢复结果。
  std::unique_ptr<HTypeResult> Types;
  Options Opts;
};

// main interface
CodegenDiagnostics decompileModule(CodegenRequest Req,
                                   llvm::raw_fd_ostream &os);

// 兼容壳：旧的调用点（NotDec 的 DecodeOutput、tools/notdec-llvm2c）继续可用。
inline void decompileModule(llvm::Module &M, llvm::ModuleAnalysisManager &MAM,
                            llvm::raw_fd_ostream &os, Options opts,
                            std::unique_ptr<HTypeResult> HT = nullptr) {
  CodegenRequest Req{M, MAM, std::move(HT), std::move(opts)};
  (void)decompileModule(std::move(Req), os);
}

void demoteSSA(llvm::Module &M, llvm::ModuleAnalysisManager &MAM);

} // namespace notdec::llvm2c

#endif
