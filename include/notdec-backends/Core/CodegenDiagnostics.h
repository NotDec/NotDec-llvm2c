#ifndef NOTDEC_BACKENDS_CORE_CODEGEN_DIAGNOSTICS_H
#define NOTDEC_BACKENDS_CORE_CODEGEN_DIAGNOSTICS_H

// C 后端（以及将来其它代码生成后端）的诊断出口。
//
// 设计原因：
// 1. 结构分析目前用 std::abort()/assert(false) 表达"不支持"。RelWithDebInfo 下
//    NDEBUG 会把 25 处 assert(false) 编掉，失败于是变成静默的 nullptr 解引用或
//    UB；而 abort 会直接丢掉整份输出。交互式工作流（改语义配置 -> 重跑 -> 看 C）
//    无法接受这两种失败方式。
// 2. 这里把失败收集成结构化记录，让后端可以按级别选择降级动作（占位表达式、
//    跳过声明、整函数标记 degraded），并让调用方拿到"哪些函数/哪些构造没处理"
//    的机器可读清单，而不是从 stderr 里猜。
// 3. 同一条消息会反复出现（例如一个模块里成百上千次 "Cannot find type for
//    load inst"）。条目按 (级别, 函数, 消息) 聚合，只保留首个样例位置和出现次数，
//    既保留信息量又不淹没输出。
//
// 诊断不是错误处理：best-effort 模式下它不改变控制流，只记录。strict 模式由
// 调用方（Options::strict）在降级点自行检查。

#include <cstddef>
#include <map>
#include <string>
#include <utility>
#include <vector>

#include <llvm/ADT/ArrayRef.h>
#include <llvm/ADT/StringRef.h>
#include <llvm/Support/raw_ostream.h>

namespace notdec::llvm2c {

class CodegenDiagnostics {
public:
  // Fatal 只留给"无法继续生成任何代码"的情况（例如 clang AST 构造失败）。
  // 其余失败都应该落到 Warning/Error 并触发降级，而不是中断。
  enum class Severity { Note = 0, Warning = 1, Error = 2, Fatal = 3 };

  struct Entry {
    Severity Level = Severity::Warning;
    // 空字符串表示模块级诊断（声明、全局、类型等）。
    std::string Function;
    std::string Message;
    // 首个触发该消息的位置文本（指令、声明或值），用于人工复核。
    std::string Example;
    std::size_t Occurrences = 0;
  };

  void add(Severity Level, llvm::StringRef Function, llvm::StringRef Example,
           llvm::StringRef Message);

  void note(llvm::StringRef Function, llvm::StringRef Example,
            llvm::StringRef Message) {
    add(Severity::Note, Function, Example, Message);
  }
  void warning(llvm::StringRef Function, llvm::StringRef Example,
               llvm::StringRef Message) {
    add(Severity::Warning, Function, Example, Message);
  }
  void error(llvm::StringRef Function, llvm::StringRef Example,
             llvm::StringRef Message) {
    add(Severity::Error, Function, Example, Message);
  }

  llvm::ArrayRef<Entry> entries() const { return Entries; }
  std::size_t count(Severity Level) const;
  std::size_t totalCount() const { return Entries.size(); }
  bool hasErrors() const { return count(Severity::Error) + count(Severity::Fatal) > 0; }

  // 每个出现过的函数（含模块级的空名字）一条汇总，供交互流程直接读。
  struct FunctionSummary {
    std::string Name;
    std::size_t EntryCount = 0;
    // 该函数至少有一条 Error/Fatal 时为 true：产物里这个函数的语义不可信。
    bool Degraded = false;
  };
  std::vector<FunctionSummary> functionSummaries() const;

  void printSummary(llvm::raw_ostream &OS) const;

  // {"version":1,"summary":{...},"entries":[...],"functions":[...]}
  bool writeJSON(llvm::StringRef Path, std::string &Error) const;

private:
  std::vector<Entry> Entries;
  // 聚合键 -> Entries 下标；键是 level|function|message。
  std::map<std::string, std::size_t> IndexByKey;

  static const char *severityName(Severity Level);
};

} // namespace notdec::llvm2c

#endif // NOTDEC_BACKENDS_CORE_CODEGEN_DIAGNOSTICS_H
