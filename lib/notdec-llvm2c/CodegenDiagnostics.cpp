#include "notdec-backends/Core/CodegenDiagnostics.h"

#include <algorithm>

#include <llvm/Support/FileSystem.h>
#include <llvm/Support/FormatVariadic.h>
#include <llvm/Support/JSON.h>

namespace notdec::llvm2c {

const char *CodegenDiagnostics::severityName(Severity Level) {
  switch (Level) {
  case Severity::Note:
    return "note";
  case Severity::Warning:
    return "warning";
  case Severity::Error:
    return "error";
  case Severity::Fatal:
    return "fatal";
  }
  return "unknown";
}

void CodegenDiagnostics::add(Severity Level, llvm::StringRef Function,
                             llvm::StringRef Example,
                             llvm::StringRef Message) {
  // 同一条消息按 (级别, 函数, 消息) 聚合。位置只保留第一个：后面的位置对
  // "这类构造没被处理"这个结论没有增量信息，反而会把 JSON 撑大。
  std::string Key = std::string(severityName(Level)) + "|" + Function.str() +
                    "|" + Message.str();
  auto It = IndexByKey.find(Key);
  if (It != IndexByKey.end()) {
    Entry &Existing = Entries[It->second];
    Existing.Occurrences++;
    return;
  }
  Entry New;
  New.Level = Level;
  New.Function = Function.str();
  New.Message = Message.str();
  New.Example = Example.str();
  New.Occurrences = 1;
  IndexByKey.emplace(std::move(Key), Entries.size());
  Entries.push_back(std::move(New));
}

std::size_t CodegenDiagnostics::count(Severity Level) const {
  std::size_t Total = 0;
  for (const Entry &E : Entries) {
    if (E.Level == Level) {
      Total += E.Occurrences;
    }
  }
  return Total;
}

std::vector<CodegenDiagnostics::FunctionSummary>
CodegenDiagnostics::functionSummaries() const {
  std::map<std::string, FunctionSummary> ByFunction;
  for (const Entry &E : Entries) {
    if (E.Function.empty()) {
      continue;
    }
    FunctionSummary &S = ByFunction[E.Function];
    S.Name = E.Function;
    S.EntryCount += E.Occurrences;
    if (E.Level == Severity::Error || E.Level == Severity::Fatal) {
      S.Degraded = true;
    }
  }
  std::vector<FunctionSummary> Result;
  Result.reserve(ByFunction.size());
  for (auto &KV : ByFunction) {
    Result.push_back(std::move(KV.second));
  }
  std::sort(Result.begin(), Result.end(),
            [](const FunctionSummary &A, const FunctionSummary &B) {
              return A.Name < B.Name;
            });
  return Result;
}

void CodegenDiagnostics::printSummary(llvm::raw_ostream &OS) const {
  const std::size_t Notes = count(Severity::Note);
  const std::size_t Warnings = count(Severity::Warning);
  const std::size_t Errors = count(Severity::Error) + count(Severity::Fatal);
  OS << "Codegen diagnostics: " << Entries.size() << " distinct message(s), "
     << Errors << " error(s), " << Warnings << " warning(s), " << Notes
     << " note(s)\n";
  // 只把 Error 及以上打到 stderr 摘要里；Warning 交给 JSON，避免交互循环里
  // 每次重跑都刷屏。
  for (const Entry &E : Entries) {
    if (E.Level != Severity::Error && E.Level != Severity::Fatal) {
      continue;
    }
    OS << "  [" << severityName(E.Level) << "] "
       << (E.Function.empty() ? "<module>" : E.Function) << ": " << E.Message
       << " (x" << E.Occurrences << ")\n";
  }
}

bool CodegenDiagnostics::writeJSON(llvm::StringRef Path,
                                   std::string &Error) const {
  llvm::json::Object Root;
  Root["version"] = 1;

  llvm::json::Object Summary;
  Summary["notes"] = static_cast<int64_t>(count(Severity::Note));
  Summary["warnings"] = static_cast<int64_t>(count(Severity::Warning));
  Summary["errors"] =
      static_cast<int64_t>(count(Severity::Error) + count(Severity::Fatal));
  Summary["messages"] = static_cast<int64_t>(Entries.size());

  llvm::json::Array EntriesJSON;
  EntriesJSON.reserve(Entries.size());
  for (const Entry &E : Entries) {
    llvm::json::Object Obj;
    Obj["level"] = severityName(E.Level);
    Obj["function"] = E.Function;
    Obj["message"] = E.Message;
    Obj["example"] = E.Example;
    Obj["occurrences"] = static_cast<int64_t>(E.Occurrences);
    EntriesJSON.push_back(std::move(Obj));
  }

  llvm::json::Array FunctionsJSON;
  auto Summaries = functionSummaries();
  Summary["functions"] = static_cast<int64_t>(Summaries.size());
  std::size_t Degraded = 0;
  for (const FunctionSummary &S : Summaries) {
    llvm::json::Object Obj;
    Obj["name"] = S.Name;
    Obj["entry_count"] = static_cast<int64_t>(S.EntryCount);
    Obj["degraded"] = S.Degraded;
    if (S.Degraded) {
      Degraded++;
    }
    FunctionsJSON.push_back(std::move(Obj));
  }
  Summary["degraded_functions"] = static_cast<int64_t>(Degraded);

  Root["summary"] = std::move(Summary);
  Root["entries"] = std::move(EntriesJSON);
  Root["functions"] = std::move(FunctionsJSON);

  std::error_code EC;
  llvm::raw_fd_ostream OS(Path, EC, llvm::sys::fs::OF_Text);
  if (EC) {
    Error = "cannot open codegen diagnostics file '" + Path.str() +
            "': " + EC.message();
    return false;
  }
  OS << llvm::formatv("{0:2}\n", llvm::json::Value(std::move(Root)));
  OS.close();
  if (OS.has_error()) {
    Error = "failed to write codegen diagnostics file '" + Path.str() + "'";
    OS.clear_error();
    return false;
  }
  return true;
}

} // namespace notdec::llvm2c
