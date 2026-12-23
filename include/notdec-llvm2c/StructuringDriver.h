#ifndef _NOTDEC_BACKEND_STRUCTURING_DRIVER_H_
#define _NOTDEC_BACKEND_STRUCTURING_DRIVER_H_

#include "notdec-backends/Structuring/Region.h"
#include "notdec-backends/Structuring/StructuredCFG.h"
#include "notdec-llvm2c/Interface.h"
#include "notdec-llvm2c/StmtCFGPass.h"

#include <optional>
#include <stdexcept>
#include <string>
#include <string_view>
#include <vector>

namespace llvm {
class raw_ostream;
}

namespace clang {
class ASTContext;
class FunctionDecl;
class Stmt;
}

namespace notdec::llvm2c {

// Raised when a structuring.json override fails CF-GKAT verification or
// cannot be applied. Callers must surface this as a hard error instead of
// silently falling back to the automatic structuring result.
class StructuringDriverError : public std::runtime_error {
public:
  using std::runtime_error::runtime_error;
};

// Internal hand-off populated by StructuringDriverAdapter::execute while the
// Clang AST for one function is still alive. The interactive CLI snapshots the
// payloads into printable strings before leaving that scope.
struct InteractiveCFGCapture {
  bool Active = false;
  std::string FunctionName;
  bool Captured = false;
  notdec::backend::structuring::StructuredCFG Cfg;
  notdec::backend::structuring::RegionTree Regions;
  std::vector<clang::Stmt *> Payloads;
  clang::ASTContext *Ctx = nullptr;
};

void setActiveInteractiveCFGCapture(InteractiveCFGCapture *Capture);

struct InteractiveStructuringRequest {
  enum class Mode { Inspect, Check, Apply };

  std::string InputPath;
  std::string FunctionName;
  Mode RequestMode = Mode::Inspect;
  std::optional<unsigned> TargetBlock;
  unsigned ExpandLevel = 0;
  bool FoldClean = true;
  std::string Format = "mermaid";
  std::string SkeletonPath;
  std::string ConfigPath;
  std::string PreviewPath;
  Options BaseOpts;
};

// Runs one of the lightweight --cfg-inspect / --cfg-check / --cfg-apply
// commands for a single function. Returns 0 on success.
int runInteractiveStructuring(const InteractiveStructuringRequest &Request,
                              llvm::raw_ostream &Out, llvm::raw_ostream &Err);

// Adapter for the shared structuring layer. It keeps C-specific Clang AST
// lowering in the old CFGBuilder path, converts that CFG to StructuredCFG, runs
// the selected shared structurer, then renders the tree back to the old C CFG.
class StructuringDriver : StmtCFGPass {
  std::string_view StructurerName;

public:
  StructuringDriver(SAFuncContext &ctx, std::string_view StructurerName = "goto")
      : StmtCFGPass(ctx), StructurerName(StructurerName) {}

  void execute() override;
  std::string_view getStructurerName() const { return StructurerName; }
  const Options &getOptions() const;
  llvm::StringRef getFunctionName() const;
  clang::FunctionDecl *getFunctionDecl() const;
  clang::ASTContext &getRenderASTContext() { return getASTContext(); }
  CFG &getRenderCFG() { return getCurrentCFG(); }
  clang::Expr *castRenderSwitchCondition(clang::Expr *Cond) {
    return castSwitchConditionToInt(Cond);
  }

  clang::LabelDecl *getOrCreateBlockLabel(CFGBlock *Block) {
    return getBlockLabel(Block);
  }
  clang::LabelStmt *getOrCreateBlockLabelStmt(CFGBlock *Block) {
    getBlockLabel(Block);
    return Block->getLabelStmt();
  }
  clang::LabelStmt *createStructuredBlockLabelStmt(unsigned BlockId);
  clang::GotoStmt *makeGotoStmt(clang::LabelDecl *Label) {
    return createGotoStmt(Label);
  }
};

} // namespace notdec::llvm2c

#endif
