#ifndef _NOTDEC_BACKEND_GOTO_FALLBACK_H_
#define _NOTDEC_BACKEND_GOTO_FALLBACK_H_

#include "notdec-llvm2c/StmtCFGPass.h"
#include <clang/AST/Stmt.h>
#include <map>
#include <vector>

namespace notdec::llvm2c {

class GotoFallback : StmtCFGPass {


public:
  GotoFallback(SAFuncContext &ctx) : StmtCFGPass(ctx) {}

  void execute() override;
  void simplifyBlock(CFGBlock &Block);
};

} // namespace notdec::llvm2c

#endif
