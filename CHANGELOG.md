# Roadmap

变更历史以 `git log` 为准（本文件在 2024-06 之后停止逐条维护，避免和提交历史重复）。

## 现状

- 结构恢复：`lib/Structuring/` 复刻 angr 的 region-based 算法，对照仓库见
  `AGENTS.md`。
- C 后端（`lib/notdec-llvm2c/`）按职责拆分：`CBackend` 驱动、`SAContext`/`SAFuncContext`
  上下文、`CFGBuilder`/`ExprBuilder`/`ExprLowering` 语句与表达式、`TypeBuilder`/
  `TypeManager` 类型、`GEPLowering` 地址计算、`Passes` IR 预处理。
- Solidity 后端：`lib/Solidity/`。
- 测试：`ctest`（SysY 语料、structuring smoke、SAILR bench2 迁移、structuring-analysis
  单元测试）。

## TODO

- 给 `structuring_analysis_test.cpp`（约 1.6 万行）按主题拆分测试文件。
- 补 CI 和 docker 发布流程。
- 教程文档中英双语维护，并与 README 互相链接。
