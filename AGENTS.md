# NotDec-llvm2c

这套代码由你来负责，做什么、怎么搭都由你决定，以后也由我来继续维护。

## 控制流结构恢复

控制流结构恢复参考 Angr 的算法，目标是尽量复刻它的行为。

- Angr 仓库：`/sn640/angr`
- Angr 侧实现：`/sn640/angr/angr/analyses/decompiler/`（`region_identifier.py`、`structuring/`、`region_simplifiers/`、`dephication/`、`optimization_passes/`）
- 本仓库实现：`lib/Structuring/`、`include/notdec-backends/Structuring/`
