# jscad-toolits
## AAD 1.2

本仓库包含 AAD 1.2：面向 GstarCAD 2017 / AutoCAD 的一次加载工具包。把下面四个 Lisp 放在同一文件夹，用 APPLOAD 只加载 `aad/AAD.lsp`（它会按自身所在目录加载另外三个模块）。不要只加载其中某一个模块。

命令：

- `AAD`：角度标注（90°～174° 转角）
- `AADTJ`：弯头数量表

文件在 `aad/` 下：

- `aad/AAD.lsp`
- `aad/aad-core.lsp`
- `aad/aad-dim.lsp`
- `aad/aad-stat.lsp`
- `aad/AAD.md`
