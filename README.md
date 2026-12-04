# jscad-toolits
## AAD 1.3

本仓库包含 AAD 1.3：面向 GstarCAD 2017 / AutoCAD 的一次加载工具包。把下面五个 Lisp 放在同一文件夹，用 APPLOAD 只加载 `aad/AAD.lsp`（它会按自身所在目录加载另外四个模块）。这个文件夹不必事先加入支持文件搜索路径。不要只加载其中某一个模块。

命令：

- `AAD`：角度标注（90°～174° 转角）
- `AADTJ`：弯头数量表
- `AADBG`：管线标高（按坡度沿唯一通路标注节点标高）

文件在 `aad/` 下：

- `aad/AAD.lsp`
- `aad/aad-core.lsp`
- `aad/aad-dim.lsp`
- `aad/aad-stat.lsp`
- `aad/aad-bg.lsp`
- `aad/AAD.md`
