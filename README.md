# jscad-toolits
## AAD 1.5

本仓库包含 AAD 1.5：面向 GstarCAD 2017 / AutoCAD 的一次加载工具包。把下面七个 Lisp 放在同一文件夹，用 APPLOAD 只加载 `aad/AAD.lsp`（它会按自身所在目录加载另外六个模块）。这个文件夹不必事先加入支持文件搜索路径。不要只加载其中某一个模块。

命令：

- `AAD`：角度标注（90°～174° 转角）
- `AADTJ`：弯头数量表
- `AADBG`：管线标高（按坡度沿唯一通路标注节点标高）
- `AADGS`：给水管标注（管材、公称直径，并在中心线旁标注）
- `AADGSTJ`：给水管工程量（按管材和公称直径汇总长度）
- `AADZH`：给水桩号（沿唯一通路按间距标注桩号，起点为 `0+000.0`）

文件在 `aad/` 下：

- `aad/AAD.lsp`
- `aad/aad-core.lsp`
- `aad/aad-dim.lsp`
- `aad/aad-stat.lsp`
- `aad/aad-bg.lsp`
- `aad/aad-gs.lsp`
- `aad/aad-zh.lsp`
- `aad/AAD.md`

## License

This project is licensed under the MIT License. See [LICENSE](LICENSE) for details.
