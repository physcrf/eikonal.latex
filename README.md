# eikonal.latex

LaTeX ↔ `.eikon` 页面格式的导入/导出包。目标是**无损优先**：未知 TeX 原样保留，
不猜宏语义，不跑 TeX 引擎。四个可安装包之一。

## 能力

- `.tex` → `.eikon` 导入、`.eikon` → `.tex` 导出；块级保存原始源码切片，写回不重
  构造语义文本，只统一换行。
- 解析 preamble/正文/tail、`\part`…`\subparagraph`、顶层环境、数学定界符、整行
  注释；未知命令/环境/包保留。
- `latex-profile.lisp` 的包 capability 表覆盖 article/book/report、amsmath、
  mathtools、graphicx、hyperref、listings、minted、verbatim、tikz、algorithm2e、
  booktabs、biblatex/natbib、siunitx 等；支持显式 hint。
- `physics.sty` 常用命令（`\qty`、`\abs`、`\dv`、`\pdv`、`\braket`、`\mel`、
  `\comm`、`\mqty` 等）由参数读取器与预览展开器支持，导出仍写原始源码。
- 引用/文献 key 按 LaTeX 语法解析；`.bbl` 直接由 `eikonal.ebib` 生成，不依赖
  `bibtex`/`biber`。
- 不实现 TeX 引擎、宏展开或 PDF 预览。

## 包契约

- 系统：`eikonal.latex`；入口系统 `eikonal.latex`；包名 `latex`
- 模式：`latex-mode`；文件类型 `tex`、`ltx`、`latex`
- 主要 API：`tex-file->eik-file`、`eik-file->tex-file`、`parse-tex-source`、
  `tex-document->eik-page`、`eik-page->tex-source`

## 文件与测试

- 源码：`tex-reader.lisp`、`tex-scanner.lisp`、`tex-ast.lisp`、`tex-writer.lisp`、
  `mode.lisp`、`render.lisp`、`commands.lisp`、`latex-profile.lisp`、
  `latex-physics.lisp`、`latex-bibliography.lisp`、`eik-bridge.lisp`
- 构建清单：`eikonal.latex.asd`、`eikonal-package.sexp`、`Makefile`
- 依赖：core eikonal、同级 `../eikonal.ebib`（文献/`.bbl`）
- 测试：在仓库根运行 `make test`

本仓库只保留本 README 一页简报；旧 docs/design 与归档文档已清理。
