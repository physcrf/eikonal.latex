# eikonal.latex

LaTeX → `.eikon` 的语义导入包。目标不是保留 TeX 源码，而是把文档结构转成
eikonal 节点：标题、段落、公式、引用、文献、图、表、列表、verbatim。导出方向
复用 core 的 `eikonal.export/latex` 结构导出，不再自己拼接源码。

## 能力

- `.tex` → `.eikon`：
  - `\part`…`\subparagraph` → `(block :heading …)`，层级按文档类映射（book 的
    chapter 是 1 级）；`\label` 挂到相邻的标题/公式/图/表。
  - 行内/行间数学 → `eikonal.math` 公式对象：`$…$`、`\(…\)`、`$$…$$`、`\[…\]`、
    `equation/align/gather/multline/…`；支持 preamble 的 `\newcommand` /
    `\def` / `\DeclareMathOperator` 展开和 physics.sty 常用调用。
  - `\ref` / `\eqref` / `\cref` 等 → `xref` 对象；`\cite` 系列 → citation 对象；
    `\bibliography` / `\addbibresource` → 页面字段与 bibliography 块。
  - `figure` + `\includegraphics` → figure 对象；一个 figure 里的多张图
    （`subfigure` 环境、`\subfloat`、`\subfigure` 命令或多个裸
    `\includegraphics`）拆成多个 figure 对象，子图 caption/label 保留；
    外层 caption/label 在无法挂到子图组时按段落保留。`tabular` → table block；
    `itemize` / `enumerate` / `description` → list-item 块；`verbatim` /
    `lstlisting` → code 块。
  - `\textbf` / `\emph` / `\texttt` 等 → text-run 属性；`\textsuperscript` /
    `\textsubscript` → text-run 的 `:script :super` / `:sub` 属性。
  - `\title` / `\author` / `\affiliation` / `\date` → 页面字段与正文；
    `abstract` → 文本。
- `.eikon` → `.tex`：委托 core 的 `eikonal.export/latex`（结构化投影）。文献
  直接写进 `.tex`，不需要单独的 `.bbl`；`write-latex-bbl` 仍保留为独立工具。
- **没有源码保真承诺**：未知命令保留可见参数并记诊断；无法解析的数学退回
  可见文本；不认识的 TeX 环境按代码块保留。诊断随 `tex-document->eikon-page` /
  `tex-file->eikon-file` 作为第二个返回值返回。
- 不实现 TeX 引擎、完整 TeX 宏语义或 PDF 预览。
- 五个同级可安装包之一。

## 包契约

- 系统：`eikonal.latex`；入口系统 `eikonal.latex`；包名 `latex`
- 模式：`latex-mode`；文件类型 `tex`、`ltx`、`latex`
- 主要 API：`tex-file->eikon-file`、`eikon-file->tex-file`、`parse-tex-source`、
  `tex-document->eikon-page`、`tex-source->eikon-page`

## 文件与测试

- 源码：`tex-reader.lisp`、`tex-scanner.lisp`、`tex-ast.lisp`、`tex-writer.lisp`、
  `tex-macros.lisp`、`tex-math-import.lisp`、`tex-inline.lisp`、`eikon-bridge.lisp`、
  `mode.lisp`、`commands.lisp`、`latex-profile.lisp`、`latex-physics.lisp`、
  `latex-bibliography.lisp`
- 构建清单：`eikonal.latex.asd`、`eikonal-package.sexp`、`Makefile`
- 依赖：core eikonal（document/eikon/math/image）、同级 `../eikonal.ebib`
- 测试：在仓库根运行 `make test`

本仓库只保留本 README 一页简报；旧 docs/design 与归档文档已清理。
