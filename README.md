# eikonal.latex

LaTeX → `.eikon` 的语义导入包：把文档结构转成 eikonal 节点（标题、段落、公式、引用、
文献、图、表、列表、verbatim），不保留 TeX 源码。导出方向复用 core 的
`eikonal.export/latex` 结构导出，不再自己拼接源码。

## 能力

`.tex` → `.eikon`：

- 标题 `\part`…`\subparagraph` → `(block :heading …)`，层级按文档类映射（book 的
  chapter 为 1 级）；`\label` 挂到相邻标题/公式/图/表；`\title`/`\author`/
  `\affiliation`/`\date` → 页面字段与正文，`abstract` → 文本。
- `\appendix` → 紧随其后的第一个标题带 `:appendix t`，编号从 A、A.1 起；导出时在
  该标题前写回 `\appendix`（全文档只写一次）。
- 数学 → `eikonal.math` 公式对象（行内/行间数学与 `equation`/`align`/`gather`/
  `multline` 等环境）；支持 preamble 的 `\newcommand`/`\def`/`\DeclareMathOperator`
  展开和 physics.sty 常用调用。
- `\ref`/`\eqref`/`\cref` → `xref`；`\cite` 系列 → citation；`\bibliography`/
  `\addbibresource` → 页面字段与 bibliography 块。
- `figure` + `\includegraphics` → figure 对象（多图拆成多个 figure，保留子图
  caption/label）；`tabular` → table block；`itemize`/`enumerate`/`description` →
  list-item 块；`verbatim`/`lstlisting` → code 块。
- 文本格式（`\textbf`/`\emph`/`\texttt`、上/下标）→ text-run 属性。

`.eikon` → `.tex` 委托 core 的 `eikonal.export/latex`（结构化投影）；文献直接写进
`.tex`，不需要单独 `.bbl`。**没有源码保真承诺**：未知命令
保留可见参数并记诊断，无法解析的数学退回可见文本，不认识的 TeX 环境按代码块保留；
诊断随 `tex-document->eikon-page`/`tex-file->eikon-file` 作为第二返回值返回。不实现
TeX 引擎、宏语义或 PDF 预览。

## 包契约

系统/入口 `eikonal.latex`；模式 `latex-mode`；文件类型 `tex`、`ltx`、`latex`。
主要 API：`tex-file->eikon-file`、`eikon-file->tex-file`、`parse-tex-source`、
`tex-document->eikon-page`、`tex-source->eikon-page`。

## 文件与测试

依赖 core eikonal（document/eikon/math/image）与同级 `../eikonal.ebib`；在仓库根运行
`make test`。
