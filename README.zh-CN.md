# eikonal.latex

[English](README.md) | 简体中文

为 [eikonal](https://github.com/physcrf/eikonal) 提供 LaTeX 语义导入与结构化 LaTeX
导出。

本包把 TeX 当数据扫描、解析，再把文档结构投影成 eikonal 节点：标题、段落、公式、
交叉引用、文献、图、表、列表和 verbatim 块。它不执行 TeX，也不跟随
`\input`/`\include`。反向导出委托给核心的结构化 LaTeX 导出器
（`eikonal.export/latex`）。

`eikonal.latex` 是一个可安装的 eikonal 包（`latex`，版本 1.0.0，eikonal API 13），
依赖 [eikonal.knowledge](https://github.com/physcrf/eikonal.knowledge) 中的
`ebib` 包。

> **状态：** 1.0.0 —— 活跃开发中，可能破坏兼容性。公开的 eikonal 代码树不承诺
> API、文件格式或行为在不同版本之间保持兼容。

## 功能

**`.tex` → `.eikon`**

- 标题 `\part` 到 `\subparagraph` 变成 heading 块；层级按文档类映射（例如 book 的
  `\chapter` 为 1 级）。`\label` 挂到相邻的标题/公式/图/表；
  `\title`/`\author`/`\affiliation`/`\date` 变成页面字段与正文；`abstract` 变成
  文本。
- `\appendix` 给紧随其后的第一个标题加 `:appendix t`，编号从 A、A.1 起；导出时在
  该标题前只写一次 `\appendix`。
- 数学变成 `eikonal.math` 公式对象，包括行内/行间数学以及 `equation`、`align`、
  `gather`、`multline` 等环境。preamble 的
  `\newcommand`/`\def`/`\DeclareMathOperator` 定义和 physics.sty 常用调用会被展开。
- `\ref`/`\eqref`/`\cref` 变成 `xref`；`\cite` 系列变成 citation；
  `\bibliography`/`\addbibresource` 变成页面字段与 bibliography 块。
- `figure` + `\includegraphics` 变成 figure 对象（多图拆成多个 figure，保留子图
  caption/label）；`tabular` 变成 table 块；`itemize`/`enumerate`/`description`
  变成 list-item 块；`verbatim`/`lstlisting` 变成代码块。
- 行内格式（`\textbf`、`\emph`、`\texttt`、上/下标）变成 text-run 属性。

**`.eikon` → `.tex`**

- 复用核心的结构化导出器。引用和文献直接写进 `.tex`，不需要单独的 `.bbl`。

导入是语义级的，不承诺源码保真：未知命令保留可见参数并记录诊断；无法解析的数学
退回可见文本；不认识的 TeX 环境按代码块保留。`tex-document->eikon-page` 与
`tex-file->eikon-file` 把诊断作为第二返回值返回。

## 命令与模式

`latex-mode` 是 `.tex`、`.ltx`、`.latex` 文件的 major mode。当前版本刻意不做语法
高亮或折叠，只提供导入/导出/预览命令和 physics.sty 使用报告。

| 命令 | `latex-mode` 默认按键 | 作用 |
| :--- | :--- | :--- |
| `latex-import` | `C-c C-i` | 把 `.tex` 文件导入为 `.eikon` 页面 |
| `latex-export` | `C-c C-e` | 把 `.eikon` 页面导出为 `.tex` |
| `latex-preview` | `C-c C-p` | 把当前 `.tex` 缓冲区打开为只读语义预览 |
| `latex-import-buffer` | | 当前版本中与 `latex-preview` 相同 |
| `latex-physics-report` | `C-c C-f` | 报告当前缓冲区使用的 physics.sty 命令 |

预览是解析后 eikonal 文档的视图，不是 TeX 引擎或 PDF 预览。

主要 Lisp 入口：

```lisp
(multiple-value-bind (eikon-path diagnostics)
    (eikonal.latex:tex-file->eikon-file "paper.tex")
  (list eikon-path diagnostics))

(eikonal.latex:eikon-file->tex-file "paper.eikon")
```

另外导出 `parse-tex-source`、`tex-document->eikon-page`、`tex-source->eikon-page`，
以及 TeX AST/reader/writer 与 physics.sty 辅助 API；完整导出面见
[`eikonal.latex.asd`](eikonal.latex.asd) 和包定义。

## 要求与安装

本包需要 eikonal 核心 checkout、`eikonal.clim`（ASDF 系统依赖它），以及提供
`eikonal.ebib` 与 `eikonal.ebib.page` 的 `eikonal.knowledge`。公开仓库按同级目录
放置：

```sh
mkdir -p ~/quicklisp/local-projects
cd ~/quicklisp/local-projects
git clone https://github.com/physcrf/eikonal.git
git clone https://github.com/physcrf/eikonal.clim.git
git clone https://github.com/physcrf/eikonal.knowledge.git
git clone https://github.com/physcrf/eikonal.latex.git
git clone https://github.com/physcrf/eikonal.harness.git # 默认编辑器工作流需要
cd eikonal
EIKONAL_PACKAGE_AUTO_LOAD=all ./run.sh
```

`ebib` 随 `eikonal.knowledge/eikonal.ebib` 分发；Quicklisp 对 `local-projects` 的
递归扫描（或你的 ASDF source registry）必须能找到它的系统。包通过
`eikonal-package.sexp` 被发现；可以通过包管理器安装/选择 `latex`
（`M-x list-packages`），或在可信的本地工作区用 `EIKONAL_PACKAGE_AUTO_LOAD=all`。

## 范围与限制

- 没有 TeX 引擎：不按 TeX 的方式执行宏，不处理 `\input`/`\include`，不跑 shell
  escape，也不渲染 PDF。导入时只展开有限的 preamble 宏定义和 physics.sty 调用。
- 不承诺源码保真。导出是结构化投影；不支持的 TeX 构造可能生成不同但语义等价的
  文档。
- `latex-preview` 预览的是解析后的 eikonal 文档，不是 TeX 渲染后的页面。
- 该模式目前没有语法高亮或折叠。
- 文献处理是直接的：引用和文献会写进 `.tex`，没有单独的 `.bbl` 步骤。

## 开发与测试

在仓库根运行无窗口（headless）检查：

```sh
make test
```

测试需要同级的 `eikonal` 与 `eikonal.knowledge` checkout，覆盖 tokenization、
解析、写出、`.eikon` 往返、physics.sty 参数处理以及行内上下标/样式处理；测试不
打开窗口。

## 相关仓库

- [physcrf/eikonal](https://github.com/physcrf/eikonal) —— 编辑器核心、document
  模型、数学、图片支持与结构化 LaTeX 导出器。
- [physcrf/eikonal.knowledge](https://github.com/physcrf/eikonal.knowledge) ——
  `eikonal.ebib` 与知识库相关包。
- [physcrf/eikonal.clim](https://github.com/physcrf/eikonal.clim) —— CLIM/SDL3 GUI。
- [physcrf/eikonal.harness](https://github.com/physcrf/eikonal.harness) —— 编辑器
  默认的聊天/agent 运行时。
- [physcrf/eikonal.pdf](https://github.com/physcrf/eikonal.pdf) —— PDF 查看与原生
  PDF 导出。

## 许可与支持

本包采用 BSD 2-Clause 许可；见 [`LICENSE`](LICENSE)。ASDF 系统声明
`:license "BSD"`。

欢迎提交 issue 和 pull request，但这是个人项目：回复与合并没有保证。项目仍在
破坏性开发中，不承诺与旧版本兼容。
