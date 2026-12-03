# eikonal.latex — 基本框架

> 状态：design + implementation（第一版已实现；见 §15）。
> 目标包：`latex`；ASDF 系统：`eikonal.latex`。

## 0. 一句话

**TeX 只做结构解析与源保持，不做 TeX 引擎；第一版先保证
`.tex → .eikon → .tex` 的无损往返，再把已知结构投影成 eik 的语义节点。**

这是刻意的取舍：TeX 的宏、展开、字体、页布局不可在编辑器里重新实现；如果第一版就追求
“完全语义化”，往返必然丢源。先把源保住，语义层可以逐步替换。

## 1. 范围

### 1.1 第一版要做

- 读取 UTF-8 `.tex`；
- 识别 `\documentclass`、preamble、`\begin{document}`/`\end{document}`；
- 按顶层块切分：段落、章节命令、环境、行间数学、verbatim、注释；
- 未知命令/环境不报错，原样保留；
- 写出 `.eikon`（可运行的页面形式）；
- 从 `.eikon` 还原 `.tex`；
- 提供导入/导出函数、命令和 `latex-mode`；
- 对未修改的块保证逐字节往返（换行统一为 LF）。

### 1.2 明确不做

- 不执行 TeX，不展开 `\newcommand` / `\def` / `\input`；
- 不实现 BibTeX 数据库；不运行 `bibtex`/`biber`；参考文献条目交给 `eikonal.ebib`；
- 不做索引、字体、页面布局；
- 不生成 PDF，不调用 `pdflatex`；
- 第一版不把数学公式排版成 eik 的 math object，先保留源；
- 不尝试在 `.eikon` 里做 TeX 的可视化编辑器；第一版是“可读的块容器”。

## 2. 命名与目录

```text
eikonal.latex/
  eikonal.latex.asd
  packages.lisp
  tex-ast.lisp          ; AST、源区间、诊断
  latex-profile.lisp    ; LaTeX 宏包/文档类的解析能力表
  tex-scanner.lisp      ; 字符级 token
  tex-reader.lisp       ; token → AST
  tex-writer.lisp       ; AST → TeX
  eik-bridge.lisp       ; AST ↔ `.eikon` 页面/节点
  render.lisp           ; tex-block 在编辑器里的绘制
  mode.lisp             ; latex-mode
  commands.lisp         ; M-x latex-import / latex-export
  eikonal-package.sexp
  tests/
    fixtures/
    check-latex.lisp
  README.md
  docs/design.md
```

- 发行名：`latex`
- ASDF/CL 包：`eikonal.latex`
- 目录：`code/builtin-packages/latex/`（如果最终进主仓）或独立仓库
- 清单：`eikonal-package.sexp`

```lisp
(:name "latex"
 :version "1.0.0"
 :api-version 13
 :kind :runtime
 :description "LaTeX import/export for eikonal"
 :systems ("eikonal.latex")
 :entry-system "eikonal.latex"
 :requires (("ebib" ">=0.1"))
 :provides (:modes ("latex-mode")
            :file-types ("tex" "ltx")))
```

## 3. 数据流

### 3.1 导入

```text
.tex 文件
  │  read-file-string (UTF-8)
  ▼
tex-scanner
  │  token 流：文本、控制序列、{ }、%、$、&、\\、注释、verbatim
  ▼
tex-reader
  │  tex-document
  │    ├─ preamble   : tex-node 列表（原样）
  │    ├─ body       : tex-block 列表
  │    ├─ tail       : \end{document} 之后的内容
  │    └─ diagnostics
  ▼
eik-bridge
  │  .eikon 页面：tex-block 对象 + :line
  ▼
.eikon 文件
```

### 3.2 导出

```text
.eikon 文件
  │  `.eikon` 页面（load-document 或等价 API）
  ▼
eik-bridge
  │  遍历页面元素：
  │    string          → 原样
  │    :line           → 换行
  │    tex-block 对象  → 对象的 raw
  │    其他对象        → 诊断/报错
  ▼
.tex 文件
```

## 4. AST

AST 独立于 eikonal 编辑器，可在没有 GUI 的情况下测试。

```lisp
(defstruct tex-document
  source          ; 整个文件的原始字符串
  preamble        ; string 或 tex-block 列表
  body            ; tex-block 列表
  tail            ; \end{document} 之后的原文
  diagnostics)    ; tex-diagnostic 列表

(defstruct tex-block
  kind            ; :paragraph :section :environment :verbatim :math :comment :raw
  raw             ; 精确源；导出时优先用它
  children        ; 子节点（第一版可为 NIL）
  meta            ; plist: :name :level :title :environment :starred ...
  start end)      ; source 里的字符区间

(defstruct tex-inline
  kind            ; :text :command :group :math :raw ...
  raw
  children
  meta
  start end)
```

约定：

- **`raw` 是权威**。未编辑的节点导出直接写 `raw`，不做格式化。
- `children` / `meta` 是给后续语义投影和渲染用的，不是第一版的导出依据。
- 所有节点都带 `start`/`end`，诊断能指到源位置。
- 第一版 block 可以没有 children；解析器仍保留切分点。

诊断：

```lisp
(defstruct tex-diagnostic
  severity        ; :warning :error
  code            ; :unbalanced-brace :unclosed-environment ...
  message
  start end
  line column)
```

导入遇到不平衡括号/未闭合环境时：仍然生成可导出的块，同时记录诊断；不直接丢文件。

## 5. `.eikon` 里的表示

### 5.1 第一版：一个块一个 `tex-block` 对象

`.eikon` 页面元素只有字符串、`:line`、对象。第一版把每个顶层块写成一个
`tex-block` 对象：

```lisp
(asdf:load-system "eikonal.latex")
(eikonal.base:document
  (eikonal.latex:make-tex-block
   :kind :preamble
   :raw "\\documentclass{article}
\\usepackage{hyperref}")
  (eikonal.latex:make-tex-block
   :kind :section
   :level 1
   :title "Introduction"
   :raw "\\section{Introduction}")
  (eikonal.latex:make-tex-block
   :kind :paragraph
   :raw "This is a paragraph with an unknown command \\foo{bar}.")
  (eikonal.latex:make-tex-block
   :kind :verbatim
   :raw "\\begin{verbatim}
... raw text ...
\\end{verbatim}"))
```

- `make-load-form` 给 `tex-block` 生成 `(eikonal.latex:make-tex-block ...)`；
- `.eikon` 文件开头先 `(asdf:load-system "eikonal.latex")`，因为 `.eikon` 的读取就是
  逐个 `eval` 形式；
- 第一版块是**原子**的：编辑器里不直接编辑块内字符，块的 `raw` 不会被意外改掉；
- 导出时 `tex-block-raw` 直接写出，所以未编辑内容逐字节一致。

### 5.2 为什么不是一上来就用原生 text-run

原生 text-run 会让 `.eikon` 更好编辑，但会立刻遇到这些问题：

- 文本里的 TeX 特殊字符（`% _ { } \`）要编码/解码；
- 行内命令 `\textbf{...}` 要拆成对象还是文本；
- `.eikon` 的注解只写 `:PRESENTATION`，普通样式注解不落盘；
- 用户改了文本后，原始 `raw` 失效，必须用 canonical writer 重新生成，往返不再无损。

所以第一版先做**块容器**，把“无损往返”做对；第二版再把 paragraph/heading 等已知块
展开成原生 text-run + inline object，未知块继续 `tex-block` 兜底。

### 5.3 渲染

`render.lisp` 给 `tex-block` 实现：

```lisp
(inline-object-p (object tex-block))       ; t
(inline-object-metrics object stream)      ; 按首行/title 估算
(draw-inline-object object stream x y ascent)
```

第一版画法：

- `:section` / `:subsection`：画 title，按 level 加粗/缩进；
- `:paragraph`：画 raw 的纯文本近似（不执行命令）；
- `:verbatim`：等宽；
- `:preamble`：画一行“LaTeX preamble（N 行）”或折叠摘要；
- `:math`：画 raw；
- 未知 kind：画 raw。

块对象的绘制是“预览”，不是可编辑文本。`M-x latex-export` 永远以 `raw` 为准。

## 5.4 LaTeX 宏包支持模块（latex-profile）

需要，但**不是给每个 LaTeX 宏包写一个插件**。第一版只做一个数据驱动的
**LaTeX 方言/能力表**模块：

```text
latex-profile.lisp
  ├─ 识别 preamble 里的 \documentclass / \usepackage
  ├─ 生成 latex-context（当前文档类 + 宏包集合）
  ├─ 按 context 回答：这个环境/命令该怎么处理
  └─ 不知道的宏包/环境 → 原样保留
```

### 为什么必须有这一层

不是所有 LaTeX 宏包都只影响排版；有些会直接改变**解析方式**：

- `verbatim`、`listings`、`minted`、`comment`：内容不能按普通 TeX 解析；
- `amsmath`、`mathtools`：`align`、`gather`、`cases` 等是数学环境；
- `tikz`、`pgfplots`、`algorithm2e`：更适合整块当 opaque/raw；
- `hyperref`、`graphicx`：命令有参数，但通常可保留 raw；
- 自定义宏包：可能定义新的 verbatim 环境或新的块结构。

扫描器如果在读 preamble 之前就开始按普通文本扫描，遇到 `\begin{lstlisting}` 会把里面的
代码当命令；所以必须先读 preamble、建立 context，再扫描正文。

### 支持级别

每个宏包/环境不只有“支持/不支持”，而是：

| 级别 | 含义 | 例子 |
| --- | --- | --- |
| `:semantic` | 解析成 eik 的语义节点 | `section`、`emph`、`itemize` |
| `:math` | 识别为数学块/行内数学，内容可保留 raw | `equation`、`align`、`$...$` |
| `:verbatim` | 内容按 verbatim 扫描，直到对应 `\end` | `verbatim`、`lstlisting`、`minted` |
| `:opaque` | 整个环境原样保留，不尝试解析内部 | `tikz`、`tikzpicture`、复杂自定义环境 |
| `:command` | 命令本身保留 raw，参数按普通 TeX 扫描 | `\href`、`\includegraphics` |
| `:metadata` | 只影响排版/元数据，导入时保留声明，不参与语义 | `geometry`、`hyperref` 选项 |

“支持”不等于“理解所有命令”。一个宏包通常只需要登记**会改变扫描/分块行为**的那几项。

### 数据结构

```lisp
(defstruct latex-context
  document-class        ; "article" / "book" / ...
  packages              ; (("amsmath" . options) ...)
  environments          ; 环境名 → 支持级别/handler
  commands)             ; 命令名 → 支持级别/handler

(defstruct latex-package-profile
  name                  ; "amsmath"
  environments          ; (("align" :kind :math) ...)
  commands              ; (("\text" :kind :command) ...)
  verbatim-environments ; ("lstlisting" "minted" ...)
  opaque-environments)  ; ("tikz" ...)
```

第一版 `latex-profile.lisp` 内置一小张表即可：

```lisp
(defparameter *builtin-latex-profiles*
  '(("article"
     :environments (("itemize" :kind :semantic)
                    ("enumerate" :kind :semantic)
                    ("equation" :kind :math)))
    ("amsmath"
     :environments (("align" :kind :math)
                    ("gather" :kind :math)
                    ("cases" :kind :math)))
    ("listings"
     :verbatim-environments ("lstlisting"))
    ("verbatim"
     :verbatim-environments ("verbatim" "verbatim*"))
    ("tikz"
     :opaque-environments ("tikzpicture"))))
```

后续可以把它换成 `profiles/*.sexp` 数据文件，或者允许
`~/.eikonal.d/latex-profiles.sexp` 覆盖；第一版不引入用户插件 API。

### 检测与组合

1. 先扫描 preamble 的 `\documentclass[options]{class}`；
2. 收集 `\usepackage[options]{a,b,c}` 和 `\RequirePackage`（只收顶层文档里的）；
3. 按文档类 + 宏包生成 `latex-context`；
4. 同一环境/命令有多个声明时：后加载的宏包覆盖先加载的；文档类提供默认；
5. `\begin{document}` 之后的 `\usepackage` 不合法，但仍按 raw 保留；
6. 不加载 `.sty`、不执行宏包代码，只读名字和选项。

### 未知宏包/环境

默认策略：

```text
未知环境 → :opaque，整块 raw
未知命令 → :command，命令和参数保留 raw
未知数学环境 → 保守按普通环境，若内部括号不平衡则降级为 raw
```

原则是：**未知不等于错误**。导入可以先成功，diagnostics 里报告
`:unknown-package` / `:unknown-environment`，导出仍按 raw 还原。

如果未知环境恰好是 verbatim 类，普通扫描可能误判；第一版允许在文件里加显式提示：

```tex
% eikonal: verbatim-environment mycode
\begin{mycode}
...
\end{mycode}
```

这只是兜底，不是主要机制；主要机制仍是 profile。

### 与 writer 的关系

- 未编辑块导出时直接写 `tex-block-raw`，profile 不参与；
- 将来 canonical writer 用 profile 决定如何重新生成命令/环境；
- 不自动增删 `\usepackage`，也不把未知宏包“清理”掉；
- profile 只影响解析和语义投影，不影响源保持。

### 模块边界

第一版把 `latex-profile.lisp` 放在 `eikonal.latex` 内，不单独拆成 ASDF 系统。
只有当它需要独立版本、用户扩展或大量数据文件时，再考虑
`eikonal.latex.profiles` 独立系统；不要一开始就为“宏包插件”造一套框架。

## 6. 扫描与解析

### 6.1 scanner

单遍字符扫描，状态：

- normal：文本、控制序列、`{`/`}`、`$`、`%`、`&`、`\\`；
- comment：`%` 到行尾；
- math：`$...$`、`\(...\)`、`\[...\]`；
- verbatim：`\begin{verbatim}` / `lstlisting` / `minted` 等，直到对应 `\end`。

token 至少要有：

```text
text, control-sequence, begin-group, end-group, math-shift,
comment, alignment, line-break, begin-environment, end-environment
```

第一版可以只做“块切分”需要的 token，不必为每个命令建完整参数语法。

### 6.2 block reader

规则：

1. 第一个 `\begin{document}` 之前是 preamble，原样保存；
2. 顶层空行切段落；
3. 行首 `\part` / `\chapter` / `\section` / `\subsection` / `\subsubsection` /
   `\paragraph` / `\subparagraph`（可带 `*`）单独成块；
4. `\begin{...}` ... `\end{...}` 配平成环境块；verbatim 类原样；
5. `\[...\]`、`$$...$$`、`equation`/`align` 等环境成 math 块；
6. 其余顶层内容成 paragraph 或 raw 块；
7. `\end{document}` 之后是 tail，原样保存。

未知命令不展开、不解释，留在块的 raw 里。

## 7. 写出

### 7.1 AST → TeX

```lisp
(defun tex-block->source (block)
  (or (tex-block-raw block)
      (error "block 没有 raw；第一版不允许无源块")))
```

`tex-document->source`：

```text
preamble + body + tail
```

第一版不做 canonical 重排；块之间保留原块里的换行，块外只补必要的空行。

### 7.2 `.eikon` → TeX

遍历页面元素：

```lisp
(stringp element)        → 直接写
(eq element :line)       → 写换行
(tex-block-p element)    → 写 (tex-block-raw element)
```

遇到不认识的元素：

- 默认报 `latex-export-error`，说明哪个元素/类写不出去；
- 可选 `:ignore-unknown t` 跳过并收集诊断（给交互命令用）。

## 8. 命令与模式

### 8.1 函数

```lisp
tex-source->eik-page       ; string -> `.eikon` 页面（或 simple-document）
eik-page->tex-source       ; `.eikon` 页面 -> string
tex-file->eik-file         ; 路径 -> 路径
eik-file->tex-file         ; 路径 -> 路径
```

### 8.2 命令

```text
M-x latex-import
  读 .tex，默认写到同名 .eikon；C-u 时问输出路径。

M-x latex-export
  读 .eikon，默认写到同名 .tex；C-u 时问输出路径。

M-x latex-import-buffer
  把当前 .tex 缓冲区导入成新的 .eikon 缓冲区。

M-x latex-export-buffer
  把当前 .eikon 缓冲区导出成新的 .tex 缓冲区。
```

第一版只要求前两个；buffer 版本是后续便利命令。

### 8.3 模式

`latex-mode`：

- 用于 `.tex` / `.ltx` 文件；
- 第一版用 fundamental 视图，不加语法高亮；
- 文件类型关联由清单的 `:modes` / `:file-types` 提供；
- 后续再加命令高亮、环境折叠和 `C-c C-e` 导出。

## 9. 与 eikonal 的 API 边界

当前 `eikonal.api` 导出了 document 构造器、renderer 协议和命令/模式宏，但**没有**
`.eikon` 页面读写入口。`eikonal.base` 有：

```lisp
load-document
document-elements
write-document-to-stream
document-of-buffer
```

若包直接依赖 `eikonal.base`，会违反“包只用公共 API”的边界。建议先给 API 补三个最小
入口：

```lisp
eikonal.api:load-eik-document      ; path -> 页面对象/元素
eikonal.api:eik-document-elements  ; 页面对象 -> 元素
eikonal.api:write-eik-document     ; path + 元素/页面 -> 文件
```

这样 `eikonal.latex` 只依赖 `eikonal.api`，仍然能被单独构建和审计。

如果暂时不改 API，第一版可以把 `eikonal.base` 作为**明确的临时依赖**，但在
`eikonal.latex.asd` 和 README 里标注，等 API 补齐后移除。不要把临时依赖藏起来。

## 10. 测试

### 10.1 fixtures

```text
tests/fixtures/simple.tex        ; 段落、空行
tests/fixtures/preamble.tex      ; documentclass/usepackage
tests/fixtures/sections.tex      ; part/chapter/section/subsection
tests/fixtures/formatting.tex    ; emph/textbf/texttt
tests/fixtures/math.tex          ; $...$、\[...\]、equation
tests/fixtures/verbatim.tex      ; verbatim/lstlisting
tests/fixtures/unknown.tex       ; 未知命令/环境
tests/fixtures/comments.tex      ; % 注释
tests/fixtures/nested.tex        ; 嵌套环境/括号
tests/fixtures/unbalanced.tex    ; 诊断用例
```

### 10.2 断言

- `tex -> eik -> tex` 对未修改输入逐字节一致（换行统一 LF）；
- preamble 和 `\end{document}` 之后的内容保持原样；
- 未知命令/环境原样保留；
- 不平衡括号/未闭合环境产生诊断，但仍能导出；
- `.eikon` 里没有无法 `make-load-form` 的对象；
- `.eikon` 文件能按 eikonal 页面加载（需要包已加载）；
- 导出遇到未知页面对象时明确报错。

### 10.3 测试入口

```sh
sbcl --non-interactive --load tests/check-latex.lisp
```

包独立测试；如果最终进主仓，再把 `check-latex` 接进 `dev/check-all.sh`。

## 11. 里程碑

### Phase 0：本设计

- 定 AST、`.eikon` 表示、往返契约、API 边界。

### Phase 1：无损往返（第一版）

- scanner + 顶层块 reader；
- `tex-block` 对象 + `make-load-form`；
- `tex-source->eik-page` / `eik-page->tex-source`；
- `.eikon` 写入文件；
- fixtures 的精确往返；
- 不做 GUI 编辑、不做语义渲染。

### Phase 2：命令与模式

- `latex-import` / `latex-export`；
- `latex-mode` 与文件类型；
- 包清单、安装、审计。

### Phase 3：语义投影

- paragraph → text-run；
- section → heading 对象/样式；
- 已知 inline 命令 → inline object；
- math → eikonal.math object（需要 math 包）；
- 未知内容继续 `tex-block` 兜底。

### Phase 4：编辑与 canonical writer

- 已编辑节点不再用 raw；
- 文本转义（`%`、`_`、`{`、`}`、`\`）；
- 导出 canonical TeX；
- 编辑前后 diff/诊断。

## 12. 需要确认的决策

1. **第一版是否坚持 lossless-first？** 推荐是；否则往返不可靠。
2. **`.eikon` 是否接受“块对象容器”而不是原生 text-run？** 推荐是，语义层后续替换。
3. **是否先给 `eikonal.api` 补 `.eikon` 读写入口？** 推荐是；否则包要临时依赖 `eikonal.base`。
4. **数学第一版是否保留 raw？** 推荐是；避免把 TeX 数学解析成 eikonal.math 的负担。
5. **`\input` / `\include` 第一版是否展开？** 推荐不展开，保留 raw；后续作为可选 resolver。

## 13. 最终做到什么程度合适

### 13.1 目标不是“支持 LaTeX”，而是“读懂常见文档，永不丢源”

建议把最终目标定成：

> **LaTeX2e 常见学术文档的结构化导入器，而不是 LaTeX 实现。**

三个最终保证：

1. **任何 UTF-8 `.tex` 都能导入/导出，不损坏源**；不认识的构造原样保留。
2. **常见结构变成可读、可编辑的 eik 文档**：章节、段落、列表、引用、verbatim、
   数学块、图表标题。
3. **复杂内容降级为 opaque/raw，而不是失败**：TikZ、minted、算法、复杂表格、
   自定义宏包都可以整块保留。

### 13.2 最终支持包络

| 类别 | 最终目标 | 说明 |
| --- | --- | --- |
| 文档类 | `article` / `book` / `report` | semantic；其他文档类可 opaque 或按 article 处理 |
| 章节 | part/chapter/section/subsection/paragraph + `*` | semantic |
| 段落/换行/注释 | 常用形式 | semantic，保留空白语义 |
| 列表 | itemize/enumerate/description | semantic；enumitem 选项可 metadata |
| 引用/居中/缩进 | quote/quotation/center/flushleft/flushright | semantic 或块级 opaque |
| inline | emph/textbf/textit/texttt/underline/textsc | semantic inline object |
| 链接 | href/url/hyperref | semantic link；其余选项 metadata |
| 脚注 | footnote/marginpar | 结构化对象，内容可读 |
| verbatim | verbatim/listings/minted | verbatim 扫描；内容保留 raw |
| 数学 | `$...$`、`\[...\]`、equation/align/gather/cases | **原子 math 对象**，内容 raw；不排版 |
| 图表 | figure/table + caption/label | 结构化 opaque：caption/label 可读，body raw |
| 表格 | tabular/tabularx/longtable/booktabs | 建议保持 opaque；以后可做基础行列语义 |
| 参考文献 | thebibliography/cite/ref/label + `\bibliography` | cite/bibliography 语法可结构化；条目数据来自 `eikonal.ebib` |
| 复杂包 | tikz/algorithm2e/custom | opaque 整块 raw |
| preamble | documentclass/usepackage/newcommand | 原样保留，不增删、不重排 |
| input/include | 不展开 | 原样保留；以后可做显式 resolver |

### 13.3 不做完整的部分

明确不追求：

- TeX 宏展开、`\def`、catcode、条件编译；
- `.sty`/`.cls` 执行；
- BibTeX 文献表排版 / `.bst` 执行；文献数据库由 `eikonal.ebib` 管；
- 不运行 `bibtex`/`biber`；`.bbl` 由本包直接生成（见 §14.5）
- 字体、页面布局、PDF 生成；
- TikZ/算法/化学公式的语义渲染；
- 把任意数学公式转成 eikonal.math 的结构化公式；
- 完整支持所有 LaTeX 宏包。

这些不是“以后补一下”的缺口，而是**产品边界**。
如果把它们都算进来，这个包就变成 TeX 引擎，不再是编辑器包。

### 13.4 判断“做到位”的验收标准

建议用下面几条作为最终验收，而不是“支持多少宏包”：

1. **Lossless**：一组代表文档 `tex → eik → tex`，未编辑内容逐字节一致（换行统一 LF）。
2. **No silent loss**：不认识的命令/环境进入 raw 或 diagnostics，绝不静默丢弃。
3. **Readable**：普通 article 的标题、段落、列表、公式、图表标题能正常阅读。
4. **Editable**：段落/标题/列表文字能改；复杂节点标记为 atomic，不能误改。
5. **Exportable**：支持子集导出的 `.tex` 能通过 `pdflatex`（本机有 TeX 时）编译。
6. **Robust**：损坏括号、未知宏包、超大文件不崩溃；诊断可定位。
7. **No execution**：导入永远不执行 TeX 或 `.sty`。

### 13.5 推荐停止点

**停在“结构化导入 + opaque 兜底 + 无损往返”，不要继续做 TeX 兼容层。**

继续投入的优先级应该是：

1. 无损兜底和诊断；
2. 标准结构（section/paragraph/list/verbatim/math）；
3. 常见学术宏包 profile（amsmath/graphicx/hyperref/listings/booktabs 等）；
4. 图表/表格的“结构化 opaque”；
5. 编辑后的 canonical writer；
6. 更多 profile 只在真实 fixture 需要时加。

做到这里，普通论文/报告/讲义可以读、可以改、可以导回；复杂内容保持原样。
这就是合适的最终程度。


## 14. 参考文献与 eikonal.ebib

LaTeX 包只负责 **LaTeX 侧语法**，文献数据库由 `eikonal.ebib` 负责。

### 14.1 依赖

- ASDF：`eikonal.latex` 依赖 `eikonal.ebib` 核心系统；
- 不依赖 `eikonal.ebib.ui`；
- 包清单：`:requires (("ebib" ">=0.1"))`；
- 只导入不含引用的 `.tex` 时，ebib 仍作为包依赖存在，但不会加载 UI。

### 14.2 解析

`eikonal.latex` 识别并保留：

```text
\cite \citep \citet \citealp \citeauthor \citeyear \nocite
\autocite \parencite \textcite \footcite \supercite
\bibliography{a,b}
\addbibresource{refs.bib}
\bibliographystyle{plain}
thebibliography / \bibitem{key}
```

在 `.eikon` 中变成 latex 侧对象：

```lisp
(latex:make-latex-citation
 :command "cite"
 :keys '("knuth1984")
 :pre nil :post nil
 :raw "\\cite{knuth1984}")

(latex:make-latex-bibliography
 :kind :bibtex
 :resources '("refs")
 :raw "\\bibliography{refs}")
```

- 对象归 `eikonal.latex`，因为 `\cite` 是 LaTeX 语法；
- `.eikon` 只存 key/命令/raw，不复制完整文献条目；
- 有 ebib 数据库时，渲染层可以显示 `Author Year`；没有时显示 key；
- 找不到 key → `:missing-citation-key` 诊断，不丢 raw；
- 导出时未编辑 citation 写 raw，编辑过的用 canonical backend。

### 14.3 引用插入

`eikonal.latex` 向 `eikonal.ebib` 注册 `:latex` citation backend：

```text
\cite{key}
\citep[pre][post]{key1,key2}
```

ebib 不依赖 latex；它只调用注册的 backend。`eikonal.latex` 也不依赖 ebib UI；
从 LaTeX 缓冲区打开/选择条目由 ebib UI 或 latex 命令显式调用。

### 14.4 直接导出 `.bbl`（已实现）

> 实现状态：已接 `eikonal.ebib` 核心。`write-latex-bbl` 默认从 ebib 条目生成
> classic `thebibliography`；`plain` / `unsrt` numeric 已支持，缺失 .bib / key
> 会 signal `latex-bibliography-error`，不会写空 `.bbl`。覆盖入口仍是
> `register-latex-bbl-writer`。见 §15.4。

**导出 `.eikon` 为 LaTeX 时，同时生成 `<jobname>.bbl`；不运行 `bibtex` / `biber`。**

第一版的范围：

- 目标格式：classic LaTeX 的 `thebibliography`，即 `\begin{thebibliography}...\end{thebibliography}`；
- 文件路径：与 `.tex` 同目录的 `<jobname>.bbl`，不是 `<bibfile>.bbl`；
- 数据来源：遍历 `.eikon` 里的 citation，按 `\bibliography` / `\addbibresource` 的资源名从
  `eikonal.ebib` 取条目；
- `\nocite{*}`：包含数据库里所有条目；`\nocite{key}`：包含指定条目；
- 未解析到的 key：导出诊断 + 失败，不生成占位条目；
- 样式：第一版支持 `plain` / `unsrt` 的 numeric 输出；
  - `unsrt`：按正文引用顺序；
  - `plain`：按 author/year 排序；
  - `alpha` / `abbrv` / 自定义 `.bst`：第一版不完整支持，给 warning 或退回 numeric；
- 字段值原样写入 `.bbl`（它们是 LaTeX 片段，不做额外转义）；
- `.eikon` 不复制完整条目；导出时要求对应 `.bib` 仍可读。若 `.bib` 缺失，导出报诊断。

明确不在第一版：

- biblatex 内部 `.bbl` 格式（版本相关，单独设计；第一版对 biblatex 源给诊断）；
- `.bst` 解释器；
- `alpha` 标签、复杂样式；
- 把完整 `.bib` 快照嵌进 `.eikon`。

### 14.5 不做的部分

- 不运行 `bibtex` / `biber`；
- 不解析 `.bst`；
- 不把完整 `.bib` 内容嵌进 `.eikon`；
- 不实现 biblatex 的 `.bbl`（第一版）。

## 15. 第一版实现记录（2026-10）

### 15.1 已实现

```text
eikonal.latex/
  eikonal.latex.asd
  packages.lisp
  tex-ast.lisp
  latex-profile.lisp
  latex-physics.lisp
  tex-scanner.lisp
  tex-reader.lisp
  tex-writer.lisp
  latex-bibliography.lisp
  eik-bridge.lisp
  render.lisp
  mode.lisp
  commands.lisp
  eikonal-package.sexp
  tests/check-latex.lisp
  tests/fixtures/*.tex
```

- **无损往返**：`parse-tex-source` 切出 preamble/body/tail；每个 `tex-block`
  保存精确源片段；`tex-document->source` 只做拼接。18 个 fixture 全部
  `source -> AST -> source` 逐字节一致（CRLF 归一为 LF）。
- **顶层块**：章节、段落（空行分界）、环境、行间数学、verbatim、注释、raw
  空白。未知环境按 opaque 保留，未知命令/宏包不丢弃。
- **扫描器**：文本、空白、换行、控制序列、控制符号、括号、可选参数括号、数学
  shift、注释、`&`、`\\`、`\verb`/`\lstinline`/`\mintinline`、`\begin`/`\end`。
- **preamble context**：documentclass（含 options）、usepackage/RequirePackage
  （含 options、逗号列表）、`\bibliography`/`\addbibresource`、`% eikonal:`
  指令；按“类 → 包 → 指令”的顺序合并能力表。
- **profile 表**：article/book/report、amsmath/mathtools、amssymb、graphicx、
  hyperref、listings、minted、verbatim、comment、tikz、pgfplots、algorithm2e、
  booktabs、longtable、tabularx、biblatex、natbib、siunitx 等。未知环境默认
  opaque。
- **physics.sty**：见 §15.3。
- **`.eikon`**：`tex-source->eik-page` 支持 `:blocks`（默认，每块一个
  `tex-block`，preamble/tail 也是块）和 `:document`（一个
  `latex-document` 容器，供预览绘制）。`write-eik-file` 写
  `;;; eikonal-version: 1`、`(asdf:load-system "eikonal.latex")` 和页面形式。
- **模式/命令**：`latex-mode`（`.tex`/`.ltx`/`.latex`）、`M-x latex-import`、
  `M-x latex-export`、`M-x latex-preview`、`M-x latex-physics-report`；运行时
  包登记。
- **诊断**：未闭合环境、未闭合行间数学、括号不平衡、缺 document 包装、未知
  宏包/环境（info）、physics 命令未加载（warning）、physics 参数不足/未闭合。
- **citation 语法**：`\cite`/`\citep`/`\citet`/`\nocite`/biblatex 命令的
  key、可选参数和 raw；`:latex` citation backend 注册到 ebib。
- **`.bbl`**：`eikonal.ebib` 加载资源（相对 `.tex` 目录），按 `plain`/`unsrt`
  选条目，生成 classic `thebibliography`；`\nocite{*}`、缺 key、缺 `.bib`、
  biblatex 源都有明确处理。

### 15.2 与设计的差异

1. **`.eikon` 页面含 preamble/tail 块**。§5.1 只画了正文块；若不加这两个块，
   `.eikon -> .tex` 会丢导言区和 tail。实现把它们也做成 `tex-block`
   (`:kind :preamble` / `:kind :raw`)，导出仍是纯拼接。
2. **新增 `latex-document` 容器**。逐块对象在缓冲区里会排成一行；预览需要
   纵向堆叠，所以提供 `:document` 页面形状。默认 `.eikon` 仍是逐块。
3. **临时依赖 `eikonal.base`**。公共 API 还没有 `.eikon` 读写入口；实现直接使用
   `base:document`、`base:document-form`、`base:load-document`。等 §9 的三个
   API 入口补齐后移除。
4. **画布是预览**。`tex-block` 的 `inline-object` 只画只读文本；块内字符不可
   编辑，导出永远用 raw。
5. **`.bbl` 是直接生成，不是 BibTeX 运行**。条目来自 ebib，`plain`/`unsrt`
   输出 numeric；不支持 `.bst`、`alpha` 标签和 biblatex 的版本相关 `.bbl`。
6. **分块不追求完整 TeX 语义**。段落边界依赖空行与顶层环境/章节；在 group
   内或跨环境的极端排版不保证与 TeX 的段落规则一致，但源永远不丢。
7. **清单声明 ebib 依赖**。`eikonal.latex` 的 ASDF 与包清单都要求
   `eikonal.ebib`；`.bbl` 的默认后端直接使用它。

### 15.3 physics.sty 支持

`physics` 不是每个宏包一个插件的做法，而是“profile 表 + 一个专用参数读取器”：

- 表：`*physics-commands*`，命令名保留大小写（`\Tr`/`\tr`、`\Bqty`/`\bqty`
  不合并），每项带 `:kind`、参数个数、可选参数、`\big`/`\left` 等尺寸前缀、
  display 模板；
- 读：`physics-read-call` 识别
  - 花括号参数：`\bra{a}`、`\dv{f}{x}`、`\mel{A}{n}{m}`；
  - 定界符参数：`\qty(...)`、`\qty[...]`、`\qty\{...\}`、`\abs|x|`、
    `\norm\|x\|`、`\qty\langle...\rangle`，支持嵌套同形括号与注释；
  - 可选参数：`\dv[2]{f}{x}`、`\pdv[2]{f}{x}`；
  - 星号与尺寸前缀：`\qty*`、`\qty\Big(...)`、`\qty\left(...\right)`；
- 预览：`physics-call->display` 生成
  `\dv[2]{f}{x} → d²f/dx²`、`\braket{a}{b} → ⟨a|b⟩`、
  `\pdv{f}{x}{y} → ∂²f/∂x∂y`、`\ev{A}{n} → ⟨n|A|n⟩`；
  `physics-preview-string` 递归展开嵌套调用；
- 诊断：未闭合定界符、参数不足、physics 未加载；
- 导出：**永远 raw**，预览不参与写盘。

测试覆盖 30+ 个 physics 调用、大小写、嵌套定界符、可选参数、malformed 输入。

### 15.4 参考文献与 `.bbl` 支持

`latex-bibliography.lisp` 把 LaTeX 侧的 citation 语法和 ebib 的条目数据接起来：

- 资源：`\bibliography{refs,extra}` 自动补 `.bib`；`\addbibresource` 保留
  原后缀；相对路径按 `.tex` 所在目录解析；
- 风格：`\bibliographystyle{plain}` 按 author/year 排序，
  `\bibliographystyle{unsrt}` 按正文引用顺序；`alpha`/`abbrv`/其他样式退回
  numeric 并给 warning；
- `\nocite{*}` 包含数据库全部条目；`\nocite{key}` 包含指定条目；
- 未解析 key：`latex-bibliography-error` 带 `:keys`，不生成占位条目；
- 缺 `.bib`：`latex-bibliography-error` 带 `:resources`；
- biblatex 源（`\addbibresource` / `\printbibliography`）：明确诊断，不伪造
  版本相关的 `.bbl`；
- 输出：`\begin{thebibliography}{N}` + `\bibitem{key}`；author/title/
  journal/volume/number/pages/publisher/year 等字段原样写入，用
  `\newblock` 分隔；
- 导出顺序：先写 `.tex`，再构建完整 `.bbl` 字符串；失败不留下空/半成品
  `.bbl`。`latex-export-file` 返回 `(values TEX-PATH BBL-PATH)`，`:write-bbl nil`
  可只导出 `.tex`；
- ebib 集成：加载时注册 `:latex` citation backend；`latex-citation-request` /
  `latex-citation-string` 把解析出的 citation 交给 ebib 格式化；单个 optional
  参数按 postnote 处理，两个按 pre/post 处理；
- 覆盖入口：`register-latex-bbl-writer` 可替换默认 ebib 后端。

### 15.5 下一阶段（未做）

- 给 `eikonal.api` 补 `load-eik-document` / `eik-document-elements` /
  `write-eik-document`，移除 `eikonal.base` 临时依赖；
- `alpha` 标签、`.bst` 解释器、biblatex `.bbl`（需要单独设计）；
- 段落/标题的语义投影（Phase 3）；
- 编辑后的 canonical writer（Phase 4）；
- 可选的 continuous preview / 语法高亮。
