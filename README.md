# eikonal.latex

LaTeX ↔ `.eikon` page format for [eikonal](../eikonal/). 七个可安装包之一；
版本/API/系统见 [eikonal 包索引](../eikonal/documentation/package-index.md)。

Status: **implemented (first version)** — lossless import/export, top-level block
objects, a preamble capability table, `physics.sty` command support, `.bbl`
generation from `eikonal.ebib`, `latex-mode` and import/export commands.  The
design is in [docs/design.md](docs/design.md).

Shape:

- package name: `latex`
- ASDF system: `eikonal.latex`
- import: `.tex` → `.eikon`
- export: `.eikon` → `.tex`
- lossless-first: unknown TeX is preserved verbatim, not guessed
- no TeX engine, macro expansion, or PDF preview
- citations and bibliography keys are parsed as LaTeX syntax; `.bbl` is generated
  directly from `eikonal.ebib` entries (no `bibtex`/`biber`)
- LaTeX macro-package support is a small capability/profile table, not a plugin
  per package and not a `.sty` loader
- `physics.sty` commands (`\qty`, `\abs`, `\dv`, `\pdv`, `\braket`, `\mel`,
  `\comm`, `\mqty`, …) are understood by a dedicated argument reader and preview
  expander; export still writes the original source

## What works

```lisp
(asdf:load-system "eikonal.latex")

;; .tex -> .eikon
(eikonal.latex:tex-file->eik-file "paper.tex")

;; .eikon -> .tex
(eikonal.latex:eik-file->tex-file "paper.eikon")

;; Strings, without touching the disk:
(let* ((document (eikonal.latex:parse-tex-source source))
       (page     (eikonal.latex:tex-document->eik-page document)))
  (eikonal.latex:eik-page->tex-source page))
```

Round-trip contract:

```text
normalize-newlines(source) ==
  preamble + concat(block-raw) + tail
```

Every block stores its exact source slice in `tex-block-raw`; the writer never
reconstructs text from semantic metadata.  CRLF is normalized to LF (the only
intentional rewrite).

### Parsed structure

- preamble through `\begin{document}`, body, and tail from `\end{document}`
- line-leading `\part` … `\subparagraph` (starred and optional titles)
- top-level environments, including verbatim/opaque/math profiles
- `\[…\]`, `$$…$$`, `$…$`, `\(…\)`
- full-line comments
- unknown commands, environments and packages are preserved, never dropped

### Package profiles

`latex-profile.lisp` contains a data-driven table: article/book/report, amsmath,
mathtools, graphicx, hyperref, listings, minted, verbatim, tikz, algorithm2e,
booktabs, biblatex/natbib, siunitx, and more.  A profile only records the things
that change scanning/splitting behavior.  Unknown environments default to opaque.

Explicit hints are available when a custom package cannot be recognized:

```tex
% eikonal: verbatim-environment mycode
% eikonal: opaque-environment mydiagram
% eikonal: math-environment mymath
% eikonal: package physics
```

### physics.sty

The `physics` profile is registered by `latex-physics.lisp`.  It contains a
command table (quantities, derivatives, Dirac notation, vectors, commutators,
matrices) and a reader for the package's non-brace arguments:

```tex
\qty(\frac{a}{b})        \qty[\frac{a}{b}]      \qty\{\frac{a}{b}\}
\abs{x}                  \norm{\psi}            \qty\left|x\right|
\dv{f}{x}                \dv[2]{f}{x}          \pdv{f}{x}{y}
\braket{a}{b}            \ketbra{a}{b}          \ev{A}{n}
\mel{A}{n}{m}            \comm{A}{B}            \vb{E}
```

`physics-read-call` parses one call, `physics-calls-in-string` scans a source,
`physics-call->display` produces a compact preview (`\dv[2]{f}{x}` → `d²f/dx²`,
`\braket{a}{b}` → `⟨a|b⟩`), and `physics-preview-string` expands nested calls for
the editor preview.  Import/export never uses the preview text.

`M-x latex-physics-report` lists the physics commands used in the current buffer.
Case-sensitive commands such as `\Tr`/`\tr` and `\Bqty`/`\bqty` remain distinct.

### .eikon representation

`tex-source->eik-page` supports two shapes:

- `:blocks` (default) — one `tex-block` object per top-level block; preamble and
  tail are blocks too, so export is a pure concatenation;
- `:document` — one `latex-document` object that draws as a stacked preview.

Both export to the same source.  `write-eik-file` writes a runnable page:

```lisp
;;; eikonal-version: 3
(asdf:load-system "eikonal.latex")
(eikonal.base:document
 (eikonal.latex:make-tex-block :kind :section :raw "…" …))
```

### Bibliography and `.bbl`

`eikonal.latex` depends on the `eikonal.ebib` core.  Exporting a document with
citations or a bibliography writes a directly usable `<jobname>.bbl` next to the
`.tex`, in the classic `thebibliography` format:

- `\bibliographystyle{plain}` — numeric, sorted by author/year
- `\bibliographystyle{unsrt}` — numeric, citation order
- `\bibliography{refs,extra}` — resources resolve relative to the `.tex` file;
  a missing `.bib` is a clear `latex-bibliography-error`
- `\nocite{*}` — include every entry in the loaded databases
- `\nocite{key}` — include one specific entry
- missing citation keys are reported and no placeholder entry is written
- `alpha`/`abbrv`/other styles currently fall back to numeric `plain` with a warning
- biblatex `.bbl` is version-specific and is diagnosed, not faked

The `.tex` is written before the `.bbl`; a bibliography failure therefore leaves
the `.tex` usable, reports the error, and does not overwrite an existing `.bbl`
(no partial file is left).  Use `(latex-export-file path nil :write-bbl nil)`
for `.tex` only.

The package also registers ebib's `:latex` citation backend:

```lisp
(ebib:citation-string
 (ebib:make-citation-request :keys '("knuth1984") :command "citep"
                             :pre "see" :post "p.~1")
 :backend :latex)
;; => "\\citep[see][p.~1]{knuth1984}"
```

### Mode and commands

- `latex-mode` for `.tex` / `.ltx` / `.latex`
- `M-x latex-import` / `latex-export` (export writes `.tex` and `.bbl`)
- `C-c C-c C-e` export, `C-c C-c C-i` import, `C-c C-c C-p` preview,
  `C-c C-c C-f` physics report
- `M-x latex-preview` opens a read-only stacked preview
- package manifest: `eikonal-package.sexp`

## Tests

```sh
sbcl --non-interactive --load tests/check-latex.lisp
```

The suite covers lossless round-trips for 18 fixtures, preamble context, block
classification, diagnostics, `.eikon` write/load, citation syntax and ebib
formatting, `.bbl` sorting/`\nocite`/missing-key handling, and 30+ physics calls.

## Known limits (deliberate)

- no TeX execution, macro expansion, `\input`/`\include` expansion, or `.sty` loading
- math stays raw; it is not converted to `eikonal.math` objects
- no `bibtex`/`biber` execution and no `.bst` interpreter; `.bbl` is built
  directly from ebib entries
- biblatex's internal `.bbl` format is not implemented
- block editing is not enabled; the first version is a readable object container
- `eikonal.base` is an explicit temporary dependency for `.eikon` page read/write
  until the public API grows those entry points (design §9).

## Files

```text
eikonal.latex.asd
packages.lisp
tex-ast.lisp          AST, blocks, diagnostics
latex-profile.lisp    preamble context and package capability table
latex-physics.lisp    physics.sty commands, argument reader, preview
tex-scanner.lisp      character tokenizer
tex-reader.lisp       preamble/body/tail split and top-level blocks
tex-writer.lisp       AST -> TeX and .eikon page writer
latex-bibliography.lisp  ebib -> .bbl, :latex citation backend
eik-bridge.lisp       AST <-> page, latex-document container
render.lisp           tex-block / latex-document inline objects
mode.lisp             latex-mode and file types
commands.lisp         M-x commands
tests/check-latex.lisp
tests/fixtures/
```
