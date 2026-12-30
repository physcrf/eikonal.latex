# eikonal.latex

Semantic LaTeX import and structured LaTeX export for
[eikonal](https://github.com/physcrf/eikonal).

The package scans and parses TeX as data and projects document structure into
eikonal nodes: headings, paragraphs, formulas, cross-references, citations,
bibliographies, figures, tables, lists and verbatim blocks. It never executes
TeX or follows `\input`/`\include`. The reverse direction is delegated to the
core structured LaTeX exporter in `eikonal.export/latex`.

`eikonal.latex` is an installable eikonal package (`latex`, version 1.0.0,
eikonal API 13). It requires the `ebib` package from
[eikonal.knowledge](https://github.com/physcrf/eikonal.knowledge).

English | [简体中文](README.zh-CN.md)

> **Status:** 1.0.0 — active, breaking development. The public eikonal tree does
> not promise API, file-format or behavior compatibility between versions.

## What it does

**`.tex` → `.eikon`**

- Headings `\part` through `\subparagraph` become heading blocks; the hierarchy
  follows the document class (for example a book's `\chapter` is level 1).
  `\label` is attached to the adjacent heading, formula, figure or table;
  `\title`/`\author`/`\affiliation`/`\date` become page fields and body text;
  `abstract` becomes text.
- `\appendix` marks the next heading with `:appendix t`, with numbering from A,
  A.1, etc. Export writes `\appendix` once before that heading.
- Mathematics becomes `eikonal.math` formula objects, including inline and
  display math and environments such as `equation`, `align`, `gather` and
  `multline`. Preamble `\newcommand`/`\def`/`\DeclareMathOperator` definitions
  and common physics.sty calls are expanded.
- `\ref`/`\eqref`/`\cref` become `xref` objects; `\cite` forms become citation
  objects; `\bibliography`/`\addbibresource` become page fields and bibliography
  blocks.
- `figure` + `\includegraphics` becomes figure objects (multiple images are
  split into figures while preserving subfigure captions and labels);
  `tabular` becomes a table block; `itemize`/`enumerate`/`description` become
  list-item blocks; `verbatim`/`lstlisting` become code blocks.
- Inline formatting (`\textbf`, `\emph`, `\texttt`, super/subscripts) becomes
  text-run attributes.

**`.eikon` → `.tex`**

- Uses the core structured exporter. Citations and the bibliography are written
  directly into the `.tex`; no separate `.bbl` is needed.

Import is semantic, not source-faithful. Unknown commands keep their visible
arguments and produce diagnostics; unparseable math falls back to visible text;
unknown TeX environments are kept as code blocks. `tex-document->eikon-page`
and `tex-file->eikon-file` return diagnostics as a second value.

## Commands and mode

`latex-mode` is the major mode for `.tex`, `.ltx` and `.latex` files. The current
version deliberately has no syntax highlighting or folding; it provides
import/export/preview commands and a physics.sty report.

| Command | Default key in `latex-mode` | Effect |
| :--- | :--- | :--- |
| `latex-import` | `C-c C-i` | Import a `.tex` file into a `.eikon` page |
| `latex-export` | `C-c C-e` | Export a `.eikon` page to `.tex` |
| `latex-preview` | `C-c C-p` | Open the current `.tex` buffer as a read-only semantic preview |
| `latex-import-buffer` | | Alias for `latex-preview` in the current version |
| `latex-physics-report` | `C-c C-f` | Report which physics.sty commands the current buffer uses |

The preview is an eikonal document view of the parsed source; it is not a TeX
engine or a PDF preview.

The main Lisp entry points are:

```lisp
(multiple-value-bind (eikon-path diagnostics)
    (eikonal.latex:tex-file->eikon-file "paper.tex")
  (list eikon-path diagnostics))

(eikonal.latex:eikon-file->tex-file "paper.eikon")
```

Also exported: `parse-tex-source`, `tex-document->eikon-page`,
`tex-source->eikon-page`, the TeX AST/reader/writer APIs, and the physics.sty
helpers. See [`eikonal.latex.asd`](eikonal.latex.asd) and the package exports
for the full surface.

## Requirements and installation

The package needs the core `eikonal` checkout, `eikonal.clim` (the ASDF system
depends on it), and `eikonal.knowledge` for `eikonal.ebib` and
`eikonal.ebib.page`. Clone the public checkouts side by side:

```sh
mkdir -p ~/quicklisp/local-projects
cd ~/quicklisp/local-projects
git clone https://github.com/physcrf/eikonal.git
git clone https://github.com/physcrf/eikonal.clim.git
git clone https://github.com/physcrf/eikonal.knowledge.git
git clone https://github.com/physcrf/eikonal.latex.git
git clone https://github.com/physcrf/eikonal.harness.git # default editor workflow
cd eikonal
EIKONAL_PACKAGE_AUTO_LOAD=all ./run.sh
```

`ebib` is distributed inside `eikonal.knowledge/eikonal.ebib`; Quicklisp's
recursive `local-projects` scan (or your ASDF source registry) must see its
systems. The package is discovered through `eikonal-package.sexp`; install or
select `latex` through the package manager (`M-x list-packages`), or use
`EIKONAL_PACKAGE_AUTO_LOAD=all` in a trusted local workspace.

## Scope and limitations

- No TeX engine: no macro execution in the TeX sense, no `\input`/`\include`,
  no shell escape, and no PDF rendering. Only a limited set of preamble macro
  definitions and physics.sty calls are expanded for import.
- No source-fidelity promise. Export is a structured projection; unsupported
  TeX constructs may produce a different but semantically equivalent document.
- `latex-preview` previews the parsed eikonal document, not a TeX-rendered page.
- The mode has no syntax highlighting or folding yet.
- Bibliography handling is direct: citations and the bibliography are written
  into the `.tex`, without a separate `.bbl` step.

## Development and tests

Run the headless checks from the repository root:

```sh
make test
```

The suite needs sibling `eikonal` and `eikonal.knowledge` checkouts and covers
tokenization, parsing, writing, `.eikon` round-trips, physics.sty argument
handling, and inline script/style handling. The tests do not open a window.

## Related

- [physcrf/eikonal](https://github.com/physcrf/eikonal) — editor core, document
  model, math, image support and the structured LaTeX exporter.
- [physcrf/eikonal.knowledge](https://github.com/physcrf/eikonal.knowledge) —
  `eikonal.ebib` and the knowledge-base packages.
- [physcrf/eikonal.clim](https://github.com/physcrf/eikonal.clim) — CLIM/SDL3 GUI.
- [physcrf/eikonal.harness](https://github.com/physcrf/eikonal.harness) — default
  chat/agent runtime for the editor.
- [physcrf/eikonal.pdf](https://github.com/physcrf/eikonal.pdf) — PDF viewing and
  native PDF export.

## License and support

The package is licensed under the BSD 2-Clause License; see
[`LICENSE`](LICENSE). The ASDF system declares `:license "BSD"`.

Issues and pull requests are welcome, but this is a personal project: responses
and merges are not guaranteed. The project is under breaking development;
compatibility with earlier versions is not promised.
