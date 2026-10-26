# eikonal.latex

LaTeX ↔ eik package for [eikonal](../eikonal/).

Status: **design only** — the framework is specified in [docs/design.md](docs/design.md);
no system is loadable yet.

Planned shape:

- package name: `latex`
- ASDF system: `eikonal.latex`
- import: `.tex` → `.eik`
- export: `.eik` → `.tex`
- lossless-first: unknown TeX is preserved verbatim, not guessed
- no TeX engine, macro expansion, BibTeX execution, or PDF preview in the first version
- citations and bibliography keys are handled through `eikonal.ebib`
- export writes a directly usable `<jobname>.bbl`; no `bibtex`/`biber` run
- LaTeX macro-package support is a small capability/profile table, not a plugin
  per package and not a `.sty` loader

The package is intentionally a normal eikonal package: it will ship with an
`eikonal-package.sexp` and be installable from a local archive.
