;;;; eikonal.latex — LaTeX import/export as an eikonal package.
;;;;
;;;; The package is deliberately split along two axes:
;;;;
;;;;   * TeX side: scans and slices source, never executes it;
;;;;   * eikon side:  turns top-level blocks into objects that can live in a page.
;;;;
;;;; EIKONAL.BASE is an explicit temporary dependency: the public API does not
;;;; expose the .eikon page reader/writer yet (see docs/design.md §9).  Everything
;;;; editor-facing still goes through EIKONAL.API.  EIKONAL.EBIB owns the
;;;; bibliography database; LATEX-BIBLIOGRAPHY.LISP turns its entries into .bbl.
(defsystem "eikonal.latex"
  :license "BSD"
  :version "1.0.0"
  :description "LaTeX import/export for eikonal (physics.sty, ebib .bbl)"
  :depends-on ("eikonal.api"
               "eikonal.editor.api"
               "eikonal.clim"
               "eikonal.document"
               ;; eikonal.base 由 eikonal.api 带出；EC1 起不再单独声明。
               "eikonal.ebib"
               "eikonal.ebib.page"
               "eikonal.eikon"
               "eikonal.eikon.generic"
               "eikonal.math"
               "eikonal.image"
               ;; semantic export reuses the core structured exporter
               "eikonal.export/latex")
  :serial t
  :components ((:file "packages")
               (:file "tex-ast")
               (:file "latex-profile")
               (:file "latex-physics")
               (:file "tex-scanner")
               (:file "tex-reader")
               (:file "tex-macros")
               (:file "tex-math-import")
               (:file "tex-writer")
               (:file "latex-bibliography")
               (:file "tex-inline")
               (:file "eikon-bridge")
               (:file "mode")
               (:file "commands")))
