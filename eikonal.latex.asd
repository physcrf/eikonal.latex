;;;; eikonal.latex — LaTeX import/export as an eikonal package.
;;;;
;;;; The package is deliberately split along two axes:
;;;;
;;;;   * TeX side: scans and slices source, never executes it;
;;;;   * eik side:  turns top-level blocks into objects that can live in a page.
;;;;
;;;; EIKONAL.BASE is an explicit temporary dependency: the public API does not
;;;; expose the .eik page reader/writer yet (see docs/design.md §9).  Everything
;;;; editor-facing still goes through EIKONAL.API.  EIKONAL.EBIB owns the
;;;; bibliography database; LATEX-BIBLIOGRAPHY.LISP turns its entries into .bbl.
(defsystem "eikonal.latex"
  :license "BSD"
  :version "0.2.0"
  :description "LaTeX import/export for eikonal (physics.sty, ebib .bbl)"
  :depends-on ("eikonal.api"
               "eikonal.clim"
               "eikonal.base"
               "eikonal.ebib")
  :serial t
  :components ((:file "packages")
               (:file "tex-ast")
               (:file "latex-profile")
               (:file "latex-physics")
               (:file "tex-scanner")
               (:file "tex-reader")
               (:file "tex-writer")
               (:file "latex-bibliography")
               (:file "eik-bridge")
               (:file "render")
               (:file "mode")
               (:file "commands")))
