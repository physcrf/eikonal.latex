;;; latex-mode: a real major mode for .tex/.ltx files.
;;;
;;; The first version deliberately uses the fundamental view: no syntax
;;; highlighting, no folding.  Import/export and preview are commands; the
;;; package manifest associates the mode with the file types.
(cl:in-package #:eikonal.latex)

(clim:define-command-table latex-table
  :inherit-from (api:fundamental-table))

(api:define-mode latex-mode
    (:description "LaTeX"
     :lighter "TeX"
     :command-table 'latex-table
     :comment-syntax "% ")
  nil)

(api:define-file-type ("tex" "ltx" "latex") latex-mode)
