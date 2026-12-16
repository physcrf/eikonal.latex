;;; Package definition for eikonal.latex.
;;;
;;; The exported surface is split into four layers so tests and future packages
;;; can use the smallest one they need:
;;;
;;;   1. TEX-*     — source slices and the block/diagnostic model (no editor);
;;;   2. LATEX-*   — preamble context + the data-driven package profile table;
;;;   3. PHYSICS-* — the physics.sty call table, argument reader and preview;
;;;   4. page/UI   — .eikon bridge, drawing, latex-mode and commands.
(defpackage #:eikonal.latex
  (:use #:common-lisp)
  (:local-nicknames
   (#:api #:eikonal.editor.api)
   (#:base #:eikonal.base)
   (#:clim #:eikonal.clim))
  (:export
   ;; ------------------------------------------------------------------
   ;; version
   ;; ------------------------------------------------------------------
   #:+latex-version+

   ;; ------------------------------------------------------------------
   ;; AST: documents, blocks, diagnostics
   ;; ------------------------------------------------------------------
   #:tex-document
   #:make-tex-document
   #:tex-document-p
   #:tex-document-source
   #:tex-document-preamble
   #:tex-document-body
   #:tex-document-blocks
   #:tex-document-tail
   #:tex-document-context
   #:tex-document-diagnostics

   #:tex-block
   #:make-tex-block
   #:tex-block-p
   #:tex-block-kind
   #:tex-block-raw
   #:tex-block-children
   #:tex-block-meta
   #:tex-block-start
   #:tex-block-end
   #:tex-block-edited-p
   #:tex-block-title
   #:tex-block-level
   #:tex-block-environment
   #:tex-block-starred-p
   #:tex-block-math-p
   #:tex-block-verbatim-p
   #:tex-block-summary
   #:copy-tex-block

   #:tex-diagnostic
   #:make-tex-diagnostic
   #:tex-diagnostic-p
   #:tex-diagnostic-severity
   #:tex-diagnostic-code
   #:tex-diagnostic-message
   #:tex-diagnostic-start
   #:tex-diagnostic-end
   #:tex-diagnostic-line
   #:tex-diagnostic-column
   #:make-tex-diagnostic-at
   #:tex-line-column

   ;; ------------------------------------------------------------------
   ;; Preamble context and package profiles
   ;; ------------------------------------------------------------------
   #:latex-context
   #:make-latex-context
   #:latex-context-p
   #:latex-context-document-class
   #:latex-context-document-class-options
   #:latex-context-packages
   #:latex-context-package-options
   #:latex-context-directives
   #:latex-context-environments
   #:latex-context-commands
   #:latex-context-verbatim-environments
   #:latex-context-opaque-environments
   #:latex-context-math-environments
   #:latex-context-environment-kind
   #:latex-context-command-info
   #:latex-context-verbatim-environment-p
   #:latex-context-opaque-environment-p
   #:latex-context-math-environment-p
   #:latex-context-physics-p
   #:latex-context-unknown-environments
   #:latex-context-unknown-packages
   #:latex-context-notes

   #:latex-package-profile
   #:make-latex-package-profile
   #:latex-package-profile-p
   #:latex-package-profile-name
   #:latex-package-profile-aliases
   #:latex-package-profile-environments
   #:latex-package-profile-commands
   #:latex-package-profile-verbatim-environments
   #:latex-package-profile-opaque-environments
   #:latex-package-profile-math-environments
   #:latex-package-profile-documentation
   #:find-latex-package-profile
   #:register-latex-package-profile
   #:builtin-latex-profiles
   #:latex-package-profile-names
   #:latex-environment-kind
   #:latex-command-info

   ;; ------------------------------------------------------------------
   ;; Scanner
   ;; ------------------------------------------------------------------
   #:tex-token
   #:tex-token-p
   #:tex-token-kind
   #:tex-token-text
   #:tex-token-start
   #:tex-token-end
   #:tex-token-name
   #:scan-tex

   ;; ------------------------------------------------------------------
   ;; Reader
   ;; ------------------------------------------------------------------
   #:parse-tex-source
   #:tex-source->tex-document
   #:read-tex-file
   #:tex-file->tex-document
   #:tex-plain-title
   #:normalize-newlines

   ;; ------------------------------------------------------------------
   ;; Writer / .eikon bridge
   ;; ------------------------------------------------------------------
   #:tex-document->source
   #:tex-block->source
   #:tex-source->eikon-page
   #:tex-document->eikon-page
   #:write-eikon-file
   #:read-eikon-file
   #:eikon-page->stream
   #:tex-file->eikon-file
   #:eikon-file->tex-file
   #:latex-export-error
   #:latex-export-error-element
   #:latex-bibliography-unavailable
   #:latex-bibliography-unavailable-reason
   #:latex-bibliography-error
   #:latex-bibliography-error-message
   #:latex-bibliography-error-keys
   #:latex-bibliography-error-resources
   #:latex-bibliography-style
   #:latex-bibliography-format
   #:latex-citations
   #:latex-bibliography-resources
   #:write-latex-bbl
   #:register-latex-bbl-writer
   #:latex-bbl-writer
   #:latex-citation-request
   #:latex-citation-string

   ;; ------------------------------------------------------------------
   ;; physics.sty
   ;; ------------------------------------------------------------------
   #:physics-call
   #:physics-call-p
   #:physics-call-command
   #:physics-call-starred-p
   #:physics-call-optional-argument
   #:physics-call-arguments
   #:physics-call-raw
   #:physics-call-start
   #:physics-call-end
   #:physics-call-diagnostics

   #:physics-argument
   #:physics-argument-p
   #:physics-argument-kind
   #:physics-argument-open
   #:physics-argument-close
   #:physics-argument-content
   #:physics-argument-raw
   #:physics-argument-start
   #:physics-argument-end

   #:physics-command-p
   #:physics-command-info
   #:physics-command-names
   #:physics-command-count
   #:physics-read-call
   #:physics-calls-in-string
   #:physics-call->display
   #:physics-call->text
   #:physics-usage
   #:physics-preview-string
   #:physics-package-profile

   ;; ------------------------------------------------------------------
   ;; Objects, rendering, mode, commands
   ;; ------------------------------------------------------------------
   #:make-latex-page
   #:latex-mode
   #:latex-table

   #:latex-import
   #:latex-export
   #:latex-import-file
   #:latex-export-file
   #:com-latex-import
   #:com-latex-export
   #:com-latex-import-buffer
   #:com-latex-preview
   #:com-latex-physics-report

   ;; ------------------------------------------------------------------
   ;; Semantic import internals that tests and callers may inspect
   ;; ------------------------------------------------------------------
   #:tex-macro
   #:make-tex-macro
   #:tex-macro-p
   #:tex-macro-name
   #:tex-macro-nargs
   #:tex-macro-body
   #:tex-macro-optional-default
   #:tex-parse-macros
   #:tex-expand-macros
   #:tex-math-normalize
   #:tex-inline-elements
   #:tex-inline-plain-text
   #:tex-document-metadata))
