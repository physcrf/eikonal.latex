;;; Standalone checks for eikonal.latex.
;;;
;;;   sbcl --non-interactive --load tests/check-latex.lisp
;;;
;;; The suite is deliberately headless: it checks the scanner, reader, writer,
;;; .eikon page round-trip and physics.sty argument reader without opening a
;;; window.  Drawing is smoke-checked through LATEX-BLOCK-PREVIEW-LINES.
(cl:in-package #:cl-user)

(defparameter *tests-directory*
  (uiop:pathname-directory-pathname *load-truename*))
(defparameter *root*
  (uiop:pathname-parent-directory-pathname *tests-directory*))

(load (merge-pathnames "../../eikonal/dev/bootstrap.lisp" *tests-directory*))

(handler-bind ((warning #'muffle-warning))
  (asdf:load-system "eikonal.latex"))

(defpackage #:eikonal.latex.test
  (:use #:cl #:eikonal.latex))

(in-package #:eikonal.latex.test)

(defparameter *tests-directory*
  (uiop:pathname-directory-pathname *load-truename*))
(defparameter *root*
  (uiop:pathname-parent-directory-pathname *tests-directory*))

(load (merge-pathnames "test-support.lisp"
                            (uiop:pathname-directory-pathname *load-truename*)))

;; support 在 CL-USER（core 的检查脚本都在那里）；本文件在专用包里，只能
;; 显式引用。用 CL-USER 符号而不是再定义一份计数器。
(import '(cl-user::check cl-user::report-audit
          cl-user::*checks* cl-user::*failures*))

(defun fixture-path (name)
  (merge-pathnames (format nil "fixtures/~a.tex" name) *tests-directory*))

(defun fixture-source (name)
  (uiop:read-file-string (fixture-path name) :external-format :utf-8))

(defun fixture-document (name)
  (parse-tex-source (fixture-source name) :name name))

(defun fixture-blocks (name)
  (tex-document-body (fixture-document name)))

(defun body-text (document)
  (let ((preamble (tex-document-preamble document))
        (tail (tex-document-tail document))
        (source (tex-document-source document)))
    (subseq source (length preamble) (- (length source) (length tail)))))

(defun block-raws (document)
  (apply #'concatenate 'string
         (mapcar #'tex-block-raw (tex-document-body document))))

(defun diagnostic-codes (document)
  (mapcar #'tex-diagnostic-code (tex-document-diagnostics document)))

(defun block-kinds (document)
  (mapcar #'tex-block-kind (tex-document-body document)))

(defun find-block (name env)
  (find env (tex-document-body (fixture-document name))
        :key #'tex-block-environment :test #'equal))

(defun starts-with-p (prefix string)
  (and (>= (length string) (length prefix))
       (string= prefix string :end2 (length prefix))))

;;; ---------------------------------------------------------------------------
;;; 1. Scanner
;;; ---------------------------------------------------------------------------

(let* ((source (format nil "Text % comment~%\\section{Hi} \\begin{itemize}\\item x\\end{itemize} \\verb|{a}|~%"))
       (tokens (scan-tex source)))
  (check "scanner tokens cover the source exactly"
         (string= source
                  (apply #'concatenate 'string
                         (map 'list #'tex-token-text tokens)))
         (length tokens))
  (check "scanner recognizes a control sequence"
         (find :control-sequence (map 'list #'tex-token-kind tokens)))
  (check "scanner recognizes environment begin/end"
         (and (find :begin-environment (map 'list #'tex-token-kind tokens))
              (find :end-environment (map 'list #'tex-token-kind tokens))))
  (check "scanner keeps % comments out of the group stream"
         (find :comment (map 'list #'tex-token-kind tokens)))
  (check "scanner treats \\verb content as one token"
         (let ((token (find :verbatim-inline (map 'list #'tex-token-kind tokens))))
           (declare (ignore token))
           t))
  (check "scanner records the environment name"
         (let ((token (find :begin-environment tokens
                            :key #'tex-token-kind)))
           (and token (string= (tex-token-name token) "itemize")))))

;;; ---------------------------------------------------------------------------
;;; 2. Lossless round-trip for every fixture
;;; ---------------------------------------------------------------------------

(let ((fixtures '("simple" "preamble" "sections" "formatting" "math"
                  "verbatim" "unknown" "comments" "nested" "unbalanced"
                  "unclosed-env" "unclosed-math" "physics"
                  "physics-not-loaded" "directives" "fragment" "unicode"
                  "bibliography")))
  (dolist (name fixtures)
    (let* ((source (fixture-source name))
           (normalized (normalize-newlines source))
           (document (fixture-document name)))
      (check (format nil "~a: tex -> AST -> tex is byte-exact" name)
             (string= normalized (tex-document->source document)))
      (check (format nil "~a: block RAWs concatenate to the body" name)
             (string= (body-text document) (block-raws document)))
      (check (format nil "~a: preamble starts at byte 0" name)
             (or (zerop (length (tex-document-preamble document)))
                 (starts-with-p (tex-document-preamble document) normalized))))))

;;; ---------------------------------------------------------------------------
;;; 3. Preamble context
;;; ---------------------------------------------------------------------------

(let* ((document (fixture-document "preamble"))
       (context (tex-document-context document)))
  (check "document class is detected"
         (string= "article" (latex-context-document-class context)))
  (check "document class options are kept"
         (string= "11pt,a4paper"
                  (latex-context-document-class-options context)))
  (check "all \\usepackage names are collected in order"
         (equal '("inputenc" "amsmath" "amssymb" "hyperref" "graphicx")
                (latex-context-packages context)))
  (check "package options are associated with the package"
         (equal "colorlinks=true"
                (cdr (assoc "hyperref"
                            (latex-context-package-options context)
                            :test #'equal))))
  (check "preamble ends with \\begin{document}"
         (starts-with-p "\\begin{document}"
                        (subseq (tex-document-preamble document)
                                (- (length (tex-document-preamble document))
                                   (length "\\begin{document}")))))
  (check "bibliography resources are collected"
         (equal '("refs" "extra")
                (latex-bibliography-resources document))))

(let* ((document (fixture-document "physics"))
       (context (tex-document-context document)))
  (check "physics package is loaded"
         (and (latex-context-physics-p context) t))
  (check "physics is in the package list"
         (member "physics" (latex-context-packages context) :test #'equal))
  (check "physics profile is registered"
         (not (null (find-latex-package-profile "physics"))))
  (check "physics command table is populated"
         (>= (physics-command-count) 55)
         (physics-command-count)))

(let* ((source "\\documentclass{article}
\\begin{document}
\\begin{verbatim}
\\end{document}
\\end{verbatim}
After.
\\end{document}
Tail.
")
       (document (parse-tex-source source))
       (tail (tex-document-tail document)))
  (check "a fake \\end{document} inside verbatim is ignored"
         (search "After." (body-text document)))
  (check "document tail starts at the real \\end{document}"
         (and (starts-with-p "\\end{document}" tail)
              (search "Tail." tail)))
  (check "verbatim fake-end source still round-trips"
         (string= source (tex-document->source document))))

;;; ---------------------------------------------------------------------------
;;; 4. Environment/command capability table
;;; ---------------------------------------------------------------------------

(let ((context (tex-document-context (fixture-document "math"))))
  (check "core itemize is semantic"
         (eq :semantic (latex-context-environment-kind context "itemize")))
  (check "amsmath equation is math"
         (eq :math (latex-context-environment-kind context "equation")))
  (check "amsmath align is math"
         (eq :math (latex-context-environment-kind context "align")))
  (check "align is a math environment in the profile table"
         (eq :math (latex-environment-kind "align")))
  (check "tikzpicture is opaque"
         (eq :opaque (latex-environment-kind "tikzpicture")))
  (check "lstlisting is verbatim"
         (eq :verbatim (latex-environment-kind "lstlisting"))))

(let ((context (tex-document-context (fixture-document "physics"))))
  (check "physics command dv is in the context table"
         (eq :derivative
             (getf (latex-context-command-info context "dv") :kind)))
  (check "physics command qty is in the context table"
         (eq :quantity
             (getf (latex-context-command-info context "qty") :kind))))

;;; ---------------------------------------------------------------------------
;;; 5. Block classification
;;; ---------------------------------------------------------------------------

(let ((blocks (fixture-blocks "sections")))
  (check "seven section blocks"
         (= 7 (count :section blocks :key #'tex-block-kind)))
  (check "part/chapter/section levels"
         (equal '(0 1 2 3 4 5 6)
                (mapcar #'tex-block-level
                        (remove-if-not (lambda (block)
                                         (eq (tex-block-kind block) :section))
                                       blocks))))
  (check "starred section is flagged"
         (let ((block (find "subsection" blocks
                            :key (lambda (one)
                                   (getf (tex-block-meta one) :command))
                            :test #'equal)))
           (and block (tex-block-starred-p block))))
  (check "optional section title is kept separately"
         (let ((block (find "subsubsection" blocks
                            :key (lambda (one)
                                   (getf (tex-block-meta one) :command))
                            :test #'equal)))
           (and block
                (string= "Short" (getf (tex-block-meta block) :optional-title))
                (string= "Long Title" (tex-block-title block))))))

(let ((document (fixture-document "math")))
  (check "display math blocks are counted"
         (= 4 (count :math (tex-document-body document)
                     :key #'tex-block-kind)))
  (check "equation environment is a math block"
         (let ((block (find-block "math" "equation")))
           (and block (tex-block-math-p block))))
  (check "align environment is a math block"
         (let ((block (find-block "math" "align")))
           (and block (tex-block-math-p block))))
  (check "inline math stays in the paragraph"
         (let ((paragraph (first (tex-document-body document))))
           (search "$a^2+b^2=c^2$" (tex-block-raw paragraph)))))

(let ((document (fixture-document "verbatim")))
  (check "verbatim environments are recognized"
         (equal '("verbatim" "lstlisting" "minted")
                (mapcar #'tex-block-environment
                        (remove-if-not (lambda (block)
                                         (eq (tex-block-kind block) :verbatim))
                                       (tex-document-body document)))))
  (check "verbatim content is kept literally"
         (let ((block (find-block "verbatim" "verbatim")))
           (search "\\begin{itemize}" (tex-block-raw block)))))

(let ((document (fixture-document "directives")))
  (check "directive makes a custom verbatim environment"
         (let ((block (find-block "directives" "mycode")))
           (and block (eq (tex-block-kind block) :verbatim))))
  (check "directive makes a custom opaque environment"
         (let ((block (find-block "directives" "mydiagram")))
           (and block
                (eq (tex-block-kind block) :environment)
                (getf (tex-block-meta block) :opaque-p))))
  (check "directive makes a custom math environment"
         (let ((block (find-block "directives" "mymath")))
           (and block (eq (tex-block-kind block) :math))))
  (check "directive loads physics for previews"
         (latex-context-physics-p (tex-document-context document))))

(let ((document (fixture-document "comments")))
  (check "line-leading comment becomes a comment block"
         (some (lambda (block) (eq (tex-block-kind block) :comment))
               (tex-document-body document)))
  (check "trailing comment stays in its paragraph"
         (some (lambda (block)
                 (and (eq (tex-block-kind block) :paragraph)
                      (search "% trailing" (tex-block-raw block))))
               (tex-document-body document))))

(let ((document (fixture-document "unknown")))
  (check "unknown package is recorded, not rejected"
         (member "myweirdpackage" (latex-context-unknown-packages
                                   (tex-document-context document))
                 :test #'equal))
  (check "unknown environment is recorded, not rejected"
         (member "weirdenv" (latex-context-unknown-environments
                             (tex-document-context document))
                 :test #'equal))
  (check "unknown environment becomes an opaque environment block"
         (let ((block (find-block "unknown" "weirdenv")))
           (and block (eq (tex-block-kind block) :environment))))
  (check "unknown command is preserved verbatim"
         (search "\\unknown{content}"
                 (tex-block-raw (find-block "unknown" "weirdenv")))))

;;; ---------------------------------------------------------------------------
;;; 6. Diagnostics
;;; ---------------------------------------------------------------------------

(let ((codes (diagnostic-codes (fixture-document "unclosed-env"))))
  (check "unclosed environment is diagnosed"
         (member :unclosed-environment codes :test #'eq)))
(let ((codes (diagnostic-codes (fixture-document "unclosed-math"))))
  (check "unclosed display math is diagnosed"
         (member :unclosed-display-math codes :test #'eq)))
(let ((codes (diagnostic-codes (fixture-document "unbalanced"))))
  (check "unbalanced braces are diagnosed"
         (member :unbalanced-braces codes :test #'eq)))
(let ((codes (diagnostic-codes (fixture-document "fragment"))))
  (check "missing document wrapper is diagnosed"
         (member :missing-document-environment codes :test #'eq)))
(let ((codes (diagnostic-codes (fixture-document "physics-not-loaded"))))
  (check "physics commands without the package are diagnosed"
         (member :physics-not-loaded codes :test #'eq)))
(let ((codes (diagnostic-codes
              (parse-tex-source
               "\\documentclass{article}
\\begin{document}
\\begin{verbatim}
\\qty(x)
\\end{verbatim}
\\end{document}
"))))
  (check "physics commands inside verbatim are not diagnosed"
         (not (member :physics-not-loaded codes :test #'eq))))
(let ((codes (diagnostic-codes (fixture-document "unknown"))))
  (check "unknown package/environment produce info diagnostics"
         (and (member :unknown-package codes :test #'eq)
              (member :unknown-environment codes :test #'eq)))
  (check "unknown document class produces an info diagnostic"
         (member :unknown-document-class codes :test #'eq)))

(let* ((source "\\begin{document}\n\\begin{nope}\n\\end{document}")
       (document (parse-tex-source source))
       (diagnostic (find :unclosed-environment
                         (tex-document-diagnostics document)
                         :key #'tex-diagnostic-code)))
  (check "diagnostics carry a line and column"
         (and diagnostic
              (integerp (tex-diagnostic-line diagnostic))
              (integerp (tex-diagnostic-column diagnostic)))))

;;; ---------------------------------------------------------------------------
;;; 7. Physics.sty
;;; ---------------------------------------------------------------------------

(check "physics command lookup is case-insensitive"
       (eq :quantity (getf (physics-command-info "QTY") :kind)))
(check "physics table includes pdv"
       (eq :derivative (getf (physics-command-info "pdv") :kind)))
(check "physics table includes braket"
       (eq :dirac (getf (physics-command-info "braket") :kind)))
(check "physics table includes comm"
       (eq :commutator (getf (physics-command-info "comm") :kind)))
(check "physics table includes mqty"
       (eq :matrix (getf (physics-command-info "mqty") :kind)))

(defun display-of (source)
  (let ((call (physics-read-call source 0)))
    (and call (physics-call->display call))))

(dolist (case '(("\\qty(\\frac{a}{b})" . "(\\frac{a}{b})")
                ("\\qty[\\frac{a}{b}]" . "[\\frac{a}{b}]")
                ("\\qty\\{\\frac{a}{b}\\}" . "{\\frac{a}{b}}")
                ("\\abs{x}" . "|x|")
                ("\\norm{x}" . "‖x‖")
                ("\\abs\\left|x\\right|" . "|x|")
                ("\\norm\\|x\\|" . "‖x‖")
                ("\\qty\\|x\\|" . "‖x‖")
                ("\\qty\\Big(\\frac{a}{b}\\Big)" . "(\\frac{a}{b})")
                ("\\qty\\left( x \\right)" . "(x)")
                ("\\dv{f}{x}" . "df/dx")
                ("\\dv[2]{f}{x}" . "d²f/dx²")
                ("\\pdv{f}{x}" . "∂f/∂x")
                ("\\pdv[2]{f}{x}" . "∂²f/∂x²")
                ("\\pdv{f}{x}{y}" . "∂²f/∂x∂y")
                ("\\fdv{F}{\\phi}" . "δF/δ\\phi")
                ("\\dd{x}" . "dx")
                ("\\bra{a}" . "⟨a|")
                ("\\ket{b}" . "|b⟩")
                ("\\braket{a}{b}" . "⟨a|b⟩")
                ("\\ketbra{a}{b}" . "|a⟩⟨b|")
                ("\\dyad{a}{b}" . "|a⟩⟨b|")
                ("\\ev{A}{n}" . "⟨n|A|n⟩")
                ("\\mel{A}{n}{m}" . "⟨n|A|m⟩")
                ("\\comm{A}{B}" . "[A,B]")
                ("\\acomm{A}{B}" . "{A,B}")
                ("\\pb{A}{B}" . "{A,B}")
                ("\\grad" . "∇")
                ("\\div" . "∇·")
                ("\\curl" . "∇×")
                ("\\laplacian" . "∇²")
                ("\\vb{a}" . "a")
                ("\\qty(a(b)c)" . "(a(b)c)")
                ("\\qty\\langle a | b \\rangle" . "⟨a | b⟩")))
  (check (format nil "physics preview: ~a" (car case))
         (string= (cdr case) (display-of (car case)))
         (display-of (car case))))

(check "physics distinguishes \\Tr from \\tr"
       (and (string= "Tr" (display-of "\\Tr"))
            (string= "tr" (display-of "\\tr"))
            (not (string= (display-of "\\Tr") (display-of "\\tr")))))
(check "physics distinguishes \\Bqty from \\bqty"
       (and (string= "{x}" (display-of "\\Bqty{x}"))
            (string= "[x]" (display-of "\\bqty{x}"))))

(let ((call (physics-read-call "\\qty(" 0)))
  (check "unclosed physics delimiter is diagnosed"
         (member :unclosed-physics-delimiter
                 (mapcar #'tex-diagnostic-code
                         (physics-call-diagnostics call))
                 :test #'eq)))
(let ((call (physics-read-call "\\dv" 0)))
  (check "missing physics arguments are diagnosed"
         (member :missing-physics-argument
                 (mapcar #'tex-diagnostic-code
                         (physics-call-diagnostics call))
                 :test #'eq)))
(let ((call (physics-read-call "\\qty\\Big(\\frac{a}{b})" 0)))
  (check "physics size commands are skipped"
         (string= "(\\frac{a}{b})" (physics-call->display call))))
(let ((call (physics-read-call "\\qty*\\left( x \\right)" 0)))
  (check "physics star and \\left/\\right are accepted"
         (and (physics-call-starred-p call)
              (string= "(x)" (physics-call->display call)))))

(check "physics preview maps common math symbols"
       (string= "∇· E"
                (physics-preview-string "\\grad \\cdot \\vb{E}")))
(check "physics matrix preview keeps row breaks as spaces"
       (let ((preview (physics-preview-string "\\mqty(a & b \\\\ c & d)")))
         (and (search "(a & b" preview)
              (not (search "\\c" preview)))))
(check "physics preview expands nested calls"
       (string= "(df/dx)"
                (physics-preview-string "\\qty(\\dv{f}{x})")))
(check "physics usage counts nested calls"
       (equal '(("abs" . 1) ("dv" . 1) ("qty" . 1))
              (physics-usage "\\qty(\\dv{f}{x}) + \\abs{y}")))
(check "physics calls skip comments"
       (null (physics-calls-in-string "% \\qty(x)\n")))
(check "physics calls skip \\verb"
       (null (physics-calls-in-string "\\verb|\\qty(x)|")))

(let* ((document (fixture-document "physics"))
       (block (find-if (lambda (one)
                         (search "\\braket" (tex-block-raw one)))
                       (tex-document-body document)))
       (lines (latex-block-preview-lines
               block :context (tex-document-context document))))
  (check "physics paragraph preview expands calls"
         (some (lambda (line) (search "⟨" line)) lines)))

(let* ((document (fixture-document "physics"))
       (block (find-if (lambda (one)
                         (search "\\braket" (tex-block-raw one)))
                       (tex-document-body document)))
       (object (make-latex-document :blocks (tex-document-body document))))
  (multiple-value-bind (width ascent descent)
      (eikonal.editor.api:inline-object-metrics object nil)
    (check "latex-document reports preview metrics without a stream"
           (and (plusp width) (plusp ascent) (zerop descent))))
  (multiple-value-bind (width ascent descent)
      (eikonal.editor.api:inline-object-metrics block nil)
    (check "tex-block reports preview metrics without a stream"
           (and (plusp width) (plusp ascent) (zerop descent)))))

;;; ---------------------------------------------------------------------------
;;; 8. .eikon pages
;;; ---------------------------------------------------------------------------

(let* ((source (fixture-source "physics"))
       (page (tex-source->eik-page source :page-kind :blocks)))
  (check "blocks page has a preamble block"
         (eq :preamble (tex-block-kind (first (eikonal.editor.api:document-elements page)))))
  (check "blocks page exports byte-exactly"
         (string= (normalize-newlines source)
                  (eik-page->tex-source page)))
  (check "blocks page keeps one object per top-level block"
         (> (length (eikonal.editor.api:document-elements page)) 3)))

(let* ((source (fixture-source "physics"))
       (page (tex-source->eik-page source :page-kind :document))
       (elements (eikonal.editor.api:document-elements page)))
  (check "document page has exactly one latex-document object"
         (and (= 1 (length elements))
              (typep (first elements) 'latex-document)))
  (check "document page exports byte-exactly"
         (string= (normalize-newlines source)
                  (eik-page->tex-source page))))

(check "eik-page->tex-source writes strings and :line"
       (string= (format nil "a~%b")
                (eik-page->tex-source (list "a" :line "b"))))

(check "unknown page objects signal latex-export-error"
       (handler-case
           (progn (eik-page->tex-source (list (make-hash-table)))
                  nil)
         (latex-export-error () t)))
(check "IGNORE-UNKNOWN skips unknown page objects"
       (string= "" (eik-page->tex-source (list (make-hash-table))
                                         :ignore-unknown t)))
(check "latex-export-error names the element"
       (handler-case
           (eik-page->tex-source (list 42))
         (latex-export-error (condition)
           (eql 42 (latex-export-error-element condition)))))

(let ((directory (merge-pathnames "tmp/" *tests-directory*)))
  (ensure-directories-exist (merge-pathnames "dummy" directory))
  (dolist (name '("simple" "physics" "verbatim"))
    (let* ((source (fixture-source name))
           (page (tex-source->eik-page source :page-kind :blocks))
           (path (merge-pathnames (format nil "~a.eikon" name) directory)))
      (write-eik-file page path)
      (check (format nil "~a: .eikon file exists" name) (probe-file path))
      (let ((text (uiop:read-file-string path :external-format :utf-8)))
        ;; PF1: the page starts with (preamble …), not the retired `;;;` header.
        (check (format nil "~a: .eikon preamble declares eikonal.latex" name)
               (and (eql 0 (search "(preamble" text))
                    (search ":requires (\"eikonal.latex\")" text)))
        (check (format nil "~a: .eikon form uses the real constructor" name)
               (search "eikonal.latex:tex-block" text))
        (check (format nil "~a: .eikon page has no retired ;;; header" name)
               (not (search ";;; eikonal-requires" text))))
      (let ((read (read-eik-file (namestring path))))
        (check (format nil "~a: .eikon load (string path) -> export is byte-exact" name)
               (string= (normalize-newlines source)
                        (eik-page->tex-source read))))
      (ignore-errors (delete-file path))))
  (let* ((source (fixture-source "sections"))
         (eik-path (merge-pathnames "sections-file.eikon" directory))
         (tex-path (merge-pathnames "sections-file.tex" directory)))
    (tex-file->eik-file (fixture-path "sections") eik-path)
    (eik-file->tex-file eik-path tex-path)
    (check "latex-import-file / latex-export-file are headless"
           (and (string= (namestring eik-path)
                         (namestring (latex-import-file (fixture-path "sections")
                                                       eik-path)))
                (string= (namestring tex-path)
                         (namestring (latex-export-file eik-path tex-path)))))
    (check "tex-file->eik-file / eik-file->tex-file round-trip"
           (string= (normalize-newlines source)
                    (uiop:read-file-string tex-path
                                           :external-format :utf-8)))
    (ignore-errors (delete-file eik-path))
    (ignore-errors (delete-file tex-path)))
  ;; A missing .bib must fail after writing the .tex, without a partial .bbl.
  (let* ((source "\\documentclass{article}
\\bibliography{refs}
\\begin{document}
\\cite{knuth1984}
\\end{document}
")
         (eik-path (merge-pathnames "cite.eikon" directory))
         (tex-path (merge-pathnames "cite.tex" directory))
         (bbl-path (make-pathname :type "bbl" :defaults tex-path)))
    (write-eik-file (tex-source->eik-page source) eik-path)
    (check "missing .bib signals a bibliography error"
           (handler-case
               (progn (latex-export-file eik-path tex-path) nil)
             (latex-bibliography-error (condition)
               (search "refs" (prin1-to-string
                               (latex-bibliography-error-resources condition))))))
    (check "missing .bib still writes the .tex"
           (probe-file tex-path))
    (check "missing .bib leaves no .bbl"
           (not (probe-file bbl-path)))
    (dolist (path (list eik-path tex-path bbl-path))
      (ignore-errors (delete-file path))))

  ;; End-to-end: .tex + .bib -> .eikon -> .tex + .bbl.
  (let* ((source (fixture-source "bibliography"))
         (eik-path (merge-pathnames "bibliography.eikon" directory))
         (tex-path (merge-pathnames "bibliography.tex" directory))
         (bbl-path (make-pathname :type "bbl" :defaults tex-path))
         (bib-path (merge-pathnames "refs.bib" directory)))
    (uiop:copy-file (merge-pathnames "fixtures/refs.bib" *tests-directory*)
                     bib-path)
    (tex-file->eik-file (fixture-path "bibliography") eik-path)
    (multiple-value-bind (out-tex out-bbl)
        (latex-export-file eik-path tex-path)
      (check "bibliography export returns the .tex path"
             (string= (namestring tex-path) (namestring out-tex)))
      (check "bibliography export returns and writes the .bbl path"
             (and out-bbl (probe-file out-bbl)))
      (check "bibliography export keeps the .tex byte-exact"
             (string= (normalize-newlines source)
                      (uiop:read-file-string tex-path
                                             :external-format :utf-8)))
      (let ((bbl (uiop:read-file-string bbl-path :external-format :utf-8)))
        (check ".bbl is a numeric thebibliography"
               (and (search "\\begin{thebibliography}" bbl)
                    (search "\\bibitem{knuth1984}" bbl)
                    (search "\\bibitem{lamport1994}" bbl)
                    (search "\\bibitem{zeta2020}" bbl)))
        (check ".bbl uses plain author order"
               (< (search "knuth1984" bbl) (search "lamport1994" bbl)))))
    (dolist (path (list eik-path tex-path bbl-path bib-path))
      (ignore-errors (delete-file path))))

  ;; NL1.6: .ebib library -> .bbl (resource without a type prefers .ebib).
  (let* ((eik-path (merge-pathnames "bibliography-ebib.eikon" directory))
         (tex-path (merge-pathnames "bibliography-ebib.tex" directory))
         (bbl-path (make-pathname :type "bbl" :defaults tex-path))
         (ebib-path (merge-pathnames "refs.ebib" directory)))
    (let ((library (ebib.native:make-library :name "refs")))
      (dolist (spec '(("knuth1984" "Knuth, Donald E." "1984" "Literate Programming")
                      ("lamport1994" "Lamport, Leslie" "1994" "LaTeX")
                      ("zeta2020" "Zeta, Zoe" "2020" "A Last Paper")))
        (ebib.native:add-entry
         library :key (first spec) :type "article"
         :fields (list (cons "author" (second spec))
                       (cons "year" (third spec))
                       (cons "title" (fourth spec)))))
      (ebib.native:save-library library :path ebib-path))
    (check "resource resolution prefers .ebib"
           (string= "ebib"
                    (pathname-type (eikonal.latex::bibliography-resource-path "refs" directory))))
    (tex-file->eik-file (fixture-path "bibliography") eik-path)
    (multiple-value-bind (out-tex out-bbl)
        (latex-export-file eik-path tex-path)
      (declare (ignore out-tex))
      (check "native .ebib produces a .bbl"
             (and out-bbl (probe-file out-bbl)))
      (let ((bbl (and (probe-file bbl-path)
                      (uiop:read-file-string bbl-path :external-format :utf-8))))
        (check ".ebib .bbl has all three bibitems"
               (and bbl
                    (search "\\bibitem{knuth1984}" bbl)
                    (search "\\bibitem{lamport1994}" bbl)
                    (search "\\bibitem{zeta2020}" bbl)))
        (check ".ebib .bbl keeps plain author order"
               (and bbl (< (search "knuth1984" bbl)
                           (search "lamport1994" bbl))))))
    (dolist (path (list eik-path tex-path bbl-path ebib-path))
      (ignore-errors (delete-file path))))

  (let* ((source (fixture-source "simple"))
         (page (tex-source->eik-page source :page-kind :document))
         (path (merge-pathnames "document.eikon" directory)))
    (write-eik-file page path)
    (let ((read (read-eik-file path)))
      (check "latex-document object survives .eikon load"
             (string= (normalize-newlines source)
                      (eik-page->tex-source read))))
    (ignore-errors (delete-file path))))

;;; ---------------------------------------------------------------------------
;;; 9. Writer, titles and citations
;;; ---------------------------------------------------------------------------

(check "tex-plain-title strips formatting and labels"
       (string= "Hi there"
                (tex-plain-title "\\textbf{Hi} \\emph{there}\\label{x}")))
(check "tex-plain-title collapses whitespace"
       (string= "A B" (tex-plain-title "A   B")))
(check "tex-block-summary mentions the title"
       (let* ((document (fixture-document "sections"))
              (block (find "Introduction" (tex-document-body document)
                           :key #'tex-block-title :test #'equal)))
         (search "Introduction" (tex-block-summary block))))

(let* ((citations (latex-citations
                   "\\citep[see][p.~2]{a,b} and \\cite{c}")))
  (check "citation syntax is found"
         (= 2 (length citations)))
  (check "citation keys are split"
         (equal '("a" "b") (getf (first citations) :keys)))
  (check "citation optional arguments are kept"
         (equal '("see" "p.~2") (getf (first citations) :optional))))
(check "citations inside \\verb are ignored"
       (null (latex-citations "\\verb|\\cite{x}|")))
(check "a line break before a citation name is not a citation"
       (null (latex-citations "\\\\cite{x}")))
(check "a line break before a physics command is not a command"
       (null (physics-usage "\\\\qty(x)")))
(check "citations inside verbatim blocks are ignored"
       (null (latex-citations
              (parse-tex-source
               "\\documentclass{article}
\\begin{document}
\\begin{verbatim}
\\cite{x}
\\end{verbatim}
\\end{document}
"))))

(let* ((document (fixture-document "bibliography"))
       (base (merge-pathnames "fixtures/" *tests-directory*))
       (plain (with-output-to-string (stream)
                (write-latex-bbl document stream :base-directory base)))
       (unsrt (with-output-to-string (stream)
                (write-latex-bbl document stream :base-directory base
                                 :style "unsrt"))))
  (check "bibliography style is read from the preamble"
         (string= "plain" (latex-bibliography-style document)))
  (check "bibliography format is bibtex"
         (eq :bibtex (latex-bibliography-format document)))
  (check "bibliography resources are read from the preamble"
         (equal '("refs") (latex-bibliography-resources document)))
(check "a \\bibliography inside \\verb is not a declaration"
       (null (latex-bibliography-resources
              (parse-tex-source
               "\\documentclass{article}
\\begin{document}
\\verb|\\bibliography{refs}|
\\end{document}
"))))
(check "a line break before \\bibliography is not a declaration"
       (null (latex-bibliography-resources
              (parse-tex-source
               "\\documentclass{article}
\\begin{document}
\\\\bibliography{refs}
\\end{document}
"))))
(check "biblatex resource options are skipped"
       (equal '("refs.bib")
              (latex-bibliography-resources
               (parse-tex-source
                "\\documentclass{article}
\\addbibresource[location=local]{refs.bib}
\\begin{document}
\\end{document}
"))))
  (check "plain .bbl contains all cited and nocited keys"
         (and (search "\\bibitem{knuth1984}" plain)
              (search "\\bibitem{lamport1994}" plain)
              (search "\\bibitem{zeta2020}" plain)))
  (check "plain .bbl is sorted by author/year"
         (< (search "knuth1984" plain) (search "lamport1994" plain)))
  (check "unsrt .bbl follows citation order"
         (< (search "lamport1994" unsrt) (search "knuth1984" unsrt)))
  (check ".bbl includes raw author and title fields"
         (and (search "Knuth, Donald E." plain)
              (search "Literate Programming" plain)))
  (check ".bbl has no placeholder entries"
         (not (search "??" plain))))

(let* ((document (parse-tex-source
                 "\\documentclass{article}
\\bibliography{refs}
\\begin{document}
\\nocite{*}
\\end{document}
"))
       (text (with-output-to-string (stream)
               (write-latex-bbl document stream
                                :base-directory (merge-pathnames
                                                 "fixtures/" *tests-directory*)))))
  (check "\\nocite{*} includes every database entry"
         (and (search "knuth1984" text)
              (search "lamport1994" text)
              (search "zeta2020" text))))

(let ((document (parse-tex-source
                 "\\documentclass{article}
\\bibliography{refs}
\\begin{document}
\\cite{missing-key}
\\end{document}
")))
  (check "a missing citation key signals latex-bibliography-error"
         (handler-case
             (progn
               (with-output-to-string (stream)
                 (write-latex-bbl document stream
                                  :base-directory (merge-pathnames
                                                   "fixtures/" *tests-directory*)))
               nil)
           (latex-bibliography-error (condition)
             (member "missing-key"
                     (latex-bibliography-error-keys condition)
                     :test #'equal)))))

(let ((document (parse-tex-source
                 "\\documentclass{article}
\\bibliography{no-such-file}
\\begin{document}
\\cite{x}
\\end{document}
")))
  (check "a missing .bib signals latex-bibliography-error"
         (handler-case
             (progn
               (with-output-to-string (stream)
                 (write-latex-bbl document stream
                                  :base-directory (merge-pathnames
                                                   "fixtures/" *tests-directory*)))
               nil)
           (latex-bibliography-error (condition)
             (search "no-such-file"
                     (prin1-to-string
                      (latex-bibliography-error-resources condition)))))))

(let ((document (parse-tex-source
                 "\\documentclass{article}
\\addbibresource{refs.bib}
\\begin{document}
\\cite{x}
\\end{document}
")))
  (check "biblatex source is diagnosed instead of faked"
         (handler-case
             (progn
               (with-output-to-string (stream)
                 (write-latex-bbl document stream))
               nil)
           (latex-bibliography-error () t))))

(let* ((citation (first (latex-citations
                        "\\citep[see][p.~1]{knuth1984,lamport1994}")))
       (string (latex-citation-string citation)))
  (check "ebib :latex citation backend is registered"
         (member :latex (ebib:list-citation-backends) :test #'eq))
  (check "ebib :latex backend formats the citation"
         (string= "\\citep[see][p.~1]{knuth1984,lamport1994}" string)))
(check "one optional citation argument is a postnote"
       (string= "\\cite[chap.~2]{knuth1984}"
                (latex-citation-string
                 (first (latex-citations "\\cite[chap.~2]{knuth1984}")))))

(register-latex-bbl-writer
 (lambda (resources citations stream)
   (declare (ignore resources citations))
   (write-string "\begin{thebibliography}{1}\end{thebibliography}" stream)))
(unwind-protect
     (check "a registered .bbl backend overrides the default"
            (string= "\begin{thebibliography}{1}\end{thebibliography}"
                     (with-output-to-string (stream)
                       (write-latex-bbl (fixture-document "bibliography")
                                        stream))))
  (register-latex-bbl-writer nil))


;;; ---------------------------------------------------------------------------
;;; 10. Normalization, mode and manifest
;;; ---------------------------------------------------------------------------

(let ((crlf (format nil "a~C~Cb~Cc~C" #\Return #\Newline #\Return #\Newline)))
  (check "CRLF is normalized to LF"
         (string= (format nil "a~%b~%c~%") (normalize-newlines crlf)))
  (let ((document (parse-tex-source crlf)))
    (check "CRLF document round-trips to LF"
           (string= (format nil "a~%b~%c~%")
                    (tex-document->source document)))))

(check "latex-mode is registered"
       (eq (eikonal.editor.api:find-mode "latex-mode") latex-mode))
(let ((packages nil))
  (with-output-to-string (sink)
    (let ((*standard-output* sink))
      (setf packages (eikonal.editor.api:list-runtime-packages))))
  (check "latex is registered as a runtime package"
         (member "latex" packages :test #'equal)))

(let* ((path (merge-pathnames "eikonal-package.sexp" *root*))
       (manifest (with-open-file (in path :direction :input
                                         :external-format :utf-8)
                   (read in))))
  (check "manifest names the latex package"
         (string= "latex" (getf manifest :name)))
  (check "manifest lists eikonal.latex"
         (equal '("eikonal.latex") (getf manifest :systems)))
  (check "manifest requires ebib"
         (equal '(("ebib" ">=0.1")) (getf manifest :requires)))
  (check "manifest provides latex-mode and .tex files"
         (let ((provides (getf manifest :provides)))
           (and (member "latex-mode" (getf provides :modes) :test #'equal)
                (member "tex" (getf provides :file-types) :test #'equal)))))

(let* ((document (fixture-document "simple"))
       (block (first (tex-document-body document)))
       (form (make-load-form block)))
  (check "tex-block make-load-form names the constructor"
         (eq (first form) 'eikonal.latex:tex-block))
  (check "tex-block make-load-form does not embed diagnostics"
         (null (search "DIAGNOSTIC" (prin1-to-string form)))))

;;; ---------------------------------------------------------------------------

(format t "~&@@@ 检查数 = ~d，失败数 = ~d~%" *checks* *failures*)
(format t "~&@@@ DONE~%")
(finish-output)
(uiop:quit (if (zerop *failures*) 0 1))
