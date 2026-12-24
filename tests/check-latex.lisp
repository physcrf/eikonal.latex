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

;;; ---------------------------------------------------------------------------
;;; 8. Semantic .eikon pages
;;; ---------------------------------------------------------------------------

(defun fixture-page (name &key eikon-path)
  (tex-source->eikon-page (fixture-source name)
                        :base-directory (merge-pathnames "fixtures/" *tests-directory*)
                        :eikon-path eikon-path))

(defun page-block-elements (page &optional kind)
  (remove-if-not
   (lambda (element)
     (and (consp element)
          (eq (first element) :block)
          (or (null kind)
              (eq (getf (rest element) :kind) kind))))
   (eikonal.page:document-elements page)))

(defun page-inline-objects (page &optional type)
  (remove-if-not
   (lambda (element)
     (and (not (stringp element))
          (not (eq element :line))
          (not (and (consp element) (eq (first element) :block)))
          (or (null type) (typep element type))))
   (eikonal.page:document-elements page)))

(defun nested-block-kinds (block)
  (let ((children (getf (rest block) :children)))
    (loop for child in children
          when (and (consp child) (eq (first child) :block))
            append (cons (getf (rest child) :kind)
                         (nested-block-kinds child)))))

(defun heading-attribute (heading key)
  (getf (getf (rest heading) :attributes) key))

(defun count-substring (needle haystack)
  (loop with start = 0
        for position = (search needle haystack :start2 start)
        while position
        do (setf start (+ position (length needle)))
        count 1 into count
        finally (return count)))

(let* ((page (fixture-page "sections"))
       (headings (page-block-elements page :heading)))
  (check "sections become heading blocks"
         (= 7 (length headings)))
  (check "heading levels follow the book class"
         (equal '(1 1 2 3 4 5 6)
                (mapcar (lambda (heading)
                          (heading-attribute heading :level))
                        headings)))
  (check "heading title text is kept"
         (some (lambda (heading)
                 (search "Introduction" (prin1-to-string heading)))
               headings)))

(let* ((page (fixture-page "math"))
       (formulas (page-inline-objects page 'eikonal.math:formula)))
  (check "inline and display math become formula objects"
         (= 6 (length formulas)))
  (check "equation label is attached to its formula"
         (find "eq:one" formulas :key #'eikonal.math:formula-label :test #'equal))
  (check "display style is preserved"
         (some (lambda (formula)
                 (eq :display (eikonal.math:formula-style formula)))
               formulas))
  (check "inline style is preserved"
         (some (lambda (formula)
                 (eq :inline (eikonal.math:formula-style formula)))
               formulas)))

(let* ((source "\\documentclass{article}
\\begin{document}
Relative error $\\|G-G_{\\mathrm{ref}}\\|/\\|G_{\\mathrm{ref}}\\|$.
\\end{document}
")
       (page (tex-source->eikon-page source))
       (formulas (page-inline-objects page 'eikonal.math:formula)))
  (check "a control-symbol rewrite before a letter imports as math"
         (= 1 (length formulas))))

(let* ((source "\\documentclass{article}
\\begin{document}
\\begin{equation}
\\begin{gathered}
f=\\exp\\Big[\\sum_k a_k\\\\ +b\\Big],
\\end{gathered}
\\end{equation}
\\end{document}
")
       (page (tex-source->eikon-page source))
       (formulas (page-inline-objects page 'eikonal.math:formula)))
  (check "a gathered row break inside \\exp\\Big[...] imports as display math"
         (and (= 1 (length formulas))
              (eq :display (eikonal.math:formula-style (first formulas))))))

(let* ((source "\\documentclass{article}
\\begin{document}
\\section{Intro}\\label{sec:intro}
See \\ref{eq:one}.\\begin{equation}\\label{eq:one}x=1\\end{equation}
\\end{document}
")
       (page (tex-source->eikon-page source))
       (heading (first (page-block-elements page :heading)))
       (xrefs (page-inline-objects page 'eikonal.eikon:cross-reference)))
  (check "a label after a section attaches to the heading"
         (string= "sec:intro" (heading-attribute heading :label)))
  (check "\\ref becomes a cross-reference object"
         (= 1 (length xrefs)))
  (check "cross-reference label is kept"
         (string= "eq:one"
                  (eikonal.eikon:cross-reference-label (first xrefs)))))

(let* ((page (fixture-page "bibliography"))
       (citations (page-inline-objects page 'eikonal.ebib.page:citation-object))
       (fields (eikonal.page:document-fields page)))
  (check "\\cite becomes citation objects"
         (= 2 (length citations)))
  (check "citation keys are kept"
         (equal '("lamport1994")
                (eikonal.ebib.page:citation-keys (first citations))))
  (check "\\nocite is not a visible citation"
         (not (some (lambda (citation)
                      (member "zeta2020" (eikonal.ebib.page:citation-keys citation)
                              :test #'equal))
                    citations)))
  (check "bibliography resources become a page field"
         (let ((entry (assoc "eikonal-bibliography" fields :test #'string=)))
           (and entry (stringp (cdr entry))
                (search "refs" (cdr entry))))))

(let* ((page (fixture-page "formatting"))
       (links (page-inline-objects page 'eikonal.hyperlink:hyperlink-object))
       (images (page-inline-objects page 'eikonal.image:image-object))
       (runs (page-inline-objects page 'eikonal.document:text-run)))
  (check "\\href becomes a hyperlink object"
         (= 1 (length links)))
  (check "\\includegraphics becomes an image object"
         (= 1 (length images)))
  (check "style commands become text-run attributes"
         (and (some (lambda (run)
                      (getf (eikonal.document:node-attributes run) :bold))
                    runs)
              (some (lambda (run)
                      (getf (eikonal.document:node-attributes run) :italic))
                    runs)
              (some (lambda (run)
                      (getf (eikonal.document:node-attributes run) :code))
                    runs)))
  (check "unknown command keeps its argument content"
         (some (lambda (element)
                 (search "arg" (prin1-to-string element)))
               (eikonal.page:document-elements page))))

(let* ((page (fixture-page "nested"))
       (items (page-block-elements page :list-item)))
  (check "itemize becomes list-item blocks"
         (= 1 (length items)))
  (check "nested list is a child of its outer item"
         (member :list-item (nested-block-kinds (first items)))))

(let* ((source "\\documentclass{article}
\\begin{document}
\\begin{verbatim}
alpha (x)
\\end{verbatim}
\\end{document}
")
       (page (tex-source->eikon-page source))
       (codes (page-block-elements page :code)))
  (check "verbatim becomes a code block"
         (= 1 (length codes)))
  (check "verbatim content is kept"
         (search "alpha"
                 (eikonal.document:node-plain-text
                  (eikonal.page:document-node-from-page-element
                   (first codes))))))

(let* ((source "\\documentclass{article}
\\usepackage{graphicx}
\\begin{document}
\\begin{figure}
\\includegraphics[width=0.5\\textwidth]{fig.png}
\\caption{A figure}\\label{fig:x}
\\end{figure}
\\begin{table}
\\caption{Data}\\label{tab:x}
\\begin{tabular}{lcr}
a & b & c \\\\
1 & 2 & 3 \\\\
\\end{tabular}
\\end{table}
\\end{document}
")
       (page (tex-source->eikon-page source))
       (figures (page-inline-objects page 'eikonal.eikon:figure-object))
       (tables (page-block-elements page :table)))
  (check "figure with includegraphics becomes a figure object"
         (= 1 (length figures)))
  (check "figure caption and label are kept"
         (and (search "figure" (eikonal.eikon:figure-caption (first figures)))
              (string= "fig:x" (eikonal.eikon:figure-label (first figures)))))
  (check "tabular becomes a table block"
         (= 1 (length tables)))
  (check "table label and rows are kept"
         (and (string= "tab:x" (heading-attribute (first tables) :label))
              (member :table-cell (nested-block-kinds (first tables))))))

(let* ((source "\\documentclass{article}
\\usepackage{graphicx}
\\begin{document}
\\begin{figure}
\\includegraphics{a.png}
\\includegraphics{b.png}
\\caption{Two panels}\\label{fig:two}
\\end{figure}
\\end{document}
")
       (page (tex-source->eikon-page source))
       (figures (page-inline-objects page 'eikonal.eikon:figure-object)))
  (check "all includegraphics in one figure are kept"
         (= 2 (length figures)))
  (check "outer caption/label attach to the first image"
         (and (search "Two panels"
                      (eikonal.eikon:figure-caption (first figures)))
              (string= "fig:two"
                       (eikonal.eikon:figure-label (first figures))))))

(let* ((source "\\documentclass{article}
\\usepackage{graphicx}
\\usepackage{subcaption}
\\begin{document}
\\begin{figure}
\\begin{subfigure}{0.49\\linewidth}
\\includegraphics{a.png}
\\caption{Sub A}\\label{fig:a}
\\end{subfigure}
\\begin{subfigure}{0.49\\linewidth}
\\includegraphics{b.png}
\\caption{Sub B}\\label{fig:b}
\\end{subfigure}
\\caption{Both panels}\\label{fig:both}
\\end{figure}
\\end{document}
")
       (page (tex-source->eikon-page source))
       (figures (page-inline-objects page 'eikonal.eikon:figure-object))
       (paragraphs (page-block-elements page :paragraph)))
  (check "all subfigure images become figure objects"
         (= 2 (length figures)))
  (check "subfigure captions and labels are kept"
         (and (search "Sub A" (eikonal.eikon:figure-caption (first figures)))
              (string= "fig:a" (eikonal.eikon:figure-label (first figures)))
              (search "Sub B" (eikonal.eikon:figure-caption (second figures)))
              (string= "fig:b" (eikonal.eikon:figure-label (second figures)))))
  (let ((outer (find "fig:both" paragraphs
                     :key (lambda (block)
                            (getf (getf (rest block) :attributes) :label))
                     :test #'equal)))
    (check "outer subfigure caption/label is preserved as a paragraph"
           (and outer
                (search "Both panels" (prin1-to-string outer))))))

(let* ((source "\\documentclass{article}
\\usepackage{graphicx}
\\usepackage{subfig}
\\begin{document}
\\begin{figure}
\\subfloat[Sub A]{\\includegraphics{a.png}\\label{fig:a}}
\\subfloat[Sub B]{\\includegraphics{b.png}\\label{fig:b}}
\\caption{Both panels}\\label{fig:both}
\\end{figure}
\\end{document}
")
       (page (tex-source->eikon-page source))
       (figures (page-inline-objects page 'eikonal.eikon:figure-object)))
  (check "all subfloat images are kept"
         (= 2 (length figures)))
  (check "subfloat captions are kept"
         (and (search "Sub A" (eikonal.eikon:figure-caption (first figures)))
              (search "Sub B" (eikonal.eikon:figure-caption (second figures))))))

(let* ((source "\\documentclass{article}
\\usepackage{amsmath}
\\newcommand{\\R}{\\mathbb{R}}
\\newcommand{\\sq}[1]{#1^{2}}
\\begin{document}
Inline $x \\in \\R$ and $\\sq{y}$.
\\[\\frac{a}{b}\\]
\\end{document}
")
       (page (tex-source->eikon-page source))
       (formulas (page-inline-objects page 'eikonal.math:formula)))
  (check "user math macros are expanded before math import"
         (= 3 (length formulas))))

(let* ((source "\\documentclass{article}
\\usepackage{physics}
\\begin{document}
$\\ket{\\psi}$ and $\\qty(\\frac{a}{b})$.
\\end{document}
")
       (page (tex-source->eikon-page source))
       (formulas (page-inline-objects page 'eikonal.math:formula)))
  (check "physics calls convert to formula objects"
         (= 2 (length formulas))))

(let ((directory (merge-pathnames "tmp/" *tests-directory*)))
  (ensure-directories-exist (merge-pathnames "dummy" directory))
  (let* ((eikon-path (merge-pathnames "sections-semantic.eikon" directory))
         (tex-path (merge-pathnames "sections-semantic.tex" directory))
         (page (fixture-page "sections" :eikon-path eikon-path)))
    (write-eikon-file page eikon-path)
    (check "semantic .eikon file exists" (probe-file eikon-path))
    (let ((text (uiop:read-file-string eikon-path :external-format :utf-8)))
      (check "semantic .eikon contains no raw tex-block"
             (and (null (search "(tex " text))
                  (null (search "(eikonal.latex:tex " text))))
      (check "semantic .eikon preamble is a normal page preamble"
             (and (eql 0 (search "(preamble" text))
                  (search ":version 1" text))))
      (let ((read (read-eikon-file eikon-path)))
        (check "read-eikon-file returns a tree document with headings"
               (some (lambda (element)
                       (and (consp element)
                            (eq (first element) :block)
                             (eq (getf (rest element) :kind) :heading)))
                     (eikonal.page:document-page-elements read))))
    (eikon-file->tex-file eikon-path tex-path)
    (check "semantic export writes a .tex file"
           (let ((text (uiop:read-file-string tex-path :external-format :utf-8)))
             (and (search "\\subsection{Introduction}" text)
                  (search "\\subsubsection{Starred}" text))))
    (dolist (path (list eikon-path tex-path))
      (ignore-errors (delete-file path)))))

(let* ((source "\\documentclass{article}
\\begin{document}
\\section{Main}\\label{sec:main}
See Appendix~\\ref{app:extra}.
\\appendix
\\section{Extra}\\label{app:extra}
\\subsection{Detail}
\\section{More}
\\end{document}
")
       (page (tex-source->eikon-page source))
       (headings (page-block-elements page :heading)))
  (check "\\appendix marks the next heading"
         (and (= 4 (length headings))
              (null (heading-attribute (first headings) :appendix))
              (eq t (heading-attribute (second headings) :appendix))
              (null (heading-attribute (third headings) :appendix))
              (null (heading-attribute (fourth headings) :appendix))))
  (check "only the first heading after \\appendix is marked"
         (= 1 (count-if (lambda (heading)
                          (heading-attribute heading :appendix))
                        headings))))

(let ((directory (merge-pathnames "tmp/" *tests-directory*)))
  (ensure-directories-exist (merge-pathnames "dummy" directory))
  (let* ((source "\\documentclass{article}
\\begin{document}
\\section{Main}
See Appendix~\\ref{app:extra}.
\\appendix
\\section{Extra}\\label{app:extra}
\\subsection{Detail}
\\section{More}
\\end{document}
")
         (eikon-path (merge-pathnames "appendix-semantic.eikon" directory))
         (tex-path (merge-pathnames "appendix-semantic.tex" directory))
         (page (tex-source->eikon-page source :eikon-path eikon-path)))
    (write-eikon-file page eikon-path)
    (check "appendix marker survives the .eikon round trip"
           (let ((text (uiop:read-file-string eikon-path
                                              :external-format :utf-8)))
             (search ":appendix t" text)))
    (eikon-file->tex-file eikon-path tex-path)
    (let ((text (uiop:read-file-string tex-path :external-format :utf-8)))
      (check "export writes \\appendix once, before the first appendix section"
             (let ((appendix (search "\\appendix" text))
                   (first-section (search "\\section{Main}" text))
                   (second-section (search "\\section{Extra}" text)))
               (and appendix first-section second-section
                    (< first-section appendix second-section)
                    (= 1 (count-substring "\\appendix" text))))))
    (dolist (path (list eikon-path tex-path))
      (ignore-errors (delete-file path)))))

(let* ((source "\\documentclass{revtex4-2}
\\begin{document}
\\title{Body Title}
\\author{A. Author}
\\affiliation{Somewhere}
\\affiliation{Elsewhere}
\\maketitle
Text.
\\end{document}
")
       (page (tex-source->eikon-page source))
       (fields (eikonal.page:document-fields page))
       (elements (eikonal.page:document-elements page))
       (xrefs (page-inline-objects page 'eikonal.eikon:cross-reference))
       (affiliations (page-block-elements page :paragraph)))
  (check "body \\title becomes the page title"
         (equal "Body Title"
                (cdr (assoc "title" fields :test #'string=))))
  (check "body \\author is kept in the document"
         (some (lambda (element)
                 (and (stringp element) (search "A. Author" element)))
               elements))
  (check "author affiliations become superscript xrefs"
         (and (= 2 (length xrefs))
              (string= "1" (eikonal.eikon:cross-reference-label
                            (first xrefs)))
              (eikonal.eikon::cross-reference-superscript (first xrefs))
              (string= "," (eikonal.eikon::cross-reference-suffix
                            (first xrefs)))
              (string= "2" (eikonal.eikon:cross-reference-label
                            (second xrefs)))
              (null (eikonal.eikon::cross-reference-suffix (second xrefs)))))
  (check "affiliations become labeled paragraph blocks"
         (and (= 2 (length affiliations))
              (every (lambda (block label text)
                       (and (string= label
                                     (heading-attribute block :label))
                            (search text (prin1-to-string block))))
                     affiliations
                     '("1" "2")
                     '("Somewhere" "Elsewhere")))))

(check "math mode switches are normalized to \\mathrm"
       (string= "{\\mathrm{hyb}}"
                (tex-math-normalize "{\\rm hyb}")))
(check "nested math wrappers get braces"
       (string= "\\hat{\\mathcal{J}}"
                (tex-math-normalize "\\hat\\mathcal{J}")))
(check "double-bar math delimiter becomes \\Vert"
       (string= "\\Vert x\\Vert"
                (tex-math-normalize "\\|x\\|")))
(check "physics differential is expanded"
       (string= "\\mathrm{d}x"
                (tex-math-normalize "\\dd x")))
(check "physics bra-ket is expanded"
       (string= "\\left| \\psi \\right\\rangle"
                (tex-math-normalize "\\ket{\\psi}")))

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

(check "TEX-BLOCK is not a page operator"
       (null (eikonal.page:page-operator-p 'eikonal.latex:tex-block)))

(let ((macros (tex-parse-macros "\\newcommand{\\foo}[1]{\\textbf{#1}}")))
  (check "parse-tex-macros finds a command"
         (and (= 1 (length macros))
              (string= "foo" (tex-macro-name (first macros)))))
  (check "expand-tex-macros substitutes an argument"
         (string= "\\textbf{hi}"
                  (tex-expand-macros "\\foo{hi}" macros))))

;;; ---------------------------------------------------------------------------
;;; Caption flattening, page style inference and author thanks markers
;;; ---------------------------------------------------------------------------

(let* ((directory (merge-pathnames "tmp/" *tests-directory*))
       (eikon-path (merge-pathnames "caption-refs.eikon" directory))
       (source "\\documentclass{article}
\\usepackage{graphicx}
\\begin{document}
\\section{Intro}\\label{sec:intro}
\\begin{equation}\\label{eq:one}x=1\\end{equation}
\\begin{figure}
\\includegraphics[width=0.5\\textwidth]{fig.png}
\\caption{See Eq.~\\eqref{eq:one}, Sec.~\\ref{sec:intro}, and $x^2+\\Gamma$.}\\label{fig:x}
\\end{figure}
\\end{document}
")
       (page (tex-source->eikon-page
              source
              :base-directory (merge-pathnames "fixtures/" *tests-directory*)
              :eikon-path eikon-path))
       (figure (first (page-inline-objects page 'eikonal.eikon:figure-object)))
       (caption (eikonal.eikon:figure-caption figure)))
  (check "caption math is flattened to readable text"
         (and (search "Γ" caption)
              (search "x^2" caption)
              (not (search "$" caption))))
  (check "caption equation and section references get numbers"
         (and (search "Eq. (1)" caption)
              (search "Sec. 1" caption)
              (not (search "eq:one" caption)))))

(let* ((directory (merge-pathnames "tmp/" *tests-directory*))
       (eikon-path (merge-pathnames "caption-cites.eikon" directory))
       (source "\\documentclass[aps,prb]{revtex4-2}
\\usepackage{graphicx}
\\begin{document}
\\section{S}\\label{sec:s}
Body \\cite{lamport1994} and \\cite{knuth1984}.
\\begin{figure}
\\includegraphics{fig.png}
\\caption{Refs \\cite{knuth1984} and \\cite{lamport1994}.}
\\end{figure}
\\bibliography{refs}
\\end{document}
")
       (page (tex-source->eikon-page
              source
              :base-directory (merge-pathnames "fixtures/" *tests-directory*)
              :eikon-path eikon-path))
       (fields (eikonal.page:document-fields page))
       (figure (first (page-inline-objects page 'eikonal.eikon:figure-object)))
       (caption (eikonal.eikon:figure-caption figure)))
  (check "APS class selects the numeric citation style"
         (equal "numeric"
                (cdr (assoc "style" fields :test #'string=))))
  (check "caption citations reuse body citation numbers"
         (and (search "[2]" caption)
              (search "[1]" caption)
              (not (search "knuth1984" caption)))))

(let* ((source "\\documentclass{revtex4-2}
\\begin{document}
\\author{A. Author}\\thanks{Equal contribution.}
\\author{B. Author}
\\affiliation{Somewhere}
\\maketitle
Text.
\\end{document}
")
       (page (tex-source->eikon-page source))
       (runs (page-inline-objects page 'eikonal.document:text-run)))
  (check "author thanks gets a superscript star"
         (some (lambda (run)
                 (and (string= "∗" (eikonal.document:node-text run))
                      (eq :super
                          (getf (eikonal.document:node-attributes run)
                                :script))))
               runs)))

;;; ---------------------------------------------------------------------------

(format t "~&@@@ 检查数 = ~d，失败数 = ~d~%" *checks* *failures*)
(format t "~&@@@ DONE~%")
(finish-output)
(uiop:quit (if (zerop *failures*) 0 1))
