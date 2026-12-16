;;; LaTeX package profiles: a small, data-driven capability table.
;;;
;;; This is deliberately NOT a .sty loader.  A profile only records the things
;;; that change how source is *scanned or split* (verbatim/opaque/math
;;; environments) and enough command metadata to preview and validate physics
;;; calls.  Unknown packages, environments and commands are kept verbatim.
;;;
;;; Loading order matters: the document class supplies defaults, packages are
;;; applied in \usepackage order, later ones win, and explicit `% eikonal:`
;;; directives win over everything.
(cl:in-package #:eikonal.latex)

;;; ---------------------------------------------------------------------------
;;; Profile data
;;; ---------------------------------------------------------------------------

(defstruct (latex-package-profile
            (:constructor make-latex-package-profile
                (&key name aliases environments commands
                      verbatim-environments opaque-environments
                      math-environments documentation)))
  (name "" :read-only t)
  (aliases nil :read-only t)
  ;; alist: name (lowercase string) -> plist (:kind :semantic/:math/:opaque ...)
  (environments nil :read-only t)
  ;; alist: name (lowercase string without backslash) -> plist
  (commands nil :read-only t)
  (verbatim-environments nil :read-only t)
  (opaque-environments nil :read-only t)
  (math-environments nil :read-only t)
  (documentation nil :read-only t))

(defun latex-command-cell (name &rest plist)
  (cons (string-downcase name) plist))

(defun latex-environment-cell (name kind &rest plist)
  (cons (string-downcase name) (list* :kind kind plist)))

(defparameter *core-environments*
  (list (latex-environment-cell "itemize" :semantic)
        (latex-environment-cell "enumerate" :semantic)
        (latex-environment-cell "description" :semantic)
        (latex-environment-cell "list" :semantic)
        (latex-environment-cell "quote" :semantic)
        (latex-environment-cell "quotation" :semantic)
        (latex-environment-cell "center" :semantic)
        (latex-environment-cell "flushleft" :semantic)
        (latex-environment-cell "flushright" :semantic)
        (latex-environment-cell "verse" :semantic)
        (latex-environment-cell "equation" :math)
        (latex-environment-cell "equation*" :math)
        (latex-environment-cell "eqnarray" :math)
        (latex-environment-cell "eqnarray*" :math)
        (latex-environment-cell "displaymath" :math)
        (latex-environment-cell "math" :math)
        (latex-environment-cell "array" :opaque)
        (latex-environment-cell "tabular" :opaque)
        (latex-environment-cell "tabular*" :opaque)
        (latex-environment-cell "picture" :opaque)
        (latex-environment-cell "verbatim" :verbatim)
        (latex-environment-cell "verbatim*" :verbatim)
        (latex-environment-cell "tabbing" :opaque)
        (latex-environment-cell "thebibliography" :semantic)
        (latex-environment-cell "document" :opaque)))

(defparameter *core-commands*
  (mapcar (lambda (name) (latex-command-cell name :kind :command))
          '("emph" "textbf" "textit" "textsl" "textsc" "texttt"
            "textsf" "textrm" "textup" "textmd" "underline" "mbox"
            "textsuperscript" "textsubscript"
            "footnote" "footnotemark" "footnotetext" "marginpar"
            "label" "ref" "pageref" "eqref" "cite" "citep" "citet"
            "citealp" "citeauthor" "citeyear" "nocite"
            "url" "href" "hyperref" "includegraphics"
            "input" "include" "bibliography" "bibliographystyle"
            "addbibresource" "printbibliography"
            "maketitle" "tableofcontents" "appendix"
            "caption" "centering" "raggedright" "raggedleft"
            "newline" "linebreak" "pagebreak" "clearpage" "newpage"
            "hspace" "vspace" "hfill" "vfill" "noindent" "indent"
            "documentclass" "usepackage" "RequirePackage")))

(defparameter *sectioning-commands*
  '(("part" . 0) ("chapter" . 1) ("section" . 2) ("subsection" . 3)
    ("subsubsection" . 4) ("paragraph" . 5) ("subparagraph" . 6))
  "Sectioning command -> level.  The reader turns a line-leading one into a block.")

(defparameter *core-profile*
  (make-latex-package-profile
   :name "latex"
   :aliases '("latex2e" "article" "book" "report")
   :environments *core-environments*
   :commands *core-commands*
   :verbatim-environments '("verbatim" "verbatim*")
   :documentation "LaTeX2e kernel: sections, lists, quotes, verbatim, floats."))

(defparameter *amsmath-environments*
  (mapcar (lambda (name) (latex-environment-cell name :math))
          '("align" "align*" "alignat" "alignat*" "gather" "gather*"
            "multline" "multline*" "flalign" "flalign*" "equation"
            "equation*" "split" "cases" "dcases" "rcases" "matrix"
            "pmatrix" "bmatrix" "Bmatrix" "vmatrix" "Vmatrix"
            "smallmatrix" "subequations")))

(defun make-simple-profile (name &key aliases environments commands
                                   verbatim-environments opaque-environments
                                   math-environments documentation)
  (make-latex-package-profile
   :name name :aliases aliases :environments environments :commands commands
   :verbatim-environments verbatim-environments
   :opaque-environments opaque-environments
   :math-environments math-environments
   :documentation documentation))

(defparameter *builtin-latex-profiles*
  (list
   *core-profile*
   (make-simple-profile
    "article"
    :environments (list (latex-environment-cell "abstract" :semantic)
                        (latex-environment-cell "figure" :semantic)
                        (latex-environment-cell "figure*" :semantic)
                        (latex-environment-cell "table" :semantic)
                        (latex-environment-cell "table*" :semantic)
                        (latex-environment-cell "titlepage" :opaque)
                        (latex-environment-cell "appendix" :opaque))
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :command))
                      '("title" "author" "date" "thanks" "and")))
   (make-simple-profile
    "book"
    :environments (list (latex-environment-cell "titlepage" :opaque)))
   (make-simple-profile
    "report"
    :environments (list (latex-environment-cell "titlepage" :opaque)))
   (make-simple-profile
    "amsmath"
    :environments *amsmath-environments*
    :math-environments (mapcar #'car *amsmath-environments*)
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :math))
                      '("text" "operatorname" "frac" "dfrac" "tfrac"
                        "binom" "sqrt" "overline" "underline" "hat"
                        "widehat" "tilde" "widetilde" "vec" "dot" "ddot"
                        "bar" "begin" "end" "label" "tag" "notag" "nonumber"))
    :documentation "amsmath/mathtools: display math environments stay math blocks.")
   (make-simple-profile
    "amssymb"
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :math))
                      '("mathbb" "mathfrak" "mathcal" "leqslant" "geqslant"
                        "varnothing" "therefore" "because")))
   (make-simple-profile
    "mathtools"
    :environments *amsmath-environments*
    :math-environments (mapcar #'car *amsmath-environments*))
   (make-simple-profile
    "graphicx"
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :command))
                      '("includegraphics" "rotatebox" "scalebox"
                        "resizebox" "graphicspath" "DeclareGraphicsExtensions")))
   (make-simple-profile
    "hyperref"
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :command))
                      '("href" "url" "hyperref" "hypersetup" "autoref"
                        "nameref" "pdfbookmark" "texorpdfstring")))
   (make-simple-profile
    "url"
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :command))
                      '("url" "path" "nolinkurl")))
   (make-simple-profile
    "verbatim"
    :verbatim-environments '("verbatim" "verbatim*"))
   (make-simple-profile
    "listings"
    :verbatim-environments '("lstlisting")
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :verbatim))
                      '("lstinline" "lstinputlisting" "lstset"))
    :documentation "listings: lstlisting is scanned verbatim, never as TeX.")
   (make-simple-profile
    "minted"
    :verbatim-environments '("minted")
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :verbatim))
                      '("mintinline" "inputminted"))
    :documentation "minted: minted/mintinline keep source bytes.")
   (make-simple-profile
    "comment"
    :opaque-environments '("comment")
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :command))
                      '("comment" "excludecomment" "includecomment")))
   (make-simple-profile
    "tikz"
    :opaque-environments '("tikzpicture" "scope")
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :opaque))
                      '("tikz" "tikzset" "usetikzlibrary" "draw" "node"
                        "path" "coordinate" "foreach"))
    :documentation "TikZ is opaque: the block is preserved, never interpreted.")
   (make-simple-profile
    "pgfplots"
    :opaque-environments '("axis" "semilogxaxis" "semilogyaxis"
                           "loglogaxis" "polaraxis" "groupplot" "tikzpicture"))
   (make-simple-profile
    "algorithm2e"
    :opaque-environments '("algorithm" "algorithm*" "algorithmic")
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :opaque))
                      '("KwIn" "KwOut" "KwData" "KwResult" "SetKw")))
   (make-simple-profile
    "algorithmicx"
    :opaque-environments '("algorithm" "algorithmic" "algorithm*" "algorithmic*"))
   (make-simple-profile
    "algorithm"
    :opaque-environments '("algorithm" "algorithmic"))
   (make-simple-profile
    "booktabs"
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :command))
                      '("toprule" "midrule" "bottomrule" "cmidrule"
                        "addlinespace" "specialrule")))
   (make-simple-profile
    "longtable"
    :opaque-environments '("longtable" "longtable*"))
   (make-simple-profile
    "tabularx"
    :opaque-environments '("tabularx" "tabulary" "tabular" "tabular*"))
   (make-simple-profile
    "enumitem"
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :command))
                      '("setlist" "setlistdepth" "newlist" "renewlist")))
   (make-simple-profile
    "biblatex"
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :citation))
                      '("autocite" "parencite" "textcite" "footcite"
                        "supercite" "cite" "nocite" "addbibresource"
                        "printbibliography" "DeclareCiteCommand"))
    :documentation "biblatex citations are kept as raw LaTeX; .bbl is phase 2.")
   (make-simple-profile
    "natbib"
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :citation))
                      '("citep" "citet" "citealp" "citeauthor" "citeyear"
                        "citeyearpar" "nocite" "bibliography" "bibliographystyle")))
   (make-simple-profile
    "cleveref"
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :command))
                      '("cref" "Cref" "crefrange" "Crefrange" "cpageref"
                        "labelcref" "crefname" "Crefname")))
   (make-simple-profile
    "siunitx"
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :command))
                      '("SI" "si" "num" "unit" "qty" "ang" "complexnum"
                        "numlist" "sisetup")))
   (make-simple-profile
    "geometry"
    :documentation "Page geometry only; declarations are kept as preamble.")
   (make-simple-profile
    "xcolor"
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :command))
                      '("textcolor" "color" "colorbox" "fcolorbox"
                        "definecolor" "colorlet")))
   (make-simple-profile
    "fancyhdr"
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :command))
                      '("fancyhead" "fancyfoot" "fancyhf" "pagestyle"
                        "thispagestyle" "headrulewidth" "footrulewidth")))
   (make-simple-profile
    "subcaption"
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :command))
                      '("subcaptionbox" "subref" "Subref")))
   (make-simple-profile
    "float"
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :command))
                      '("floatstyle" "restylefloat" "floatname")))
   (make-simple-profile
    "amsfonts")
   (make-simple-profile
    "bm"
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :math))
                      '("bm" "boldsymbol")))
   (make-simple-profile
    "microtype")
   (make-simple-profile
    "babel")
   (make-simple-profile
    "inputenc")
   (make-simple-profile
    "fontenc")
   (make-simple-profile
    "csquotes"
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :command))
                      '("enquote" "blockquote" "foreignquote" "hyphenquote")))
   (make-simple-profile
    "setspace"
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :command))
                      '("singlespacing" "onehalfspacing" "doublespacing"
                        "setstretch" "setdisplayskipstretch")))
   (make-simple-profile
    "titlesec"
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :command))
                      '("titleformat" "titlespacing" "titlelabel")))
   (make-simple-profile
    "tocloft")
   (make-simple-profile
    "etoolbox"
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :command))
                      '("newtoggle" "settoggle" "iftoggle" "appto" "preto"
                        "patchcmd" "AtBeginEnvironment")))
   (make-simple-profile
    "xparse"
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :command))
                      '("NewDocumentCommand" "RenewDocumentCommand"
                        "ProvideDocumentCommand" "DeclareDocumentCommand")))
   (make-simple-profile
    "ifthen"
    :commands (mapcar (lambda (name) (latex-command-cell name :kind :command))
                      '("ifthenelse" "whiledo" "newboolean" "setboolean")))
   (make-simple-profile
    "multirow")
   (make-simple-profile
    "array")
   (make-simple-profile
    "makecell")
   (make-simple-profile
    "placeins")
   (make-simple-profile
    "indentfirst")
   (make-simple-profile
    "calc")
   (make-simple-profile
    "shellesc")
   (make-simple-profile
    "iftex")
   (make-simple-profile
    "lmodern")
   (make-simple-profile
    "textcomp")
   (make-simple-profile
    "hypcap")
   (make-simple-profile
    "footmisc"))
  "Built-in profile table.  Each profile is a capability hint, not a loader.")

;;; ---------------------------------------------------------------------------
;;; Registration and lookup
;;; ---------------------------------------------------------------------------

(defun profile-name-key (name)
  (string-downcase (string name)))

(defun latex-package-profile-names ()
  (mapcar #'latex-package-profile-name *builtin-latex-profiles*))

(defun find-latex-package-profile (name)
  "Find a profile by its own name or one of its aliases (case-insensitive)."
  (let ((key (profile-name-key name)))
    (or (find key *builtin-latex-profiles*
              :key (lambda (profile)
                     (profile-name-key (latex-package-profile-name profile)))
              :test #'equal)
        (find key *builtin-latex-profiles*
              :key (lambda (profile)
                     (mapcar #'profile-name-key
                             (latex-package-profile-aliases profile)))
              :test (lambda (key aliases) (member key aliases :test #'equal))))))

(defun register-latex-package-profile (profile)
  "Add or replace PROFILE in the builtin table, returning PROFILE.

Replacing by name has two effects: a package file loaded later can refine a
builtin hint, and reloading this system does not accumulate duplicates."
  (check-type profile latex-package-profile)
  (let* ((key (profile-name-key (latex-package-profile-name profile)))
         (existing (find key *builtin-latex-profiles*
                         :key (lambda (one)
                                (profile-name-key
                                 (latex-package-profile-name one)))
                         :test #'equal)))
    (if existing
        (setf *builtin-latex-profiles*
              (substitute profile existing *builtin-latex-profiles*))
        (setf *builtin-latex-profiles*
              (append *builtin-latex-profiles* (list profile))))
    profile))

;;; ---------------------------------------------------------------------------
;;; Context
;;; ---------------------------------------------------------------------------

(defstruct (latex-context
            (:constructor make-latex-context
                (&key document-class document-class-options packages
                      package-options directives
                      environments commands
                      verbatim-environments opaque-environments
                      math-environments
                      unknown-environments unknown-packages notes)))
  (document-class nil)
  (document-class-options nil)
  ;; package names in load order, lowercase
  (packages nil)
  ;; alist name -> raw option string
  (package-options nil)
  ;; plist of `% eikonal:` directives
  (directives nil)
  ;; merged environment/command tables
  (environments nil)
  (commands nil)
  (verbatim-environments nil)
  (opaque-environments nil)
  (math-environments nil)
  (unknown-environments nil)
  (unknown-packages nil)
  (notes nil))

(defmethod print-object ((context latex-context) stream)
  (print-unreadable-object (context stream :type t)
    (format stream "~@[~a~]~@[ ~{~a~^,~}~]"
            (slot-value context 'document-class)
            (slot-value context 'packages))))

(defun directive-value (directives key)
  (getf directives key))

(defun apply-profile (profile context)
  "Merge PROFILE into CONTEXT's derived tables.  Later profiles win."
  (let ((profile-name (latex-package-profile-name profile)))
    (dolist (cell (latex-package-profile-environments profile))
      (setf (latex-context-environments context)
            (acons (car cell) (cdr cell)
                   (remove (car cell) (latex-context-environments context)
                           :key #'car :test #'equal))))
    (dolist (cell (latex-package-profile-commands profile))
      (setf (latex-context-commands context)
            (acons (car cell) (cdr cell)
                   (remove (car cell) (latex-context-commands context)
                           :key #'car :test #'equal))))
    (setf (latex-context-verbatim-environments context)
          (union (latex-package-profile-verbatim-environments profile)
                 (latex-context-verbatim-environments context)
                 :test #'equal))
    (setf (latex-context-opaque-environments context)
          (union (latex-package-profile-opaque-environments profile)
                 (latex-context-opaque-environments context)
                 :test #'equal))
    (setf (latex-context-math-environments context)
          (union (latex-package-profile-math-environments profile)
                 (latex-context-math-environments context)
                 :test #'equal))
    ;; Profiles may also list environments without a parallel flat list.
    (dolist (cell (latex-package-profile-environments profile))
      (case (getf (cdr cell) :kind)
        (:verbatim
         (pushnew (car cell) (latex-context-verbatim-environments context)
                  :test #'equal))
        (:opaque
         (pushnew (car cell) (latex-context-opaque-environments context)
                  :test #'equal))
        (:math
         (pushnew (car cell) (latex-context-math-environments context)
                  :test #'equal))))
    (pushnew profile-name (latex-context-notes context) :test #'equal))
  context)

(defun build-latex-context (&key document-class document-class-options
                                   packages package-options directives)
  "Build the scan context from what the preamble declared.

PACKAGES is in load order.  The document class is applied first, then packages
in order, then `% eikonal:` directives, so a package can override the class and
a directive can override both."
  (let ((context (make-latex-context
                  :document-class (and document-class
                                       (string-downcase document-class))
                  :document-class-options document-class-options
                  :packages (mapcar #'string-downcase packages)
                  :package-options package-options
                  :directives directives)))
    ;; Kernel defaults always exist.
    (apply-profile *core-profile* context)
    (when document-class
      (let ((profile (find-latex-package-profile document-class)))
        (when profile (apply-profile profile context))))
    (dolist (package (latex-context-packages context))
      (let ((profile (find-latex-package-profile package)))
        (if profile
            (apply-profile profile context)
            (pushnew package (latex-context-unknown-packages context)
                     :test #'equal))))
    ;; Directives: (:packages (...)) (:environment-kinds ((name . kind) ...))
    (dolist (package (getf directives :packages))
      (let ((name (string-downcase package)))
        (pushnew name (latex-context-packages context) :test #'equal)
        (let ((profile (find-latex-package-profile name)))
          (cond (profile (apply-profile profile context))
                (t (pushnew name (latex-context-unknown-packages context)
                            :test #'equal))))))
    (let ((kinds (getf directives :environment-kinds)))
      (dolist (cell kinds)
        (setf (latex-context-environments context)
              (acons (string-downcase (car cell)) (list :kind (cdr cell))
                     (remove (string-downcase (car cell))
                             (latex-context-environments context)
                             :key #'car :test #'equal)))
        (case (cdr cell)
          (:verbatim
           (pushnew (string-downcase (car cell))
                    (latex-context-verbatim-environments context)
                    :test #'equal))
          (:opaque
           (pushnew (string-downcase (car cell))
                    (latex-context-opaque-environments context)
                    :test #'equal))
          (:math
           (pushnew (string-downcase (car cell))
                    (latex-context-math-environments context)
                    :test #'equal)))))
    context))

(defun latex-context-package-p (context name)
  (member (string-downcase name) (latex-context-packages context)
          :test #'equal))

(defun latex-context-physics-p (context)
  "True when the preamble loads physics.sty (or a directive asks for it)."
  (and context
       (or (latex-context-package-p context "physics")
           (member "physics" (getf (latex-context-directives context) :packages)
                   :test #'equal))
       t))

(defun latex-context-verbatim-environment-p (context name)
  (member (string-downcase name)
          (latex-context-verbatim-environments context)
          :test #'equal))

(defun latex-context-opaque-environment-p (context name)
  (member (string-downcase name)
          (latex-context-opaque-environments context)
          :test #'equal))

(defun latex-context-math-environment-p (context name)
  (member (string-downcase name)
          (latex-context-math-environments context)
          :test #'equal))

(defun latex-context-environment-kind (context name)
  "Return the scan kind for environment NAME:
:SEMANTIC, :MATH, :VERBATIM, :OPAQUE, or NIL when unknown.

Unknown is not an error: the reader treats it as :OPAQUE and records a note."
  (let* ((key (string-downcase name))
         (cell (cdr (assoc key (latex-context-environments context)
                          :test #'equal))))
    (or (getf cell :kind)
        (cond ((latex-context-verbatim-environment-p context key) :verbatim)
              ((latex-context-math-environment-p context key) :math)
              ((latex-context-opaque-environment-p context key) :opaque)
              (t nil)))))

(defun latex-context-command-info (context name)
  "Return the command plist for NAME, or NIL.  Exact case first (\Tr vs \tr),
then the lowercase fallback."
  (let ((table (latex-context-commands context)))
    (or (cdr (assoc name table :test #'equal))
        (cdr (assoc (string-downcase name) table :test #'equal)))))

(defun latex-environment-kind (name &optional (profiles *builtin-latex-profiles*))
  "Look up NAME in PROFILES; answer :SEMANTIC/:MATH/:VERBATIM/:OPAQUE or NIL.

This is the context-free helper used by tests and by code that has no document."
  (let ((key (string-downcase name))
        (result nil))
    (dolist (profile profiles result)
      (let* ((cell (cdr (assoc key (latex-package-profile-environments profile)
                               :test #'equal)))
             (kind (or (getf cell :kind)
                       (and (member key
                                    (latex-package-profile-verbatim-environments
                                     profile)
                                    :test #'equal)
                            :verbatim)
                       (and (member key
                                    (latex-package-profile-math-environments
                                     profile)
                                    :test #'equal)
                            :math)
                       (and (member key
                                    (latex-package-profile-opaque-environments
                                     profile)
                                    :test #'equal)
                            :opaque))))
        (when kind (setf result kind))))))

(defun latex-command-info (name &optional (profiles *builtin-latex-profiles*))
  "Look up command NAME in PROFILES; return a plist or NIL."
  (let ((key (string-downcase name))
        (result nil))
    (dolist (profile profiles result)
      (let ((info (cdr (assoc key (latex-package-profile-commands profile)
                              :test #'equal))))
        (when info (setf result info))))))
