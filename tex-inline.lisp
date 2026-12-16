;;; LaTeX inline text -> eikonal page elements (strings, styled text runs and
;;; inline objects).  This is the semantic counterpart of the old raw-block
;;; page: no LaTeX command is kept as page source.
(cl:in-package #:eikonal.latex)

(defvar *latex-import-diagnostics* nil
  "Conversion diagnostics collected while importing one document.")

(defvar *tex-import-context* nil
  "Plist of import-time context: :MACROS, :BASE-DIRECTORY, :TARGET-DIRECTORY.")

(defvar *tex-inline-attributes* nil
  "Style attributes of the text run currently being emitted.")

(defparameter *tex-inline-style-commands*
  '(("emph" :italic t)
    ("textit" :italic t)
    ("textbf" :bold t)
    ("texttt" :code t)
    ("sout" :strikethrough t)
    ("st" :strikethrough t)
    ("textsuperscript" :script :super)
    ("textsubscript" :script :sub))
  "Formatting commands mapped to eikonal text-run attributes.")

(defparameter *tex-inline-text-wrappers*
  '("text" "textrm" "textit" "textbf" "textsf" "texttt" "textsc"
    "textup" "textmd" "textnormal" "mbox" "textrm" "textsuperscript"
    "textsubscript" "underline" "textsl" "emph")
  "Commands whose argument contributes text (style handled separately).")

(defparameter *tex-inline-drop-commands*
  '("noindent" "centering" "raggedright" "raggedleft" "raggedbottom"
    "flushbottom" "smallskip" "medskip" "bigskip" "hfill" "vfill"
    "relax" "protect" "slop" "sloppy" "fussy" "clearpage" "cleardoublepage"
    "newpage" "pagebreak" "nopagebreak" "linebreak" "nolinebreak"
    "allowbreak" "small" "footnotesize" "scriptsize" "tiny" "large"
    "Large" "LARGE" "huge" "Huge" "normalsize" "normalfont" "bfseries"
    "itshape" "ttfamily" "sffamily" "rmfamily" "mdseries" "upshape"
    "scshape" "appendix" "tableofcontents" "listoffigures" "listoftables"
    "maketitle" "onecolumn" "twocolumn" "thispagestyle" "pagestyle"
    "bibliographystyle" "bibliography" "printbibliography" "addbibresource")
  "Layout commands dropped from inline text.")

(defparameter *tex-inline-drop-argument-commands*
  '("hspace" "vspace" "phantom" "hphantom" "vphantom" "index"
    "protect" "urlstyle" "enlargethispage")
  "Commands dropped together with their first argument.")

(defparameter *tex-inline-space-commands*
  '("quad" "qquad" "enspace" "enskip" "thinspace" "medspace" "thickspace"
    "," ";" ":" " " "~")
  "Spacing commands represented by one ordinary space in text mode.")

(defparameter *tex-text-symbols*
  '(("LaTeX" . "LaTeX")
    ("TeX" . "TeX")
    ("ldots" . "…")
    ("dots" . "…")
    ("cdots" . "⋯")
    ("vdots" . "⋮")
    ("ddots" . "⋱")
    ("textendash" . "–")
    ("textemdash" . "—")
    ("textquoteleft" . "‘")
    ("textquoteright" . "’")
    ("textquotedblleft" . "“")
    ("textquotedblright" . "”")
    ("textasciitilde" . "~")
    ("textbackslash" . "\\")
    ("textbar" . "|")
    ("`" . "‘")
    ("copyright" . "©")
    ("textregistered" . "®")
    ("texttrademark" . "™")
    ("S" . "§")
    ("P" . "¶")
    ("pounds" . "£")
    ("euro" . "€")
    ("alpha" . "α") ("beta" . "β") ("gamma" . "γ") ("delta" . "δ")
    ("epsilon" . "ε") ("varepsilon" . "ε") ("zeta" . "ζ") ("eta" . "η")
    ("theta" . "θ") ("vartheta" . "ϑ") ("iota" . "ι") ("kappa" . "κ")
    ("lambda" . "λ") ("mu" . "μ") ("nu" . "ν") ("xi" . "ξ")
    ("pi" . "π") ("varpi" . "ϖ") ("rho" . "ρ") ("varrho" . "ϱ")
    ("sigma" . "σ") ("varsigma" . "ς") ("tau" . "τ") ("upsilon" . "υ")
    ("phi" . "φ") ("varphi" . "φ") ("chi" . "χ") ("psi" . "ψ")
    ("omega" . "ω")
    ("Gamma" . "Γ") ("Delta" . "Δ") ("Theta" . "Θ") ("Lambda" . "Λ")
    ("Xi" . "Ξ") ("Pi" . "Π") ("Sigma" . "Σ") ("Upsilon" . "Υ")
    ("Phi" . "Φ") ("Psi" . "Ψ") ("Omega" . "Ω")
    ("infty" . "∞") ("partial" . "∂") ("nabla" . "∇")
    ("sum" . "∑") ("prod" . "∏") ("int" . "∫") ("oint" . "∮")
    ("pm" . "±") ("mp" . "∓") ("times" . "×") ("cdot" . "·")
    ("div" . "÷") ("leq" . "≤") ("le" . "≤") ("geq" . "≥")
    ("ge" . "≥") ("neq" . "≠") ("ne" . "≠") ("approx" . "≈")
    ("equiv" . "≡") ("sim" . "∼") ("propto" . "∝")
    ("rightarrow" . "→") ("to" . "→") ("leftarrow" . "←")
    ("leftrightarrow" . "↔") ("Rightarrow" . "⇒") ("Leftarrow" . "⇐")
    ("Leftrightarrow" . "⇔") ("mapsto" . "↦")
    ("hbar" . "ℏ") ("ell" . "ℓ") ("dagger" . "†") ("dag" . "†")
    ("ddagger" . "‡") ("ddag" . "‡") ("star" . "⋆") ("ast" . "∗")
    ("prime" . "′") ("emptyset" . "∅") ("varnothing" . "∅")
    ("forall" . "∀") ("exists" . "∃") ("neg" . "¬")
    ("in" . "∈") ("notin" . "∉") ("subset" . "⊂") ("subseteq" . "⊆")
    ("supset" . "⊃") ("supseteq" . "⊇") ("cup" . "∪") ("cap" . "∩")
    ("emptyset" . "∅") ("angle" . "∠") ("perp" . "⊥") ("parallel" . "∥"))
  "Commands that appear as ordinary text (outside math) and their Unicode.")

(defun tex-coalesce-elements (elements)
  "Merge adjacent plain strings and adjacent equally-styled text runs."
  (let ((out '()))
    (dolist (element elements (nreverse out))
      (cond
        ((null element) nil)
        ((and (stringp element) (zerop (length element))) nil)
        ((and (stringp element) out (stringp (car out)))
         (setf (car out) (concatenate 'string (car out) element)))
        ((and (typep element 'eikonal.document:text-run)
              out
              (typep (car out) 'eikonal.document:text-run)
              (equal (eikonal.document:node-attributes (car out))
                     (eikonal.document:node-attributes element)))
         (setf (car out)
               (eikonal.document:make-text-run
                (concatenate 'string
                             (eikonal.document:node-text (car out))
                             (eikonal.document:node-text element))
                :attributes
                (eikonal.document:node-attributes (car out)))))
        (t (push element out))))))

(defun tex-element-attachable-p (element)
  "Can ELEMENT carry a :LABEL?"
  (or (typep element 'eikonal.math:formula)
      (typep element 'eikonal.eikon:figure-object)
      (and (consp element) (eq (first element) :block))))

(defun tex-attach-label (element label)
  "Attach LABEL to ELEMENT when it can carry one.  Return true when attached."
  (cond
    ((typep element 'eikonal.math:formula)
     (setf (eikonal.math:formula-label element) label)
     t)
    ((typep element 'eikonal.eikon:figure-object)
     (setf (eikonal.eikon:figure-label element) label)
     t)
    ((and (consp element) (eq (first element) :block))
     (let ((attributes (getf (rest element) :attributes)))
       (unless (getf attributes :label)
         (setf (getf (rest element) :attributes)
               (list* :label label attributes)))
       t))
    (t nil)))

(defun %tex-attach-label-to-last (elements label)
  "Attach LABEL to the last attachable non-line element of ELEMENTS (reversed)."
  (loop for element in elements
        when (and (not (eq element :line))
                  (tex-element-attachable-p element))
          do (return-from %tex-attach-label-to-last
               (tex-attach-label element label)))
  nil)

(defun %tex-inline-math-object (raw style)
  "Convert RAW LaTeX math to a formula object, or NIL when the parser fails."
  (let* ((context *tex-import-context*)
         (expanded (tex-expand-macros raw (getf context :macros))))
    (multiple-value-bind (body labels tag)
        (tex-math-extract-meta expanded)
      (let ((normalized (tex-math-normalize body)))
        (handler-case
            (let* ((node (eikonal.math:latex-string->node normalized))
                   (formula (eikonal.math:make-math-formula
                             node
                             :style (if (eq style :display) :display :inline)
                             :label (first labels)
                             :number tag)))
              (setf (eikonal.math:formula-label formula)
                    (or (first labels)
                        (eikonal.math:formula-label formula)))
              formula)
          (error (condition)
            (push (list :severity :warning
                        :code :math-import-failed
                        :message (format nil "数学无法转换（保留原文 ~s）：~a"
                                         (if (eq style :display)
                                             (format nil "\\[~a\\]" raw)
                                             (format nil "$~a$" raw))
                                         condition))
                  *latex-import-diagnostics*)
            nil))))))

(defun %tex-find-close (text start close)
  "Find unescaped CLOSE at or after START in TEXT; return its index or NIL."
  (let ((index start)
        (length (length text))
        (close-length (length close)))
    (loop while (< index length)
          do (cond
               ((and (<= (+ index close-length) length)
                     (string= close text :start2 index
                              :end2 (+ index close-length)))
                (return index))
               ((char= (char text index) #\\)
                (incf index 2))
               (t (incf index))))))

(defun %tex-inline-math-at (text index style &optional open close)
  "Parse math starting at INDEX.  Return (values ELEMENTS NEXT)."
  (let* ((open (or open
                   (if (eq style :display)
                       (if (and (< (1+ index) (length text))
                                (char= (char text (1+ index)) #\$))
                           "$$" "\\[")
                       "$")))
         (body-start (+ index (length open)))
         (close (or close
                    (if (eq style :display)
                        (if (string= open "$$") "$$" "\\]")
                        "$")))
         (close-index (%tex-find-close text body-start close)))
    (if (null close-index)
        (values (list (subseq text index (min (length text) (1+ index))))
                (1+ index))
        (let* ((raw (subseq text body-start close-index))
               (object (%tex-inline-math-object raw style))
               (next (+ close-index (length close))))
          (if object
              (values (list object) next)
              (values (list (subseq text index next)) next))))))

(defun %tex-citation-object (name text after)
  "Parse a citation command.  Return (values OBJECT NEXT) or NIL."
  (let ((position (%tm-skip-space text after))
        (lower (string-downcase name)))
    (when (and (< position (length text))
               (char= (char text position) #\*))
      (setf position (%tm-skip-space text (1+ position))))
    (let ((optional '()))
      (dotimes (index 2)
        (let ((spaced (%tm-skip-space text position)))
          (if (and (< spaced (length text))
                   (char= (char text spaced) #\[))
              (multiple-value-bind (content next) (%tm-read-bracket text spaced)
                (push content optional)
                (setf position next))
              (setf position spaced))))
      (let ((position (%tm-skip-space text position)))
        (when (and (< position (length text))
                   (char= (char text position) #\{))
          (multiple-value-bind (content next) (%tm-read-group text position)
            (let ((keys (remove "" (split-comma-list content) :test #'string=)))
              (unless (or (null keys) (string= lower "nocite"))
                (let* ((optional (reverse optional))
                       (pre (and (= (length optional) 2) (first optional)))
                       (post (cond
                               ((= (length optional) 1) (first optional))
                               ((= (length optional) 2) (second optional))
                               (t nil)))
                       (form (if (member lower
                                        '("citet" "textcite" "citeauthor"
                                          "citeyear" "citeyearpar" "citet*")
                                        :test #'string=)
                                 :textual
                                 :parenthetical)))
                  (values (eikonal.ebib.page:make-citation
                           :keys keys :pre pre :post post :form form)
                          next))))))))))

(defun %tex-reference-elements (name text after)
  "Parse \\ref-like command.  Return (values ELEMENTS NEXT) or NIL."
  (let ((position (%tm-skip-space text after)))
    (when (and (< position (length text))
               (char= (char text position) #\*))
      (setf position (%tm-skip-space text (1+ position))))
    (when (and (< position (length text))
               (char= (char text position) #\{))
      (multiple-value-bind (content next) (%tm-read-group text position)
        (let ((labels (remove "" (split-comma-list content) :test #'string=)))
          (unless (null labels)
            (let ((objects (mapcar (lambda (label)
                                     (eikonal.eikon:make-cross-reference label))
                                   labels)))
              (values
               (if (string= (string-downcase name) "eqref")
                   (list "(" (first objects) ")")
                   (loop for object in objects
                         for first = t then nil
                         when (not first) collect ", "
                         collect object))
               next))))))))

(defun %tex-includegraphics-width (options)
  (let ((position (search "width=" options :test #'char-equal)))
    (when position
      (let* ((start (+ position 6))
             (end start)
             (length (length options)))
        (loop while (and (< end length)
                         (or (digit-char-p (char options end))
                             (member (char options end) '(#\. #\+ #\-))))
              do (incf end))
        (let ((number (parse-number (subseq options start end))))
          (and number (plusp number) number))))))

(defun parse-number (text)
  (handler-case (let ((*read-eval* nil))
                  (read-from-string text))
    (error () nil)))

(defun %tex-relative-path (path)
  "Resolve PATH (relative to the source .tex) for the target .eikon file."
  (let* ((context *tex-import-context*)
         (base (or (getf context :base-directory) (uiop:getcwd)))
         (target (or (getf context :target-directory) base))
         (absolute (uiop:merge-pathnames* (uiop:parse-native-namestring path) base)))
    (namestring (uiop:enough-pathname absolute target))))

(defun %tex-includegraphics-element (text position)
  "Parse options and path at POSITION.  Return (values IMAGE NEXT) or NIL."
  (let ((cursor (%tm-skip-space text position))
        (options '()))
    (loop while (and (< cursor (length text))
                     (char= (char text cursor) #\[))
          do (multiple-value-bind (content next) (%tm-read-bracket text cursor)
               (push content options)
               (setf cursor (%tm-skip-space text next))))
    (when (and (< cursor (length text))
               (char= (char text cursor) #\{))
      (multiple-value-bind (path next) (%tm-read-group text cursor)
        (let* ((path (string-trim '(#\Space #\Tab #\Newline #\Return) path))
               (width (%tex-includegraphics-width
                       (format nil "~{~a~^,~}" (nreverse options)))))
          (when (plusp (length path))
            (values
             (eikonal.image:make-image
              (%tex-relative-path path)
              :width width)
             next)))))))

(defun %tex-command-name-p (name list)
  (member (string-downcase name) list :test #'string=))

(defun tex-inline-elements (text)
  "Turn a LaTeX text fragment into eikonal page elements."
  (let* ((context *tex-import-context*)
         (text (tex-expand-macros (tex-strip-comments text) (getf context :macros)))
         (text (tex-expand-physics-calls text))
         (elements '())
         (buffer (make-string-output-stream))
         (emitted-p nil))
    (labels
        ((flush-text ()
           (let ((string (get-output-stream-string buffer)))
             (when (plusp (length string))
               (if *tex-inline-attributes*
                   (push (eikonal.document:make-text-run
                          string
                          :attributes (copy-list *tex-inline-attributes*))
                         elements)
                   (push string elements))
               (setf emitted-p t))))
         (push-element (element)
           (when element
             (push element elements)
             (setf emitted-p (not (eq element :line)))))
         (emit-char (character)
           (write-char character buffer)
           (setf emitted-p t))
         (emit-string (string)
           (write-string string buffer)
           (when (plusp (length string)) (setf emitted-p t)))
         (emit-space ()
           (when emitted-p
             (write-char #\Space buffer)
             (setf emitted-p t)))
         (emit-line ()
           (flush-text)
           (push-element :line))
         (emit-elements (list)
           (flush-text)
           (dolist (element list)
             (push-element element)))
         (handle-command (name after)
           (let ((lower (string-downcase name)))
             (cond
               ((string= name "verb")
                (let* ((cursor after)
                       (starred (and (< cursor (length text))
                                     (char= (char text cursor) #\*)))
                       (position (+ cursor (if starred 1 0))))
                  (if (< position (length text))
                      (let* ((delimiter (char text position))
                             (end (position delimiter text
                                            :start (1+ position)))
                             (stop (if end (1+ end) (length text))))
                        (if end
                            (progn
                              (flush-text)
                              (push-element
                               (eikonal.document:make-text-run
                                (subseq text (1+ position) end)
                                :attributes
                                (append *tex-inline-attributes* '(:code t))))
                              (setf emitted-p t)
                              stop)
                            (progn (emit-string "\\verb") after)))
                      (progn (emit-string "\\verb") after))))
               ((string= lower "nocite")
                (let ((position (%tm-skip-space text after)))
                  (when (and (< position (length text))
                             (char= (char text position) #\*))
                    (setf position (%tm-skip-space text (1+ position))))
                  (when (and (< position (length text))
                             (char= (char text position) #\[))
                    (multiple-value-bind (content next) (%tm-read-bracket text position)
                      (declare (ignore content))
                      (setf position (%tm-skip-space text next))))
                  (if (and (< position (length text))
                           (char= (char text position) #\{))
                      (multiple-value-bind (content next) (%tm-read-group text position)
                        (declare (ignore content))
                        next)
                      after)))
               ((member lower *citation-commands* :test #'string=)
                (multiple-value-bind (object next)
                    (%tex-citation-object name text after)
                  (if object
                      (progn (flush-text) (push-element object) next)
                      (handle-unknown-command name after))))
               ((member lower '("ref" "eqref" "pageref" "autoref" "cref"
                                "nameref" "vref")
                        :test #'string=)
                (multiple-value-bind (list next)
                    (%tex-reference-elements name text after)
                  (if list
                      (progn (emit-elements list) next)
                      (handle-unknown-command name after))))
               ((string= name "label")
                (let ((position (%tm-skip-space text after)))
                  (if (and (< position (length text))
                           (char= (char text position) #\{))
                      (multiple-value-bind (content next) (%tm-read-group text position)
                        (flush-text)
                        (unless (%tex-attach-label-to-last elements
                                   (string-trim '(#\Space #\Tab #\Newline #\Return)
                                                content))
                          (push (list :severity :warning
                                      :code :label-without-target
                                      :message (format nil "标签 ~a 没有可挂靠的节点"
                                                       content))
                                *latex-import-diagnostics*))
                        next)
                      after)))
               ((member lower *tex-inline-style-commands* :test #'string=
                        :key #'first)
                (let* ((attributes (cdr (assoc lower *tex-inline-style-commands*
                                               :test #'string=)))
                       (position (%tm-skip-space text after)))
                  (multiple-value-bind (content next)
                      (%tm-read-argument-raw text position)
                    ;; 先按外层属性冲刷当前缓冲：下面的动态绑定只属于参数内容，
                    ;; 不能让 EMIT-ELEMENTS 的回调把外层文字也染成内层样式。
                    (flush-text)
                    (let ((*tex-inline-attributes*
                            (append *tex-inline-attributes* attributes)))
                      (emit-elements (tex-inline-elements content)))
                    next)))
               ((member lower '("emph" "textit" "textbf" "texttt" "textsc"
                                "textsf" "textup" "textmd" "textnormal"
                                "textrm" "mbox" "text" "underline"
                                "textsuperscript" "textsubscript"
                                "email" "pacs" "homepage" "altaffiliation")
                        :test #'string=)
                (let* ((attributes (cdr (assoc lower *tex-inline-style-commands*
                                               :test #'string=)))
                       (position (%tm-skip-space text after)))
                  (multiple-value-bind (content next)
                      (%tm-read-argument-raw text position)
                    (flush-text)
                    (let ((*tex-inline-attributes*
                            (append *tex-inline-attributes* attributes)))
                      (emit-elements (tex-inline-elements content)))
                    next)))
               ((string= lower "texorpdfstring")
                (multiple-value-bind (content after-content)
                    (%tm-read-argument-raw text after)
                  (multiple-value-bind (pdf-version next)
                      (%tm-read-argument-raw text after-content)
                    (declare (ignore pdf-version))
                    (emit-elements (tex-inline-elements content))
                    next)))
               ((member lower '("textcolor") :test #'string=)
                (multiple-value-bind (color after-color)
                    (%tm-read-argument-raw text after)
                  (declare (ignore color))
                  (multiple-value-bind (content next)
                      (%tm-read-argument-raw text after-color)
                    (emit-elements (tex-inline-elements content))
                    next)))
               ((string= lower "color")
                (multiple-value-bind (color next) (%tm-read-argument-raw text after)
                  (declare (ignore color))
                  next))
               ((string= lower "href")
                (multiple-value-bind (url after-url) (%tm-read-argument-raw text after)
                  (multiple-value-bind (label next) (%tm-read-argument-raw text after-url)
                    (flush-text)
                    (push-element (eikonal.hyperlink:make-hyperlink
                                   (tex-inline-plain-text label) url))
                    next)))
               ((string= lower "url")
                (multiple-value-bind (url next) (%tm-read-argument-raw text after)
                  (flush-text)
                  (push-element (eikonal.hyperlink:make-hyperlink url url))
                  next))
               ((string= lower "includegraphics")
                (multiple-value-bind (image next)
                    (%tex-includegraphics-element text after)
                  (if image
                      (progn (flush-text) (push-element image) next)
                      after)))
               ((string= lower "footnote")
                (multiple-value-bind (content next)
                    (%tm-read-argument-raw text after)
                  (emit-elements (list "("))
                  (emit-elements (tex-inline-elements content))
                  (emit-elements (list ")"))
                  next))
               ((member lower '("thanks" "caption") :test #'string=)
                (multiple-value-bind (content next)
                    (%tm-read-argument-raw text after)
                  (when (string= lower "caption")
                    (emit-elements (tex-inline-elements content)))
                  next))
               ((string= lower "item")
                (let ((position (%tm-skip-space text after)))
                  (when (and (< position (length text))
                             (char= (char text position) #\[))
                    (multiple-value-bind (content next) (%tm-read-bracket text position)
                      (declare (ignore content))
                      (setf position next)))
                  (emit-line)
                  position))
               ((member lower '("par" "newline" "linebreak") :test #'string=)
                (emit-line)
                after)
               ((member lower *tex-inline-space-commands* :test #'string=)
                (unless (string= lower "!") (emit-space))
                after)
               ((string= lower "begin")
                (let ((position (%tm-skip-space text after)))
                  (if (and (< position (length text))
                           (char= (char text position) #\{))
                      (multiple-value-bind (environment next)
                          (%tm-read-group text position)
                        (push (list :severity :info
                                    :code :nested-environment
                                    :message (format nil "环境 ~a 出现在段落内"
                                                     environment))
                              *latex-import-diagnostics*)
                        next)
                      after)))
               ((string= lower "end")
                (let ((position (%tm-skip-space text after)))
                  (if (and (< position (length text))
                           (char= (char text position) #\{))
                      (multiple-value-bind (environment next)
                          (%tm-read-group text position)
                        (declare (ignore environment))
                        next)
                      after)))
               ((member lower *tex-inline-drop-argument-commands* :test #'string=)
                (multiple-value-bind (content next)
                    (%tm-read-argument-raw text after)
                  (declare (ignore content))
                  next))
               ((member lower *tex-inline-drop-commands* :test #'string=)
                after)
               (t
                (let ((symbol (cdr (assoc name *tex-text-symbols* :test #'string=))))
                  (if symbol
                      (progn (emit-string symbol) after)
                      (handle-unknown-command name after)))))))
         (handle-unknown-command (name after)
           (let ((position (%tm-skip-space text after)))
             ;; Unknown command with optional arguments and one braced argument:
             ;; keep the argument's visible content, drop the command wrapper.
             (loop while (and (< position (length text))
                              (char= (char text position) #\[))
                   do (multiple-value-bind (content next)
                          (%tm-read-bracket text position)
                        (declare (ignore content))
                        (setf position (%tm-skip-space text next))))
             (if (and (< position (length text))
                      (char= (char text position) #\{))
                 (multiple-value-bind (content next) (%tm-read-group text position)
                   (push (list :severity :warning
                               :code :unknown-command
                               :message (format nil "未知命令 \\~a：保留参数内容" name))
                         *latex-import-diagnostics*)
                   (emit-elements (tex-inline-elements content))
                   next)
                 (progn
                   (push (list :severity :warning
                               :code :unknown-command
                               :message (format nil "未知命令 \\~a：按文字保留" name))
                         *latex-import-diagnostics*)
                   (emit-string (concatenate 'string "\\" name))
                   after)))))
      (let ((index 0)
            (length (length text)))
        (loop while (< index length)
              do (let ((character (char text index)))
                   (cond
                     ((char= character #\\)
                      (multiple-value-bind (name after)
                          (%tm-read-command-name text index)
                        (cond
                          ((null name) (emit-char #\\) (incf index))
                          ((string= name "(")
                           (multiple-value-bind (list next)
                               (%tex-inline-math-at text index :inline "\\(" "\\)")
                             (emit-elements list)
                             (setf index next)))
                          ((string= name "[")
                           (multiple-value-bind (list next)
                               (%tex-inline-math-at text index :display "\\[" "\\]")
                             (emit-elements list)
                             (setf index next)))
                          ((string= name "\\")
                           (emit-line)
                           (setf index after))
                          ((member name '("$" "%" "&" "#" "_" "{" "}") :test #'string=)
                           (emit-char (char name 0))
                           (setf index after))
                          ((string= name " ")
                           (emit-space)
                           (setf index after))
                          ((member name '("," ";" ":" "!") :test #'string=)
                           (unless (string= name "!") (emit-space))
                           (setf index after))
                          (t (setf index (handle-command name after))))))
                     ((char= character #\$)
                      (let ((double (and (< (1+ index) length)
                                         (char= (char text (1+ index)) #\$))))
                        (multiple-value-bind (list next)
                            (%tex-inline-math-at text index
                                                 (if double :display :inline))
                          (emit-elements list)
                          (setf index next))))
                     ((char= character #\{) (incf index))
                     ((char= character #\}) (incf index))
                     ((char= character #\~) (emit-space) (incf index))
                     ((member character '(#\Space #\Tab #\Newline #\Return)
                              :test #'char=)
                      (loop while (and (< index length)
                                       (member (char text index)
                                               '(#\Space #\Tab #\Newline #\Return)
                                               :test #'char=))
                            do (incf index))
                      (emit-space))
                     (t (emit-char character) (incf index)))))
        (flush-text))
      (tex-coalesce-elements (nreverse elements)))))

(defun tex-inline-plain-text (text)
  "Flatten a LaTeX text fragment to plain text (for captions, fields)."
  (let* ((*tex-inline-attributes* nil)
         (elements (tex-inline-elements text)))
    (with-output-to-string (out)
      (dolist (element elements)
        (cond
          ((stringp element) (write-string element out))
          ((eq element :line) (write-char #\Space out))
          ((typep element 'eikonal.document:text-run)
           (write-string (eikonal.document:node-text element) out))
          (t
           (let ((node (eikonal.page:document-node-from-page-element element)))
             (write-string (eikonal.document:node-plain-text node) out))))))))

;;; ---------------------------------------------------------------------------
;;; Caption flattening: formulas, references and citations become readable text.
;;; ---------------------------------------------------------------------------

(defvar *tex-caption-label-numbers* nil
  "LABEL -> formatted number while flattening captions, or NIL outside a pass.")

(defvar *tex-caption-citation-records* nil
  "KEY -> plist (:NUMBER :LABEL) while flattening captions, or NIL.")

(defvar *tex-caption-bibliography* nil
  "EBIB database used to summarize citations in captions, or NIL.")

(defparameter *tex-caption-math-symbols*
  '(("langle" . "⟨") ("rangle" . "⟩")
    ("lvert" . "|") ("rvert" . "|") ("lVert" . "‖") ("rVert" . "‖")
    ("vert" . "|") ("Vert" . "‖")
    ("uparrow" . "↑") ("downarrow" . "↓")
    ("Uparrow" . "⇑") ("Downarrow" . "⇓")
    ("updownarrow" . "↕") ("Updownarrow" . "⇕")
    ("lesssim" . "≲") ("gtrsim" . "≳") ("ll" . "≪") ("gg" . "≫")
    ("simeq" . "≃") ("circ" . "∘") ("prime" . "′")
    ("quad" . " ") ("qquad" . "  ")
    ("enspace" . " ") ("enskip" . " ")
    ("thinspace" . " ") ("medspace" . " ") ("thickspace" . " "))
  "Math symbols and spacing commands not already in *TEX-TEXT-SYMBOLS*.")

(defparameter *tex-caption-math-wrappers*
  '("mathrm" "mathbf" "mathit" "mathcal" "mathbb" "mathfrak" "mathsf"
    "mathtt" "pmb" "bm" "boldsymbol" "hat" "widehat" "bar" "overline"
    "underline" "tilde" "widetilde" "vec" "dot" "ddot" "text" "textrm"
    "textit" "textbf" "mbox" "operatorname" "textnormal" "textsc" "textsf"
    "mathop" "mathbin" "mathrel" "mathord" "mathopen" "mathclose"
    "mathinner" "substack" "overset" "underset" "stackrel")
  "Commands whose argument is kept but whose name is dropped in caption math.")

(defparameter *tex-caption-math-layout-commands*
  '("left" "right" "middle" "big" "Big" "bigg" "Bigg"
    "bigl" "bigr" "Bigl" "Bigr" "biggl" "biggr" "Biggl" "Biggr"
    "displaystyle" "textstyle" "scriptstyle" "scriptscriptstyle"
    "limits" "nolimits"
    "rm" "bf" "it" "sl" "sf" "tt"
    "tiny" "scriptsize" "footnotesize" "small" "normalsize"
    "large" "Large" "LARGE" "huge" "Huge")
  "Layout switches dropped in caption math.")

(defparameter *tex-caption-math-drop-argument-commands*
  '("phantom" "hphantom" "vphantom" "hspace" "vspace" "kern" "mkern")
  "Commands dropped together with their first argument in caption math.")

(defun %tex-caption-symbol (name)
  (or (cdr (assoc name *tex-text-symbols* :test #'string=))
      (cdr (assoc name *tex-caption-math-symbols* :test #'string=))))

(defun %tex-caption-skip-space (string index)
  (loop while (and (< index (length string))
                   (member (char string index)
                           '(#\Space #\Tab #\Newline #\Return)))
        do (incf index))
  index)

(defun %tex-caption-math-argument (string index)
  "Return (values CONTENT NEXT) for one TeX math argument at INDEX."
  (let ((position (%tex-caption-skip-space string index)))
    (cond
      ((>= position (length string)) (values "" position))
      ((char= (char string position) #\{)
       (let ((depth 1) (end (1+ position)))
         (loop while (and (< end (length string)) (plusp depth))
               do (case (char string end)
                    (#\{ (incf depth))
                    (#\} (decf depth)))
                  (incf end))
         (values (if (plusp depth)
                     (subseq string (1+ position))
                     (subseq string (1+ position) (1- end)))
                 end)))
      (t (values (subseq string position (1+ position)) (1+ position))))))

(defun %tex-caption-math-optional (string index)
  (let ((position (%tex-caption-skip-space string index)))
    (if (and (< position (length string))
             (char= (char string position) #\[))
        (let ((end (position #\] string :start (1+ position))))
          (if end (1+ end) position))
        position)))

(defun %tex-caption-math-command (string index)
  "At backslash INDEX, return (values NAME AFTER)."
  (let ((position (1+ index)))
    (if (and (< position (length string))
             (alpha-char-p (char string position)))
        (let ((start position))
          (loop while (and (< position (length string))
                           (alpha-char-p (char string position)))
                do (incf position))
          (values (subseq string start position) position))
        (values "" position))))

(defun %tex-caption-collapse-spaces (string)
  (with-output-to-string (out)
    (let ((space-p nil) (started-p nil))
      (loop for character across string
            do (cond
                 ((member character '(#\Space #\Tab #\Newline #\Return))
                  (when started-p (setf space-p t)))
                 (t
                  (when space-p
                    (write-char #\Space out)
                    (setf space-p nil))
                  (setf started-p t)
                  (write-char character out)))))))

(defun %tex-caption-math-text (latex)
  "A readable approximation of a formula's LaTeX fragment for caption strings."
  (let ((length (length latex))
        (out (make-string-output-stream))
        (index 0))
    (labels ((emit (character) (write-char character out))
             (emit-string (string) (write-string string out)))
      (loop while (< index length)
            do (let ((character (char latex index)))
                 (cond
                   ((char= character #\\)
                    (multiple-value-bind (name after)
                        (%tex-caption-math-command latex index)
                      (cond
                        ((string= name "")
                         (if (< after length)
                             (let ((next (char latex after)))
                               (cond
                                 ((member next '(#\, #\; #\: #\! #\-))
                                  (setf index (1+ after)))
                                 ((char= next #\\)
                                  (emit #\Space)
                                  (incf after)
                                  (when (and (< after length)
                                             (char= (char latex after) #\*))
                                    (incf after))
                                  (setf index after))
                                 ((char= next #\Space)
                                  (emit #\Space)
                                  (setf index (1+ after)))
                                 (t
                                  (emit next)
                                  (setf index (1+ after)))))
                             (setf index after)))
                        ((%tex-caption-symbol name)
                         (emit-string (%tex-caption-symbol name))
                         (setf index after))
                        ((string= name "frac")
                         (multiple-value-bind (first next)
                             (%tex-caption-math-argument latex after)
                           (multiple-value-bind (second last)
                               (%tex-caption-math-argument latex next)
                             (emit #\()
                             (emit-string (%tex-caption-math-text first))
                             (emit-string ")/(")
                             (emit-string (%tex-caption-math-text second))
                             (emit #\))
                             (setf index last))))
                        ((string= name "sqrt")
                         (let ((position
                                 (%tex-caption-math-optional latex after)))
                           (multiple-value-bind (content next)
                               (%tex-caption-math-argument latex position)
                             (emit-string "√(")
                             (emit-string (%tex-caption-math-text content))
                             (emit #\))
                             (setf index next))))
                        ((member name '("begin" "end") :test #'string=)
                         (multiple-value-bind (content next)
                             (%tex-caption-math-argument latex after)
                           (declare (ignore content))
                           (setf index next)))
                        ((member name
                                 *tex-caption-math-drop-argument-commands*
                                 :test #'string=)
                         (multiple-value-bind (content next)
                             (%tex-caption-math-argument latex after)
                           (declare (ignore content))
                           (setf index next)))
                        ((member name *tex-caption-math-wrappers*
                                 :test #'string=)
                         (setf index after))
                        ((member name *tex-caption-math-layout-commands*
                                 :test #'string=)
                         (setf index after))
                        (t
                         (emit-string name)
                         (setf index after)))))
                   ((member character '(#\{ #\} #\$)) (incf index))
                   ((char= character #\~) (emit #\Space) (incf index))
                   ((char= character #\_) (emit #\_) (incf index))
                   ((char= character #\^) (emit #\^) (incf index))
                   ((char= character #\&) (emit #\Space) (incf index))
                   (t (emit character) (incf index))))))
    (%tex-caption-collapse-spaces (get-output-stream-string out))))

(defun %tex-caption-bibliography-summary (key)
  (when *tex-caption-bibliography*
    (let ((entry (ignore-errors
                   (ebib:find-entry *tex-caption-bibliography* key))))
      (and entry
           (ignore-errors
            (ebib:entry-summary entry
                                :database *tex-caption-bibliography*))))))

(defun %tex-caption-citation-text (citation)
  (let* ((keys (eikonal.ebib.page:citation-keys citation))
         (records (mapcar (lambda (key)
                            (and *tex-caption-citation-records*
                                 (gethash key
                                          *tex-caption-citation-records*)))
                          keys))
         (numeric (some (lambda (record)
                           (and record (getf record :number)))
                        records)))
    (if numeric
        (format nil "[~{~a~^, ~}]"
                (loop for key in keys
                      for record in records
                      collect (or (and record (getf record :number))
                                  (%tex-caption-bibliography-summary key)
                                  key)))
        (format nil "(~{~a~^; ~})"
                (loop for key in keys
                      for record in records
                      collect (or (and record (getf record :label))
                                  (%tex-caption-bibliography-summary key)
                                  key))))))

(defun %tex-caption-cross-reference-text (reference)
  (let* ((label (eikonal.eikon:cross-reference-label reference))
         (key (and label
                   (eikonal.eikon:cross-reference-normalize-label label)))
         (value (and key
                     *tex-caption-label-numbers*
                     (gethash key *tex-caption-label-numbers*))))
    (or value label "?")))

(defun %tex-caption-element-text (element)
  (cond
    ((null element) "")
    ((stringp element) element)
    ((eq element :line) " ")
    ((typep element 'eikonal.document:text-run)
     (eikonal.document:node-text element))
    ((typep element 'eikonal.math:formula)
     (%tex-caption-math-text
      (eikonal.math:formula->latex element)))
    ((typep element 'eikonal.eikon:cross-reference)
     (%tex-caption-cross-reference-text element))
    ((typep element 'eikonal.ebib.page:citation-object)
     (%tex-caption-citation-text element))
    (t
     (let ((node (eikonal.page:document-node-from-page-element element)))
       (eikonal.document:node-plain-text node)))))

(defun tex-inline-caption-text (text)
  "Flatten a caption to a string, keeping readable math, refs and citations."
  (let* ((*tex-inline-attributes* nil)
         (elements (tex-inline-elements text)))
    (%tex-caption-collapse-spaces
     (with-output-to-string (out)
       (dolist (element elements)
         (write-string (%tex-caption-element-text element) out))))))
