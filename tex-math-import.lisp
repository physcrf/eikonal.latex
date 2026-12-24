;;; LaTeX math -> the normal form eikonal.math reads.
;;;
;;; The semantic importer wants `(math …)` nodes, not raw math source.  This
;;; file turns physics.sty calls into plain LaTeX math and normalises the
;;; wrapper/environment subset eikonal.math understands.  When something is
;;; outside that subset the caller keeps the original text as a visible fallback
;;; and records a diagnostic (see tex-semantic.lisp).
(cl:in-package #:eikonal.latex)

;;; ---------------------------------------------------------------------------
;;; physics.sty calls -> LaTeX math
;;; ---------------------------------------------------------------------------

(defun %physics-delimiter-tex (delimiter)
  (cond
    ((null delimiter) "")
    ((member delimiter '("(" ")" "[" "]" "|") :test #'string=) delimiter)
    ((string= delimiter "{") "\\{")
    ((string= delimiter "}") "\\}")
    ((string= delimiter "‖") "\\|")
    ((string= delimiter "⟨") "\\langle")
    ((string= delimiter "⟩") "\\rangle")
    ((or (string= delimiter "\\{") (string= delimiter "\\}")) delimiter)
    ((or (string= delimiter "\\langle") (string= delimiter "\\rangle")) delimiter)
    ((string= delimiter "\\|") "\\|")
    ((string= delimiter ".") ".")
    (t delimiter)))

(defun %physics-clean-content (argument)
  (let ((content (tex-expand-physics-calls (physics-argument-content argument))))
    (setf content (string-trim '(#\Space #\Tab #\Newline #\Return) content))
    (when (and (>= (length content) 5)
               (string= "\\left" content :end2 5))
      (setf content (string-left-trim
                     '(#\Space #\Tab #\Newline #\Return)
                     (subseq content 5))))
    (when (and (>= (length content) 6)
               (string= "\\right" content :start2 (- (length content) 6)))
      (setf content (subseq content 0 (- (length content) 6))))
    (string-trim '(#\Space #\Tab #\Newline #\Return) content)))

(defun %physics-fence (open close content)
  (format nil "\\left~a ~a \\right~a"
          (%physics-delimiter-tex open)
          content
          (%physics-delimiter-tex close)))

(defun %physics-default-fence (kind content)
  (ecase kind
    (:paren (%physics-fence "(" ")" content))
    (:bracket (%physics-fence "[" "]" content))
    (:brace (%physics-fence "{" "}" content))
    (:bar (%physics-fence "|" "|" content))
    (:double-bar (%physics-fence "‖" "‖" content))))

(defun %physics-quantity-fence (call argument)
  (let ((kind (cond
                ((string= (physics-call-command call) "abs") :bar)
                ((string= (physics-call-command call) "norm") :double-bar)
                (t :paren))))
    (if (eq (physics-argument-kind argument) :delimited)
        (%physics-fence (physics-argument-open argument)
                        (physics-argument-close argument)
                        (%physics-clean-content argument))
        (%physics-default-fence kind (%physics-clean-content argument)))))

(defun %physics-derivative (call)
  (let* ((arguments (physics-call-arguments call))
         (order (physics-call-optional-argument call))
         (function (first arguments))
         (variables (rest arguments))
         (name (physics-call-command call))
         (partial-p (member name '("pdv" "fdv") :test #'string=))
         (operator (cond ((string= name "pdv") "\\partial")
                         ((string= name "fdv") "\\delta")
                         (t "d")))
         (order (and order (string-trim '(#\Space #\Tab) order)))
         (order (if (and order (plusp (length order))) order "1")))
    (flet ((arg (argument) (and argument (%physics-clean-content argument)))
           (sup (text) (if (and text (not (string= text "1")))
                           (format nil "^{~a}" text) "")))
      (cond
        ((null variables)
         (if function
             ;; \dv{x} or \pdv{x}: derivative operator w.r.t. x.
             (format nil "\\frac{~a~a}{~a~a~a}"
                     operator "" operator (arg function) (sup order))
             nil))
        (t
         (let ((numerator
                 (format nil "~a~a ~a"
                         operator (sup order)
                         (or (arg function) "")))
               (denominator
                 (if (null (rest variables))
                     (format nil "~a~a~a" operator (arg (first variables))
                             (sup order))
                     (format nil "~{~a~^ ~}"
                             (loop for variable in variables
                                   collect (format nil "~a~a" operator
                                                   (arg variable)))))))
           (format nil "\\frac{~a}{~a}" numerator denominator)))))))

(defun %physics-matrix (call)
  (let* ((argument (first (physics-call-arguments call)))
         (command (physics-call-command call))
         (environment
           (cond
             ((string= command "pmqty") "pmatrix")
             ((string= command "bmqty") "bmatrix")
             ((string= command "Bmqty") "Bmatrix")
             ((string= command "vmqty") "vmatrix")
             ((string= command "Vmqty") "Vmatrix")
             ((string= command "mqty")
              (if (eq (physics-argument-kind argument) :delimited)
                  (let ((open (physics-argument-open argument)))
                    (cond
                      ((string= open "(") "pmatrix")
                      ((string= open "[") "bmatrix")
                      ((string= open "{") "Bmatrix")
                      ((string= open "|") "vmatrix")
                      ((string= open "‖") "Vmatrix")
                      (t "matrix")))
                  "matrix"))
             (t "matrix"))))
    (format nil "\\begin{~a}~a\\end{~a}"
            environment
            (%physics-clean-content argument)
            environment)))

(defun physics-call->tex (call)
  "Convert a PHYSICS-CALL to plain LaTeX math, or NIL when unknown."
  (let* ((name (physics-call-command call))
         (arguments (physics-call-arguments call))
         (first (first arguments))
         (second (second arguments))
         (third (third arguments))
         (arg (lambda (argument)
                (and argument (%physics-clean-content argument))))
         (fence (lambda (open close content) (%physics-fence open close content))))
    (cond
      ((member name '("qty" "abs" "norm" "eval" "order") :test #'string=)
       (case (intern (string-upcase name) :keyword)
         (:qty (%physics-quantity-fence call first))
         (:abs (%physics-fence "|" "|" (funcall arg first)))
         (:norm (%physics-fence "‖" "‖" (funcall arg first)))
         (:eval (format nil "\\left. ~a \\right|" (funcall arg first)))
         (:order (format nil "\\mathcal{O}\\left( ~a \\right)" (funcall arg first)))))
      ((string= name "dd")
       (let ((order (physics-call-optional-argument call))
             (argument (funcall arg first)))
         (concatenate
          'string
          "\\mathrm{d}"
          (if (and order (not (string= order "1")))
              (format nil "^{~a}" order)
              "")
          (if argument (concatenate 'string " " argument) ""))))
      ((string= name "dv") (%physics-derivative call))
      ((string= name "pdv") (%physics-derivative call))
      ((string= name "fdv") (%physics-derivative call))
      ((string= name "bra") (funcall fence "⟨" "|" (funcall arg first)))
      ((string= name "ket") (funcall fence "|" "⟩" (funcall arg first)))
      ((string= name "braket")
       (if second
           (format nil "\\left\\langle ~a ~a ~a \\right\\rangle"
                   (funcall arg first) "|" (funcall arg second))
           (format nil "\\left\\langle ~a \\right\\rangle"
                   (funcall arg first))))
      ((member name '("dyad" "ketbra") :test #'string=)
       (format nil "\\left| ~a \\right\\rangle \\left\\langle ~a \\right|"
               (funcall arg first) (funcall arg second)))
      ((member name '("expval" "ev") :test #'string=)
       (if second
           (format nil "\\left\\langle ~a ~a ~a \\right\\rangle"
                   (funcall arg first) "|" (funcall arg second))
           (format nil "\\left\\langle ~a \\right\\rangle"
                   (funcall arg first))))
      ((string= name "mel")
       (format nil "\\left\\langle ~a ~a ~a ~a ~a \\right\\rangle"
               (funcall arg first) "|" (funcall arg second) "|"
               (funcall arg third)))
      ((string= name "comm")
       (format nil "\\left[ ~a , ~a \\right]"
               (funcall arg first) (funcall arg second)))
      ((string= name "acomm")
       (format nil "\\left\\{ ~a , ~a \\right\\}"
               (funcall arg first) (funcall arg second)))
      ((string= name "vb") (format nil "\\mathbf{~a}" (funcall arg first)))
      ((string= name "va") (format nil "\\vec{~a}" (funcall arg first)))
      ((string= name "vu") (format nil "\\hat{~a}" (funcall arg first)))
      ((string= name "grad") "\\nabla")
      ((string= name "div") "\\nabla\\cdot")
      ((string= name "curl") "\\nabla\\times")
      ((string= name "laplacian") "\\nabla^{2}")
      ((string= name "Tr") "\\operatorname{Tr}")
      ((string= name "tr") "\\operatorname{tr}")
      ((member name '("mqty" "pmqty" "bmqty" "Bmqty" "vmqty" "Vmqty")
               :test #'string=)
       (%physics-matrix call))
      (t nil))))

(defun tex-expand-physics-calls (text)
  "Replace top-level physics.sty calls in TEXT with plain LaTeX math."
  (let ((calls (physics-calls-in-string text))
        (index 0)
        (out (make-string-output-stream)))
    (dolist (call calls)
      (when (>= (physics-call-start call) index)
        (write-string (subseq text index (physics-call-start call)) out)
        (let ((replacement (physics-call->tex call)))
          (write-string (or replacement (physics-call-raw call)) out))
        (setf index (physics-call-end call))))
    (write-string (subseq text (min index (length text))) out)
    (get-output-stream-string out)))

;;; ---------------------------------------------------------------------------
;;; Math normalisation
;;; ---------------------------------------------------------------------------

(defparameter *math-environment-map*
  '(("equation" . nil)
    ("equation*" . nil)
    ("displaymath" . nil)
    ("math" . nil)
    ("align" . "aligned")
    ("align*" . "aligned")
    ("alignat" . "aligned")
    ("alignat*" . "aligned")
    ("flalign" . "aligned")
    ("flalign*" . "aligned")
    ("gather" . "aligned")
    ("gather*" . "aligned")
    ("gathered" . "aligned")
    ("multline" . "aligned")
    ("multline*" . "aligned")
    ("split" . "aligned")
    ("eqnarray" . "aligned")
    ("eqnarray*" . "aligned")
    ("subequations" . nil)
    ("smallmatrix" . "matrix")
    ("dcases" . "cases")
    ("rcases" . "cases"))
  "LaTeX math environments mapped to what eikonal.math's parser knows.
NIL drops the wrapper (equation/subequations).")

(defparameter *math-drop-commands*
  '("nonumber" "notag" "displaystyle" "textstyle" "scriptstyle"
    "scriptscriptstyle" "limits" "nolimits" "allowbreak" "nobreak"
    "relax" "protect" "small" "footnotesize" "scriptsize" "tiny"
    "large" "Large" "LARGE" "huge" "Huge" "normalsize" "rm" "bf" "it"
    "sf" "tt" "cal" "mit" "oldstyle"
    "thinspace" "negthinspace" "medspace" "negmedspace"
    "thickspace" "negthickspace" "enspace" "enskip"
    "quad" "qquad")
  "Commands dropped from math (layout only, no content).")

(defparameter *math-size-commands*
  '("bigm" "Bigm" "biggm" "Biggm")
  "Size commands the core math parser cannot represent.
The supported sizes stay in the math source: dropping \\Big turns
\\exp\\Big[...] into \\exp[...], and the physics-style auto-sizing then
reads the bracket as an argument (a row break inside it fails).")

(defparameter *math-drop-argument-commands*
  '("hspace" "vspace" "phantom" "hphantom" "vphantom" "mspace" "color")
  "Commands whose single argument is dropped.")

(defparameter *math-one-argument-commands*
  '("mathrm" "mathbf" "mathcal" "mathbb" "mathfrak" "mathsf" "mathtt"
    "mathit" "bm" "boldsymbol" "operatorname")
  "Commands with one math argument; a bare token gets braces added.")

(defparameter *math-two-argument-commands*
  '("frac" "dfrac" "tfrac" "overset" "underset" "stackrel")
  "Commands with two math arguments; bare tokens get braces added.")

(defparameter *math-other-wrappers*
  '("overline" "underline" "hat" "bar" "vec" "tilde" "dot" "ddot"
    "acute" "grave" "breve" "check" "cancel" "boxed" "overbrace"
    "underbrace")
  "One-argument wrappers that eikonal.math's parser understands.")

(defun %math-environment-name (name)
  (let ((entry (assoc (string-downcase name) *math-environment-map*
                      :test #'string=)))
    (if entry (cdr entry) (string-downcase name))))

(defun %math-read-argument (text position depth)
  "Read one math argument; return (values NORMALIZED NEXT)."
  (let ((position (%tm-skip-space text position)))
    (cond
      ((>= position (length text))
       (values "" position))
      ((char= (char text position) #\{)
       (multiple-value-bind (content next) (%tm-read-group text position)
         (values (%math-normalize-string content (1+ depth)) next)))
      ((char= (char text position) #\\)
       (multiple-value-bind (name next) (%tm-read-command-name text position)
         (cond
           ((null name) (values "" next))
           ((member name *math-one-argument-commands* :test #'string=)
            (multiple-value-bind (argument after)
                (%math-read-argument text next (1+ depth))
              (values (format nil "\\~a{~a}" name argument) after)))
           ((member name *math-two-argument-commands* :test #'string=)
            (multiple-value-bind (arguments after)
                (%math-normalize-wrapper-args text next 2 (1+ depth))
              (values (with-output-to-string (out)
                        (write-char #\\ out)
                        (write-string name out)
                        (dolist (argument arguments)
                          (write-char #\{ out)
                          (write-string argument out)
                          (write-char #\} out)))
                      after)))
           ((member name *math-other-wrappers* :test #'string=)
            (multiple-value-bind (argument after)
                (%math-read-argument text next (1+ depth))
              (values (format nil "\\~a{~a}" name argument) after)))
           (t (values (concatenate 'string "\\" name) next)))))
      (t
       (values (string (char text position)) (1+ position))))))

(defun %math-normalize-wrapper-args (text position count depth)
  "Read COUNT arguments at POSITION; return (values LIST NEXT)."
  (let ((position position)
        (arguments '()))
    (dotimes (index count)
      (multiple-value-bind (argument next)
          (%math-read-argument text position depth)
        (push argument arguments)
        (setf position next)))
    (values (nreverse arguments) position)))

(defun %math-normalize-text (text)
  "Replace TeX mode switches such as `{\\rm x}' with `{\\mathrm{x}}'."
  (with-output-to-string (out)
    (let ((index 0)
          (length (length text)))
      (loop while (< index length)
            do (let ((character (char text index)))
                 (if (and (char= character #\{)
                          (< (+ index 3) length)
                          (char= (char text (1+ index)) #\\)
                          (let ((end (+ index 2)))
                            (loop while (and (< end length)
                                             (alpha-char-p (char text end)))
                                  do (incf end))
                            (and (member (subseq text (+ index 2) end)
                                         '("rm" "bf" "it" "sf" "tt" "cal")
                                         :test #'string=)
                                 (or (= end length)
                                     (not (alpha-char-p (char text end)))))))
                     (let* ((start (+ index 2))
                            (end start))
                       (loop while (and (< end length)
                                        (alpha-char-p (char text end)))
                             do (incf end))
                       (let ((mode (subseq text start end))
                             (cursor end))
                         (loop while (and (< cursor length)
                                          (%tm-space-p (char text cursor)))
                               do (incf cursor))
                         (let ((depth 0)
                               (close nil))
                           (loop for scan from cursor below length
                                 do (let ((one (char text scan)))
                                      (cond
                                        ((char= one #\{) (incf depth))
                                        ((char= one #\})
                                         (if (zerop depth)
                                             (progn (setf close scan) (return))
                                             (decf depth))))))
                           (if close
                               (let ((mapped (cdr (assoc mode
                                                         '(("rm" . "mathrm")
                                                           ("bf" . "mathbf")
                                                           ("it" . "mathit")
                                                           ("sf" . "mathsf")
                                                           ("tt" . "mathtt")
                                                           ("cal" . "mathcal"))
                                                         :test #'string=))))
                                 (write-char #\{ out)
                                 (write-char #\\ out)
                                 (write-string mapped out)
                                 (write-char #\{ out)
                                 (write-string (%math-normalize-text
                                                (subseq text cursor close))
                                               out)
                                 (write-string "}}" out)
                                 (setf index (1+ close)))
                               (progn (write-char character out)
                                      (incf index))))))
                     (progn (write-char character out) (incf index))))))))

(defun %math-normalize-string (text depth)
  (if (> depth 10)
      text
      (let* ((text (%math-normalize-text text))
            (out (make-string-output-stream))
            (index 0)
            (length (length text)))
        (labels ((write-command (name)
                   (write-char #\\ out)
                   (write-string name out))
                 (drop-argument (position)
                   (let ((position (%tm-skip-space text position)))
                     (when (and (< position (length text))
                                (char= (char text position) #\*))
                       (incf position)
                       (setf position (%tm-skip-space text position)))
                     (cond
                       ((and (< position (length text))
                             (char= (char text position) #\{))
                        (multiple-value-bind (content next)
                            (%tm-read-group text position)
                          (declare (ignore content))
                          next))
                       ((and (< position (length text))
                             (char= (char text position) #\[))
                        (multiple-value-bind (content next)
                            (%tm-read-bracket text position)
                          (declare (ignore content))
                          next))
                       (t position)))))
          (loop while (< index length)
                do (let ((character (char text index)))
                     (cond
                       ((char= character #\\)
                        (multiple-value-bind (name after)
                            (%tm-read-command-name text index)
                          (if (null name)
                              (progn (write-char character out) (incf index))
                              (cond
                                ((member name '("begin" "end") :test #'string=)
                                 (let ((position (%tm-skip-space text after)))
                                   (if (and (< position (length text))
                                            (char= (char text position) #\{))
                                       (multiple-value-bind (environment next)
                                           (%tm-read-group text position)
                                         (let ((mapped (%math-environment-name environment)))
                                           (when mapped
                                             (write-command name)
                                             (write-char #\{ out)
                                             (write-string mapped out)
                                             (write-char #\} out))
                                           (setf index next)))
                                       (progn (write-command name)
                                              (setf index after)))))
                                ((or (string= name "label") (string= name "tag"))
                                 (setf index (drop-argument after)))
                                ((string= name "color")
                                 (setf index (drop-argument after)))
                                ((string= name "textcolor")
                                 (let ((position (drop-argument after)))
                                   (multiple-value-bind (content next)
                                       (%math-read-argument text position (1+ depth))
                                     (write-char #\{ out)
                                     (write-string content out)
                                     (write-char #\} out)
                                     (setf index next))))
                                ((member name *math-drop-argument-commands* :test #'string=)
                                 (setf index (drop-argument after)))
                                ((member name *math-drop-commands* :test #'string=)
                                 (setf index after))
                                ((member name *math-size-commands* :test #'string=)
                                 (setf index after))
                                ((member name *math-one-argument-commands* :test #'string=)
                                 (multiple-value-bind (argument next)
                                     (%math-read-argument text after (1+ depth))
                                   (write-command name)
                                   (write-char #\{ out)
                                   (write-string argument out)
                                   (write-char #\} out)
                                   (setf index next)))
                                ((member name *math-two-argument-commands* :test #'string=)
                                 (multiple-value-bind (arguments next)
                                     (%math-normalize-wrapper-args text after 2 (1+ depth))
                                   (write-command name)
                                   (dolist (argument arguments)
                                     (write-char #\{ out)
                                     (write-string argument out)
                                     (write-char #\} out))
                                   (setf index next)))
                                ((member name *math-other-wrappers* :test #'string=)
                                 (multiple-value-bind (argument next)
                                     (%math-read-argument text after (1+ depth))
                                   (write-command name)
                                   (write-char #\{ out)
                                   (write-string argument out)
                                   (write-char #\} out)
                                   (setf index next)))
                                ((string= name "sqrt")
                                 (write-command name)
                                 (let ((position (%tm-skip-space text after)))
                                   (when (and (< position (length text))
                                              (char= (char text position) #\[))
                                     (multiple-value-bind (content next)
                                         (%tm-read-bracket text position)
                                       (write-char #\[ out)
                                       (write-string content out)
                                       (write-char #\] out)
                                       (setf position next)))
                                   (multiple-value-bind (argument next)
                                       (%math-read-argument text position (1+ depth))
                                     (write-char #\{ out)
                                     (write-string argument out)
                                     (write-char #\} out)
                                     (setf index next))))
                                ((member name '("text" "textrm" "textit" "textbf" "mbox")
                                         :test #'string=)
                                 (write-command name)
                                 (multiple-value-bind (content next)
                                     (%tm-read-argument-raw text after)
                                   (write-char #\{ out)
                                   (write-string content out)
                                   (write-char #\} out)
                                   (setf index next)))
                                ((member name '("left" "right" "middle") :test #'string=)
                                 (write-command name)
                                 (setf index after))
                                ((member name '("|" "lVert" "rVert" "lvert" "rvert")
                                         :test #'string=)
                                 (write-command "Vert")
                                 ;; \\| is a control symbol: in TeX \\|G is
                                 ;; two tokens.  As the control word \\Vert it
                                 ;; would swallow the G, so separate them.
                                 (when (and (< after (length text))
                                            (or (alpha-char-p (char text after))
                                                (char= (char text after) #\*)))
                                   (write-char #\Space out))
                                 (setf index after))
                                (t
                                 (write-command name)
                                 (setf index after))))))
                       (t
                        (write-char character out)
                        (incf index)))))
          (get-output-stream-string out)))))

(defun tex-math-normalize (text &key (depth 0))
  "Normalize math source for eikonal.math: expand physics calls and wrappers."
  (let ((text (tex-strip-comments text)))
    (setf text (tex-expand-physics-calls text))
    (%math-normalize-string text depth)))

(defun tex-math-extract-meta (text)
  "Pull \\label and \\tag out of math source.
Return (values BODY LABELS TAG)."
  (let ((labels '())
        (tag nil)
        (index 0)
        (length (length text))
        (out (make-string-output-stream)))
    (labels ((write-command (name)
               (write-char #\\ out)
               (write-string name out)))
      (loop while (< index length)
            do (let ((character (char text index)))
                 (cond
                   ((char= character #\\)
                    (multiple-value-bind (name after)
                        (%tm-read-command-name text index)
                      (cond
                        ((null name)
                         (write-char character out)
                         (incf index))
                        ((member name '("label" "tag") :test #'string=)
                         (let ((position (%tm-skip-space text after)))
                           (when (and (< position (length text))
                                      (char= (char text position) #\*))
                             (incf position)
                             (setf position (%tm-skip-space text position)))
                           (if (and (< position (length text))
                                    (char= (char text position) #\{))
                               (multiple-value-bind (content next)
                                   (%tm-read-group text position)
                                 (if (string= name "label")
                                     (push content labels)
                                     (setf tag content))
                                 (setf index next))
                               (progn (write-command name)
                                      (setf index after)))))
                        (t (write-command name)
                           (setf index after)))))
                   (t (write-char character out)
                      (incf index)))))
      (values (get-output-stream-string out)
              (nreverse labels)
              tag))))
