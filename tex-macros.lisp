;;; TeX macro table: `\newcommand` / `\def` / `\DeclareMathOperator` parsing
;;; and textual expansion.  No TeX engine: this is just enough macro expansion
;;; so math/formula import sees the commands a paper actually writes.
(cl:in-package #:eikonal.latex)

(defstruct (tex-macro (:constructor %make-tex-macro (name nargs body optional-default)))
  name
  nargs
  body
  optional-default)

(defun make-tex-macro (name nargs body &optional optional-default)
  (%make-tex-macro name nargs body optional-default))

(defun tex-macro-p (object)
  (typep object 'tex-macro))

(defun tex-strip-comments (text)
  "Remove unescaped `%` comments up to (but not including) the newline."
  (with-output-to-string (out)
    (let ((index 0)
          (length (length text)))
      (loop while (< index length)
            do (let ((character (char text index)))
                 (cond
                   ((char= character #\\)
                    (write-char character out)
                    (when (< (1+ index) length)
                      (write-char (char text (1+ index)) out)
                      (incf index))
                    (incf index))
                   ((char= character #\%)
                    (let ((newline (position #\Newline text :start index)))
                      (setf index (or newline length))))
                   (t
                    (write-char character out)
                    (incf index))))))))

(defun %tm-space-p (character)
  (member character '(#\Space #\Tab #\Newline #\Return #\Page) :test #'char=))

(defun %tm-skip-space (text position)
  (loop while (and (< position (length text))
                   (%tm-space-p (char text position)))
        do (incf position))
  position)

(defun %tm-read-command-name (text position)
  "Read a control sequence at POSITION (which points at a backslash).
Return (values NAME NEXT-POSITION).  NAME is a string without the backslash;
for a control symbol it is the single following character."
  (if (or (>= position (length text))
          (char/= (char text position) #\\))
      (values nil position)
      (let ((start (1+ position)))
        (if (>= start (length text))
            (values nil (length text))
            (let ((character (char text start)))
              (if (or (alpha-char-p character) (char= character #\@))
                  (let ((end start))
                    (loop while (and (< end (length text))
                                     (let ((one (char text end)))
                                       (or (alpha-char-p one)
                                           (char= one #\@))))
                          do (incf end))
                    (values (subseq text start end) end))
                  (values (string character) (1+ start))))))))

(defun %tm-read-group (text position)
  "TEXT[POSITION] is `{'.  Return (values CONTENT NEXT-POSITION)."
  (let ((index (1+ position))
        (depth 1)
        (start (1+ position)))
    (loop while (< index (length text))
          do (let ((character (char text index)))
               (cond
                 ((char= character #\\)
                  (incf index 2))
                 ((char= character #\{)
                  (incf depth)
                  (incf index))
                 ((char= character #\})
                  (decf depth)
                  (if (zerop depth)
                      (return-from %tm-read-group
                        (values (subseq text start index) (1+ index)))
                      (incf index)))
                 (t (incf index)))))
    (values (subseq text start (min index (length text))) index)))

(defun %tm-read-bracket (text position)
  "TEXT[POSITION] is `['.  Return (values CONTENT NEXT-POSITION)."
  (let ((index (1+ position))
        (depth 0)
        (start (1+ position)))
    (loop while (< index (length text))
          do (let ((character (char text index)))
               (cond
                 ((char= character #\\)
                  (incf index 2))
                 ((char= character #\{)
                  (incf depth)
                  (incf index))
                 ((char= character #\})
                  (when (plusp depth) (decf depth))
                  (incf index))
                 ((and (char= character #\]) (zerop depth))
                  (return-from %tm-read-bracket
                    (values (subseq text start index) (1+ index))))
                 (t (incf index)))))
    (values (subseq text start (min index (length text))) index)))

(defun %tm-read-macro-name (text position)
  "Read the name part of a macro definition.  Accepts `\\foo' or `{\\foo}'."
  (let ((position (%tm-skip-space text position)))
    (cond
      ((and (< position (length text))
            (char= (char text position) #\{))
       (multiple-value-bind (content next) (%tm-read-group text position)
         (values (string-left-trim '(#\\ #\Space #\Tab #\Newline) content) next)))
      ((and (< position (length text))
            (char= (char text position) #\\))
       (%tm-read-command-name text position))
      (t (values nil position)))))

(defun %tm-parse-newcommand (text position)
  (let ((position (%tm-skip-space text position)))
    (when (and (< position (length text))
               (char= (char text position) #\*))
      (incf position))
    (multiple-value-bind (name next) (%tm-read-macro-name text position)
      (unless name (return-from %tm-parse-newcommand (values nil next)))
      (let ((position (%tm-skip-space text next))
            (nargs 0)
            (optional-default nil)
            (optional-p nil))
        (when (and (< position (length text))
                   (char= (char text position) #\[))
          (multiple-value-bind (content after) (%tm-read-bracket text position)
            (setf nargs (or (parse-integer content :junk-allowed t) 0)
                  position (%tm-skip-space text after))))
        (when (and (< position (length text))
                   (char= (char text position) #\[))
          (multiple-value-bind (content after) (%tm-read-bracket text position)
            (setf optional-default content
                  optional-p t
                  position (%tm-skip-space text after))))
        (when (and (< position (length text))
                   (char= (char text position) #\{))
          (multiple-value-bind (body after) (%tm-read-group text position)
            (values (make-tex-macro name nargs body
                                    (and optional-p optional-default))
                    after)))))))

(defun %tm-parse-def (text position)
  (multiple-value-bind (name next) (%tm-read-macro-name text position)
    (unless name (return-from %tm-parse-def (values nil next)))
    (let ((index next)
          (braces 0)
          (nargs 0))
      (loop while (< index (length text))
            do (let ((character (char text index)))
                 (cond
                   ((char= character #\\) (incf index 2))
                   ((char= character #\{)
                    (if (zerop braces)
                        (return)
                        (progn (incf braces) (incf index))))
                   ((char= character #\})
                    (when (plusp braces) (decf braces))
                    (incf index))
                   ((and (char= character #\#)
                         (< (1+ index) (length text))
                         (digit-char-p (char text (1+ index))))
                    (setf nargs (max nargs
                                     (digit-char-p (char text (1+ index)))))
                    (incf index 2))
                   (t (incf index)))))
      (if (and (< index (length text))
               (char= (char text index) #\{))
          (multiple-value-bind (body after) (%tm-read-group text index)
            (values (make-tex-macro name nargs body) after))
          (values nil index)))))

(defun %tm-parse-mathoperator (text position)
  (let ((position (%tm-skip-space text position))
        (starred nil))
    (when (and (< position (length text))
               (char= (char text position) #\*))
      (setf starred t)
      (incf position))
    (multiple-value-bind (name next) (%tm-read-macro-name text position)
      (unless name (return-from %tm-parse-mathoperator (values nil next)))
      (let ((position (%tm-skip-space text next)))
        (if (and (< position (length text))
                 (char= (char text position) #\{))
            (multiple-value-bind (body after) (%tm-read-group text position)
              (values (make-tex-macro
                       name 0
                       (format nil "\\operatorname~a{~a}"
                               (if starred "*" "") body))
                      after))
            (values nil position))))))

(defun tex-parse-macros (text)
  "Parse `\\newcommand`, `\\def` and `\\DeclareMathOperator` definitions.

Return a list of TEX-MACRO, most recently defined first (so lookup finds the
definition LaTeX would use)."
  (let* ((text (tex-strip-comments text))
        (macros '())
        (index 0)
        (length (length text)))
    (loop while (< index length)
          do (let ((character (char text index)))
               (if (char= character #\\)
                 (multiple-value-bind (name next) (%tm-read-command-name text index)
                   (cond
                     ((null name) (incf index))
                     ((member name '("newcommand" "renewcommand" "providecommand")
                              :test #'string=)
                      (multiple-value-bind (macro after) (%tm-parse-newcommand text next)
                        (when macro (push macro macros))
                        (setf index (max (1+ next) (or after next)))))
                     ((member name '("DeclareMathOperator" "DeclareMathOperator*")
                              :test #'string=)
                      (multiple-value-bind (macro after) (%tm-parse-mathoperator text next)
                        (when macro (push macro macros))
                        (setf index (max (1+ next) (or after next)))))
                     ((string= name "def")
                      (multiple-value-bind (macro after) (%tm-parse-def text next)
                        (when macro (push macro macros))
                        (setf index (max (1+ next) (or after next)))))
                     (t (setf index next))))
                 (incf index))))
    macros))

(defun tex-find-macro (table name)
  (find name table :key #'tex-macro-name :test #'string=))

(defun %tm-read-required-argument (text position)
  "Read one macro argument.  Return (values TEXT NEXT-POSITION OK)."
  (let ((position (%tm-skip-space text position)))
    (cond
      ((>= position (length text))
       (values nil position nil))
      ((char= (char text position) #\{)
       (multiple-value-bind (content next) (%tm-read-group text position)
         (values content next t)))
      ((char= (char text position) #\\)
       (multiple-value-bind (name next) (%tm-read-command-name text position)
         (if name
             (values (concatenate 'string "\\" name) next t)
             (values nil next nil))))
      (t
       (values (string (char text position)) (1+ position) t)))))

(defun %tm-read-optional-argument (text position)
  (let ((position (%tm-skip-space text position)))
    (if (and (< position (length text))
             (char= (char text position) #\[))
        (multiple-value-bind (content next) (%tm-read-bracket text position)
          (values content next t))
        (values nil position nil))))

(defun %tm-read-macro-args (text position macro)
  "Return (values ARGS NEXT-POSITION OK)."
  (let ((args '())
        (position position)
        (count (tex-macro-nargs macro))
        (ok t))
    (loop for index below count
          while ok
          do (if (and (zerop index)
                      (tex-macro-optional-default macro))
                 (multiple-value-bind (content next supplied)
                     (%tm-read-optional-argument text position)
                   (if supplied
                       (setf position next)
                       (setf position (%tm-skip-space text position)))
                   (push (if supplied content
                             (tex-macro-optional-default macro))
                         args))
                 (multiple-value-bind (content next supplied)
                     (%tm-read-required-argument text position)
                   (setf ok supplied)
                   (when ok
                     (push content args)
                     (setf position next)))))
    (values (nreverse args) position ok)))

(defun %tm-substitute-args (body args)
  (with-output-to-string (out)
    (let ((index 0)
          (length (length body)))
      (loop while (< index length)
            do (let ((character (char body index)))
                 (if (and (char= character #\#)
                          (< (1+ index) length))
                     (let ((next (char body (1+ index))))
                       (cond
                         ((char= next #\#)
                          (write-char #\# out)
                          (incf index 2))
                         ((digit-char-p next)
                          (let ((position (digit-char-p next)))
                            (write-string (or (nth (1- position) args) "") out)
                            (incf index 2)))
                         (t
                          (write-char character out)
                          (incf index))))
                     (progn (write-char character out)
                            (incf index))))))))


(defun %tm-read-argument-raw (text position)
  "Read one macro argument keeping its inner text.  Return (values TEXT NEXT)."
  (let ((position (%tm-skip-space text position)))
    (cond
      ((>= position (length text)) (values "" position))
      ((char= (char text position) #\{)
       (%tm-read-group text position))
      ((char= (char text position) #\\)
       (multiple-value-bind (name next) (%tm-read-command-name text position)
         (values (if name (concatenate 'string "\\" name) "") next)))
      (t (values (string (char text position)) (1+ position))))))

(defun tex-expand-macros (text table &key (max-depth 24))
  "Expand TEX-MACROs from TABLE in TEXT recursively (bounded by MAX-DEPTH)."
  (labels ((expand (string depth)
             (if (> depth max-depth)
                 string
                 (with-output-to-string (out)
                   (let ((index 0)
                         (length (length string)))
                     (loop while (< index length)
                           do (let ((character (char string index)))
                                (cond
                                  ((char= character #\\)
                                   (multiple-value-bind (name after)
                                       (%tm-read-command-name string index)
                                     (cond
                                       ((null name)
                                        (write-char character out)
                                        (incf index))
                                       ;; Inline verbatim is opaque to macros.
                                       ((string= name "verb")
                                        (let* ((cursor after)
                                               (starred (and (< cursor length)
                                                             (char= (char string cursor) #\*)))
                                               (delimiter-position (+ cursor (if starred 1 0))))
                                          (if (< delimiter-position length)
                                              (let* ((delimiter (char string delimiter-position))
                                                     (end (position delimiter string
                                                                    :start (1+ delimiter-position)))
                                                     (stop (if end (1+ end) length)))
                                                (write-string (subseq string index stop) out)
                                                (setf index stop))
                                              (progn (write-char character out)
                                                     (incf index)))))
                                       (t
                                        (let ((macro (tex-find-macro table name)))
                                          (if (null macro)
                                              (progn (write-char #\\ out)
                                                     (write-string name out)
                                                     (setf index after))
                                              (multiple-value-bind (args arg-end ok)
                                                  (%tm-read-macro-args string after macro)
                                                (if ok
                                                    (progn
                                                      (write-string
                                                       (expand (%tm-substitute-args
                                                                (tex-macro-body macro)
                                                                args)
                                                               (1+ depth))
                                                       out)
                                                      (setf index arg-end))
                                                    (progn (write-char #\\ out)
                                                           (write-string name out)
                                                           (setf index after))))))))))
                                  ((char= character #\%)
                                   (let ((newline (position #\Newline string :start index)))
                                     (setf index (or newline length))))
                                  (t
                                   (write-char character out)
                                   (incf index))))))))))
    (expand text 0)))
