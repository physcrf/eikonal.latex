;;; Top-level block reader.
;;;
;;; The contract is source preservation: PREAMBLE + every block's RAW + TAIL must
;;; be byte-for-byte the input (after CRLF -> LF).  The reader therefore never
;;; reconstructs text from tokens; it only chooses slice boundaries.  Semantic
;;; metadata (kind, title, environment, math-p) is a projection for rendering and
;;; diagnostics.
(cl:in-package #:eikonal.latex)

;;; ---------------------------------------------------------------------------
;;; Token helpers
;;; ---------------------------------------------------------------------------

(defun token-at (tokens index)
  (and (<= 0 index) (< index (length tokens))
       (aref tokens index)))

(defun token-kind-p (tokens index kind)
  (let ((token (token-at tokens index)))
    (and token (eq (tex-token-kind token) kind))))

(defun skip-token-whitespace (tokens index end)
  "Advance past :SPACE and :NEWLINE tokens."
  (loop while (and (< index end)
                   (member (tex-token-kind (aref tokens index))
                           '(:space :newline)
                           :test #'eq))
        do (incf index))
  index)

(defun line-start-token-p (tokens index)
  "True when only spaces separate INDEX from the previous newline (or start)."
  (let ((cursor (1- index)))
    (loop while (and (>= cursor 0)
                     (eq (tex-token-kind (aref tokens cursor)) :space))
          do (decf cursor))
    (or (< cursor 0)
        (eq (tex-token-kind (aref tokens cursor)) :newline))))

(defun token-index-at-or-after (tokens position &optional (end (length tokens)))
  "First token index at or after POSITION, or END."
  (loop for index from 0 below end
        when (>= (tex-token-start (aref tokens index)) position)
          return index
        finally (return end)))

(defun read-braced-token-group (source tokens index end)
  "Read a {...} group at token INDEX.
Return (values CONTENT INDEX-AFTER END-POSITION), or NIL on a missing close."
  (when (token-kind-p tokens index :begin-group)
    (let ((depth 1)
          (cursor (1+ index))
          (content-start (tex-token-end (aref tokens index))))
      (loop while (< cursor end)
            do (case (tex-token-kind (aref tokens cursor))
                 (:begin-group (incf depth))
                 (:end-group
                  (decf depth)
                  (when (zerop depth)
                    (return-from read-braced-token-group
                      (values (subseq source content-start
                                      (tex-token-start (aref tokens cursor)))
                              (1+ cursor)
                              (tex-token-end (aref tokens cursor)))))))
               (incf cursor))
      nil)))

(defun read-optional-token-group (source tokens index end)
  "Read a [...] group at token INDEX.
Return (values CONTENT INDEX-AFTER END-POSITION), or NIL."
  (when (token-kind-p tokens index :open-bracket)
    (let ((bracket-depth 1)
          (brace-depth 0)
          (cursor (1+ index))
          (content-start (tex-token-end (aref tokens index))))
      (loop while (< cursor end)
            do (case (tex-token-kind (aref tokens cursor))
                 (:begin-group (incf brace-depth))
                 (:end-group (when (plusp brace-depth) (decf brace-depth)))
                 (:open-bracket (when (zerop brace-depth) (incf bracket-depth)))
                 (:close-bracket
                  (when (zerop brace-depth)
                    (decf bracket-depth)
                    (when (zerop bracket-depth)
                      (return-from read-optional-token-group
                        (values (subseq source content-start
                                        (tex-token-start (aref tokens cursor)))
                                (1+ cursor)
                                (tex-token-end (aref tokens cursor))))))))
               (incf cursor))
      nil)))

(defun token-star-p (tokens index)
  "INDEX is a :TEXT token consisting of one `*`."
  (let ((token (token-at tokens index)))
    (and token
         (eq (tex-token-kind token) :text)
         (string= (tex-token-text token) "*"))))

;;; ---------------------------------------------------------------------------
;;; Preamble
;;; ---------------------------------------------------------------------------

(defun split-comma-list (text)
  (let ((items '())
        (start 0))
    (loop for comma = (position #\, text :start start)
          do (let ((item (string-trim '(#\Space #\Tab #\Newline)
                                      (subseq text start (or comma (length text))))))
               (when (plusp (length item))
                 (push item items)))
             (if comma
                 (setf start (1+ comma))
                 (return)))
    (nreverse items)))

(defun parse-preamble-declarations (source tokens end)
  "Collect \\documentclass, \\usepackage/\\RequirePackage and bibliography
declarations from TOKENS[0..END).  Return a plist.

Only declarations at brace depth 0 count: a \\usepackage inside a \\newcommand
body is source text, not a package load."
  (let ((class nil)
        (class-options nil)
        (packages '())
        (package-options '())
        (bibliography '())
        (depth 0)
        (index 0))
    (labels ((note-package (name options)
               (dolist (one (split-comma-list name))
                 (push one packages)
                 (when options
                   (push (cons (string-downcase one) options)
                         package-options))))
             (read-optional-after (cursor)
               (let ((spaced (skip-token-whitespace tokens cursor end)))
                 (multiple-value-bind (content next group-end)
                     (read-optional-token-group source tokens spaced end)
                   (if content
                       (values content next group-end)
                       (values nil spaced nil)))))
             (read-braced-after (cursor)
               (let ((spaced (skip-token-whitespace tokens cursor end)))
                 (multiple-value-bind (content next group-end)
                     (read-braced-token-group source tokens spaced end)
                   (if content
                       (values content next group-end)
                       (values nil spaced nil))))))
      (loop while (< index end)
            do (let ((token (aref tokens index)))
                 (case (tex-token-kind token)
                   (:begin-group (incf depth) (incf index))
                   (:end-group (when (plusp depth) (decf depth)) (incf index))
                   (:control-sequence
                    (if (plusp depth)
                        (incf index)
                        (let ((name (string-downcase
                                     (subseq (tex-token-text token) 1))))
                          (cond
                            ((string= name "documentclass")
                             (multiple-value-bind (options next)
                                 (read-optional-after (1+ index))
                               (multiple-value-bind (content after group-end)
                                   (read-braced-after next)
                                 (declare (ignore group-end))
                                 (when content
                                   (setf class (string-trim
                                                '(#\Space #\Tab #\Newline)
                                                content)
                                         class-options options
                                         index after)))))
                            ((member name '("usepackage" "requirepackage")
                                     :test #'equal)
                             (multiple-value-bind (options next)
                                 (read-optional-after (1+ index))
                               (multiple-value-bind (content after group-end)
                                   (read-braced-after next)
                                 (declare (ignore group-end))
                                 (when content
                                   (note-package content options)
                                   (setf index after)))))
                            ((string= name "bibliography")
                             (multiple-value-bind (content after group-end)
                                 (read-braced-after (1+ index))
                               (declare (ignore group-end))
                               (when content
                                 (dolist (one (split-comma-list content))
                                   (pushnew one bibliography :test #'equal))
                                 (setf index after))))
                            ((string= name "addbibresource")
                             (multiple-value-bind (options next)
                                 (read-optional-after (1+ index))
                               (declare (ignore options))
                               (multiple-value-bind (content after group-end)
                                   (read-braced-after next)
                                 (declare (ignore group-end))
                                 (when content
                                   (pushnew (string-trim '(#\Space #\Tab #\Newline)
                                                         content)
                                            bibliography :test #'equal)
                                   (setf index after)))))
                            (t (incf index))))))
                   (t (incf index)))))
      (list :document-class class
            :document-class-options class-options
            :packages (nreverse packages)
            :package-options (nreverse package-options)
            :bibliography (nreverse bibliography)))))

(defun parse-eikonal-directives (tokens end)
  "Read `% eikonal: ...` hints from comment tokens before END.
Return a plist with :PACKAGES, :ENVIRONMENT-KINDS and :DOCUMENT-CLASS."
  (let ((packages '())
        (environment-kinds '())
        (document-class nil))
    (loop for index below end
          for token = (aref tokens index)
          when (eq (tex-token-kind token) :comment)
            do (let ((text (tex-token-text token)))
                 (let ((position (search "eikonal:" text :test #'char-equal)))
                   (when position
                     (let* ((rest (subseq text (+ position (length "eikonal:"))))
                            (words (remove-if (lambda (word)
                                                (zerop (length word)))
                                              (uiop:split-string
                                               (string-trim '(#\Space #\Tab)
                                                            rest)
                                               :separator '(#\Space #\Tab)))))
                       (when words
                         (let ((directive (string-downcase (first words)))
                               (arguments (rest words)))
                           (cond
                             ((string= directive "package")
                              (dolist (one arguments)
                                (dolist (name (split-comma-list one))
                                  (pushnew name packages :test #'equal))))
                             ((string= directive "verbatim-environment")
                              (dolist (one arguments)
                                (dolist (name (split-comma-list one))
                                  (pushnew (cons (string-downcase name) :verbatim)
                                           environment-kinds
                                           :test (lambda (a b)
                                                   (string-equal (car a) (car b)))))))
                             ((string= directive "opaque-environment")
                              (dolist (one arguments)
                                (dolist (name (split-comma-list one))
                                  (pushnew (cons (string-downcase name) :opaque)
                                           environment-kinds
                                           :test (lambda (a b)
                                                   (string-equal (car a) (car b)))))))
                             ((string= directive "math-environment")
                              (dolist (one arguments)
                                (dolist (name (split-comma-list one))
                                  (pushnew (cons (string-downcase name) :math)
                                           environment-kinds
                                           :test (lambda (a b)
                                                   (string-equal (car a) (car b)))))))
                             ((string= directive "document-class")
                              (when arguments
                                (setf document-class (first arguments))))))))))))
    (list :packages (nreverse packages)
          :environment-kinds (nreverse environment-kinds)
          :document-class document-class)))

;;; ---------------------------------------------------------------------------
;;; Titles
;;; ---------------------------------------------------------------------------

(defun tex-plain-title (text)
  "Approximate a section title as plain text: drop formatting commands, labels,
braces and comments, collapse whitespace.  This is for display only."
  (let ((out (make-string-output-stream))
        (index 0)
        (length (length text))
        (pending-space nil)
        (emitted-p nil))
    (labels ((emit (character)
               (if (member character '(#\Space #\Tab #\Newline #\Return) :test #'char=)
                   (setf pending-space t)
                   (progn
                     (when (and pending-space emitted-p)
                       (write-char #\Space out))
                     (setf pending-space nil
                           emitted-p t)
                     (write-char character out)))))
      (loop while (< index length)
            do (let ((character (char text index)))
                 (cond
                   ((char= character #\%)
                    (setf index (or (position #\Newline text :start index) length)))
                   ((char= character #\\)
                    (multiple-value-bind (name after)
                        (physics-read-command-name text index)
                      (cond
                        ((null name)
                         (if (< (1+ index) length)
                             (progn (emit (char text (1+ index)))
                                    (incf index 2))
                             (incf index)))
                        ((member name '("label" "index" "footnote" "cite"
                                        "citep" "citet" "ref" "eqref")
                                 :test #'equal)
                         ;; Skip the command and its first braced argument.
                         (let ((cursor (skip-command-spaces text after)))
                           (if (and (< cursor length) (char= (char text cursor) #\{))
                               (multiple-value-bind (argument diagnostic)
                                   (physics-read-braced-argument text cursor)
                                 (declare (ignore diagnostic))
                                 (setf index (if argument
                                                 (physics-argument-end argument)
                                                 (1+ cursor))))
                               (setf index after))))
                        (t
                         ;; Formatting command: the braced content is kept.
                         (setf index after)))))
                   ((member character '(#\{ #\}) :test #'char=)
                    (incf index))
                   ((char= character #\~)
                    (emit #\Space)
                    (incf index))
                   (t
                    (emit character)
                    (incf index))))))
    (string-trim '(#\Space #\Tab)
                 (get-output-stream-string out))))

(defun skip-command-spaces (string position)
  (loop while (and (< position (length string))
                   (member (char string position) '(#\Space #\Tab #\Newline)
                           :test #'char=))
        do (incf position))
  position)

;;; ---------------------------------------------------------------------------
;;; Block splitting
;;; ---------------------------------------------------------------------------

(defparameter *sectioning-command-levels*
  '(("part" . 0) ("chapter" . 1) ("section" . 2) ("subsection" . 3)
    ("subsubsection" . 4) ("paragraph" . 5) ("subparagraph" . 6)))

(defun sectioning-command-level (name)
  (cdr (assoc (string-downcase name) *sectioning-command-levels*
              :test #'equal)))

(defun command-name (token)
  (when (and token (eq (tex-token-kind token) :control-sequence))
    (string-downcase (subseq (tex-token-text token) 1))))

(defun note-diagnostic (document diagnostic)
  (push diagnostic (tex-document-diagnostics document))
  diagnostic)

(defun blank-line-end (tokens index end)
  "INDEX is a :NEWLINE at top level.  If it starts a blank line, return the end
position after the whitespace run; otherwise NIL."
  (let ((cursor (1+ index)))
    (loop while (and (< cursor end)
                     (eq (tex-token-kind (aref tokens cursor)) :space))
          do (incf cursor))
    (when (and (< cursor end)
               (eq (tex-token-kind (aref tokens cursor)) :newline))
      (let ((last (tex-token-end (aref tokens cursor))))
        (incf cursor)
        (loop while (and (< cursor end)
                         (member (tex-token-kind (aref tokens cursor))
                                 '(:space :newline)
                                 :test #'eq))
              do (setf last (tex-token-end (aref tokens cursor)))
                 (incf cursor))
        last))))

(defun section-block (source tokens index end context)
  "Consume a line-leading sectioning command at INDEX.
Return (values BLOCK NEXT-INDEX)."
  (declare (ignore context))
  (let* ((token (aref tokens index))
         (start (tex-token-start token))
         (name (command-name token))
         (level (sectioning-command-level name))
         (cursor (1+ index))
         (starred nil)
         (optional-title nil)
         (title nil)
         (title-raw nil)
         (title-end nil)
         (diagnostics '()))
    (setf cursor (skip-token-whitespace tokens cursor end))
    (when (token-star-p tokens cursor)
      (setf starred t
            cursor (skip-token-whitespace tokens (1+ cursor) end)))
    (when (token-kind-p tokens cursor :open-bracket)
      (multiple-value-bind (content next group-end)
          (read-optional-token-group source tokens cursor end)
        (declare (ignore group-end))
        (when content
          (setf optional-title (tex-plain-title content)
                cursor next))))
    (setf cursor (skip-token-whitespace tokens cursor end))
    (multiple-value-bind (content next group-end)
        (read-braced-token-group source tokens cursor end)
      (if content
          (setf title (tex-plain-title content)
                title-raw content
                title-end group-end
                cursor next)
          (progn
            (push (make-tex-diagnostic-at
                   source start (min (length source) (1+ start))
                   :warning :missing-section-title
                   "~a 没有 {…} 标题。" name)
                  diagnostics)
            (setf title nil
                  title-end (min (length source) (1+ start))
                  cursor (1+ index)))))
    (values
     (make-tex-block
      :kind :section
      :raw (subseq source start (or title-end (tex-token-end token)))
      :meta (list :command name :level level :starred starred
                  :title title :title-raw title-raw
                  :optional-title optional-title
                  :diagnostics diagnostics)
      :start start
      :end (or title-end (tex-token-end token)))
     (max (1+ index) cursor))))

(defun consume-environment-tokens (source tokens index end context)
  "Consume the environment that starts at INDEX.
Return (values END-INDEX END-POSITION VERBATIM-P DIAGNOSTIC
                CONTENT-START CONTENT-END).  CONTENT-START/END delimit the
environment body, after \\begin{name} and before \\end{name}."
  (let* ((token (aref tokens index))
         (name (tex-token-name token))
         (verbatim (latex-context-verbatim-environment-p context name))
         (content-start (tex-token-end token))
         (cursor (1+ index))
         (depth 1)
         (close-index nil))
    (if verbatim
        ;; Verbatim content is bytes, not TeX: % and \begin inside it are
        ;; literal.  Search the source for the exact \end{name} instead of
        ;; trusting the scanner's comments/braces.
        (let* ((needle (format nil "\\end{~a}" name))
               (position (search needle source
                                 :start2 (tex-token-end token))))
          (if position
              (let ((after (+ position (length needle))))
                (setf close-index (token-index-at-or-after tokens after end))
                (return-from consume-environment-tokens
                  (values (or close-index end) after t nil
                          content-start position)))
              (return-from consume-environment-tokens
                (values end
                        (if (< index end)
                            (tex-token-end (aref tokens (1- end)))
                            (length source))
                        t
                        (make-tex-diagnostic-at
                         source (tex-token-start token)
                         (min (length source)
                              (+ (tex-token-start token)
                                 (length (tex-token-text token))))
                         :error :unclosed-environment
                         "环境 ~s 没有对应的 \\end{~a}。" name name)
                        content-start
                        (if (< index end)
                            (tex-token-end (aref tokens (1- end)))
                            (length source))))))
        (loop while (< cursor end)
              for one = (aref tokens cursor)
              do (case (tex-token-kind one)
                   (:begin-environment
                    (when (string-equal (tex-token-name one) name)
                      (incf depth)))
                   (:end-environment
                    (when (string-equal (tex-token-name one) name)
                      (decf depth)
                      (when (zerop depth)
                        (setf close-index cursor)
                        (return)))))
                 (incf cursor)))
    (if close-index
        (values (1+ close-index)
                (tex-token-end (aref tokens close-index))
                verbatim
                nil
                content-start
                (tex-token-start (aref tokens close-index)))
        (values end
                (if (< index end)
                    (tex-token-end (aref tokens (1- end)))
                    (length source))
                verbatim
                (make-tex-diagnostic-at
                 source (tex-token-start token)
                 (min (length source)
                      (+ (tex-token-start token)
                         (length (tex-token-text token))))
                 :error :unclosed-environment
                 "环境 ~s 没有对应的 \\end{~a}。" name name)
                content-start
                (if (< index end)
                    (tex-token-end (aref tokens (1- end)))
                    (length source))))))

(defun environment-block (source tokens index end context)
  "Consume an environment at INDEX.  Return (values BLOCK NEXT-INDEX)."
  (let* ((token (aref tokens index))
         (name (tex-token-name token))
         (start (tex-token-start token))
         (kind (latex-context-environment-kind context name)))
    (when (null kind)
      (pushnew (string-downcase name)
               (latex-context-unknown-environments context)
               :test #'equal))
    (multiple-value-bind (next block-end verbatim diagnostic
                          content-start content-end)
        (consume-environment-tokens source tokens index end context)
      (declare (ignore verbatim))
      (let* ((effective-kind (or kind :opaque))
             (block-kind (case effective-kind
                           (:verbatim :verbatim)
                           (:math :math)
                           (otherwise :environment)))
             (meta (list :environment name
                         :kind effective-kind
                         :math-p (eq effective-kind :math)
                         :verbatim-p (eq effective-kind :verbatim)
                         :opaque-p (eq effective-kind :opaque)
                         :content-start content-start
                         :content-end content-end
                         :body (subseq source content-start content-end)
                         :diagnostics (and diagnostic (list diagnostic)))))
        (values
         (make-tex-block :kind block-kind
                         :raw (subseq source start block-end)
                         :meta meta
                         :start start
                         :end block-end)
         next)))))

(defun display-math-block (source tokens index end)
  "Consume \\[...\\] or $$...$$ at INDEX.  Return (values BLOCK NEXT-INDEX)."
  (let* ((token (aref tokens index))
         (text (tex-token-text token))
         (double-dollar (string= text "$$"))
         (start (tex-token-start token))
         (cursor (1+ index))
         (close-index nil))
    (loop while (< cursor end)
          for one = (aref tokens cursor)
          when (if double-dollar
                   (and (eq (tex-token-kind one) :math-shift)
                        (string= (tex-token-text one) "$$"))
                   (and (eq (tex-token-kind one) :control-symbol)
                        (string= (tex-token-text one) "\\]")))
            do (setf close-index cursor)
               (return)
          do (incf cursor))
    (let* ((block-end (if close-index
                         (tex-token-end (aref tokens close-index))
                         (if (< index end)
                             (tex-token-end (aref tokens (1- end)))
                             (length source))))
          (content-start (tex-token-end token))
          (content-end (if close-index
                           (tex-token-start (aref tokens close-index))
                           block-end))
          (diagnostic (unless close-index
                        (make-tex-diagnostic-at
                         source start
                         (min (length source) (+ start (length text)))
                         :error :unclosed-display-math
                         "行间数学 ~s 没有结束标记。" text))))
      (values
       (make-tex-block
        :kind :math
        :raw (subseq source start block-end)
        :meta (list :delimiter text
                    :math-p t
                    :content-start content-start
                    :content-end content-end
                    :body (subseq source content-start content-end)
                    :diagnostics (and diagnostic (list diagnostic)))
        :start start
        :end block-end)
       (if close-index (1+ close-index) end)))))

(defun comment-block (source tokens index end)
  "Consume one comment line at INDEX.  Return (values BLOCK NEXT-INDEX)."
  (let* ((token (aref tokens index))
         (start (tex-token-start token))
         (cursor (1+ index))
         (block-end (tex-token-end token)))
    (when (and (< cursor end)
               (eq (tex-token-kind (aref tokens cursor)) :newline))
      (setf block-end (tex-token-end (aref tokens cursor)))
      (incf cursor))
    (values (make-tex-block :kind :comment
                            :raw (subseq source start block-end)
                            :meta nil
                            :start start
                            :end block-end)
            cursor)))

(defun paragraph-block (source tokens index end)
  "Consume a paragraph starting before INDEX.  Return (values BLOCK NEXT-INDEX).

The paragraph starts at the first token (including leading whitespace), stops
before a top-level section/environment/display-math boundary, and ends after a
blank line."
  (let* ((start (tex-token-start (aref tokens index)))
         (cursor index)
         (brace-depth 0)
         (inline-math nil)
         (block-end nil)
         (next-index nil))
    (loop while (< cursor end)
          do (let ((token (aref tokens cursor)))
               (case (tex-token-kind token)
                 (:begin-group
                  (incf brace-depth)
                  (incf cursor))
                 (:end-group
                  (when (plusp brace-depth) (decf brace-depth))
                  (incf cursor))
                 (:math-shift
                  (if (string= (tex-token-text token) "$$")
                      (if (zerop brace-depth)
                          (progn
                            (setf block-end (tex-token-start token)
                                  next-index cursor)
                            (return))
                          (incf cursor))
                      (progn
                        (setf inline-math (not inline-math))
                        (incf cursor))))
                 (:control-symbol
                  (cond
                    ((string= (tex-token-text token) "\\[")
                     (if (zerop brace-depth)
                         (progn
                           (setf block-end (tex-token-start token)
                                 next-index cursor)
                           (return))
                         (incf cursor)))
                    ((string= (tex-token-text token) "\\(")
                     (setf inline-math t)
                     (incf cursor))
                    ((string= (tex-token-text token) "\\)")
                     (setf inline-math nil)
                     (incf cursor))
                    (t (incf cursor))))
                 (:control-sequence
                  (let ((name (command-name token)))
                    (if (and (zerop brace-depth)
                             (not inline-math)
                             (sectioning-command-level name)
                             (line-start-token-p tokens cursor))
                        (progn
                          (setf block-end (tex-token-start token)
                                next-index cursor)
                          (return))
                        (incf cursor))))
                 (:begin-environment
                  ;; \begin{smallmatrix} inside $...$ is inline math, not a
                  ;; top-level block boundary.  Splitting it here loses the
                  ;; surrounding paragraph and its math context.
                  (if (and (zerop brace-depth) (not inline-math))
                      (progn
                        (setf block-end (tex-token-start token)
                              next-index cursor)
                        (return))
                      (incf cursor)))
                 (:comment
                  ;; A comment is source content; its newline is the next token.
                  (incf cursor))
                 (:newline
                  (if (and (zerop brace-depth) (not inline-math))
                      (let ((blank-end (blank-line-end tokens cursor end)))
                        (if blank-end
                            (progn
                              (setf block-end blank-end
                                    next-index (token-index-at-or-after
                                                tokens blank-end end))
                              (return))
                            (incf cursor)))
                      (incf cursor)))
                 (t (incf cursor)))))
    (unless block-end
      (setf block-end (if (< index end)
                          (tex-token-end (aref tokens (1- end)))
                          (length source))
            next-index end))
    (let ((raw (subseq source start block-end)))
      (values
       (make-tex-block
        :kind :paragraph
        :raw raw
        :meta (list :math-p (and inline-math t)
                    :line-count (count #\Newline raw))
        :start start
        :end block-end)
       next-index))))


(defun tex-brace-delta (text)
  "Net { minus } in TEXT, ignoring comments, \verb and escaped braces."
  (let ((index 0)
        (limit (length text))
        (delta 0))
    (loop while (< index limit)
          do (let ((character (char text index)))
               (cond
                 ((char= character #\%)
                  (setf index (or (position #\Newline text :start index) limit)))
                 ((char= character #\\)
                  (let ((verb-end (physics-skip-verb-at text index)))
                    (if verb-end
                        (setf index verb-end)
                        (multiple-value-bind (name name-end)
                            (physics-read-command-name text index)
                          (declare (ignore name))
                          (incf index (if name-end (- name-end index) 2))))))
                 ((char= character #\{) (incf delta) (incf index))
                 ((char= character #\}) (decf delta) (incf index))
                 (t (incf index)))))
    delta))

(defun tex-body-brace-delta (blocks)
  (loop for block in blocks
        unless (or (tex-block-verbatim-p block)
                   (eq (tex-block-kind block) :comment))
          sum (tex-brace-delta (tex-block-raw block))))

(defun read-body-blocks (source tokens start-index end-index context document)
  "Split body tokens into top-level blocks."
  (let ((blocks '())
        (index start-index)
        (body-end (if (< start-index end-index)
                      (tex-token-end (aref tokens (1- end-index)))
                      (if (< start-index (length tokens))
                          (tex-token-start (aref tokens start-index))
                          0))))
    (loop while (< index end-index)
          do (let* ((block-start (tex-token-start (aref tokens index)))
                    (content-index (skip-token-whitespace tokens index end-index)))
               (when (>= content-index end-index)
                 ;; trailing whitespace: one raw block, so concatenation is exact
                 (push (make-tex-block
                        :kind :raw
                        :raw (subseq source block-start body-end)
                        :meta (list :whitespace t)
                        :start block-start
                        :end body-end)
                       blocks)
                 (setf index end-index)
                 (return))
               (let* ((token (aref tokens content-index))
                      (kind (tex-token-kind token))
                      (command (command-name token))
                      (block nil)
                      (next index))
                 (cond
                   ((and (eq kind :comment)
                         (line-start-token-p tokens content-index))
                    (multiple-value-setq (block next)
                      (comment-block source tokens content-index end-index)))
                   ((and command
                         (sectioning-command-level command)
                         (line-start-token-p tokens content-index))
                    (multiple-value-setq (block next)
                      (section-block source tokens content-index end-index context)))
                   ((eq kind :begin-environment)
                    (multiple-value-setq (block next)
                      (environment-block source tokens content-index end-index context)))
                   ((or (and (eq kind :control-symbol)
                             (string= (tex-token-text token) "\\["))
                        (and (eq kind :math-shift)
                             (string= (tex-token-text token) "$$")))
                    (multiple-value-setq (block next)
                      (display-math-block source tokens content-index end-index)))
                   (t
                    (multiple-value-setq (block next)
                      (paragraph-block source tokens content-index end-index))))
                 ;; Preserve leading whitespace by extending the block slice back.
                 (when (< block-start (tex-block-start block))
                   (setf block (make-tex-block
                                :kind (tex-block-kind block)
                                :raw (subseq source block-start (tex-block-end block))
                                :children (tex-block-children block)
                                :meta (tex-block-meta block)
                                :start block-start
                                :end (tex-block-end block))))
                 (push block blocks)
                 (setf index (max (1+ index) next)))))
    (let ((delta (tex-body-brace-delta blocks)))
      (unless (zerop delta)
        (note-diagnostic
         document
         (make-tex-diagnostic-at
          source
          (if (< start-index end-index)
              (tex-token-start (aref tokens start-index))
              0)
          0 :error :unbalanced-braces
          "正文的花括号不平衡（净差 ~d）；仍按源片段保留，导出不会丢字。" delta))))
    (nreverse blocks)))

;;; ---------------------------------------------------------------------------
;;; Public entry points
;;; ---------------------------------------------------------------------------

(defun parse-tex-source (source &key (name "<string>"))
  "Parse SOURCE into a TEX-DOCUMENT.

The source is normalized to LF; PREAMBLE + block RAWs + TAIL then equal the
normalized input exactly.  Never executes TeX and never looks for included
files."
  (declare (ignore name))
  (let* ((source (normalize-newlines source))
         (tokens (scan-tex source))
         (length (length tokens))
         (document (make-tex-document :source source))
         (depth 0)
         (begin-index nil))
    ;; Find \begin{document} at brace depth 0.
    (loop for index below length
          for token = (aref tokens index)
          do (case (tex-token-kind token)
               (:begin-group (incf depth))
               (:end-group (when (plusp depth) (decf depth)))
               (:begin-environment
                (when (and (zerop depth)
                           (string-equal (tex-token-name token) "document"))
                  (setf begin-index index)
                  (return)))))
    (if (null begin-index)
        ;; A fragment: no wrapper.  Everything is body; declarations are still
        ;; collected so a snippet with \usepackage works in a preview.
        (let* ((declarations (parse-preamble-declarations source tokens length))
               (directives (parse-eikonal-directives tokens length))
               (class (or (getf directives :document-class)
                          (getf declarations :document-class)))
               (context (build-latex-context
                         :document-class class
                         :document-class-options
                         (getf declarations :document-class-options)
                         :packages (getf declarations :packages)
                         :package-options (getf declarations :package-options)
                         :directives directives))
               (blocks (read-body-blocks source tokens 0 length context document)))
          (setf (tex-document-context document) context
                (tex-document-body document) blocks
                (tex-document-preamble document) ""
                (tex-document-tail document) "")
          (note-diagnostic document
                           (make-tex-diagnostic-at
                            source 0 0 :warning :missing-document-environment
                            "没有找到 \\begin{document}；按片段处理，整份文件当作正文。"))
          (dolist (block blocks)
            (dolist (diagnostic (getf (tex-block-meta block) :diagnostics))
              (note-diagnostic document diagnostic)))
          document)
        (let* ((begin-token (aref tokens begin-index))
               (body-start (tex-token-end begin-token))
               (body-start-index (1+ begin-index))
               ;; Build the context first: verbatim environments must be skipped
               ;; while looking for \end{document}, and that needs the profile.
               (declarations (parse-preamble-declarations
                              source tokens begin-index))
               (directives (parse-eikonal-directives tokens length))
               (class (or (getf directives :document-class)
                          (getf declarations :document-class)))
               (context (build-latex-context
                         :document-class class
                         :document-class-options
                         (getf declarations :document-class-options)
                         :packages (getf declarations :packages)
                         :package-options (getf declarations :package-options)
                         :directives directives))
               (end-index nil)
               (document-depth 1)
               (cursor (1+ begin-index)))
          ;; Find the matching \end{document}.  Skip verbatim environment
          ;; bodies: a literal \end{document} shown in lstlisting/verbatim does
          ;; not end the document.
          (loop while (< cursor length)
                for token = (aref tokens cursor)
                do (cond
                     ((and (eq (tex-token-kind token) :begin-environment)
                           (latex-context-verbatim-environment-p
                            context (tex-token-name token)))
                      (let* ((needle (format nil "\\end{~a}"
                                             (tex-token-name token)))
                             (position (search needle source
                                               :start2 (tex-token-end token))))
                        (if position
                            (setf cursor
                                  (token-index-at-or-after
                                   tokens (+ position (length needle)) length))
                            (setf cursor length))))
                     (t
                      (case (tex-token-kind token)
                        (:begin-environment
                         (when (string-equal (tex-token-name token) "document")
                           (incf document-depth)))
                        (:end-environment
                         (when (string-equal (tex-token-name token) "document")
                           (decf document-depth)
                           (when (zerop document-depth)
                             (setf end-index cursor)
                             (return)))))
                      (incf cursor))))
          (let* ((body-end-index (or end-index length))
                 (body-end (if end-index
                               (tex-token-start (aref tokens end-index))
                               (length source)))
                 (tail (if end-index
                           (subseq source body-end)
                           ""))
                 (blocks (read-body-blocks source tokens body-start-index
                                           body-end-index context document)))
            (setf (tex-document-preamble document) (subseq source 0 body-start)
                  (tex-document-body document) blocks
                  (tex-document-tail document) tail
                  (tex-document-context document) context)
            (when (null end-index)
              (note-diagnostic document
                               (make-tex-diagnostic-at
                                source (- (length source) 1) (length source)
                                :error :missing-end-document
                                "\\begin{document} 没有对应的 \\end{document}。")))
            (dolist (block blocks)
              (dolist (diagnostic (getf (tex-block-meta block) :diagnostics))
                (note-diagnostic document diagnostic)))
            ;; Unknown packages/environments are hints, not failures.
            (let ((class (latex-context-document-class context)))
              (when (and class (null (find-latex-package-profile class)))
                (note-diagnostic document
                                 (make-tex-diagnostic-at
                                  source 0 0 :info :unknown-document-class
                                  "未知文档类 ~s：按 article 的默认能力处理。"
                                  class))))
            (dolist (package (latex-context-unknown-packages context))
              (note-diagnostic document
                               (make-tex-diagnostic-at
                                source 0 0 :info :unknown-package
                                "未知 LaTeX 宏包 ~s：保留原文，按默认规则扫描。"
                                package)))
            (dolist (environment (latex-context-unknown-environments context))
              (note-diagnostic document
                               (make-tex-diagnostic-at
                                source 0 0 :info :unknown-environment
                                "未知环境 ~s：整块按 opaque 保留。"
                                environment)))
            ;; physics.sty may be used without the preamble declaring it.  The
            ;; import still succeeds; the warning points at the first call.
            (unless (latex-context-physics-p context)
              (let ((first-call nil)
                    (first-block nil))
                (dolist (block blocks)
                  (unless (or first-call (tex-block-verbatim-p block))
                    (let ((call (first (physics-calls-in-string
                                        (tex-block-raw block)))))
                      (when call
                        (setf first-call call
                              first-block block)))))
                (when first-call
                  (note-diagnostic
                   document
                   (make-tex-diagnostic-at
                    source (+ (tex-block-start first-block)
                              (physics-call-start first-call))
                    (+ (tex-block-start first-block)
                       (physics-call-end first-call))
                    :warning :physics-not-loaded
                    "正文用了 physics 命令 \\~a，但导言区没有 \\usepackage{physics}。"
                    (physics-call-command first-call))))))
            document)))))

(defun tex-source->tex-document (source)
  (parse-tex-source source))

(defun read-tex-file (path)
  "Read PATH as UTF-8 and parse it.  Returns a TEX-DOCUMENT."
  (parse-tex-source (uiop:read-file-string (pathname path)
                                           :external-format :utf-8)
                    :name (namestring path)))

(defun tex-file->tex-document (path)
  (read-tex-file path))
