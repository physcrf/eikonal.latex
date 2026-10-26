;;; Character scanner for LaTeX source.
;;;
;;; The scanner does not try to understand macros.  It only separates the pieces
;;; the block reader and the physics reader need, and it keeps START/END for
;;; every piece so a block can always be sliced back out of the original source.
;;;
;;; Token kinds:
;;;   :TEXT :SPACE :NEWLINE :CONTROL-SEQUENCE :CONTROL-SYMBOL
;;;   :BEGIN-GROUP :END-GROUP :OPEN-BRACKET :CLOSE-BRACKET
;;;   :MATH-SHIFT :COMMENT :ALIGNMENT :LINE-BREAK :VERBATIM-INLINE
;;;   :BEGIN-ENVIRONMENT :END-ENVIRONMENT
(cl:in-package #:eikonal.latex)

(defstruct (tex-token
            (:constructor %make-tex-token (kind text start end &optional name)))
  (kind :text :read-only t)
  (text "" :read-only t)
  (start 0 :read-only t)
  (end 0 :read-only t)
  ;; environment name for :BEGIN-ENVIRONMENT / :END-ENVIRONMENT
  (name nil :read-only t))

(defmethod print-object ((token tex-token) stream)
  (print-unreadable-object (token stream :type t)
    (format stream "~(~a~)~@[ ~a~] ~s"
            (tex-token-kind token)
            (tex-token-name token)
            (let ((text (tex-token-text token)))
              (if (> (length text) 24)
                  (concatenate 'string (subseq text 0 24) "…")
                  text)))))

(defun normalize-newlines (string)
  "Return STRING with CRLF and lone CR normalized to LF.  The first version's
round-trip contract is “UTF-8 with LF”; this is the one intentional rewrite."
  (let ((length (length string)))
    (with-output-to-string (out)
      (let ((index 0))
        (loop while (< index length)
              do (let ((character (char string index)))
                   (cond ((char= character #\Return)
                          (write-char #\Newline out)
                          (if (and (< (1+ index) length)
                                   (char= (char string (1+ index)) #\Newline))
                              (incf index 2)
                              (incf index)))
                         (t
                          (write-char character out)
                          (incf index)))))))))

(defun tex-letter-character-p (character)
  (or (alpha-char-p character)
      (char= character #\@)))

(defun tex-space-character-p (character)
  (member character '(#\Space #\Tab #\Page) :test #'char=))

(defun tex-text-character-p (character)
  (not (or (tex-space-character-p character)
           (member character '(#\Newline #\\ #\% #\{ #\} #\[ #\] #\& #\$)
                   :test #'char=))))

(defun tex-control-word-end (source start)
  "START is the character after a backslash.  Return the end of the control word."
  (let ((index start))
    (loop while (and (< index (length source))
                     (tex-letter-character-p (char source index)))
          do (incf index))
    index))

(defun tex-read-environment-name (source start)
  "START points just after \\begin or \\end.  Return (values NAME END).

The braced name starts after optional spaces.  Environment names may contain
letters, digits, *, @, -, and _.  A malformed \\begin is left as a plain control
sequence so the reader can keep the source verbatim."
  (let ((index start))
    (loop while (and (< index (length source))
                     (tex-space-character-p (char source index)))
          do (incf index))
    (when (and (< index (length source))
               (char= (char source index) #\{))
      (let ((close (position #\} source :start (1+ index))))
        (when close
          (values (subseq source (1+ index) close) (1+ close)))))))

(defun tex-scan-verbatim-inline (source start name)
  "Scan \\verb, \\lstinline or \\mintinline starting at START.
NAME is the lowercase command name.  Return (values END TOKEN-TEXT).

The token runs through the closing delimiter so braces and backslashes inside
the verbatim text are invisible to the rest of the scanner."
  (let ((index start))
    (when (and (< index (length source))
               (char= (char source index) #\*))
      (incf index))
    (when (string= name "lstinline")
      (let ((spaced index))
        (loop while (and (< spaced (length source))
                         (tex-space-character-p (char source spaced)))
              do (incf spaced))
        (when (and (< spaced (length source))
                   (char= (char source spaced) #\[))
          (let ((close (position #\] source :start (1+ spaced))))
            (when close (setf index (1+ close)))))))
    (when (string= name "mintinline")
      (let ((spaced index))
        (loop while (and (< spaced (length source))
                         (tex-space-character-p (char source spaced)))
              do (incf spaced))
        (when (and (< spaced (length source))
                   (char= (char source spaced) #\{))
          (let ((close (position #\} source :start (1+ spaced))))
            (when close (setf index (1+ close)))))
        (when (and (< index (length source))
                   (char= (char source index) #\[))
          (let ((close (position #\] source :start (1+ index))))
            (when close (setf index (1+ close)))))))
    (let ((spaced index))
      (loop while (and (< spaced (length source))
                       (tex-space-character-p (char source spaced)))
            do (incf spaced))
      (if (or (>= spaced (length source))
              (member (char source spaced) '(#\Newline #\Return) :test #'char=))
          (values (min (length source) (1+ start))
                  (subseq source start (min (length source) (1+ start))))
          (let ((delimiter (char source spaced)))
            (let ((close (position delimiter source :start (1+ spaced))))
              (if close
                  (values (1+ close) (subseq source start (1+ close)))
                  (values (length source) (subseq source start)))))))))

(defun scan-tex (source)
  "Scan SOURCE into a vector of TEX-TOKENs covering it exactly, in order."
  (let ((tokens '())
        (index 0)
        (length (length source)))
    (labels ((emit (kind start end &optional name)
               (push (%make-tex-token kind (subseq source start end)
                                      start end name)
                     tokens)))
      (loop while (< index length)
            do (let ((character (char source index)))
                 (cond
                   ;; comment: % through end of line, newline left as its own token
                   ((char= character #\%)
                    (let ((end (or (position #\Newline source :start index)
                                   length)))
                      (emit :comment index end)
                      (setf index end)))
                   ;; newline
                   ((char= character #\Newline)
                    (emit :newline index (1+ index))
                    (incf index))
                   ;; runs of spaces
                   ((tex-space-character-p character)
                    (let ((end index))
                      (loop while (and (< end length)
                                       (tex-space-character-p (char source end)))
                            do (incf end))
                      (emit :space index end)
                      (setf index end)))
                   ;; control sequences
                   ((char= character #\\)
                    (if (>= (1+ index) length)
                        (progn (emit :control-symbol index (1+ index))
                               (incf index))
                        (let ((next (char source (1+ index))))
                          (cond
                            ((tex-letter-character-p next)
                             (let* ((word-start (1+ index))
                                    (word-end (tex-control-word-end source word-start))
                                    (name (string-downcase
                                           (subseq source word-start word-end))))
                               (cond
                                 ((member name '("begin" "end") :test #'equal)
                                  (multiple-value-bind (environment-name after)
                                      (tex-read-environment-name source word-end)
                                    (if environment-name
                                        (progn
                                          (emit (if (string= name "begin")
                                                    :begin-environment
                                                    :end-environment)
                                                index after environment-name)
                                          (setf index after))
                                        (progn
                                          (emit :control-sequence index word-end)
                                          (setf index word-end)))))
                                 ((member name '("verb" "lstinline" "mintinline")
                                          :test #'equal)
                                  (multiple-value-bind (end text)
                                      (tex-scan-verbatim-inline source word-end name)
                                    (declare (ignore text))
                                    (emit :verbatim-inline index end)
                                    (setf index end)))
                                 (t
                                  (emit :control-sequence index word-end)
                                  (setf index word-end)))))
                            ((char= next #\\)
                             (emit :line-break index (+ index 2))
                             (incf index 2))
                            (t
                             (emit :control-symbol index (+ index 2))
                             (incf index 2))))))
                   ;; groups and optional-argument brackets
                   ((char= character #\{)
                    (emit :begin-group index (1+ index))
                    (incf index))
                   ((char= character #\})
                    (emit :end-group index (1+ index))
                    (incf index))
                   ((char= character #\[)
                    (emit :open-bracket index (1+ index))
                    (incf index))
                   ((char= character #\])
                    (emit :close-bracket index (1+ index))
                    (incf index))
                   ;; math shifts
                   ((char= character #\$)
                    (if (and (< (1+ index) length)
                             (char= (char source (1+ index)) #\$))
                        (progn (emit :math-shift index (+ index 2))
                               (incf index 2))
                        (progn (emit :math-shift index (1+ index))
                               (incf index))))
                   ((char= character #\&)
                    (emit :alignment index (1+ index))
                    (incf index))
                   (t
                    (let ((end index))
                      (loop while (and (< end length)
                                       (tex-text-character-p (char source end)))
                            do (incf end))
                      (emit :text index end)
                      (setf index end))))))
      (coerce (nreverse tokens) 'vector))))

(defun tex-token-kind-at (tokens index)
  (and (<= 0 index) (< index (length tokens))
       (tex-token-kind (aref tokens index))))

(defun tex-token-text-at (tokens index)
  (and (<= 0 index) (< index (length tokens))
       (tex-token-text (aref tokens index))))
