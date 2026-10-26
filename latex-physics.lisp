;;; physics.sty support.
;;;
;;; The physics package is a table of commands plus an argument reader for the
;;; package's two unusual conveniences:
;;;
;;;   * delimiters instead of braces — \qty(...), \abs|x|, \norm\|x\|,
;;;     \qty\{\frac12\}, \qty<\psi|\phi>;
;;;   * optional and repeated arguments — \pdv[2]{f}{x}, \pdv{f}{x}{y},
;;;     \braket{a}{b}, \mel{A}{n}{m}.
;;;
;;; Import/export never rewrites a call: the block's RAW source wins.  This
;;; module exists so previews, diagnostics and future semantic projection can
;;; understand calls without guessing what the macros mean.
(cl:in-package #:eikonal.latex)

;;; ---------------------------------------------------------------------------
;;; Calls and arguments
;;; ---------------------------------------------------------------------------

(defstruct (physics-argument
            (:constructor make-physics-argument
                (&key kind open close content raw start end)))
  ;; :BRACED or :DELIMITED
  (kind :braced :read-only t)
  ;; display forms: "(" "|" "{" "⟨" "‖" ...
  (open nil :read-only t)
  ;; closing marker in source: ")" "|" "\\}" "\\rangle" "\\rVert" ...
  (close nil :read-only t)
  (content "" :read-only t)
  (raw "" :read-only t)
  (start 0 :read-only t)
  (end 0 :read-only t))

(defmethod print-object ((argument physics-argument) stream)
  (print-unreadable-object (argument stream :type t)
    (format stream "~(~a~) ~s" (physics-argument-kind argument)
            (physics-argument-content argument))))

(defstruct (physics-call
            (:constructor make-physics-call
                (&key command starred-p optional-argument arguments raw
                      start end diagnostics size)))
  ;; command name without the backslash, lowercase ("dv", "qty", ...)
  (command "" :read-only t)
  (starred-p nil :read-only t)
  ;; raw text inside [...] (without brackets), or NIL
  (optional-argument nil :read-only t)
  ;; list of PHYSICS-ARGUMENT
  (arguments nil :read-only t)
  (raw "" :read-only t)
  (start 0 :read-only t)
  (end 0 :read-only t)
  ;; list of TEX-DIAGNOSTIC (malformed call); import still succeeds
  (diagnostics nil :read-only t)
  ;; optional size command: "big", "Big", ...
  (size nil :read-only t))

(defmethod print-object ((call physics-call) stream)
  (print-unreadable-object (call stream :type t)
    (format stream "\\~a~:[~;*~]~@[~a~] ~d arg~:p"
            (physics-call-command call)
            (physics-call-starred-p call)
            (physics-call-optional-argument call)
            (length (physics-call-arguments call)))))

;;; ---------------------------------------------------------------------------
;;; The command table
;;; ---------------------------------------------------------------------------

(defun physics-command (name kind &rest plist)
  "Build a table entry.  KIND selects the argument reader and preview shape.

Keys keep their case: physics.sty distinguishes \Tr from \tr, \Bqty from
\bqty, and \Vmqty from \vmqty.  LOOKUP falls back to lowercase for callers
that ask with a different case, but the table never collapses the two."
  (cons name
        (list* :kind kind :name name plist)))

(defparameter *physics-commands*
  (list
   ;; quantities and delimiters -------------------------------------------
   (physics-command "qty" :quantity :min-args 1 :max-args 1 :star t
                    :delimiter :auto
                    :documentation "Automatic delimiters: (), [], {}, ||, ‖‖, <>, .")
   (physics-command "quantity" :quantity :min-args 1 :max-args 1 :star t
                    :delimiter :auto)
   (physics-command "pqty" :quantity :min-args 1 :max-args 1 :star t
                    :delimiter :paren)
   (physics-command "bqty" :quantity :min-args 1 :max-args 1 :star t
                    :delimiter :bracket)
   (physics-command "vqty" :quantity :min-args 1 :max-args 1 :star t
                    :delimiter :bar)
   (physics-command "Bqty" :quantity :min-args 1 :max-args 1 :star t
                    :delimiter :brace)
   (physics-command "abs" :quantity :min-args 1 :max-args 1 :star t
                    :delimiter :bar)
   (physics-command "norm" :quantity :min-args 1 :max-args 1 :star t
                    :delimiter :double-bar)
   (physics-command "eval" :quantity :min-args 1 :max-args 1 :star t
                    :delimiter :brace)
   (physics-command "order" :quantity :min-args 1 :max-args 1 :star t
                    :delimiter :brace)

   ;; derivatives ---------------------------------------------------------
   (physics-command "dd" :differential :min-args 0 :max-args 1 :optional t
                    :star t)
   (physics-command "dv" :derivative :min-args 1 :max-args 2 :optional t
                    :star t :operator "d")
   (physics-command "pdv" :derivative :min-args 1 :max-args 4 :optional t
                    :star t :operator "∂")
   (physics-command "fdv" :derivative :min-args 1 :max-args 2 :optional t
                    :star t :operator "δ")

   ;; Dirac notation ------------------------------------------------------
   (physics-command "bra" :dirac :min-args 1 :max-args 1 :star t
                    :shape :bra)
   (physics-command "ket" :dirac :min-args 1 :max-args 1 :star t
                    :shape :ket)
   (physics-command "braket" :dirac :min-args 1 :max-args 2 :star t
                    :shape :braket)
   (physics-command "ketbra" :dirac :min-args 2 :max-args 2 :star t
                    :shape :ketbra)
   (physics-command "dyad" :dirac :min-args 2 :max-args 2 :star t
                    :shape :ketbra)
   (physics-command "expval" :dirac :min-args 1 :max-args 2 :star t
                    :shape :expectation)
   (physics-command "ev" :dirac :min-args 1 :max-args 2 :star t
                    :shape :expectation)
   (physics-command "expectationvalue" :dirac :min-args 1 :max-args 2
                    :star t :shape :expectation)
   (physics-command "mel" :dirac :min-args 3 :max-args 3 :star t
                    :shape :matrix-element)
   (physics-command "matrixel" :dirac :min-args 3 :max-args 3 :star t
                    :shape :matrix-element)
   (physics-command "matrixelement" :dirac :min-args 3 :max-args 3 :star t
                    :shape :matrix-element)

   ;; vectors and operators ----------------------------------------------
   (physics-command "vb" :vector :min-args 1 :max-args 1 :star t)
   (physics-command "va" :vector :min-args 1 :max-args 1 :star t)
   (physics-command "vu" :vector :min-args 1 :max-args 1 :star t)
   (physics-command "vdot" :operator :min-args 0 :max-args 0 :display "·")
   (physics-command "cross" :operator :min-args 0 :max-args 0 :display "×")
   (physics-command "grad" :operator :min-args 0 :max-args 0 :display "∇")
   (physics-command "gradient" :operator :min-args 0 :max-args 0 :display "∇")
   (physics-command "div" :operator :min-args 0 :max-args 0 :display "∇·")
   (physics-command "divergence" :operator :min-args 0 :max-args 0 :display "∇·")
   (physics-command "curl" :operator :min-args 0 :max-args 0 :display "∇×")
   (physics-command "laplacian" :operator :min-args 0 :max-args 0 :display "∇²")
   (physics-command "Tr" :operator :min-args 0 :max-args 0 :display "Tr")
   (physics-command "tr" :operator :min-args 0 :max-args 0 :display "tr")
   (physics-command "Re" :operator :min-args 0 :max-args 0 :display "Re")
   (physics-command "Im" :operator :min-args 0 :max-args 0 :display "Im")

   ;; commutators ---------------------------------------------------------
   (physics-command "comm" :commutator :min-args 2 :max-args 2 :star t
                    :bracket :commutator)
   (physics-command "acomm" :commutator :min-args 2 :max-args 2 :star t
                    :bracket :anticommutator)
   (physics-command "pb" :commutator :min-args 2 :max-args 2 :star t
                    :bracket :poisson)
   (physics-command "poissonbracket" :commutator :min-args 2 :max-args 2
                    :star t :bracket :poisson)

   ;; matrices ------------------------------------------------------------
   (physics-command "matrixquantity" :matrix :min-args 1 :max-args 1 :star t
                    :delimiter :auto)
   (physics-command "mqty" :matrix :min-args 1 :max-args 1 :star t
                    :delimiter :auto)
   (physics-command "pmqty" :matrix :min-args 1 :max-args 1 :star t
                    :delimiter :paren)
   (physics-command "bmqty" :matrix :min-args 1 :max-args 1 :star t
                    :delimiter :bracket)
   (physics-command "Bmqty" :matrix :min-args 1 :max-args 1 :star t
                    :delimiter :brace)
   (physics-command "vmqty" :matrix :min-args 1 :max-args 1 :star t
                    :delimiter :bar)
   (physics-command "Vmqty" :matrix :min-args 1 :max-args 1 :star t
                    :delimiter :double-bar)
   (physics-command "smqty" :matrix :min-args 1 :max-args 1 :star t
                    :delimiter :auto)
   (physics-command "spmqty" :matrix :min-args 1 :max-args 1 :star t
                    :delimiter :paren)
   (physics-command "sbmqty" :matrix :min-args 1 :max-args 1 :star t
                    :delimiter :bracket)
   (physics-command "sBmqty" :matrix :min-args 1 :max-args 1 :star t
                    :delimiter :brace)
   (physics-command "svmqty" :matrix :min-args 1 :max-args 1 :star t
                    :delimiter :bar)
   (physics-command "sVmqty" :matrix :min-args 1 :max-args 1 :star t
                    :delimiter :double-bar)
   (physics-command "imat" :matrix :min-args 0 :max-args 0 :display "I"))
  "The physics.sty command table.  Names are lowercase and exclude the
backslash.  Entries are hints for the reader and preview, not TeX definitions.")

(defun physics-command-names ()
  (mapcar #'car *physics-commands*))

(defun physics-command-count ()
  (length *physics-commands*))

(defun physics-command-info (name)
  "Return the plist for command NAME.

Exact case is tried first (\Tr vs \tr); if that misses, the lowercase key is
tried, so (PHYSICS-COMMAND-INFO \"QTY\") still works."
  (or (cdr (assoc name *physics-commands* :test #'string=))
      (cdr (assoc (string-downcase name) *physics-commands* :test #'string=))))

(defun physics-command-p (name)
  (and (physics-command-info name) t))

;;; ---------------------------------------------------------------------------
;;; Source helpers
;;; ---------------------------------------------------------------------------

(defun physics-letter-p (character)
  (or (alpha-char-p character) (char= character #\@)))

(defun physics-read-command-name (source position)
  "Read a control word at POSITION (a backslash).
Return (values NAME END), NAME in its original case, or NIL when it is not a control word."
  (when (and (< position (length source))
             (char= (char source position) #\\))
    (let ((index (1+ position)))
      (when (and (< index (length source))
                 (physics-letter-p (char source index)))
        (let ((start index))
          (loop while (and (< index (length source))
                           (physics-letter-p (char source index)))
                do (incf index))
          (values (subseq source start index) index))))))

(defun physics-skip-spaces (source position)
  (loop while (and (< position (length source))
                   (member (char source position) '(#\Space #\Tab #\Newline)
                           :test #'char=))
        do (incf position))
  position)

(defun physics-size-command-p (name)
  (member name
          '("big" "Big" "bigg" "Bigg" "bigl" "bigr" "Bigl" "Bigr"
            "biggl" "biggr" "Biggl" "Biggr" "middle" "left" "right")
          :test #'string-equal))

(defun physics-read-size (source position)
  "Skip a \\big-style size command at POSITION.  Return (values NAME END)."
  (multiple-value-bind (name end) (physics-read-command-name source position)
    (when (and name (physics-size-command-p name))
      (values (string-downcase name) end))))

(defun physics-skip-verb-at (source position)
  "If \\verb/\\lstinline starts at POSITION, return its end, else NIL."
  (multiple-value-bind (name end) (physics-read-command-name source position)
    (when (and name (member name '("verb" "lstinline" "mintinline")
                             :test #'equal))
      (let ((index end))
        (when (and (< index (length source))
                   (char= (char source index) #\*))
          (incf index))
        (when (string= name "lstinline")
          (let ((spaced (physics-skip-spaces source index)))
            (when (and (< spaced (length source))
                       (char= (char source spaced) #\[))
              (let ((close (position #\] source :start (1+ spaced))))
                (when close (setf index (1+ close)))))))
        (let ((spaced (physics-skip-spaces source index)))
          (when (< spaced (length source))
            (let ((delimiter (char source spaced)))
              (unless (member delimiter '(#\Newline #\Return) :test #'char=)
                (let ((close (position delimiter source :start (1+ spaced))))
                  (and close (1+ close)))))))))))

;;; ---------------------------------------------------------------------------
;;; Balanced groups
;;; ---------------------------------------------------------------------------

(defun physics-read-braced-argument (source position &key (context "argument"))
  "Read a {...} group starting at POSITION.
Return (values PHYSICS-ARGUMENT DIAGNOSTIC), or NIL when POSITION is not `{`."
  (when (and (< position (length source))
             (char= (char source position) #\{))
    (let ((depth 1)
          (index (1+ position))
          (content-start (1+ position))
          (limit (length source))
          (closed nil))
      (loop while (< index limit)
            do (let ((character (char source index)))
                 (cond
                   ((char= character #\\)
                    (let ((verb-end (physics-skip-verb-at source index)))
                      (if verb-end
                          (setf index verb-end)
                          (incf index 2))))
                   ((char= character #\%)
                    (setf index (or (position #\Newline source :start index)
                                    limit)))
                   ((char= character #\{)
                    (incf depth)
                    (incf index))
                   ((char= character #\})
                    (decf depth)
                    (if (zerop depth)
                        (progn (setf closed t) (return))
                        (incf index)))
                   (t (incf index)))))
      (if closed
          (values (make-physics-argument
                   :kind :braced
                   :open "{"
                   :close "}"
                   :content (subseq source content-start index)
                   :raw (subseq source position (1+ index))
                   :start position
                   :end (1+ index))
                  nil)
          (values (make-physics-argument
                   :kind :braced
                   :open "{"
                   :close nil
                   :content (subseq source content-start limit)
                   :raw (subseq source position limit)
                   :start position
                   :end limit)
                  (make-tex-diagnostic-at
                   source position (min limit (1+ position))
                   :error :unclosed-physics-group
                   "physics: ~a 以 { 开始，但没有匹配的 }。" context))))))

;;; ---------------------------------------------------------------------------
;;; Delimiter arguments
;;; ---------------------------------------------------------------------------

(defun physics-delimiter-spec (source position)
  "Return (values OPEN CLOSE-MARKER OPEN-END) for a delimiter at POSITION.

OPEN is the display form.  CLOSE-MARKER is what the scanner looks for in the
source: \")\", \"|\", \"\\\\}\", \"\\\\rangle\", \"\\\\rVert\", ...  This split
matters because a delimiter may print as ⟨ but be written as \\rangle."
  (when (< position (length source))
    (let ((character (char source position)))
      (cond
        ((char= character #\() (values "(" ")" (1+ position)))
        ((char= character #\[) (values "[" "]" (1+ position)))
        ((char= character #\<) (values "<" ">" (1+ position)))
        ((char= character #\.) (values "." "." (1+ position)))
        ((char= character #\|)
         (if (and (< (1+ position) (length source))
                  (char= (char source (1+ position)) #\|))
             (values "‖" "||" (+ position 2))
             (values "|" "|" (1+ position))))
        ((char= character #\\)
         (let ((next (and (< (1+ position) (length source))
                          (char source (1+ position)))))
           (cond
             ((and next (char= next #\|))
              (values "‖" "\\|" (+ position 2)))
             ((and next (char= next #\{))
              (values "{" "\\}" (+ position 2)))
             (t
              (multiple-value-bind (name end)
                  (physics-read-command-name source position)
                (cond
                  ((null name) nil)
                  ((string= name "lvert") (values "|" "\\rvert" end))
                  ((string= name "vert") (values "|" "\\rvert" end))
                  ((string= name "lVert") (values "‖" "\\rVert" end))
                  ((string= name "Vert") (values "‖" "\\rVert" end))
                  ((string= name "lbrace") (values "{" "\\}" end))
                  ((string= name "lbrack") (values "[" "]" end))
                  ((string= name "langle") (values "⟨" "\\rangle" end))
                  ((string= name "lgroup") (values "(" ")" end))
                  (t nil)))))))
        (t nil)))))

(defun physics-close-end-at (source index close-marker)
  "If CLOSE-MARKER starts at INDEX, return the source index after it, else NIL."
  (when (< index (length source))
    (cond
      ((string= close-marker ")")
       (and (char= (char source index) #\)) (1+ index)))
      ((string= close-marker "]")
       (and (char= (char source index) #\]) (1+ index)))
      ((string= close-marker ">")
       (and (char= (char source index) #\>) (1+ index)))
      ((string= close-marker ".")
       (and (char= (char source index) #\.) (1+ index)))
      ((string= close-marker "|")
       (and (char= (char source index) #\|)
            (or (= index 0)
                (not (char= (char source (1- index)) #\\)))
            (1+ index)))
      ((string= close-marker "||")
       (and (< (1+ index) (length source))
            (char= (char source index) #\|)
            (char= (char source (1+ index)) #\|)
            (+ index 2)))
      ((string= close-marker "\\|")
       (and (< (1+ index) (length source))
            (char= (char source index) #\\)
            (char= (char source (1+ index)) #\|)
            (+ index 2)))
      ((string= close-marker "\\}")
       (and (< (1+ index) (length source))
            (char= (char source index) #\\)
            (char= (char source (1+ index)) #\})
            (+ index 2)))
      ((string= close-marker "\\rangle")
       (multiple-value-bind (name end) (physics-read-command-name source index)
         (and name (string= name "rangle") end)))
      ((string= close-marker "\\rvert")
       (multiple-value-bind (name end) (physics-read-command-name source index)
         (and name (or (string= name "rvert") (string= name "vert")) end)))
      ((string= close-marker "\\rVert")
       (multiple-value-bind (name end) (physics-read-command-name source index)
         (and name (or (string= name "rVert") (string= name "Vert")) end)))
      (t nil))))

(defun physics-read-delimited-argument (source position &key (context "argument"))
  "Read a delimiter argument at POSITION.
Return (values PHYSICS-ARGUMENT DIAGNOSTIC), or NIL when POSITION is not one."
  (multiple-value-bind (open close open-end)
      (physics-delimiter-spec source position)
    (when open
      (let ((index open-end)
            (limit (length source))
            (brace-depth 0)
            (delimiter-depth 0)
            (close-start nil)
            (close-end nil))
        (loop while (< index limit)
              do (let ((character (char source index)))
                   (cond
                     ((char= character #\%)
                      (setf index (or (position #\Newline source :start index)
                                      limit)))
                     ;; Nested delimiters of the same shape: \qty(a(b)c).
                     ((and (zerop brace-depth)
                           (string= close ")")
                           (char= character #\())
                      (incf delimiter-depth)
                      (incf index))
                     ((and (zerop brace-depth)
                           (string= close "]")
                           (char= character #\[))
                      (incf delimiter-depth)
                      (incf index))
                     ((and (zerop brace-depth)
                           (string= close ">")
                           (char= character #\<))
                      (incf delimiter-depth)
                      (incf index))
                     ;; A backslash may start a close marker (\\rangle) or a
                     ;; verbatim span; otherwise skip the control symbol.
                     ((char= character #\\)
                      (let ((verb-end (physics-skip-verb-at source index)))
                        (if verb-end
                            (setf index (min verb-end limit))
                            (let ((end (physics-close-end-at source index close)))
                              (if (and (zerop brace-depth) end)
                                  (progn
                                    (setf close-start index close-end end)
                                    (return))
                                  (progn
                                    (multiple-value-bind (name name-end)
                                        (physics-read-command-name source index)
                                      (declare (ignore name))
                                      (incf index (if name-end (- name-end index) 2)))))))))
                     ((and (char= character #\{)
                           (or (= index 0)
                               (not (char= (char source (1- index)) #\\))))
                      (incf brace-depth)
                      (incf index))
                     ((and (char= character #\})
                           (or (= index 0)
                               (not (char= (char source (1- index)) #\\))))
                      (if (plusp brace-depth)
                          (progn (decf brace-depth) (incf index))
                          (incf index)))
                     (t
                      (if (and (plusp delimiter-depth)
                               (zerop brace-depth)
                               (physics-close-end-at source index close))
                          (progn (decf delimiter-depth) (incf index))
                          (let ((end (physics-close-end-at source index close)))
                            (if (and (zerop brace-depth) end)
                                (progn
                                  (setf close-start index close-end end)
                                  (return))
                                (incf index))))))))
        (if close-end
            (values (make-physics-argument
                     :kind :delimited
                     :open open
                     :close close
                     :content (subseq source open-end close-start)
                     :raw (subseq source position close-end)
                     :start position
                     :end close-end)
                    nil)
            (values (make-physics-argument
                     :kind :delimited
                     :open open
                     :close nil
                     :content (subseq source open-end limit)
                     :raw (subseq source position limit)
                     :start position
                     :end limit)
                    (make-tex-diagnostic-at
                     source position (min limit (1+ position))
                     :error :unclosed-physics-delimiter
                     "physics: ~a 的 ~s 没有配对的 ~s。"
                     context open
                     (if (stringp close) close "delimiter"))))))))

;;; ---------------------------------------------------------------------------
;;; Reading a call
;;; ---------------------------------------------------------------------------

(defun physics-read-optional-argument (source position)
  "Read a [...] group at POSITION.  Return (values CONTENT RAW END)."
  (when (and (< position (length source))
             (char= (char source position) #\[))
    (let ((depth 1)
          (index (1+ position))
          (start (1+ position))
          (limit (length source))
          (closed nil))
      (loop while (< index limit)
            do (let ((character (char source index)))
                 (cond
                   ((char= character #\[) (incf depth) (incf index))
                   ((char= character #\])
                    (decf depth)
                    (if (zerop depth)
                        (progn (setf closed t) (return))
                        (incf index)))
                   ((char= character #\{)
                    (multiple-value-bind (argument diagnostic)
                        (physics-read-braced-argument source index)
                      (declare (ignore diagnostic))
                      (if argument
                          (setf index (physics-argument-end argument))
                          (incf index))))
                   ((char= character #\\)
                    (multiple-value-bind (name name-end)
                        (physics-read-command-name source index)
                      (declare (ignore name))
                      (incf index (if name-end (- name-end index) 2))))
                   (t (incf index)))))
      (when closed
        (values (subseq source start index)
                (subseq source position (1+ index))
                (1+ index))))))

(defun physics-read-one-argument (source position kind context)
  "Read one argument for a call.  Return (values ARGUMENT DIAGNOSTIC)."
  (let ((spaced (physics-skip-spaces source position)))
    (cond
      ((>= spaced (length source)) (values nil nil))
      ((char= (char source spaced) #\{)
       (physics-read-braced-argument source spaced :context context))
      ((member kind '(:quantity :matrix) :test #'eq)
       (physics-read-delimited-argument source spaced :context context))
      (t (values nil nil)))))

(defun physics-read-call (source start &key context)
  "Read a physics.sty call whose backslash is at START.
Return a PHYSICS-CALL, or NIL when this is not a known physics command.

Malformed calls still return an object: the call keeps its raw source, gets
:ERROR diagnostics, and the exporter writes the raw text unchanged."
  (declare (ignore context))
  (multiple-value-bind (name command-end)
      (physics-read-command-name source start)
    (when (and name (physics-command-p name))
      (let* ((info (physics-command-info name))
             (kind (getf info :kind))
             (limit (length source))
             (starred nil)
             (size nil)
             (optional nil)
             (diagnostics nil)
             (index (physics-skip-spaces source command-end)))
        (when (and (< index limit)
                   (char= (char source index) #\*)
                   (getf info :star))
          (setf starred t
                index (physics-skip-spaces source (1+ index))))
        (multiple-value-bind (size-name size-end)
            (physics-read-size source index)
          (when size-name
            (setf size size-name
                  index (physics-skip-spaces source size-end))))
        (when (getf info :optional)
          (let ((spaced (physics-skip-spaces source index)))
            (when (and (< spaced limit)
                       (char= (char source spaced) #\[))
              (multiple-value-bind (content raw optional-end)
                  (physics-read-optional-argument source spaced)
                (declare (ignore raw))
                (when content
                  (setf optional content
                        index (physics-skip-spaces source optional-end)))))))
        (let ((arguments nil)
              (minimum (or (getf info :min-args) 0))
              (maximum (or (getf info :max-args) 0))
              (position (physics-skip-spaces source index)))
          (loop while (< (length arguments) maximum)
                do (multiple-value-bind (argument diagnostic)
                       (physics-read-one-argument source position kind name)
                     (if argument
                         (progn
                           (when diagnostic (push diagnostic diagnostics))
                           (push argument arguments)
                           (setf position (physics-argument-end argument)))
                         (progn
                           (when diagnostic (push diagnostic diagnostics))
                           (return)))))
          (setf arguments (nreverse arguments))
          (when (< (length arguments) minimum)
            (push (make-tex-diagnostic-at
                   source start (min limit (1+ start))
                   :warning :missing-physics-argument
                   "physics: \\~a 需要至少 ~d 个参数，只读到 ~d 个。"
                   name minimum (length arguments))
                  diagnostics))
          (let ((end (if arguments
                         (physics-argument-end (car (last arguments)))
                         (min limit (max (1+ start) position)))))
            (make-physics-call
             :command name
             :starred-p starred
             :optional-argument optional
             :arguments arguments
             :raw (subseq source start end)
             :start start
             :end end
             :diagnostics (nreverse diagnostics)
             :size size)))))))

;;; ---------------------------------------------------------------------------
;;; Preview / display
;;; ---------------------------------------------------------------------------

(defun physics-trim-content (text)
  (string-trim '(#\Space #\Tab #\Newline #\Return) text))

(defun physics-replace-all (string part replacement)
  "Replace every occurrence of PART in STRING with REPLACEMENT."
  (let ((part-length (length part)))
    (if (zerop part-length)
        string
        (with-output-to-string (out)
          (loop with start = 0
                for found = (search part string :start2 start)
                do (if found
                       (progn
                         (write-string string out :start start :end found)
                         (write-string replacement out)
                         (setf start (+ found part-length)))
                       (progn
                         (write-string string out :start start)
                         (return))))))))

(defun physics-strip-layout-commands (text)
  "Remove no-argument layout commands that add noise to a one-line preview."
  (let ((result text))
    (dolist (command '("\\left" "\\right" "\\big" "\\Big" "\\bigg" "\\Bigg"
                       "\\bigl" "\\bigr" "\\Bigl" "\\Bigr" "\\biggl"
                       "\\biggr" "\\Biggl" "\\Biggr" "\\," "\\!" "\\;"
                       "\\:" "\\quad" "\\qquad" "\\displaystyle"
                       "\\textstyle"))
      (setf result (physics-replace-all result command "")))
    (physics-trim-content result)))

(defun physics-argument-content* (argument)
  (and argument
       (physics-strip-layout-commands
        (physics-preview-string (physics-argument-content argument)))))

(defun physics-close-display (close)
  (cond
    ((null close) "")
    ((string= close "\\rangle") "⟩")
    ((string= close "\\rvert") "|")
    ((string= close "\\rVert") "‖")
    ((string= close "\\}") "}")
    ((string= close "\\|") "‖")
    ((string= close "||") "‖")
    (t close)))

(defun physics-delimiter-display (info)
  (case (getf info :delimiter)
    (:paren (values "(" ")"))
    (:bracket (values "[" "]"))
    (:bar (values "|" "|"))
    (:double-bar (values "‖" "‖"))
    (:brace (values "{" "}"))
    (otherwise (values nil nil))))

(defun physics-display-argument (argument info)
  "Display ARGUMENT with delimiters from INFO (or from the argument itself)."
  (let* ((content (or (physics-argument-content* argument) ""))
         (kind (physics-argument-kind argument)))
    (multiple-value-bind (forced-open forced-close)
        (physics-delimiter-display info)
      (let ((forced-p (and forced-open
                           (not (eq (getf info :delimiter) :auto))
                           (not (member (getf info :name)
                                        '("eval" "order")
                                        :test #'equal)))))
        (if (eq kind :braced)
            (if forced-p
                (format nil "~a~a~a" forced-open content forced-close)
                content)
            (let ((open (or forced-open (physics-argument-open argument)))
                  (close (or forced-close (physics-close-display
                                           (physics-argument-close argument)))))
              (cond
                ((string= open ".") content)
                ((null (physics-argument-close argument))
                 (format nil "~a~a" open content))
                (t (format nil "~a~a~a" open content close)))))))))

(defun physics-superscript (text)
  (let ((map '((#\0 . #\⁰) (#\1 . #\¹) (#\2 . #\²) (#\3 . #\³)
               (#\4 . #\⁴) (#\5 . #\⁵) (#\6 . #\⁶) (#\7 . #\⁷)
               (#\8 . #\⁸) (#\9 . #\⁹) (#\- . #\⁻) (#\+ . #\⁺)
               (#\n . #\ⁿ) (#\i . #\ⁱ))))
    (if (and (plusp (length text))
             (every (lambda (character) (assoc character map)) text))
        (map 'string (lambda (character)
                       (or (cdr (assoc character map)) character))
             text)
        text)))

(defun physics-derivative-display (call info)
  (let* ((arguments (physics-call-arguments call))
         (operator (or (getf info :operator) "d"))
         (order (physics-call-optional-argument call))
         (numerator-part (or (physics-argument-content* (first arguments)) ""))
         (denominators (mapcar #'physics-argument-content* (rest arguments)))
         (count (length denominators))
         (order-text (and order (physics-superscript (physics-trim-content order)))))
    (if (zerop count)
        (format nil "~a~@[~a~]~a" operator order-text numerator-part)
        (let* ((exponent (or order-text
                             (and (> count 1)
                                  (physics-superscript (format nil "~d" count)))))
               (numerator (format nil "~a~@[~a~]~a"
                                  operator exponent numerator-part)))
          (if (= count 1)
              (format nil "~a/~a~a~@[~a~]"
                      numerator operator (first denominators) order-text)
              (format nil "~a/~{~a~^~}"
                      numerator
                      (mapcar (lambda (denominator)
                                (concatenate 'string operator denominator))
                              denominators)))))))

(defun physics-dirac-display (call info)
  (let* ((contents (mapcar #'physics-argument-content*
                           (physics-call-arguments call)))
         (shape (getf info :shape)))
    (case shape
      (:bra (format nil "⟨~a|" (first contents)))
      (:ket (format nil "|~a⟩" (first contents)))
      (:braket (if (= (length contents) 1)
                   (format nil "⟨~a|" (first contents))
                   (format nil "⟨~a|~a⟩" (first contents) (second contents))))
      (:ketbra (format nil "|~a⟩⟨~a|" (first contents) (second contents)))
      (:expectation
       (if (= (length contents) 1)
           (format nil "⟨~a⟩" (first contents))
           (format nil "⟨~a|~a|~a⟩" (second contents) (first contents)
                   (second contents))))
      (:matrix-element
       (format nil "⟨~a|~a|~a⟩" (second contents) (first contents)
               (third contents)))
      (otherwise (format nil "~{~a~^,~}" contents)))))

(defun physics-commutator-display (call info)
  (let ((contents (mapcar #'physics-argument-content*
                          (physics-call-arguments call))))
    (ecase (getf info :bracket)
      (:commutator (format nil "[~a,~a]" (first contents) (second contents)))
      (:anticommutator (format nil "{~a,~a}" (first contents) (second contents)))
      (:poisson (format nil "{~a,~a}" (first contents) (second contents))))))

(defun physics-call->display (call)
  "Render a physics call as compact, mostly-Unicode text.

This is a *preview*, never an export path: the raw source remains authoritative.
Nested physics calls are expanded recursively."
  (let* ((info (physics-command-info (physics-call-command call)))
         (kind (getf info :kind)))
    (case kind
      (:quantity
       (let ((content (physics-argument-content*
                       (first (physics-call-arguments call)))))
         (cond
           ((string= (physics-call-command call) "order")
            (format nil "O(~a)" (or content "")))
           (t
            (physics-display-argument (first (physics-call-arguments call))
                                      info)))))
      (:differential
       (let ((content (physics-argument-content*
                       (first (physics-call-arguments call)))))
         (if content (format nil "d~a" content) "d")))
      (:derivative (physics-derivative-display call info))
      (:dirac (physics-dirac-display call info))
      (:commutator (physics-commutator-display call info))
      (:matrix
       (if (physics-call-arguments call)
           (physics-display-argument (first (physics-call-arguments call)) info)
           (or (getf info :display) "")))
      (:vector
       (or (physics-argument-content* (first (physics-call-arguments call))) ""))
      (:operator (or (getf info :display)
                     (format nil "\\~a" (getf info :name))))
      (otherwise
       (or (getf info :display) (physics-call-raw call))))))

(defun physics-call->text (call)
  "The plain content of CALL without the command name (for search/inspection)."
  (let ((arguments (physics-call-arguments call)))
    (if arguments
        (format nil "~{~a~^ ~}" (mapcar #'physics-argument-content arguments))
        (physics-call-raw call))))

;;; ---------------------------------------------------------------------------
;;; Scanning strings
;;; ---------------------------------------------------------------------------

(defun physics-calls-in-string (source &key (start 0) end)
  "Return the known physics calls in SOURCE, in source order.
Comments and \\verb/\\lstinline spans are skipped so their contents are never
mistaken for commands."
  (let* ((limit (or end (length source)))
         (calls '())
         (index start))
    (loop while (< index limit)
          do (let ((character (char source index)))
               (cond
                 ((char= character #\%)
                  (setf index (or (position #\Newline source :start index :end limit)
                                  limit)))
                 ((and (char= character #\\)
                       (< (1+ index) limit)
                       (char= (char source (1+ index)) #\\))
                  (incf index 2))
                 ((char= character #\\)
                  (let ((verb-end (physics-skip-verb-at source index)))
                    (if verb-end
                        (setf index (min verb-end limit))
                        (let ((call (physics-read-call source index)))
                          (if (and call (<= (physics-call-end call) limit))
                              (progn
                                (push call calls)
                                ;; Continue after the backslash, not after the
                                ;; whole call, so nested calls are counted too.
                                (setf index (1+ (physics-call-start call))))
                              (multiple-value-bind (name name-end)
                                  (physics-read-command-name source index)
                                (declare (ignore name))
                                (setf index (or name-end (1+ index)))))))))
                 (t (incf index)))))
    (nreverse calls)))

(defparameter *physics-preview-commands*
  '(("cdot" . "·") ("times" . "×") ("pm" . "±") ("mp" . "∓")
    ("le" . "≤") ("leq" . "≤") ("ge" . "≥") ("geq" . "≥")
    ("neq" . "≠") ("ne" . "≠") ("approx" . "≈") ("equiv" . "≡")
    ("sim" . "∼") ("propto" . "∝") ("to" . "→") ("rightarrow" . "→")
    ("leftarrow" . "←") ("leftrightarrow" . "↔") ("infty" . "∞")
    ("partial" . "∂") ("nabla" . "∇") ("sum" . "∑") ("prod" . "∏")
    ("int" . "∫") ("oint" . "∮") ("ldots" . "…") ("dots" . "…")
    ("cdots" . "⋯") ("vdots" . "⋮") ("ddots" . "⋱") ("hbar" . "ℏ")
    ("ell" . "ℓ") ("langle" . "⟨") ("rangle" . "⟩") ("lvert" . "|")
    ("rvert" . "|") ("lVert" . "‖") ("rVert" . "‖"))
  "No-argument math commands with a compact Unicode preview.  This is only for
the editor preview; export never consults it.")

(defun physics-preview-command (name)
  (cdr (assoc name *physics-preview-commands* :test #'string=)))

(defun physics-preview-string (source)
  "Rewrite physics calls in SOURCE for preview; comments/verbatim stay untouched.
The source used for export is never changed by this function."
  (let ((limit (length source))
        (out (make-string-output-stream))
        (index 0))
    (loop while (< index limit)
          do (let ((character (char source index)))
               (cond
                 ((char= character #\%)
                  (let ((newline (or (position #\Newline source :start index)
                                     limit)))
                    (write-string source out :start index :end newline)
                    (setf index newline)))
                 ((char= character #\\)
                  (cond
                    ;; \ is a line break; a space is the least surprising
                    ;; one-line preview.  (The source still has the real thing.)
                    ((and (< (1+ index) limit)
                          (char= (char source (1+ index)) #\\))
                     (write-char #\Space out)
                     (incf index 2))
                    (t
                     (let ((verb-end (physics-skip-verb-at source index)))
                       (cond
                         (verb-end
                          (write-string source out :start index
                                        :end (min verb-end limit))
                          (setf index (min verb-end limit)))
                         (t
                          (let ((call (physics-read-call source index)))
                            (cond
                              (call
                               (write-string (physics-call->display call) out)
                               (setf index (physics-call-end call)))
                              (t
                               (multiple-value-bind (name name-end)
                                   (physics-read-command-name source index)
                                 (cond
                                   ((null name-end)
                                    (write-char character out)
                                    (incf index))
                                   (t
                                    (let ((preview (physics-preview-command name)))
                                      (if preview
                                          (write-string preview out)
                                          (write-string source out :start index
                                                        :end name-end))
                                      (setf index name-end))))))))))))))
                 (t
                  (write-char character out)
                  (incf index)))))
    (get-output-stream-string out)))

(defun physics-usage (source)
  "Count known physics commands in SOURCE: a sorted alist (NAME . COUNT)."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (call (physics-calls-in-string source))
      (incf (gethash (physics-call-command call) table 0)))
    (sort (loop for name being the hash-keys of table using (hash-value count)
                collect (cons name count))
          #'string< :key #'car)))

;;; ---------------------------------------------------------------------------
;;; Package profile
;;; ---------------------------------------------------------------------------

(defun physics-package-profile ()
  "The `physics` profile registered in the built-in table.

The table has no environments: physics.sty is a command package.  amsmath-style
environment support comes from the amsmath profile."
  (make-latex-package-profile
   :name "physics"
   :aliases '("physics.sty")
   :commands *physics-commands*
   :documentation
   "physics.sty: quantities, derivatives, Dirac notation, vectors, commutators."))

(register-latex-package-profile (physics-package-profile))
