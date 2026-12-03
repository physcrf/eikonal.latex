;;; TeX AST: documents, top-level blocks and diagnostics.
;;;
;;; Everything here is plain data.  A block keeps the exact source slice in RAW;
;;; START/END are offsets into TEX-DOCUMENT-SOURCE.  The writer never rebuilds a
;;; block from KIND/META: RAW is authoritative.  The semantic slots exist for
;;; rendering, diagnostics and a future canonical writer.
(cl:in-package #:eikonal.latex)

(defparameter +latex-version+ "0.8.0")

;;; ---------------------------------------------------------------------------
;;; Diagnostics
;;; ---------------------------------------------------------------------------

(defstruct (tex-diagnostic
            (:constructor make-tex-diagnostic
                (&key (severity :warning) code message start end line column)))
  (severity :warning :read-only t)
  (code nil :read-only t)
  (message "" :read-only t)
  (start 0 :read-only t)
  (end 0 :read-only t)
  (line 0 :read-only t)
  (column 0 :read-only t))

(defun tex-line-column (source position)
  "Return (values LINE COLUMN) for POSITION in SOURCE.  Both are zero-based."
  (let ((position (max 0 (min position (length source))))
        (line 0)
        (line-start 0))
    (loop for index below position
          when (char= (char source index) #\Newline)
            do (incf line)
               (setf line-start (1+ index)))
    (values line (- position line-start))))

(defun make-tex-diagnostic-at (source start end severity code control &rest arguments)
  "Build a diagnostic located at START..END in SOURCE.
CONTROL and ARGUMENTS are passed to FORMAT NIL."
  (multiple-value-bind (line column) (tex-line-column source start)
    (make-tex-diagnostic
     :severity severity
     :code code
     :message (apply #'format nil control arguments)
     :start start
     :end end
     :line line
     :column column)))

(defmethod print-object ((diagnostic tex-diagnostic) stream)
  (print-unreadable-object (diagnostic stream :type t)
    (format stream "~(~a~) ~a:~d:~d ~a"
            (tex-diagnostic-severity diagnostic)
            (or (tex-diagnostic-code diagnostic) :unknown)
            (tex-diagnostic-line diagnostic)
            (tex-diagnostic-column diagnostic)
            (tex-diagnostic-message diagnostic))))

;;; ---------------------------------------------------------------------------
;;; Blocks
;;; ---------------------------------------------------------------------------

(defstruct (tex-block
            (:constructor make-tex-block
                (&key (kind :raw) (raw "") children meta start end edited-p)))
  ;; :PARAGRAPH :SECTION :ENVIRONMENT :MATH :VERBATIM :COMMENT :RAW
  (kind :raw :read-only t)
  ;; exact source slice; the writer's only input
  (raw "" :read-only t)
  ;; reserved for phase 3 (inline/nested projection); first version keeps NIL
  children
  ;; plist: :level :title :starred :command :environment :delimiter :citations ...
  meta
  (start 0 :read-only t)
  (end 0 :read-only t)
  ;; phase 4: set when a future editor rewrites the block; RAW still wins until then
  (edited-p nil))

(defmethod print-object ((block tex-block) stream)
  (print-unreadable-object (block stream :type t)
    (format stream "~(~a~)~@[ ~a~] ~d chars~@[ ~s~]"
            (tex-block-kind block)
            (tex-block-environment block)
            (length (tex-block-raw block))
            (tex-block-title block))))

(defun tex-block-title (block)
  "The title recorded for a section (or a figure/table caption), else NIL."
  (getf (tex-block-meta block) :title))

(defun tex-block-level (block)
  "Sectioning level recorded in META (1 = part/chapter, 2 = section, ...)."
  (getf (tex-block-meta block) :level))

(defun tex-block-environment (block)
  "Environment name for an :ENVIRONMENT/:MATH/:VERBATIM block, else NIL."
  (getf (tex-block-meta block) :environment))

(defun tex-block-starred-p (block)
  (let ((starred (getf (tex-block-meta block) :starred)))
    (and starred t)))

(defun tex-block-math-p (block)
  (or (eq (tex-block-kind block) :math)
      (and (tex-block-environment block)
           (getf (tex-block-meta block) :math-p))))

(defun tex-block-verbatim-p (block)
  (or (eq (tex-block-kind block) :verbatim)
      (and (tex-block-environment block)
           (getf (tex-block-meta block) :verbatim-p))))

(defun tex-block-summary (block &key (limit 60))
  "A one-line human summary of BLOCK for messages and object descriptions."
  (let ((text (or (tex-block-title block)
                  (let ((raw (string-trim '(#\Space #\Tab #\Newline #\Return)
                                          (tex-block-raw block))))
                    (if (> (length raw) limit)
                        (concatenate 'string (subseq raw 0 limit) "…")
                        raw)))))
    (case (tex-block-kind block)
      (:section (format nil "~a ~a"
                        (make-string (max 1 (or (tex-block-level block) 1))
                                     :initial-element #\§)
                        text))
      (:environment (format nil "\\begin{~a} (~d 行)"
                            (or (tex-block-environment block) "?")
                            (count #\Newline (tex-block-raw block))))
      (:verbatim (format nil "verbatim ~@[~a ~](~d 行)"
                         (tex-block-environment block)
                         (count #\Newline (tex-block-raw block))))
      (:math (format nil "math (~d 行)" (count #\Newline (tex-block-raw block))))
      (:preamble (format nil "LaTeX preamble (~d 行)"
                         (count #\Newline (tex-block-raw block))))
      (:comment text)
      (:raw (if (string= (string-trim '(#\Space #\Tab #\Newline) text) "") "" text))
      (otherwise text))))

(defmethod make-load-form ((block tex-block) &optional environment)
  (declare (ignore environment))
  (let ((children (tex-block-children block))
        ;; Diagnostics are derived from the source and recomputed on import; they
        ;; hold structs and would make the page form non-serializable.  Keep only
        ;; plain metadata in the .eikon form.
        (meta (loop for (key value) on (tex-block-meta block) by #'cddr
                    unless (eq key :diagnostics)
                      append (list key value))))
    `(eikonal.latex:tex-block
      :kind ,(tex-block-kind block)
      :raw ,(tex-block-raw block)
      :children ,(if children
                     `(list ,@(mapcar (lambda (child)
                                        (make-load-form child))
                                      children))
                     nil)
      :meta ,(api:document-value-form meta)
      :start ,(tex-block-start block)
      :end ,(tex-block-end block)
      :edited-p ,(tex-block-edited-p block))))

;;; ---------------------------------------------------------------------------
;;; Documents
;;; ---------------------------------------------------------------------------

(defstruct (tex-document
            (:constructor make-tex-document
                (&key (source "") (preamble "") body (tail "")
                      context diagnostics)))
  ;; normalized UTF-8 source (LF only)
  source
  ;; everything from the start through \begin{document}, inclusive
  preamble
  ;; top-level blocks of the body
  body
  ;; \end{document} through EOF, inclusive of \end{document}
  tail
  context
  diagnostics)

(defmethod print-object ((document tex-document) stream)
  (print-unreadable-object (document stream :type t)
    (let ((context (tex-document-context document)))
      (format stream "~d 块~@[ ~a~]~@[ ~d 诊断~]"
              (length (tex-document-body document))
              (and context (slot-value context 'document-class))
              (length (tex-document-diagnostics document))))))

(defun tex-document-blocks (document)
  "Alias for TEX-DOCUMENT-BODY; the design calls the list “blocks”."
  (tex-document-body document))

(defun tex-block (&key (kind :raw) (raw "") children meta start end edited-p)
  "MAKE-TEX-BLOCK 的短别名：`.eikon` 页面与文档里写 TeX 块用这个。

`MAKE-TEX-BLOCK` 仍是 Lisp 构造器，但不再是页面操作符：旧页面写 `make-tex-block` 会得到占位，
读入时打一次退役告警；迁移脚本见 `tools/migrate-page-dialect.py`。
"
  (make-tex-block :kind kind :raw raw :children children :meta meta
                  :start start :end end :edited-p edited-p))

;;; `.eikon` 页面构造器登记（EF1 §3.6）。旧的 MAKE-TEX-BLOCK 不再登记。
(eval-when (:load-toplevel :execute)
  (eikonal.page:define-page-operator 'tex-block
                                     :provider :eikonal.latex
                                     :documentation "造一个 TeX 块。"))
