;;; Bridge between the TeX AST and eikonal pages.
;;;
;;; Two page shapes are supported:
;;;
;;;   * :BLOCKS   — one TEX-BLOCK object per top-level block (the design's first
;;;                 version).  Export is a pure concatenation of RAWs.
;;;   * :DOCUMENT — one LATEX-DOCUMENT object holding every block.  This is what
;;;                 the interactive preview uses: it draws as a stacked document
;;;                 instead of a row of independent inline objects.
;;;
;;; Both export to exactly the same source.
(cl:in-package #:eikonal.latex)

;;; ---------------------------------------------------------------------------
;;; A document-shaped object for the preview
;;; ---------------------------------------------------------------------------

(defclass latex-document ()
  ((blocks :initarg :blocks :initform nil :reader latex-document-blocks)
   (source :initarg :source :initform nil :reader latex-document-raw-source
           :documentation "Cached source; when NIL the writer concatenates block RAWs."))
  (:documentation "A whole LaTeX body as one inline object (preview container)."))

(defun make-latex-document (&key blocks source)
  (make-instance 'latex-document :blocks blocks :source source))

(defun latex-document (&key blocks source)
  "MAKE-LATEX-DOCUMENT 的短别名：`.eikon` 页面与文档里写 LaTeX 文档用这个。

`MAKE-LATEX-DOCUMENT` 仍是 Lisp 构造器，但不再是页面操作符：旧页面写 `make-latex-document` 会得到占位，
读入时打一次退役告警；迁移脚本见 `tools/migrate-page-dialect.py`。
"
  (make-latex-document :blocks blocks :source source))

(defmethod print-object ((object latex-document) stream)
  (print-unreadable-object (object stream :type t)
    (format stream "~d 块 ~d 字符"
            (length (latex-document-blocks object))
            (length (or (latex-document-source object) "")))))

(defmethod make-load-form ((object latex-document) &optional environment)
  (declare (ignore environment))
  (let ((blocks (latex-document-blocks object))
        (source (latex-document-raw-source object)))
    `(eikonal.latex:latex-document
      :blocks (list ,@(mapcar #'make-load-form blocks))
      :source ,source)))

(defun latex-document-source (object)
  "The LaTeX source of OBJECT: the cached source, or the block RAWs concatenated."
  (or (latex-document-raw-source object)
      (with-output-to-string (out)
        (dolist (block (latex-document-blocks object))
          (write-string (tex-block->source block) out)))))

(defmethod eik-element->source ((element latex-document) &key ignore-unknown)
  (declare (ignore ignore-unknown))
  (latex-document-source element))

;;; ---------------------------------------------------------------------------
;;; AST -> page
;;; ---------------------------------------------------------------------------

(defun tex-document->eik-page (document &key (page-kind :blocks))
  "Turn a TEX-DOCUMENT into a BASE:DOCUMENT page.

:PAGE-KIND is :BLOCKS (one TEX-BLOCK per top-level block) or :DOCUMENT (one
LATEX-DOCUMENT object).  The default follows docs/design.md §5.1."
  (let* ((preamble (tex-document-preamble document))
         (tail (tex-document-tail document))
         (blocks
           (append
            (when (plusp (length preamble))
              (list (make-tex-block :kind :preamble :raw preamble
                                    :meta (list :preamble t)
                                    :start 0 :end (length preamble))))
            (tex-document-body document)
            (when (plusp (length tail))
              (list (make-tex-block :kind :raw :raw tail
                                    :meta (list :tail t)
                                    :start (- (length (tex-document-source document))
                                              (length tail))
                                    :end (length (tex-document-source document))))))))
    (ecase page-kind
      (:blocks
       (apply #'base:document blocks))
      (:document
       (base:document
        ;; No cached SOURCE: the blocks already cover preamble + body + tail,
        ;; and keeping one string per block would duplicate the file in .eikon.
        (make-latex-document :blocks blocks))))))

(defun tex-source->eik-page (source &key (page-kind :blocks))
  "Parse SOURCE and return a .eikon page (a BASE:DOCUMENT)."
  (tex-document->eik-page (parse-tex-source source) :page-kind page-kind))

(defun make-latex-page (document &key (page-kind :blocks))
  "Alias kept for symmetry with other packages: AST -> page."
  (tex-document->eik-page document :page-kind page-kind))

;;; `.eikon` 页面构造器登记（EF1 §3.6）。旧的 MAKE-LATEX-DOCUMENT 不再登记。
(eval-when (:load-toplevel :execute)
  (eikonal.page:define-page-operator 'latex-document
                                     :provider :eikonal.latex
                                     :documentation "造一个 LaTeX 文档对象。"))
