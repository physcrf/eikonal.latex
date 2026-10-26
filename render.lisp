;;; Drawing TEX-BLOCK and LATEX-DOCUMENT as inline objects.
;;;
;;; This is a preview, not an editor: block text is drawn as text and is not
;;; editable character by character.  M-x latex-export always writes RAW.
(cl:in-package #:eikonal.latex)

(defparameter *preview-line-limit* 24
  "Maximum number of lines drawn for one object; the rest becomes a summary.")

(defparameter *preview-text-style* nil)

(defun preview-text-style (stream)
  (or *preview-text-style*
      (and stream (clim:medium-text-style stream))
      (clim:make-text-style :fix :roman :normal)))

(defun preview-line-height (stream)
  (if (null stream)
      16
      (let ((style (preview-text-style stream)))
        (+ (clim:text-style-ascent style stream)
           (clim:text-style-descent style stream)))))

(defun ensure-string-lines (text)
  (let ((lines '())
        (start 0)
        (length (length text)))
    (loop
      (let ((newline (position #\Newline text :start start)))
        (push (subseq text start (or newline length)) lines)
        (if newline
            (setf start (1+ newline))
            (return))))
    (nreverse lines)))

(defun limit-preview-lines (lines)
  (if (<= (length lines) *preview-line-limit*)
      lines
      (append (subseq lines 0 *preview-line-limit*)
              (list (format nil "… (~d more lines)" (- (length lines)
                                                       *preview-line-limit*))))))

(defun expand-physics-for-preview (text context)
  (if (or (null context) (latex-context-physics-p context))
      (physics-preview-string text)
      text))

(defun latex-block-preview-lines (block &key context)
  "The text lines used to draw BLOCK.  Physics commands are expanded when the
document loads physics.sty (or when CONTEXT is NIL, for standalone previews)."
  (let* ((kind (tex-block-kind block))
         (raw (tex-block-raw block))
         (trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) raw))
         (lines
           (case kind
             (:section
              (let ((title (or (tex-block-title block) trimmed))
                    (level (or (tex-block-level block) 1)))
                (list (format nil "~a ~a"
                              (make-string (max 1 level) :initial-element #\§)
                              title))))
             (:environment
              (let ((name (or (tex-block-environment block) "?")))
                (cond
                  ((tex-block-math-p block)
                   (ensure-string-lines (expand-physics-for-preview trimmed context)))
                  ((tex-block-verbatim-p block)
                   (ensure-string-lines trimmed))
                  (t
                   (list (format nil "\\begin{~a}" name)
                         (format nil "  ~d 行，整块保留"
                                 (count #\Newline raw))
                         (format nil "\\end{~a}" name))))))
             (:verbatim (ensure-string-lines trimmed))
             (:math (ensure-string-lines (expand-physics-for-preview trimmed context)))
             (:comment (ensure-string-lines trimmed))
             (:preamble
              (list (format nil "LaTeX preamble (~d lines)"
                            (count #\Newline raw))))
             (:raw (if (string= trimmed "") '() (ensure-string-lines trimmed)))
             (otherwise
              (ensure-string-lines (expand-physics-for-preview trimmed context))))))
    (limit-preview-lines (or lines '("")))))

(defun latex-preview-lines (object &key context)
  "Preview lines for a TEX-BLOCK or LATEX-DOCUMENT."
  (typecase object
    (tex-block (latex-block-preview-lines object :context context))
    (latex-document
     (let ((lines '()))
       (loop for block in (latex-document-blocks object)
             for first = t then nil
             do (unless first (push "" lines))
                (dolist (line (latex-block-preview-lines block :context context))
                  (push line lines)))
       (or (nreverse lines) '(""))))
    (t (list (princ-to-string object)))))

(defun preview-metrics (lines stream)
  (let* ((style (preview-text-style stream))
         (line-height (max 1 (preview-line-height stream)))
         (width (if (null stream)
                    (loop for line in lines maximize (* 8 (length line)))
                    (loop for line in lines
                          maximize (handler-case
                                       (clim:stream-string-width stream line
                                                                 :text-style style)
                                     (error () (* 8 (length line))))))))
    (values (max 1 width)
            (* line-height (length lines))
            0
            style
            line-height)))

(defun draw-preview-lines (lines stream x y ascent)
  (let* ((style (preview-text-style stream))
         (line-height (preview-line-height stream))
         (top (- y ascent))
         (baseline-offset (clim:text-style-ascent style stream)))
    (loop for line in lines
          for index from 0
          do (clim:draw-text* stream line x
                              (+ top baseline-offset (* index line-height))
                              :text-style style))))

;;; ---------------------------------------------------------------------------
;;; Inline-object protocol
;;; ---------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (clim:define-presentation-type tex-block-type () :inherit-from t)
  (clim:define-presentation-type latex-document-type () :inherit-from t))

(defmethod api:inline-object-p ((object tex-block))
  (declare (ignore object))
  t)

(defmethod api:inline-object-metrics ((object tex-block) stream)
  (preview-metrics (latex-block-preview-lines object) stream))

(defmethod api:draw-inline-object ((object tex-block) stream x y ascent)
  (draw-preview-lines (latex-block-preview-lines object) stream x y ascent))

(defmethod api:inline-object-presentation-type ((object tex-block))
  (declare (ignore object))
  'tex-block-type)

(defmethod api:insert-document-object (buffer cursor (object tex-block))
  (api:insert-nodes-at-cursor
   buffer cursor (list (api:make-inline-object object)))
  :object)

(defmethod api:inline-object-p ((object latex-document))
  (declare (ignore object))
  t)

(defmethod api:inline-object-metrics ((object latex-document) stream)
  (preview-metrics (latex-preview-lines object) stream))

(defmethod api:draw-inline-object ((object latex-document) stream x y ascent)
  (draw-preview-lines (latex-preview-lines object) stream x y ascent))

(defmethod api:inline-object-presentation-type ((object latex-document))
  (declare (ignore object))
  'latex-document-type)

(defmethod api:insert-document-object (buffer cursor (object latex-document))
  (api:insert-nodes-at-cursor
   buffer cursor (list (api:make-inline-object object)))
  :object)
